# RStudio displays plots and tables; non-interactive runs save results beside this script.
# The GitHub workbook is downloaded to a temporary file and removed after reading.
suppressPackageStartupMessages({
  library(readxl); library(writexl); library(dplyr); library(tidyr)
  library(netmeta); library(meta); library(rjags); library(gemtc)
  library(igraph); library(scales); library(stringr); library(forestploter)
  library(ggplot2); library(pheatmap); library(RColorBrewer); library(grid); library(gridExtra)
})

.NMA_GLOBAL_SEED <- 419L
.display_outputs <- interactive() && identical(Sys.getenv("RSTUDIO"), "1")

.resolve_chain_seeds <- function(default_seed = .NMA_GLOBAL_SEED, n_chains = 4L) {
    s <- suppressWarnings(as.integer(default_seed)[1])
    if (!is.finite(s) || is.na(s) || s < 1L) 
        s <- 9999L
    set.seed(s)
    sample.int(.Machine$integer.max, size = as.integer(n_chains))
}

.derive_nma_seed <- function(base_seed, stream_id) {
    seed <- suppressWarnings(as.integer(base_seed)[1])
    if (!is.finite(seed) || is.na(seed) || seed < 1L) 
        seed <- 9999L
    stream <- suppressWarnings(as.integer(stream_id)[1])
    if (!is.finite(stream) || is.na(stream) || stream < 0L) 
        stream <- 0L
    as.integer(((as.double(seed) - 1 + as.double(stream) * 104729)%%(.Machine$integer.max - 1)) + 1)
}

.FOREST_ARROW_COMBINATION <- "Favours combination therapy"

.forest_arrow_labels <- function(prefer_lower, comparator_label) {
    fav_cmp <- paste0("Favours ", comparator_label)
    if (prefer_lower) {
        c(.FOREST_ARROW_COMBINATION, fav_cmp)
    }
    else {
        c(fav_cmp, .FOREST_ARROW_COMBINATION)
    }
}

.comparator_display_name <- function(rid, reference_id, target_id, control_label, target_label, treatment1) {
    rid_desc <- treatment1$description[match(rid, treatment1$id)]
    if (!is.null(reference_id) && !is.na(reference_id) && rid == reference_id && !is.null(control_label) && nzchar(control_label) && 
        identical(as.character(control_label), as.character(rid_desc))) {
        return(control_label)
    }
    if (!is.null(target_id) && !is.na(target_id) && rid == target_id && !is.null(target_label) && nzchar(target_label) && 
        identical(as.character(target_label), as.character(rid_desc))) {
        return(target_label)
    }
    rid_desc
}

.safe_dir_name <- function(x) {
    x <- gsub("[/\\\\:*?\"<>|]", "_", as.character(x))
    gsub("\\s+", "_", str_trim(x))
}

.NMA_LINE_PALETTE <- c("#F8766D", "#A3A500", "#00BF7D", "#00B0F6", "#E76BF3", "#FF61CC", "#00BFC4", "#7CAE00", "#C77CFF", 
    "#00A9FF", "#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00")

.hash_id_to_index <- function(id, n) {
    s <- as.character(id)[1]
    if (is.na(s) || !nzchar(s) || !is.finite(n) || n < 1L) 
        return(1L)
    chars <- utf8ToInt(enc2utf8(s))
    if (!length(chars)) 
        return(1L)
    as.integer((sum(chars * seq_along(chars) * 131)%%n) + 1L)
}

.trt_colors_for_ids <- function(ids) {
    ids <- .normalize_trt_id(ids)
    pal <- .NMA_LINE_PALETTE
    idx <- vapply(ids, .hash_id_to_index, integer(1), n = length(pal))
    cols <- pal[idx]
    stats::setNames(cols, ids)
}

.result_title <- function(kind, comparator = NULL) {
    switch(kind, network_inclusion = "Network Inclusion Summary", meta_regression = "Meta-regression Table", meta_regression_forest = "Meta-regression Forest Plot", 
        forest_pairwise = "Pairwise Forest Plot", funnel = "Funnel Plot", network = "Network Plot", convergence = "Tracing Plot and Density Plot", 
        mcmc_summary = "MCMC Summary (mtc.run)", heterogeneity = "Heterogeneity Statistics", nodesplit_table = "Node-splitting Table", 
        sucra = "SUCRA Ranking", effects_table = "Relative Effects Table", league_table = "League Table", rank_probabilities_wide = "Rank Probabilities Wide", 
        heatmap = "Rank Probability Heatmap", rank_probability_curves = "Rank Probability Curves", cumulative_rank_probability_curves = "Cumulative Rank Probability Curves", 
        cumulative_rank_overlay = "Cumulative Rank Overlay", forest_vs = paste0("Forest vs ", comparator), as.character(kind))
}

.result_path <- function(out_dir, outcome, kind, ext, comparator = NULL) {
    file.path(out_dir, paste0(outcome, " - ", .result_title(kind, comparator = comparator), ".", ext))
}

.result_path_base <- function(out_dir, outcome, kind, comparator = NULL) {
    file.path(out_dir, paste0(outcome, " - ", .result_title(kind, comparator = comparator)))
}

.write_xlsx_safe <- function(x, path, allow_fallback = TRUE) {
    if (.display_outputs) {
        message("\nTable: ", basename(path))
        if (is.data.frame(x)) {
            print(as.data.frame(x), row.names = FALSE, max = .Machine$integer.max)
        } else {
            for (sheet in names(x)) {
                message("Sheet: ", sheet)
                print(as.data.frame(x[[sheet]]), row.names = FALSE, max = .Machine$integer.max)
            }
        }
        return(invisible(NULL))
    }
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    tryCatch({
        writexl::write_xlsx(x, path)
        path
    }, error = function(e) {
        msg <- conditionMessage(e)
        locked <- grepl("permissions error|Error creating output xlsx file|Permission denied|cannot open", msg, ignore.case = TRUE)
        if (isTRUE(allow_fallback) && isTRUE(locked)) {
            alt <- file.path(dirname(path), paste0(tools::file_path_sans_ext(basename(path)), " (autosave_", format(Sys.time(), 
                "%Y%m%d_%H%M%S"), ").xlsx"))
            writexl::write_xlsx(x, alt)
            warning("The xlsx file is locked; output was written to: ", alt, call. = FALSE)
            return(alt)
        }
        stop("Failed to write xlsx: ", path, "; ", msg, call. = FALSE)
    })
}

.auto_model_type_from_i2 <- function(i2_value, threshold = 0.5, fallback = "random") {
    v <- suppressWarnings(as.numeric(i2_value)[1])
    if (!is.finite(v)) 
        return(fallback)
    if (v > threshold) 
        "random"
    else "fixed"
}

.save_table <- function(df, path_base) {
    .write_xlsx_safe(df, paste0(path_base, ".xlsx"))
}

.save_table_csv <- function(df, path_base, row_names = FALSE, file_encoding = "UTF-8") {
    if (.display_outputs) {
        message("\nTable: ", basename(path_base), ".csv")
        print(as.data.frame(df), row.names = row_names, max = .Machine$integer.max)
        return(invisible(NULL))
    }
    utils::write.csv(df, paste0(path_base, ".csv"), row.names = row_names, fileEncoding = file_encoding)
}

.open_result_plot <- function(path, width, height) {
    if (.display_outputs) {
        message("\nPlot: ", basename(path))
        if (grDevices::dev.cur() == 1L) grDevices::dev.new()
        return(FALSE)
    }
    grDevices::cairo_pdf(path, width = width, height = height)
    TRUE
}

.show_or_save_plot <- function(plot, path, width, height) {
    if (.display_outputs) {
        message("\nPlot: ", basename(path))
        if (inherits(plot, "ggplot")) {
            print(plot)
        } else {
            grid::grid.newpage()
            grid::grid.draw(plot)
        }
    } else {
        ggplot2::ggsave(path, plot = plot, width = width, height = height, units = "mm", device = grDevices::cairo_pdf)
    }
}

.save_or_legacy_outputs <- function(result.ran, ranks, DT, treatment1, out_dir, outcome, measure, preferred_dir, analysis_type, 
    reference_id, I2, mtype) {
    trt <- .treatment_lookup(treatment1)
    invisible(ranks)
    invisible(DT)
    invisible(preferred_dir)
    invisible(analysis_type)
    invisible(reference_id)
    invisible(I2)
}

.forestploter_theme_or <- function() {
    forestploter::forest_theme(base_size = 10, ci_pch = 15, ci_col = "#0e8abb", ci_fill = "red", ci_alpha = 1, ci_lty = 1, 
        ci_lwd = 2, ci_Theight = 0.2, refline_gp = grid::gpar(lwd = 1, lty = "dashed", col = "grey20"), vertline_lwd = 1, 
        vertline_lty = "dashed", vertline_col = "grey20", summary_fill = "#006400", summary_col = "#006400", title_just = "center", 
        colhead = list(fg_params = list(hjust = 0.5, x = 0.5)), core = list(fg_params = list(hjust = 0, x = 0.1)))
}

.plot_forest_pairwise_pdf <- function(meta1, mtype, pdf_path, measure = NULL) {
    smlab_text <- if (!is.null(measure) && nzchar(measure)) {
        "Odds Ratio"
    }
    else {
        "Effect"
    }
    n_studies <- suppressWarnings(as.integer(meta1$k[1]))
    if (!is.finite(n_studies) || is.na(n_studies) || n_studies < 1L) {
        n_studies <- length(meta1$studlab)
    }
    pdf_height <- max(8, 4 + 0.3 * n_studies)
    close_device <- .open_result_plot(pdf_path, width = 11, height = pdf_height)
    on.exit(if (close_device) grDevices::dev.off(), add = TRUE)
    meta::forest(x = meta1, family = "sans", fontsize = 11, smlab = smlab_text, hetstat = TRUE, overall.hetstat = TRUE, fixed = (mtype == 
        "fixed"), random = (mtype == "random"), print.subgroup.name = TRUE, test.subgroup.common = FALSE, test.subgroup.random = FALSE, 
        lwd = 2, lty.random = 2, plotwidth = "12cm", colgap.forest.left = "0.25cm", colgap.forest.right = "0.25cm", colgap.left = "0.1cm", 
        colgap.right = "0.1cm", just.forest = "right")
}

.plot_funnel_pdf <- function(meta1, pdf_path) {
    labs <- as.character(meta1$studlab)
    labs[is.na(labs) | !nzchar(trimws(labs))] <- "Unknown Study"
    uniq_labs <- unique(labs)
    pal <- grDevices::hcl.colors(max(length(uniq_labs), 1L), palette = "Dark 3")
    col_map <- stats::setNames(pal[seq_along(uniq_labs)], uniq_labs)
    pt_cols <- unname(col_map[labs])
    legend_cex <- 0.75
    max_label_width <- max(nchar(uniq_labs, type = "width"), 1L)
    legend_width <- max(3.5, 0.09 * max_label_width + 0.5)
    plot_width <- 7.5
    pdf_height <- max(8, 2.5 + 0.18 * length(uniq_labs))
    close_device <- .open_result_plot(pdf_path, width = plot_width + legend_width, height = pdf_height)
    old_par <- if (!close_device) graphics::par(no.readonly = TRUE)
    on.exit(if (close_device) grDevices::dev.off() else {
        graphics::layout(1)
        graphics::par(old_par)
    }, add = TRUE)
    graphics::layout(matrix(c(1, 2), nrow = 1L), widths = c(plot_width, legend_width))
    graphics::par(mar = c(5, 4, 4, 1))
    meta::funnel(meta1, common = TRUE, studlab = FALSE, pch = 19, col = pt_cols)
    graphics::par(mar = rep(0.2, 4))
    graphics::plot.new()
    graphics::legend("center", legend = uniq_labs, col = unname(col_map[uniq_labs]), pch = 19, title = "Study", bty = "n", 
        cex = legend_cex)
}

.normalize_trt_id <- function(x) {
    sub("^X", "", as.character(x))
}

.treatment_lookup <- function(treatment1) {
    trt <- as.data.frame(treatment1)
    trt$id <- .normalize_trt_id(trt$id)
    trt
}

.id_to_description <- function(ids, treatment1) {
    trt <- .treatment_lookup(treatment1)
    ids <- .normalize_trt_id(ids)
    out <- trt$description[match(ids, trt$id)]
    out[is.na(out)] <- ids[is.na(out)]
    out
}

.exp_effect_cell <- function(x, digits = 2L) {
    if (length(x) != 1L) 
        return(x)
    if (is.na(x) || !nzchar(trimws(as.character(x)))) 
        return(NA_character_)
    s <- trimws(as.character(x))
    caps <- regmatches(s, regexec("([0-9eE+\\-.]+)\\s*\\(\\s*([0-9eE+\\-.]+)\\s*,\\s*([0-9eE+\\-.]+)\\s*\\)", s, perl = TRUE))[[1]]
    if (length(caps) == 4L) {
        paste0(.format_relative_num(exp(as.numeric(caps[2])), digits = digits), " (", .format_relative_num(exp(as.numeric(caps[3])), 
            digits = digits), ", ", .format_relative_num(exp(as.numeric(caps[4])), digits = digits), ")")
    }
    else if (grepl("^[0-9eE+\\-.]+$", s)) {
        .format_relative_num(exp(as.numeric(s)), digits = digits)
    }
    else {
        s
    }
}

.format_relative_num <- function(x, digits = 2L, sci_threshold = 10000) {
    xv <- suppressWarnings(as.numeric(x))
    out <- rep(NA_character_, length(xv))
    ok <- is.finite(xv)
    use_sci <- ok & abs(xv) >= sci_threshold
    out[ok & !use_sci] <- formatC(xv[ok & !use_sci], format = "f", digits = digits)
    out[use_sci] <- formatC(xv[use_sci], format = "e", digits = digits)
    out
}

.relative_effect_df <- function(result.ran, use_exp = TRUE, digits = 2L) {
    tb <- gemtc::relative.effect.table(result.ran)
    rn <- .normalize_trt_id(dimnames(tb)[[1]])
    cn <- .normalize_trt_id(dimnames(tb)[[2]])
    if (length(dim(tb)) >= 3L) {
        dn3 <- dimnames(tb)[[3]]
        lo_i <- which(dn3 %in% c("2.5%", "2.5"))[1]
        med_i <- which(dn3 == "50%")[1]
        hi_i <- which(dn3 %in% c("97.5%", "97.5"))[1]
        if (is.na(lo_i)) 
            lo_i <- 1L
        if (is.na(med_i)) 
            med_i <- ceiling(length(dn3)/2)
        if (is.na(hi_i)) 
            hi_i <- length(dn3)
        lo <- tb[, , lo_i, drop = TRUE]
        med <- tb[, , med_i, drop = TRUE]
        hi <- tb[, , hi_i, drop = TRUE]
        if (!is.matrix(lo)) 
            lo <- as.matrix(lo)
        if (!is.matrix(med)) 
            med <- as.matrix(med)
        if (!is.matrix(hi)) 
            hi <- as.matrix(hi)
        rn <- .normalize_trt_id(rownames(med))
        cn <- .normalize_trt_id(colnames(med))
        nr <- nrow(med)
        nc <- ncol(med)
        cells <- matrix(NA_character_, nrow = nr, ncol = nc)
        for (i in seq_len(nr)) {
            for (j in seq_len(nc)) {
                if (is.na(med[i, j])) 
                  next
                if (use_exp) {
                  cells[i, j] <- paste0(.format_relative_num(exp(med[i, j]), digits = digits), " (", .format_relative_num(exp(lo[i, 
                    j]), digits = digits), ", ", .format_relative_num(exp(hi[i, j]), digits = digits), ")")
                }
                else {
                  cells[i, j] <- paste0(.format_relative_num(med[i, j], digits = digits), " (", .format_relative_num(lo[i, 
                    j], digits = digits), ", ", .format_relative_num(hi[i, j], digits = digits), ")")
                }
            }
        }
        df <- as.data.frame(cells, stringsAsFactors = FALSE)
        rownames(df) <- rn
        colnames(df) <- cn
        return(df)
    }
    df <- as.data.frame(tb, stringsAsFactors = FALSE)
    if (use_exp) {
        df[] <- lapply(df, function(col) {
            vapply(col, .exp_effect_cell, character(1), digits = digits)
        })
    }
    if (!is.null(rownames(df))) 
        rownames(df) <- .normalize_trt_id(rownames(df))
    if (!is.null(colnames(df))) 
        colnames(df) <- .normalize_trt_id(colnames(df))
    df
}

.relative_effect_df_labeled <- function(result.ran, treatment1, use_exp = TRUE, digits = 2L) {
    df <- .relative_effect_df(result.ran, use_exp = use_exp, digits = digits)
    trt <- .treatment_lookup(treatment1)
    rownames(df) <- .id_to_description(rownames(df), trt)
    colnames(df) <- .id_to_description(colnames(df), trt)
    df
}

.safe_unique_row_names <- function(x, prefix = "Treatment") {
    x <- as.character(x)
    bad <- is.na(x) | !nzchar(trimws(x))
    x[bad] <- paste0(prefix, "_", which(bad))
    make.unique(x, sep = " ")
}

.safe_matrix_dimnames <- function(mat, rn = NULL, cn = NULL) {
    mat <- as.matrix(mat)
    storage.mode(mat) <- "numeric"
    nr <- nrow(mat)
    nc <- ncol(mat)
    if (!is.null(rn) && length(rn)) {
        rn <- .normalize_trt_id(rn)
        if (length(rn) != nr) {
            rn <- rn[seq_len(min(length(rn), nr))]
            if (length(rn) < nr) 
                rn <- c(rn, paste0("T", seq_len(nr - length(rn))))
        }
        rownames(mat) <- .safe_unique_row_names(rn)
    }
    if (!is.null(cn) && length(cn)) {
        cn <- as.character(cn)
        if (length(cn) != nc) {
            cn <- cn[seq_len(min(length(cn), nc))]
            if (length(cn) < nc) 
                cn <- c(cn, paste0("Rank ", seq_len(nc - length(cn))))
        }
        colnames(mat) <- cn
    }
    mat
}

.ranks_as_numeric_matrix <- function(ranks) {
    if (inherits(ranks, "mtc.rank.probability")) {
        nr <- nrow(ranks)
        nc <- ncol(ranks)
        cn <- colnames(ranks)
        if (is.null(cn) || length(cn) != nc) {
            cn <- paste0("Rank ", seq_len(nc))
        }
        mat <- matrix(as.numeric(ranks), nrow = nr, ncol = nc)
        rn <- rownames(ranks)
        if (is.null(rn) || !length(rn)) 
            rn <- as.character(seq_len(nr))
        rownames(mat) <- .normalize_trt_id(rn)
        colnames(mat) <- cn
        return(mat)
    }
    if (is.data.frame(ranks)) {
        id_cols <- intersect(c("treatment", "trtname"), names(ranks))
        rn <- if ("treatment" %in% names(ranks)) 
            ranks$treatment
        else rownames(ranks)
        num_df <- ranks[, setdiff(names(ranks), id_cols), drop = FALSE]
        return(.safe_matrix_dimnames(num_df, rn = rn, cn = colnames(num_df)))
    }
    rn <- rownames(ranks)
    cn <- colnames(ranks)
    if (is.null(rn) && !is.null(dimnames(ranks))) 
        rn <- dimnames(ranks)[[1]]
    if (is.null(cn) && !is.null(dimnames(ranks))) 
        cn <- dimnames(ranks)[[2]]
    .safe_matrix_dimnames(ranks, rn = rn, cn = cn)
}

.rank_label_ordinal <- function(i) {
    i <- as.integer(i)
    if (!is.finite(i) || i < 1L) 
        return(paste0("Rank ", i))
    if (i%%100L %in% 11:13) {
        suf <- "th"
    }
    else {
        suf <- c("st", "nd", "rd", rep("th", 7))[((i - 1L)%%10L) + 1L]
    }
    paste0("Rank ", i, suf)
}

.rank_probabilities_wide_df <- function(ranks, treatment1 = NULL, digits = 2L) {
    mat <- .ranks_as_numeric_matrix(ranks)
    mat <- round(mat, digits)
    ranks_matrix <- unclass(as.matrix(mat))
    r <- data.frame(trt = .normalize_trt_id(rownames(ranks_matrix)), ranks_matrix, row.names = NULL, check.names = FALSE, 
        stringsAsFactors = FALSE)
    n_ranks <- ncol(r) - 1L
    rank_labels <- vapply(seq_len(max(n_ranks, 0L)), .rank_label_ordinal, character(1))
    if (n_ranks > 0L) {
        colnames(r) <- c("trt", rank_labels)
    }
    if (!is.null(treatment1)) {
        trt <- .treatment_lookup(treatment1)
        df_proc <- merge(trt[, c("id", "description"), drop = FALSE], r, by.x = "id", by.y = "trt", all.y = TRUE)
        rownames(df_proc) <- .safe_unique_row_names(df_proc$description)
        rank_cols <- setdiff(names(df_proc), c("id", "description"))
        if (length(rank_cols)) {
            df_proc[, rank_cols] <- lapply(df_proc[, rank_cols, drop = FALSE], function(x) round(as.numeric(x), digits))
            ord <- do.call(order, c(as.list(df_proc[, rank_cols, drop = FALSE]), list(decreasing = TRUE)))
            df_proc <- df_proc[ord, , drop = FALSE]
        }
        out <- data.frame(treatment = as.character(df_proc$id), trtname = as.character(df_proc$description), df_proc[, rank_cols, 
            drop = FALSE], stringsAsFactors = FALSE)
        out$treatment <- .normalize_trt_id(out$treatment)
        out$trtname[is.na(out$trtname) | !nzchar(out$trtname)] <- out$treatment[is.na(out$trtname) | !nzchar(out$trtname)]
        return(out)
    }
    if (!nrow(r)) {
        return(data.frame(treatment = character(0), stringsAsFactors = FALSE))
    }
    out <- data.frame(treatment = as.character(r$trt), r[, setdiff(names(r), "trt"), drop = FALSE], stringsAsFactors = FALSE)
    out$treatment <- .normalize_trt_id(out$treatment)
    out
}

.safe_dimnames_df <- function(x) {
    if (length(dim(x)) > 2L) {
        stop("Relative effects table must be a two-dimensional matrix")
    }
    mat <- as.matrix(x)
    nr <- nrow(mat)
    nc <- ncol(mat)
    rn <- .normalize_trt_id(rownames(mat))
    cn <- .normalize_trt_id(colnames(mat))
    if (length(rn) != nr) {
        rn <- if (length(rn)) 
            rn[seq_len(min(length(rn), nr))]
        else character()
        if (length(rn) < nr) 
            rn <- c(rn, paste0("R", seq_len(nr - length(rn))))
    }
    if (length(cn) != nc) {
        cn <- if (length(cn)) 
            cn[seq_len(min(length(cn), nc))]
        else character()
        if (length(cn) < nc) 
            cn <- c(cn, paste0("C", seq_len(nc - length(cn))))
    }
    rownames(mat) <- rn
    colnames(mat) <- cn
    as.data.frame(mat, stringsAsFactors = FALSE)
}

.prepare_league_table <- function(re_mat, sorted_ids, treatment1) {
    trt <- .treatment_lookup(treatment1)
    tb11 <- .safe_dimnames_df(re_mat)
    sorted_trt_names <- unique(.normalize_trt_id(sorted_ids))
    sorted_trt_names <- sorted_trt_names[sorted_trt_names %in% rownames(tb11) & sorted_trt_names %in% colnames(tb11)]
    if (length(sorted_trt_names) < 2L) {
        stop("League table requires at least 2 treatments. Please check SUCRA and included network treatment IDs")
    }
    tb11_sorted <- tb11[sorted_trt_names, sorted_trt_names, drop = FALSE]
    n_t <- ncol(tb11_sorted)
    trt_n <- trt$description[match(sorted_trt_names, trt$id)]
    trt_n <- trt_n[seq_len(n_t)]
    trt_n[is.na(trt_n)] <- sorted_trt_names[seq_len(n_t)][is.na(trt_n)]
    colnames(tb11_sorted) <- trt_n
    mat_sorted <- as.matrix(tb11_sorted)
    df_char <- matrix(as.character(mat_sorted), nrow = nrow(mat_sorted), ncol = ncol(mat_sorted))
    colnames(df_char) <- trt_n
    for (i in seq_len(nrow(df_char))) {
        df_char[i, i] <- trt_n[i]
    }
    df_final <- as.data.frame(df_char, stringsAsFactors = FALSE)
    if (ncol(df_final) != length(trt_n)) {
        trt_n <- trt_n[seq_len(ncol(df_final))]
    }
    colnames(df_final) <- trt_n
    rownames(df_final) <- trt_n[seq_len(nrow(df_final))]
    df_final
}

.effect_col_label <- function(measure) {
    "Odds Ratio (95% CrI)"
}

.resolve_preferred_direction <- function(preferred_direction) {
    if (missing(preferred_direction) || is.null(preferred_direction)) {
        stop("Please specify the direction of benefit: lower_indicates_benefit or higher_indicates_benefit")
    }
    ch <- tolower(trimws(as.character(preferred_direction)[1]))
    if (!nzchar(ch)) 
        stop("Please specify the direction of benefit: lower_indicates_benefit or higher_indicates_benefit")
    if (identical(ch, "higher_indicates_benefit")) 
        return(1)
    if (identical(ch, "lower_indicates_benefit")) 
        return(-1)
    stop("Direction of benefit must be one of: lower_indicates_benefit, higher_indicates_benefit")
}

.validate_nma_data <- function(DT, outcome) {
    if (!nrow(DT)) {
        stop("Endpoint '", outcome, "' has no usable rows in derived data (please verify the variable column)")
    }
    n_trt <- dplyr::n_distinct(DT$trtid)
    if (n_trt < 2L) {
        stop("Endpoint '", outcome, "' requires at least 2 treatments in the network (current trtid count=", n_trt, "). Please rerun derivation or verify control/experimental arm completeness in the template.")
    }
    invisible(TRUE)
}

init_nma_dirs <- function(output_base, date_str = format(Sys.Date(), "%Y-%m-%d"), vs = "v1.0") {
    output_root <- file.path(output_base, paste0("NMA_output_", date_str, "_", vs))
    if (!.display_outputs) dir.create(output_root, recursive = TRUE, showWarnings = FALSE)
    list(output_root = output_root, date_str = date_str, vs = vs)
}

.endpoint_dir <- function(dirs, measure, outcome) {
    file.path(dirs$output_root, "OR", .safe_dir_name(outcome))
}

.filter_multiarm_studies <- function(DT_out) {
    cs <- DT_out %>% dplyr::group_by(studyid) %>% dplyr::summarise(n = dplyr::n(), .groups = "drop")
    keep <- cs$studyid[cs$n > 1]
    DT_out[DT_out$studyid %in% keep, , drop = FALSE]
}

.select_treatments <- function(DT) {
    cs <- DT %>% dplyr::group_by(studyid) %>% dplyr::summarise(n = dplyr::n(), .groups = "drop")
    ks <- cs$studyid[cs$n > 1]
    u <- DT$trtid[DT$studyid %in% ks]
    tr <- unique(DT[DT$trtid %in% u, c("trtid", "trtname")])
    colnames(tr) <- c("id", "description")
    as.data.frame(tr)
}

.prepare_binary_dt <- function(DT_out, sm) {
    if (!all(c("responders", "samplesize") %in% names(DT_out))) {
        stop("OR analysis requires responders and samplesize columns in derived data")
    }
    DT <- DT_out
    DT$responders <- as.numeric(DT$responders)
    DT$sampleSize <- as.numeric(DT$samplesize)
    invalid <- !is.finite(DT$responders) | !is.finite(DT$sampleSize) | DT$sampleSize <= 0 | DT$responders < 0 | DT$responders > 
        DT$sampleSize
    if (any(invalid)) {
        bad <- DT[invalid, , drop = FALSE]
        keep <- intersect(c("variable", "studyid", "studyname", "trtname", "rate", "responders", "sampleSize"), names(bad))
        bad <- bad[, keep, drop = FALSE]
        msg <- paste(capture.output(print(utils::head(bad, 8), row.names = FALSE)), collapse = "\n")
        stop("Binary data contain responders > sampleSize (or missing/negative values), so binomial NMA cannot proceed.\n", 
            "Please verify the endpoint uses event counts or event rates (0-100% or 0-1), not event frequencies.\n", "Example problematic rows (up to 8):\n", 
            msg, call. = FALSE)
    }
    DT$trtid <- as.numeric(DT$trtid)
    DT$treatment <- DT$trtid
    DT$study <- as.numeric(DT$studyid)
    list(DT = DT, mode = "binary", sm = sm)
}

.resolve_binary_prior_profile <- function() {
    list(profile = "weakly_informative_no_cc", model_priors = list(hy.prior = gemtc::mtc.hy.prior("std.dev", "dhnorm", 0, 
        1), re.prior.sd = 2.5), description = "Exact binomial (no continuity correction) + weakly informative priors")
}

.build_inclusion_tables <- function(DT, treatment1, mode = "binary") {
    mode <- match.arg(mode)
    by_study <- DT %>% dplyr::group_by(studyid, studyname) %>% dplyr::summarise(n_arms = dplyr::n(), total_sample_size = sum(sampleSize, 
        na.rm = TRUE), .groups = "drop")
    {
        keep_cols <- c("studyid", "studyname", "trtid", "trt_label", "responders", "sampleSize")
        if ("rate" %in% names(DT)) 
            keep_cols <- c(keep_cols, "rate")
        by_arm <- DT %>% dplyr::left_join(treatment1 %>% dplyr::rename(trtid = id, trt_label = description), by = "trtid") %>% 
            dplyr::select(dplyr::all_of(keep_cols))
    }
    network_summary <- data.frame(metric = c("Analysis Mode", "Included Studies", "Included Treatment Arms", "Total Network Sample Size", 
        "Reference Arm ID"), value = c(mode, as.character(dplyr::n_distinct(DT$studyid)), as.character(dplyr::n_distinct(DT$trtid)), 
        as.character(sum(DT$sampleSize, na.rm = TRUE)), "1"), stringsAsFactors = FALSE)
    list(by_study = by_study, by_arm = by_arm, network_summary = network_summary)
}

.build_gemtc_network <- function(DT, treatment1, outcome, measure, mode, reference_id = 1L) {
    {
        data.ab <- DT[, c("study", "treatment", "responders", "sampleSize")]
        gemtc::mtc.network(data.ab = data.ab, treatments = treatment1, description = paste(outcome, measure, "network"), 
            studies = NULL, data = NULL)
    }
}

.fit_gemtc_model <- function(network1, mtype, mode, measure = NULL, model_priors = NULL) {
    set.seed(.NMA_GLOBAL_SEED)
    if (is.null(model_priors)) 
        model_priors <- list()
    {
        link <- "logit"
        args <- c(list(network1, likelihood = "binom", link = link, type = "consistency", linearModel = mtype, dic = TRUE), 
            model_priors)
        do.call(gemtc::mtc.model, args)
    }
}

.run_gemtc_mcmc <- function(model.ran, n.adapt, n.iter, thin, seed = .NMA_GLOBAL_SEED) {
    seeds <- .resolve_chain_seeds(seed, n_chains = 4L)
    model.ran$inits <- mapply(c, model.ran$inits, list(list(.RNG.name = "base::Wichmann-Hill", .RNG.seed = seeds[1]), list(.RNG.name = "base::Marsaglia-Multicarry", 
        .RNG.seed = seeds[2]), list(.RNG.name = "base::Super-Duper", .RNG.seed = seeds[3]), list(.RNG.name = "base::Mersenne-Twister", 
        .RNG.seed = seeds[4])), SIMPLIFY = FALSE)
    gemtc::mtc.run(model.ran, n.adapt = n.adapt, n.iter = n.iter, thin = thin)
}

.evaluate_mcmc_convergence <- function(result.ran, psrf_threshold = 1.05) {
    samples <- tryCatch(coda::as.mcmc.list(result.ran), error = function(e) NULL)
    if (is.null(samples)) {
        samples <- tryCatch(result.ran$samples, error = function(e) NULL)
    }
    if (is.null(samples) || !inherits(samples, "mcmc.list")) {
        return(list(converged = FALSE, max_psrf = NA_real_, psrf = NULL, message = "Failed to extract mcmc.list"))
    }
    gd <- tryCatch(coda::gelman.diag(samples, autoburnin = FALSE, multivariate = FALSE), error = function(e) e)
    if (inherits(gd, "error") || is.null(gd$psrf)) {
        return(list(converged = FALSE, max_psrf = NA_real_, psrf = NULL, message = if (inherits(gd, "error")) conditionMessage(gd) else "gelman.diag produced no usable output"))
    }
    psrf <- as.data.frame(gd$psrf, stringsAsFactors = FALSE)
    psrf$parameter <- rownames(psrf)
    rownames(psrf) <- NULL
    max_psrf <- suppressWarnings(max(psrf[["Point est."]], na.rm = TRUE))
    if (!is.finite(max_psrf)) {
        return(list(converged = FALSE, max_psrf = NA_real_, psrf = psrf, message = "PSRF is non-finite"))
    }
    list(converged = isTRUE(max_psrf <= psrf_threshold), max_psrf = as.numeric(max_psrf), psrf = psrf[, c("parameter", setdiff(names(psrf), 
        "parameter")), drop = FALSE], message = if (max_psrf <= psrf_threshold) "ok" else paste0("PSRF>", psrf_threshold))
}

.run_mcmc_with_re_prior_grid <- function(network1, mtype, mode, measure, base_model_priors, n.adapt, n.iter, thin, re_prior_grid = seq(0, 
    100, by = 2.5), psrf_threshold = 1.05) {
    grid <- suppressWarnings(as.numeric(re_prior_grid))
    grid <- unique(grid[is.finite(grid)])
    grid <- grid[grid > 0]
    if (!length(grid)) {
        stop("re.prior.sd grid has no valid values (> 0 required)", call. = FALSE)
    }
    attempts <- data.frame(re.prior.sd = numeric(0), converged = logical(0), max_psrf = numeric(0), message = character(0), 
        stringsAsFactors = FALSE)
    last_ok <- NULL
    for (sdv in grid) {
        pri <- base_model_priors
        pri$re.prior.sd <- as.numeric(sdv)
        fit <- tryCatch({
            model_tmp <- .fit_gemtc_model(network1 = network1, mtype = mtype, mode = mode, measure = measure, model_priors = pri)
            .run_gemtc_mcmc(model_tmp, n.adapt = n.adapt, n.iter = n.iter, thin = thin)
        }, error = function(e) e)
        if (inherits(fit, "error")) {
            attempts <- rbind(attempts, data.frame(re.prior.sd = as.numeric(sdv), converged = FALSE, max_psrf = NA_real_, 
                message = conditionMessage(fit), stringsAsFactors = FALSE))
            next
        }
        conv <- .evaluate_mcmc_convergence(fit, psrf_threshold = psrf_threshold)
        attempts <- rbind(attempts, data.frame(re.prior.sd = as.numeric(sdv), converged = isTRUE(conv$converged), max_psrf = as.numeric(conv$max_psrf), 
            message = as.character(conv$message), stringsAsFactors = FALSE))
        last_ok <- list(result = fit, re.prior.sd = as.numeric(sdv), conv = conv)
        if (isTRUE(conv$converged)) {
            return(list(ok = TRUE, converged = TRUE, selected_re_prior_sd = as.numeric(sdv), result = fit, attempts = attempts, 
                convergence = conv))
        }
    }
    list(ok = FALSE, converged = FALSE, selected_re_prior_sd = if (!is.null(last_ok)) as.numeric(last_ok$re.prior.sd) else NA_real_, 
        result = NULL, attempts = attempts, convergence = if (!is.null(last_ok)) {
            list(converged = FALSE, max_psrf = as.numeric(last_ok$conv$max_psrf), message = "Grid search completed but convergence threshold was not met")
        } else {
            list(converged = FALSE, max_psrf = NA_real_, message = "Model fitting failed at all grid points")
        })
}

.run_pairwise_binary <- function(DT, sm, reference_id, outcome = NULL) {
    if (dplyr::n_distinct(DT$trtid) < 2L) {
        stop("Pairwise analysis requires at least 2 treatment groups (trtid)")
    }
    pair1 <- meta::pairwise(treat = trtid, event = responders, n = sampleSize, data = DT, studlab = studyid, sm = sm, reference.group = reference_id)
    if (all(c("event1", "event2") %in% names(pair1))) {
        drop_cmp <- is.finite(pair1$event1) & is.finite(pair1$event2) & pair1$event1 == 0 & pair1$event2 == 0
        if (any(drop_cmp)) {
            pair1 <- pair1[!drop_cmp, , drop = FALSE]
        }
    }
    pair1_complete <- pair1
    if (all(c("studlab", "trtid1", "trtid2") %in% names(pair1))) {
        expected <- DT %>% dplyr::group_by(studyid) %>% dplyr::summarise(expected_pairs = choose(dplyr::n_distinct(trtid), 
            2), .groups = "drop") %>% dplyr::mutate(studyid = as.character(studyid))
        observed <- pair1 %>% dplyr::mutate(studlab_chr = as.character(studlab)) %>% dplyr::group_by(studlab_chr) %>% dplyr::summarise(observed_pairs = dplyr::n(), 
            .groups = "drop")
        complete_ids <- observed %>% dplyr::left_join(expected, by = c(studlab_chr = "studyid")) %>% dplyr::filter(observed_pairs == 
            expected_pairs) %>% dplyr::pull(studlab_chr)
        pair1_complete <- pair1[as.character(pair1$studlab) %in% complete_ids, , drop = FALSE]
    }
    pair_ref <- pair1_complete[pair1_complete$trtid1 == reference_id, , drop = FALSE]
    meta1 <- tryCatch(meta::metabin(event2, n2, event1, n1, studlab = studyname, outclab = outcome, complab = pair_ref$trtname2, 
        method = "MH", sm = sm, incr = 0.5, method.incr = "if0all", addincr = TRUE, allincr = TRUE, data = pair_ref), error = function(e) e)
    meta1_message <- NULL
    if (inherits(meta1, "error")) {
        meta1_message <- conditionMessage(meta1)
        meta1 <- NULL
    }
    list(pair1 = pair1, pair1_complete = pair1_complete, pair_ref = pair_ref, meta1 = meta1, meta1_message = meta1_message, 
        sm = sm, I2 = if (is.null(meta1)) NA_real_ else meta1$I2)
}

.first_existing_col <- function(df, candidates) {
    hits <- intersect(candidates, names(df))
    if (!length(hits)) 
        return(NA_character_)
    hits[1]
}

.normalize_meta_reg_vars <- function(meta_reg_var) {
    if (is.null(meta_reg_var)) 
        return(character(0))
    v <- unique(as.character(meta_reg_var))
    v <- v[!is.na(v) & nzchar(trimws(v))]
    v
}

.prepare_pairwise_for_metareg <- function(mode, pw, DT, reference_id) {
    {
        p <- if (!is.null(pw$pair1_complete)) 
            pw$pair1_complete
        else pw$pair1
        if (is.null(p) || !nrow(p)) 
            return(NULL)
        p <- as.data.frame(p)
        t1_col <- .first_existing_col(p, c("treat1", "trt1", "trtid1"))
        t2_col <- .first_existing_col(p, c("treat2", "trt2", "trtid2"))
        s_col <- .first_existing_col(p, c("studlab", "study", "studyid"))
        if (any(is.na(c(t1_col, t2_col, s_col))) || !all(c("TE", "seTE") %in% names(p))) {
            return(NULL)
        }
        data.frame(TE = as.numeric(p$TE), seTE = as.numeric(p$seTE), treat1 = as.character(p[[t1_col]]), treat2 = as.character(p[[t2_col]]), 
            studlab = as.character(p[[s_col]]), stringsAsFactors = FALSE)
    }
}

.run_meta_regression <- function(mode, pw, DT, sm, reference_id, mtype = "random", meta_reg_var = NULL, meta_reg_df = NULL) {
    mtype <- match.arg(mtype, c("fixed", "random"))
    vars <- .normalize_meta_reg_vars(meta_reg_var)
    if (!length(vars)) {
        return(list(requested = FALSE, ok = FALSE, message = "Not enabled", summary = NULL, table = NULL))
    }
    meta_reg_var <- vars[[1]]
    if (is.null(meta_reg_df) || !nrow(meta_reg_df)) {
        return(list(requested = TRUE, ok = FALSE, message = "No usable covariate data", summary = NULL, table = NULL))
    }
    pair_df <- .prepare_pairwise_for_metareg(mode, pw, DT, reference_id)
    if (is.null(pair_df) || !nrow(pair_df)) {
        return(list(requested = TRUE, ok = FALSE, message = "Unable to build comparison dataset for meta-regression", summary = NULL, 
            table = NULL))
    }
    pair_df <- pair_df[is.finite(pair_df$TE) & is.finite(pair_df$seTE) & nzchar(pair_df$treat1) & nzchar(pair_df$treat2) & 
        nzchar(pair_df$studlab), , drop = FALSE]
    if (nrow(pair_df) < 2L) {
        return(list(requested = TRUE, ok = FALSE, message = "Insufficient comparisons for meta-regression (<2)", summary = NULL, 
            table = NULL))
    }
    if (!requireNamespace("metafor", quietly = TRUE)) {
        return(list(requested = TRUE, ok = FALSE, message = "Dependency package metafor is unavailable; meta-regression cannot run", 
            summary = NULL, table = NULL))
    }
    cov_lookup <- meta_reg_df$covariate
    names(cov_lookup) <- as.character(meta_reg_df$studyid)
    cov_all <- cov_lookup[match(as.character(pair_df$studlab), names(cov_lookup))]
    keep <- !is.na(cov_all) & nzchar(trimws(as.character(cov_all)))
    if (!any(keep)) {
        return(list(requested = TRUE, ok = FALSE, message = "No matched covariate values for the current endpoint", summary = NULL, 
            table = NULL))
    }
    dat <- pair_df[keep, , drop = FALSE]
    dat$covariate_raw <- as.character(cov_all[keep])
    dat$comparison <- factor(paste(dat$treat1, dat$treat2, sep = " vs "))
    cov_num <- suppressWarnings(as.numeric(dat$covariate_raw))
    cov_is_numeric <- all(is.finite(cov_num))
    if (cov_is_numeric) {
        dat$covariate <- cov_num
        cov_level_count <- length(unique(dat$covariate))
    }
    else {
        dat$covariate <- factor(dat$covariate_raw)
        cov_level_count <- nlevels(dat$covariate)
    }
    if (cov_level_count < 2L) {
        return(list(requested = TRUE, ok = FALSE, message = "Covariate has no variability for this endpoint (single level)", 
            summary = NULL, table = NULL))
    }
    if (dplyr::n_distinct(dat$studlab) < 2L) {
        return(list(requested = TRUE, ok = FALSE, message = "Insufficient studies for meta-regression (<2)", summary = NULL, 
            table = NULL))
    }
    mm <- model.matrix(~0 + comparison + covariate, data = dat)
    if (ncol(mm)) {
        mm_keep <- apply(mm, 2, function(z) {
            z <- as.numeric(z)
            any(is.finite(z)) && stats::var(z, na.rm = TRUE) > 0
        })
        mm <- mm[, mm_keep, drop = FALSE]
    }
    if (!ncol(mm)) {
        return(list(requested = TRUE, ok = FALSE, message = "Meta-regression design matrix is empty (no estimable covariate/comparison terms)", 
            summary = NULL, table = NULL))
    }
    if (mtype == "fixed") {
        mr <- tryCatch(metafor::rma.uni(yi = dat$TE, vi = dat$seTE^2, mods = mm, data = dat, method = "FE"), error = function(e) e)
        fit_method <- "metafor::rma.uni (fixed effect)"
    }
    else {
        mr <- tryCatch(metafor::rma.mv(yi = dat$TE, V = dat$seTE^2, mods = mm, random = ~1 | studlab, data = dat, method = "REML"), 
            error = function(e) e)
        fit_method <- "metafor::rma.mv (random effects)"
    }
    if (inherits(mr, "error")) {
        return(list(requested = TRUE, ok = FALSE, message = paste0(fit_method, " fitting failed: ", conditionMessage(mr)), 
            summary = NULL, table = NULL))
    }
    coef_tbl <- tryCatch({
        res <- as.data.frame(coef(summary(mr)), stringsAsFactors = FALSE)
        if (!nrow(res)) {
            NULL
        }
        else {
            res$term <- rownames(res)
            est_col <- .first_existing_col(res, c("estimate", "Estimate", "coef", "b"))
            low_col <- .first_existing_col(res, c("ci.lb", "lower", "lower.ci"))
            upp_col <- .first_existing_col(res, c("ci.ub", "upper", "upper.ci"))
            p_col <- .first_existing_col(res, c("pval", "p", "Pr(>|z|)", "Pr(>|t|)"))
            if (any(is.na(c(est_col, low_col, upp_col, p_col)))) {
                NULL
            }
            else {
                keep_term <- grepl("^covariate", as.character(res$term))
                res <- res[keep_term, , drop = FALSE]
                if (!nrow(res)) {
                  NULL
                }
                else {
                  if (cov_is_numeric) {
                    factor_label <- rep(as.character(meta_reg_var), nrow(res))
                  }
                  else {
                    lvl <- sub("^covariate", "", as.character(res$term))
                    factor_label <- ifelse(nzchar(lvl), paste0(as.character(meta_reg_var), " [", lvl, "]"), as.character(meta_reg_var))
                  }
                  data.frame(Factors = factor_label, Coefficient = as.numeric(res[[est_col]]), `95% confidence interval` = paste0(.format_relative_num(as.numeric(res[[low_col]]), 
                    digits = 2L), ", ", .format_relative_num(as.numeric(res[[upp_col]]), digits = 2L)), `P value` = as.numeric(res[[p_col]]), 
                    stringsAsFactors = FALSE, check.names = FALSE)
                }
            }
        }
    }, error = function(e) NULL)
    if (!is.null(mr)) {
        coef_names <- tryCatch(rownames(coef(summary(mr))), error = function(e) character(0))
        has_cov_term <- any(grepl("^covariate", coef_names))
    }
    else {
        has_cov_term <- FALSE
    }
    if (is.null(coef_tbl) || !nrow(coef_tbl)) {
        reason <- if (!has_cov_term) {
            "Meta-regression ran, but covariate effects were not estimable for this endpoint (possibly due to collinearity or sparse data)"
        }
        else {
            "Meta-regression ran, but coefficients could not be extracted"
        }
        return(list(requested = TRUE, ok = FALSE, message = reason, summary = NULL, table = NULL))
    }
    summary_tbl <- data.frame(metric = c("covariate", "method", "n_comparisons", "n_studies"), value = c(as.character(meta_reg_var), 
        fit_method, as.character(nrow(dat)), as.character(length(unique(as.character(dat$studlab))))), stringsAsFactors = FALSE)
    list(requested = TRUE, ok = TRUE, message = "ok", summary = summary_tbl, table = coef_tbl)
}

.run_meta_regression_multi <- function(mode, pw, DT, sm, reference_id, mtype = "random", meta_reg_var = NULL, meta_reg_df = NULL) {
    mtype <- match.arg(mtype, c("fixed", "random"))
    vars <- .normalize_meta_reg_vars(meta_reg_var)
    if (!length(vars)) {
        return(list(requested = FALSE, ok = FALSE, message = "Not enabled", summary = NULL, table = NULL, n_requested = 0L, 
            n_ok = 0L))
    }
    detail <- vector("list", length(vars))
    names(detail) <- vars
    summary_rows <- list()
    coef_rows <- list()
    for (v in vars) {
        df_v <- NULL
        if (is.list(meta_reg_df) && !is.data.frame(meta_reg_df)) {
            df_v <- meta_reg_df[[v]]
            if (is.null(df_v)) 
                df_v <- data.frame(studyid = character(0), covariate = character(0), stringsAsFactors = FALSE)
        }
        else if (is.data.frame(meta_reg_df)) {
            df_v <- meta_reg_df
        }
        res <- .run_meta_regression(mode = mode, pw = pw, DT = DT, sm = sm, reference_id = reference_id, mtype = mtype, meta_reg_var = v, 
            meta_reg_df = df_v)
        detail[[v]] <- res
        srow <- data.frame(covariate = v, status = if (!isTRUE(res$requested)) 
            "off"
        else if (isTRUE(res$ok)) 
            "ok"
        else "skipped", reason = if (isTRUE(res$ok)) 
            ""
        else as.character(res$message), method = "", n_comparisons = "", n_studies = "", stringsAsFactors = FALSE)
        if (!is.null(res$summary) && nrow(res$summary)) {
            ssv <- setNames(as.character(res$summary$value), as.character(res$summary$metric))
            if (!is.na(ssv[["method"]])) 
                srow$method <- ssv[["method"]]
            if (!is.na(ssv[["n_comparisons"]])) 
                srow$n_comparisons <- ssv[["n_comparisons"]]
            if (!is.na(ssv[["n_studies"]])) 
                srow$n_studies <- ssv[["n_studies"]]
        }
        summary_rows[[length(summary_rows) + 1L]] <- srow
        if (isTRUE(res$ok) && !is.null(res$table) && nrow(res$table)) {
            tb <- res$table
            tb$Covariate <- v
            tb$Status <- "ok"
            tb$Reason <- ""
            tb <- tb[, c("Covariate", "Factors", "Coefficient", "95% confidence interval", "P value", "Status", "Reason"), 
                drop = FALSE]
            coef_rows[[length(coef_rows) + 1L]] <- tb
        }
        else {
            coef_rows[[length(coef_rows) + 1L]] <- data.frame(Covariate = v, Factors = "(not estimable)", Coefficient = NA_real_, 
                `95% confidence interval` = NA_character_, `P value` = NA_real_, Status = "skipped", Reason = as.character(res$message), 
                stringsAsFactors = FALSE, check.names = FALSE)
        }
    }
    summary_tbl <- if (length(summary_rows)) 
        do.call(rbind, summary_rows)
    else NULL
    coef_tbl <- if (length(coef_rows)) 
        do.call(rbind, coef_rows)
    else NULL
    n_ok <- sum(vapply(detail, function(x) isTRUE(x$ok), logical(1)))
    msg <- if (n_ok == length(vars)) {
        "ok"
    }
    else if (n_ok > 0L) {
        paste0("Partially successful (", n_ok, "/", length(vars), ")")
    }
    else {
        "No covariates were successfully modeled"
    }
    list(requested = TRUE, ok = (n_ok == length(vars)), message = msg, summary = summary_tbl, table = coef_tbl, n_requested = length(vars), 
        n_ok = n_ok, details = detail)
}

.meta_reg_status_text <- function(meta_reg) {
    if (is.null(meta_reg) || !isTRUE(meta_reg$requested)) 
        return("off")
    if (isTRUE(meta_reg$ok)) 
        return("ok")
    n_ok <- if (!is.null(meta_reg$n_ok)) 
        as.integer(meta_reg$n_ok)
    else NA_integer_
    n_req <- if (!is.null(meta_reg$n_requested)) 
        as.integer(meta_reg$n_requested)
    else NA_integer_
    if (is.finite(n_ok) && is.finite(n_req) && n_req > 0L && n_ok > 0L) {
        return(paste0("partial: ", n_ok, "/", n_req, " ok"))
    }
    paste0("skipped: ", as.character(meta_reg$message))
}

.save_meta_regression <- function(meta_reg, out_dir, outcome) {
    if (is.null(meta_reg) || !isTRUE(meta_reg$requested)) 
        return(invisible(NULL))
    f <- .result_path(out_dir, outcome, "meta_regression", "xlsx")
    keep_cols <- c("Endpoint", "Covariate", "Coefficient", "95% confidence interval", "P value")
    coef_tbl <- meta_reg$table
    if (is.null(coef_tbl) || !is.data.frame(coef_tbl) || !nrow(coef_tbl)) {
        coef_tbl <- data.frame(Endpoint = character(0), Covariate = character(0), Coefficient = numeric(0), `95% confidence interval` = character(0), 
            `P value` = numeric(0), check.names = FALSE, stringsAsFactors = FALSE)
    }
    else {
        if (!"Covariate" %in% names(coef_tbl)) {
            coef_tbl$Covariate <- NA_character_
        }
        coef_tbl$Endpoint <- as.character(outcome)
        miss <- setdiff(keep_cols, names(coef_tbl))
        if (length(miss)) {
            for (m in miss) coef_tbl[[m]] <- NA
        }
        coef_tbl <- coef_tbl[, keep_cols, drop = FALSE]
    }
    .write_xlsx_safe(list(coefficients = coef_tbl), f)
    invisible(f)
}

.parse_ci_limits <- function(ci_text) {
    x <- as.character(ci_text)
    out <- matrix(NA_real_, nrow = length(x), ncol = 2L)
    if (!length(x)) 
        return(out)
    for (i in seq_along(x)) {
        nums <- stringr::str_extract_all(x[[i]], "[-+]?[0-9]*\\.?[0-9]+(?:[eE][-+]?[0-9]+)?")[[1]]
        nums <- suppressWarnings(as.numeric(nums))
        nums <- nums[is.finite(nums)]
        if (length(nums) >= 2L) {
            out[i, 1] <- nums[[1]]
            out[i, 2] <- nums[[2]]
        }
    }
    out
}

.save_meta_regression_forest <- function(meta_reg, out_dir, outcome) {
    if (is.null(meta_reg) || !isTRUE(meta_reg$requested)) 
        return(invisible(NULL))
    tbl <- meta_reg$table
    need <- c("Factors", "Coefficient", "95% confidence interval", "P value")
    if (is.null(tbl) || !is.data.frame(tbl) || !nrow(tbl) || !all(need %in% names(tbl))) {
        return(invisible(NULL))
    }
    ci <- .parse_ci_limits(tbl[["95% confidence interval"]])
    plot_df <- data.frame(factor = as.character(tbl[["Factors"]]), est = suppressWarnings(as.numeric(tbl[["Coefficient"]])), 
        lcl = ci[, 1], ucl = ci[, 2], p = suppressWarnings(as.numeric(tbl[["P value"]])), stringsAsFactors = FALSE)
    plot_df <- plot_df[!is.na(plot_df$factor) & nzchar(trimws(plot_df$factor)) & is.finite(plot_df$est) & is.finite(plot_df$lcl) & 
        is.finite(plot_df$ucl), , drop = FALSE]
    if (!nrow(plot_df)) 
        return(invisible(NULL))
    plot_df$ci_text <- sprintf("%.2f (%.2f, %.2f)", plot_df$est, plot_df$lcl, plot_df$ucl)
    plot_df$p_text <- ifelse(is.finite(plot_df$p), sprintf("%.3f", plot_df$p), "NA")
    plot_df <- plot_df[rev(seq_len(nrow(plot_df))), , drop = FALSE]
    plot_df$y_id <- seq_len(nrow(plot_df))
    x_min <- min(c(plot_df$lcl, 0), na.rm = TRUE)
    x_max <- max(c(plot_df$ucl, 0), na.rm = TRUE)
    span <- x_max - x_min
    if (!is.finite(span) || span <= 0) 
        span <- 1
    pad <- max(0.1, span * 0.12)
    x_ci <- x_min - pad * 1.2
    x_p <- x_max + pad * 1
    x_limits <- c(x_min - pad * 1.8, x_max + pad * 1.8)
    header_y <- nrow(plot_df) + 0.75
    h <- max(4, 1.8 + 0.42 * nrow(plot_df))
    f <- .result_path(out_dir, outcome, "meta_regression_forest", "pdf")
    close_device <- .open_result_plot(f, width = 11, height = h)
    on.exit(if (close_device) grDevices::dev.off(), add = TRUE)
    print(ggplot2::ggplot(plot_df, ggplot2::aes(x = est, y = y_id)) + ggplot2::geom_vline(xintercept = 0, color = "#5b5b5b", 
        linewidth = 0.7) + ggplot2::geom_errorbarh(ggplot2::aes(xmin = lcl, xmax = ucl), height = 0.22, color = "#5cc8be", 
        linewidth = 0.9) + ggplot2::geom_point(color = "#2ea89b", size = 2.6) + ggplot2::geom_text(ggplot2::aes(x = x_ci, 
        label = ci_text), hjust = 0, size = 3.3, color = "#333333") + ggplot2::geom_text(ggplot2::aes(x = x_p, label = p_text), 
        hjust = 0, size = 3.3, color = "#333333") + ggplot2::annotate("text", x = x_ci, y = header_y, label = "Coefficient (95% CI)", 
        hjust = 0, fontface = "bold", size = 3.4) + ggplot2::annotate("text", x = x_p, y = header_y, label = "P value", hjust = 0, 
        fontface = "bold", size = 3.4) + ggplot2::scale_y_continuous(breaks = plot_df$y_id, labels = plot_df$factor, expand = ggplot2::expansion(mult = c(0.02, 
        0.14))) + ggplot2::coord_cartesian(xlim = x_limits, clip = "off") + ggplot2::labs(title = paste0(outcome, " - Meta-regression Forest Plot"), 
        x = "Coefficient", y = NULL) + ggplot2::theme_minimal(base_size = 11) + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(), 
        panel.grid.minor = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank(), axis.text.y = ggplot2::element_text(hjust = 0), 
        plot.title = ggplot2::element_text(face = "bold"), plot.margin = ggplot2::margin(8, 130, 8, 20)))
    invisible(f)
}

.plot_network_pdf <- function(DT, treatment1, network1, pdf_path, outcome = "") {
    trt_size <- stats::aggregate(DT$sampleSize, by = list(DT$trtid), FUN = sum, na.rm = TRUE)
    colnames(trt_size) <- c("trtid", "x")
    nodes <- merge(trt_size, treatment1, by.x = "trtid", by.y = "id")
    nodes$label <- stringr::str_c(nodes$description, " (n=", nodes$x, ")")
    nodes$audience.size <- nodes$x
    links3 <- summary(network1)$`Studies per treatment comparison`
    net <- igraph::graph_from_data_frame(d = links3, vertices = nodes, directed = FALSE)
    E(net)$arrow.mode <- 0
    E(net)$width <- pmax(1, pmin(8, E(net)$nr * 1.2))
    scaled_size <- sqrt(pmax(1, as.numeric(nodes$audience.size)))
    if (length(unique(scaled_size)) > 1L) {
        vertex_size <- as.numeric(scales::rescale(scaled_size, to = c(18, 36)))
    }
    else {
        vertex_size <- rep(26, length(scaled_size))
    }
    lay <- igraph::layout_in_circle(net)
    lab.locs <- atan2(lay[, 2], lay[, 1])
    net_plot_args <- list(x = net, vertex.color = "#9D7DBD", vertex.frame.color = "#9D7DBD", vertex.label.color = "black", 
        vertex.label = nodes$label, vertex.label.cex = 0.75, vertex.label.font = 1, vertex.size = vertex_size, vertex.label.dist = 0.9, 
        vertex.label.degree = lab.locs, edge.color = "#CC0066", edge.label = links3$nr, edge.label.color = "black", edge.label.cex = 0.9, 
        edge.label.font = 1, edge.arrow.size = 0, edge.arrow.width = 1, main = if (nzchar(outcome)) paste0("Network Plot: ", 
            outcome) else "Network Plot")
    close_device <- .open_result_plot(pdf_path, width = 10, height = 8)
    old_par <- if (!close_device) graphics::par(no.readonly = TRUE)
    on.exit(if (close_device) grDevices::dev.off() else graphics::par(old_par), add = TRUE)
    graphics::par(mar = c(1, 1, 3, 1))
    do.call(plot, c(net_plot_args, list(layout = lay)))
}

.plot_convergence_pdf <- function(result.ran, pdf_path, outcome = "") {
    close_device <- .open_result_plot(pdf_path, width = 12, height = 9)
    old_par <- if (!close_device) graphics::par(no.readonly = TRUE)
    on.exit(if (close_device) grDevices::dev.off() else graphics::par(old_par), add = TRUE)
    tryCatch(plot(result.ran), error = function(e) {
        plot.new()
        text(0.5, 0.5, conditionMessage(e), cex = 0.85)
    })
}

.parse_nodesplit_section <- function(lines, title, next_marker) {
    start_idx <- grep(title, lines, fixed = TRUE)
    if (!length(start_idx)) 
        return(data.frame())
    next_idx <- grep(next_marker, lines, fixed = TRUE)
    next_idx <- next_idx[next_idx > start_idx[[1]]]
    if (!length(next_idx)) 
        return(data.frame())
    block <- lines[(start_idx[[1]] + 1):(next_idx[[1]] - 1)]
    block <- block[nzchar(trimws(block))]
    header_idx <- grep("^comparison[[:space:]]+k[[:space:]]+prop", trimws(block))
    if (!length(header_idx)) 
        return(data.frame())
    block <- block[header_idx[[1]]:length(block)]
    if (length(block) <= 1) 
        return(data.frame())
    utils::read.table(text = paste(block, collapse = "\n"), header = TRUE, check.names = FALSE, stringsAsFactors = FALSE)
}

.run_nodesplit <- function(network1, mtype, n.adapt = 5000, n.iter = 20000, thin = 1, treatment1 = NULL, mode = NULL, measure = NULL, 
    DT = NULL, outcome = "", reference_id = NULL) {
    out <- list(ok = FALSE, table = NULL, message = "", engine = "gemtc")
    sm <- toupper(as.character(measure)[1])
    use_netmeta <- TRUE
    if (use_netmeta) {
        out$engine <- "netmeta"
        tryCatch({
            {
                required <- c("studyid", "trtid", "responders", "sampleSize")
                missing <- setdiff(required, names(DT))
                if (length(missing)) {
                  stop("Missing node-splitting data columns: ", paste(missing, collapse = ", "))
                }
                dat <- data.frame(study = as.character(DT$studyid), treatment = .normalize_trt_id(DT$trtid), responders = as.numeric(DT$responders), 
                  sampleSize = as.numeric(DT$sampleSize), stringsAsFactors = FALSE)
                if (anyNA(dat) || any(!is.finite(dat$responders)) || any(!is.finite(dat$sampleSize))) {
                  stop("Node-splitting input contains missing or non-finite values")
                }
                dat$treatment <- factor(dat$treatment)
                pw <- meta::pairwise(treat = treatment, event = responders, n = sampleSize, studlab = study, data = dat, 
                  sm = sm)
            }
            reference_group <- .normalize_trt_id(reference_id)
            available_treatments <- unique(c(as.character(pw$treat1), as.character(pw$treat2)))
            if (length(reference_group) != 1L || is.na(reference_group) || !reference_group %in% available_treatments) {
                stop("The selected reference treatment is not present in the node-splitting data")
            }
            net <- netmeta::netmeta(TE = TE, seTE = seTE, treat1 = treat1, treat2 = treat2, studlab = studlab, data = pw, 
                sm = sm, random = TRUE, reference.group = reference_group)
            ns <- netmeta::netsplit(net)
            print_lines <- capture.output(print(ns))
            common_df <- .parse_nodesplit_section(print_lines, "Common effects model:", "Random effects model:")
            random_df <- .parse_nodesplit_section(print_lines, "Random effects model:", "Legend:")
            selected_df <- if (identical(mtype, "fixed")) 
                common_df
            else random_df
            if (!nrow(selected_df)) {
                stop("netmeta::netsplit returned no valid node-splitting rows")
            }
            label_comparisons <- function(tab) {
                if (!"comparison" %in% names(tab)) 
                  return(tab)
                parts <- strsplit(as.character(tab$comparison), ":", fixed = TRUE)
                tab$comparison <- vapply(parts, function(pair) {
                  if (length(pair) != 2L) 
                    return(paste(pair, collapse = ":"))
                  labels <- .id_to_description(pair, treatment1)
                  paste(labels, collapse = ":")
                }, character(1))
                tab
            }
            common_df <- label_comparisons(common_df)
            random_df <- label_comparisons(random_df)
            selected_df <- label_comparisons(selected_df)
            common_df$endpoint <- outcome
            common_df$model <- "fixed"
            random_df$endpoint <- outcome
            random_df$model <- "random"
            selected_df$endpoint <- outcome
            selected_df$model <- if (identical(mtype, "fixed")) 
                "fixed"
            else "random"
            out$ok <- TRUE
            out$table <- selected_df
            out$common_table <- common_df
            out$random_table <- random_df
            out$message <- paste0("netmeta::netsplit (back-calculation; sm=", sm, ")")
        }, error = function(e) out$message <<- conditionMessage(e))
        return(out)
    }
    tryCatch({
        comps <- gemtc::mtc.nodesplit.comparisons(network1)
        if (is.null(comps) || !nrow(comps)) {
            out$message <- "No splittable direct/indirect comparisons"
            return(out)
        }
        ns <- list()
        for (comparison_index in seq_len(nrow(comps))) {
            t1 <- as.character(comps$t1[comparison_index])
            t2 <- as.character(comps$t2[comparison_index])
            split_seed <- .derive_nma_seed(.NMA_GLOBAL_SEED, comparison_index)
            set.seed(split_seed)
            split_model <- gemtc::mtc.model(network1, type = "nodesplit", t1 = t1, t2 = t2, linearModel = mtype)
            param_name <- paste("d", t1, t2, sep = ".")
            ns[[param_name]] <- .run_gemtc_mcmc(split_model, n.adapt, n.iter, thin, seed = split_seed)
        }
        consistency_seed <- .derive_nma_seed(.NMA_GLOBAL_SEED, nrow(comps) + 1L)
        set.seed(consistency_seed)
        consistency_model <- gemtc::mtc.model(network1, type = "consistency", linearModel = mtype)
        ns$consistency <- .run_gemtc_mcmc(consistency_model, n.adapt, n.iter, thin, seed = consistency_seed)
        class(ns) <- "mtc.nodesplit"
        ns_sum <- summary(ns)
        dir_df <- as.data.frame(ns_sum$dir.effect)
        ind_df <- as.data.frame(ns_sum$ind.effect)
        stat <- function(df, current_name, legacy_name) {
            column <- if (current_name %in% names(df)) 
                current_name
            else legacy_name
            if (!column %in% names(df)) {
                stop("Unexpected node-splitting summary columns: ", paste(names(df), collapse = ", "))
            }
            suppressWarnings(as.numeric(as.character(df[[column]])))
        }
        p_vals <- ns_sum$p.value
        if (is.data.frame(p_vals)) 
            p_vals <- p_vals$p
        if (is.null(p_vals)) 
            p_vals <- ns_sum$p.values
        if (is.null(p_vals)) 
            stop("Node-splitting summary has no p-values")
        p_vals <- suppressWarnings(as.numeric(as.character(p_vals)))
        t1_label <- if (is.null(treatment1)) 
            as.character(dir_df$t1)
        else {
            .id_to_description(as.character(dir_df$t1), treatment1)
        }
        t2_label <- if (is.null(treatment1)) 
            as.character(dir_df$t2)
        else {
            .id_to_description(as.character(dir_df$t2), treatment1)
        }
        tab <- data.frame(comparison = paste(t1_label, "vs", t2_label), direct.median = round(stat(dir_df, "pe", "50%"), 
            3), direct.lower = round(stat(dir_df, "ci.l", "2.5%"), 3), direct.upper = round(stat(dir_df, "ci.u", "97.5%"), 
            3), indirect.median = round(stat(ind_df, "pe", "50%"), 3), indirect.lower = round(stat(ind_df, "ci.l", "2.5%"), 
            3), indirect.upper = round(stat(ind_df, "ci.u", "97.5%"), 3), p.value = round(p_vals, 3), stringsAsFactors = FALSE)
        out$ok <- TRUE
        out$table <- tab
        out$message <- "gemtc nodesplit"
    }, error = function(e) out$message <<- conditionMessage(e))
    out
}

.run_heterogeneity_test <- function(network1, mtype, mode, measure, result_selected, model_priors = NULL, n.adapt = 5000, 
    n.iter = 20000, thin = 1) {
    other_type <- if (mtype == "random") 
        "fixed"
    else "random"
    dic_sel <- tryCatch({
        d <- summary(result_selected)$DIC
        list(DIC = round(d["DIC"], 2), Dbar = round(d["Dbar"], 2), pD = round(d["pD"], 2))
    }, error = function(e) {
        warning("Failed to calculate selected-model DIC: ", conditionMessage(e), call. = FALSE)
        list(DIC = NA_real_, Dbar = NA_real_, pD = NA_real_)
    })
    dic_other <- list(DIC = NA_real_, Dbar = NA_real_, pD = NA_real_)
    result_other <- NULL
    tryCatch({
        model_other <- .fit_gemtc_model(network1, other_type, mode, measure = measure, model_priors = model_priors)
        result_other <- .run_gemtc_mcmc(model_other, n.adapt, n.iter, thin)
        d <- summary(result_other)$DIC
        dic_other <- list(DIC = round(d["DIC"], 2), Dbar = round(d["Dbar"], 2), pD = round(d["pD"], 2))
    }, error = function(e) {
        warning("Failed to calculate comparison-model DIC: ", conditionMessage(e), call. = FALSE)
    })
    if (mtype == "random") {
        dic_random <- dic_sel
        result_random <- result_selected
        dic_fixed <- dic_other
    }
    else {
        dic_fixed <- dic_sel
        dic_random <- dic_other
        result_random <- result_other
    }
    tau_med <- tau_lo <- tau_hi <- NA_real_
    if (!is.null(result_random)) {
        tryCatch({
            q <- summary(result_random)$summaries$quantiles
            tau_med <- round(q["sd.d", "50%"], 3)
            tau_lo <- round(q["sd.d", "2.5%"], 3)
            tau_hi <- round(q["sd.d", "97.5%"], 3)
        }, error = function(e) {
            warning("Failed to calculate heterogeneity interval: ", conditionMessage(e), call. = FALSE)
        })
    }
    delta <- tryCatch(as.numeric(dic_fixed$DIC) - as.numeric(dic_random$DIC), error = function(e) NA_real_)
    data.frame(DIC_fixed = dic_fixed$DIC, DIC_random = dic_random$DIC, delta_DIC_fixed_minus_random = round(delta, 2), tau_median = tau_med, 
        tau_lower_95CrI = tau_lo, tau_upper_95CrI = tau_hi, stringsAsFactors = FALSE)
}

.derive_anohe_rng_seed <- function(base_seed, stream_id) {
    seed <- suppressWarnings(as.integer(base_seed)[1])
    if (!is.finite(seed) || is.na(seed) || seed < 0L) {
        stop("ANOHE base seed must be a non-negative integer.")
    }
    stream <- suppressWarnings(as.integer(stream_id)[1])
    if (!is.finite(stream) || is.na(stream) || stream < 0L) {
        stop("ANOHE stream ID must be a non-negative integer.")
    }
    seed_offset <- if (seed == 0L) {
        as.double(.Machine$integer.max) - 2
    }
    else {
        as.double(seed) - 1
    }
    as.integer(((seed_offset + as.double(stream) * 104729)%%(.Machine$integer.max - 1)) + 1)
}

.run_anohe_model_seeded <- function(network1, type, base_seed, stage, n.adapt, n.iter, thin) {
    stage_seed <- .derive_anohe_rng_seed(base_seed, stage)
    set.seed(stage_seed)
    model <- gemtc::mtc.model(network1, type = type)
    n_chains <- length(model$inits)
    chain_seeds <- {
        set.seed(stage_seed)
        sample.int(.Machine$integer.max, size = n_chains)
    }
    rng_names <- c("base::Wichmann-Hill", "base::Marsaglia-Multicarry", "base::Super-Duper", "base::Mersenne-Twister")
    if (n_chains > length(rng_names)) {
        stop("ANOHE supports at most four JAGS chains with the configured RNGs.")
    }
    model$inits <- mapply(c, model$inits, lapply(seq_len(n_chains), function(chain) {
        list(.RNG.name = rng_names[chain], .RNG.seed = chain_seeds[chain])
    }), SIMPLIFY = FALSE)
    gemtc::mtc.run(model, n.adapt = n.adapt, n.iter = n.iter, thin = thin)
}

.run_anohe_seeded <- function(network1, seed, n.adapt, n.iter, thin) {
    network1 <- gemtc:::fix.network(network1)
    result.use <- .run_anohe_model_seeded(network1, "use", seed, 1L, n.adapt, n.iter, thin)
    network.decomp <- gemtc:::decompose.network(network1, result = result.use)
    result.ume <- .run_anohe_model_seeded(network.decomp, "ume", seed, 2L, n.adapt, n.iter, thin)
    result.cons <- .run_anohe_model_seeded(network1, "consistency", seed, 3L, n.adapt, n.iter, thin)
    structure(list(result.cons = result.cons, result.ume = result.ume, result.use = result.use), class = "mtc.anohe")
}

.run_anohe_global_i2 <- function(network1, outcome) {
    anohe_seed <- suppressWarnings(as.integer(.NMA_GLOBAL_SEED)[1])
    if (!is.finite(anohe_seed) || is.na(anohe_seed) || anohe_seed < 1L) {
        anohe_seed <- 9999L
    }
    result.anohe <- tryCatch(.run_anohe_seeded(network1, seed = anohe_seed, n.adapt = 1000, n.iter = 5000, thin = 1), error = function(e) {
        stop("ANOHE failed for endpoint '", outcome, "': ", conditionMessage(e), call. = FALSE)
    })
    summary.anohe <- tryCatch(summary(result.anohe), error = function(e) {
        stop("ANOHE summary failed for endpoint '", outcome, "': ", conditionMessage(e), call. = FALSE)
    })
    i2 <- summary.anohe$isquared.glob$i2.cons
    if (length(i2) != 1L || !is.finite(i2)) {
        stop("ANOHE global consistency I2 is not estimable for endpoint '", outcome, "'.", call. = FALSE)
    }
    round(as.numeric(i2)/100, 2)
}

.plot_rank_heatmap <- function(ranks, treatment1, pdf_path, outcome = "", sorted_ids = NULL) {
    trt <- .treatment_lookup(treatment1)
    r <- .rank_probabilities_wide_df(ranks, treatment1, digits = 2L)
    df1 <- merge(trt, r, by.x = "id", by.y = "treatment", all.y = TRUE)
    if (!nrow(df1)) 
        return(invisible(NULL))
    if (!is.null(sorted_ids) && length(sorted_ids)) {
        ord <- unique(.normalize_trt_id(sorted_ids))
        ord <- ord[ord %in% df1$id]
        if (length(ord)) {
            df1 <- df1[match(ord, df1$id), , drop = FALSE]
        }
    }
    rank_cols <- setdiff(names(df1), c("id", "description", "treatment", "trtname"))
    df2 <- df1[, rank_cols, drop = FALSE]
    rownames(df2) <- df1$description
    df4 <- round(df2, 2)
    df5 <- t(apply(df4, 1, rank))
    df6 <- t(apply(df4, 1, sprintf, fmt = "%1.2f"))
    xx1 <- t(apply(df5, 1, function(x) replace(x, x == min(x), 0)))
    hm <- pheatmap::pheatmap(xx1, color = colorRampPalette(rev(RColorBrewer::brewer.pal(10, "RdYlBu")[2:7]))(20), scale = "none", 
        cluster_cols = FALSE, cluster_rows = FALSE, display_numbers = df6, fontsize = 10, fontsize_row = 10, fontsize_col = 10, 
        border = FALSE, number_color = "black", legend = FALSE, angle_col = 270, silent = TRUE)
    close_device <- .open_result_plot(pdf_path, width = 11, height = 8)
    on.exit(if (close_device) grDevices::dev.off(), add = TRUE)
    grid::grid.newpage()
    grid::grid.draw(hm$gtable)
    invisible(pdf_path)
}

.ranks_long_df <- function(ranks, treatment1, cumulative = FALSE) {
    prob_mat <- .ranks_as_numeric_matrix(ranks)
    nr <- nrow(prob_mat)
    nc <- ncol(prob_mat)
    rn <- .normalize_trt_id(rownames(prob_mat))
    cn <- colnames(prob_mat)
    if (is.null(cn) || length(cn) != nc) {
        cn <- as.character(seq_len(nc))
    }
    colnames(prob_mat) <- cn
    rownames(prob_mat) <- rn
    if (cumulative) 
        prob_mat <- t(apply(prob_mat, 1, cumsum))
    cum_df <- as.data.frame(prob_mat, stringsAsFactors = FALSE)
    cum_df$treatment <- rn
    treatments <- .treatment_lookup(treatment1)
    cum_df %>% tidyr::pivot_longer(cols = -treatment, names_to = "rank", values_to = "prob") %>% dplyr::mutate(rank = suppressWarnings(as.numeric(sub(".*?([0-9]+).*", 
        "\\1", as.character(rank))))) %>% dplyr::left_join(treatments, by = c(treatment = "id"))
}

.plot_rank_curves_pdf <- function(ranks, treatment1, pdf_path, cumulative = TRUE, outcome = "", sorted_ids = NULL) {
    long_df <- .ranks_long_df(ranks, treatment1, cumulative = cumulative)
    color_map <- .trt_colors_for_ids(unique(long_df$treatment))
    if (!is.null(sorted_ids) && length(sorted_ids) && "description" %in% names(long_df)) {
        trt <- .treatment_lookup(treatment1)
        ord_desc <- trt$description[match(.normalize_trt_id(sorted_ids), trt$id)]
        ord_desc <- ord_desc[!is.na(ord_desc)]
        long_df$description <- factor(long_df$description, levels = ord_desc)
        long_df <- long_df[order(long_df$description, long_df$rank), , drop = FALSE]
    }
    trts <- unique(long_df$description)
    if (!length(trts)) 
        return(invisible(NULL))
    plots <- lapply(trts, function(trtname) {
        sub <- long_df %>% dplyr::filter(description == trtname)
        tid <- as.character(sub$treatment[1])
        col_line <- unname(color_map[tid])
        if (is.na(col_line) || !nzchar(col_line)) 
            col_line <- "steelblue"
        max_rank <- suppressWarnings(max(sub$rank, na.rm = TRUE))
        if (!is.finite(max_rank) || max_rank < 1L) {
            max_rank <- max(length(unique(sub$rank)), 1L)
        }
        p <- ggplot2::ggplot(sub, ggplot2::aes(x = rank, y = prob)) + ggplot2::geom_line(color = col_line, linewidth = 1) + 
            ggplot2::geom_point(color = col_line, size = 1.5) + ggplot2::labs(title = trtname, x = "", y = "") + ggplot2::theme_bw() + 
            ggplot2::theme(plot.title = ggplot2::element_text(size = 10), panel.grid.major.x = ggplot2::element_blank(), 
                panel.grid.minor.x = ggplot2::element_blank(), panel.grid.minor.y = ggplot2::element_blank())
        p <- p + ggplot2::scale_x_continuous(limits = c(1, max_rank), breaks = seq_len(max_rank)) + ggplot2::scale_y_continuous(limits = c(0, 
            1), breaks = seq(0, 1, by = 0.1))
        p
    })
    mrg <- gridExtra::arrangeGrob(grobs = plots, ncol = 3, nrow = ceiling(length(plots)/3), top = if (cumulative) 
        "Cumulative rank probability"
    else "Rank probability", bottom = "Rank", left = if (cumulative) 
        "Cumulative probability"
    else "Probability")
    .show_or_save_plot(mrg, pdf_path, width = 297, height = 210)
}

.plot_cumulative_rank_overlay_pdf <- function(ranks, treatment1, pdf_path, outcome = "", sorted_ids = NULL) {
    long_df <- .ranks_long_df(ranks, treatment1, cumulative = TRUE)
    if (!nrow(long_df)) 
        return(invisible(NULL))
    trt <- .treatment_lookup(treatment1)
    long_df$treatment <- .normalize_trt_id(long_df$treatment)
    all_ids <- .normalize_trt_id(trt$id)
    present_ids <- unique(long_df$treatment)
    legend_ids <- if (!is.null(sorted_ids) && length(sorted_ids)) {
        .normalize_trt_id(sorted_ids)
    }
    else {
        all_ids
    }
    legend_ids <- legend_ids[legend_ids %in% present_ids]
    if (!length(legend_ids)) 
        legend_ids <- sort(unique(present_ids))
    color_map_all <- .trt_colors_for_ids(all_ids)
    legend_colors <- color_map_all[legend_ids]
    legend_labels <- trt$description[match(legend_ids, all_ids)]
    legend_labels[is.na(legend_labels) | !nzchar(legend_labels)] <- legend_ids[is.na(legend_labels) | !nzchar(legend_labels)]
    long_df$treatment <- factor(long_df$treatment, levels = legend_ids)
    long_df$description <- as.character(long_df$description)
    long_df$description[is.na(long_df$description) | !nzchar(long_df$description)] <- as.character(long_df$treatment)[is.na(long_df$description) | 
        !nzchar(long_df$description)]
    if (!is.null(sorted_ids) && length(sorted_ids)) {
        ord_desc <- trt$description[match(.normalize_trt_id(sorted_ids), trt$id)]
        ord_desc <- ord_desc[!is.na(ord_desc)]
        long_df$description <- factor(long_df$description, levels = ord_desc)
    }
    long_df <- long_df[!is.na(long_df$description), , drop = FALSE]
    if (!nrow(long_df)) 
        return(invisible(NULL))
    n_trt <- length(unique(long_df$description))
    max_rank <- suppressWarnings(max(long_df$rank, na.rm = TRUE))
    if (!is.finite(max_rank)) 
        max_rank <- n_trt
    p <- ggplot2::ggplot(data = long_df, ggplot2::aes(rank, prob, group = treatment)) + ggplot2::geom_line(ggplot2::aes(color = treatment), 
        linetype = "dashed", linewidth = 1) + ggplot2::geom_point(ggplot2::aes(color = treatment), size = 1.5) + ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", 
        prob), color = treatment), vjust = -0.5, size = 2.6, show.legend = FALSE, check_overlap = TRUE) + ggplot2::scale_color_manual(name = "Treatments", 
        values = legend_colors, breaks = legend_ids, labels = legend_labels, drop = FALSE) + ggplot2::scale_x_continuous(limits = c(1, 
        max_rank), breaks = seq_len(max_rank)) + ggplot2::scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, by = 0.1)) + 
        ggplot2::labs(title = if (nzchar(outcome)) 
            paste0("Cumulative ranking probability: ", outcome)
        else "Cumulative ranking probability", x = "Rank", y = "Cumulative Probability") + ggplot2::theme_bw() + ggplot2::theme(legend.position = "right", 
        legend.key.size = ggplot2::unit(0.5, "cm"), legend.text = ggplot2::element_text(size = 9), plot.title = ggplot2::element_text(size = 10), 
        panel.grid.major.x = ggplot2::element_blank(), panel.grid.minor.x = ggplot2::element_blank(), panel.grid.minor = ggplot2::element_blank())
    .show_or_save_plot(p, pdf_path, width = 220, height = 150)
    invisible(pdf_path)
}

.plot_subgroup_forest <- function(result.ran, treatment1, comparator_id, comparator_label, measure, prefer_lower, comparator_name, 
    out_pdf, out_xlsx, outcome = "") {
    trt <- .treatment_lookup(treatment1)
    use_exp <- TRUE
    tb11 <- .safe_dimnames_df(.relative_effect_df_labeled(result.ran, treatment1, use_exp = use_exp))
    comp_id <- .normalize_trt_id(comparator_id)
    comp_row <- .id_to_description(comp_id, trt)
    if (!comp_row %in% rownames(tb11)) 
        return(invisible(NULL))
    l1 <- tb11[comp_row, !colnames(tb11) %in% comp_row, drop = FALSE]
    r2 <- as.data.frame(t(l1))
    eff_col <- .effect_col_label(measure)
    r22 <- data.frame(ColumnName = rownames(r2), estci = as.character(r2[[1]]), stringsAsFactors = FALSE)
    rownames(r22) <- NULL
    names(r22)[2] <- eff_col
    .parse_est_ci <- function(s) {
        s <- trimws(as.character(s))
        caps <- regmatches(s, regexec("([0-9eE+\\-.]+)\\s*\\(\\s*([0-9eE+\\-.]+)\\s*,\\s*([0-9eE+\\-.]+)\\s*\\)", s, perl = TRUE))[[1]]
        if (length(caps) == 4L) {
            c(Value = caps[2], Lower = caps[3], Upper = caps[4])
        }
        else {
            c(Value = gsub("\\s|\\(|\\)", "", strsplit(s, " ")[[1]][1]), Lower = NA_character_, Upper = NA_character_)
        }
    }
    split_data <- lapply(r22[[eff_col]], .parse_est_ci)
    data_frame <- do.call(rbind, split_data)
    d1 <- as.numeric(data_frame)
    d2 <- matrix(d1, ncol = ncol(data_frame))
    d3 <- cbind(r22, d2)
    est_nm <- "OR"
    colnames(d3)[3:5] <- c(est_nm, "Lower", "Upper")
    estimate <- as.numeric(d3[[est_nm]])
    ci_width <- as.numeric(d3$Upper) - as.numeric(d3$Lower)
    sort_estimate <- if (prefer_lower) 
        estimate
    else -estimate
    d4 <- d3[order(sort_estimate, ci_width, na.last = TRUE), , drop = FALSE]
    .fmt_forest_num <- function(x, sci_threshold = 10000) {
        xv <- as.numeric(x)
        out <- rep(NA_character_, length(xv))
        ok <- is.finite(xv)
        use_sci <- ok & abs(xv) >= sci_threshold
        out[ok & !use_sci] <- formatC(xv[ok & !use_sci], format = "f", digits = 2)
        out[use_sci] <- formatC(xv[use_sci], format = "e", digits = 2)
        out
    }
    d4[[eff_col]] <- paste(.fmt_forest_num(d4[[est_nm]]), " (", .fmt_forest_num(d4$Lower), ", ", .fmt_forest_num(d4$Upper), 
        ")", sep = "")
    d4$` ` <- paste(rep(" ", 20), collapse = " ")
    forest_data <- d4[, c("ColumnName", " ", eff_col), drop = FALSE]
    forest_data <- stats::na.omit(forest_data)
    colnames(forest_data)[1] <- comparator_label
    csv_data <- data.frame(Treatment = d4$ColumnName, Comparator = .id_to_description(comp_id, trt), Estimate = d4[[est_nm]], 
        Lower = d4$Lower, Upper = d4$Upper, stringsAsFactors = FALSE)
    .save_table(csv_data, sub("\\.xlsx$", "", out_xlsx))
    use_log <- TRUE
    ref_line <- 1
    forest_data$CI_Lower <- as.numeric(d4$Lower)
    forest_data$CI_Upper <- as.numeric(d4$Upper)
    forest_data$smd <- as.numeric(d4[[est_nm]])
    forest_data <- stats::na.omit(forest_data)
    maxi <- ceiling(max(forest_data$CI_Upper, na.rm = TRUE))
    maxi_smd <- ceiling(max(forest_data$smd, na.rm = TRUE))
    x_hi <- if (use_log) {
        max(round(log(maxi) * 3), maxi_smd, 1)
    }
    else {
        max(maxi, maxi_smd, 0.01)
    }
    pt <- forestploter::forest(forest_data[, 1:3, drop = FALSE], est = forest_data$smd, lower = forest_data$CI_Lower, upper = forest_data$CI_Upper, 
        sizes = 0.5, ci_column = 2, ref_line = ref_line, arrow_lab = .forest_arrow_labels(prefer_lower, comparator_name), 
        xlim = c(if (use_log) 0 else min(forest_data$CI_Lower, na.rm = TRUE), x_hi), ticks_at = if (use_log) 
            c(0, 1, x_hi)
        else NULL, theme = .forestploter_theme_or(), xtrans = if (use_log) 
            "log"
        else "none")
    close_device <- .open_result_plot(out_pdf, width = 11, height = 8)
    on.exit(if (close_device) grDevices::dev.off(), add = TRUE)
    plot(pt)
}

.build_rank_sucra_bundle <- function(result.ran, treatment1, pref, rank_digits = 3L) {
    trt <- .treatment_lookup(treatment1)
    ranks <- gemtc::rank.probability(result.ran, preferredDirection = pref)
    sucra_vals <- gemtc::sucra(ranks)
    sucra1 <- data.frame(id = .normalize_trt_id(names(sucra_vals)), sucra = as.numeric(sucra_vals), stringsAsFactors = FALSE)
    sucra1 <- merge(sucra1, trt, by = "id")
    sucra1 <- sucra1[order(sucra1$sucra, decreasing = TRUE), c("id", "description", "sucra")]
    colnames(sucra1)[2] <- "treatment"
    sorted_ids <- sucra1$id
    sucra_out <- sucra1
    sucra_out$sucra <- formatC(as.numeric(sucra_out$sucra), format = "f", digits = 3)
    rank_df <- .rank_probabilities_wide_df(ranks, treatment1, digits = rank_digits)
    if (nrow(rank_df) && "treatment" %in% names(rank_df)) {
        ord_ids <- intersect(sorted_ids, rank_df$treatment)
        rank_df$treatment <- factor(rank_df$treatment, levels = ord_ids)
        rank_df <- rank_df[!is.na(rank_df$treatment), , drop = FALSE]
        rank_df <- rank_df[order(rank_df$treatment), , drop = FALSE]
        rank_df$treatment <- as.character(rank_df$treatment)
    }
    list(trt = trt, ranks = ranks, sucra = sucra1, sucra_out = sucra_out, sorted_ids = sorted_ids, rank_df = rank_df)
}

.save_league_sucra_rank <- function(result.ran, treatment1, out_dir, outcome, mtype, pref, measure) {
    rank_bundle <- .build_rank_sucra_bundle(result.ran = result.ran, treatment1 = treatment1, pref = pref, rank_digits = 3L)
    trt <- rank_bundle$trt
    invisible(mtype)
    use_exp <- TRUE
    re_df <- .relative_effect_df(result.ran, use_exp = use_exp, digits = 2L)
    .write_xlsx_safe(rank_bundle$sucra_out, .result_path(out_dir, outcome, "sucra", "xlsx"))
    .save_table(rank_bundle$rank_df, .result_path_base(out_dir, outcome, "rank_probabilities_wide"))
    df_league <- .prepare_league_table(re_df, rank_bundle$sorted_ids, trt)
    {
        df_league_out <- cbind(data.frame(tmp_col = rownames(df_league), stringsAsFactors = FALSE), df_league)
        colnames(df_league_out)[1] <- ""
        .save_table_csv(df_league_out, .result_path_base(out_dir, outcome, "effects_table"), row_names = FALSE, file_encoding = "GBK")
    }
    .plot_rank_heatmap(rank_bundle$ranks, trt, .result_path(out_dir, outcome, "heatmap", "pdf"), outcome, sorted_ids = rank_bundle$sorted_ids)
    .plot_rank_curves_pdf(rank_bundle$ranks, trt, .result_path(out_dir, outcome, "rank_probability_curves", "pdf"), cumulative = FALSE, 
        outcome = "", sorted_ids = rank_bundle$sorted_ids)
    .plot_rank_curves_pdf(rank_bundle$ranks, trt, .result_path(out_dir, outcome, "cumulative_rank_probability_curves", "pdf"), 
        cumulative = TRUE, outcome = "", sorted_ids = rank_bundle$sorted_ids)
    .plot_cumulative_rank_overlay_pdf(rank_bundle$ranks, trt, .result_path(out_dir, outcome, "cumulative_rank_overlay", "pdf"), 
        outcome = outcome, sorted_ids = rank_bundle$sorted_ids)
    list(re1 = re_df, league = df_league, ranks = rank_bundle$ranks, s4 = rank_bundle$sucra, treatment1 = trt)
}

.save_common_outputs <- function(ctx, out_dir, outcome, measure, pref, reference_id, treatment1, target_id = NULL, control_label = NULL, 
    target_label = NULL) {
    conv <- .evaluate_mcmc_convergence(ctx$result.ran, psrf_threshold = 1.05)
    if (!isTRUE(conv$converged)) {
        warning("MCMC convergence for ", outcome, ": ", conv$message, call. = FALSE)
    }
    .plot_convergence_pdf(ctx$result.ran, .result_path(out_dir, outcome, "convergence", "pdf"), outcome)
    ns <- .run_nodesplit(ctx$network1, ctx$mtype, n.adapt = ctx$n.adapt, n.iter = ctx$n.iter, thin = ctx$thin, treatment1 = treatment1, 
        mode = ctx$mode, measure = measure, DT = ctx$DT, outcome = outcome, reference_id = reference_id)
    ns_tab <- ns$table
    if (!isTRUE(ns$ok)) {
        warning("Node splitting failed for ", outcome, ": ", ns$message, call. = FALSE)
    }
    required_cols <- if (identical(ns$engine, "netmeta")) {
        difference_col <- "RoR"
        c("comparison", "k", "prop", "nma", "direct", "indir.", difference_col, "z", "p-value", "endpoint", "model")
    }
    else {
        c("comparison", "direct.median", "direct.lower", "direct.upper", "indirect.median", "indirect.lower", "indirect.upper", 
            "p.value")
    }
    if (!is.data.frame(ns_tab) || !nrow(ns_tab)) {
        ns_tab <- as.data.frame(matrix(NA, nrow = 1, ncol = length(required_cols)), stringsAsFactors = FALSE)
        colnames(ns_tab) <- required_cols
        ns_tab$status <- if (isTRUE(ns$ok)) 
            "No netsplit table available"
        else "Not executed or failed"
        ns_tab$message <- ns$message
    }
    else {
        for (cname in required_cols) {
            if (!cname %in% names(ns_tab)) 
                ns_tab[[cname]] <- NA
        }
        extra <- setdiff(names(ns_tab), required_cols)
        ns_tab <- ns_tab[c(required_cols, extra)]
    }
    ns_sheets <- list(node_split = ns_tab, note = data.frame(note = ns$message, stringsAsFactors = FALSE))
    if (identical(ns$engine, "netmeta") && isTRUE(ns$ok)) {
        ns_sheets$common_effects <- ns$common_table
        ns_sheets$random_effects <- ns$random_table
    }
    .write_xlsx_safe(ns_sheets, .result_path(out_dir, outcome, "nodesplit_table", "xlsx"))
    ls <- .save_league_sucra_rank(ctx$result.ran, treatment1, out_dir, outcome, ctx$mtype, pref, measure)
    prefer_lower <- pref < 0
    ref_ids <- unique(c(reference_id, target_id))
    ref_ids <- ref_ids[!is.na(ref_ids)]
    for (rid in ref_ids) {
        cmp_name <- .comparator_display_name(rid, reference_id, target_id, control_label, target_label, treatment1)
        clab <- paste0("Compared with ", cmp_name)
        safe_r <- .safe_dir_name(cmp_name)
        .plot_subgroup_forest(ctx$result.ran, treatment1, rid, clab, measure, prefer_lower, cmp_name, .result_path(out_dir, 
            outcome, "forest_vs", "pdf", comparator = safe_r), .result_path(out_dir, outcome, "forest_vs", "xlsx", comparator = safe_r), 
            outcome = outcome)
    }
    ls
}

run_nma_binary <- function(outcome, measure, ALL, dirs, reference_id = 1, target_id = NULL, control_label = NULL, target_label = NULL, 
    meta_reg_var = NULL, meta_reg_df = NULL, preferred_direction, bayesian_model_type = NULL, n.adapt, n.iter, thin, use_additional_binary_prior = FALSE) {
    measure <- "OR"
    sm <- measure
    pref <- .resolve_preferred_direction(preferred_direction)
    out_dir <- .endpoint_dir(dirs, measure, outcome)
    if (!.display_outputs) dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
    selected <- ALL[!is.na(ALL$variable) & ALL$variable == outcome, , drop = FALSE]
    missing_rows <- sum(!stats::complete.cases(selected))
    if (missing_rows > 0) {
        warning(missing_rows, " incomplete rows excluded from ", outcome, ".", call. = FALSE)
    }
    DT_out <- stats::na.omit(selected)
    if (!nrow(DT_out)) 
        return(list(ok = FALSE, message = paste0("No data available for endpoint: ", outcome)))
    DT_out <- .filter_multiarm_studies(DT_out)
    if (!nrow(DT_out)) 
        return(list(ok = FALSE, message = paste0("Endpoint ", outcome, " has no studies with at least 2 arms.")))
    prep <- .prepare_binary_dt(DT_out, sm)
    DT <- prep$DT
    has_boundary_event <- any(DT$responders == 0 | DT$responders == DT$sampleSize, na.rm = TRUE)
    use_additional_binary_prior <- isTRUE(use_additional_binary_prior)
    use_re_prior_grid <- use_additional_binary_prior
    prior_profile <- .resolve_binary_prior_profile()
    .validate_nma_data(DT, outcome)
    treatment1 <- .select_treatments(DT)
    inc <- .build_inclusion_tables(DT, treatment1, "binary")
    inc$network_summary$value[inc$network_summary$metric == "Endpoint"] <- outcome
    idx_ref <- which(inc$network_summary$metric == "Reference Arm ID")
    if (length(idx_ref)) 
        inc$network_summary$value[idx_ref[1]] <- as.character(reference_id)
    inc$network_summary <- rbind(inc$network_summary, data.frame(metric = c("Effect Measure", "Direction of benefit", "preferredDirection", 
        "Boundary-event Arms Detected", "Heterogeneity Prior", "Final re.prior.sd"), value = c(sm, if (pref == 1) "Higher values indicate benefit" else "Lower values indicate benefit", 
        as.character(pref), if (isTRUE(has_boundary_event)) "Yes" else "No", if (isTRUE(use_additional_binary_prior)) "sd.d ~ Half-Normal(0,1)" else "gemtc default", 
        if (isTRUE(use_re_prior_grid)) "To be auto-selected" else "gemtc default"), stringsAsFactors = FALSE))
    .write_xlsx_safe(list(network_summary = inc$network_summary, studies = inc$by_study, arms = inc$by_arm), .result_path(out_dir, 
        outcome, "network_inclusion", "xlsx"))
    pw <- .run_pairwise_binary(DT, sm, reference_id, outcome)
    if (is.null(pw$meta1)) {
        warning("Pairwise analysis failed for ", outcome, ": ", pw$meta1_message, call. = FALSE)
    }
    mtype <- if (!is.null(bayesian_model_type) && bayesian_model_type %in% c("fixed", "random")) {
        bayesian_model_type
    }
    else {
        .auto_model_type_from_i2(pw$I2, threshold = 0.5, fallback = "random")
    }
    meta_reg <- .run_meta_regression_multi(mode = "binary", pw = pw, DT = DT, sm = sm, reference_id = reference_id, mtype = mtype, 
        meta_reg_var = meta_reg_var, meta_reg_df = meta_reg_df)
    .save_meta_regression(meta_reg, out_dir, outcome)
    .save_meta_regression_forest(meta_reg, out_dir, outcome)
    if (!is.null(pw$meta1)) {
        .plot_forest_pairwise_pdf(pw$meta1, mtype, .result_path(out_dir, outcome, "forest_pairwise", "pdf"), measure = sm)
        .plot_funnel_pdf(pw$meta1, .result_path(out_dir, outcome, "funnel", "pdf"))
    }
    network1 <- .build_gemtc_network(DT, treatment1, outcome, measure, "binary")
    .plot_network_pdf(DT, treatment1, network1, .result_path(out_dir, outcome, "network", "pdf"), outcome)
    link <- "logit"
    active_model_priors <- list()
    if (isTRUE(use_re_prior_grid)) {
        auto_fit <- .run_mcmc_with_re_prior_grid(network1 = network1, mtype = mtype, mode = "binary", measure = measure, 
            base_model_priors = prior_profile$model_priors, n.adapt = n.adapt, n.iter = n.iter, thin = thin, re_prior_grid = seq(0, 
                100, by = 2.5), psrf_threshold = 1.05)
        if (!isTRUE(auto_fit$ok) || is.null(auto_fit$result)) {
            stop("Automatic optimization of re.prior.sd failed: ", auto_fit$convergence$message, call. = FALSE)
        }
        result.ran <- auto_fit$result
        prior_profile$model_priors$re.prior.sd <- auto_fit$selected_re_prior_sd
        active_model_priors <- prior_profile$model_priors
        idx_sd <- which(inc$network_summary$metric == "Final re.prior.sd")
        if (length(idx_sd)) 
            inc$network_summary$value[idx_sd[1]] <- as.character(auto_fit$selected_re_prior_sd)
        .write_xlsx_safe(list(network_summary = inc$network_summary, studies = inc$by_study, arms = inc$by_arm, re_prior_sd_search = auto_fit$attempts), 
            .result_path(out_dir, outcome, "network_inclusion", "xlsx"))
    }
    else {
        set.seed(.NMA_GLOBAL_SEED)
        model.ran <- gemtc::mtc.model(network1, likelihood = "binom", link = link, type = "consistency", linearModel = mtype, 
            dic = TRUE)
        result.ran <- .run_gemtc_mcmc(model.ran, n.adapt, n.iter, thin)
    }
    anohe_i2 <- .run_anohe_global_i2(network1, outcome)
    het_df <- data.frame(I2 = anohe_i2)
    het_extra <- .run_heterogeneity_test(network1, mtype, "binary", measure, result.ran, model_priors = active_model_priors, 
        n.adapt = n.adapt, n.iter = n.iter, thin = thin)
    het_df <- cbind(het_df, het_extra)
    .save_table(het_df, .result_path_base(out_dir, outcome, "heterogeneity"))
    ctx <- list(mode = "binary", sm = sm, mtype = mtype, pair1 = pw$pair1, meta1 = pw$meta1, result.ran = result.ran, network1 = network1, 
        n.adapt = n.adapt, n.iter = n.iter, thin = thin, DT = DT)
    ls <- .save_common_outputs(ctx, out_dir, outcome, measure, pref, reference_id, treatment1, target_id = target_id, control_label = control_label, 
        target_label = target_label)
    .save_or_legacy_outputs(result.ran = result.ran, ranks = ls$ranks, DT = DT, treatment1 = treatment1, out_dir = out_dir, 
        outcome = outcome, measure = measure, preferred_dir = pref, analysis_type = "binary", reference_id = reference_id, 
        I2 = anohe_i2, mtype = mtype)
    list(ok = TRUE, outcome = outcome, measure = measure, mode = "binary", model = mtype, I2 = anohe_i2, PSRF = .evaluate_mcmc_convergence(result.ran)$max_psrf, 
        output_dir = if (.display_outputs) NULL else out_dir, meta_regression_status = .meta_reg_status_text(meta_reg), ranks = ls$ranks, treatment1 = treatment1, 
        preferred_direction = pref, files = if (.display_outputs) character() else list.files(out_dir, full.names = TRUE))
}

derived_url <- "https://raw.githubusercontent.com/tianyufeng527/NMAShiny/main/reproduce-derived_data.xlsx"
comparator <- "placebo+chemotherapy"
target <- "adebrelimab+chemotherapy"
preferred_direction <- "lower_indicates_benefit"
bayesian_model_type <- "random"
n.adapt <- 10000L
n.iter <- 50000L
thin <- 10L
use_additional_binary_prior <- FALSE

read_derived_workbook <- function(url) {
  workbook <- tempfile(fileext = ".xlsx")
  on.exit(unlink(workbook), add = TRUE)
  old_timeout <- getOption("timeout")
  options(timeout = max(120, old_timeout))
  on.exit(options(timeout = old_timeout), add = TRUE)
  for (attempt in seq_len(3L)) {
    status <- tryCatch(
      utils::download.file(url, destfile = workbook, mode = "wb", quiet = TRUE, method = "libcurl"),
      error = function(e) e
    )
    if (!inherits(status, "error") && status == 0L && file.exists(workbook) &&
        !is.na(file.info(workbook)$size) && file.info(workbook)$size > 0) {
      return(readxl::read_excel(workbook, na = "NA"))
    }
    detail <- if (inherits(status, "error")) conditionMessage(status) else paste("download status", status)
    warning("Download attempt ", attempt, " failed: ", detail, call. = FALSE)
    if (attempt < 3L) Sys.sleep(1)
  }
  stop("Could not download derived data from: ", url, call. = FALSE)
}

script_directory <- function() {
  frames <- rev(sys.frames())
  for (frame in frames) {
    if (!is.null(frame$ofile) && file.exists(frame$ofile)) {
      return(dirname(normalizePath(frame$ofile, mustWork = TRUE)))
    }
  }
  file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(file_arg) && file.exists(sub("^--file=", "", file_arg[[1]]))) {
    return(dirname(normalizePath(sub("^--file=", "", file_arg[[1]]), mustWork = TRUE)))
  }
  stop("Cannot determine the script directory; run the saved script using source() or Rscript.", call. = FALSE)
}

message("Reading derived data from: ", derived_url)
ALL <- read_derived_workbook(derived_url)
required <- c("variable", "studyid", "studyname", "trtid", "trtname", "samplesize", "responders")
missing <- setdiff(required, names(ALL))
if (length(missing)) stop("Missing columns: ", paste(missing, collapse = ", "), call. = FALSE)
treatments <- unique(as.data.frame(ALL[, c("trtid", "trtname")]))
lookup_id <- function(name) {
  rows <- unique(treatments$trtid[!is.na(treatments$trtname) & treatments$trtname == name])
  if (length(rows) != 1L || is.na(rows)) stop("Expected one treatment ID for: ", name, call. = FALSE)
  rows[[1]]
}
reference_id <- lookup_id(comparator)
target_id <- lookup_id(target)
outcomes <- unique(as.character(ALL$variable[!is.na(ALL$variable) & nzchar(ALL$variable)]))
if (!length(outcomes)) stop("No endpoints found in derived data.", call. = FALSE)
date_str <- format(Sys.Date(), "%Y-%m-%d")
output_base <- if (.display_outputs) tempdir() else script_directory()
version_base <- "v_reproduce_OR"
version <- version_base
output_root <- file.path(output_base, paste0("NMA_output_", date_str, "_", version))
suffix <- 2L
while (file.exists(output_root)) {
  version <- paste0(version_base, "_", suffix)
  output_root <- file.path(output_base, paste0("NMA_output_", date_str, "_", version))
  suffix <- suffix + 1L
}
dirs <- init_nma_dirs(output_base, date_str, version)
results <- setNames(lapply(outcomes, function(outcome) {
  message("Running OR analysis: ", outcome)
  result <- run_nma_binary(
    outcome = outcome, measure = "OR", ALL = ALL, dirs = dirs,
    reference_id = reference_id, target_id = target_id,
    control_label = comparator, target_label = target,
    preferred_direction = preferred_direction,
    bayesian_model_type = bayesian_model_type,
    n.adapt = n.adapt, n.iter = n.iter, thin = thin,
    use_additional_binary_prior = use_additional_binary_prior
  )
  if (!isTRUE(result$ok)) stop("Analysis failed for ", outcome, ": ", result$message, call. = FALSE)
  result
}), outcomes)
if (.display_outputs) {
  message("Plots are available in the RStudio Plots history; tables are printed in the console.")
} else {
  message("Results saved in: ", dirs$output_root)
}
print(lapply(results, function(x) x[c("outcome", "model", "I2", "PSRF", "output_dir")]))

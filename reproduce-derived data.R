required_packages <- c("readxl", "dplyr", "tidyr", "stringr")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages)) {
  stop(
    "Install these R packages before running this script: ",
    paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}

set.seed(419)

raw_data_url <- paste0(
  "https://raw.githubusercontent.com/tianyufeng527/NMAShiny/main/",
  utils::URLencode("Binary example in NMARshiny.xlsx", reserved = TRUE)
)
endpoints <- c(
  "G3+ irAE",
  "All grade irAE",
  "G3+ TRAE",
  "All grade TRAE"
)

read_raw_workbook <- function(url) {
  raw_file <- tempfile(fileext = ".xlsx")
  on.exit(unlink(raw_file), add = TRUE)
  options(timeout = max(120, getOption("timeout")))
  download_status <- utils::download.file(
    url,
    destfile = raw_file,
    mode = "wb",
    quiet = TRUE,
    method = "libcurl"
  )
  if (download_status != 0L ||
      !file.exists(raw_file) ||
      is.na(file.info(raw_file)$size) ||
      file.info(raw_file)$size == 0) {
    stop("Could not download the raw workbook from: ", url, call. = FALSE)
  }

  sheet_names <- readxl::excel_sheets(raw_file)
  preferred_sheets <- c(
    "Data Collection Template",
    "Data Collection",
    "Data_Collection_Template",
    "Raw Data Template",
    "数据收集模板",
    "数据收集模版",
    sheet_names[1]
  )
  sheet <- preferred_sheets[preferred_sheets %in% sheet_names][1]
  readxl::read_excel(raw_file, sheet = sheet, col_names = FALSE)
}

message("Reading raw workbook from: ", raw_data_url)
raw <- read_raw_workbook(raw_data_url)
if (ncol(raw) < 3L) {
  stop(
    "Input data must contain F1, F2, and at least one study column.",
    call. = FALSE
  )
}

study_columns <- paste0("C", seq_len(ncol(raw) - 2L))
names(raw) <- c("F1", "F2", study_columns)
raw <- raw |>
  dplyr::mutate(
    F1 = stringr::str_trim(as.character(F1)),
    F2 = stringr::str_trim(
      stringr::str_remove_all(as.character(F2), stringr::fixed("%"))
    )
  )

norm_key <- function(x) {
  tolower(gsub("\\s+", " ", stringr::str_trim(as.character(x))))
}
is_control <- function(x) norm_key(x) %in% c("control arm", "对照组")
is_experimental <- function(x) {
  norm_key(x) %in% c(
    "experimental arm 1", "experiment arm 1",
    "experimental arm 2", "experiment arm 2",
    "experimental arm 3", "experiment arm 3",
    "试验组1", "试验组2", "试验组3"
  )
}
is_arm <- function(x) is_control(x) | is_experimental(x)
is_sample_size <- function(x) {
  stringr::str_trim(as.character(x)) %in%
    c("Sample Size", "样本量", "例数", "例数（主要分析人群）")
}
is_study_name <- function(x) {
  stringr::str_trim(as.character(x)) %in% c("Study Name", "研究名称")
}
is_treatment_name <- function(x) {
  stringr::str_trim(as.character(x)) %in%
    c("Treatment Name", "用药名称", "治疗名称")
}
is_regimen <- function(x) {
  stringr::str_trim(as.character(x)) %in%
    c("Dosing Regimen (Dose + Duration)", "用药方式(剂量+时长)")
}
make_treatment_key <- function(study, arm) {
  dplyr::case_when(
    is_control(arm) ~ paste0(study, "_control_arm"),
    norm_key(arm) %in% c("experimental arm 1", "experiment arm 1", "试验组1") ~
      paste0(study, "_experimental_arm_1"),
    norm_key(arm) %in% c("experimental arm 2", "experiment arm 2", "试验组2") ~
      paste0(study, "_experimental_arm_2"),
    norm_key(arm) %in% c("experimental arm 3", "experiment arm 3", "试验组3") ~
      paste0(study, "_experimental_arm_3"),
    TRUE ~ paste0(study, arm)
  )
}

missing_endpoints <- setdiff(endpoints, unique(raw$F2))
if (length(missing_endpoints)) {
  stop(
    "Endpoints not found in the raw workbook: ",
    paste(missing_endpoints, collapse = ", "),
    call. = FALSE
  )
}

study_name_rows <- raw |>
  dplyr::filter(is_study_name(F2)) |>
  dplyr::slice_head(n = 1L)
study_names <- if (nrow(study_name_rows)) {
  as.character(unlist(study_name_rows[1, study_columns], use.names = FALSE))
} else {
  rep(NA_character_, length(study_columns))
}
study_names <- stringr::str_trim(study_names)
missing_study_names <- is.na(study_names) | !nzchar(study_names) | study_names == "/"
study_names[missing_study_names] <- study_columns[missing_study_names]
study_map <- data.frame(
  study = study_columns,
  studyid = match(study_names, unique(study_names)),
  studyname = study_names,
  stringsAsFactors = FALSE
)

treatment_rows <- raw |>
  dplyr::filter(is_arm(F1), is_treatment_name(F2)) |>
  tidyr::pivot_longer(
    dplyr::all_of(study_columns),
    names_to = "study",
    values_to = "COL1"
  ) |>
  dplyr::filter(!is.na(COL1))
regimen_rows <- raw |>
  dplyr::filter(is_arm(F1), is_regimen(F2)) |>
  tidyr::pivot_longer(
    dplyr::all_of(study_columns),
    names_to = "study",
    values_to = "value"
  ) |>
  dplyr::mutate(regimen = dplyr::na_if(
    stringr::str_replace_all(as.character(value), "\\s+", ""),
    ""
  )) |>
  dplyr::select(F1, study, regimen) |>
  dplyr::distinct()

treatment_keys <- treatment_rows |>
  dplyr::left_join(regimen_rows, by = c("F1", "study")) |>
  dplyr::mutate(
    treatment_key = make_treatment_key(study, F1),
    drug = stringr::str_trim(
      stringr::str_remove(as.character(COL1), "[（(].*$")
    ),
    drug = dplyr::na_if(drug, ""),
    regimen = dplyr::na_if(stringr::str_trim(regimen), ""),
    base_name = dplyr::if_else(
      is_control(F1),
      dplyr::coalesce(drug, "Placebo"),
      dplyr::coalesce(drug, "")
    ),
    trtname = dplyr::if_else(
      is.na(regimen),
      base_name,
      stringr::str_squish(paste(base_name, regimen))
    ),
    sort_name = dplyr::if_else(is_control(F1), paste0("1", trtname), trtname)
  ) |>
  dplyr::select(treatment_key, trtname, sort_name) |>
  dplyr::distinct(treatment_key, .keep_all = TRUE)

treatments <- treatment_keys |>
  dplyr::arrange(trtname, sort_name) |>
  dplyr::distinct(trtname, .keep_all = TRUE) |>
  dplyr::arrange(sort_name) |>
  dplyr::mutate(trtid = dplyr::row_number()) |>
  dplyr::select(trtid, trtname)

sample_sizes <- raw |>
  dplyr::filter(is_arm(F1), is_sample_size(F2)) |>
  tidyr::pivot_longer(
    dplyr::all_of(study_columns),
    names_to = "study",
    values_to = "samplesize"
  ) |>
  dplyr::mutate(samplesize = suppressWarnings(as.numeric(as.character(samplesize)))) |>
  dplyr::select(F1, study, samplesize)

df <- raw |>
  dplyr::filter(is_arm(F1), F2 %in% endpoints) |>
  tidyr::pivot_longer(
    dplyr::all_of(study_columns),
    names_to = "study",
    values_to = "n"
  ) |>
  dplyr::mutate(
    variable = F2,
    responders = suppressWarnings(as.numeric(as.character(n))),
    treatment_key = make_treatment_key(study, F1)
  ) |>
  dplyr::left_join(sample_sizes, by = c("F1", "study")) |>
  dplyr::filter(
    !is.na(responders),
    !is.na(samplesize),
    samplesize > 0
  ) |>
  dplyr::left_join(study_map, by = "study") |>
  dplyr::left_join(treatment_keys, by = "treatment_key") |>
  dplyr::left_join(treatments, by = "trtname") |>
  dplyr::select(
    variable, studyid, studyname, trtid, trtname, samplesize, responders
  ) |>
  dplyr::group_by(variable, studyid, studyname, trtid, trtname) |>
  dplyr::summarise(
    samplesize = sum(as.numeric(samplesize), na.rm = TRUE),
    responders = sum(as.numeric(responders), na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::arrange(variable, studyid, trtid)

if (anyNA(df$studyid) || anyNA(df$trtid)) {
  warning(
    "Derived data contain unmapped studies or treatments; inspect the printed df.",
    call. = FALSE
  )
}

print(df, n = Inf, width = Inf)

# Invoke from the extracted code directory.
ROOT <- normalizePath(".")
for (module in c("settings", "survey", "models", "checkpoint", "reporting", "analysis", "multitask")) {
  source(file.path(ROOT, paste0(module, ".R")))
}
input <- normalizePath(Sys.getenv("DHS_DATA_DIR", "data"), mustWork = TRUE)
manifest <- fread(file.path(ROOT, "input_files.csv"))
files <- list.files(input, full.names = TRUE, recursive = TRUE)
raw_tables <- new.env(parent = emptyenv())
for (i in seq_len(nrow(manifest))) {
  survey <- manifest[i]
  path <- files[toupper(basename(files)) == toupper(survey$file)]
  if (length(path) != 1L) stop("Expected one licensed file named ", survey$file)
  fields <- strsplit(survey$fields, " ", fixed = TRUE)[[1]]
  headers <- names(read_sav(path, n_max = 0))
  selected <- headers[match(fields, tolower(headers))]
  stopifnot(!anyNA(selected))
  data <- as.data.table(read_sav(path, col_select = tidyselect::all_of(selected)))
  setnames(data, tolower(names(data)))
  assign(paste(survey$year, survey$recode), data, envir = raw_tables)
}
raw <- function(y, r) copy(get(paste(y, r), envir = raw_tables, inherits = FALSE))
children <- rbindlist(lapply(YEARS, make_child), fill = TRUE)
assert_unique(children, "id", "child")
read_cache <- function(name) {stopifnot(name == "children"); copy(children)}

women <- rbindlist(lapply(YEARS, unmet_need))
delivery <- rbindlist(lapply(YEARS, recent_deliveries, children = children))
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 1L || (length(args) && !args %in% c('--prepare-only','--stunting','--multitask'))) {
  stop("Use --prepare-only, --stunting, --multitask or no option to run both analyses.")
}
if (identical(args, "--prepare-only")) {
  eligible <- cohort("stunting")
  linked <- eligible[partner_link %in% TRUE & mr_verified %in% TRUE & pr_link %in% TRUE &
                       hh_link %in% TRUE & is.finite(partner_wt) & partner_wt > 0]
  a <- family_tasks()
  message("Eligible children with a valid stunting outcome: ", nrow(eligible),
          ". Verified linked primary cohort: ", nrow(linked),
          ". Linked 2024 test cohort: ", nrow(linked[year==2024]), ".")
  message("Household-linked children in the secondary multi-outcome population: ", nrow(a$d), ".")
} else {
  fingerprint <- refit_hash(list(children = children, women = women, delivery = delivery,
                                 frame = survey_frame(), code = unname(tools::md5sum(review_code_files())),
                                 profile = PROFILE))
  BASE <- file.path(Sys.getenv("FAMILY_WORK_DIR", "work"), fingerprint)
  OUT <- file.path(BASE, "output", PROFILE)
  dir.create(file.path(OUT, "family"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(BASE, "cache"), recursive = TRUE, showWarnings = FALSE)
  writeLines(capture.output(sessionInfo()), file.path(OUT, "family", "sessionInfo.txt"))
  if (!identical(args, "--multitask")) {
    flow_file <- file.path(OUT, "family", "cohort_flow.csv")
    if (file.exists(flow_file)) unlink(flow_file)
    analyse_stunting()
  }
  if (!identical(args, "--stunting")) analyse_multitask()
  message("Results written to ", normalizePath(file.path(OUT, "family")))
}

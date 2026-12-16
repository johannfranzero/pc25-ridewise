# =============================================================================
# RideWise | make_submission.R
#
# Copies the 9 required deliverables into submission/ with the file names the
# activity guide asks for, so they can be uploaded one by one (not as a ZIP).
# It also adds the folders the submission checklist asks for: the complete R
# source code, all dashboard files, every dataset (.csv), the GitHub link and
# (if it has been built) the demo video file.
# Run AFTER the pipeline, the report and the presentation have been built:
#   source("04_Analysis_Pipeline.R")
#   rmarkdown::render("reports/01_Project_Report.Rmd", output_file = "02_Project_Report.html")
#   source("reports/presentation/make_presentation.R")
#   source("make_submission.R")
# Optional prefix, e.g. "Group05_PC25_": set PREFIX below.
# =============================================================================

PREFIX <- ""   # e.g. "Group05_PC25_"

files <- c(
  "01_Project_Report.Rmd"       = "reports/01_Project_Report.Rmd",
  "02_Project_Report.html"      = "reports/02_Project_Report.html",
  "03_Executive_Dashboard_app.R" = "dashboard/app.R",
  "04_Analysis_Pipeline.R"      = "04_Analysis_Pipeline.R",
  "05_Cleaned_Dataset.csv"      = "data/processed/05_Cleaned_Dataset.csv",
  "06_Data_Dictionary.csv"      = "data/06_Data_Dictionary.csv",
  "07_Presentation.pdf"         = "reports/presentation/07_Presentation.pdf",
  "08_README.md"                = "08_README.md",
  "09_Demo_Video_Link.txt"      = "09_Demo_Video_Link.txt"
)

out_dir <- here::here("submission")
dir.create(out_dir, showWarnings = FALSE)
src <- here::here(files)
missing <- files[!file.exists(src)]
if (length(missing) > 0) stop("Build these first: ", paste(missing, collapse = ", "), call. = FALSE)

ok <- file.copy(src, file.path(out_dir, paste0(PREFIX, names(files))), overwrite = TRUE)
info <- data.frame(deliverable = paste0(PREFIX, names(files)), source = unname(files),
                   size_kb = round(file.size(src) / 1024), copied = ok)
print(info, row.names = FALSE)

# ---- Supporting folders, so the package covers the full requirement list ----
# Complete R source code, all dashboard files and every dataset. The secret
# files (.Renviron, dashboard/credentials.sqlite) are never copied.
folders <- list(
  "R_Source_Code" = c("04_Analysis_Pipeline.R", "make_submission.R",
                      list.files(here::here("R"), "\\.R$", full.names = FALSE) |> (\(f) file.path("R", f))(),
                      "reports/presentation/make_presentation.R", "reports/demo/make_narration.R"),
  "Dashboard"     = c("dashboard/app.R", "dashboard/setup_credentials.R", "dashboard/R/components.R",
                      file.path("dashboard/www", list.files(here::here("dashboard", "www"))),
                      ".Renviron.example"),
  "Dataset"       = c("data/raw/hour.csv", "data/raw/day.csv",
                      "data/processed/05_Cleaned_Dataset.csv", "data/processed/cleaned_day.csv",
                      "data/06_Data_Dictionary.csv")
)
secret <- grepl("(^|/)\\.Renviron$|credentials\\.sqlite$", unlist(folders))
if (any(secret)) stop("Refusing to copy secret files: ", paste(unlist(folders)[secret], collapse = ", "))

for (dest in names(folders)) {
  rel <- folders[[dest]]
  miss <- rel[!file.exists(here::here(rel))]
  if (length(miss) > 0) stop("Missing for ", dest, ": ", paste(miss, collapse = ", "), call. = FALSE)
  # keep the project's sub-folders (R/, www/, raw/ ...) inside each package folder
  target <- file.path(out_dir, dest, sub("^(dashboard|data)/", "", rel))
  for (d in unique(dirname(target))) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  stopifnot(all(file.copy(here::here(rel), target, overwrite = TRUE)))
  message(sprintf("%-14s %2d files", dest, length(rel)))
}

# ---- Links ------------------------------------------------------------------
repo <- tryCatch(system2("git", c("-C", shQuote(here::here()), "remote", "get-url", "origin"), stdout = TRUE),
                 error = function(e) NA_character_)
repo <- sub("\\.git$", "", repo[1])
if (is.na(repo) || !nzchar(repo)) stop("No git remote 'origin' found for the GitHub link.")
writeLines(c(paste("GitHub repository:", repo),
             "Run steps: see 08_README.md (renv::restore(), then source('04_Analysis_Pipeline.R'))."),
           file.path(out_dir, paste0(PREFIX, "10_GitHub_Repository_Link.txt")))

video <- here::here("reports", "demo", "build", "RideWise_Demo.mp4")
if (file.exists(video)) {
  invisible(file.copy(video, file.path(out_dir, paste0(PREFIX, "09_Demo_Video.mp4")), overwrite = TRUE))
  invisible(file.copy(sub("RideWise_Demo.mp4$", "captions.srt", video),
            file.path(out_dir, paste0(PREFIX, "09_Demo_Video_captions.srt")), overwrite = TRUE))
}
if (any(grepl("PASTE YOUR VIDEO LINK", readLines(here::here("09_Demo_Video_Link.txt")))))
  warning("09_Demo_Video_Link.txt still has the placeholder: upload the video and paste its link.", call. = FALSE)
message("Submission files are in: ", out_dir)

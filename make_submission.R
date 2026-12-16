# =============================================================================
# RideWise | make_submission.R
#
# Copies the 9 required deliverables into submission/ with the file names the
# activity guide asks for, so they can be uploaded one by one (not as a ZIP).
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
message("Submission files are in: ", out_dir)

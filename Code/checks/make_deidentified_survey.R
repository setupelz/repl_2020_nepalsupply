# Check: build the de-identified survey file that a data request receives.
# Not run by run_all.R. Usage, from the repository root:
#   Rscript Code/checks/make_deidentified_survey.R <identified full_dataset.xlsx>
# Reads: the identified survey file (never shared, see package_excludes.txt).
# Writes: Data/raw/full_dataset.xlsx, the file Code/01_build_household_data.R reads.
# Blanks direct identifiers that no analysis uses (the columns stay, all values set to
# missing, because Code/01_build_household_data.R selects columns by codebook type):
# respondent name, village name, phone number and phone consent, enumerator pin and
# name, free-text remarks. Keeps everything the pipeline uses, including the household
# GPS (gen_2..gen_5, used by Code/05_predict_grid_access.R to assign H3 hexagons), the
# enumeration cluster id (gen_7_clustid) and the KoBo uuid (gen_10_uuid, join key).
# Because the GPS stays, the output is still restricted and is shared only under the
# GIZ Nepal consent route.
library(readxl)
library(here)

drop <- c("se1_3_resname", "gen_8_villname", "se7_1_phoneconsent", "se7_2_phonenr",
          "gen_1_enumpin", "el2_1.0_enum", "se8_1_Remark")

src <- commandArgs(trailingOnly = TRUE)[1]
stopifnot(!is.na(src), file.exists(src))
d <- read_xlsx(src, col_types = "text")
stopifnot(all(drop %in% names(d)))
d[drop] <- NA_character_
dir.create(here("Data", "raw"), recursive = TRUE, showWarnings = FALSE)
writexl::write_xlsx(d, here("Data", "raw", "full_dataset.xlsx"))
cat("written:", ncol(d), "columns;", length(drop), "blanked\n")

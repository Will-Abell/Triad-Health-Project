# Append FY2026-27 months (Jul-26, Aug-26, Sep-26, ...) onto the existing FY2025-26 CSVs.
# - Rows are matched by Metric. Rows that only exist in FY26-27 are added at the bottom
#   with NA for the FY25-26 months.
# - The two TOTALS columns are kept separately: TOTALS_FY25_26 and TOTALS_FY26_27.
# - Originals are copied to "Data Cleaned/_backup_FY2025-26/" before anything is overwritten.
# Run once. Running it a second time will stop instead of adding duplicate columns.

library(tidyverse)

old_dir <- "/Users/willabell/Triad-Health-Project/Data Cleaned/"
new_dir <- "/Users/willabell/Triad-Health-Project/Data Cleaned/FY2026-27/"
bak_dir <- "/Users/willabell/Triad-Health-Project/Data Cleaned/_backup_FY2025-26/"

na_vals <- c("", "NA", "N/A", "n/a", "#REF!")

append_fy <- function(old_file, new_files) {
  old_path <- paste0(old_dir, old_file)
  if (!file.exists(old_path)) stop("Can't find existing file: ", old_path)

  old <- read_csv(old_path, na = na_vals, col_types = cols(.default = "c"))
  if ("TOTALS_FY26_27" %in% names(old)) stop("Already appended: ", old_file)

  new <- bind_rows(lapply(paste0(new_dir, new_files), read_csv,
                          na = na_vals, col_types = cols(.default = "c")))

  old <- old |> mutate(Metric = str_squish(Metric)) |> rename(TOTALS_FY25_26 = TOTALS)
  new <- new |> mutate(Metric = str_squish(Metric)) |> rename(TOTALS_FY26_27 = TOTALS)

  out <- full_join(old, new, by = "Metric") |>
    relocate(TOTALS_FY25_26, .before = names(new)[2]) |>
    relocate(TOTALS_FY26_27, .after = last_col())

  dir.create(dirname(paste0(bak_dir, old_file)), recursive = TRUE, showWarnings = FALSE)
  file.copy(old_path, paste0(bak_dir, old_file), overwrite = FALSE)
  write_csv(out, old_path, na = "NA")

  added <- setdiff(new$Metric, old$Metric)
  message(old_file, ": ", nrow(out), " rows",
          if (length(added)) paste0("  | new rows: ", paste(added, collapse = "; ")) else "")
}

# ---- Sexual Health & Wellness ----
append_fy("01_sexual_health_wellness/shw_1_board_report_data.csv",
          "01_sexual_health_wellness/shw_1_board_report_data.csv")
append_fy("01_sexual_health_wellness/shw_2_outreach.csv",
          "01_sexual_health_wellness/shw_2_outreach.csv")
append_fy("01_sexual_health_wellness/shw_3_testing.csv",
          c("01_sexual_health_wellness/shw_3_testing.csv",
            "01_sexual_health_wellness/shw_4_testing_results_positives_only.csv",
            "01_sexual_health_wellness/shw_5_demographics.csv"))

# ---- Higher Ground ----
append_fy("02_higher_ground/higher_ground.csv",
          "02_higher_ground/higher_ground.csv")

# ---- Client Services: Greensboro ----
append_fy("03_client_services_greensboro/gso_1_caseload.csv",             "03_client_services_greensboro/gso_1_caseload.csv")
append_fy("03_client_services_greensboro/gso_2_contacts.csv",             "03_client_services_greensboro/gso_2_contacts.csv")
append_fy("03_client_services_greensboro/gso_3_referrals.csv",            "03_client_services_greensboro/gso_3_referrals.csv")
append_fy("03_client_services_greensboro/gso_4_service_coordination.csv", "03_client_services_greensboro/gso_4_service_coordination.csv")
append_fy("03_client_services_greensboro/gso_5_services.csv",             "03_client_services_greensboro/gso_5_services.csv")
append_fy("03_client_services_greensboro/gso_6_financial_assistance.csv", "03_client_services_greensboro/gso_6_financial_assistance.csv")

# ---- Client Services: High Point ----
append_fy("04_client_services_high_point/hp_1_caseload.csv",             "04_client_services_high_point/hp_1_caseload.csv")
append_fy("04_client_services_high_point/hp_2_contacts.csv",             "04_client_services_high_point/hp_2_contacts.csv")
append_fy("04_client_services_high_point/hp_3_referrals.csv",            "04_client_services_high_point/hp_3_referrals.csv")
append_fy("04_client_services_high_point/hp_4_service_coordination.csv", "04_client_services_high_point/hp_4_service_coordination.csv")
append_fy("04_client_services_high_point/hp_5_services.csv",             "04_client_services_high_point/hp_5_services.csv")
append_fy("04_client_services_high_point/hp_6_financial_assistance.csv", "04_client_services_high_point/hp_6_financial_assistance.csv")

# ---- Client Services: HP & GSO combined ----
append_fy("05_client_services_hp_and_gso/hp_gso_1_caseload.csv",             "05_client_services_hp_and_gso/hp_gso_1_caseload.csv")
append_fy("05_client_services_hp_and_gso/hp_gso_2_contacts.csv",             "05_client_services_hp_and_gso/hp_gso_2_contacts.csv")
append_fy("05_client_services_hp_and_gso/hp_gso_3_referrals.csv",            "05_client_services_hp_and_gso/hp_gso_3_referrals.csv")
append_fy("05_client_services_hp_and_gso/hp_gso_4_service_coordination.csv", "05_client_services_hp_and_gso/hp_gso_4_service_coordination.csv")
append_fy("05_client_services_hp_and_gso/hp_gso_5_services.csv",             "05_client_services_hp_and_gso/hp_gso_5_services.csv")
append_fy("05_client_services_hp_and_gso/hp_gso_6_financial_assistance.csv", "05_client_services_hp_and_gso/hp_gso_6_financial_assistance.csv")

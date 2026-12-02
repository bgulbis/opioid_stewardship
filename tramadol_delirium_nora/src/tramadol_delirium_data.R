library(tidyverse)
library(readxl)
library(lubridate)
library(mbohelpr)
library(MatchIt)
library(openxlsx)
# library(themebg)

f <- set_data_path("opioid_stewardship", "tramadol_delirium_nora")

raw_screen <- read_excel(
    paste0(f, "raw/screen_target_meds.xlsx"), 
    skip = 11, 
    col_names = c("range_start", "range_end", "mrn", "encounter_csn", "order_id", "med_datetime", "order", "dose", 
                  "dose_unit", "route", "freq", "prn", "nurse_unit")
) |>
    rename_all(str_to_lower) |>
    select(-range_start, -range_end)

zzz_nurse_units <- distinct(raw_screen, nurse_unit) |> arrange(nurse_unit)
incl_nurse_units <- c(
    "HVI 4 CARDIAC IMU",
    "HVI 5 HEART FAILURE IMU",
    "HVI 8 CARDIOVASCULAR IMU",
    "HVI SAROFIM 9 HEART IMU",
    "TMC CULLEN 3 IMU",
    "TMC CULLEN 3 MEDICINE TEACHING",
    "TMC CULLEN 4 W MEDICINE & ONCOLOGY",
    "TMC CULLEN 4E ACE",
    "TMC CULLEN 5 E SIGNATURE SUITES & SERVICES",
    "TMC CULLEN 5 W GENERAL MEDICINE",
    "TMC JONES 3 E EMU",
    "TMC JONES 3 NEURO IMU",
    "TMC JONES 3 SPECIALTY SURGERY",
    "TMC JONES 4 E STROKE",
    "TMC JONES 5 NEUROSCIENCE ACUTE CARE",
    "TMC JONES 6 E TRANSPLANT",
    "TMC JONES 6 TRAUMA",
    "TMC JONES 8 MEDICAL IMU",
    "TMC JONES 9 E BARIATRIC/GENERAL SURGERY",
    "TMC JONES 9 E STROKE OVERFLOW",
    "TMC SAROFIM 5 BURN",
    "TMC SAROFIM 5 SILVER TRAUMA",
    "TMC SAROFIM 6 TRAUMA IMU",
    "TMC SAROFIM 7 ORTHO TRAUMA",
    "TMC SAROFIM 9 SPINE UNIT",
    "ZZZ_TMC JONES 9 W",
    "ZZZ_TMC SAROFIM 8 MEDICAL IMU"
)

df_screen_groups <- raw_screen |> 
    arrange(mrn, encounter_csn, med_datetime) |> 
    mutate(
        oxycodone = str_detect(order, regex("oxycodone", ignore_case = TRUE)),
        tramadol = str_detect(order, regex("tramadol", ignore_case = TRUE))
        # med_date = floor_date(med_datetime, unit = "day")
    ) |> 
    summarize(
        across(c(oxycodone, tramadol), sum),
        num_doses = n(),
        across(nurse_unit, list(first = first, last = last)),
        across(med_datetime, first),
        .by = c(mrn, encounter_csn)
    ) |> 
    filter(
        !(oxycodone > 1 & tramadol > 1),
        nurse_unit_last %in% incl_nurse_units
    )

# df_screen_dec25 <- filter(df_screen_groups, med_datetime >= mdy("12/1/2025"))
# df_screen_mrn <- concat_encounters(df_screen_dec25$mrn, 300)
# print(df_screen_mrn)

df_screen_bcams <- read_excel(
    paste0(f, "raw/screen_bcam_scores.xlsx"), 
    skip = 11, 
    col_names = c("range_start", "range_end", "mrn", "encounter_csn", "entry_date", "entry_time", "event", "value", "nurse_unit")
) |>
    rename_all(str_to_lower) |> 
    mutate(entry_datetime = ymd_hms(paste(entry_date, entry_time))) |> 
    select(-range_start, -range_end, -entry_date, -entry_time) 

df_screen_cam_icus <- read_excel(
    paste0(f, "raw/screen_cam-icu_scores.xlsx"), 
    skip = 11, 
    col_names = c("range_start", "range_end", "mrn", "encounter_csn", "entry_date", "entry_time", "event", "value", "nurse_unit")
) |>
    rename_all(str_to_lower) |> 
    mutate(entry_datetime = ymd_hms(paste(entry_date, entry_time))) |> 
    select(-range_start, -range_end, -entry_date, -entry_time) 

df_include <- df_screen_groups |> 
    # rename(dose_nurse_unit = nurse_unit) |> 
    inner_join(df_screen_bcams, by = c("mrn", "encounter_csn"), relationship = "many-to-many") |> 
    filter(
        entry_datetime > med_datetime,
        entry_datetime <= med_datetime + hours(72)
    ) |> 
    arrange(mrn, encounter_csn, entry_datetime) |> 
    distinct(mrn, encounter_csn, .keep_all = TRUE) |> 
    mutate(group = if_else(oxycodone > 0, "oxycodone", "tramadol")) |> 
    select(mrn, encounter_csn, group, num_tramadol = tramadol, num_oxycodone = oxycodone, med_datetime, 
           bcam_datetime = entry_datetime, event, value, nurse_unit)
    # anti_join(df_screen_cam_icus, by = c("mrn", "encounter_csn"))

write.xlsx(df_include, paste0(f, "final/prelim_delirium_patients.xlsx"), overwrite = TRUE)


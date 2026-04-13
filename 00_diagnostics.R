# ============================================================
# 00_diagnostics.R  —  READ ONLY, run before anything else
# Confirms variable names and data structure in your raw files.
# Paste the output back if anything looks unexpected.
# ============================================================

library(tidyverse)

setwd("YOUR_PATH_HERE")  # <- set your working directory

dat_raw   <- read.csv("Group data 141223.csv")    # adjust filename if needed
dat_trait <- read.csv("Data_Trait rating.csv")    # adjust filename if needed

cat("=== RAW STATE DATA ===\n")
cat("Rows:", nrow(dat_raw), "| Cols:", ncol(dat_raw), "\n")

cat("\n=== SD4 MACH STATE ITEMS (expected: SD4_mach_1_s_slf ... _7_s_slf) ===\n")
print(names(dat_raw)[grepl("SD4_mach", names(dat_raw))])

cat("\n=== DIAMONDS STATE ITEMS (expected: S8I_dut/int/adv/mat/pos/neg/dec/soc_s_slf) ===\n")
print(names(dat_raw)[grepl("S8I_", names(dat_raw))])

cat("\n=== SESSION STRUCTURE ===\n")
cat("Unique session values:      ", sort(unique(dat_raw$session)), "\n")
cat("Unique session_time values: ", sort(unique(dat_raw$session_time)), "\n")

cat("\n=== ID COLUMN ===\n")
print(names(dat_raw)[grepl("ID|id|merge", names(dat_raw), ignore.case = TRUE)])

cat("\n=== MACH / DIAMONDS PRESENCE BY SESSION_TIME ===\n")
# Shows whether Mach items are NA at mid-session (expected: NA at 'mid')
dat_raw %>%
  mutate(ID = mergeID) %>%
  group_by(session_time) %>%
  summarize(
    n_rows       = n(),
    mach_present = sum(!is.na(SD4_mach_1_s_slf)),
    diam_present = sum(!is.na(S8I_dut_s_slf)),
    .groups = "drop"
  ) %>% print()

cat("\n=== TRAIT DATA ===\n")
cat("Rows:", nrow(dat_trait), "| Cols:", ncol(dat_trait), "\n")
cat("SD4 Mach columns:\n")
print(names(dat_trait)[grepl("SD4_mach", names(dat_trait))])

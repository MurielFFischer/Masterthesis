# ============================================================
# 01_data_prep_mach.R
# Adapted from Bauditz (2025) 01a + 01b for:
# Fischer, M. — MA Thesis: Machiavellianism & Situation Perception
#
# KEY VARIABLES (confirmed from codebook + diagnostics):
#   State Mach:    SD4_mach_aggr_s_slf  (pre-computed agg, complete at pre+post)
#   Trait Mach:    SD4_mach_aggr_t      (pre-computed agg in trait file)
#   DIAMONDS:      S8I_dut/int/adv/mat/pos/neg/dec/soc_s_slf
#   session_time:  0 = pre, 1 = mid, 2 = post  (numeric)
#   Mach timing:   pre (0) + post (2) only — NOT mid (1)
#   DIAMONDS:      all three timepoints (0, 1, 2)
#
# KEY DIFFERENCE FROM BAUDITZ:
#   Individual SD4 items (SD4_mach_1_s_slf ... _7_s_slf) use planned
#   missingness at item level (~1/7 per item per occasion). The pre-
#   computed aggregate SD4_mach_aggr_s_slf is already complete — use
#   it directly, exactly as Bauditz used NGS_grandiose_mean / NVS etc.
#   No item-level aggregation or random-item collapsing needed.
# ============================================================

library(stringr); library(readxl); library(purrr); library(writexl)
library(lme4); library(tidyverse); library(psych); library(tidyr)
library(report); library(car); library(dplyr)

# ============================================================
# PATHS — update working directory and filenames as needed
# ============================================================

setwd("YOUR_PATH_HERE")

dat_raw   <- read.csv("Group data 141223.csv")
dat_trait <- read.csv("Data_Trait rating.csv")

# ============================================================
# CONSTANTS
# ============================================================

MACH_STATE  <- "SD4_mach_aggr_s_slf"   # pre-computed state Mach aggregate
MACH_TRAIT  <- "SD4_mach_aggr_t"       # pre-computed trait Mach aggregate

S8I_ITEMS <- c("S8I_dut_s_slf", "S8I_int_s_slf", "S8I_adv_s_slf",
               "S8I_mat_s_slf", "S8I_pos_s_slf", "S8I_neg_s_slf",
               "S8I_dec_s_slf", "S8I_soc_s_slf")

MACH_TIMES <- c(0, 2)   # session_time values where Mach was assessed (pre + post)
ALL_TIMES  <- c(0, 1, 2) # all timepoints

# ============================================================
# SELECT RELEVANT COLUMNS
# ============================================================

dat_raw   <- dat_raw   %>% mutate(ID = mergeID)
dat_trait <- dat_trait # ID already named correctly

# State data: Mach aggregate + DIAMONDS + identifiers
dat_states_raw <- dat_raw %>%
  select(ID, gender, age, groupID, session, session_time,
         all_of(MACH_STATE),
         all_of(S8I_ITEMS))

# Trait data: Mach aggregate + individual items (for reliability reporting)
dat_trait_raw <- dat_trait %>%
  select(ID,
         all_of(MACH_TRAIT),
         paste0("SD4_mach_", 1:7, "_t"))

info_trait <- dat_trait %>% select(ID, gender, age)

# Save raw (pre-exclusion) versions
writexl::write_xlsx(dat_states_raw, "states_mach_raw.xlsx")
writexl::write_xlsx(dat_trait_raw,  "traits_mach_raw.xlsx")

cat("Initial state N:", n_distinct(dat_states_raw$ID), "\n")
cat("Initial trait N:", n_distinct(dat_trait_raw$ID),  "\n")

# ============================================================
# ALIGN ON COMMON IDs
# ============================================================

common_ids <- intersect(dat_trait_raw$ID, dat_states_raw$ID)
cat("Common IDs (trait + state):", length(common_ids), "\n")
cat("Trait-only (no state data):",
    length(setdiff(dat_trait_raw$ID, dat_states_raw$ID)), "\n")

dat_states     <- dat_states_raw %>% filter(ID %in% common_ids)
dat_trait      <- dat_trait_raw  %>% filter(ID %in% common_ids)
dat_trait_info <- inner_join(dat_trait, info_trait, by = "ID")

writexl::write_xlsx(dat_trait_info, "traits_mach_raw_common.xlsx")

# ============================================================
# EXCLUSIONS
# Pre-registered criteria (Expose):
#   1. >25% missing data
#   2. No variation in state Machiavellianism over all sessions
#   3. Fewer than 4 group sessions attended
#
# NOTE ON ORDER: Bauditz applied criteria in order 2 → 3 → 1.
# We follow the same order here for consistency.
# ============================================================

# ----------------------------------------------------------
# CRITERION 2: No variance in state Mach across ALL occasions
#
# Because SD4_mach_aggr_s_slf is a single aggregate score per
# timepoint (not multiple items), variance is computed across
# all of a person's pre+post occasions — i.e., whether they
# gave the exact same score every time they completed the Mach.
# This is the natural equivalent of Bauditz's per-occasion check
# applied to a single-score variable.
# ----------------------------------------------------------

no_var_mach <- dat_states %>%
  filter(session_time %in% MACH_TIMES) %>%
  group_by(ID) %>%
  summarize(
    var_mach = var(.data[[MACH_STATE]], na.rm = TRUE),
    n_mach   = sum(!is.na(.data[[MACH_STATE]])),
    .groups  = "drop"
  ) %>%
  filter(!is.na(var_mach) & var_mach == 0)

cat("\nPeople with zero Mach variance across all pre+post occasions:",
    nrow(no_var_mach), "\n")

dat_states <- dat_states %>% filter(!ID %in% no_var_mach$ID)

# ----------------------------------------------------------
# CRITERION 3: Fewer than 4 sessions attended
#
# Mach (pre+post):  4 sessions x 2 = 8 minimum occasions
# DIAMONDS (all 3): 4 sessions x 3 = 12 minimum occasions
# Exclude if failing EITHER.
# ----------------------------------------------------------

ids_too_few_mach <- dat_states %>%
  filter(session_time %in% MACH_TIMES,
         !is.na(.data[[MACH_STATE]])) %>%
  group_by(ID) %>%
  summarize(n_occ = n(), .groups = "drop") %>%
  filter(n_occ < 8) %>% pull(ID)

ids_too_few_diam <- dat_states %>%
  filter(!is.na(S8I_dut_s_slf)) %>%   # proxy: duty as representative item
  group_by(ID) %>%
  summarize(n_occ = n(), .groups = "drop") %>%
  filter(n_occ < 12) %>% pull(ID)

ids_too_few <- union(ids_too_few_mach, ids_too_few_diam)

cat("Excluded <4 sessions (Mach, <8 occ):", length(ids_too_few_mach), "\n")
cat("Excluded <4 sessions (DIAMONDS, <12 occ):", length(ids_too_few_diam), "\n")
cat("Total excluded <4 sessions:", length(ids_too_few), "\n")

dat_states <- dat_states %>% filter(!ID %in% ids_too_few)

# ----------------------------------------------------------
# CRITERION 1: >25% missing across all state data
#
# Total possible cells per person:
#   Mach:     n_pre_post_rows x 1 score
#   DIAMONDS: n_all_rows x 8 items
# ----------------------------------------------------------

missing_summary <- dat_states %>%
  group_by(ID) %>%
  summarize(
    # Mach: one value per pre+post row
    mach_rows     = sum(session_time %in% MACH_TIMES),
    mach_missing  = sum(is.na(.data[[MACH_STATE]]) &
                          session_time %in% MACH_TIMES),
    # DIAMONDS: 8 items per row
    diam_rows     = n(),
    diam_missing  = sum(is.na(across(all_of(S8I_ITEMS)))),
    # Combined
    total_cells   = mach_rows * 1 + diam_rows * 8,
    total_missing = mach_missing + diam_missing,
    missing_pct   = total_missing / total_cells * 100,
    .groups = "drop"
  )

ids_excess_missing <- missing_summary %>% filter(missing_pct > 25) %>% pull(ID)
cat("\nExcluded >25% missing:", length(ids_excess_missing), "\n")

dat_states <- dat_states %>% filter(!ID %in% ids_excess_missing)

cat("\n=== FINAL STATE SAMPLE ===\n")
cat("N participants:", n_distinct(dat_states$ID), "\n")
cat("Total occasions:", nrow(dat_states), "\n")

# ============================================================
# PER-OCCASION MISSING DATA HANDLING
# DIAMONDS: >20% missing on one occasion (>=2 of 8 items) -> set to NA
# Mach: single aggregate score — already NA if not assessed
# ============================================================

diam_occ_flag <- dat_states %>%
  group_by(ID, session, session_time, groupID) %>%
  summarize(n_miss = sum(is.na(c_across(all_of(S8I_ITEMS)))),
            .groups = "drop") %>%
  filter(n_miss >= 2) %>%
  mutate(diam_flag = TRUE)

cat("\nDIAMONDS occasions set to NA (>20% missing):", nrow(diam_occ_flag), "\n")

dat_states <- dat_states %>%
  left_join(diam_occ_flag %>%
              select(ID, session, session_time, groupID, diam_flag),
            by = c("ID", "session", "session_time", "groupID")) %>%
  mutate(across(all_of(S8I_ITEMS),
                ~ ifelse(!is.na(diam_flag), NA_real_, .))) %>%
  select(-diam_flag)

# ============================================================
# SPLIT INTO MACH-ONLY AND DIAMONDS-ONLY DATASETS
# (Different timing structures -> separate files for RI-CLPM)
# ============================================================

dat_mach_states <- dat_states %>%
  filter(session_time %in% MACH_TIMES) %>%
  select(ID, groupID, session, session_time, all_of(MACH_STATE))

dat_diam_states <- dat_states %>%
  select(ID, groupID, session, session_time, all_of(S8I_ITEMS))

cat("\nMach state dataset:  N =", n_distinct(dat_mach_states$ID),
    "| rows =", nrow(dat_mach_states), "\n")
cat("DIAMONDS dataset:    N =", n_distinct(dat_diam_states$ID),
    "| rows =", nrow(dat_diam_states), "\n")

# ============================================================
# FINALIZE TRAIT DATA
# Grand-mean center SD4_mach_aggr_t for use as Level 2 predictor
# ============================================================

common_ids_final <- intersect(dat_trait_info$ID, dat_states$ID)
dat_trait_final  <- dat_trait_info %>% filter(ID %in% common_ids_final)

group_lookup    <- dat_states %>% distinct(ID, groupID)
dat_trait_final <- dat_trait_final %>%
  left_join(group_lookup, by = "ID") %>%
  select(ID, groupID, age, gender, everything())

dat_trait_final <- dat_trait_final %>%
  mutate(Mach_trait_gmc = scale(.data[[MACH_TRAIT]], scale = FALSE)[, 1])

# ============================================================
# SAVE ALL CLEANED DATASETS
# ============================================================

writexl::write_xlsx(dat_states,       "states_mach_cleaned.xlsx")
writexl::write_xlsx(dat_mach_states,  "states_mach_only.xlsx")
writexl::write_xlsx(dat_diam_states,  "states_diam_only.xlsx")
writexl::write_xlsx(dat_trait_final,  "traits_mach_final.xlsx")

cat("\nAll files saved. Proceed to 02_demos_desc.Rmd\n")

# ============================================================
# SUMMARY TABLES
# ============================================================

cat("\n=== MACH OBSERVATIONS PER SESSION ===\n")
dat_mach_states %>%
  group_by(session) %>%
  summarize(n_people   = n_distinct(ID),
            n_obs      = n(),
            n_non_na   = sum(!is.na(.data[[MACH_STATE]])),
            .groups = "drop") %>% print()

cat("\n=== SESSIONS PER PERSON (Mach, pre+post combined) ===\n")
dat_mach_states %>%
  group_by(ID) %>%
  summarize(n_sessions = n_distinct(session), .groups = "drop") %>%
  count(n_sessions, name = "n_people") %>% print()

cat("\n=== EXCLUSION SUMMARY ===\n")
cat("Started with N =", length(common_ids), "\n")
cat("Lost (zero variance):  ", nrow(no_var_mach), "\n")
cat("Lost (<4 sessions):    ", length(ids_too_few), "\n")
cat("Lost (>25% missing):   ", length(ids_excess_missing), "\n")
cat("Final N =", n_distinct(dat_states$ID), "\n")

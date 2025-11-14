# --- AEI task-level automation/augmentation from raw intermediate file ---
# Author: Shuvasish Sharma
# Requirements: tidyverse

library(tidyverse)
library(stringr)
library(readr)
library(openxlsx)
library(tidyr)
library(dplyr)

## Turning off scientific notation ##

options(scipen=999)


# -------- 0) load aei file in hugging face data/intermediate (release 15/09/2025)/ --------

aei <- read.csv("aei_raw_claude_ai_2025-08-04_to_2025-08-11.csv")

# -------- 2) Keep only task × collaboration intersections --------
aei_task_collab <- aei %>%
  filter(
    facet == "onet_task::collaboration",
    variable == "onet_task_collaboration_count"   # use counts for proper weighting
  ) %>%
  separate_wider_delim(
    cluster_name,
    delim = "::",
    names = c("onet_task", "collab_pattern"),
    too_many = "merge"
  )

# -------- 3) Map collaboration patterns to meta-classes --------
pattern_map <- c(
  "directive"      = "automation",
  "feedback_loop"  = "automation",
  "validation"     = "augmentation",
  "task_iteration" = "augmentation",
  "learning"       = "augmentation"
)

aei_task_collab <- aei_task_collab %>%
  mutate(
    collab_pattern = tolower(trimws(collab_pattern)),
    meta_class = pattern_map[collab_pattern]
  ) %>%
  filter(!is.na(meta_class))   # exclude none / not_classified

# -------- 4) Aggregate globally across all geographies --------
aei_global_task <- aei_task_collab %>%
  group_by(onet_task, meta_class) %>%
  summarise(conversations = sum(as.numeric(value), na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(
    names_from = meta_class,
    values_from = conversations,
    values_fill = 0
  ) %>%
  mutate(
    total = automation + augmentation,
    automation_pct = if_else(total > 0, 100 * automation / total, NA_real_),
    augmentation_pct = if_else(total > 0, 100 * augmentation / total, NA_real_)
  ) %>%
  arrange(desc(total))


# O*NET Task Statements (from your intermediate folder)
onet_tasks <- read.csv("onet_task_statements.csv") %>%
  rename(onet_task_text = `Task`,
         onet_soc_code  = `O.NET.SOC.Code`,
         onet_task_id   = `Task.ID`)

# 1) Normalization function ----------------------------------------------------
# - lowercase
# - collapse/remove all whitespace characters
# - remove any trailing full stops (., …) at the end
normalize_task_key <- function(x) {
  x |>
    str_to_lower() |>
    str_squish() |>
    str_replace_all("\\s+", "") |>         # remove ALL whitespace
    str_replace_all("[\\.\u2026]+$", "")   # strip trailing dots/ellipses
}

# 2) Build join keys -----------------------------------------------------------
aei_keyed <- aei_global_task %>%
  mutate(task_key = normalize_task_key(onet_task))

onet_keyed <- onet_tasks %>%
  mutate(task_key = normalize_task_key(onet_task_text))

# 3) Direct match on normalized key -------------------------------------------
task2soc <- aei_keyed %>%
  inner_join(onet_keyed %>% select(task_key, onet_task_text, onet_task_id, onet_soc_code),
             by = "task_key")

# Unmatched AEI tasks (for QA)
unmatched <- anti_join(aei_keyed %>% select(task_key, onet_task),
                       onet_keyed %>% select(task_key),
                       by = "task_key") %>%
  distinct()

matched_n   <- n_distinct(task2soc$task_key)
aei_total_n <- n_distinct(aei_keyed$task_key)
msg <- sprintf("Matched %.1f%% of AEI tasks to O*NET (%d / %d).",
               100 * matched_n / aei_total_n, matched_n, aei_total_n)
message("✅ ", msg)

# ---------- 3) Equal split across roles for shared tasks ----------
task_role_counts <- task2soc %>%
  distinct(task_key, onet_soc_code) %>%
  count(task_key, name = "n_roles")

task2soc_split <- task2soc %>%
  left_join(task_role_counts, by = "task_key") %>%
  mutate(split_w = 1 / n_roles) %>%
  mutate(
    automation_split   = as.numeric(automation)   * split_w,
    augmentation_split = as.numeric(augmentation) * split_w,
    total_split        = as.numeric(total)        * split_w
  )

# ---------- 4) Roll up to role (O*NET-SOC) ----------
role_summary <- task2soc_split %>%
  group_by(onet_soc_code) %>%
  summarise(
    automation   = sum(automation_split, na.rm = TRUE),
    augmentation = sum(augmentation_split, na.rm = TRUE),
    total        = sum(total_split,        na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    automation_pct   = if_else(total > 0, 100 * automation / total, NA_real_),
    augmentation_pct = if_else(total > 0, 100 * augmentation / total, NA_real_)
  ) %>%
  arrange(desc(total))

# ----------- 5) match with FoJ-ONET matched dataset ----

foj <- openxlsx::read.xlsx("foj_ONET_matched_2025.xlsx")

merged <- role_summary %>%
  left_join(
    foj %>%
      select(JobFam = Job.Fam, Occupation, Code),
    by = c("onet_soc_code" = "Code")
  )


# ----------- 6) match with foj_netgrowth dataset -----

netgrowth <- read.xlsx("netgrowth_filtered.xlsx")

merged <- merged %>% 
  left_join(
    netgrowth %>% 
      select(option, recalc),
    by = c("Occupation" = "option")
  )

merged <- merged %>% 
  drop_na(recalc)

# ----------- compute correlations for AEI automation/augmentation and FoJ increase/decline ------


cor(
  merged$augmentation_pct,
  merged$recalc,
  use = "complete.obs"
)


# ----------- 7) match with foj AI roles dataset ------

aijobs <- read.xlsx("aijobs_filtered.xlsx")

# convert long dataset to wide-format

aijobs <- aijobs %>% 
  pivot_wider(names_from = option_sub,
              values_from = c(count_option, count_total, share)
  )

# merge with AEI data

merged <- merged %>% 
  left_join(
    aijobs %>% 
      select(option, `share_Augmented by AI`, `share_Automated by AI`, `share_Not impacted by AI`),
    by = c("Occupation" = "option")
  )

merged <- merged %>% 
  drop_na(Occupation)

# replace NAs with zero in the FoJ data

merged <- merged %>%
  mutate(across(starts_with("share_"), ~ replace_na(., 0)))

# ----------- 8) compute correlations for AEI automation/augmentation and FoJ automation/augmentation ------


names(merged)

cor(
  merged$automation_pct,
  merged$`share_Automated by AI`,
  use = "complete.obs"
)

cor(
  merged$augmentation_pct,
  merged$`share_Augmented by AI`,
  use = "complete.obs"
)



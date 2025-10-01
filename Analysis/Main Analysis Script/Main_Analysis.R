################################################################################
# Main analysis script for Hurlstone, White, & Newell (2025). Sensitivity of 
# collective action to early warning signals of approaching climate tipping 
# points.
#
# This script reproduces all analyses and figures reported in the main article.
################################################################################

# Load dependencies
library(tidyverse)
library(dplyr)
library(ggplot2)
library(patchwork)
library(cowplot)
library(stringr)
library(ggbeeswarm)


################################################################################
# IMPORT DATA
################################################################################

# Import the sanitized final data file (Prolific IDs removed)
df_final <- read.csv("df_final.csv", check.names = FALSE)


################################################################################
# MAKE GROUP THE STATISTICAL UNIT OF INTEREST
################################################################################

# Create group-level summaries
group_summary <- df_final %>%
  group_by(id_in_subsession, treatment) %>%
  summarise(
    avg_proposal_round1 = mean(proposal_round1, na.rm = TRUE),
    avg_proposal_round6 = mean(proposal_round6, na.rm = TRUE),
    
    total_pledge_round1 = sum(pledge_round1, na.rm = TRUE),
    total_pledge_round6 = sum(pledge_round6, na.rm = TRUE),
    
    total_contribution_1_5 = sum(contribution_round1 + contribution_round2 +
                                   contribution_round3 + contribution_round4 +
                                   contribution_round5, na.rm = TRUE),
    total_contribution_6_10 = sum(contribution_round6 + contribution_round7 +
                                    contribution_round8 + contribution_round9 +
                                    contribution_round10, na.rm = TRUE),
    total_contribution_all = sum(total_contribution, na.rm = TRUE),
    .groups = "drop"
  )

# Add derived variables
group_summary <- group_summary %>%
  mutate(
    avg_proposal = (avg_proposal_round1 + avg_proposal_round6) / 2,
    avg_total_pledge = (total_pledge_round1 + total_pledge_round6) / 2
  )

# Re-order the summary variables
group_summary <- group_summary %>%
  select(
    id_in_subsession,
    treatment,
    avg_proposal_round1,
    avg_proposal_round6,
    avg_proposal,
    total_pledge_round1,
    total_pledge_round6,
    avg_total_pledge,
    total_contribution_1_5,
    total_contribution_6_10,
    total_contribution_all
  )
view(group_summary)


################################################################################
# CHECK FOR OUTLIERS
################################################################################

# ==== UNIVARIATE OUTLIERS======================================================

#---- Standard Boxplots --------------------------------------------------------

# Select relevant variables
boxplot_data <- group_summary %>%
  select(
    id_in_subsession,
    treatment,
    avg_proposal_round1,
    avg_proposal_round6,
    total_pledge_round1,
    total_pledge_round6,
    total_contribution_all
  ) %>%
  pivot_longer(
    cols = -c(id_in_subsession, treatment),
    names_to = "variable",
    values_to = "value"
  )

# Order treatments
boxplot_data$treatment <- factor(
  boxplot_data$treatment,
  levels = c("100", "50-150", "150", "100-200", "135-165", "145-155")
)

# Plot boxplots by treatment, faceted by variable
ggplot(boxplot_data, aes(x = treatment, y = value, fill = treatment)) +
  geom_boxplot(outlier.color = "red", outlier.shape = 8) +
  facet_wrap(~ variable, scales = "free_y", ncol = 2) +
  scale_fill_manual(values = c("#00AFF0","#FF0400","#7DD8F6","#FF7F7F","#E88D30","#F6C98E")) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
    axis.title.x = element_blank(),
    axis.title.y = element_blank(),
    strip.text = element_text(size = 12, face = "bold"),
    legend.position = "none"
  )

#---- Boxplots + IQR Method ----------------------------------------------------

# Select relevant variables
boxplot_data <- group_summary %>%
  select(
    id_in_subsession,
    treatment,
    avg_proposal_round1,
    avg_proposal_round6,
    total_pledge_round1,
    total_pledge_round6,
    total_contribution_all
  ) %>%
  pivot_longer(
    cols = -c(id_in_subsession, treatment),
    names_to = "variable",
    values_to = "value"
  )

# Order treatments
boxplot_data$treatment <- factor(
  boxplot_data$treatment,
  levels = c("100", "50-150", "150", "100-200", "135-165", "145-155")
)

# Function to flag outliers by variable
flag_outliers <- function(df) {
  df %>%
    group_by(variable) %>%
    mutate(
      Q1 = quantile(value, 0.25, na.rm = TRUE),
      Q3 = quantile(value, 0.75, na.rm = TRUE),
      IQR = Q3 - Q1,
      lower = Q1 - 1.5 * IQR,
      upper = Q3 + 1.5 * IQR,
      is_outlier = value < lower | value > upper
    ) %>%
    ungroup()
}

# Flag outliers
boxplot_data_outliers <- flag_outliers(boxplot_data)

# Plot with labels for outliers
ggplot(boxplot_data_outliers, aes(x = treatment, y = value, fill = treatment)) +
  geom_boxplot(outlier.shape = NA) + # hide default outlier points
  geom_jitter(width = 0.15, alpha = 0.5) + # show all points
  geom_text(
    data = subset(boxplot_data_outliers, is_outlier),
    aes(label = id_in_subsession),
    vjust = -0.5,
    size = 3,
    color = "black"
  ) +
  facet_wrap(~ variable, scales = "free_y", ncol = 2) +
  scale_fill_manual(values = c("#00AFF0","#FF0400","#7DD8F6","#FF7F7F","#E88D30","#F6C98E")) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
    axis.title.x = element_blank(),
    axis.title.y = element_blank(),
    strip.text = element_text(size = 12, face = "bold"),
    legend.position = "none"
  )


# ==== MULTIVARIATE OUTLIERS ===================================================

# Select numeric variables only
numeric_vars <- group_summary %>%
  select(
    avg_proposal_round1,
    avg_proposal_round6,
    total_pledge_round1,
    total_pledge_round6,
    total_contribution_all
  )

# Compute Mahalanobis distance
md <- mahalanobis(
  numeric_vars,
  colMeans(numeric_vars, na.rm = TRUE),
  cov(numeric_vars, use = "complete.obs")
)

# Cutoff for 97.5% confidence
cutoff <- qchisq(0.95, df = ncol(numeric_vars))

# Flag outliers
outliers_multivariate <- which(md > cutoff)

# View flagged groups with treatment info
group_summary[outliers_multivariate, c("id_in_subsession", "treatment")]

# Inspect the top few groups even if below cutoff
top_outliers <- order(md, decreasing = TRUE)[1:5]
group_summary[top_outliers, c("id_in_subsession", "treatment")]

# Plot to see if a few are relatively high
plot(md, main = "Mahalanobis Distance", ylab = "Distance", pch = 19)
abline(h = cutoff, col = "red", lwd = 2)


################################################################################
# DESCRIPTIVE STATISTICS
################################################################################

# ==== DEMOGRAPHICS=============================================================

# Identify columns
age_col    <- "age"
gender_col <- "gender"
stopifnot(!is.na(age_col), !is.na(gender_col))

treat_levels <- c("100","50-150","150","100-200","135-165","145-155")

# Demographics dataframe 
df_demo <- df_final %>%
  transmute(
    treatment = if ("treatment" %in% names(df_final))
      factor(treatment, levels = treat_levels) else factor("All"),
    age    = suppressWarnings(as.numeric(.data[[age_col]])),
    gender_raw = .data[[gender_col]]
  ) %>%
  mutate(
    # clean gender to Male/Female/NA
    gender = str_to_lower(trimws(as.character(gender_raw))),
    gender = case_when(
      gender %in% c("m","male")   ~ "Male",
      gender %in% c("f","female") ~ "Female",
      TRUE                        ~ NA_character_
    )
  )

# Age descriptives
age_overall <- df_demo %>%
  summarise(
    N_nonmissing = sum(!is.na(age)),
    Missing      = sum(is.na(age)),
    Mean         = mean(age, na.rm = TRUE),
    SD           = sd(age, na.rm = TRUE),
    Median       = median(age, na.rm = TRUE),
    Q1           = quantile(age, 0.25, na.rm = TRUE),
    Q3           = quantile(age, 0.75, na.rm = TRUE),
    Min          = min(age, na.rm = TRUE),
    Max          = max(age, na.rm = TRUE)
  )

age_by_treatment <- df_demo %>%
  group_by(treatment) %>%
  summarise(
    N_nonmissing = sum(!is.na(age)),
    Missing      = sum(is.na(age)),
    Mean         = mean(age, na.rm = TRUE),
    SD           = sd(age, na.rm = TRUE),
    Median       = median(age, na.rm = TRUE),
    Q1           = quantile(age, 0.25, na.rm = TRUE),
    Q3           = quantile(age, 0.75, na.rm = TRUE),
    Min          = min(age, na.rm = TRUE),
    Max          = max(age, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(treatment)

# Gender counts & percentages
gender_overall <- df_demo %>%
  summarise(
    Male   = sum(gender == "Male", na.rm = TRUE),
    Female = sum(gender == "Female", na.rm = TRUE),
    Missing = sum(is.na(gender))
  ) %>%
  mutate(
    Known_total = Male + Female,
    Pct_Male    = 100 * Male   / ifelse(Known_total > 0, Known_total, NA),
    Pct_Female  = 100 * Female / ifelse(Known_total > 0, Known_total, NA)
  )

# By treatment
gender_by_treatment <- df_demo %>%
  group_by(treatment) %>%
  summarise(
    Male    = sum(gender == "Male", na.rm = TRUE),
    Female  = sum(gender == "Female", na.rm = TRUE),
    Missing = sum(is.na(gender)),
    .groups = "drop"
  ) %>%
  mutate(
    Known_total = Male + Female,
    Pct_Male    = 100 * Male   / ifelse(Known_total > 0, Known_total, NA),
    Pct_Female  = 100 * Female / ifelse(Known_total > 0, Known_total, NA)
  ) %>%
  arrange(treatment)

# Tidy long gender table with percents
gender_by_treatment_long <- df_demo %>%
  mutate(gender = factor(gender, levels = c("Male","Female"))) %>%
  count(treatment, gender, name = "n") %>%
  group_by(treatment) %>%
  mutate(
    Known_total = sum(n[!is.na(gender)]),
    percent_known = ifelse(!is.na(gender), 100 * n / Known_total, NA_real_)
  ) %>%
  ungroup() %>%
  arrange(treatment, desc(gender))

# ==== DEPENDENT MEASURES ======================================================

# Get all numeric summary columns, excluding group ID
variables_to_describe <- group_summary %>%
  select(-id_in_subsession, -treatment) %>%
  names()

# Define the desired row order for variables
desired_order <- c(
    "avg_proposal_round1",
    "avg_proposal_round6",
    "avg_proposal",
    "total_pledge_round1",
    "total_pledge_round6",
    "avg_total_pledge",
    "total_contribution_1_5",
    "total_contribution_6_10",
    "total_contribution_all"
)

# Bootstrap CI for the median (percentile CI)
boot_ci_median <- function(x, B = 2000, conf = 0.95, seed = 123) {
  x <- x[is.finite(x)]
  if (length(x) < 2) return(c(NA_real_, NA_real_))
  if (!is.null(seed)) set.seed(seed)          # reproducible
  meds <- replicate(B, median(sample(x, replace = TRUE)))
  alpha <- (1 - conf) / 2
  stats::quantile(meds, probs = c(alpha, 1 - alpha), names = FALSE, na.rm = TRUE)
}

descriptives_by_treatment <- group_summary %>%
  pivot_longer(
    cols = all_of(variables_to_describe),
    names_to = "variable",
    values_to = "value"
  ) %>%
  group_by(treatment, variable) %>%
  dplyr::group_modify(~{
    v  <- .x$value
    ci <- boot_ci_median(v, B = 2000, conf = 0.95)
    tibble::tibble(
      N      = sum(!is.na(v)),
      median = median(v, na.rm = TRUE),
      Q1     = quantile(v, 0.25, na.rm = TRUE),
      Q3     = quantile(v, 0.75, na.rm = TRUE),
      IQR    = IQR(v, na.rm = TRUE),
      median_CI_low  = ci[1],
      median_CI_high = ci[2]
    )
  }) %>%
  ungroup() %>%
  mutate(variable = factor(variable, levels = desired_order)) %>%
  arrange(variable, treatment)

# View descriptive statistics
view(descriptives_by_treatment)


################################################################################
# ANALYSIS 
################################################################################

# ==== CONTRIUTIONS ============================================================

# ---- Compare total contributions by treatment --------------------------------

# .... Low-threshold comparisons ...............................................

# Select the relevant treatments
contributions_all <- group_summary |>
  subset(!is.na(total_contribution_all) & !is.na(treatment)) |>
  transform(treatment = factor(
    treatment,
    levels = c("100","50-150","135-165","145-155")
  ))

# Kruskal–Wallis
kw <- kruskal.test(total_contribution_all ~ treatment, data = contributions_all)
kw

# Function for Wilcoxon (Mann–Whitney) comparisons
wilcox_contrast <- function(dat, y, g, levA, levB,
  alternative = "two.sided",
  conf.level  = 0.95,
  correct     = TRUE,
  exact       = FALSE) {
  
  # Keep two groups, drop NAs in outcome, fix factor order
  sub <- dat %>%
    dplyr::filter(.data[[g]] %in% c(levA, levB)) %>%
    dplyr::select(dplyr::all_of(c(y, g))) %>%
    dplyr::filter(!is.na(.data[[y]])) %>%
    dplyr::mutate(!!g := factor(.data[[g]], levels = c(levA, levB)))
  
  xA <- sub %>% dplyr::filter(.data[[g]] == levA) %>% dplyr::pull(dplyr::all_of(y))
  xB <- sub %>% dplyr::filter(.data[[g]] == levB) %>% dplyr::pull(dplyr::all_of(y))
  n1 <- length(xA); n2 <- length(xB)
  if (n1 == 0 || n2 == 0) stop("One of the groups has no data after filtering.")
  
  pooled <- c(xA, xB)
  grp    <- c(rep("A", n1), rep("B", n2))
  rks    <- rank(pooled, ties.method = "average")      
  W_A    <- sum(rks[grp == "A"])                       
  U_A    <- W_A - n1 * (n1 + 1) / 2
  U_B    <- n1 * n2 - U_A
  Umin   <- min(U_A, U_B)                              
  
  # Sanity guard: U must be in [0, n1*n2]
  if (U_A < 0 || U_A > n1 * n2 || U_B < 0 || U_B > n1 * n2) {
    warning("Computed U outside [0, n1*n2]; check inputs. Using manual ranks anyway.")
  }
  
  wt <- suppressWarnings(
    stats::wilcox.test(xA, xB,
                       alternative = alternative,
                       conf.int    = TRUE,
                       conf.level  = conf.level,
                       exact       = exact,
                       correct     = correct)
  )
  
  N  <- n1 + n2
  mu <- n1 * n2 / 2
  ti <- as.numeric(table(pooled))                      
  tie_term <- sum(ti * (ti - 1) * (ti + 1))
  sigma2 <- n1 * n2 * (N + 1) / 12 -
    (n1 * n2) * tie_term / (12 * N * (N - 1))
  sigma <- sqrt(max(sigma2, 0))
  cc <- if (correct) 0.5 * sign(U_A - mu) else 0      
  Z <- if (sigma > 0) (U_A - mu - cc) / sigma else NA_real_
  r <- if (is.na(Z)) NA_real_ else Z / sqrt(N)
  
  # Common-language effect size: A = P(X_A > X_B)
  A <- U_A / (n1 * n2)
  
  data.frame(
    contrast = paste(levA, "vs", levB),
    n_A = n1, n_B = n2,
    median_A = stats::median(xA, na.rm = TRUE),
    median_B = stats::median(xB, na.rm = TRUE),
    HL_diff  = unname(wt$estimate),               
    CI_low   = wt$conf.int[1],
    CI_high  = wt$conf.int[2],
    W_A = W_A,
    U_A = U_A, U_B = U_B,
    U   = Umin,                           
    Z = Z, p = wt$p.value, r = r, A = A,
    stringsAsFactors = FALSE
  )
}

# Planned contrasts
pairs <- list(
  c("100","50-150"),
  c("50-150","135-165"),
  c("50-150","145-155")
)

out_list <- lapply(pairs, function(p) wilcox_contrast(contributions_all, "total_contribution_all", "treatment", p[1], p[2]))
contrasts_raw <- do.call(rbind, out_list)

# Include Holm correction
contrasts <- contrasts_raw %>%
  mutate(p_adj_holm = p.adjust(p, method = "holm")) %>%
  arrange(p_adj_holm)

contrasts

# .... High-threshold comparisons ..............................................

# Select the relevant treatments
contributions_all <- group_summary |>
  subset(!is.na(total_contribution_all) & !is.na(treatment)) |>
  transform(treatment = factor(
    treatment,
    levels = c("150","100-200","135-165","145-155")
  ))

# Kruskal–Wallis
kw <- kruskal.test(total_contribution_all ~ treatment, data = contributions_all)
kw

# Planned contrasts
pairs <- list(
  c("150","100-200"),
  c("100-200","135-165"),
  c("100-200","145-155")
)

out_list <- lapply(pairs, function(p) wilcox_contrast(contributions_all, "total_contribution_all", "treatment", p[1], p[2]))
contrasts_raw <- do.call(rbind, out_list)

# Include Holm correction
contrasts <- contrasts_raw %>%
  mutate(p_adj_holm = p.adjust(p, method = "holm")) %>%
  arrange(p_adj_holm)

contrasts

# ---- Compare Round 1-5 contributions by treatment ----------------------------

# .... Low-threshold comparisons ...............................................

# Select the relevant treatments
contributions_rounds_1_5 <- group_summary |>
  subset(!is.na(total_contribution_1_5) & !is.na(treatment)) |>
  transform(treatment = factor(
    treatment,
    levels = c("100","50-150","135-165","145-155")
  ))

# Kruskal–Wallis
kw <- kruskal.test(total_contribution_1_5 ~ treatment, data = contributions_rounds_1_5)
kw

# Planned contrasts
pairs <- list(
  c("100","50-150"),
  c("50-150","135-165"),
  c("50-150","145-155")
)

out_list <- lapply(pairs, function(p) wilcox_contrast(contributions_rounds_1_5, "total_contribution_1_5", "treatment", p[1], p[2]))
contrasts_raw <- do.call(rbind, out_list)

# Include Holm correction
contrasts <- contrasts_raw %>%
  mutate(p_adj_holm = p.adjust(p, method = "holm")) %>%
  arrange(p_adj_holm)

contrasts

# .... High-threshold comparisons ..............................................

# Select the relevant treatments
contributions_rounds_1_5 <- group_summary |>
  subset(!is.na(total_contribution_1_5) & !is.na(treatment)) |>
  transform(treatment = factor(
    treatment,
    levels = c("150","100-200","135-165","145-155")
  ))

# Kruskal–Wallis
kw <- kruskal.test(total_contribution_1_5 ~ treatment, data = contributions_rounds_1_5)
kw

# Planned contrasts
pairs <- list(
  c("150","100-200"),
  c("100-200","135-165"),
  c("100-200","145-155")
)

out_list <- lapply(pairs, function(p) wilcox_contrast(contributions_rounds_1_5, "total_contribution_1_5", "treatment", p[1], p[2]))
contrasts_raw <- do.call(rbind, out_list)

# Include Holm correction
contrasts <- contrasts_raw %>%
  mutate(p_adj_holm = p.adjust(p, method = "holm")) %>%
  arrange(p_adj_holm)

contrasts

# ---- Compare Round 6-10 contributions by treatment ---------------------------

# .... Low-threshold comparisons ...............................................

# Select the relevant treatments
contributions_rounds_6_10 <- group_summary |>
  subset(!is.na(total_contribution_6_10) & !is.na(treatment)) |>
  transform(treatment = factor(
    treatment,
    levels = c("100","50-150","135-165","145-155")
  ))

# Kruskal–Wallis
kw <- kruskal.test(total_contribution_6_10 ~ treatment, data = contributions_rounds_6_10)
kw

# Planned contrasts
pairs <- list(
  c("100","50-150"),
  c("50-150","135-165"),
  c("50-150","145-155")
)

out_list <- lapply(pairs, function(p) wilcox_contrast(contributions_rounds_6_10, "total_contribution_6_10", "treatment", p[1], p[2]))
contrasts_raw <- do.call(rbind, out_list)

# Include Holm correction
contrasts <- contrasts_raw %>%
  mutate(p_adj_holm = p.adjust(p, method = "holm")) %>%
  arrange(p_adj_holm)

contrasts

# .... High-threshold comparisons ..............................................

# Select the relevant treatments
contributions_rounds_6_10 <- group_summary |>
  subset(!is.na(total_contribution_6_10) & !is.na(treatment)) |>
  transform(treatment = factor(
    treatment,
    levels = c("150","100-200","135-165","145-155")
  ))

# Kruskal–Wallis
kw <- kruskal.test(total_contribution_6_10 ~ treatment, data = contributions_rounds_6_10)
kw

# Planned contrasts
pairs <- list(
  c("150","100-200"),
  c("100-200","135-165"),
  c("100-200","145-155")
)

out_list <- lapply(pairs, function(p) wilcox_contrast(contributions_rounds_6_10, "total_contribution_6_10", "treatment", p[1], p[2]))
contrasts_raw <- do.call(rbind, out_list)

# Include Holm correction
contrasts <- contrasts_raw %>%
  mutate(p_adj_holm = p.adjust(p, method = "holm")) %>%
  arrange(p_adj_holm)

contrasts

# ==== PERCENTAGE OF GROUPS CONTRIBUTING 100/150 TOKENS OR MORE ================

# Create binary success variables for each group
threshold_long <- group_summary %>%
  mutate(
    meets_100 = total_contribution_all >= 100,
    meets_150 = total_contribution_all >= 150
  ) %>%
  select(id_in_subsession, treatment, meets_100, meets_150) %>%
  pivot_longer(
    cols = c(meets_100, meets_150),
    names_to = "threshold",
    values_to = "success"
  ) %>%
  mutate(
    threshold = recode(threshold,
                       "meets_100" = "100",
                       "meets_150" = "150"),
    threshold = factor(threshold, levels = c("100", "150"))
  )

# Make sure treatment is ordered correctly
threshold_long <- threshold_long %>%
  mutate(
    treatment = factor(
      treatment,
      levels = c("50-150", "100", "150", "100-200", "135-165", "145-155")
    )
  )

# ---- 100-token analysis ------------------------------------------------------

# Filter for threshold 100
threshold_100 <- threshold_long %>%
  filter(threshold == "100")

# .... Low-threshold analysis ..................................................

# Omnibus fisher test
omni_groups <- c("100", "50-150", "135-165", "145-155")

omni_df <- threshold_100 %>%
  filter(treatment %in% omni_groups) %>%
  mutate(
    # ensure both success levels exist in the table even if one is absent in data
    success   = factor(success, levels = c(FALSE, TRUE)),
    treatment = factor(treatment, levels = omni_groups)
  )

# 2 (success) × 4 (treatments) contingency table
omni_tab <- table(omni_df$success, omni_df$treatment)

# Exact omnibus test of independence across the four treatments
omnibus_fisher <- fisher.test(omni_tab)
omnibus_fisher

# Function for running focused Fisher's comparisons
run_fisher <- function(data, treat_a, treat_b) {
  tab <- table(
    data$success[data$treatment %in% c(treat_a, treat_b)],
    data$treatment[data$treatment %in% c(treat_a, treat_b)]
  )

  # Check if table is 2x2 (both successes and failures present)
  if (nrow(tab) < 2 || ncol(tab) < 2) {
    return(list(
      comparison = paste(treat_a, "vs", treat_b),
      message = "No variability (all TRUE or all FALSE)"
    ))
  } else {
    return(list(
      comparison = paste(treat_a, "vs", treat_b),
      result = fisher.test(tab)
    ))
  }
}

# Comparison list
comparisons <- list(
  c("100","50-150"),
  c("50-150", "135-165"),
  c("50-150", "145-155")
)

# Run tests
fisher_results <- lapply(comparisons, function(pair) {
  run_fisher(threshold_100, pair[1], pair[2])
})

# Summarise results
names(fisher_results) <- c("100 vs 50-150", "50-150 vs 135-165", "50-150 vs 145-155")
fisher_results

# .... High-threshold analysis .................................................

# Omnibus fisher test
omni_groups <- c("150", "100-200", "135-165", "145-155")

omni_df <- threshold_100 %>%
  filter(treatment %in% omni_groups) %>%
  mutate(
    # ensure both success levels exist in the table even if one is absent in data
    success   = factor(success, levels = c(FALSE, TRUE)),
    treatment = factor(treatment, levels = omni_groups)
  )

# 2 (success) × 4 (treatments) contingency table
omni_tab <- table(omni_df$success, omni_df$treatment)

# Exact omnibus test of independence across the four treatments
omnibus_fisher <- fisher.test(omni_tab)
omnibus_fisher

# ---- 150-token analysis ------------------------------------------------------

# Filter for threshold 150
threshold_150 <- threshold_long %>%
  filter(threshold == "150")

# .... High-threshold analysis .................................................

# Omnibus fisher test
omni_groups <- c("150", "100-200", "135-165", "145-155")

omni_df <- threshold_150 %>%
  filter(treatment %in% omni_groups) %>%
  mutate(
    # ensure both success levels exist in the table even if one is absent in data
    success   = factor(success, levels = c(FALSE, TRUE)),
    treatment = factor(treatment, levels = omni_groups)
  )

# 2 (success) × 4 (treatments) contingency table
omni_tab <- table(omni_df$success, omni_df$treatment)

# Exact omnibus test of independence across the four treatments
omnibus_fisher <- fisher.test(omni_tab)
omnibus_fisher

# Comparison list
comparisons <- list(
  c("150","100-200"),
  c("100-200", "135-165"),
  c("100-200", "145-155")
)

# Run tests
fisher_results <- lapply(comparisons, function(pair) {
  run_fisher(threshold_150, pair[1], pair[2])
})

# Summarise results
names(fisher_results) <- c("150 vs 100-200", "100-200 vs 135-165", "100-200 vs 145-155")
fisher_results

# ==== PERCENTAGE OF GROUPS CONTRIBUTING 98/148 TOKENS OR MORE =================

# Create binary success variables for each group
threshold_long <- group_summary %>%
  mutate(
    meets_98 = total_contribution_all >= 98,
    meets_148 = total_contribution_all >= 148
  ) %>%
  select(id_in_subsession, treatment, meets_98, meets_148) %>%
  pivot_longer(
    cols = c(meets_98, meets_148),
    names_to = "threshold",
    values_to = "success"
  ) %>%
  mutate(
    threshold = recode(threshold,
                       "meets_98" = "98",
                       "meets_148" = "148"),
    threshold = factor(threshold, levels = c("98", "148"))
  )

# Make sure treatment is ordered correctly
threshold_long <- threshold_long %>%
  mutate(
    treatment = factor(
      treatment,
      levels = c("50-150", "100", "150", "100-200", "135-165", "145-155")
    )
  )

# ---- 98-token analysis -------------------------------------------------------

# Filter for threshold 98
threshold_98 <- threshold_long %>%
  filter(threshold == "98")

# .... Low-threshold analysis ..................................................

# Omnibus fisher test
omni_groups <- c("100", "50-150", "135-165", "145-155")

omni_df <- threshold_98 %>%
  filter(treatment %in% omni_groups) %>%
  mutate(
    # ensure both success levels exist in the table even if one is absent in data
    success   = factor(success, levels = c(FALSE, TRUE)),
    treatment = factor(treatment, levels = omni_groups)
  )

# 2 (success) × 4 (treatments) contingency table
omni_tab <- table(omni_df$success, omni_df$treatment)

# Exact omnibus test of independence across the four treatments
omnibus_fisher <- fisher.test(omni_tab)
omnibus_fisher

# Comparison list
comparisons <- list(
  c("100","50-150"),
  c("50-150", "135-165"),
  c("50-150", "145-155")
)

# Run tests
fisher_results <- lapply(comparisons, function(pair) {
  run_fisher(threshold_98, pair[1], pair[2])
})

# Summarise results
names(fisher_results) <- c("100 vs 50-150", "50-150 vs 135-165", "50-150 vs 145-155")
fisher_results

# .... High-threshold analysis .................................................

# Omnibus fisher test
omni_groups <- c("150", "100-200", "135-165", "145-155")

omni_df <- threshold_98 %>%
  filter(treatment %in% omni_groups) %>%
  mutate(
    # ensure both success levels exist in the table even if one is absent in data
    success   = factor(success, levels = c(FALSE, TRUE)),
    treatment = factor(treatment, levels = omni_groups)
  )

# 2 (success) × 4 (treatments) contingency table
omni_tab <- table(omni_df$success, omni_df$treatment)

# Exact omnibus test of independence across the four treatments
omnibus_fisher <- fisher.test(omni_tab)
omnibus_fisher

# ---- 148-token analysis ------------------------------------------------------

# Filter for threshold 148
threshold_148 <- threshold_long %>%
  filter(threshold == "148")

# .... High-threshold analysis .................................................

# Omnibus fisher test
omni_groups <- c("150", "100-200", "135-165", "145-155")

omni_df <- threshold_148 %>%
  filter(treatment %in% omni_groups) %>%
  mutate(
    # ensure both success levels exist in the table even if one is absent in data
    success   = factor(success, levels = c(FALSE, TRUE)),
    treatment = factor(treatment, levels = omni_groups)
  )

# 2 (success) × 4 (treatments) contingency table
omni_tab <- table(omni_df$success, omni_df$treatment)

# Exact omnibus test of independence across the four treatments
omnibus_fisher <- fisher.test(omni_tab)
omnibus_fisher

# Comparison list
comparisons <- list(
  c("150","100-200"),
  c("100-200", "135-165"),
  c("100-200", "145-155")
)

# Run tests
fisher_results <- lapply(comparisons, function(pair) {
  run_fisher(threshold_150, pair[1], pair[2])
})

# Summarise results
names(fisher_results) <- c("150 vs 100-200", "100-200 vs 135-165", "100-200 vs 145-155")
fisher_results


################################################################################
# PLOTS
################################################################################

# ==== CONTRIBUTIONS + EQUILIBRIA ==============================================

# Prepare data
plot_data <- descriptives_by_treatment %>%
  filter(variable %in% c("total_contribution_all",
                         "total_contribution_1_5",
                         "total_contribution_6_10")) %>%
  mutate(
    Panel = dplyr::recode(variable,
                          "total_contribution_all"  = "Total (Rounds 1–10)",
                          "total_contribution_1_5"  = "Rounds 1–5",
                          "total_contribution_6_10" = "Rounds 6–10"
    ),
    treatment = factor(
      treatment,
      levels = c("100","50-150","150","100-200","135-165","145-155")
    )
  )
t_labels <- c("100","50/150","150","100/200","135/165","145/155")

# Bar fill palette (no outlines)
fill_col <- c("#00AFF0","#FF0400","#7DD8F6","#FF7F7F","#E88D30","#F6C98E")

# Equilibria: TOTAL (Rounds 1–10)
eq_df <- tibble::tribble(
  ~treatment,  ~eq_type,       ~eq_value,
  "100-200",   "Cooperative",   144.44,
  "100-200",   "Nash",          107.41,
  "50-150",    "Cooperative",   119.44,
  "50-150",    "Nash",           65.74,
  "100",       "Cooperative",   100.00,
  "100",       "Nash",          100.00,
  "135-165",   "Cooperative",   165.00,
  "135-165",   "Nash",          143.06,
  "145-155",   "Cooperative",   155.00,
  "145-155",   "Nash",          153.24,
  "150",       "Cooperative",   150.00,
  "150",       "Nash",          150.00
) %>%
  mutate(
    treatment = factor(treatment,
                       levels = c("100","50-150","150","100-200","135-165","145-155")
    ),
    Panel = "Total (Rounds 1–10)"
  )

# Equilibria: Rounds 1–5 and 6–10 
eq_rounds <- tribble(
  ~Panel,         ~treatment, ~eq_type,       ~eq_value,
  # Rounds 1–5
  "Rounds 1–5",   "100",      "Cooperative",   50.00,
  "Rounds 1–5",   "100",      "Nash",          50.00,
  "Rounds 1–5",   "50-150",   "Cooperative",   59.72,
  "Rounds 1–5",   "50-150",   "Nash",          32.87,
  "Rounds 1–5",   "150",      "Cooperative",   75.00,
  "Rounds 1–5",   "150",      "Nash",          75.00,
  "Rounds 1–5",   "100-200",  "Cooperative",   72.22,
  "Rounds 1–5",   "100-200",  "Nash",          53.70,
  "Rounds 1–5",   "135-165",  "Cooperative",   59.72,
  "Rounds 1–5",   "135-165",  "Nash",          32.87,
  "Rounds 1–5",   "145-155",  "Cooperative",   59.72,
  "Rounds 1–5",   "145-155",  "Nash",          32.87,
  # Rounds 6–10
  "Rounds 6–10",  "100",      "Cooperative",   50.00,
  "Rounds 6–10",  "100",      "Nash",          50.00,
  "Rounds 6–10",  "50-150",   "Cooperative",   59.72,
  "Rounds 6–10",  "50-150",   "Nash",          32.87,
  "Rounds 6–10",  "150",      "Cooperative",   75.00,
  "Rounds 6–10",  "150",      "Nash",          75.00,
  "Rounds 6–10",  "100-200",  "Cooperative",   72.22,
  "Rounds 6–10",  "100-200",  "Nash",          53.70,
  "Rounds 6–10",  "135-165",  "Cooperative",  100.00,
  "Rounds 6–10",  "135-165",  "Nash",         100.00,
  "Rounds 6–10",  "145-155",  "Cooperative",   95.28,
  "Rounds 6–10",  "145-155",  "Nash",         100.00
) %>%
  mutate(
    treatment = factor(
      treatment,
      levels = c("100","50-150","150","100-200","135-165","145-155")
    )
  )

# Add Adjusted Nash points for Rounds 6–10
eq_rounds_extra <- tibble::tribble(
  ~Panel,        ~treatment, ~eq_type,        ~eq_value,
  "Rounds 6–10", "135-165",  "Adjusted Nash",  83.34,
  "Rounds 6–10", "145-155",  "Adjusted Nash",  93.52
) %>%
  mutate(treatment = factor(treatment,
                            levels = c("100","50-150","150","100-200","135-165","145-155")))

eq_rounds <- dplyr::bind_rows(eq_rounds, eq_rounds_extra)

# Combine all equilibria in one table
eq_all <- bind_rows(
  eq_df %>% select(Panel, treatment, eq_type, eq_value),
  eq_rounds %>% select(Panel, treatment, eq_type, eq_value)
) %>%
  mutate(
    Panel = factor(Panel, levels = c("Total (Rounds 1–10)", "Rounds 1–5", "Rounds 6–10")),
    treatment = factor(treatment, levels = c("100","50-150","150","100-200","135-165","145-155"))
  )

eq_levels <- c("Cooperative", "Nash", "Adjusted Nash")

eq_all <- eq_all %>%
  dplyr::mutate(eq_type = factor(eq_type, levels = eq_levels))

# Reusable panel builder
bar_ci_panel <- function(df, title, y_limits = NULL, y_break_by = NULL, y_breaks = NULL) {
  p <- ggplot(df, aes(treatment, median, fill = treatment)) +
    geom_col(width = 0.7, colour = NA) +  # no outlines
    geom_errorbar(aes(ymin = median_CI_low, ymax = median_CI_high),
                  width = 0.15, size = 0.5, colour = "black") +
    scale_fill_manual(values = fill_col) +
    scale_x_discrete(labels = t_labels) +
    labs(x = "Treatment", y = "Median Group Contribution", title = title) +
    theme_bw() +
    theme(panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.border     = element_rect(colour = "black", fill = NA),
          axis.title.x     = element_text(face = "bold"),
          axis.title.y     = element_text(face = "bold"),
          legend.position  = "none",
          plot.title       = element_text(size = 13, face = "bold", hjust = 0))
  
  # break priority: explicit > computed from limits + step
  if (!is.null(y_breaks)) {
    p <- p + scale_y_continuous(breaks = y_breaks)
  } else if (!is.null(y_limits) && !is.null(y_break_by)) {
    p <- p + scale_y_continuous(breaks = seq(y_limits[1], y_limits[2], by = y_break_by))
  }
  if (!is.null(y_limits)) p <- p + coord_cartesian(ylim = y_limits)
  p
}

# Build panels ...
# Total
p_total <- bar_ci_panel(
  filter(plot_data, Panel == "Total (Rounds 1–10)"),
  "Total (Rounds 1–10)",
  y_limits   = c(50, 180),
  y_break_by = 25
)

# Rounds 1–5
p_1_5 <- bar_ci_panel(
  filter(plot_data, Panel == "Rounds 1–5"),
  "Rounds 1–5",
  y_limits   = c(30, 105),
  y_break_by = 10
)

# Rounds 6–10
p_6_10 <- bar_ci_panel(
  filter(plot_data, Panel == "Rounds 6–10"),
  "Rounds 6–10",
  y_limits   = c(30, 105),
  y_break_by = 10
)

# Overlay equilibria markers
eq_cols   <- c(Cooperative = "#111111", Nash = "#6D6D6D", `Adjusted Nash` = "#9E9E9E")
eq_shapes <- c(Cooperative = 17,        Nash = 19,        `Adjusted Nash` = 15) # triangle, circle, square

# Ensure factor levels include all three
eq_levels <- c("Cooperative", "Nash", "Adjusted Nash")
eq_all <- eq_all %>% dplyr::mutate(eq_type = factor(eq_type, levels = eq_levels))

# Real points for the Total panel
p_total <- p_total +
  geom_point(
    data = dplyr::filter(eq_all, Panel == "Total (Rounds 1–10)"),
    aes(treatment, eq_value, shape = eq_type, colour = eq_type),
    inherit.aes = FALSE,
    position = position_dodge(width = 0.55),
    size = 3, stroke = 1
  )

# Invisible dummy layer to register Adjusted Nash in the legend
legend_dummy <- data.frame(
  treatment = factor(levels(plot_data$treatment)[1],
                     levels = levels(plot_data$treatment)),
  eq_value  = 50,  # any value within your Total y-limits
  eq_type   = factor(eq_levels, levels = eq_levels)
)
# Total contributions (with legend)
p_total <- p_total +
  geom_point(
    data = legend_dummy,
    aes(treatment, eq_value, shape = eq_type, colour = eq_type),
    inherit.aes = FALSE,
    alpha = 0, # invisible on the panel
    show.legend = TRUE
  )

# Scales + merged legend 
p_total <- p_total +
  scale_shape_manual(
    name   = "Equilibrium",
    values = c(Cooperative = 17, Nash = 19, `Adjusted Nash` = 15),
    limits = eq_levels,
    drop   = FALSE
  ) +
  scale_colour_manual(
    name   = "Equilibrium",
    values = c(Cooperative = "#111111", Nash = "#6D6D6D", `Adjusted Nash` = "#9E9E9E"),
    limits = eq_levels,
    drop   = FALSE
  ) +
  guides(
    fill   = "none", # hide bar fill legend
    # ensure legend keys are visible (alpha=1) and large enough
    shape  = guide_legend(override.aes = list(size = 3.5, alpha = 1)),
    colour = guide_legend(override.aes = list(size = 3.5, alpha = 1))
  ) +
  theme(legend.position = "top", legend.title = element_text(face = "bold"))

# Rounds 1–5 
p_1_5 <- p_1_5 +
  geom_point(
    data = filter(eq_all, Panel == "Rounds 1–5"),
    aes(x = treatment, y = eq_value, shape = eq_type, colour = eq_type),
    inherit.aes = FALSE,
    position = position_dodge(width = 0.55),
    size = 3, stroke = 1
  ) +
  scale_shape_manual(values = eq_shapes, guide = "none") +
  scale_colour_manual(values = eq_cols,   guide = "none")

# Rounds 6–10 
p_6_10 <- p_6_10 +
  geom_point(
    data = dplyr::filter(eq_all, Panel == "Rounds 6–10"),
    aes(x = treatment, y = eq_value, shape = eq_type, colour = eq_type),
    inherit.aes = FALSE,
    position = position_dodge(width = 0.55),
    size = 3, stroke = 1
  ) +
  scale_shape_manual(values = eq_shapes, guide = "none") +
  scale_colour_manual(values = eq_cols,   guide = "none")

# L-shaped layout (Total left; R1–5 above R6–10 on right)
right_col  <- cowplot::plot_grid(p_1_5, p_6_10, ncol = 1, align = "v", rel_heights = c(1,1))
final_plot <- cowplot::plot_grid(p_total, right_col, ncol = 2, rel_widths = c(1,1))

# Right column with labels b and c
right_col <- cowplot::plot_grid(
  p_1_5, p_6_10,
  ncol = 1, align = "v", rel_heights = c(1,1),
  labels = c("b", "c"),
  label_size = 14,
  label_fontface = "bold",
  label_x = 0.01, label_y = 0.98, # lowered from 0.995
  hjust = 0, vjust = 1
)

# Final L-shaped figure with label a on the left panel
final_plot <- cowplot::plot_grid(
  p_total, right_col,
  ncol = 2, rel_widths = c(1,1),
  labels = c("a", ""),
  label_size = 14,
  label_fontface = "bold",
  label_x = 0.01, label_y = 0.99, # lowered from 0.995
  hjust = 0, vjust = 1
)

final_plot

# Save as an image
ggsave(
  filename = "contributions_equilibria.png",   
  plot = last_plot(),                      
  width = 10, height = 5.5,                 
  dpi = 300                               
)

# ==== PERCENTAGE OF SUCCESSFUL GROUPS =========================================

# Treatment levels and labels
t_levels <- c("100","50-150","150","100-200","135-165","145-155")
t_labels <- c("100","50/150","150","100/200","135/165","145/155")

max_tokens_total <- 200
scale_factor     <- 100 / max_tokens_total # map tokens-percent scale on primary axis

# Palette fallback if `fill_col` hasn't been populated
if (!exists("fill_col")) {
  fill_col <- scales::hue_pal()(length(t_levels))
}

# Percent successful groups
threshold_summary <- group_summary %>%
  mutate(
    meets_98  = total_contribution_all >= 98,
    meets_100 = total_contribution_all >= 100,
    meets_148 = total_contribution_all >= 148,
    meets_150 = total_contribution_all >= 150
  ) %>%
  group_by(treatment) %>%
  summarise(
    perc_98  = mean(meets_98)  * 100,
    perc_100 = mean(meets_100) * 100,
    perc_148 = mean(meets_148) * 100,
    perc_150 = mean(meets_150) * 100,
    .groups = "drop"
  )

plot_data_threshold <- threshold_summary %>%
  pivot_longer(
    cols = c(perc_100, perc_150, perc_98, perc_148),
    names_to = "Threshold",
    values_to = "Percentage"
  ) %>%
  mutate(
    Threshold = recode(
      Threshold,
      "perc_100" = "≥ 100 tokens",
      "perc_150" = "≥ 150 tokens",
      "perc_98"  = "≥ 98 tokens",
      "perc_148" = "≥ 148 tokens"
    ),
    Threshold = factor(
      Threshold,
      levels = c("≥ 100 tokens", "≥ 150 tokens", "≥ 98 tokens", "≥ 148 tokens")
    ),
    treatment = factor(treatment, levels = t_levels)
  )

# Right-axis points: per-group totals (scaled to left axis) 
contrib_points <- group_summary %>%
  transmute(
    treatment     = factor(treatment, levels = t_levels),
    total_tokens  = total_contribution_all,
    y_scaled      = total_tokens * scale_factor
  )

# Facet-specific reference lines for all four thresholds
threshold_lines_all <- tibble(
  Threshold = factor(
    c("≥ 100 tokens", "≥ 150 tokens", "≥ 98 tokens", "≥ 148 tokens"),
    levels = c("≥ 100 tokens", "≥ 150 tokens", "≥ 98 tokens", "≥ 148 tokens")
  ),
  yint = c(100, 150, 98, 148) * scale_factor
)

# Panel builder 
make_panel <- function(thresh_keep) {
  pd <- plot_data_threshold %>% filter(Threshold %in% thresh_keep)
  tl <- threshold_lines_all   %>% filter(Threshold %in% thresh_keep)
  
  ggplot(pd, aes(x = treatment, y = Percentage, fill = treatment)) +
    # Bars: % successful groups
    geom_col(width = 0.7, colour = NA) +
    
    # Facet-specific horizontal reference lines
    geom_hline(
      data = tl,
      aes(yintercept = yint),
      inherit.aes = FALSE,
      linetype = "dashed",
      linewidth = 0.4,
      colour = "grey30"
    ) +
    
    # Beeswarm points: each group's total (scaled to % axis)
    geom_beeswarm(
      data = contrib_points,
      aes(x = treatment, y = y_scaled),
      inherit.aes = FALSE,
      groupOnX = TRUE,
      priority   = "density",
      cex = 1.5,
      size = 2, shape = 21, stroke = 0.3,
      colour = "black", fill = "white", alpha = 0.8
    ) +
    
    scale_fill_manual(values = fill_col) +
    scale_x_discrete(labels = t_labels) +
    scale_y_continuous(
      name   = "Percentage of Groups",
      breaks = seq(0, 100, 10),
      limits = c(0, 105),
      sec.axis = sec_axis(
        ~ . / scale_factor,
        name   = "Total Group Contribution",
        breaks = seq(0, max_tokens_total, by = 20)
      )
    ) +
    facet_wrap(~ Threshold, nrow = 1) + # 2 panels per row
    coord_cartesian(expand = FALSE, xlim = c(0.3, 6.7)) +
    labs(x = "Treatment") +
    theme_bw() +
    theme(
      strip.text       = element_text(size = 14, face = "bold"),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      panel.background = element_blank(),
      panel.border     = element_rect(colour = "black", fill = NA),
      axis.line        = element_blank(),
      axis.title.x     = element_text(size = 14, face = "bold"),
      axis.text.x      = element_text(size = 12, color = "black"),
      axis.title.y     = element_text(size = 14, face = "bold"),
      axis.text.y      = element_text(size = 12, color = "black"),
      legend.position  = "none",
      plot.margin      = margin(t = 8, r = 8, b = 8, l = 8)
    )
}

# Top row (≥100, ≥150) and bottom row (≥98, ≥148)
p_top    <- make_panel(c("≥ 100 tokens", "≥ 150 tokens"))
p_bottom <- make_panel(c("≥ 98 tokens",  "≥ 148 tokens"))

# Combine with outer row letters
p_final <- (p_top / p_bottom) +
  plot_annotation(tag_levels = "a") &            
  theme(
    plot.tag = element_text(face = "bold", size = 14),
    plot.tag.position = c(0.005, 1)
  )

# Print
print(p_final)

# Save as an image
ggsave(
  filename = "threshold_plot.png",
  plot = last_plot(),                      
  width = 11, height = 8,   
  dpi = 300
)

# ==== PROPOSALS ===============================================================

# Filter and relabel for plotting
plot_data_proposals <- descriptives_by_treatment %>%
  filter(variable %in% c("avg_proposal_round1", "avg_proposal_round6")) %>%
  mutate(
    TimePeriod = recode(variable,
                        "avg_proposal_round1" = "First Proposal",
                        "avg_proposal_round6" = "Second Proposal")
  )

# Ensure treatment factor order matches contributions plot
plot_data_proposals$treatment <- factor(plot_data_proposals$treatment,
    levels = c("100","50-150","150","100-200","135-165","145-155"))

# Plot the data
ggplot(data = plot_data_proposals,
       mapping = aes(x = treatment, y = median, fill = treatment, color = treatment)) +
  geom_bar(width = 0.7, position = position_dodge(0.74), stat = "identity", linewidth = 1) +
  scale_color_manual(values = outline_col) +
  geom_errorbar(position = position_dodge(0.7),
                mapping = aes(ymin = median_CI_low, ymax = median_CI_high),
                size = 0.5, width = .15, color = "black") +
  scale_fill_manual(values = fill_col) +
  coord_cartesian(ylim = c(30,155)) +
  geom_hline(yintercept = 25) +
  labs(x = "Treatment", y = "Median Group Proposal") +
  facet_wrap(~TimePeriod, nrow = 1) +
  scale_y_continuous(breaks = seq(30, 155, 10)) +
  coord_cartesian(expand = FALSE, xlim = c(0.3,6.7), ylim = c(30,155)) +
  theme_bw() +
  theme(
    strip.text            = element_text(size = 14, face = "bold"),
    panel.grid.major      = element_blank(),
    panel.grid.minor      = element_blank(),
    panel.background      = element_blank(),
    panel.border          = element_rect(colour = "black", fill = NA),
    axis.line             = element_blank(),
    axis.title.x          = element_text(size = 14, face = "bold"),
    axis.text.x           = element_text(size = 12, color = "black"),
    axis.title.y          = element_text(size = 14, face = "bold"),
    axis.text.y           = element_text(size = 12, color = "black"),
    legend.position       = "none"
  )

ggsave("proposals.png", width = 10, height = 4, dpi = 300, type = "cairo-png")

# Save as an image
ggsave(
  filename = "proposals_plot.png",   
  plot = last_plot(),                
  width = 10, height = 5,            
  dpi = 300                          
)

# ==== PLEDGES =================================================================

# Filter and relabel for plotting
plot_data_pledges <- descriptives_by_treatment %>%
  filter(variable %in% c("total_pledge_round1", "total_pledge_round6")) %>%
  mutate(
    TimePeriod = recode(variable,
                        "total_pledge_round1" = "First Pledge",
                        "total_pledge_round6" = "Second Pledge")
  )

# Ensure treatment factor order matches previous plots
plot_data_pledges$treatment <- factor(plot_data_pledges$treatment,
    levels = c("100","50-150","150","100-200","135-165","145-155"))

# Plot the data
ggplot(data = plot_data_pledges,
       mapping = aes(x = treatment, y = median, fill = treatment, color = treatment)) +
  geom_bar(width = 0.7, position = position_dodge(0.74), stat = "identity", size = 2) +
  scale_color_manual(values = outline_col) +
  geom_errorbar(position = position_dodge(0.7),
                mapping = aes(ymin = median_CI_low, ymax = median_CI_high),
                size = 0.5, width = .15, color = "black") +
  scale_fill_manual(values = fill_col) +
  coord_cartesian(ylim = c(30,155)) +
  geom_hline(yintercept = 25) +
  labs(x = "Treatment", y = "Median Group Pledge") +
  facet_wrap(~TimePeriod, nrow = 1) +
  scale_y_continuous(breaks = seq(30, 155, 10)) +
  coord_cartesian(expand = FALSE, xlim = c(0.3,6.7), ylim = c(30,155)) +
  theme_bw() +
  theme(
    strip.text            = element_text(size = 14, face = "bold"),
    panel.grid.major      = element_blank(),
    panel.grid.minor      = element_blank(),
    panel.background      = element_blank(),
    panel.border          = element_rect(colour = "black", fill = NA),
    axis.line             = element_blank(),
    axis.title.x          = element_text(size = 14, face = "bold"),
    axis.text.x           = element_text(size = 12, color = "black"),
    axis.title.y          = element_text(size = 14, face = "bold"),
    axis.text.y           = element_text(size = 12, color = "black"),
    legend.position       = "none"
  )

# Save as an image
ggsave(
  filename = "pledges_plot.png",   
  plot = last_plot(),       
  width = 10, height = 5, 
  dpi = 300
)

# ==== PROPOSALS & PLEDGES COMBINED ============================================

t_labels <- c("100","50/150","150","100/200","135/165","145/155")
fill_col <- c("#00AFF0","#FF0400","#7DD8F6","#FF7F7F","#E88D30","#F6C98E")

# Function to make facetted bar+CI plot
make_faceted_bar <- function(df_long, y_label,
                             y_limits = c(50,155), y_break_by = 25) {
  df_long %>%
    mutate(
      treatment = factor(treatment,
                         levels = c("100","50-150","150","100-200","135-165","145-155"))
    ) %>%
    ggplot(aes(x = treatment, y = median, fill = treatment)) +
    geom_col(width = 0.7, colour = NA) +                              
    geom_errorbar(aes(ymin = median_CI_low, ymax = median_CI_high),
                  width = 0.15, linewidth = 0.5, colour = "black") +
    scale_fill_manual(values = fill_col) +
    labs(x = "Treatment", y = y_label) +
    facet_wrap(~ TimePeriod, nrow = 1) +
    scale_y_continuous(breaks = seq(y_limits[1], y_limits[2], by = y_break_by)) +
    scale_x_discrete(labels = t_labels) +
    coord_cartesian(expand = FALSE, xlim = c(0.3, 6.7), ylim = y_limits) +
    geom_hline(yintercept = 25, linewidth = 0.3, colour = "grey30") +
    theme_bw() +
    theme(
      strip.text       = element_text(size = 14, face = "bold"),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      panel.background = element_blank(),
      panel.border     = element_rect(colour = "black", fill = NA),
      axis.title.x     = element_text(size = 14, face = "bold"),
      axis.text.x      = element_text(size = 12, colour = "black"),
      axis.title.y     = element_text(size = 14, face = "bold"),
      axis.text.y      = element_text(size = 12, colour = "black"),
      legend.position  = "none"
    )
}

# Proposals
plot_data_proposals <- descriptives_by_treatment %>%
  filter(variable %in% c("avg_proposal_round1", "avg_proposal_round6")) %>%
  mutate(
    TimePeriod = recode(variable,
                        "avg_proposal_round1" = "First Proposal",
                        "avg_proposal_round6" = "Second Proposal")
  )

p_proposals <- make_faceted_bar(plot_data_proposals, y_label = "Median Group Proposal")

# Pledges
plot_data_pledges <- descriptives_by_treatment %>%
  filter(variable %in% c("total_pledge_round1", "total_pledge_round6")) %>%
  mutate(
    TimePeriod = recode(variable,
                        "total_pledge_round1" = "First Pledge",
                        "total_pledge_round6" = "Second Pledge")
  )

p_pledges <- make_faceted_bar(plot_data_pledges, y_label = "Median Group Pledge")

# Combine plots
combined <- plot_grid(
  p_proposals, p_pledges,
  ncol = 1, align = "v", rel_heights = c(1,1), labels = c("a", "b"), label_size = 14
)
combined

# Save as an image
ggsave(
  filename = "proposals_pledges_combined.png",   
  plot = last_plot(),       
  width = 11, height = 8, 
  dpi = 300
)

# ==== PROPOSALS, PLEDGES, & CONTRIBUTIONS =====================================

# Define treatment colors
treatment_colors <- c("#00AFF0","#FF0400","#7DD8F6","#FF7F7F","#E88D30","#F6C98E")

# Prepare scatter data
scatter_data <- group_summary %>%
  select(treatment,
         avg_proposal_round1,
         avg_proposal_round6,
         total_pledge_round1,
         total_pledge_round6,
         total_contribution_all) %>%
  pivot_longer(cols = c(avg_proposal_round1, avg_proposal_round6,
                        total_pledge_round1, total_pledge_round6),
               names_to = "decision",
               values_to = "decision_value") %>%
  mutate(
    decision = recode(decision,
                      "avg_proposal_round1" = "First Proposal",
                      "avg_proposal_round6" = "Second Proposal",
                      "total_pledge_round1" = "First Pledge",
                      "total_pledge_round6" = "Second Pledge"),
    decision = factor(decision,
                      levels = c("First Proposal",
                                 "First Pledge",
                                 "Second Proposal",
                                 "Second Pledge")),
    treatment = factor(treatment,
                       levels = c("100","50-150","150","100-200","135-165","145-155"))
  )
levels(scatter_data$treatment) <- c("100","50/150","150","100/200","135/165","145/155")

# Compute correlation coefficients and significance stars
cor_data <- scatter_data %>%
  group_by(treatment, decision) %>%
  summarise(
    cor_test = list(cor.test(decision_value, total_contribution_all)),
    .groups = "drop"
  ) %>%
  mutate(
    r = map_dbl(cor_test, ~ .x$estimate),
    p = map_dbl(cor_test, ~ .x$p.value),
    stars = case_when(
      p < 0.001 ~ '"***"',
      p < 0.01  ~ '"**"',
      p < 0.05  ~ '"*"',
      TRUE      ~ '""'
    ),
    label = paste0("italic('r') == ", sprintf('%.2f', r), " ~ ", stars)
  )

# Plot the data
ggplot(scatter_data,
       aes(x = decision_value, y = total_contribution_all, color = treatment)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, size = 0.8, color = "black") +
  scale_color_manual(values = treatment_colors) +
  facet_grid(rows = vars(decision), cols = vars(treatment)) +
  labs(
    x = "Group Decision Value",
    y = "Total Group Contribution",
    caption = "* p < .05; ** p < .01; *** p < .001"
  ) +
  theme_bw() +
  theme(
    strip.text.x  = element_text(size = 12, face = "bold"),
    strip.text.y  = element_text(size = 12, face = "bold"),
    axis.title    = element_text(size = 14, face = "bold"),
    axis.text     = element_text(size = 10, color = "black"),
    panel.grid    = element_blank(),
    panel.border  = element_rect(colour = "black", fill = NA),
    legend.position = "none",
    plot.caption  = element_text(hjust = 0, size = 10) # Left-align caption
  ) +
  # Correlation labels in top-left
  geom_text(
    data = cor_data,
    aes(x = -Inf, y = Inf, label = label),
    inherit.aes = FALSE,
    hjust = -0.1, vjust = 1.2, size = 3.5, parse = TRUE
  )

# Save as an image
ggsave(
  filename = "scatter_correlations.png",   
  plot = last_plot(),                      
  width = 12, height = 8,                  
  dpi = 300                                
)

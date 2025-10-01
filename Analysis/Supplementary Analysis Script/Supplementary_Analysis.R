################################################################################
# Supplementary analysis script for Hurlstone, White, & Newell (2025). 
# Sensitivity of collective action to early warning signals of approaching  
# climate tipping points.
#
# This script reproduces all analyses and figures reported in the supplementary
# materials.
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
# ANALYSIS 
################################################################################

# ==== EQUILIBRIUM COMPARISONS =================================================

# Prepare the data
contributions_all <- group_summary |>
  subset(!is.na(total_contribution_all) & !is.na(treatment)) |>
  transform(treatment = factor(
    treatment,
    levels = c("100","50-150","150","100-200","135-165","145-155")
  ))

# Function for Wilcox one-sample test
wilcox_one_sample <- function(x, mu){
  x  <- x[is.finite(x)]
  wt <- suppressWarnings(
    wilcox.test(x, mu = mu, exact = FALSE, correct = TRUE,
                conf.int = TRUE, alternative = "two.sided")
  )
  n_eff  <- sum(x != mu)
  W      <- as.numeric(wt$statistic)
  muW    <- n_eff*(n_eff+1)/4
  sigmaW <- sqrt(n_eff*(n_eff+1)*(2*n_eff+1)/24)
  Z      <- if (sigmaW > 0) (W - muW)/sigmaW else NA_real_
  tibble(
    method   = "Wilcoxon signed-rank",
    n        = length(x),
    n_eff    = n_eff,
    median   = median(x),
    IQR      = IQR(x),
    mu       = mu,
    HL_shift = unname(wt$estimate),
    CI_low   = wt$conf.int[1],
    CI_high  = wt$conf.int[2],
    W = W, Z = Z, p = wt$p.value
  )
}

# Function for Sign test
sign_test <- function(x, mu){
  x <- x[is.finite(x)]
  plus  <- sum(x > mu); minus <- sum(x < mu)
  n_eff <- plus + minus
  bt <- if (n_eff > 0) binom.test(min(plus, minus), n_eff, p = 0.5,
                                  alternative = "two.sided") else NULL
  tibble(
    method = "Sign test (binomial)",
    n = length(x), n_eff = n_eff,
    median = median(x), IQR = IQR(x),
    mu = mu,
    HL_shift = NA_real_, CI_low = NA_real_, CI_high = NA_real_,
    W = NA_real_, Z = NA_real_,
    p = if (!is.null(bt)) bt$p.value else NA_real_
  )
}

# Equilibria by treatment
benchmarks <- data.frame(
  treatment = c(
    "100-200","100-200",
    "50-150","50-150",
    "100","100",
    "135-165","135-165",
    "145-155","145-155",
    "150","150"
  ),
  test_name = c(
    "Cooperative equilibrium","Nash equilibrium",
    "Cooperative equilibrium","Nash equilibrium",
    "Cooperative equilibrium","Nash equilibrium",
    "Cooperative equilibrium","Nash equilibrium",
    "Cooperative equilibrium","Nash equilibrium",
    "Cooperative equilibrium","Nash equilibrium"
  ),
  mu = c(
    144.44,107.41,
    119.44, 65.74,
    100.00,100.00,
    165.00,143.06,
    155.00,153.24,
    150.00,150.00
  ),
  stringsAsFactors = FALSE
)

# Old equilibria for early-warning treatments
benchmarks_old_for_EW <- data.frame(
  treatment = rep(c("135-165","145-155"), each = 2),
  test_name = c(
    "Old cooperative equilibrium (50-150)",
    "Old Nash equilibrium (50-150)",
    "Old cooperative equilibrium (50-150)",
    "Old Nash equilibrium (50-150)"
  ),
  mu = rep(c(119.44, 65.74), times = 2),
  stringsAsFactors = FALSE
)

benchmarks_all <- dplyr::bind_rows(benchmarks, benchmarks_old_for_EW)

# Display order for readability
treat_order <- c("100","50-150","150","100-200","135-165","145-155")
name_order  <- c(
  "Cooperative equilibrium","Nash equilibrium",
  "Old cooperative equilibrium (50-150)","Old Nash equilibrium (50-150)"
)

# Compute one-sample comparisons
results_all <- benchmarks_all %>%
  dplyr::rowwise() %>%
  dplyr::mutate(res = list({
    trt <- as.character(treatment) # capture outer row's treatment
    mu0 <- mu
    x <- contributions_all %>%
      dplyr::filter(.data$treatment == .env$trt) %>% # <-- use .env
      dplyr::pull(total_contribution_all)
    
    dplyr::bind_rows(
      wilcox_one_sample(x, mu0),
      sign_test(x, mu0)
    ) %>%
      dplyr::select(-dplyr::any_of("mu")) # avoid name clash on unnest
  })) %>%
  dplyr::ungroup() %>%
  tidyr::unnest(res) %>%
  dplyr::mutate(
    test_id    = paste(treatment, test_name, method, sep = " | "),
    p_adj_holm = p.adjust(p, method = "holm")
  ) %>%
  dplyr::select(
    treatment, test_name, method, n, n_eff, median, IQR, mu,
    HL_shift, CI_low, CI_high, W, Z, p, p_adj_holm
  ) %>%
  dplyr::mutate(
    treatment = factor(treatment, levels = treat_order),
    test_name = factor(test_name, levels = name_order)
  ) %>%
  dplyr::arrange(treatment, test_name, method)

# Results for Wilcoxon comparisons only
results_wilcox_only <- results_all %>% dplyr::filter(method == "Wilcoxon signed-rank")

# Print results
print(results_wilcox_only,n=16)

# ==== PROPOSALS & PLEDGES =====================================================

# ---- First proposal ----------------------------------------------------------

# .... Low-threshold comparisons ...............................................

# Select the relevant treatments
first_proposal <- group_summary |>
  subset(!is.na(avg_proposal_round1) & !is.na(treatment)) |>
  transform(treatment = factor(
    treatment,
    levels = c("100","50-150","135-165","145-155")
  ))

# Kruskal–Wallis
kw <- kruskal.test(avg_proposal_round1 ~ treatment, data = first_proposal)
kw

# Function for Wilcoxon (Mann–Whitney) comparison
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

out_list <- lapply(pairs, function(p) wilcox_contrast(first_proposal, "avg_proposal_round1", "treatment", p[1], p[2]))
contrasts_raw <- do.call(rbind, out_list)

# Include Holm correction
contrasts <- contrasts_raw %>%
  mutate(p_adj_holm = p.adjust(p, method = "holm")) %>%
  arrange(p_adj_holm)

contrasts

# .... High-threshold comparisons ..............................................

# Select the relevant treatments
first_proposal <- group_summary |>
  subset(!is.na(avg_proposal_round1) & !is.na(treatment)) |>
  transform(treatment = factor(
    treatment,
    levels = c("150","100-200","135-165","145-155")
  ))

# Kruskal–Wallis
kw <- kruskal.test(avg_proposal_round1 ~ treatment, data = first_proposal)
kw

# Planned contrasts
pairs <- list(
  c("150","100-200"),
  c("100-200","135-165"),
  c("100-200","145-155")
)

out_list <- lapply(pairs, function(p) wilcox_contrast(first_proposal, "avg_proposal_round1", "treatment", p[1], p[2]))
contrasts_raw <- do.call(rbind, out_list)

# Include Holm correction
contrasts <- contrasts_raw %>%
  mutate(p_adj_holm = p.adjust(p, method = "holm")) %>%
  arrange(p_adj_holm)

contrasts

# ---- Second proposal ---------------------------------------------------------

# .... Low-threshold comparisons ...............................................

# Select the relevant treatments
second_proposal <- group_summary |>
  subset(!is.na(avg_proposal_round6) & !is.na(treatment)) |>
  transform(treatment = factor(
    treatment,
    levels = c("100","50-150","135-165","145-155")
  ))

# Kruskal–Wallis
kw <- kruskal.test(avg_proposal_round6 ~ treatment, data = second_proposal)
kw

# Planned contrasts
pairs <- list(
  c("100","50-150"),
  c("50-150","135-165"),
  c("50-150","145-155")
)

out_list <- lapply(pairs, function(p) wilcox_contrast(second_proposal, "avg_proposal_round6", "treatment", p[1], p[2]))
contrasts_raw <- do.call(rbind, out_list)

# Include Holm correction
contrasts <- contrasts_raw %>%
  mutate(p_adj_holm = p.adjust(p, method = "holm")) %>%
  arrange(p_adj_holm)

contrasts

# .... High-threshold comparisons ..............................................

# Select the relevant treatments
second_proposal <- group_summary |>
  subset(!is.na(avg_proposal_round6) & !is.na(treatment)) |>
  transform(treatment = factor(
    treatment,
    levels = c("150","100-200","135-165","145-155")
  ))

# Kruskal–Wallis
kw <- kruskal.test(avg_proposal_round6 ~ treatment, data = second_proposal)
kw

# Planned contrasts
pairs <- list(
  c("150","100-200"),
  c("100-200","135-165"),
  c("100-200","145-155")
)

out_list <- lapply(pairs, function(p) wilcox_contrast(second_proposal, "avg_proposal_round6", "treatment", p[1], p[2]))
contrasts_raw <- do.call(rbind, out_list)

# Include Holm correction
contrasts <- contrasts_raw %>%
  mutate(p_adj_holm = p.adjust(p, method = "holm")) %>%
  arrange(p_adj_holm)

contrasts

# ---- First pledge ------------------------------------------------------------

# .... Low-threshold comparisons ...............................................

# Select the relevant treatments
first_pledge <- group_summary |>
  subset(!is.na(total_pledge_round1) & !is.na(treatment)) |>
  transform(treatment = factor(
    treatment,
    levels = c("100","50-150","135-165","145-155")
  ))

# Kruskal–Wallis
kw <- kruskal.test(total_pledge_round1 ~ treatment, data = first_pledge)
kw

# Planned contrasts
pairs <- list(
  c("100","50-150"),
  c("50-150","135-165"),
  c("50-150","145-155")
)

out_list <- lapply(pairs, function(p) wilcox_contrast(first_pledge, "total_pledge_round1", "treatment", p[1], p[2]))
contrasts_raw <- do.call(rbind, out_list)

# Include Holm correction
contrasts <- contrasts_raw %>%
  mutate(p_adj_holm = p.adjust(p, method = "holm")) %>%
  arrange(p_adj_holm)

contrasts

# .... High-threshold comparisons ..............................................

# Select the relevant treatments
first_pledge <- group_summary |>
  subset(!is.na(total_pledge_round1) & !is.na(treatment)) |>
  transform(treatment = factor(
    treatment,
    levels = c("150","100-200","135-165","145-155")
  ))

# Kruskal–Wallis
kw <- kruskal.test(total_pledge_round1 ~ treatment, data = first_pledge)
kw

# Planned contrasts
pairs <- list(
  c("150","100-200"),
  c("100-200","135-165"),
  c("100-200","145-155")
)

out_list <- lapply(pairs, function(p) wilcox_contrast(first_pledge, "total_pledge_round1", "treatment", p[1], p[2]))
contrasts_raw <- do.call(rbind, out_list)

# Include Holm correction
contrasts <- contrasts_raw %>%
  mutate(p_adj_holm = p.adjust(p, method = "holm")) %>%
  arrange(p_adj_holm)

contrasts

# ---- Second pledge -----------------------------------------------------------

# .... Low-threshold comparisons ...............................................

# Select the relevant treatments
second_pledge <- group_summary |>
  subset(!is.na(total_pledge_round6) & !is.na(treatment)) |>
  transform(treatment = factor(
    treatment,
    levels = c("100","50-150","135-165","145-155")
  ))

# Kruskal–Wallis
kw <- kruskal.test(total_pledge_round6 ~ treatment, data = second_pledge)
kw

# Planned contrasts
pairs <- list(
  c("100","50-150"),
  c("50-150","135-165"),
  c("50-150","145-155")
)

out_list <- lapply(pairs, function(p) wilcox_contrast(second_pledge, "total_pledge_round6", "treatment", p[1], p[2]))
contrasts_raw <- do.call(rbind, out_list)

# Include Holm correction
contrasts <- contrasts_raw %>%
  mutate(p_adj_holm = p.adjust(p, method = "holm")) %>%
  arrange(p_adj_holm)

contrasts

# .... High-threshold comparisons ..............................................

# Select the relevant treatments
second_pledge <- group_summary |>
  subset(!is.na(total_pledge_round6) & !is.na(treatment)) |>
  transform(treatment = factor(
    treatment,
    levels = c("150","100-200","135-165","145-155")
  ))

# Kruskal–Wallis
kw <- kruskal.test(total_pledge_round6 ~ treatment, data = second_pledge)
kw

# Planned contrasts
pairs <- list(
  c("150","100-200"),
  c("100-200","135-165"),
  c("100-200","145-155")
)

out_list <- lapply(pairs, function(p) wilcox_contrast(second_pledge, "total_pledge_round6", "treatment", p[1], p[2]))
contrasts_raw <- do.call(rbind, out_list)

# Include Holm correction
contrasts <- contrasts_raw %>%
  mutate(p_adj_holm = p.adjust(p, method = "holm")) %>%
  arrange(p_adj_holm)

contrasts

# ==== PROPOSALS, PLEDGES, & CONTRIBUTIONS =====================================

# Declare treatment order
group_summary$treatment <- factor(
  group_summary$treatment,
  levels = c("100", "50-150", "150", "100-200", "135-165", "145-155")
)

# Create contrast matrix
mat <- matrix(c(
  rep(1/6, 6),                  # Intercept = grand mean of the 6 cell means
  1,  -1,  0,   0,    0,    0,  # C1: 100 vs 50-150
  0,   1,  0,   0,  -0.5, -0.5, # C2: 50-150 vs avg(135-165,145-155)
  0,   0,  1,  -1,    0,    0,  # C3: 150 vs 100-200
  0,   0,  0,   1,  -0.5, -0.5, # C4: 100-200 vs avg(135-165,145-155)
  0,   0,  0,   0,    1,   -1   # C5: 135-165 vs 145-155
), byrow = TRUE, nrow = 6)

# Invert to get the contrast coding for the factor
my_contrast <- t(solve(t(mat)))  # equivalent to solve(mat) with row/col roles swapped
my_contrast <- my_contrast[, -1] # drop intercept column

# Create contrast labels
colnames(my_contrast) <- c(
  "C1_100_vs_50_150",
  "C2_50_150_vs_avg_135_165_145_155",
  "C3_150_vs_100_200",
  "C4_100_200_vs_avg_135_165_145_155",
  "C5_135_165_vs_145_155"
)

# Assign to the factor
contrasts(group_summary$treatment) <- my_contrast

# Fit the linear regression model
model <- lm(
  total_contribution_all ~ treatment +
    avg_proposal_round1 + avg_proposal_round6 +
    total_pledge_round1 + total_pledge_round6,
  data = group_summary
)

# Display model summary
summary(model)

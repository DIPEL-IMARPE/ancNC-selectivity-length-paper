# ==============================================================================
# Mann–Kendall + Sen slope + van Belle–Hughes heterogeneity
# + seasonal Mann–Kendall only when seasonal trends are homogeneous
# ==============================================================================

rm(list = ls()); gc()

# 0. PACKAGES -------------------------------------------------

pkgs <- c(
  "readxl",
  "dplyr",
  "tidyr",
  "purrr",
  "tibble",
  "ggplot2",
  "writexl",
  "patchwork",
  "scales"
)

missing_pkgs <- pkgs[
  !vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_pkgs) > 0) {
  stop(
    "Install required packages first: ",
    paste(missing_pkgs, collapse = ", ")
  )
}

library(readxl)
library(dplyr)
library(tidyr)
library(purrr)
library(tibble)
library(ggplot2)
library(writexl)
library(patchwork)
library(scales)

# 1. FILES AND USER SETTINGS ----------------------------------------------------

cin_int   <- "output/"
cout_data <- "output/"
cout_fig  <- "output/"
cout_tab  <- cout_data

for (d in unique(c(cout_data, cout_fig))) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

file_in <- file.path(
  cin_int,
  "07_S3_selectivity_estimates_diagnostics.xlsx"
)

file_out <- file.path(
  cout_data,
  "08_temporal_trend_results.xlsx"
)

ALPHA    <- 0.05
CI_LEVEL <- 0.95

parameters <- c("L50", "SR")


# 2. READ SELECTIVITY ESTIMATES ------------------------------------------------

sel <- read_excel(
  file_in,
  sheet = "estimates_diagnostics"
)

required_cols <- c(
  "Year",
  "Temp",
  "Temp_label",
  "L50",
  "SR",
  "accepted"
)

missing_cols <- setdiff(required_cols, names(sel))

if (length(missing_cols) > 0) {
  stop(
    "Missing columns in 'estimates_diagnostics' sheet: ",
    paste(missing_cols, collapse = ", ")
  )
}

# 3. DATA PREPARATION ---------------------------------------------------------

dat <- sel %>%
  mutate(
    Year = as.numeric(Year),
    Temp = trimws(as.character(Temp)),
    L50 = as.numeric(L50),
    SR = as.numeric(SR),
    accepted = as.logical(accepted)
  ) %>%
  filter(
    accepted,
    Temp %in% c("I", "II"),
    is.finite(Year)
  ) %>%
  arrange(Year, Temp)

# Check that there is at most one estimate per Year × Season
dup_check <- dat %>%
  count(Year, Temp) %>%
  filter(n > 1)

if (nrow(dup_check) > 0) {
  stop(
    "There is more than one accepted estimate for some Year × Temp combination."
  )
}

message("Accepted estimates: ", nrow(dat))

print(
  dat %>%
    count(Temp, name = "n")
)

# 4. CORE MANN–KENDALL FUNCTIONS -----------------------------------------------

# 4.1 Mann–Kendall S statistic

mk_S <- function(y) {
  
  y <- as.numeric(y)
  y <- y[is.finite(y)]
  
  n <- length(y)
  
  if (n < 2) return(NA_real_)
  
  S <- 0
  
  for (i in seq_len(n - 1L)) {
    for (j in (i + 1L):n) {
      S <- S + sign(y[j] - y[i])
    }
  }
  
  S
}


# 4.2 Variance of S with correction for ties in y


mk_varS <- function(y) {
  
  y <- as.numeric(y)
  y <- y[is.finite(y)]
  
  n <- length(y)
  
  if (n < 2) return(NA_real_)
  
  ties <- table(y)
  
  tie_term <- sum(
    ties * (ties - 1) * (2 * ties + 5)
  )
  
  (
    n * (n - 1) * (2 * n + 5) -
      tie_term
  ) / 18
}


# 4.3 Kendall tau-b
#
# Year has no ties within a season, but y may contain ties.
# cor(..., method = "kendall") returns the appropriate tau statistic.

mk_tau <- function(year, y) {
  
  keep <- is.finite(year) & is.finite(y)
  
  year <- year[keep]
  y <- y[keep]
  
  if (length(y) < 2) return(NA_real_)
  
  suppressWarnings(
    cor(year, y, method = "kendall")
  )
}


# 4.4 Z statistic with continuity correction

mk_z <- function(S, varS) {
  
  if (!is.finite(S) ||
      !is.finite(varS) ||
      varS <= 0) {
    return(NA_real_)
  }
  
  if (S > 0) {
    (S - 1) / sqrt(varS)
    
  } else if (S < 0) {
    (S + 1) / sqrt(varS)
    
  } else {
    0
  }
}


# 5. SEN SLOPE

# All pairwise slopes:
#
#       y_j - y_i
# b = -------------
#       t_j - t_i
#
# This explicitly uses the actual difference in years, which is important
# because some fishing seasons are missing.

sen_slopes <- function(year, y) {
  
  keep <- is.finite(year) & is.finite(y)
  
  year <- year[keep]
  y <- y[keep]
  
  ord <- order(year)
  
  year <- year[ord]
  y <- y[ord]
  
  n <- length(y)
  
  if (n < 2) {
    return(numeric(0))
  }
  
  slopes <- numeric(0)
  
  for (i in seq_len(n - 1L)) {
    
    for (j in (i + 1L):n) {
      
      dt <- year[j] - year[i]
      
      if (dt != 0) {
        slopes <- c(
          slopes,
          (y[j] - y[i]) / dt
        )
      }
    }
  }
  
  slopes[is.finite(slopes)]
}


# 5.1 Confidence interval for Sen slope
#
# Non-parametric confidence interval based on the variance of the
# Mann–Kendall S statistic.

sen_ci <- function(
    year,
    y,
    conf.level = CI_LEVEL,
    varS_override = NULL
) {
  
  slopes <- sort(
    sen_slopes(year, y)
  )
  
  N <- length(slopes)
  
  if (N == 0) {
    return(
      c(
        slope = NA_real_,
        lower = NA_real_,
        upper = NA_real_,
        n_slopes = 0
      )
    )
  }
  
  slope_hat <- median(slopes)
  
  if (is.null(varS_override)) {
    varS <- mk_varS(y)
  } else {
    varS <- varS_override
  }
  
  if (!is.finite(varS) || varS <= 0) {
    return(
      c(
        slope = slope_hat,
        lower = NA_real_,
        upper = NA_real_,
        n_slopes = N
      )
    )
  }
  
  alpha <- 1 - conf.level
  
  zcrit <- qnorm(
    1 - alpha / 2
  )
  
  C_alpha <- zcrit * sqrt(varS)
  
  M1 <- (N - C_alpha) / 2
  M2 <- (N + C_alpha) / 2
  
  lower_rank <- max(
    1L,
    floor(M1) + 1L
  )
  
  upper_rank <- min(
    N,
    ceiling(M2) + 1L
  )
  
  c(
    slope = slope_hat,
    lower = slopes[lower_rank],
    upper = slopes[upper_rank],
    n_slopes = N
  )
}


# 6. MANN–KENDALL + SEN FOR ONE SEASON ----------------------------------------

mk_sen_one <- function(dat, parameter) {
  
  tmp <- dat %>%
    select(
      Year,
      value = all_of(parameter)
    ) %>%
    filter(
      is.finite(Year),
      is.finite(value)
    ) %>%
    arrange(Year)
  
  n <- nrow(tmp)
  
  if (n < 3) {
    
    return(
      tibble(
        n = n,
        first_year = min(tmp$Year, na.rm = TRUE),
        last_year = max(tmp$Year, na.rm = TRUE),
        S = NA_real_,
        var_S = NA_real_,
        tau = NA_real_,
        Z = NA_real_,
        p_value = NA_real_,
        sen_slope = NA_real_,
        sen_lower = NA_real_,
        sen_upper = NA_real_
      )
    )
  }
  
  S <- mk_S(tmp$value)
  
  varS <- mk_varS(
    tmp$value
  )
  
  Z <- mk_z(
    S,
    varS
  )
  
  p <- 2 * pnorm(
    -abs(Z)
  )
  
  tau <- mk_tau(
    tmp$Year,
    tmp$value
  )
  
  sen <- sen_ci(
    tmp$Year,
    tmp$value,
    conf.level = CI_LEVEL
  )
  
  tibble(
    n = n,
    
    first_year = min(tmp$Year),
    last_year = max(tmp$Year),
    
    S = S,
    var_S = varS,
    tau = tau,
    Z = Z,
    p_value = p,
    
    sen_slope = unname(
      sen["slope"]
    ),
    
    sen_lower = unname(
      sen["lower"]
    ),
    
    sen_upper = unname(
      sen["upper"]
    )
  )
}

# 7. SEASON-SPECIFIC TRENDS -------------------------------------------------------

season_results <- map_dfr(
  parameters,
  
  function(par) {
    
    dat %>%
      group_by(Temp) %>%
      group_modify(
        ~ mk_sen_one(
          .x,
          parameter = par
        )
      ) %>%
      ungroup() %>%
      mutate(
        parameter = par,
        .before = 1
      )
  }
) %>%
  mutate(
    season = recode(
      Temp,
      "I" = "First fishing season",
      "II" = "Second fishing season"
    ),
    
    significance = case_when(
      p_value < 0.001 ~ "<0.001",
      p_value < 0.01  ~ "<0.01",
      p_value < 0.05  ~ "<0.05",
      TRUE            ~ "ns"
    ),
    
    direction = case_when(
      sen_slope > 0 ~ "increasing",
      sen_slope < 0 ~ "decreasing",
      TRUE ~ "no change"
    )
  ) %>%
  select(
    parameter,
    Temp,
    season,
    n,
    first_year,
    last_year,
    tau,
    S,
    var_S,
    Z,
    p_value,
    sen_slope,
    sen_lower,
    sen_upper,
    direction,
    significance
  )


print(season_results, n = Inf)

# 8. VAN BELLE–HUGHES TEST ------------------------------------------
#
# Let S_h and Var(S_h) denote the Mann–Kendall statistic and variance for
# season h.
#
# Total chi-square:
#
#                  S_h^2
# X_total^2 = Sum --------
#                 Var(S_h)
#
#
# Common-trend component:
#
#                       (Sum S_h)^2
# X_trend^2 = -----------------------------
#                 Sum Var(S_h)
#
#
# Heterogeneity component:
#
# X_heterogeneity^2 =
#
#        X_total^2 - X_trend^2
#
#
# df = H - 1
#
# With two fishing seasons, df = 1.
#
# IMPORTANT:
# this tests heterogeneity of monotonic trends between seasons.
# It is not simply a test of whether the two Sen slopes are numerically equal.

van_belle_hughes <- function(
    dat,
    parameter,
    alpha = ALPHA
) {
  
  by_season <- dat %>%
    group_by(Temp) %>%
    group_modify(
      ~ mk_sen_one(
        .x,
        parameter = parameter
      )
    ) %>%
    ungroup()
  
  if (nrow(by_season) < 2) {
    stop(
      "At least two seasons are required."
    )
  }
  
  if (
    any(!is.finite(by_season$S)) ||
    any(!is.finite(by_season$var_S)) ||
    any(by_season$var_S <= 0)
  ) {
    
    return(
      tibble(
        parameter = parameter,
        n_seasons = nrow(by_season),
        chi2_total = NA_real_,
        chi2_common_trend = NA_real_,
        chi2_heterogeneity = NA_real_,
        df_heterogeneity = NA_integer_,
        p_heterogeneity = NA_real_,
        homogeneous = NA
      )
    )
  }
  
  S_h <- by_season$S
  V_h <- by_season$var_S
  
  X_total <- sum(
    S_h^2 / V_h
  )
  
  X_trend <- (
    sum(S_h)^2 /
      sum(V_h)
  )
  
  X_heterogeneity <- max(
    0,
    X_total - X_trend
  )
  
  df_heterogeneity <- length(S_h) - 1L
  
  p_heterogeneity <- pchisq(
    X_heterogeneity,
    df = df_heterogeneity,
    lower.tail = FALSE
  )
  
  tibble(
    parameter = parameter,
    
    n_seasons = length(S_h),
    
    chi2_total = X_total,
    
    chi2_common_trend = X_trend,
    
    chi2_heterogeneity = X_heterogeneity,
    
    df_heterogeneity = df_heterogeneity,
    
    p_heterogeneity = p_heterogeneity,
    
    homogeneous =
      p_heterogeneity >= alpha
  )
}


heterogeneity_results <- map_dfr(
  parameters,
  ~ van_belle_hughes(
    dat = dat,
    parameter = .x,
    alpha = ALPHA
  )
)

print(
  heterogeneity_results
)


# 9. SEASONAL MANN–KENDALL ---------------------------------------------------
#
# This combines ONLY comparisons made within each fishing season.
#
# S_SK = S_I + S_II
#
# Var(S_SK) = Var(S_I) + Var(S_II)
#
# Cross-season comparisons are NOT included.
#
# This prevents the persistent difference between seasons from being
# interpreted as a temporal trend.

seasonal_mk <- function(
    dat,
    parameter
) {
  
  components <- dat %>%
    group_by(Temp) %>%
    group_modify(
      ~ mk_sen_one(
        .x,
        parameter = parameter
      )
    ) %>%
    ungroup()
  
  S_total <- sum(
    components$S,
    na.rm = TRUE
  )
  
  V_total <- sum(
    components$var_S,
    na.rm = TRUE
  )
  
  Z <- mk_z(
    S_total,
    V_total
  )
  
  p <- 2 * pnorm(
    -abs(Z)
  )
  
  # Seasonal Sen slope:
  #
  # pool only within-season pairwise slopes.
  # No slope is calculated between I and II observations.
  
  slopes <- dat %>%
    split(.$Temp) %>%
    map(
      ~ sen_slopes(
        .x$Year,
        .x[[parameter]]
      )
    ) %>%
    unlist(
      use.names = FALSE
    ) %>%
    sort()
  
  N <- length(slopes)
  
  if (N > 0) {
    
    slope_common <- median(
      slopes
    )
    
    alpha_ci <- 1 - CI_LEVEL
    
    zcrit <- qnorm(
      1 - alpha_ci / 2
    )
    
    C_alpha <- zcrit * sqrt(
      V_total
    )
    
    M1 <- (
      N - C_alpha
    ) / 2
    
    M2 <- (
      N + C_alpha
    ) / 2
    
    lower_rank <- max(
      1L,
      floor(M1) + 1L
    )
    
    upper_rank <- min(
      N,
      ceiling(M2) + 1L
    )
    
    slope_low <- slopes[
      lower_rank
    ]
    
    slope_high <- slopes[
      upper_rank
    ]
    
  } else {
    
    slope_common <- NA_real_
    slope_low <- NA_real_
    slope_high <- NA_real_
  }
  
  tibble(
    parameter = parameter,
    
    n_total = sum(
      is.finite(
        dat[[parameter]]
      )
    ),
    
    S = S_total,
    
    var_S = V_total,
    
    Z = Z,
    
    p_value = p,
    
    seasonal_sen_slope = slope_common,
    
    seasonal_sen_lower = slope_low,
    
    seasonal_sen_upper = slope_high
  )
}


# 10. APPLY COMMON TREND ONLY WHEN APPROPRIATE -------------------------------

common_results <- map_dfr(
  parameters,
  
  function(par) {
    
    het <- heterogeneity_results %>%
      filter(
        parameter == par
      )
    
    # ------------------------------------------------------
    # Critical decision rule
    # ------------------------------------------------------
    
    if (
      nrow(het) == 1 &&
      isTRUE(
        het$homogeneous
      )
    ) {
      
      seasonal_mk(
        dat = dat,
        parameter = par
      ) %>%
        mutate(
          common_trend_estimable = TRUE,
          reason = paste0(
            "No evidence of trend heterogeneity: ",
            "van Belle-Hughes p = ",
            formatC(
              het$p_heterogeneity,
              digits = 3,
              format = "f"
            )
          )
        )
      
    } else {
      
      tibble(
        parameter = par,
        
        n_total = sum(
          is.finite(
            dat[[par]]
          )
        ),
        
        S = NA_real_,
        var_S = NA_real_,
        Z = NA_real_,
        p_value = NA_real_,
        
        seasonal_sen_slope = NA_real_,
        seasonal_sen_lower = NA_real_,
        seasonal_sen_upper = NA_real_,
        
        common_trend_estimable = FALSE,
        
        reason = paste0(
          "Season-specific trends retained: ",
          "van Belle-Hughes p = ",
          formatC(
            het$p_heterogeneity,
            digits = 3,
            format = "f"
          )
        )
      )
    }
  }
)


print(
  common_results
)


# 11. TABLES ------------------------------------

decision_table <- heterogeneity_results %>%
  left_join(
    common_results,
    by = "parameter",
    suffix = c(
      "_heterogeneity",
      "_common"
    )
  ) %>%
  mutate(
    
    interpretation = case_when(
      
      is.na(
        p_heterogeneity
      ) ~
        "Heterogeneity could not be evaluated",
      
      p_heterogeneity < ALPHA ~
        paste0(
          "Evidence of heterogeneous temporal trends between ",
          "fishing seasons; interpret season-specific Mann-Kendall ",
          "and Sen slopes separately."
        ),
      
      TRUE ~
        paste0(
          "No evidence of heterogeneous temporal trends between ",
          "fishing seasons; seasonal Mann-Kendall and a common ",
          "seasonal Sen slope may be reported."
        )
    )
  )


print(
  decision_table
)


# 12. COMPACT CJFAS TABLE -----------------------------------------------------

table_cjfas_season <- season_results %>%
  transmute(
    
    Parameter = parameter,
    
    Season = Temp,
    
    n = n,
    
    `Kendall tau` = tau,
    
    `MK Z` = Z,
    
    `MK p` = p_value,
    
    `Sen slope (cm yr-1)` =
      sen_slope,
    
    `Sen 95% CI lower` =
      sen_lower,
    
    `Sen 95% CI upper` =
      sen_upper
  )


table_cjfas_common <- decision_table %>%
  transmute(
    
    Parameter = parameter,
    
    `van Belle-Hughes chi-square` =
      chi2_heterogeneity,
    
    `van Belle-Hughes df` =
      df_heterogeneity,
    
    `van Belle-Hughes p` =
      p_heterogeneity,
    
    `Common trend applicable` =
      common_trend_estimable,
    
    `Seasonal MK Z` =
      Z,
    
    `Seasonal MK p` =
      p_value,
    
    `Common Sen slope (cm yr-1)` =
      seasonal_sen_slope,
    
    `Common Sen 95% CI lower` =
      seasonal_sen_lower,
    
    `Common Sen 95% CI upper` =
      seasonal_sen_upper,
    
    Interpretation =
      interpretation
  )


# 13. PRINT MANUSCRIPT-READY NUMBERS

cat(
  "\n",
  "============================================================\n",
  "SEASON-SPECIFIC MANN-KENDALL + SEN\n",
  "============================================================\n"
)

season_results %>%
  mutate(
    across(
      c(
        tau,
        Z,
        p_value,
        sen_slope,
        sen_lower,
        sen_upper
      ),
      ~ round(.x, 4)
    )
  ) %>%
  print(
    n = Inf
  )


cat(
  "\n",
  "============================================================\n",
  "VAN BELLE-HUGHES HETEROGENEITY\n",
  "============================================================\n"
)

heterogeneity_results %>%
  mutate(
    across(
      where(is.numeric),
      ~ round(.x, 4)
    )
  ) %>%
  print(
    n = Inf
  )


cat(
  "\n",
  "============================================================\n",
  "COMMON SEASONAL TREND — ONLY WHEN JUSTIFIED\n",
  "============================================================\n"
)

common_results %>%
  mutate(
    across(
      where(is.numeric),
      ~ round(.x, 4)
    )
  ) %>%
  print(
    n = Inf
  )


# 14. FIGURES AND PUBLICATION TABLES --------------------------------------------
# The statistics and accepted estimates above are the single source for all
# figures and tables. No historical workbook is reloaded.
# Figure 2; Tables S4 (common trend) and S5 (season-specific trends).

# 15. DATA FOR FIGURES ---------------------------------------------------------
est <- dat %>%
  mutate(
    Year = as.numeric(Year),
    
    Temp = factor(
      Temp,
      levels = c("I", "II")
    ),
    
    Season = factor(
      if_else(
        Temp == "I",
        "I Temporada",
         "II Temporada"
      ),
      levels = c(
        "I Temporada",
         "II Temporada"
      )
    )
  ) %>%
  arrange(Year, Temp)



# 16. VALIDATION ----

stopifnot(
  nrow(est) == nrow(dat),
  all(c("I", "II") %in% as.character(est$Temp))
)

required_est <- c(
  "Year",
  "Temp",
  "L50",
  "L50_Lower",
  "L50_Upper",
  "SR",
  "SR_Lower",
  "SR_Upper"
)

if (!all(required_est %in% names(est))) {
  
  stop(
    "Missing columns in estimates: ",
    paste(
      setdiff(required_est, names(est)),
      collapse = ", "
    )
  )
}


# 17. LONG FORMAT FOR FIGURES ----

est_long <- bind_rows(
  
  est %>%
    transmute(
      Year,
      Temp,
      Season,
      parameter = "L50",
      estimate = L50,
      lower = L50_Lower,
      upper = L50_Upper
    ),
  
  est %>%
    transmute(
      Year,
      Temp,
      Season,
      parameter = "SR",
      estimate = SR,
      lower = SR_Lower,
      upper = SR_Upper
    )
) %>%
  mutate(
    parameter = factor(
      parameter,
      levels = c("L50", "SR")
    )
  )


# 18. ROBUST SEN TREND LINES ----
#
# For visualization only:
#
# y = a + b * year
#
# where b is the season-specific Sen slope and
#
# a = median(y - b*year)
#
# The inferential results remain those from Mann–Kendall / Sen.
# ==============================================================================

sen_lines <- season_results %>%
  mutate(
    Temp = factor(
      Temp,
      levels = c("I", "II")
    )
  ) %>%
  select(
    parameter,
    Temp,
    sen_slope
  ) %>%
  left_join(
    est_long %>%
      group_by(parameter, Temp) %>%
      summarise(
        year_min = min(Year),
        year_max = max(Year),
        .groups = "drop"
      ),
    by = c("parameter", "Temp")
  )


# Calculate robust intercept separately
sen_intercepts <- est_long %>%
  inner_join(
    season_results %>%
      select(
        parameter,
        Temp,
        sen_slope
      ) %>%
      mutate(
        Temp = factor(
          Temp,
          levels = c("I", "II")
        )
      ),
    by = c(
      "parameter",
      "Temp"
    )
  ) %>%
  group_by(
    parameter,
    Temp,
    sen_slope
  ) %>%
  summarise(
    intercept = median(
      estimate - sen_slope * Year,
      na.rm = TRUE
    ),
    .groups = "drop"
  )


sen_lines <- sen_lines %>%
  left_join(
    sen_intercepts,
    by = c(
      "parameter",
      "Temp",
      "sen_slope"
    )
  ) %>%
  mutate(
    Season = if_else(
      Temp == "I",
      "I Temporada",
       "II Temporada"
    ),
    
    Season = factor(
      Season,
      levels = c(
        "I Temporada",
         "II Temporada"
      )
    )
  )


# 19. FOREST-PLOT DATA----

forest_season <- season_results %>%
  transmute(
    parameter,
    
    group = if_else(
      Temp == "I",
      "I Temporada",
       "II Temporada"
    ),
    
    slope = sen_slope,
    lower = sen_lower,
    upper = sen_upper
  )


forest_common <- common_results %>%
  filter(
    common_trend_estimable
  ) %>%
  transmute(
    parameter,
    group = "Tendencia común",
    slope = seasonal_sen_slope,
    lower = seasonal_sen_lower,
    upper = seasonal_sen_upper
  )


forest_dat <- bind_rows(
  forest_season,
  forest_common
) %>%
  mutate(
    
    group = factor(
      group,
      levels = c(
        "Tendencia común",
         "II Temporada",
        "I Temporada"
      )
    ),
    
    parameter = factor(
      parameter,
      levels = c(
        "L50",
        "SR"
      )
    )
  )


# 20. ANNOTATION DATA----

annotations <- common_results %>%
  left_join(
    heterogeneity_results %>%
      select(
        parameter,
        p_heterogeneity
      ),
    by = "parameter"
  ) %>%
  mutate(
    
    label = case_when(
      
      parameter == "L50" ~ paste0(
        "Pendiente común = ",
        sprintf("%.3f", seasonal_sen_slope),
        " cm año\u207B\u00B9\n",
        "SMK: p = ",
        sprintf("%.4f", p_value),
        "\n",
        "Heterogeneidad: p = ",
        sprintf("%.3f", p_heterogeneity)
      ),
      
      parameter == "SR" ~ paste0(
        "Pendiente común = ",
        sprintf("%.3f", seasonal_sen_slope),
        " cm año\u207B\u00B9\n",
        "SMK: p = ",
        sprintf("%.4f", p_value),
        "\n",
        "Heterogeneidad: p = ",
        sprintf("%.3f", p_heterogeneity)
      )
    )
  )


# 21. COMMON GRAPHICAL THEME----

theme_cjfas <- theme_bw(
  base_size = 10
) +
  theme(
    axis.title = element_text(
      size = 10
    ),
    
    axis.text = element_text(
      size = 9
    ),
    
    legend.title = element_blank(),
    
    legend.position = "top",
    
    legend.justification = "left",
    
    strip.background = element_blank(),
    
    strip.text = element_text(
      face = "bold",
      size = 10
    ),
    
    plot.tag = element_text(
      face = "bold",
      size = 12
    ),
    
    plot.margin = margin(
      5.5,
      8,
      5.5,
      5.5
    )
  )


# 22. MAIN FIGURE — PANEL A: L50 THROUGH TIME----

dat_L50 <- est_long %>%
  filter(parameter == "L50") %>%
  tidyr::complete(
    Year = seq(min(Year, na.rm = TRUE),
               max(Year, na.rm = TRUE),
               by = 1),
    Season
  )

ann_L50 <- annotations %>%
  filter(
    parameter == "L50"
  )

pA <- ggplot(
  dat_L50,
  aes(
    x = Year,
    y = estimate,
    fill = Season,
    linetype = Season,
    group = Season
  )
) +
  geom_abline(
    data = sen_lines %>%
      filter(parameter == "L50"),
    aes(
      intercept = intercept,
      slope = sen_slope,
      linetype = Season,
      colour = Season
    ),
    inherit.aes = FALSE,
    linewidth = 0.7
  ) +
  geom_line(
    linewidth = 0.55,
    colour = "black",
    na.rm = FALSE
  ) +
  
  geom_point(
    size = 2.5,
    stroke = 0.75,
    shape = 22,
    na.rm = TRUE
  ) +
  
  scale_colour_manual(
    values = c(
      "I Temporada"  = "#F56574",
       "II Temporada" = "#005187"
    ),
    na.translate = FALSE
  )+
  
  annotate(
    "text",
    x = Inf,
    y = Inf,
    label = ann_L50$label,
    hjust = 1.05,
    vjust = 1.15,
    size = 3
  ) +
  
  scale_fill_manual(
    values = c(
      "I Temporada"  = "white",
       "II Temporada" = "black"
    ),
    breaks = c(
      "I Temporada",
       "II Temporada"
    ),
    na.translate = FALSE
  ) +
  
  scale_linetype_manual(
    values = c(
      "I Temporada"  = "dashed",
       "II Temporada" = "solid"
    ),
    breaks = c(
      "I Temporada",
       "II Temporada"
    ),
    na.translate = FALSE
  ) +
  
  scale_x_continuous(
    breaks = seq(
      1996,
      max(2024, max(est$Year)),
      by = 4
    )
  ) +
  
  scale_y_continuous(
    breaks = seq(
      8,
      17,
      by = 2
    ), limits = c(8, 16)
  ) +
  
  labs(
    x = NULL,
    y = expression(L[50]~"(cm)")
  ) +
  
  theme_cjfas

pA

# 23. MAIN FIGURE — PANEL B: SR THROUGH TIME ----
dat_SR <- est_long %>%
  filter(parameter == "SR") %>%
  tidyr::complete(
    Year = seq(
      min(Year, na.rm = TRUE),
      max(Year, na.rm = TRUE),
      by = 1
    ),
    Season
  )

ann_SR <- annotations %>%
  filter(parameter == "SR")


pB <- ggplot(
  dat_SR,
  aes(
    x = Year,
    y = estimate,
    fill = Season,
    linetype = Season,
    group = Season
  )
) +
  
  # Sen slope
  geom_abline(
    data = sen_lines %>%
      filter(parameter == "SR"),
    aes(
      intercept = intercept,
      slope = sen_slope,
      linetype = Season,
      colour = Season
    ),
    inherit.aes = FALSE,
    linewidth = 0.7
  ) +
  
  # Observed temporal series
  geom_line(
    linewidth = 0.55,
    colour = "black",
    na.rm = FALSE
  ) +
  
  # Observations
  geom_point(
    size = 2.5,
    stroke = 0.75,
    shape = 22,
    na.rm = TRUE
  ) +
  
  # Sen-line colours
  scale_colour_manual(
    values = c(
      "I Temporada"  = "#F56574",
       "II Temporada" = "#005187"
    ),
    na.translate = FALSE
  ) +
  
  # Annotation
  annotate(
    "text",
    x = Inf,
    y = Inf,
    label = ann_SR$label,
    hjust = 1.05,
    vjust = 1.15,
    size = 3
  ) +
  
  # Point fills
  scale_fill_manual(
    values = c(
      "I Temporada"  = "white",
       "II Temporada" = "black"
    ),
    breaks = c(
      "I Temporada",
       "II Temporada"
    ),
    na.translate = FALSE
  ) +
  
  # Season line types
  scale_linetype_manual(
    values = c(
      "I Temporada"  = "dashed",
       "II Temporada" = "solid"
    ),
    breaks = c(
      "I Temporada",
       "II Temporada"
    ),
    na.translate = FALSE
  ) +
  
  scale_x_continuous(
    breaks = seq(
      1996,
      max(2024, max(est$Year)),
      by = 4
    )
  ) +
  scale_y_continuous(
    breaks = seq(
      0,
      2.0,
      by = 0.5
    ), limits = c(0, 1.5)
  ) +
  
  labs(
    x = NULL,
    y = "SR (cm)"
  ) +
  
  theme_cjfas

pB

# 24. MAIN FIGURE — PANEL C: L50 SEN SLOPES -----
forest_dat <- forest_dat %>%
  mutate(
    group = recode(
      as.character(group),
      "I Temporada"      = "I",
       "II Temporada"     = "II",
      "Tendencia común"  = "I-II"
    ),
    group = factor(
      group,
      levels = c("I-II", "II", "I")
    )
  )

pC <- forest_dat %>%
  filter(
    parameter == "L50"
  ) %>%
  
  ggplot(
    aes(
      x = slope,
      y = group
    )
  ) +
  
  geom_vline(
    xintercept = 0,
    linetype = 3,
    linewidth = 0.45
  ) +
  
  geom_errorbarh(
    aes(
      xmin = lower,
      xmax = upper, 
      colour = group
    ),
    height = 0.14,
    linewidth = 0.6
  ) +
  
  geom_point(
    aes(
      fill = group 
    ),
    shape = 21,
    size = 3.6
  ) +
  
  scale_fill_manual(
    values = c(
      "I-II" = "black",
      "II"   = "#005187",
      "I"    = "#F56574"
    ),
    guide = "none"
  ) +
  
  scale_colour_manual(
    values = c(
      "I-II" = "black",
      "II"   = "#005187",
      "I"    = "#F56574"
    ),
    guide = "none"
  ) +
  
  labs(
    x = NULL,
    y = NULL
  ) +
  
  theme_cjfas +
  theme(
    legend.position = "none", 
    axis.text.y = element_text(size = 12)
  )

pC

# 25. MAIN FIGURE — PANEL D: SR SEN SLOPES----

pD <- forest_dat %>%
  filter(
    parameter == "SR"
  ) %>%
  
  ggplot(
    aes(
      x = slope,
      y = group
    )
  ) +
  
  geom_vline(
    xintercept = 0,
    linetype = 3,
    linewidth = 0.45
  ) +
  
  geom_errorbarh(
    aes(
      xmin = lower,
      xmax = upper, 
      colour = group
    ),
    height = 0.14,
    linewidth = 0.6
  ) +
  
  geom_point(
    aes(
      fill = group 
    ),
    size = 3.6, 
    shape = 21
  ) +
  
  scale_fill_manual(
    values = c(
      "I-II" = "black",
      "II"   = "#005187",
      "I"    = "#F56574"
    ),
    guide = "none"
  ) +
  
  scale_colour_manual(
    values = c(
      "I-II" = "black",
      "II"   = "#005187",
      "I"    = "#F56574"
    ),
    guide = "none"
  ) +
  
  labs(
    x = expression(
      "Pendiente de Sen (cm año"^{-1}*")"
    ),
    y = NULL
  ) +
  
  theme_cjfas +
  theme(
    legend.position = "none", 
    axis.text.y = element_text(size = 12)
  )
pD

# 26. MAIN MULTIPANEL FIGURE -----

design_main <- "
AC
BD
"

fig_main_trends <-
  pA + pB + pC + pD +
  plot_layout(
    design = design_main,
    widths = c(2.5, 1),
    heights = c(1, 1),
    guides = "collect"
  ) +
  plot_annotation(
    tag_levels = "A"
  )

fig_main_trends <- fig_main_trends &
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.box = "horizontal",
    legend.justification = "center"
  )

fig_main_trends


# PNG
ggsave(
  filename = file.path(
    cout_fig,
    "08_Figure2_temporal_trends.png"
  ),
  plot = fig_main_trends,
  width = 4482*1.05,
  height = 3710*1.05,
  units = "px",
  dpi = 600
)

# ==============================================================================
# 27. MAIN TABLE
# ==============================================================================
#
# This is deliberately compact.
# The detailed season-specific statistics go to Supplement.
# ==============================================================================

table_main <- common_results %>%
  
  left_join(
    heterogeneity_results %>%
      select(
        parameter,
        chi2_heterogeneity,
        df_heterogeneity,
        p_heterogeneity
      ),
    
    by = "parameter"
  ) %>%
  
  transmute(
    
    Parameter = parameter,
    
    `Heterogeneity chi-square` =
      chi2_heterogeneity,
    
    df =
      df_heterogeneity,
    
    `p heterogeneity` =
      p_heterogeneity,
    
    `Common Sen slope (cm yr-1)` =
      seasonal_sen_slope,
    
    `95% CI lower` =
      seasonal_sen_lower,
    
    `95% CI upper` =
      seasonal_sen_upper,
    
    `Seasonal MK Z` =
      Z,
    
    `Seasonal MK p` =
      p_value
  )


table_main


write.csv(
  table_main,
  file.path(
    cout_tab,
    "08_S4_common_temporal_trends.csv"
  ),
  row.names = FALSE
)


# ==============================================================================
# 29. SUPPLEMENTARY TABLE 1
# SEASON-SPECIFIC MANN–KENDALL + SEN
# ==============================================================================

table_S_season <- season_results %>%
  
  transmute(
    
    Parameter =
      parameter,
    
    Season =
      Temp,
    
    n,
    
    `First year` =
      first_year,
    
    `Last year` =
      last_year,
    
    `Kendall tau` =
      tau,
    
    `MK S` =
      S,
    
    `Var(S)` =
      var_S,
    
    `MK Z` =
      Z,
    
    `MK p` =
      p_value,
    
    `Sen slope (cm yr-1)` =
      sen_slope,
    
    `Sen 95% CI lower` =
      sen_lower,
    
    `Sen 95% CI upper` =
      sen_upper
  )


table_S_season


# ==============================================================================
# 30. SUPPLEMENTARY TABLE 2
# TREND HETEROGENEITY + COMMON TREND
# ==============================================================================

table_S_common <- heterogeneity_results %>%
  
  left_join(
    common_results,
    by = "parameter"
  ) %>%
  
  transmute(
    
    Parameter =
      parameter,
    
    `Number of seasons` =
      n_seasons,
    
    `VBH total chi-square` =
      chi2_total,
    
    `VBH common-trend chi-square` =
      chi2_common_trend,
    
    `VBH heterogeneity chi-square` =
      chi2_heterogeneity,
    
    `VBH df` =
      df_heterogeneity,
    
    `VBH p` =
      p_heterogeneity,
    
    `Common trend estimable` =
      common_trend_estimable,
    
    `Seasonal MK S` =
      S,
    
    `Seasonal MK Var(S)` =
      var_S,
    
    `Seasonal MK Z` =
      Z,
    
    `Seasonal MK p` =
      p_value,
    
    `Common Sen slope (cm yr-1)` =
      seasonal_sen_slope,
    
    `Common Sen 95% CI lower` =
      seasonal_sen_lower,
    
    `Common Sen 95% CI upper` =
      seasonal_sen_upper
  )


table_S_common


# ==============================================================================
# 31. SUPPLEMENTARY TABLE 3
# COMPLETE TIME SERIES USED FOR TREND ANALYSIS
# ==============================================================================

table_S_series <- est %>%
  transmute(
    
    Year,
    
    Season = as.character(Temp),
    
    L50,
    
    L50_Lower,
    
    L50_Upper,
    
    SR,
    
    SR_Lower,
    
    SR_Upper,
    
    Hellinger,
    
    GOF_Deviance,
    
    GOF_p,
    
    accepted
  )


# ==============================================================================
# 32. EXPORT ALL TABLES TO ONE EXCEL
# ==============================================================================

write_xlsx(
  list(
    seasonal_MK_Sen = season_results,
    trend_heterogeneity = heterogeneity_results,
    common_seasonal_trend = common_results,
    decision_table = decision_table,
    CJFAS_seasonal = table_cjfas_season,
    CJFAS_common = table_cjfas_common,
    S4_common_trend = table_main,
    S5_seasonal_MK_Sen = table_S_season,
    QC_VBH_common = table_S_common,
    QC_time_series = table_S_series
  ),
  path = file_out
)


# Individual CSV files
write.csv(
  table_S_season,
  file.path(
    cout_tab,
    "08_S5_seasonal_temporal_trends.csv"
  ),
  row.names = FALSE
)


write.csv(
  table_S_common,
  file.path(
    cout_tab,
    "08_QC_VBH_common_trend.csv"
  ),
  row.names = FALSE
)


write.csv(
  table_S_series,
  file.path(
    cout_tab,
    "08_QC_selectivity_time_series.csv"
  ),
  row.names = FALSE
)


# ==============================================================================
# 33. CONSOLE CHECK
# ==============================================================================

cat(
  "\n================ MAIN TABLE ================\n"
)

print(
  table_main,
  n = Inf
)


cat(
  "\n========== SUPPLEMENT: SEASONAL ============\n"
)

print(
  table_S_season,
  n = Inf
)


cat(
  "\n========== SUPPLEMENT: COMMON ==============\n"
)

print(
  table_S_common,
  n = Inf
)


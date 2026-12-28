# ==============================================================================
# 13. SUPPLEMENTARY SELECTIVITY FIGURES S2, S3, S5
# ==============================================================================
rm(list = ls()); gc(reset = TRUE)
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)

OUT <- "output"
ARCHIVE <- file.path(OUT, "archive", "data", "paper1_selectivity")
FIG_DPI <- 600L
PROFILE_N <- 400L
source("R/functions.R", local = TRUE)

read_csv_checked <- function(file, required) {
  if (!file.exists(file)) stop("Missing input: ", file)
  d <- read.csv(file, check.names = FALSE, stringsAsFactors = FALSE)
  if (!all(required %in% names(d))) stop("Missing columns in ", file)
  d
}
save_figure <- function(p, stem, width, height) {
  ggsave(file.path(OUT, paste0(stem, ".png")), p, width = width,
         height = height, units = "cm", dpi = FIG_DPI, bg = "white")
  saveRDS(p, file.path(OUT, paste0(stem, ".rds")))
}

# 1. FIGURE S2: median curves by regime and fishing season ----------------------
# Reconstruct from the same final point estimates used in Tables S3 and 2.
results <- read_excel(file.path(OUT, "07_S3_selectivity_estimates_diagnostics.xlsx"),
                      sheet = "estimates_diagnostics")
curve_plot_dat <- results %>%
  filter(as.logical(accepted), is.finite(L50), is.finite(SR), SR > 0) %>%
  select(Survey, Year, Month, Temp, Temp_label, L50, SR) %>%
  mutate(
    Periodo = case_when(
      Year < 2004 | (Year == 2004 & Temp == "I") ~ "R1",
      (Year == 2004 & Temp == "II") | (Year > 2004 & Year < 2016) |
        (Year == 2016 & Temp == "I") ~ "R2",
      (Year == 2016 & Temp == "II") | Year > 2016 ~ "R3"
    ),
    Periodo = factor(Periodo, levels = c("R1", "R2", "R3")),
    Temp = factor(Temp, levels = c("I", "II"),
                  labels = c("I temporada", "II temporada"))
  ) %>%
  crossing(Size = seq(5, 20, by = 0.1)) %>%
  mutate(Selectivity = plogis(log(3) * (Size - L50) / SR)) %>%
  arrange(Temp, Periodo, Year, Month, Size)
stopifnot(!anyNA(curve_plot_dat$Periodo), !anyNA(curve_plot_dat$Temp))
curve_summary <- curve_plot_dat %>%
  group_by(Temp, Periodo, Size) %>%
  summarise(Selectivity_med = median(Selectivity, na.rm = TRUE), .groups = "drop")
pal_periodos <- c(
  "R1" = "#0072B2",  # Azul intenso
  "R2" = "#D55E00",  # Rojo anaranjado
  "R3" = "#009E73"   # Verde esmeralda
)


Fig_S2_selectivity_curves_decades <- ggplot() +
  
  geom_hline(
    yintercept = 0.5,
    linetype = 2,
    linewidth = 0.35,
    colour = "grey45"
  ) +
  
  # curvas individuales
  geom_line(
    data = curve_plot_dat,
    aes(
      x = Size,
      y = Selectivity,
      group = Temp_label,
      # colour = Periodo
    ),
    linewidth = 0.40,
    color = "gray80",
    # alpha = 0.30
  ) +
  
  # curva resumen por período
  geom_line(
    data = curve_summary,
    aes(
      x = Size,
      y = Selectivity_med,
      colour = Periodo
    ),
    linewidth = 1.05
  ) +
  
  facet_wrap(
    ~Temp,
    ncol = 2,
    labeller = as_labeller(c(
      "I temporada"  = "(A) I temporada",
      "II temporada" = "(B) II temporada"
    ))
  ) +
  
  scale_colour_manual(
    values = pal_periodos,
    breaks = c("R1", "R2", "R3"),
    labels = c(
      "R1: 1996-I–2004-I",
      "R2: 2004-II–2016-I",
      "R3: 2016-II–2024-II"
    ),
    name = "Período"
  ) +
  
  scale_x_continuous(
    limits = c(5, 20),
    breaks = seq(5, 20, by = 5),
    expand = expansion(mult = 0.01)
  ) +
  
  scale_y_continuous(
    limits = c(0, 1),
    breaks = c(0, 0.5, 1),
    expand = expansion(mult = 0.01)
  ) +
  
  labs(
    x = "Longitud total (cm)",
    y = "Selectividad"
  ) +
  
  theme_bw(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    strip.background = element_rect(
      fill = "grey95",
      colour = "black",
      linewidth = 0.4
    ),
    strip.text = element_text(size = 8.5),
    axis.text = element_text(size = 8, colour = "black"),
    axis.title = element_text(size = 9, colour = "black"),
    legend.position = "right",
    legend.title = element_text(size = 8),
    legend.text = element_text(size = 7.5),
    panel.border = element_rect(
      colour = "black",
      fill = NA,
      linewidth = 0.4
    )
  )

Fig_S2_selectivity_curves_decades


save_figure(Fig_S2_selectivity_curves_decades,
            "13_S2_selectivity_curves_regimes", 18 * 0.8, 8.5 * 0.8)
write.csv(curve_summary, file.path(OUT, "13_QC_S2_median_curves.csv"), row.names = FALSE)

# 2. FIGURE S3: 2000-II identifiability ---------------------------------------
# Current profile: actual stored search bounds from the optimization workbook.
# Historical profile: retained separately, not substituted for the current fit.
DataLong <- read_excel(file.path(OUT, "03_selectivity_data.xlsx"))
tmp_target <- DataLong %>% filter(Temp_label == "2000-II") %>% arrange(Size)
stopifnot(nrow(tmp_target) > 0, length(unique(tmp_target$Survey)) == 1)
survey_target <- unique(tmp_target$Survey)
bounds <- read_excel(file.path(OUT, "07_S2_optimization_specifications.xlsx"),
                     sheet = "bounds") %>% filter(Survey == survey_target)
stopifnot(nrow(bounds) == 1, bounds$L50_Lower > 0, bounds$SR_Lower > 0)
L50_lo <- bounds$L50_Lower; L50_hi <- bounds$L50_Upper
SR_lo <- bounds$SR_Lower; SR_hi <- bounds$SR_Upper
# 2000-II has no historical manual data correction in script 07.
# Check endpoints and local brackets to locate the conditional minimum.
conditional_sr <- function(L50_fixed) {
  fun <- function(log_SR) objective_composition(c(log(L50_fixed), log_SR), tmp_target)
  grid <- seq(log(SR_lo), log(SR_hi), length.out = 100L)
  vals <- vapply(grid, fun, numeric(1))
  local <- which(vals[2:99] <= vals[1:98] & vals[2:99] <= vals[3:100]) + 1
  candidates <- c(grid[1], grid[100], grid[which.min(vals)],
                  vapply(local, function(i) optimize(fun, c(grid[i-1], grid[i+1]))$minimum,
                         numeric(1)))
  values <- vapply(candidates, fun, numeric(1))
  i <- which.min(values)
  tibble(L50 = L50_fixed, SR_conditional = exp(candidates[i]), objective = values[i])
}
profile_current <- bind_rows(lapply(seq(L50_lo, L50_hi, length.out = PROFILE_N),
                                    conditional_sr)) %>%
  mutate(Delta_objective = objective - min(objective))
profile_min <- profile_current %>% slice_min(objective, n = 1, with_ties = FALSE)
write.csv(profile_current, file.path(OUT, "13_QC_S3_profile_current.csv"), row.names = FALSE)

# Composition panel shared by both profiles; no recomputation of catch data.
comp_target <- data.frame(
  Size = tmp_target$Size,
  Crucero = normalize_comp(tmp_target$SurveyAbundance),
  Pesqueria = normalize_comp(tmp_target$CatchAbundance)
)
p_S3_B <- ggplot(
  comp_target,
  aes(x = Size)
) +
  
  geom_step(
    aes(
      y = Crucero,
      colour = "Crucero"
    ),
    linewidth = 0.8
  ) +
  
  geom_step(
    aes(
      y = Pesqueria,
      colour = "Pesquería"
    ),
    linewidth = 0.9
  ) +
  
  scale_colour_manual(
    values = c(
      "Crucero"   = "grey55",
      "Pesquería" = "black"
    ),
    name = NULL
  )+ 
  scale_x_continuous(
    limits = c(
      min(tmp_target$Size, na.rm = TRUE),
      max(tmp_target$Size, na.rm = TRUE)
    ),
    breaks = seq(5, 20, by = 5),
    expand = expansion(mult = c(0, 0))
  ) +
  
  scale_y_continuous(
    limits = c(0, NA),
    expand = expansion(mult = c(0, 0.01))
  ) +
  
  labs(
    x = "Longitud total (cm)",
    y = "Frecuencia relativa"
  ) +
  
  theme_bw(base_size = 10) +
  
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    legend.position = "inside",
    legend.position.inside = c(0.02, 0.98),
    legend.justification = c(0, 1),
    legend.title = element_blank(),
    legend.text = element_text(size = 8.5)
  )


make_profile_figure <- function(profile, historical = FALSE) {
  best <- profile %>% slice_min(objective, n = 1, with_ties = FALSE)
  boundary <- best$L50 == max(profile$L50)
  label <- if (historical) "Mínimo del perfil histórico" else if (boundary) {
    "Estimación de L50 próxima al límite"
  } else "Estimación de L50 interior"
  p <- ggplot(profile, aes(L50, Delta_objective)) +
    geom_line(linewidth = 0.8, colour = "black") +
    geom_vline(xintercept = best$L50, linetype = 2, linewidth = 0.45, colour = "grey35") +
    geom_point(data = best, shape = 21, size = 2.8, stroke = 0.6,
               fill = "white", colour = "black") +
    annotate("text", x = max(profile$L50) - 0.04 * diff(range(profile$L50)),
             y = max(profile$Delta_objective) * 0.90, label = label,
             angle = 90, hjust = 1, size = 2.2) +
    scale_x_continuous(limits = range(profile$L50), expand = expansion(mult = c(0, 0.01))) +
    labs(x = expression(L[50] ~ "(cm)"), y = expression(Delta ~ "función objetivo")) +
    theme_bw(base_size = 10)
  (p | p_S3_B) + plot_annotation(tag_levels = "A", title = "2000-II")
}

Fig_S3 <- make_profile_figure(profile_current)
save_figure(Fig_S3, "13_S3_identifiability_2000II", 17, 7.8)
message("S3 current profile: minimum at L50 = ", profile_min$L50,
        "; bounds = ", L50_lo, "–", L50_hi, " cm")

# 3. FIGURE S5: sensitivity to effective sample size --------------------------
# The simple boxplot produced by script 07 is NOT the three-panel manuscript
# figure. Use the existing season-level bootstrap results without rerunning.
NEFF_GRID <- c(250, 500, 1000, 2000, 4000)
make_s5 <- function(neff_sensitivity, stem) {
  stopifnot(all(c("Neff", "Temp_label", "L50_CI_width", "SR_CI_width",
                  "convergence", "boundary_rate") %in% names(neff_sensitivity)))
  stopifnot(setequal(unique(neff_sensitivity$Neff), NEFF_GRID))
sens_plot_dat <- neff_sensitivity %>%
  select(
    Neff,
    Temp_label,
    L50_CI_width,
    SR_CI_width
  ) %>%
  pivot_longer(
    cols = c(
      L50_CI_width,
      SR_CI_width
    ),
    names_to = "Parameter",
    values_to = "CI_width"
  ) %>%
  mutate(
    Parameter = dplyr::recode(
      Parameter,
      L50_CI_width = "L50",
      SR_CI_width = "SR"
    ),
    Neff_f = factor(
      Neff,
      levels = NEFF_GRID
    )
  )


sens_summary <- sens_plot_dat %>%
  group_by(
    Parameter,
    Neff,
    Neff_f
  ) %>%
  summarise(
    n = sum(
      is.finite(CI_width)
    ),
    median = median(
      CI_width,
      na.rm = TRUE
    ),
    q25 = quantile(
      CI_width,
      probs = 0.25,
      na.rm = TRUE
    ),
    q75 = quantile(
      CI_width,
      probs = 0.75,
      na.rm = TRUE
    ),
    .groups = "drop"
  )


diag_summary <- neff_sensitivity %>%
  group_by(Neff) %>%
  summarise(
    conv_median = median(convergence, na.rm = TRUE),
    conv_q025    = quantile(convergence, 0.025, na.rm = TRUE),
    conv_q975    = quantile(convergence, 0.975, na.rm = TRUE),
    
    bound_median = median(boundary_rate, na.rm = TRUE),
    bound_q025    = quantile(boundary_rate, 0.025, na.rm = TRUE),
    bound_q975    = quantile(boundary_rate, 0.975, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Neff_f = factor(Neff, levels = NEFF_GRID)
  )

## ============================================================
## 2. PANEL A-B: ANCHO DEL IC (tu figura actual, con tags)
## ============================================================

p_ci <- ggplot(
  sens_summary,
  aes(
    x = Neff_f,
    y = median,
    group = 1
  )
) +
  geom_errorbar(
    aes(
      ymin = q25,
      ymax = q75
    ),
    width = 0.12,
    linewidth = 0.5,
    colour = "grey35"
  ) +
  geom_line(
    linewidth = 0.7,
    colour = "black"
  ) +
  geom_point(
    shape = 21,
    size = 2.7,
    stroke = 0.6,
    fill = "white",
    colour = "black"
  ) +
  facet_wrap(
    ~Parameter,
    scales = "free_y",
    ncol = 1,
    labeller = as_labeller(
      c(
        L50 = "L50",
        SR  = "SR"
      )
    )
  ) +
  labs(
    x = expression(N[eff]),
    y = "Ancho IC95%\nbootstrap (cm)"
  ) +
  theme_bw(base_size = 10) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    strip.background = element_rect(
      fill = "grey95",
      colour = "black",
      linewidth = 0.4
    )
  )

## ============================================================
## 3. PANEL C: CONVERGENCIA
## ============================================================

p_conv <- ggplot(
  diag_summary,
  aes(
    x = Neff_f,
    y = conv_median,
    group = 1
  )
) +
  geom_errorbar(
    aes(
      ymin = conv_q025,
      ymax = conv_q975
    ),
    width = 0.12,
    linewidth = 0.5,
    colour = "grey35"
  ) +
  geom_line(
    linewidth = 0.7,
    colour = "black"
  ) +
  geom_point(
    shape = 21,
    size = 2.7,
    stroke = 0.6,
    fill = "white",
    colour = "black"
  ) +
  scale_y_continuous(
    limits = c(0.95, 1.05),
    breaks = c(0.950, 0.975, 1.00, 1.025, 1.050),
    expand = expansion(mult = c(0, 0.0))
  ) +
  labs(
    x = expression(N[eff]),
    y = "Convergencia bootstrap"
  ) +
  ggtitle("Convergencia") +
  theme_bw(base_size = 10) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.title = element_text(
      hjust = 0.5,
      size = 10
    )
  )

## ============================================================
## 4. PANEL D: TASA DE SOLUCIONES EN EL LÍMITE
## ============================================================
diag_summary$bound_median <- diag_summary$bound_median*100
diag_summary$bound_q025 <- diag_summary$bound_q025*100
diag_summary$bound_q975 <- diag_summary$bound_q975*100

p_bound <- ggplot(
  diag_summary,
  aes(
    x = Neff_f,
    y = bound_median,
    group = 1
  )
) +
  geom_errorbar(
    aes(
      ymin = bound_q025,
      ymax = bound_q975
    ),
    width = 0.12,
    linewidth = 0.5,
    colour = "grey35"
  ) +
  geom_line(
    linewidth = 0.7,
    colour = "black"
  ) +
  geom_point(
    shape = 21,
    size = 2.7,
    stroke = 0.6,
    fill = "white",
    colour = "black"
  ) +
  labs(
    x = expression(N[eff]),
    y = "% de soluciones\nen el límite"
  ) +
  ggtitle("Soluciones en el límite") +
  theme_bw(base_size = 10) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    plot.title = element_text(
      hjust = 0.5,
      size = 10
    )
  )

## ============================================================
## 5. COMBINAR EN UNA SOLA FIGURA
## ============================================================

Fig_S5_full <- (p_ci | (p_conv / p_bound)) +
  plot_annotation(tag_levels = "A")

Fig_S5_full


  save_figure(Fig_S5_full, stem, 17, 13)
  write.csv(sens_summary, file.path(OUT, paste0(stem, "_CI_summary.csv")), row.names = FALSE)
  write.csv(diag_summary, file.path(OUT, paste0(stem, "_diagnostics.csv")), row.names = FALSE)
  invisible(Fig_S5_full)
}
neff_current <- read_excel(file.path(OUT, "07_S4_Neff_sensitivity.xlsx"), sheet = "season_level")
Fig_S5 <- make_s5(neff_current, "13_S5_Neff_sensitivity")
if (SAVE_HISTORICAL) {
  f <- file.path(ARCHIVE, "Fig_S4_Neff_sensitivity_season_level.csv")
  if (file.exists(f)) {
    neff_historical <- read_csv_checked(f, c("Neff", "Temp_label", "L50_CI_width",
      "SR_CI_width", "convergence", "boundary_rate"))
    Fig_S5_historical <- make_s5(neff_historical, "13_S5_Neff_sensitivity_historical")
  } else message("S5 historical sensitivity not found: ", f)
}
print(Fig_S2_selectivity_curves_decades)
print(Fig_S3)
print(Fig_S5)

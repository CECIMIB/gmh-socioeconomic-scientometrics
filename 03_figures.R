# Script: 03_figures.R
# Study: Socioeconomic development and knowledge generation in global mental health
# Purpose: Generate main figures (Figures 1-3) and supplementary figures (S1-S4)
#          at 300 dpi in PNG and LZW-compressed TIFF formats.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(ggplot2)
  library(patchwork)
  library(ggrepel)
  library(scales)
  library(metafor)
})

OUT_DIR <- "output"
FIG_DIR <- file.path(OUT_DIR, "figures")
dir.create(FIG_DIR, showWarnings = FALSE, recursive = TRUE)

res <- readRDS(file.path(OUT_DIR, "analysis_results.rds"))

# Colorblind-safe palette across income strata
pal_inc <- c(
  "High income"         = "#1B365D",
  "Upper middle income" = "#0077BB",
  "Lower middle income" = "#EE7733",
  "Low income"          = "#AA3377"
)
pal_abbr <- c(
  "HIC"  = "#1B365D",
  "UMIC" = "#0077BB",
  "LMIC" = "#EE7733",
  "LIC"  = "#AA3377"
)

inc_levels      <- c("High income", "Upper middle income", "Lower middle income", "Low income")
inc_abbr_levels <- c("HIC", "UMIC", "LMIC", "LIC")

short_ind <- c(
  "GDP per capita (current US$)"                                = "GDP per capita (US$)",
  "Human Development Index"                                     = "Human Development Index",
  "Current health expenditure (% of GDP)"                       = "Current health exp. (% GDP)",
  "Research and development expenditure (% of GDP)"             = "R&D expenditure (% GDP)",
  "Out-of-pocket expenditure (% of current health expenditure)" = "Out-of-pocket exp. (% CHE)",
  "Average years of schooling"                                  = "Average years of schooling",
  "Literacy rate, adult total (% of people ages 15 and above)"  = "Adult literacy rate (%)",
  "Literacy rate, youth total (% of people ages 15-24)"         = "Youth literacy rate (%)",
  "Share of population with no formal education"                = "No formal education (ratio)"
)

ind_order <- unname(short_ind)

theme_pub <- function(base_size = 8.5) {
  theme_classic(base_size = base_size, base_family = "Helvetica") +
    theme(
      axis.line          = element_line(color = "#222222", linewidth = 0.4),
      axis.ticks         = element_line(color = "#222222", linewidth = 0.35),
      axis.text          = element_text(color = "#222222", size = base_size - 0.8),
      axis.title         = element_text(color = "#111111", size = base_size, face = "bold"),
      strip.background   = element_blank(),
      strip.text         = element_text(color = "#111111", size = base_size, face = "bold", hjust = 0),
      legend.title       = element_text(size = base_size - 0.5, face = "bold"),
      legend.text        = element_text(size = base_size - 0.8),
      plot.title         = element_text(size = base_size + 0.5, face = "bold", color = "#111111", hjust = 0),
      plot.tag           = element_text(size = base_size + 2.5, face = "bold", color = "#111111"),
      panel.grid.major.y = element_line(color = "#EEEEEE", linewidth = 0.3),
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank()
    )
}

export_figure <- function(plot_obj, filename, width_mm, height_mm) {
  ggsave(file.path(FIG_DIR, paste0(filename, ".png")), plot_obj,
         width = width_mm, height = height_mm, units = "mm", dpi = 300, bg = "white")
  ggsave(file.path(FIG_DIR, paste0(filename, ".tif")), plot_obj,
         width = width_mm, height = height_mm, units = "mm", dpi = 300,
         device = "tiff", compression = "lzw", bg = "white")
}


# --- 1. Figure 1: PRISMA 2020 flow diagram ---

boxes <- tibble(
  xmin = c(8.5,  8.5,  54.0, 8.5,  54.0, 8.5,  54.0, 8.5),
  xmax = c(98.5, 49.0, 98.5, 49.0, 98.5, 49.0, 98.5, 84.0),
  ymin = c(94.2, 71.5, 71.5, 47.0, 47.0, 21.5, 21.5, 2.0),
  ymax = c(99.0, 91.8, 91.8, 68.0, 68.0, 43.5, 43.5, 18.0),
  fill = c("#1B365D", "#FFFFFF", "#F8FAFC", "#FFFFFF", "#F8FAFC", "#FFFFFF", "#F8FAFC", "#EFF5FB"),
  col  = c("#1B365D", "#1B365D", "#64748B", "#1B365D", "#64748B", "#1B365D", "#64748B", "#1B365D"),
  lwd  = c(0.6, 0.55, 0.45, 0.55, 0.45, 0.55, 0.45, 0.7)
)

sidebars <- tibble(
  xmin  = c(1.5, 1.5, 1.5),
  xmax  = c(6.5, 6.5, 6.5),
  ymin  = c(71.5, 21.5, 2.0),
  ymax  = c(91.8, 68.0, 18.0),
  fill  = c("#DCE7F2", "#E8F0F7", "#CFE0F0"),
  label = c("Identification", "Screening", "Included")
)

arrows_df <- tibble(
  x    = c(49.0, 28.75, 49.0, 28.75, 49.0, 28.75),
  xend = c(54.0, 28.75, 54.0, 28.75, 54.0, 28.75),
  y    = c(81.65, 71.5, 57.5, 47.0, 32.5, 21.5),
  yend = c(81.65, 68.0, 57.5, 43.5, 32.5, 18.0)
)

txt_df <- tibble(
  x     = c(53.5, 10.3, 55.8, 10.3, 55.8, 10.3, 55.8, 10.3),
  y     = c(96.6, 81.65, 81.65, 57.5, 57.5, 32.5, 32.5, 10.0),
  hjust = c(0.5, 0, 0, 0, 0, 0, 0, 0),
  col   = c("#FFFFFF", rep("#111111", 7)),
  face  = c("bold", rep("plain", 7)),
  sz    = c(3.2, 2.40, 2.40, 2.50, 2.35, 2.50, 2.35, 2.55),
  label = c(
    "Identification of publications via databases",
    "Records identified from databases (n = 2,113,712):\nPubMed/MEDLINE (n = 1,576,412)\nScopus (n = 439,980)\nWeb of Science platform (n = 97,320):\n• Web of Science Core Collection\n• SciELO Citation Index\n• KCI-Korean Journal Database",
    "Records removed before screening (n = 1,675,033):\nRemoved during cross-database consolidation:\n• Cross-database overlapping records\n• Records without verifiable full-text availability\n• Records lacking complete harmonised metadata",
    "Records screened (n = 438,679)\nUnique consolidated records (all Scopus-indexed;\n329,204 cross-indexed with PubMed ID metadata)",
    "Records excluded (n = 24,144):\nRemoved based on document type (n = 22,145):\n• Book chapters (11,149), conference papers/reviews (8,818)\n• Books (1,464), errata/retracted (711)\n• Article in press type (2), missing type (1)\nRemoved as articles in press by stage (n = 1,999)",
    "Reports assessed for eligibility (n = 414,535)\nMetadata completeness and deduplication checks",
    "Reports excluded (n = 53,677):\nIncomplete data for global analysis (n = 53,450):\n• Missing country or region affiliation metadata\nDuplicate records (n = 227):\n• Exact normalized DOI (n = 179)\n• Title (≥20 chars), year, journal, and first author\n  without distinct DOIs (n = 48)",
    "Studies included in the analysis (n = 360,858)\n138 countries; 1886–2024 (274,026 with PubMed ID metadata)\n\nHigh income: 311,199 (86.2%)   |   Upper middle income: 39,103 (10.8%)\nLower middle income: 9,958 (2.8%)   |   Low income: 598 (0.2%)"
  )
)

fig1 <- ggplot() +
  geom_rect(data = sidebars, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill),
            color = "#1B365D", linewidth = 0.4) +
  geom_text(data = sidebars, aes(x = (xmin + xmax) / 2, y = (ymin + ymax) / 2, label = label),
            angle = 90, fontface = "bold", size = 2.8, color = "#1B365D", family = "Helvetica") +
  geom_rect(data = boxes, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill, color = col),
            linewidth = boxes$lwd) +
  geom_segment(data = arrows_df, aes(x = x, xend = xend, y = y, yend = yend),
               arrow = arrow(length = unit(2.1, "mm"), type = "closed"),
               color = "#1B365D", linewidth = 0.5) +
  geom_text(data = txt_df, aes(x = x, y = y, label = label, hjust = hjust),
            color = txt_df$col, fontface = txt_df$face, size = txt_df$sz,
            family = "Helvetica", lineheight = 1.15) +
  scale_fill_identity() +
  scale_color_identity() +
  coord_cartesian(xlim = c(0, 100), ylim = c(0, 100), expand = FALSE) +
  theme_void()

export_figure(fig1, "Figure_1_PRISMA", width_mm = 180, height_mm = 165)


# --- 2. Figure 2: First-stage standardized and unstandardized associations ---

d2 <- res$s1_ede %>%
  mutate(
    inc_code = factor(recode(income_level,
                             "High income" = "HIC", "Upper middle income" = "UMIC",
                             "Lower middle income" = "LMIC", "Low income" = "LIC"
    ), levels = inc_abbr_levels),
    ind_short = factor(recode(indicator, !!!short_ind), levels = rev(ind_order)),
    fdr_star  = case_when(p_fdr < 0.001 ~ "***", p_fdr < 0.01 ~ "**", p_fdr < 0.05 ~ "*", TRUE ~ ""),
    cell_lbl  = sprintf("%.2f%s", beta_1_standardized, fdr_star),
    txt_col   = ifelse(abs(beta_1_standardized) > 0.62, "white", "#111111")
  )

p2a <- ggplot(d2, aes(x = inc_code, y = ind_short, fill = beta_1_standardized)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = cell_lbl, color = txt_col), size = 2.55, fontface = "bold", family = "Helvetica") +
  scale_color_identity() +
  scale_fill_gradient2(
    low = "#2166AC", mid = "#F7F7F7", high = "#B2182B",
    midpoint = 0, limits = c(-1, 1), name = expression(beta[std])
  ) +
  guides(fill = guide_colorbar(title.position = "left", title.vjust = 0.82)) +
  labs(x = NULL, y = NULL, title = "Standardized associations") +
  theme_pub(8.2) +
  theme(
    axis.line = element_blank(),
    axis.ticks = element_blank(),
    panel.grid.major.y = element_blank(),
    legend.position = "bottom",
    legend.title = element_text(margin = margin(r = 6)),
    legend.key.height = unit(2.8, "mm"),
    legend.key.width  = unit(12, "mm"),
    axis.text.x = element_text(face = "bold", size = 8.2),
    axis.text.y = element_text(size = 7.8)
  )

plot_slope_panels <- function(df_sub, x_lab, title_txt, ncol_f = 1L) {
  df_sub <- df_sub %>%
    mutate(inc_rev = factor(as.character(inc_code), levels = rev(inc_abbr_levels)))
  ggplot(df_sub, aes(x = b_plot, y = inc_rev, color = inc_code)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "#888888", linewidth = 0.35) +
    geom_linerange(aes(xmin = lo_plot, xmax = hi_plot), linewidth = 0.75, alpha = 0.85) +
    geom_point(size = 2.2) +
    scale_color_manual(values = pal_abbr, guide = "none") +
    scale_x_continuous(labels = label_comma()) +
    facet_wrap(~ facet_lbl, scales = "free_x", ncol = ncol_f) +
    labs(x = x_lab, y = NULL, title = title_txt) +
    theme_pub(8.0) +
    theme(
      panel.grid.major.y = element_blank(),
      panel.grid.major.x = element_line(color = "#EFEFEF", linewidth = 0.3),
      axis.text.y = element_text(face = "bold", size = 7.6),
      strip.text  = element_text(size = 7.8, face = "bold"),
      panel.spacing = unit(4, "mm")
    )
}

d2b <- d2 %>%
  filter(indicator %in% c("Human Development Index", "GDP per capita (current US$)")) %>%
  mutate(
    b_plot    = ifelse(indicator == "Human Development Index", beta_1 * 0.01, beta_1),
    lo_plot   = ifelse(indicator == "Human Development Index", ci_lower * 0.01, ci_lower),
    hi_plot   = ifelse(indicator == "Human Development Index", ci_upper * 0.01, ci_upper),
    facet_lbl = ifelse(indicator == "Human Development Index",
                       "HDI (per +0.01 unit)", "GDP per capita (per +US$1)")
  )

d2c <- d2 %>%
  filter(indicator %in% c(
    "Current health expenditure (% of GDP)",
    "Research and development expenditure (% of GDP)",
    "Out-of-pocket expenditure (% of current health expenditure)"
  )) %>%
  mutate(
    b_plot = beta_1, lo_plot = ci_lower, hi_plot = ci_upper,
    facet_lbl = factor(recode(indicator,
                              "Current health expenditure (% of GDP)"                       = "Current health exp. (% GDP)",
                              "Research and development expenditure (% of GDP)"             = "R&D expenditure (% GDP)",
                              "Out-of-pocket expenditure (% of current health expenditure)" = "Out-of-pocket exp. (% CHE)"
    ), levels = c("Current health exp. (% GDP)", "R&D expenditure (% GDP)", "Out-of-pocket exp. (% CHE)"))
  )

d2d <- d2 %>%
  filter(indicator %in% c(
    "Average years of schooling",
    "Literacy rate, adult total (% of people ages 15 and above)",
    "Literacy rate, youth total (% of people ages 15-24)"
  )) %>%
  mutate(
    b_plot = beta_1, lo_plot = ci_lower, hi_plot = ci_upper,
    facet_lbl = factor(recode(indicator,
                              "Average years of schooling"                                 = "Avg. years of schooling (per yr)",
                              "Literacy rate, adult total (% of people ages 15 and above)" = "Adult literacy (per +1 pp)",
                              "Literacy rate, youth total (% of people ages 15-24)"        = "Youth literacy (per +1 pp)"
    ), levels = c("Avg. years of schooling (per yr)", "Adult literacy (per +1 pp)", "Youth literacy (per +1 pp)"))
  )

p2b <- plot_slope_panels(d2b, "Annual publications (95% CI)", "Development and economic output", ncol_f = 1L)
p2c <- plot_slope_panels(d2c, "Additional annual publications per +1 percentage point (95% CI)",
                         "Health and R&D expenditure indicators", ncol_f = 3L)
p2d <- plot_slope_panels(d2d, "Additional annual publications per unit increase (95% CI)",
                         "Education attainment and literacy indicators", ncol_f = 3L)

fig2 <- ((p2a | p2b) + plot_layout(widths = c(1.18, 0.82))) /
  p2c / p2d +
  plot_layout(heights = c(1.35, 0.78, 0.78)) +
  plot_annotation(tag_levels = "A") &
  theme(plot.tag = element_text(face = "bold", size = 11))

export_figure(fig2, "Figure_2_Main_Associations", width_mm = 180, height_mm = 210)


# --- 3. Figure 3: Exploratory REML meta-regression plots ---

mr_specs <- tibble(
  indicator = c(
    "Current health expenditure (% of GDP)",
    "Research and development expenditure (% of GDP)",
    "Out-of-pocket expenditure (% of current health expenditure)",
    "Average years of schooling",
    "Average years of schooling",
    "Literacy rate, adult total (% of people ages 15 and above)"
  ),
  moderator = c(
    "Literacy rate, adult total (% of people ages 15 and above)",
    "Literacy rate, adult total (% of people ages 15 and above)",
    "Political corruption index",
    "GDP per capita (current US$)",
    "Political corruption index",
    "Political corruption index"
  ),
  title_lbl = c(
    "Current health expenditure", "R&D expenditure", "Out-of-pocket expenditure",
    "Average years of schooling", "Average years of schooling", "Adult literacy rate"
  ),
  x_lbl = c(
    "Adult literacy rate (%)", "Adult literacy rate (%)", "Political corruption index (0–1)",
    "GDP per capita (US$)", "Political corruption index (0–1)", "Political corruption index (0–1)"
  ),
  ann_pos = c("tl", "tl", "br", "tl", "tr", "tr")
)

fmt_p_ann <- function(p) if (p < 0.001) "< 0.001" else sprintf("= %.3f", p)
fmt_b_ann <- function(b) {
  if (abs(b) >= 100) format(round(b, 1), big.mark = ",", trim = TRUE)
  else if (abs(b) >= 1) sprintf("%.1f", b)
  else sprintf("%.3f", b)
}

mr_plots <- lapply(seq_len(nrow(mr_specs)), function(i) {
  ind <- mr_specs$indicator[i]
  mod <- mr_specs$moderator[i]
  
  d_pts <- res$s1_ede %>%
    filter(indicator == ind) %>%
    left_join(select(res$moderators_income, income_level, x_mod = all_of(mod)), by = "income_level") %>%
    mutate(inc_code = factor(recode(income_level,
                                    "High income" = "HIC", "Upper middle income" = "UMIC",
                                    "Lower middle income" = "LMIC", "Low income" = "LIC"
    ), levels = inc_abbr_levels))
  
  m_reml <- rma(yi = beta_1, sei = std_error_beta1, mods = ~ x_mod, data = d_pts,
                method = "REML", control = list(stepadj = 0.5, maxiter = 1000))
  x_grid <- seq(min(d_pts$x_mod), max(d_pts$x_mod), length.out = 100)
  pr     <- predict(m_reml, newmods = x_grid)
  d_line <- tibble(x = x_grid, y = as.numeric(pr$pred),
                   lo = as.numeric(pr$ci.lb), hi = as.numeric(pr$ci.ub))
  
  s3_row  <- filter(res$s3_ede, indicator == ind, moderator == mod)
  ann_txt <- paste0("βmod = ", fmt_b_ann(s3_row$beta_mod), "\n",
                    "pFDR ", fmt_p_ann(s3_row$p_mod_fdr), "\n",
                    "Residual I² = ", sprintf("%.1f%%", s3_row$residual_I2))
  
  pos   <- mr_specs$ann_pos[i]
  ann_x <- ifelse(pos == "tl", -Inf, Inf)
  ann_y <- ifelse(pos == "br", -Inf, Inf)
  ann_h <- ifelse(pos == "tl", -0.06, 1.06)
  ann_v <- ifelse(pos == "br", -0.22, 1.15)
  
  ggplot(d_pts, aes(x = x_mod, y = beta_1)) +
    geom_ribbon(data = d_line, aes(x = x, ymin = lo, ymax = hi), inherit.aes = FALSE,
                fill = "#1B365D", alpha = 0.13) +
    geom_line(data = d_line, aes(x = x, y = y), inherit.aes = FALSE,
              color = "#1B365D", linewidth = 0.65) +
    geom_point(aes(fill = inc_code), shape = 21, size = 2.8, color = "white", stroke = 0.5) +
    geom_text_repel(aes(label = inc_code), size = 2.45, fontface = "bold", color = "#222222",
                    box.padding = 0.45, point.padding = 0.28, force = 3.5,
                    min.segment.length = 0.15, segment.size = 0.25,
                    seed = 42, family = "Helvetica") +
    annotate("text", x = ann_x, y = ann_y, label = ann_txt,
             hjust = ann_h, vjust = ann_v, size = 2.35, color = "#222222",
             family = "Helvetica", lineheight = 1.15) +
    scale_fill_manual(values = pal_abbr, guide = "none") +
    scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0.11, 0.14))) +
    scale_x_continuous(labels = label_comma(), expand = expansion(mult = c(0.08, 0.08))) +
    labs(title = mr_specs$title_lbl[i], x = mr_specs$x_lbl[i],
         y = expression("Regression slope (" * beta * ")")) +
    theme_pub(8.0) +
    theme(panel.grid.major.y = element_line(color = "#F0F0F0", linewidth = 0.28))
})

fig3 <- wrap_plots(mr_plots, ncol = 3) +
  plot_annotation(tag_levels = "A") &
  theme(plot.tag = element_text(face = "bold", size = 11))

export_figure(fig3, "Figure_3_MetaRegressions", width_mm = 180, height_mm = 122)


# --- 4. Supplementary Figures S1-S4 ---

df_s1 <- res$df_ede_panel %>%
  filter(date >= 1960, date <= 2023) %>%
  mutate(income_level = factor(income_level, levels = inc_levels))

ps1_a <- ggplot(df_s1, aes(x = date, y = publications, color = income_level, fill = income_level)) +
  geom_area(alpha = 0.12, color = NA) +
  geom_line(linewidth = 0.75) +
  facet_wrap(~ income_level, scales = "free_y", ncol = 2) +
  scale_color_manual(values = pal_inc, guide = "none") +
  scale_fill_manual(values = pal_inc, guide = "none") +
  scale_y_continuous(labels = label_comma(), expand = expansion(mult = c(0, 0.08))) +
  scale_x_continuous(breaks = c(1960, 1980, 2000, 2020)) +
  labs(x = NULL, y = "Annual publications") +
  theme_pub(8.2) +
  theme(panel.spacing = unit(4, "mm"))

ps1_b <- ggplot(df_s1, aes(x = date, y = publications, color = income_level)) +
  geom_line(linewidth = 0.75) +
  scale_color_manual(values = pal_inc, name = "World Bank income group") +
  scale_y_log10(breaks = c(1, 10, 100, 1000, 10000), labels = label_comma()) +
  scale_x_continuous(breaks = c(1960, 1975, 1990, 2005, 2020)) +
  labs(x = "Year", y = expression("Annual publications (" * log[10] * ")")) +
  theme_pub(8.2)

ps1_c <- ggplot(filter(df_s1, !is.na(rate_per_million)),
                aes(x = date, y = rate_per_million, color = income_level)) +
  geom_line(linewidth = 0.75) +
  scale_color_manual(values = pal_inc, name = "World Bank income group") +
  scale_y_log10(breaks = c(0.001, 0.01, 0.1, 1, 10),
                labels = c("0.001", "0.01", "0.1", "1", "10")) +
  scale_x_continuous(breaks = c(1960, 1975, 1990, 2005, 2020)) +
  labs(x = "Year", y = expression("Publications per million (" * log[10] * ")")) +
  theme_pub(8.2)

fig_s1 <- ps1_a / (ps1_b | ps1_c) +
  plot_layout(heights = c(1.25, 1.0), guides = "collect") +
  plot_annotation(tag_levels = "A") &
  theme(legend.position = "bottom", plot.tag = element_text(face = "bold", size = 11))

export_figure(fig_s1, "Supplementary_Figure_S1_Publication_Trajectories", width_mm = 180, height_mm = 155)

# Supplementary Figure S2
ede_long <- res$df_ede_panel %>%
  select(income_level, date, all_of(names(short_ind))) %>%
  pivot_longer(cols = all_of(names(short_ind)), names_to = "indicator", values_to = "value") %>%
  filter(!is.na(value)) %>%
  mutate(
    income_level = factor(income_level, levels = inc_levels),
    ind_lbl      = factor(recode(indicator, !!!short_ind), levels = ind_order)
  )

fig_s2 <- ggplot(ede_long, aes(x = date, y = value, color = income_level)) +
  geom_line(linewidth = 0.65) +
  geom_point(size = 0.9, alpha = 0.85) +
  facet_wrap(~ ind_lbl, scales = "free", ncol = 3) +
  scale_color_manual(values = pal_inc, name = "World Bank income group") +
  scale_y_continuous(labels = label_comma()) +
  labs(x = "Year", y = "Aggregated indicator value") +
  theme_pub(7.8) +
  theme(
    legend.position = "bottom",
    panel.spacing   = unit(3.5, "mm"),
    strip.text      = element_text(size = 7.6, face = "bold")
  )

export_figure(fig_s2, "Supplementary_Figure_S2_EDE_Trajectories", width_mm = 180, height_mm = 135)

# Supplementary Figure S3
fig_s3 <- ggplot(filter(df_s1, !is.na(rate_per_million)),
                 aes(x = date, y = rate_per_million, color = income_level, fill = income_level)) +
  geom_area(alpha = 0.13, color = NA) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~ income_level, scales = "free_y", ncol = 2) +
  scale_color_manual(values = pal_inc, guide = "none") +
  scale_fill_manual(values = pal_inc, guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
  scale_x_continuous(breaks = c(1960, 1975, 1990, 2005, 2020)) +
  labs(x = "Publication year", y = "Annual publications per 1,000,000 inhabitants") +
  theme_pub(8.5) +
  theme(panel.spacing = unit(5, "mm"))

export_figure(fig_s3, "Supplementary_Figure_S3_Population_Rates", width_mm = 180, height_mm = 120)

# Supplementary Figure S4
s4_df <- bind_rows(
  transmute(res$sens_counts, income_level, indicator, spec = "Original\n(counts)",      val = beta_std_0,   fdr = p_fdr_0),
  transmute(res$sens_counts, income_level, indicator, spec = "Linear year\n(counts)",   val = beta_std_lin, fdr = p_fdr_lin_ols),
  transmute(res$sens_counts, income_level, indicator, spec = "Log + year\n(counts)",    val = beta_std_log, fdr = p_fdr_log_ols),
  transmute(res$sens_rates,  income_level, indicator, spec = "Pop. rate\n(bivariate)",  val = beta_std_0,   fdr = p_fdr_0),
  transmute(res$sens_rates,  income_level, indicator, spec = "Pop. rate +\nlinear year", val = beta_std_lin, fdr = p_fdr_lin_ols)
) %>%
  mutate(
    inc_code = factor(recode(income_level,
                             "High income" = "HIC", "Upper middle income" = "UMIC",
                             "Lower middle income" = "LMIC", "Low income" = "LIC"
    ), levels = inc_abbr_levels),
    ind_lbl   = factor(recode(indicator, !!!short_ind), levels = rev(ind_order)),
    spec      = factor(spec, levels = c("Original\n(counts)", "Linear year\n(counts)",
                                        "Log + year\n(counts)", "Pop. rate\n(bivariate)",
                                        "Pop. rate +\nlinear year")),
    val_clamp = pmax(-1, pmin(1, val)),
    lbl       = sprintf("%.2f%s", val, ifelse(!is.na(fdr) & fdr < 0.05, "*", "")),
    txt_col   = ifelse(abs(val_clamp) > 0.62, "white", "#111111")
  )

fig_s4 <- ggplot(s4_df, aes(x = spec, y = ind_lbl, fill = val_clamp)) +
  geom_tile(color = "white", linewidth = 0.65) +
  geom_text(aes(label = lbl, color = txt_col), size = 2.15, fontface = "bold", family = "Helvetica") +
  facet_wrap(~ inc_code, nrow = 1) +
  scale_color_identity() +
  scale_fill_gradient2(
    low = "#2166AC", mid = "#F7F7F7", high = "#B2182B",
    midpoint = 0, limits = c(-1, 1),
    name = expression(beta[std] ~ "(clamped to [-1, 1] for colour)")
  ) +
  labs(x = NULL, y = NULL,
       caption = "Asterisks (*) denote Benjamini-Hochberg FDR-adjusted p < 0.05 within each 36-model family.") +
  theme_pub(7.8) +
  theme(
    axis.line          = element_blank(),
    axis.ticks         = element_blank(),
    panel.grid.major.y = element_blank(),
    axis.text.x        = element_text(angle = 38, hjust = 1, vjust = 1, size = 6.8),
    axis.text.y        = element_text(size = 7.4),
    strip.text         = element_text(size = 8.5, face = "bold", hjust = 0.5),
    legend.position    = "bottom",
    legend.key.height  = unit(2.8, "mm"),
    legend.key.width   = unit(14, "mm"),
    plot.caption       = element_text(size = 7.0, color = "#444444", hjust = 0),
    panel.spacing      = unit(3, "mm")
  )

export_figure(fig_s4, "Supplementary_Figure_S4_Sensitivity_Heatmap", width_mm = 190, height_mm = 108)
message("03_figures.R completed.")
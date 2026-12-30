# ══════════════════════════════════════════════════════════════════════════════
#  FIGURAS – séries temporais com IC de 95% entre rodadas Monte Carlo
# ══════════════════════════════════════════════════════════════════════════════

library(ggplot2)
library(dplyr)
library(scales)
library(cowplot)
library(grid)
library(zoo)

out_dir <- "figuras"
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

policy_cols <- c(
    "BAU"                      = "#4D4D4D",
    "Enforcement"              = "#D55E00",
    "Public Laboratory"        = "#0072B2",
    "Moratorium"               = "#4DAF4A",
    "Public Lab + Enforcement" = "#E69F00",
    "Public Lab + Moratorium"  = "#CC79A7"
)

policy_lty <- c(
    "BAU"                      = "solid",
    "Enforcement"              = "solid",
    "Public Laboratory"        = "solid",
    "Moratorium"               = "solid",
    "Public Lab + Enforcement" = "dashed",
    "Public Lab + Moratorium"  = "dashed"
)

base_t       <- 2
t_start_plot <- 50

theme_paper <- function(axis_title_size = 7.5) {
    theme_classic(base_size = 9) +
        theme(
            axis.title         = element_text(size = axis_title_size, color = "black"),
            axis.title.x       = element_text(size = axis_title_size, color = "black", margin = margin(t = 3)),
            axis.title.y       = element_text(size = axis_title_size, color = "black", margin = margin(r = 3)),
            axis.text          = element_text(size = 7, color = "black"),
            axis.line          = element_line(color = "black", linewidth = 0.35),
            axis.ticks         = element_line(color = "black", linewidth = 0.35),
            axis.ticks.length  = unit(0.12, "cm"),
            panel.border       = element_blank(),
            panel.grid.major.y = element_line(color = "grey90", linewidth = 0.28),
            panel.grid.minor   = element_blank(),
            panel.grid.major.x = element_blank(),
            legend.position    = "none",
            plot.margin        = margin(6, 8, 4, 6)
        )
}

scale_col  <- scale_color_manual(values = policy_cols)
scale_fill <- scale_fill_manual(values = policy_cols)
scale_lty  <- scale_linetype_manual(values = policy_lty)

save_fig <- function(p, name, width = 8.5, height = 6.2) {
    ggsave(file.path(out_dir, paste0(name, ".pdf")),
           plot = p, width = width / 2.54, height = height / 2.54,
           units = "in", device = "pdf")
    message("  Saved: ", name, ".pdf")
}

# ── Funções do IC ─────────────────────────────────────────────────────────────
# Um valor por cenário x rodada x período
run_means <- function(df, var) {
    df %>%
        filter(simulation %in% names(policy_cols)) %>%
        group_by(across(any_of(c("simulation", "mc", "time")))) %>%
        summarise(y = mean({{ var }}, na.rm = TRUE), .groups = "drop")
}

# Média e IC de 95% entre rodadas (t de Student)
# log_scale = TRUE: IC pelo método delta no log, sempre positivo
summarise_ci <- function(df, log_scale = FALSE) {
    out <- df %>%
        filter(time >= t_start_plot, is.finite(y)) %>%
        group_by(simulation, time) %>%
        summarise(mean = mean(y), se = sd(y) / sqrt(n()), n = n(), .groups = "drop") %>%
        mutate(
            half = ifelse(n > 1, qt(0.975, pmax(n - 1, 1)) * se, NA_real_),
            lo   = if (log_scale) mean * exp(-half / mean) else mean - half,
            hi   = if (log_scale) mean * exp( half / mean) else mean + half,
            simulation = factor(simulation, levels = names(policy_cols))
        )
    if (all(out$n == 1)) {
        warning("Só há uma observação por cenário e período: sem IC nesta figura.")
    }
    out
}

plot_ci <- function(df, ylab) {
    ggplot(df, aes(time, mean, color = simulation)) +
        geom_ribbon(aes(ymin = lo, ymax = hi, fill = simulation),
                    alpha = 0.15, color = NA, na.rm = TRUE) +
        geom_line(aes(linetype = simulation), linewidth = 0.55) +
        scale_col + scale_fill + scale_lty +
        scale_x_continuous(expand = c(0.01, 0)) +
        labs(x = "Time", y = ylab) +
        theme_paper()
}

# Índice com base = 100 no período base_t, dentro de cada rodada
to_index <- function(df) {
    df %>%
        group_by(simulation, mc) %>%
        mutate(base = y[time == base_t][1]) %>%
        ungroup() %>%
        filter(!is.na(base), base > 0) %>%
        mutate(y = 100 * y / base)
}

# ── 1. Forests ────────────────────────────────────────────────────────────────
message("1/9 Forests ...")
p_forests <- run_means(all_data_t, forests) %>%
    to_index() %>%
    summarise_ci() %>%
    plot_ci(paste0("Forests (index, base=100 at t=", base_t, ")"))
save_fig(p_forests, "forests")

# ── 2. Real wages ─────────────────────────────────────────────────────────────
message("2/9 Real wages ...")
p_realwage <- run_means(all_data_t, wage / food_price) %>%
    summarise_ci() %>%
    plot_ci("Real wages (wage / food price)")
save_fig(p_realwage, "wages")

# ── 3. GDP ────────────────────────────────────────────────────────────────────
message("3/9 GDP ...")
p_gdp <- run_means(all_data_t, supply) %>%
    summarise_ci() %>%
    plot_ci("GDP (supply)")
save_fig(p_gdp, "gdp")

# ── 4. Food price ─────────────────────────────────────────────────────────────
message("4/9 Food price ...")
p_foodprice <- run_means(all_data_t, food_price) %>%
    to_index() %>%
    summarise_ci(log_scale = TRUE) %>%
    plot_ci("Food price (log index, base=100)") +
    scale_y_log10(labels = scales::comma)
save_fig(p_foodprice, "foodprice")

# ── 5. Gini ───────────────────────────────────────────────────────────────────
message("5/9 Gini ...")
p_gini <- run_means(gini_agg, gini_mc) %>%
    summarise_ci() %>%
    plot_ci("Gini coefficient (wealth)")
save_fig(p_gini, "gini")

# ── 6. Theta ──────────────────────────────────────────────────────────────────
message("6/9 Theta ...")
p_theta <- run_means(theta_agg, theta_mc) %>%
    summarise_ci() %>%
    plot_ci(expression("Mean productivity" ~ (theta)))
save_fig(p_theta, "theta")

# ── 7. Theta distribution ─────────────────────────────────────────────────────
message("7/9 Theta SD ...")
p_theta_sd <- run_means(tsd_agg, sd_mc) %>%
    summarise_ci() %>%
    plot_ci(expression("SD of " ~ theta))
save_fig(p_theta_sd, "theta_sd")

# ── 8. Land intensity ─────────────────────────────────────────────────────────
message("8/9 Land intensity ...")
p_landint <- run_means(landint_agg, li_mc) %>%
    summarise_ci() %>%
    plot_ci("Land use intensity (output / active farms)")
save_fig(p_landint, "landint")

# ── 9. HHI ────────────────────────────────────────────────────────────────────
message("9/9 HHI ...")
p_hhi <- run_means(all_data_market_conc, mean_herf) %>%
    summarise_ci() %>%
    plot_ci("Market concentration (HHI)")
save_fig(p_hhi, "hhi")

# ── Legenda ───────────────────────────────────────────────────────────────────
message("Legenda ...")
p_leg_src <- ggplot(
    data.frame(x = c(1, 2), y = 1,
               simulation = factor(rep(names(policy_cols), each = 2),
                                   levels = names(policy_cols))),
    aes(x, y, color = simulation, linetype = simulation)
) +
    geom_line(linewidth = 1.1) +
    scale_col + scale_lty +
    theme_classic(base_size = 9) +
    theme(
        legend.position   = "bottom",
        legend.direction  = "horizontal",
        legend.title      = element_blank(),
        legend.text       = element_text(size = 7),
        legend.key        = element_blank(),
        legend.key.width  = unit(0.8, "cm"),
        legend.key.height = unit(0.35, "cm")
    ) +
    guides(color = guide_legend(nrow = 2), linetype = guide_legend(nrow = 2))

# ggplot2 >= 3.5 mudou o nome do componente da legenda
legend_grob <- if (packageVersion("ggplot2") >= "3.5.0") {
    get_plot_component(p_leg_src, "guide-box-bottom")
} else {
    get_legend(p_leg_src)
}
ggsave(file.path(out_dir, "legend.pdf"), plot = ggdraw(legend_grob),
       width = 16 / 2.54, height = 1.4 / 2.54, units = "in", device = "pdf")
message("  Saved: legend.pdf")

# ── Rank correlation (Spearman) ───────────────────────────────────────────────
message("Rank correlation theta ...")
p_spearman_theta_all <- run_means(theta_persist_agg, spearman_theta) %>%
    group_by(across(any_of(c("simulation", "mc")))) %>%
    arrange(time, .by_group = TRUE) %>%
    mutate(y = rollmean(y, k = 20, fill = NA, align = "center")) %>%  # MM por rodada
    ungroup() %>%
    summarise_ci() %>%
    plot_ci(expression("Rank correlation" ~ theta ~ "(Spearman, 20-period MA)"))
save_fig(p_spearman_theta_all, "rank_correlation_theta_all")

# ── Figura combinada ──────────────────────────────────────────────────────────
message("Montando figura combinada ...")
plots_grid <- plot_grid(
    p_forests, p_realwage, p_gdp,
    p_foodprice, p_gini, p_theta,
    p_theta_sd, p_landint, p_hhi,
    ncol = 3, nrow = 3, align = "hv", axis = "tblr"
)

combined <- plot_grid(plots_grid, legend_grob, ncol = 1, rel_heights = c(1, 0.06))

ggsave(file.path(out_dir, "figuras_combined.pdf"), plot = combined,
       width = 18 / 2.54, height = 22 / 2.54, units = "in", device = "pdf")

message("══ Pronto!")
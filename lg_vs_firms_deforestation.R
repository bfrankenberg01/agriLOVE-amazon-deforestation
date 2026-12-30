library(ggplot2)
library(dplyr)
library(tidyr)
library(stringr)
library(ggrepel)

# ── Cores ─────────────────────────────────────────────────────────────────────
policy_cols <- c(
    "BAU"                      = "#4D4D4D",
    "Enforcement"              = "#D55E00",
    "Public Laboratory"        = "#0072B2",
    "Moratorium"               = "#4DAF4A",
    "Public Lab + Enforcement" = "#E69F00",
    "Public Lab + Moratorium"  = "#CC79A7"
)


out_dir <- "figuras"
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

# ── Tema ──────────────────────────────────────────────────────────────────────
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
            plot.margin        = margin(6, 8, 4, 6)
            # sem legend.position aqui
        )
}

# ── Save ──────────────────────────────────────────────────────────────────────
save_fig <- function(p, name, width = 8.5, height = 6.2) {
    ggsave(file.path(out_dir, paste0(name, ".pdf")),
           plot = p, width = width / 2.54, height = height / 2.54,
           units = "in", device = "pdf")
    message("  Saved: ", name, ".pdf")
}

# ── Dodge compartilhado ───────────────────────────────────────────────────────
dodge <- position_dodge(width = 0.7)

# ══════════════════════════════════════════════════════════════════════════════
# 1. Absoluto
# ══════════════════════════════════════════════════════════════════════════════
deforest_df <- all_data_t %>%
    filter(simulation %in% names(policy_cols)) %>%
    group_by(simulation, mc) %>%
    summarise(
        Firms           = sum(forest_gone_firms, na.rm = TRUE),
        `Land Grabbing` = sum(forest_gone_lg,    na.rm = TRUE),
        .groups = "drop"
    ) %>%
    pivot_longer(c(Firms, `Land Grabbing`), names_to = "Agent", values_to = "cells") %>%
    group_by(simulation, Agent) %>%
    summarise(
        mean_cells = mean(cells, na.rm = TRUE),
        se_cells   = sd(cells,   na.rm = TRUE) / sqrt(n()),
        .groups = "drop"
    ) %>%
    mutate(simulation = factor(simulation, levels = names(policy_cols)),
           Agent      = factor(Agent, levels = c("Firms", "Land Grabbing")))

p_deforest_agent <- ggplot(deforest_df,
                           aes(x = simulation, y = mean_cells,
                               fill = simulation, alpha = Agent,
                               group = Agent)) +
    geom_col(position = dodge, width = 0.6) +
    geom_errorbar(aes(ymin = mean_cells - 1.96 * se_cells,
                      ymax = mean_cells + 1.96 * se_cells),
                  position = dodge,
                  width = 0.2, linewidth = 0.35, alpha = 1) +
    scale_fill_manual(values = policy_cols, guide = "none") +
    scale_alpha_manual(
        values = c("Firms" = 1, "Land Grabbing" = 0.35),
        guide  = guide_legend(override.aes = list(fill = "grey40"), title = NULL)
    ) +
    labs(x = NULL, y = "Total forest cells cleared\n(mean over MC runs)") +
    theme_paper(axis_title_size = 11) +
    theme(
        axis.text.x     = element_text(size = 10, angle = 25, hjust = 1),
        legend.position = "bottom",
        legend.text     = element_text(size = 10),
        plot.margin     = margin(10, 20, 10, 20)
    )

save_fig(p_deforest_agent, "deforestation_by_agent", width = 18, height = 12)

# ══════════════════════════════════════════════════════════════════════════════
# 2. Proporção
# ══════════════════════════════════════════════════════════════════════════════
deforest_share_df <- all_data_t %>%
    filter(simulation %in% names(policy_cols)) %>%
    group_by(simulation, mc) %>%
    summarise(
        Firms           = sum(forest_gone_firms, na.rm = TRUE),
        `Land Grabbing` = sum(forest_gone_lg,    na.rm = TRUE),
        .groups = "drop"
    ) %>%
    mutate(total = Firms + `Land Grabbing`) %>%
    filter(total > 0) %>%
    mutate(
        Firms           = Firms           / total,
        `Land Grabbing` = `Land Grabbing` / total
    ) %>%
    pivot_longer(c(Firms, `Land Grabbing`), names_to = "Agent", values_to = "share") %>%
    group_by(simulation, Agent) %>%
    summarise(
        mean_share = mean(share, na.rm = TRUE),
        se_share   = sd(share,   na.rm = TRUE) / sqrt(n()),
        .groups = "drop"
    ) %>%
    mutate(simulation = factor(simulation, levels = names(policy_cols)),
           Agent      = factor(Agent, levels = c("Firms", "Land Grabbing")))

p_deforest_share <- ggplot(deforest_share_df,
                           aes(x = simulation, y = mean_share,
                               fill = simulation, alpha = Agent,
                               group = Agent)) +
    geom_col(position = dodge, width = 0.6) +
    geom_errorbar(aes(ymin = pmax(mean_share - 1.96 * se_share, 0),
                      ymax = pmin(mean_share + 1.96 * se_share, 1)),
                  position = dodge,
                  width = 0.2, linewidth = 0.35, alpha = 1) +
    scale_fill_manual(values = policy_cols, guide = "none") +
    scale_alpha_manual(
        values = c("Firms" = 1, "Land Grabbing" = 0.35),
        guide  = guide_legend(override.aes = list(fill = "grey40"), title = NULL)
    ) +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                       limits = c(0, 1), expand = c(0, 0)) +
    labs(x = NULL, y = "Share of total deforestation\n(mean over MC runs)") +
    theme_paper(axis_title_size = 11) +
    theme(
        axis.text.x     = element_text(size = 10, angle = 25, hjust = 1),
        legend.position = "bottom",
        legend.text     = element_text(size = 10),
        plot.margin     = margin(10, 20, 10, 20)
    )

save_fig(p_deforest_share, "deforestation_share_by_agent", width = 18, height = 12)

# ══════════════════════════════════════════════════════════════════════════════
# 1. Stacked bar 100%
# ══════════════════════════════════════════════════════════════════════════════
p_stack <- ggplot(deforest_stack_df,
                  aes(x = simulation, y = mean_share, fill = simulation, alpha = Agent)) +
    geom_col(width = 0.5, position = "stack") +
    scale_fill_manual(values = policy_cols, guide = "none") +
    scale_alpha_manual(
        values = c("Firms" = 1, "Land Grabbing" = 0.35),
        guide  = guide_legend(override.aes = list(fill = "grey40"), title = NULL)
    ) +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                       limits = c(0, 1), expand = c(0, 0)) +
    scale_x_discrete(labels = NULL) +
    labs(x = NULL, y = "Share of total deforestation") +
    theme_paper(axis_title_size = 7.5) +
    theme(
        axis.ticks.x    = element_blank(),
        legend.position = "bottom",
        legend.text     = element_text(size = 7.5),
        legend.key.size = unit(0.35, "cm"),
        plot.margin     = margin(6, 8, 4, 6)
    )

save_fig(p_stack, "deforestation_stack", width = 8.5, height = 7)

p_dot <- ggplot(deforest_df,
                aes(x = mean_cells, y = forcats::fct_rev(simulation),
                    colour = simulation, shape = Agent)) +
    geom_errorbarh(aes(xmin = mean_cells - 1.96 * se_cells,
                       xmax = mean_cells + 1.96 * se_cells),
                   height = 0, linewidth = 0.6) +
    geom_point(size = 2.2, fill = "white", stroke = 0.8) +
    scale_colour_manual(values = policy_cols, guide = "none") +
    scale_shape_manual(values = c("Firms" = 16, "Land Grabbing" = 21), name = NULL,
                       guide = guide_legend(override.aes = list(colour = "grey30"))) +
    scale_y_discrete(labels = NULL) +
    labs(x = "Gross forest cells cleared (mean over MC runs)", y = NULL) +
    theme_paper() +
    theme(
        axis.ticks.y      = element_blank(),
        legend.position   = "bottom",
        legend.margin     = margin(0, 0, 0, 0),
        legend.box.margin = margin(-6, 0, 0, 0)
    )

save_fig(p_dot, "deforestation_dot", width = 8.5, height = 6.2)

bind_rows(lapply(which(meta$base == "data" & meta$simulation %in% c("BAU", "Enforcement")), function(i) {
    as.data.frame(read_any(meta$path[i])) %>%
        filter(agri == 1, time %in% c(100, 200, 300, 400, 500)) %>%
        group_by(mc, time) %>%
        summarise(firms = n_distinct(producer), .groups = "drop") %>%
        group_by(time) %>%
        summarise(firms = mean(firms)) %>%
        mutate(simulation = meta$simulation[i])
}))
library(dplyr)
library(ggplot2)
library(DescTools)
library(tidyr)
library(scales)

# =========================
# CONFIG
# =========================
base_t <- 2
t_start_plot <- 50

policy_cols <- c(
    "BAU"                  = "#2b2b2b",  # preto/cinza escuro
    "Enforcement"          = "#d62728",  # vermelho
    "LabPub"               = "#0047AB",  # azul cobalto
    "Moratorium"           = "#009B3A",  # verde bandeira
    "LabPub + Enforcement" = "#C71585",  # roxo/carmim
    "LabPub + Moratorium"  = "#00E5E5"   # ciano
)


# =========================
# 0) CHECAGEM DE DUPLICAÇÃO
# =========================
check_dups <- all_data_p %>%
    filter(simulation %in% names(policy_cols)) %>%
    group_by(simulation, mc, time, producer) %>%
    summarise(n = n(), .groups = "drop") %>%
    filter(n > 1)

cat("Número de observações duplicadas por (simulation, mc, time, producer):", nrow(check_dups), "\n")

# =========================
# 1) BASE LIMPA
# =========================
df <- all_data_p %>%
    filter(simulation %in% names(policy_cols)) %>%
    mutate(
        simulation = factor(simulation, levels = names(policy_cols)),
        p_wealth = as.numeric(p_wealth)
    )

# =========================
# 2) DIAGNÓSTICO POR MC
# =========================
diag_mc <- df %>%
    group_by(simulation, mc, time) %>%
    summarise(
        n_firms        = n_distinct(producer),
        n_obs          = n(),
        n_na           = sum(is.na(p_wealth)),
        n_nonfinite    = sum(!is.finite(p_wealth)),
        n_zero         = sum(p_wealth == 0, na.rm = TRUE),
        n_negative     = sum(p_wealth < 0, na.rm = TRUE),
        share_zero     = mean(p_wealth == 0, na.rm = TRUE),
        share_negative = mean(p_wealth < 0, na.rm = TRUE),
        
        min_w          = suppressWarnings(min(p_wealth[is.finite(p_wealth)], na.rm = TRUE)),
        p1_w           = suppressWarnings(quantile(p_wealth[is.finite(p_wealth)], 0.01, na.rm = TRUE)),
        p10_w          = suppressWarnings(quantile(p_wealth[is.finite(p_wealth)], 0.10, na.rm = TRUE)),
        median_w       = suppressWarnings(median(p_wealth[is.finite(p_wealth)], na.rm = TRUE)),
        mean_w         = suppressWarnings(mean(p_wealth[is.finite(p_wealth)], na.rm = TRUE)),
        p90_w          = suppressWarnings(quantile(p_wealth[is.finite(p_wealth)], 0.90, na.rm = TRUE)),
        p99_w          = suppressWarnings(quantile(p_wealth[is.finite(p_wealth)], 0.99, na.rm = TRUE)),
        max_w          = suppressWarnings(max(p_wealth[is.finite(p_wealth)], na.rm = TRUE)),
        
        gini_all       = if(sum(is.finite(p_wealth)) >= 2)
            DescTools::Gini(p_wealth[is.finite(p_wealth)], na.rm = TRUE)
        else NA_real_,
        
        gini_nonneg    = if(sum(is.finite(p_wealth) & p_wealth >= 0) >= 2)
            DescTools::Gini(p_wealth[is.finite(p_wealth) & p_wealth >= 0], na.rm = TRUE)
        else NA_real_,
        
        gini_positive  = if(sum(is.finite(p_wealth) & p_wealth > 0) >= 2)
            DescTools::Gini(p_wealth[is.finite(p_wealth) & p_wealth > 0], na.rm = TRUE)
        else NA_real_,
        
        .groups = "drop"
    )

# =========================
# 3) MÉDIA ENTRE MCs
# =========================
diag_t <- diag_mc %>%
    group_by(simulation, time) %>%
    summarise(
        n_firms        = mean(n_firms, na.rm = TRUE),
        n_obs          = mean(n_obs, na.rm = TRUE),
        n_na           = mean(n_na, na.rm = TRUE),
        n_nonfinite    = mean(n_nonfinite, na.rm = TRUE),
        n_zero         = mean(n_zero, na.rm = TRUE),
        n_negative     = mean(n_negative, na.rm = TRUE),
        share_zero     = mean(share_zero, na.rm = TRUE),
        share_negative = mean(share_negative, na.rm = TRUE),
        
        min_w          = mean(min_w, na.rm = TRUE),
        p1_w           = mean(p1_w, na.rm = TRUE),
        p10_w          = mean(p10_w, na.rm = TRUE),
        median_w       = mean(median_w, na.rm = TRUE),
        mean_w         = mean(mean_w, na.rm = TRUE),
        p90_w          = mean(p90_w, na.rm = TRUE),
        p99_w          = mean(p99_w, na.rm = TRUE),
        max_w          = mean(max_w, na.rm = TRUE),
        
        gini_all       = mean(gini_all, na.rm = TRUE),
        gini_nonneg    = mean(gini_nonneg, na.rm = TRUE),
        gini_positive  = mean(gini_positive, na.rm = TRUE),
        
        .groups = "drop"
    ) %>%
    filter(time >= t_start_plot)

# =========================
# 4) PLOT 1 — GINI: all vs nonneg vs positive
# =========================
gini_long <- diag_t %>%
    select(simulation, time, gini_all, gini_nonneg, gini_positive) %>%
    pivot_longer(
        cols = c(gini_all, gini_nonneg, gini_positive),
        names_to = "measure",
        values_to = "value"
    ) %>%
    mutate(
        measure = recode(
            measure,
            gini_all = "Gini (all wealth)",
            gini_nonneg = "Gini (wealth >= 0)",
            gini_positive = "Gini (wealth > 0)"
        )
    )

p_gini_compare <- ggplot(gini_long, aes(x = time, y = value, color = simulation)) +
    geom_line(linewidth = 1.1) +
    facet_wrap(~ measure, ncol = 1, scales = "free_y") +
    scale_color_manual(values = policy_cols) +
    labs(x = "time", y = NULL, color = NULL) +
    theme_minimal(base_size = 13) +
    theme(legend.position = "top")

print(p_gini_compare)

# =========================
# 5) PLOT 2 — SHARE DE NEGATIVOS E ZEROS
# =========================
share_long <- diag_t %>%
    select(simulation, time, share_negative, share_zero) %>%
    pivot_longer(
        cols = c(share_negative, share_zero),
        names_to = "measure",
        values_to = "value"
    ) %>%
    mutate(
        measure = recode(
            measure,
            share_negative = "Share negative wealth",
            share_zero = "Share zero wealth"
        )
    )

p_shares <- ggplot(share_long, aes(x = time, y = value, color = simulation)) +
    geom_line(linewidth = 1.1) +
    facet_wrap(~ measure, ncol = 1, scales = "free_y") +
    scale_color_manual(values = policy_cols) +
    scale_y_continuous(labels = percent_format(accuracy = 1)) +
    labs(x = "time", y = NULL, color = NULL) +
    theme_minimal(base_size = 13) +
    theme(legend.position = "top")

print(p_shares)

# =========================
# 6) PLOT 3 — TAMANHO DA POPULAÇÃO
# =========================
p_nfirms <- ggplot(diag_t, aes(x = time, y = n_firms, color = simulation)) +
    geom_line(linewidth = 1.2) +
    scale_color_manual(values = policy_cols) +
    labs(x = "time", y = "Average number of firms", color = NULL) +
    theme_minimal(base_size = 13) +
    theme(legend.position = "top")

print(p_nfirms)

# =========================
# 7) PLOT 4 — MEDIANA, P10 E P90
# =========================
dist_long <- diag_t %>%
    select(simulation, time, p10_w, median_w, p90_w) %>%
    pivot_longer(
        cols = c(p10_w, median_w, p90_w),
        names_to = "measure",
        values_to = "value"
    ) %>%
    mutate(
        measure = recode(
            measure,
            p10_w = "P10 wealth",
            median_w = "Median wealth",
            p90_w = "P90 wealth"
        )
    )

p_dist <- ggplot(dist_long, aes(x = time, y = value, color = simulation)) +
    geom_line(linewidth = 1.1) +
    facet_wrap(~ measure, ncol = 1, scales = "free_y") +
    scale_color_manual(values = policy_cols) +
    labs(x = "time", y = NULL, color = NULL) +
    theme_minimal(base_size = 13) +
    theme(legend.position = "top")

print(p_dist)

# =========================
# 8) PLOT 5 — RAZÃO P90/P10
# =========================
diag_t_ratio <- diag_t %>%
    mutate(
        p90_p10_ratio = ifelse(is.finite(p10_w) & p10_w != 0, p90_w / p10_w, NA_real_)
    )

p_ratio <- ggplot(diag_t_ratio, aes(x = time, y = p90_p10_ratio, color = simulation)) +
    geom_line(linewidth = 1.2) +
    scale_color_manual(values = policy_cols) +
    labs(x = "time", y = "P90 / P10 wealth", color = NULL) +
    theme_minimal(base_size = 13) +
    theme(legend.position = "top")

print(p_ratio)

# =========================
# 9) TABELA RESUMO PARA INSPEÇÃO
# =========================
diag_summary <- diag_t %>%
    group_by(simulation) %>%
    summarise(
        avg_gini_all      = mean(gini_all, na.rm = TRUE),
        avg_gini_nonneg   = mean(gini_nonneg, na.rm = TRUE),
        avg_gini_positive = mean(gini_positive, na.rm = TRUE),
        avg_share_neg     = mean(share_negative, na.rm = TRUE),
        avg_share_zero    = mean(share_zero, na.rm = TRUE),
        avg_n_firms       = mean(n_firms, na.rm = TRUE),
        avg_median_w      = mean(median_w, na.rm = TRUE),
        avg_p90_w         = mean(p90_w, na.rm = TRUE),
        .groups = "drop"
    )

print(diag_summary)
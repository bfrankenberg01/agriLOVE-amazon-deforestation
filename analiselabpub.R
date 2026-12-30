# ══════════════════════════════════════════════════════════════════════════════
#  FIGURAS – usa agregados pré-computados no carregamento
# ══════════════════════════════════════════════════════════════════════════════

library(ggplot2)
library(scales)
library(cowplot)
library(grid)
library(zoo)

out_dir <- "figuras_2"
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

policy_cols <- c(
    "Public Laboratory" = "#0072B2",
    "No degradation"    = "#A30000"
)

policy_lty <- c(
    "BAU"                          = "solid",
    "Enforcement"                  = "solid",
    "Public Laboratory"            = "solid",
    "Moratorium"                   = "solid",
    "Public Lab + Enforcement"     = "dashed",
    "Public Lab + Moratorium"      = "dashed",
    "No degradation"               = "solid",
    "Public Laboratory no degradation" = "solid"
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
line_aes   <- function(lw = 0.55) geom_line(aes(linetype = simulation), linewidth = lw)
ribbon_aes <- function(alpha = 0.10) {
    geom_ribbon(aes(ymin = mean - 1.96 * se, ymax = mean + 1.96 * se,
                    fill = simulation), alpha = alpha, color = NA)
}

save_fig <- function(p, name, width = 8.5, height = 6.2) {
    ggsave(file.path(out_dir, paste0(name, ".pdf")),
           plot = p, width = width / 2.54, height = height / 2.54,
           units = "in", device = "pdf")
    message("  Saved: ", name, ".pdf")
}

# helper: agrega mean + se sobre mcs
agg_ci <- function(df, var) {
    df %>%
        group_by(simulation, time) %>%
        summarise(
            mean = mean(.data[[var]], na.rm = TRUE),
            se   = sd(.data[[var]],   na.rm = TRUE) / sqrt(sum(!is.na(.data[[var]]))),
            .groups = "drop"
        ) %>%
        filter(time >= t_start_plot)
}

# ── 1. Forests ────────────────────────────────────────────────────────────────
message("1/9 Forests ...")
forest_df <- all_data_t %>%
    filter(simulation %in% names(policy_cols)) %>%
    group_by(simulation, mc, time) %>%
    summarise(forests = mean(forests, na.rm = TRUE), .groups = "drop") %>%
    group_by(simulation, mc) %>%
    mutate(base = forests[time == base_t][1]) %>%
    ungroup() %>%
    filter(!is.na(base), base > 0) %>%
    mutate(forest_index = 100 * forests / base) %>%
    agg_ci("forest_index")

p_forests <- ggplot(forest_df, aes(time, mean, color = simulation)) +
    ribbon_aes() +
    line_aes() + scale_col + scale_fill + scale_lty +
    scale_x_continuous(expand = c(0.01, 0)) +
    labs(x = "Time", y = paste0("Forests (index, base=100 at t=", base_t, ")")) +
    theme_paper()
save_fig(p_forests, "forests"); rm(forest_df); gc()

# ── 2. Real wages ─────────────────────────────────────────────────────────────
message("2/9 Real wages ...")
rw_df <- all_data_t %>%
    filter(simulation %in% names(policy_cols)) %>%
    group_by(simulation, mc, time) %>%
    summarise(rw_mc = mean(wage / food_price, na.rm = TRUE), .groups = "drop") %>%
    filter(is.finite(rw_mc)) %>%
    agg_ci("rw_mc")

p_realwage <- ggplot(rw_df, aes(time, mean, color = simulation)) +
    ribbon_aes() +
    line_aes() + scale_col + scale_fill + scale_lty +
    scale_x_continuous(expand = c(0.01, 0)) +
    labs(x = "Time", y = "Real wages (wage / food price)") +
    theme_paper()
save_fig(p_realwage, "wages"); rm(rw_df); gc()

# ── 3. GDP ────────────────────────────────────────────────────────────────────
message("3/9 GDP ...")
gdp_df <- all_data_t %>%
    filter(simulation %in% names(policy_cols)) %>%
    group_by(simulation, mc, time) %>%
    summarise(gdp_mc = mean(supply, na.rm = TRUE), .groups = "drop") %>%
    agg_ci("gdp_mc")

p_gdp <- ggplot(gdp_df, aes(time, mean, color = simulation)) +
    ribbon_aes() +
    line_aes() + scale_col + scale_fill + scale_lty +
    scale_x_continuous(expand = c(0.01, 0)) +
    labs(x = "Time", y = "GDP (supply)") +
    theme_paper()
save_fig(p_gdp, "gdp"); rm(gdp_df); gc()

# ── 4. Food price ─────────────────────────────────────────────────────────────
message("4/9 Food price ...")
fp_df <- all_data_t %>%
    filter(simulation %in% names(policy_cols)) %>%
    group_by(simulation, mc, time) %>%
    summarise(fp_mc = mean(food_price, na.rm = TRUE), .groups = "drop") %>%
    group_by(simulation, mc) %>%
    mutate(base = fp_mc[time == base_t][1]) %>%
    ungroup() %>%
    filter(!is.na(base), base > 0) %>%
    mutate(fp_index = 100 * fp_mc / base) %>%
    agg_ci("fp_index")

p_foodprice <- ggplot(fp_df, aes(time, mean, color = simulation)) +
    ribbon_aes() +
    line_aes() + scale_col + scale_fill + scale_lty +
    scale_x_continuous(expand = c(0.01, 0)) +
    scale_y_log10(labels = scales::comma) +
    labs(x = "Time", y = "Food price (log index, base=100)") +
    theme_paper()
save_fig(p_foodprice, "foodprice"); rm(fp_df); gc()

# ── 5. Gini ───────────────────────────────────────────────────────────────────
message("5/9 Gini ...")
gini_df <- gini_agg %>%
    filter(simulation %in% names(policy_cols)) %>%
    agg_ci("gini_mc")

p_gini <- ggplot(gini_df, aes(time, mean, color = simulation)) +
    ribbon_aes() +
    line_aes() + scale_col + scale_fill + scale_lty +
    scale_x_continuous(expand = c(0.01, 0)) +
    labs(x = "Time", y = "Gini coefficient (wealth)") +
    theme_paper()
save_fig(p_gini, "gini"); rm(gini_df); gc()

# ── 6. Theta ──────────────────────────────────────────────────────────────────
message("6/9 Theta ...")
theta_df <- theta_agg %>%
    filter(simulation %in% names(policy_cols)) %>%
    agg_ci("theta_mc")

p_theta <- ggplot(theta_df, aes(time, mean, color = simulation)) +
    ribbon_aes() +
    line_aes() + scale_col + scale_fill + scale_lty +
    scale_x_continuous(expand = c(0.01, 0)) +
    labs(x = "Time", y = expression("Mean productivity " ~ (theta))) +
    theme_paper()
save_fig(p_theta, "theta"); rm(theta_df); gc()

# ── 7. SD de theta ────────────────────────────────────────────────────────────
message("7/9 SD of theta ...")
theta_sd_df <- tsd_agg %>%
    filter(simulation %in% names(policy_cols)) %>%
    agg_ci("sd_mc")

p_theta_sd <- ggplot(theta_sd_df, aes(time, mean, color = simulation)) +
    ribbon_aes() +
    line_aes() + scale_col + scale_fill + scale_lty +
    scale_x_continuous(expand = c(0.01, 0)) +
    labs(x = "Time", y = expression("SD of " ~ theta)) +
    theme_paper()
save_fig(p_theta_sd, "theta_sd"); rm(theta_sd_df); gc()

# ── 8. Land intensity ─────────────────────────────────────────────────────────
message("8/9 Land intensity ...")
landint_df <- landint_agg %>%
    filter(simulation %in% names(policy_cols)) %>%
    agg_ci("li_mc")

p_landint <- ggplot(landint_df, aes(time, mean, color = simulation)) +
    ribbon_aes() +
    line_aes() + scale_col + scale_fill + scale_lty +
    scale_x_continuous(expand = c(0.01, 0)) +
    labs(x = "Time", y = "Land use intensity (output / active farms)") +
    theme_paper()
save_fig(p_landint, "landint"); rm(landint_df); gc()

# ── 9. HHI ───────────────────────────────────────────────────────────────────
message("9/9 HHI ...")
hhi_df <- all_data_market_conc %>%
    filter(simulation %in% names(policy_cols)) %>%
    agg_ci("mean_herf")

p_hhi <- ggplot(hhi_df, aes(time, mean, color = simulation)) +
    ribbon_aes() +
    line_aes() + scale_col + scale_fill + scale_lty +
    scale_x_continuous(expand = c(0.01, 0)) +
    labs(x = "Time", y = "Market concentration (HHI)") +
    theme_paper()
save_fig(p_hhi, "hhi"); rm(hhi_df); gc()

# ── Legenda ───────────────────────────────────────────────────────────────────
message("Legenda ...")
p_leg_src <- ggplot(
    data.frame(x = 1, y = 1,
               simulation = factor(names(policy_cols), levels = names(policy_cols))),
    aes(x, y, color = simulation, linetype = simulation)
) +
    geom_line(linewidth = 1.1) +
    scale_col + scale_lty +
    theme_classic(base_size = 9) +
    theme(
        legend.position   = "bottom",
        legend.direction  = "horizontal",
        legend.title      = element_blank(),
        legend.text       = element_text(size = 8.5),
        legend.key        = element_blank(),
        legend.key.width  = unit(1.6, "cm"),
        legend.key.height = unit(0.35, "cm"),
        legend.spacing.x  = unit(0.25, "cm")
    )

legend_grob <- get_legend(p_leg_src)
ggsave(file.path(out_dir, "legend.pdf"), plot = legend_grob,
       width = 16 / 2.54, height = 1.4 / 2.54, units = "in", device = "pdf")
message("  Saved: legend.pdf")

# ── Rank correlation – Wealth ─────────────────────────────────────────────────
message("Rank correlation – Wealth ...")
wealth_spearman_df <- wealth_persist_agg %>%
    filter(simulation %in% names(policy_cols)) %>%
    group_by(simulation, time) %>%
    summarise(spearman = mean(spearman_wealth, na.rm = TRUE), .groups = "drop") %>%
    filter(time >= t_start_plot) %>%
    arrange(simulation, time) %>%
    mutate(simulation = factor(simulation, levels = names(policy_cols)))

p_spearman_wealth <- ggplot(wealth_spearman_df,
                            aes(time, spearman, color = simulation, linetype = simulation)) +
    geom_line(linewidth = 0.55) +
    scale_col + scale_lty +
    scale_x_continuous(expand = c(0.01, 0)) +
    labs(x = "Time", y = "Rank correlation (wealth)") +
    theme_paper()
save_fig(p_spearman_wealth, "rank_correlation_wealth")
rm(wealth_spearman_df); gc()

# ── Rank correlation – Market shares ─────────────────────────────────────────
message("Rank correlation – Market shares ...")
mktshare_spearman_df <- mktshare_persist_agg %>%
    filter(simulation %in% names(policy_cols)) %>%
    group_by(simulation, time) %>%
    summarise(spearman = mean(spearman_mktshare, na.rm = TRUE), .groups = "drop") %>%
    filter(time >= t_start_plot) %>%
    arrange(simulation, time) %>%
    mutate(simulation = factor(simulation, levels = names(policy_cols)))

p_spearman_mktshare <- ggplot(mktshare_spearman_df,
                              aes(time, spearman, color = simulation, linetype = simulation)) +
    geom_line(linewidth = 0.55) +
    scale_col + scale_lty +
    scale_x_continuous(expand = c(0.01, 0)) +
    labs(x = "Time", y = "Rank correlation (market shares)") +
    theme_paper()
save_fig(p_spearman_mktshare, "rank_correlation_mktshare")
rm(mktshare_spearman_df); gc()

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

# ── Leapfrogging: pares de fazendas que invertem posição em theta ────────────
# requer pcaPP instalado; usa `meta` e `read_any` do carregamento corrigido
message("Leapfrogging ...")
ks      <- c(1, 5, 20, 50)   # horizontes
step    <- 5                 # calcula a cada 5 períodos
t_start <- t_start_plot

# número de pares empatados
tied <- function(key) { n <- as.numeric(tabulate(match(key, unique(key)))); sum(n * (n - 1) / 2) }

# fração de TODOS os pares que invertem a ordem (empates não contam como inversão)
swap_share <- function(x, y) {
    n <- length(x)
    if (n < 2) return(NA_real_)
    n0 <- n * (n - 1) / 2
    n1 <- tied(x); n2 <- tied(y); n12 <- tied(complex(real = x, imaginary = y))
    if (n1 == n0 || n2 == n0) return(0)
    tau_b <- pcaPP::cor.fk(x, y)
    D <- ((n0 - n1 - n2 + n12) - tau_b * sqrt((n0 - n1) * (n0 - n2))) / 2
    round(D) / n0
}

leap_one <- function(df) {
    df <- df %>%
        filter(agri == 1, is.finite(theta), theta > 0) %>%
        select(mc, time, lat, lon, theta)   # unidade: fazenda
    stopifnot(!anyDuplicated(df[, c("mc", "time", "lat", "lon")]))
    times <- sort(unique(df$time))
    times <- times[times >= t_start & times %% step == 0]
    
    bind_rows(lapply(split(df, df$mc), function(d) {
        by_t <- split(d[, c("lat", "lon", "theta")], d$time)
        bind_rows(lapply(ks, function(k) {
            bind_rows(lapply(times, function(t) {
                a <- by_t[[as.character(t)]]
                b <- by_t[[as.character(t + k)]]
                if (is.null(a) || is.null(b)) return(NULL)
                m <- inner_join(a, b, by = c("lat", "lon"), suffix = c("_0", "_k"))
                data.frame(mc = d$mc[1], time = t, k = k, n = nrow(m),
                           swaps = swap_share(m$theta_0, m$theta_k),
                           # correlação de ranking correta (entre fazendas)
                           rho = suppressWarnings(cor(m$theta_0, m$theta_k, method = "spearman")))
            }))
        }))
    }))
}

# nivel "producer": media de theta das fazendas de cada produtor (principal)
# nivel "farm": cada fazenda (lat, lon) separadamente (robustez)
to_producer <- function(df) {
    df %>%
        filter(agri == 1, is.finite(theta), theta > 0) %>%
        group_by(mc, time, producer) %>%
        summarise(theta = mean(theta), .groups = "drop") %>%
        mutate(lat = producer, lon = 0, agri = 1)   # reaproveita leap_one
}

leap_res <- bind_rows(lapply(which(meta$base == "data"), function(i) {
    df  <- as.data.frame(read_any(meta$path[i]))
    sim <- if ("simulation" %in% names(df)) as.character(df$simulation[1]) else meta$simulation[i]
    if (!sim %in% names(policy_cols)) return(NULL)
    message("   ", sim)
    bind_rows(
        leap_one(to_producer(df)) %>% mutate(level = "producer"),
        leap_one(df)              %>% mutate(level = "farm")
    ) %>% mutate(simulation = sim)
}))
stopifnot(all(names(policy_cols) %in% leap_res$simulation))
saveRDS(leap_res, file.path(out_dir, "leapfrog_mc.rds"))

leap_labels <- c(swaps = "Share of pairs swapping positions", rho = "Rank correlation (t, t+k)")
for (lv in c("producer", "farm")) {
    for (v in names(leap_labels)) {
        agg <- bind_rows(lapply(ks, function(h) {
            agg_ci(filter(leap_res, level == lv, k == h), v) %>% mutate(k = h)
        }))
        base_plot <- function(d) {
            ggplot(d, aes(time, mean, color = simulation)) +
                ribbon_aes() +
                line_aes() + scale_col + scale_fill + scale_lty +
                labs(x = "Time", y = leap_labels[[v]]) +
                theme_paper()
        }
        # todos os horizontes (apêndice)
        save_fig(base_plot(agg) + facet_wrap(~k, nrow = 1, labeller = label_both),
                 paste0(v, "_", lv), width = 18, height = 6.2)
        # k = 20 (painel do paper)
        save_fig(base_plot(filter(agg, k == 20)), paste0(v, "_k20_", lv))
    }
}

# média por janela, rodada a rodada, com IC de 95%
leap_tab <- leap_res %>%
    mutate(window = cut(time, c(-Inf, 99, 200, 300, Inf),
                        labels = c("<100", "100-200", "201-300", ">300"))) %>%
    group_by(level, simulation, k, window, mc) %>%
    summarise(swaps = mean(swaps, na.rm = TRUE), rho = mean(rho, na.rm = TRUE), .groups = "drop") %>%
    group_by(level, simulation, k, window) %>%
    summarise(swaps_mean = mean(swaps), swaps_ci95 = 1.96 * sd(swaps) / sqrt(n()),
              rho_mean = mean(rho),     rho_ci95   = 1.96 * sd(rho) / sqrt(n()),
              .groups = "drop") %>%
    arrange(level, k, window, simulation)
print(as.data.frame(filter(leap_tab, k == 20)))
write.csv(leap_tab, file.path(out_dir, "leapfrog_tabela.csv"), row.names = FALSE)

message("══ Pronto!")
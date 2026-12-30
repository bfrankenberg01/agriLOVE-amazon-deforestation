# =============================================================================
# morris_analysis.R
# Análise de Sensibilidade — Morris Original (OAT) via pacote sensitivity
#
# Como usar:
#   1. Coloque na mesma pasta do main.R
#   2. Execute: source("morris_analysis.R")
#
# Parâmetros (17) — intervalos ±50% do baseline, idênticos ao nolh_experiment.R
# Outputs (5): def_rate, gdp_growth, Bcap_growth, fp_growth, forest_loss
# Design: r=10 trajetórias × 18 pontos = 180 rodadas (~2h20)
# =============================================================================

rm(list = ls())
library(sensitivity)
library(reshape2)
library(dplyr)
library(ggplot2)
library(tictoc)

# =============================================================================
# CONFIGURAÇÕES
# =============================================================================

output_dir  <- "nolh_results"
morris_seed <- 123
r_morris    <- 20

MC_MOR    <- 5
TIME_MOR  <- 300
X_MOR     <- 12
Y_MOR     <- 12
TRANSIENT <- 100

# =============================================================================
# TABELA DE PARÂMETROS — ±50% do baseline, idêntica ao nolh_experiment.R
# =============================================================================

param_config <- data.frame(
    param = c(
        "mu_cap", "phi_RD_K", "zeta_RD_K", "B_gain_min", "B_gain_max",
        "alpha", "delta_K", "wealth_buffer",
        "eps_price", "eps_share",
        "def_rho", "price_deforestation_demarcated", "price_deforestation_nd",
        "P_target_LG", "C_grilagem", "P_enf_LG", "T_grilagem"
    ),
    baseline = c(
        0.50, 0.05, 0.10, -0.15, 0.20,
        0.70, 0.05, 0.70,
        0.005, 0.50,
        0.10, 10.00, 1.00,
        0.05, 0.50, 0.10, 3.00
    ),
    low = c(
        0.250, 0.025, 0.050, -0.225, 0.100,
        0.350, 0.025, 0.350,
        0.0025, 0.250,
        0.050, 5.000, 0.500,
        0.025, 0.250, 0.050, 2.000
    ),
    high = c(
        0.750, 0.075, 0.150, -0.075, 0.300,
        0.900, 0.075, 0.900,
        0.0075, 0.750,
        0.150, 15.000, 1.500,
        0.075, 0.750, 0.150, 5.000
    ),
    log_scale = c(
        FALSE, TRUE, TRUE, FALSE, FALSE,
        FALSE, TRUE, FALSE,
        TRUE, FALSE,
        FALSE, FALSE, FALSE,
        TRUE, FALSE, FALSE, FALSE
    ),
    stringsAsFactors = FALSE
)

n_params <- nrow(param_config)

# =============================================================================
# 1. GERAR O DESIGN MORRIS (OAT)
# =============================================================================

set.seed(morris_seed)

mor <- morris(
    model   = NULL,
    factors = param_config$param,
    r       = r_morris,
    design  = list(type = "oat", levels = 6, grid.jump = 3),
    binf    = 0,
    bsup    = 1,
    scale   = FALSE
)

n_morris_runs <- nrow(mor$X)
cat(sprintf("Design Morris gerado: %d trajetórias × %d parâmetros = %d rodadas\n\n",
            r_morris, n_params, n_morris_runs))

# Desnormaliza de [0,1] para escala real (linear ou log)
morris_design <- mor$X
colnames(morris_design) <- param_config$param

for (j in seq_len(n_params)) {
    u  <- morris_design[, j]
    lo <- param_config$low[j]
    hi <- param_config$high[j]
    if (param_config$log_scale[j]) {
        morris_design[, j] <- exp(log(lo) + u * (log(hi) - log(lo)))
    } else {
        morris_design[, j] <- lo + u * (hi - lo)
    }
}

morris_design[, "T_grilagem"] <- round(morris_design[, "T_grilagem"])

morris_design_df <- as.data.frame(morris_design)

if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
write.csv(morris_design_df,
          file.path(output_dir, "morris_design.csv"),
          row.names = FALSE)

# =============================================================================
# 2. CARREGAR FUNÇÕES DO MODELO
# =============================================================================

source("evol_market.R")
source("profit.R")
source("entry.R")
source("rd.R")
source("inputs.R")
source("capital_sector.R")
source("production_farm.R")
source("public_lab.R")
source("climate_box.R")
source("preliminary.R")
source("production.R")
source("p_profit.R")
source("functions.R")
source("switch.R")
source("mean_entry.R")
source("auction.R")
source("deforestation.R")
source("enforcement.R")
source("land_grabbing.R")

# =============================================================================
# 3. MATRIZ DE OUTPUTS
# =============================================================================

output_names   <- c("def_rate", "gdp_growth", "Bcap_growth", "fp_growth", "forest_loss")
outputs_matrix <- matrix(NA_real_,
                         nrow = n_morris_runs,
                         ncol = length(output_names),
                         dimnames = list(NULL, output_names))

# =============================================================================
# 4. LOOP PRINCIPAL
# =============================================================================

cat(sprintf("=== Iniciando Morris OAT: %d rodadas ===\n", n_morris_runs))
cat(sprintf("mc=%d | time=%d | grade=%dx%d\n\n", MC_MOR, TIME_MOR, X_MOR, Y_MOR))

tic("Total Morris")

for (run_i in seq_len(n_morris_runs)) {
    
    tic(paste0("Rodada ", run_i, "/", n_morris_runs))
    
    cat(sprintf("[%d/%d] eps_price=%.4f | eps_share=%.3f | def_rho=%.3f | delta_K=%.4f\n",
                run_i, n_morris_runs,
                morris_design_df$eps_price[run_i],
                morris_design_df$eps_share[run_i],
                morris_design_df$def_rho[run_i],
                morris_design_df$delta_K[run_i]))
    
    # ------------------------------------------------------------------
    # Dimensões e flags
    # ------------------------------------------------------------------
    assign("time", TIME_MOR, envir = .GlobalEnv)
    assign("x",    X_MOR,    envir = .GlobalEnv)
    assign("y",    Y_MOR,    envir = .GlobalEnv)
    assign("mc",   MC_MOR,   envir = .GlobalEnv)
    
    flag_climate          <<- 0
    no_land_degradation   <<- 1
    flag_agri_init        <<- 0
    flag_prod             <<- 1
    flag_auction          <<- 1
    flag_imit             <<- 1
    flag_init_prod        <<- 1
    land_degr_flag        <<- 1
    flag_deforestation    <<- 1
    flag_central_forest   <<- 1
    flag_switch_own_prop  <<- 1
    flag_type_switch      <<- 0
    flag_land_abandon     <<- 1
    scen_flag             <<- 0
    flag_def_policy       <<- 0
    flag_conv_tax         <<- 1
    flag_land_types       <<- 1
    flag_public_lab       <<- 0
    flag_enforcement      <<- 0
    flag_moratorium       <<- 0
    flag_land_grabbing    <<- 1
    flag_clustered_agri   <<- 0
    flag_suspend_ergodic  <<- 0
    flag_tau              <<- 0
    flag_shock_cell       <<- 0
    experiment_naming     <<- 0
    save_data             <<- 0
    save_macro_var        <<- 1
    report                <<- 0
    transient             <<- TRANSIENT
    
    # ------------------------------------------------------------------
    # Parâmetros baseline + sobrescreve com os desta rodada
    # ------------------------------------------------------------------
    source("declarations.R")
    source("parameters.R")
    
    for (nm in param_config$param) {
        assign(nm, morris_design_df[[nm]][run_i], envir = .GlobalEnv)
    }
    omega_unfilled <<- 1 - omega_cost
    
    # ------------------------------------------------------------------
    # Inicializa
    # ------------------------------------------------------------------
    RNGkind(sample.kind = "Rounding")
    set.seed(run_i * 100 + 13)
    
    source("initialization.R")
    
    # ------------------------------------------------------------------
    # Loop de simulação
    # ------------------------------------------------------------------
    for (p in 1:mc) {
        for (t in 2:time) {
            preliminary_f()
            enforcement_f()
            land_grabbing_enforcement_f()
            public_lab_f()
            capital_sector_f()
            for (i in 1:x) for (k in 1:y) rd_f()
            inputs_f()
            production_farm_f()
            production_f()
            market_f()
            for (i in 1:x) for (k in 1:y) profit_f()
            p_profit_f()
            capital_sector_settle_f()
            for (z in 1:dim(existing_producers)[1]) {
                switch_f()
                entry_f()
            }
            auction_landgrab_pool_f()
            climate_box_f()
            deforestation_f()
            land_grabbing_f()
        }
    }
    
    # ------------------------------------------------------------------
    # Calcula os 5 momentos pós-transiente
    # ------------------------------------------------------------------
    t_idx       <- (TRANSIENT + 1):time
    total_cells <- X_MOR * Y_MOR
    
    supply_mean  <- rowMeans(supply[t_idx, ,      drop = FALSE], na.rm = TRUE)
    forests_mean <- rowMeans(forests[t_idx, ,     drop = FALSE], na.rm = TRUE)
    fg_mean      <- rowMeans(forest_gone[t_idx, , drop = FALSE], na.rm = TRUE)
    fp_mean_vec  <- rowMeans(food_price[t_idx, ,  drop = FALSE], na.rm = TRUE)
    Bcap_mean    <- rowMeans(B_cap[t_idx, ,       drop = FALSE], na.rm = TRUE)
    
    outputs_matrix[run_i, "def_rate"]    <- mean(fg_mean) / total_cells
    outputs_matrix[run_i, "gdp_growth"]  <- mean(diff(log(supply_mean  + 1e-8)))
    outputs_matrix[run_i, "Bcap_growth"] <- mean(diff(log(Bcap_mean    + 1e-8)))
    outputs_matrix[run_i, "fp_growth"]   <- mean(diff(log(fp_mean_vec  + 1e-8)))
    outputs_matrix[run_i, "forest_loss"] <- mean(diff(log(forests_mean + 1e-4))) * (-1)
    
    cat(sprintf("  def=%.5f | gdp=%.4f | Bcap=%.4f | fp_g=%.5f | f_loss=%.4f\n",
                outputs_matrix[run_i, "def_rate"],
                outputs_matrix[run_i, "gdp_growth"],
                outputs_matrix[run_i, "Bcap_growth"],
                outputs_matrix[run_i, "fp_growth"],
                outputs_matrix[run_i, "forest_loss"]))
    
    toc()
    gc()
}

toc()

write.csv(
    cbind(as.data.frame(outputs_matrix), morris_design_df),
    file.path(output_dir, "morris_outputs.csv"),
    row.names = FALSE
)

# =============================================================================
# 5. CALCULA MU* E SIGMA
# =============================================================================

cat("\n=== Calculando efeitos elementares ===\n")

morris_results <- list()

for (out_nm in output_names) {
    
    y_vec <- outputs_matrix[, out_nm]
    
    # Substitui NAs e Infs pela mediana
    y_vec[!is.finite(y_vec)] <- median(y_vec[is.finite(y_vec)], na.rm = TRUE)
    
    mor_out <- mor
    tell(mor_out, y_vec)
    
    mu_star <- apply(mor_out$ee, 2, function(ee) mean(abs(ee)))
    sigma   <- apply(mor_out$ee, 2, sd)
    mu      <- apply(mor_out$ee, 2, mean)
    
    # Normaliza mu* pelo máximo deste output (para comparação entre outputs)
    mu_star_norm <- mu_star / max(mu_star)
    
    morris_results[[out_nm]] <- data.frame(
        param        = param_config$param,
        output       = out_nm,
        mu           = mu,
        mu_star      = mu_star,
        mu_star_norm = mu_star_norm,
        sigma        = sigma,
        stringsAsFactors = FALSE
    )
}

results_df <- do.call(rbind, morris_results)
rownames(results_df) <- NULL

# =============================================================================
# 6. RANKING DE IMPORTÂNCIA — usando mu* normalizado para comparação justa
# =============================================================================

importance <- results_df %>%
    group_by(param) %>%
    summarise(
        mean_mu_star      = mean(mu_star),
        mean_mu_star_norm = mean(mu_star_norm),  # normalizado: escala igual entre outputs
        max_mu_star       = max(mu_star),
        mean_sigma        = mean(sigma),
        .groups = "drop"
    ) %>%
    arrange(desc(mean_mu_star_norm))

cat("\n=== RANKING DE IMPORTÂNCIA (mu* normalizado, médio sobre todos os outputs) ===\n")
print(importance, n = 20)

# Limiar: 10% do máximo do mu* normalizado
threshold <- 0.10 * max(importance$mean_mu_star_norm)
selected  <- importance %>% filter(mean_mu_star_norm >= threshold)
discarded <- importance %>% filter(mean_mu_star_norm <  threshold)

cat(sprintf("\nLimiar de corte (10%% do máximo normalizado): %.4f\n", threshold))
cat(sprintf("Parâmetros SELECIONADOS para o SMM (%d):\n", nrow(selected)))
print(selected$param)
cat(sprintf("\nParâmetros DESCARTADOS (%d) — fixar no baseline:\n", nrow(discarded)))
print(discarded$param)

# =============================================================================
# 7. SALVAR RESULTADOS
# =============================================================================

write.csv(results_df,  file.path(output_dir, "morris_ee.csv"),        row.names = FALSE)
write.csv(importance,  file.path(output_dir, "morris_importance.csv"), row.names = FALSE)

# =============================================================================
# 8. GRÁFICOS
# =============================================================================

output_labels <- c(
    def_rate    = "Taxa de desmatamento",
    gdp_growth  = "Crescimento PIB",
    Bcap_growth = "Crescimento produtividade K",
    fp_growth   = "Crescimento preço alimentos",
    forest_loss = "Perda florestal"
)

# --- 8a. Gráfico clássico mu* × sigma ---
p1 <- results_df %>%
    mutate(
        output   = factor(output, levels = names(output_labels),
                          labels = output_labels),
        selected = mu_star_norm >= 0.10
    ) %>%
    ggplot(aes(x = mu_star, y = sigma, label = param)) +
    geom_point(aes(colour = selected), size = 2.5) +
    geom_text(aes(colour = selected), size = 2.5,
              vjust = -0.7, hjust = 0.5) +
    geom_abline(slope = 1, intercept = 0,
                linetype = "dashed", colour = "grey50") +
    scale_colour_manual(values = c("FALSE" = "grey70", "TRUE" = "#2166ac"),
                        guide  = "none") +
    facet_wrap(~output, ncol = 2, scales = "free") +
    labs(
        title    = "Morris OAT — Efeitos Elementares",
        subtitle = "Azul = selecionado | Linha tracejada = sigma = mu*",
        x        = expression(mu*"*"~"(importância)"),
        y        = expression(sigma~"(não-linearidade / interação)")
    ) +
    theme_light(base_size = 10)

ggsave(file.path(output_dir, "morris_mu_sigma.png"), p1,
       width = 10, height = 8, dpi = 150)

# --- 8b. Bar plot: mu* normalizado rankeado ---
p2 <- importance %>%
    mutate(param = factor(param, levels = rev(param))) %>%
    ggplot(aes(x = param, y = mean_mu_star_norm,
               fill = mean_mu_star_norm >= threshold)) +
    geom_col() +
    geom_hline(yintercept = threshold, linetype = "dashed", colour = "red") +
    scale_fill_manual(values = c("FALSE" = "grey70", "TRUE" = "#2166ac"),
                      labels = c("Descartar", "Selecionar para SMM"),
                      name   = "") +
    coord_flip() +
    labs(
        title    = "Importância dos parâmetros (mu* normalizado médio)",
        subtitle = "Normalizado por output — escala comparável entre parâmetros",
        x        = NULL,
        y        = "mu* normalizado médio"
    ) +
    theme_light(base_size = 11)

ggsave(file.path(output_dir, "morris_importance.png"), p2,
       width = 7, height = 5.5, dpi = 150)

# --- 8c. Heatmap: mu* normalizado por parâmetro × output ---
param_order <- importance$param

p3 <- results_df %>%
    mutate(
        param  = factor(param,  levels = rev(param_order)),
        output = factor(output, levels = names(output_labels),
                        labels = output_labels)
    ) %>%
    ggplot(aes(x = output, y = param, fill = mu_star_norm)) +
    geom_tile(colour = "white") +
    geom_text(aes(label = sprintf("%.2f", mu_star_norm)), size = 2.8) +
    scale_fill_gradient(low = "white", high = "#2166ac", name = "mu* norm.") +
    labs(
        title = "Morris OAT — mu* normalizado por parâmetro e output",
        x = NULL, y = NULL
    ) +
    theme_light(base_size = 10) +
    theme(axis.text.x = element_text(angle = 30, hjust = 1))

ggsave(file.path(output_dir, "morris_heatmap.png"), p3,
       width = 8, height = 6, dpi = 150)

# --- 8d. Heatmap: sigma ---
p4 <- results_df %>%
    mutate(
        param  = factor(param,  levels = rev(param_order)),
        output = factor(output, levels = names(output_labels),
                        labels = output_labels)
    ) %>%
    ggplot(aes(x = output, y = param, fill = sigma)) +
    geom_tile(colour = "white") +
    geom_text(aes(label = sprintf("%.4f", sigma)), size = 2.8) +
    scale_fill_gradient(low = "white", high = "#d73027", name = "sigma") +
    labs(
        title    = "Morris OAT — sigma por parâmetro e output",
        subtitle = "Sigma alto = efeito não-linear ou interação",
        x = NULL, y = NULL
    ) +
    theme_light(base_size = 10) +
    theme(axis.text.x = element_text(angle = 30, hjust = 1))

ggsave(file.path(output_dir, "morris_sigma.png"), p4,
       width = 8, height = 6, dpi = 150)

cat("\n=== Análise Morris OAT concluída ===\n")
cat("Arquivos salvos em nolh_results/:\n")
cat("  morris_design.csv      — design OAT (180 pontos)\n")
cat("  morris_outputs.csv     — outputs brutos por rodada\n")
cat("  morris_ee.csv          — mu, mu*, sigma por parâmetro e output\n")
cat("  morris_importance.csv  — ranking de importância\n")
cat("  morris_mu_sigma.png    — gráfico clássico mu* x sigma\n")
cat("  morris_importance.png  — bar plot mu* normalizado rankeado\n")
cat("  morris_heatmap.png     — heatmap mu* normalizado\n")
cat("  morris_sigma.png       — heatmap sigma\n")
cat("\nParâmetros selecionados para o SMM:\n")
cat(paste(" ", selected$param, collapse = "\n"), "\n")

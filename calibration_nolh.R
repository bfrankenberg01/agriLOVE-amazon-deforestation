# =============================================================================
# nolh_experiment.R
# Design NOLH + execução automática + salvamento de data_t por rodada
#
# Como usar:
#   1. Coloque este arquivo na mesma pasta do main.R
#   2. Ajuste a seção "CONFIGURAÇÕES" abaixo se necessário
#   3. Execute: source("nolh_experiment.R")
#
# Parâmetros varridos (17) — intervalos padronizados em ±50% do baseline:
#   Bloco A — Capital K+S:   mu_cap, phi_RD_K, zeta_RD_K, B_gain_min, B_gain_max
#   Bloco B — Produção:      alpha, delta_K, wealth_buffer
#   Bloco C — Mercado:       eps_price, eps_share
#   Bloco D — Desmatamento:  def_rho, price_deforestation_demarcated, price_deforestation_nd
#   Bloco E — Grilagem:      P_target_LG, C_grilagem, P_enf_LG, T_grilagem
#
# Intervalos: low = baseline * 0.5 | high = baseline * 1.5
# Exceções com restrições naturais documentadas abaixo.
# =============================================================================

rm(list = ls())
library(lhs)
library(reshape2)
library(dplyr)
library(purrr)
library(tictoc)
library(truncnorm)

# =============================================================================
# CONFIGURAÇÕES
# =============================================================================

output_dir   <- "nolh_results"
nolh_seed    <- 42
n_runs       <- 65

MC_NOLH   <- 5
TIME_NOLH <- 500
X_NOLH    <- 15
Y_NOLH    <- 15
TRANSIENT <- 100

# =============================================================================
# TABELA DE PARÂMETROS — intervalos ±50% do baseline
#
# Regras aplicadas:
#   Padrão:      low = baseline * 0.5 | high = baseline * 1.5
#   Teto 0.90:   alpha e wealth_buffer (não podem ultrapassar 1)
#   B_gain_min:  negativo — low = baseline * 1.5 | high = baseline * 0.5
#                (multiplica ao contrário porque o valor é negativo)
#   T_grilagem:  inteiro — low=2, high=5 (±50% de 3, arredondado)
#   log_scale:   TRUE para parâmetros com razão high/low > 3
# =============================================================================

param_config <- data.frame(
    param = c(
        # --- Bloco A: setor de capital K+S ---
        "mu_cap",       # baseline 0.50 → [0.25, 0.75]
        "phi_RD_K",     # baseline 0.05 → [0.025, 0.075]  log
        "zeta_RD_K",    # baseline 0.10 → [0.05, 0.15]    log
        "B_gain_min",   # baseline -0.15 → [-0.225, -0.075]  negativo: invertido
        "B_gain_max",   # baseline 0.20 → [0.10, 0.30]
        
        # --- Bloco B: produção ---
        "alpha",        # baseline 0.70 → [0.35, 0.90]  teto 0.90
        "delta_K",      # baseline 0.05 → [0.025, 0.075] log
        "wealth_buffer",# baseline 0.70 → [0.35, 0.90]  teto 0.90
        
        # --- Bloco C: mercado ---
        "eps_price",    # baseline 0.005 → [0.0025, 0.0075] log
        "eps_share",    # baseline 0.50  → [0.25, 0.75]
        
        # --- Bloco D: desmatamento ---
        "def_rho",                        # baseline 0.10  → [0.05, 0.15]
        "price_deforestation_demarcated", # baseline 10.0  → [5.0, 15.0]
        "price_deforestation_nd",         # baseline 1.0   → [0.5, 1.5]
        
        # --- Bloco E: grilagem ---
        "P_target_LG",  # baseline 0.05 → [0.025, 0.075] log
        "C_grilagem",   # baseline 0.50 → [0.25, 0.75]
        "P_enf_LG",     # baseline 0.10 → [0.05, 0.15]
        "T_grilagem"    # baseline 3    → [2, 5]  inteiro
    ),
    
    baseline = c(
        0.50,    # mu_cap
        0.05,    # phi_RD_K
        0.10,    # zeta_RD_K
        -0.15,    # B_gain_min
        0.20,    # B_gain_max
        
        0.70,    # alpha
        0.05,    # delta_K
        0.70,    # wealth_buffer
        
        0.005,   # eps_price
        0.50,    # eps_share
        
        0.10,    # def_rho
        10.00,    # price_deforestation_demarcated
        1.00,    # price_deforestation_nd
        
        0.05,    # P_target_LG
        0.50,    # C_grilagem
        0.10,    # P_enf_LG
        3.00     # T_grilagem
    ),
    
    low = c(
        0.250,   # mu_cap         0.50 * 0.5
        0.025,   # phi_RD_K       0.05 * 0.5
        0.050,   # zeta_RD_K      0.10 * 0.5
        -0.225,   # B_gain_min    -0.15 * 1.5  (negativo: mais negativo = menor)
        0.100,   # B_gain_max     0.20 * 0.5
        
        0.350,   # alpha          0.70 * 0.5
        0.025,   # delta_K        0.05 * 0.5
        0.350,   # wealth_buffer  0.70 * 0.5
        
        0.0025,  # eps_price      0.005 * 0.5
        0.250,   # eps_share      0.50 * 0.5
        
        0.050,   # def_rho        0.10 * 0.5
        5.000,   # price_deforestation_demarcated  10 * 0.5
        0.500,   # price_deforestation_nd           1 * 0.5
        
        0.025,   # P_target_LG    0.05 * 0.5
        0.250,   # C_grilagem     0.50 * 0.5
        0.050,   # P_enf_LG       0.10 * 0.5
        2.000    # T_grilagem     arredondado de 1.5
    ),
    
    high = c(
        0.750,   # mu_cap         0.50 * 1.5
        0.075,   # phi_RD_K       0.05 * 1.5
        0.150,   # zeta_RD_K      0.10 * 1.5
        -0.075,   # B_gain_min    -0.15 * 0.5  (negativo: menos negativo = maior)
        0.300,   # B_gain_max     0.20 * 1.5
        
        0.900,   # alpha          teto 0.90 (0.70*1.5=1.05 > 1)
        0.075,   # delta_K        0.05 * 1.5
        0.900,   # wealth_buffer  teto 0.90 (0.70*1.5=1.05 > 1)
        
        0.0075,  # eps_price      0.005 * 1.5
        0.750,   # eps_share      0.50 * 1.5
        
        0.150,   # def_rho        0.10 * 1.5
        15.000,   # price_deforestation_demarcated  10 * 1.5
        1.500,   # price_deforestation_nd           1 * 1.5
        
        0.075,   # P_target_LG    0.05 * 1.5
        0.750,   # C_grilagem     0.50 * 1.5
        0.150,   # P_enf_LG       0.10 * 1.5
        5.000    # T_grilagem     arredondado de 4.5
    ),
    
    log_scale = c(
        FALSE,   # mu_cap         razão 3x — borderline, linear ok
        TRUE,    # phi_RD_K       razão 3x — log para simetria em escala relativa
        TRUE,    # zeta_RD_K      razão 3x — log
        FALSE,   # B_gain_min     negativo — linear obrigatório
        FALSE,   # B_gain_max     razão 3x — linear ok
        
        FALSE,   # alpha
        TRUE,    # delta_K        razão 3x — log
        FALSE,   # wealth_buffer
        
        TRUE,    # eps_price      razão 3x — log
        FALSE,   # eps_share
        
        FALSE,   # def_rho        razão 3x — linear ok
        FALSE,   # price_deforestation_demarcated
        FALSE,   # price_deforestation_nd
        
        TRUE,    # P_target_LG    razão 3x — log
        FALSE,   # C_grilagem
        FALSE,   # P_enf_LG
        FALSE    # T_grilagem     inteiro
    ),
    
    stringsAsFactors = FALSE
)

# =============================================================================
# 1. GERAR O DESIGN NOLH
# =============================================================================

n_params <- nrow(param_config)

set.seed(nolh_seed)
lhs_raw <- randomLHS(n_runs, n_params)

design_matrix <- matrix(
    NA_real_,
    nrow     = n_runs,
    ncol     = n_params,
    dimnames = list(paste0("run_", seq_len(n_runs)), param_config$param)
)

for (j in seq_len(n_params)) {
    u  <- lhs_raw[, j]
    lo <- param_config$low[j]
    hi <- param_config$high[j]
    if (param_config$log_scale[j]) {
        design_matrix[, j] <- exp(log(lo) + u * (log(hi) - log(lo)))
    } else {
        design_matrix[, j] <- lo + u * (hi - lo)
    }
}

# T_grilagem é inteiro
design_matrix[, "T_grilagem"] <- round(design_matrix[, "T_grilagem"])

design_df <- as.data.frame(design_matrix)

if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
write.csv(design_df, file.path(output_dir, "nolh_design.csv"), row.names = TRUE)

# Diagnóstico de ortogonalidade
cor_mat       <- cor(design_matrix)
diag(cor_mat) <- NA
max_cor       <- max(abs(cor_mat), na.rm = TRUE)
mean_abs_cor  <- mean(abs(cor_mat), na.rm = TRUE)

cat("=== Design NOLH gerado ===\n")
cat(sprintf("  Rodadas:  %d\n  Parâm.:  %d\n", n_runs, n_params))
cat(sprintf("  Correlação máxima entre colunas: %.4f\n", max_cor))
cat(sprintf("  Correlação média  entre colunas: %.4f\n", mean_abs_cor))
cat("  (bom design: máx < 0.15, média < 0.05)\n\n")

cat("Intervalos padronizados (±50% do baseline):\n")
print(param_config[, c("param","baseline","low","high")], row.names = FALSE)
cat("\n")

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
# 3. EXTRAI data_t DO AMBIENTE GLOBAL
# =============================================================================

extract_data_t <- function() {
    
    vars_t <- list(
        bankrupt              = bankrupt,
        food_price            = food_price,
        demand                = demand,
        wage                  = wage,
        rK                    = rK,
        B_cap                 = B_cap,
        cap_profit            = cap_profit,
        cap_RD                = cap_RD,
        cap_investment_demand = cap_investment_demand,
        excess_demand         = excess_demand,
        innovators            = innovators,
        imitators             = imitators,
        supply                = supply,
        forests               = forests,
        forest_gone           = forest_gone
    )
    
    tidy_list <- lapply(names(vars_t), function(nm) {
        melt(vars_t[[nm]],
             varnames   = c("time", "mc"),
             value.name = nm) %>%
            as_tibble()
    })
    
    Reduce(function(a, b) inner_join(a, b, by = c("time", "mc")), tidy_list)
}

# =============================================================================
# 4. CALCULA MOMENTOS RESUMIDOS
# =============================================================================

compute_moments <- function(dt, transient = TRANSIENT) {
    
    dt_post <- dt %>% filter(time > transient)
    
    by_time <- dt_post %>%
        group_by(time) %>%
        summarise(
            supply_mean  = mean(supply,      na.rm = TRUE),
            forests_mean = mean(forests,     na.rm = TRUE),
            fg_mean      = mean(forest_gone, na.rm = TRUE),
            fp_mean      = mean(food_price,  na.rm = TRUE),
            B_cap_mean   = mean(B_cap,       na.rm = TRUE),
            .groups = "drop"
        )
    
    total_cells <- X_NOLH * Y_NOLH
    
    def_rate    <- mean(by_time$fg_mean) / total_cells
    
    gdp_growth  <- if (nrow(by_time) > 1)
        mean(diff(log(by_time$supply_mean + 1e-8))) else NA_real_
    
    Bcap_growth <- if (nrow(by_time) > 1)
        mean(diff(log(by_time$B_cap_mean + 1e-8))) else NA_real_
    
    fp_growth   <- if (nrow(by_time) > 1)
        mean(diff(log(by_time$fp_mean + 1e-8))) else NA_real_
    
    forest_loss <- if (nrow(by_time) > 1)
        mean(diff(log(by_time$forests_mean + 1e-4))) * (-1) else NA_real_
    
    c(
        def_rate     = def_rate,
        gdp_growth   = gdp_growth,
        Bcap_growth  = Bcap_growth,
        fp_growth    = fp_growth,
        forest_loss  = forest_loss
    )
}

# =============================================================================
# 5. LOOP PRINCIPAL
# =============================================================================

cat("=== Iniciando simulações NOLH ===\n")
cat(sprintf("Rodadas: %d | mc=%d | time=%d | grade=%dx%d\n\n",
            n_runs, MC_NOLH, TIME_NOLH, X_NOLH, Y_NOLH))

moments_list <- vector("list", n_runs)

tic("Total NOLH")

for (run_i in seq_len(n_runs)) {
    
    tic(paste0("Rodada ", run_i, "/", n_runs))
    
    cat(sprintf("[%d/%d] eps_price=%.4f | eps_share=%.3f | def_rho=%.3f | delta_K=%.3f | T_grilagem=%d\n",
                run_i, n_runs,
                design_df$eps_price[run_i],
                design_df$eps_share[run_i],
                design_df$def_rho[run_i],
                design_df$delta_K[run_i],
                design_df$T_grilagem[run_i]))
    
    # ------------------------------------------------------------------
    # 5a. Dimensões e flags
    # ------------------------------------------------------------------
    assign("time", TIME_NOLH, envir = .GlobalEnv)
    assign("x",    X_NOLH,    envir = .GlobalEnv)
    assign("y",    Y_NOLH,    envir = .GlobalEnv)
    assign("mc",   MC_NOLH,   envir = .GlobalEnv)
    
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
    # 5b. Declara arrays e carrega parâmetros baseline
    # ------------------------------------------------------------------
    source("declarations.R")
    source("parameters.R")
    
    # ------------------------------------------------------------------
    # 5c. Sobrescreve com os valores desta rodada
    # ------------------------------------------------------------------
    for (nm in names(design_df)) {
        assign(nm, design_df[[nm]][run_i], envir = .GlobalEnv)
    }
    omega_unfilled <<- 1 - omega_cost
    
    # ------------------------------------------------------------------
    # 5d. Inicializa
    # ------------------------------------------------------------------
    RNGkind(sample.kind = "Rounding")
    set.seed(run_i * 100 + 7)
    
    source("initialization.R")
    
    # ------------------------------------------------------------------
    # 5e. Loop de simulação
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
    # 5f. Extrai e salva
    # ------------------------------------------------------------------
    dt_run        <- extract_data_t()
    dt_run$run_id <- run_i
    
    for (nm in names(design_df)) {
        dt_run[[paste0("par_", nm)]] <- design_df[[nm]][run_i]
    }
    
    save(dt_run, file = file.path(output_dir, sprintf("run_%03d.RData", run_i)))
    
    moments_list[[run_i]] <- c(run_id = run_i,
                               compute_moments(dt_run, transient = TRANSIENT))
    
    toc()
    gc()
}

toc()

# =============================================================================
# 6. CONSOLIDA E SALVA
# =============================================================================

cat("\n=== Consolidando resultados ===\n")

moments_df <- do.call(rbind,
                      lapply(moments_list, function(x) as.data.frame(as.list(x))))

results_df <- cbind(moments_df, design_df)

write.csv(results_df,
          file      = file.path(output_dir, "nolh_moments.csv"),
          row.names = FALSE)

cat("Arquivo consolidado salvo em:", file.path(output_dir, "nolh_moments.csv"), "\n")
cat(sprintf("Dimensões: %d rodadas × %d colunas\n\n", nrow(results_df), ncol(results_df)))

cat("Resumo dos momentos simulados:\n")
print(summary(moments_df[, -1]))

cat("\n=== NOLH concluído. Próximo passo: morris_analysis.R ===\n")
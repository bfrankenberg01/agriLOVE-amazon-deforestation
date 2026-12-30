# =============================================================================
# smm_calibration.R
# Simulated Method of Moments — calibração do ABM Amazônia
#
# Parâmetros calibrados (selecionados pelo Morris OAT r=20):
#   alpha, B_gain_min, B_gain_max, delta_K, def_rho, eps_price
#
# Momentos-alvo (dados reais, frequência trimestral):
#   def_rate:     MapBiomas — perda florestal / floresta t-1, Amazônia 1988-2003
#   gdp_growth:   IBGE — PIB agropecuário AL (R$ 2010) 1988-2003
#   yield_growth: IBGE PAM — rendimento médio soja+milho, AL 1988-2003
#
# Nota metodológica:
#   Sistema sub-identificado (6 parâmetros x 3 momentos). Aceitável para ABM
#   teórico — ver Fagiolo & Roventini (2017), Grazzini & Richiardi (2015).
#   def_rate calculado sobre 36 células florestais (não 144 do grid total).
#   Modelos K+S calibrados em frequência trimestral (Dosi et al., 2010).
# =============================================================================

rm(list = ls())
library(lhs)
library(reshape2)
library(dplyr)
library(ggplot2)
library(tictoc)
library(truncnorm)
library(purrr)

# =============================================================================
# CONFIGURAÇÕES
# =============================================================================

output_dir    <- "smm_results"
smm_seed      <- 99
n_smm_runs    <- 65

MC_SMM        <- 10
TIME_SMM      <- 350
X_SMM         <- 12
Y_SMM         <- 12
TRANSIENT_SMM <- 100
N_FOREST      <- 36   # células florestais no início da simulação

# =============================================================================
# MOMENTOS-ALVO — dados reais, frequência trimestral (anual / 4)
#
# def_rate:     MapBiomas Collection 8, Amazônia Legal
#               Perda florestal anual / área florestal (t-1)
#               Anual: 0.004316 → Trimestral: 0.001079
#               Denominador simulado: N_FOREST = 36 células
#
# gdp_growth:   IBGE SCN, PIB agropecuário 9 estados AL, R$ 2010
#               Anual: 0.029700 → Trimestral: 0.007425
#               Proxy para supply do modelo (quantidade física)
#               Nota: valor em R$ constantes mistura qtd e preço relativo
#
# yield_growth: IBGE PAM tabela 1612, rendimento médio (kg/ha)
#               Soja em grão + Milho em grão, média simples entre estados AL
#               Anual: 0.013816 → Trimestral: 0.003454
#               Proxy para supply/células agrícolas ativas do modelo
# =============================================================================

moments_target <- c(
    def_rate     = 0.001079,   # MapBiomas 1988-2003 (trimestral)
    gdp_growth   = 0.007425,   # PIB agro AL 1988-2003 (trimestral)
    yield_growth = 0.003454    # PAM soja+milho AL 1988-2003 (trimestral)
)

cat("=== Momentos-alvo (dados reais, frequência trimestral) ===\n")
cat(sprintf("  def_rate     = %.6f  (MapBiomas 1988-2003)\n",       moments_target["def_rate"]))
cat(sprintf("  gdp_growth   = %.6f  (PIB agro AL 1988-2003)\n",     moments_target["gdp_growth"]))
cat(sprintf("  yield_growth = %.6f  (PAM soja+milho AL 1988-2003)\n", moments_target["yield_growth"]))
cat("\n")

# =============================================================================
# PARÂMETROS CALIBRADOS E INTERVALOS
#
# Selecionados pelo Morris OAT (r=20, mu* normalizado >= 0.35):
#   1. alpha      — elasticidade da função de produção (top 1, mu*=0.700)
#   2. B_gain_min — ganho tecnológico mínimo do capital (top 2, mu*=0.685)
#   3. B_gain_max — ganho tecnológico máximo do capital (top 3, mu*=0.620)
#   4. delta_K    — depreciação do capital (top 4, mu*=0.583)
#   5. def_rho    — taxa de desconto do desmatamento (top 5, mu*=0.472)
#   6. eps_price  — elasticidade de preço (extensão do modelo, mu*=0.353)
#
# Intervalos: ±50% do baseline
# Exceções:
#   alpha     — teto 0.90 (restrição econométrica: alpha < 1)
#   B_gain_min — negativo, lógica invertida (low mais negativo que high)
#   delta_K, eps_price — escala log (razão high/low = 3x)
# =============================================================================

smm_params <- data.frame(
    param     = c("alpha",  "B_gain_min", "B_gain_max", "delta_K", "def_rho", "eps_price"),
    baseline  = c(0.70,     -0.15,         0.20,         0.05,      0.10,      0.005),
    low       = c(0.35,     -0.225,        0.10,         0.025,     0.05,      0.0025),
    high      = c(0.90,     -0.075,        0.30,         0.075,     0.15,      0.0075),
    log_scale = c(FALSE,    FALSE,         FALSE,        TRUE,      FALSE,     TRUE),
    stringsAsFactors = FALSE
)

cat("Parâmetros calibrados (selecionados pelo Morris OAT):\n")
print(smm_params[, c("param","baseline","low","high")])
cat("\n")

# =============================================================================
# 1. DESIGN LHS
# =============================================================================

n_params <- nrow(smm_params)

set.seed(smm_seed)
lhs_raw <- randomLHS(n_smm_runs, n_params)

smm_design <- matrix(NA_real_, nrow = n_smm_runs, ncol = n_params,
                     dimnames = list(paste0("run_", seq_len(n_smm_runs)),
                                     smm_params$param))

for (j in seq_len(n_params)) {
    u  <- lhs_raw[, j]
    lo <- smm_params$low[j]
    hi <- smm_params$high[j]
    if (smm_params$log_scale[j]) {
        smm_design[, j] <- exp(log(lo) + u * (log(hi) - log(lo)))
    } else {
        smm_design[, j] <- lo + u * (hi - lo)
    }
}

smm_design_df <- as.data.frame(smm_design)

if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
write.csv(smm_design_df, file.path(output_dir, "smm_design.csv"), row.names = TRUE)

cat(sprintf("Design LHS gerado: %d rodadas x %d parametros\n\n",
            n_smm_runs, n_params))

# =============================================================================
# 2. CARREGAR FUNÇÕES DO MODELO (uma única vez)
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
# 3. FUNÇÃO OBJETIVO SMM
#
# Distância quadrática relativa normalizada por |alvo|.
# Garante escala comparável entre momentos de magnitudes distintas.
# =============================================================================

smm_objective <- function(def_rate_s, gdp_growth_s, yield_growth_s) {
    sim <- c(
        def_rate     = def_rate_s,
        gdp_growth   = gdp_growth_s,
        yield_growth = yield_growth_s
    )
    diff_rel <- (moments_target - sim) / abs(moments_target)
    if (any(!is.finite(diff_rel))) return(1e6)
    sum(diff_rel^2)
}

# =============================================================================
# 4. LOOP PRINCIPAL
# =============================================================================

cat(sprintf("=== Iniciando SMM: %d rodadas ===\n", n_smm_runs))
cat(sprintf("mc=%d | time=%d | grade=%dx%d | transient=%d | n_forest=%d\n\n",
            MC_SMM, TIME_SMM, X_SMM, Y_SMM, TRANSIENT_SMM, N_FOREST))

smm_results <- data.frame(
    run_id           = seq_len(n_smm_runs),
    objective        = NA_real_,
    def_rate_sim     = NA_real_,
    gdp_growth_sim   = NA_real_,
    yield_growth_sim = NA_real_
)

tic("Total SMM")

for (run_i in seq_len(n_smm_runs)) {
    
    tic(paste0("Rodada ", run_i, "/", n_smm_runs))
    
    cat(sprintf("[%d/%d] alpha=%.3f | B_gain_min=%.3f | B_gain_max=%.3f | delta_K=%.4f | def_rho=%.3f | eps_price=%.5f\n",
                run_i, n_smm_runs,
                smm_design_df$alpha[run_i],
                smm_design_df$B_gain_min[run_i],
                smm_design_df$B_gain_max[run_i],
                smm_design_df$delta_K[run_i],
                smm_design_df$def_rho[run_i],
                smm_design_df$eps_price[run_i]))
    
    # ------------------------------------------------------------------
    # 4a. Dimensões e flags
    # ------------------------------------------------------------------
    assign("time", TIME_SMM, envir = .GlobalEnv)
    assign("x",    X_SMM,    envir = .GlobalEnv)
    assign("y",    Y_SMM,    envir = .GlobalEnv)
    assign("mc",   MC_SMM,   envir = .GlobalEnv)
    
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
    transient             <<- TRANSIENT_SMM
    
    # ------------------------------------------------------------------
    # 4b. Declara arrays e carrega parâmetros baseline
    # ------------------------------------------------------------------
    source("declarations.R")
    source("parameters.R")
    
    # ------------------------------------------------------------------
    # 4c. Sobrescreve com os valores desta rodada
    # ------------------------------------------------------------------
    for (nm in smm_params$param) {
        assign(nm, smm_design_df[[nm]][run_i], envir = .GlobalEnv)
    }
    omega_unfilled <<- 1 - omega_cost
    
    # ------------------------------------------------------------------
    # 4d. Inicializa
    # ------------------------------------------------------------------
    RNGkind(sample.kind = "Rounding")
    set.seed(run_i * 100 + 99)
    
    source("initialization.R")
    
    # ------------------------------------------------------------------
    # 4e. Loop de simulação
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
    # 4f. Calcula os 3 momentos pós-transiente
    #
    # def_rate:     forest_gone / N_FOREST (36 células florestais)
    #               Consistente com alvo MapBiomas (perda/floresta disponível)
    #
    # gdp_growth:   taxa log de crescimento do supply médio
    #
    # yield_growth: taxa log de crescimento do supply / células agrícolas ativas
    #               células agrícolas = total_cells - forests (não-florestais)
    # ------------------------------------------------------------------
    t_idx       <- (TRANSIENT_SMM + 1):time
    total_cells <- X_SMM * Y_SMM
    
    supply_mean  <- rowMeans(supply[t_idx, ,      drop = FALSE], na.rm = TRUE)
    fg_mean      <- rowMeans(forest_gone[t_idx, , drop = FALSE], na.rm = TRUE)
    forests_mean <- rowMeans(forests[t_idx, ,     drop = FALSE], na.rm = TRUE)
    
    # células agrícolas ativas por período
    agri_cells <- total_cells - forests_mean
    agri_cells <- pmax(agri_cells, 1)  # evita divisão por zero
    
    # yield = supply por célula agrícola
    yield_mean <- supply_mean / agri_cells
    
    def_rate_s     <- mean(fg_mean, na.rm = TRUE) / N_FOREST
    gdp_growth_s   <- mean(diff(log(supply_mean + 1e-8)), na.rm = TRUE)
    yield_growth_s <- mean(diff(log(yield_mean  + 1e-8)), na.rm = TRUE)
    
    obj <- smm_objective(def_rate_s, gdp_growth_s, yield_growth_s)
    
    smm_results$objective[run_i]        <- obj
    smm_results$def_rate_sim[run_i]     <- def_rate_s
    smm_results$gdp_growth_sim[run_i]   <- gdp_growth_s
    smm_results$yield_growth_sim[run_i] <- yield_growth_s
    
    cat(sprintf("  obj=%.4f | def=%.6f(%.6f) | gdp=%.6f(%.6f) | yield=%.6f(%.6f)\n",
                obj,
                def_rate_s,     moments_target["def_rate"],
                gdp_growth_s,   moments_target["gdp_growth"],
                yield_growth_s, moments_target["yield_growth"]))
    
    toc()
    gc()
}

toc()

# =============================================================================
# 5. RESULTADOS
# =============================================================================

results_full <- cbind(smm_results, smm_design_df)
write.csv(results_full, file.path(output_dir, "smm_results.csv"), row.names = FALSE)

best_idx    <- which.min(smm_results$objective)
best_obj    <- smm_results$objective[best_idx]
best_params <- smm_design_df[best_idx, ]

cat("\n=== RESULTADO DO SMM ===\n")
cat(sprintf("Melhor rodada: %d | Objetivo: %.6f\n\n", best_idx, best_obj))

cat("Baseline vs. estimado:\n")
comp <- data.frame(
    param    = smm_params$param,
    baseline = smm_params$baseline,
    estimado = round(unlist(best_params[smm_params$param]), 6),
    dif_pct  = round((unlist(best_params[smm_params$param]) - smm_params$baseline) /
                         abs(smm_params$baseline) * 100, 1)
)
print(comp, row.names = FALSE)

cat("\nMomentos alvo vs. simulados (melhor rodada):\n")
mom_comp <- data.frame(
    momento  = names(moments_target),
    alvo     = round(moments_target, 6),
    simulado = round(c(smm_results$def_rate_sim[best_idx],
                       smm_results$gdp_growth_sim[best_idx],
                       smm_results$yield_growth_sim[best_idx]), 6),
    dif_rel  = round((c(smm_results$def_rate_sim[best_idx],
                        smm_results$gdp_growth_sim[best_idx],
                        smm_results$yield_growth_sim[best_idx]) -
                          moments_target) / abs(moments_target), 3)
)
print(mom_comp, row.names = FALSE)

cat("\nTop 5 melhores rodadas:\n")
top5 <- results_full %>%
    arrange(objective) %>%
    select(run_id, objective, all_of(smm_params$param)) %>%
    head(5)
print(top5, row.names = FALSE)

# =============================================================================
# 6. GRÁFICOS
# =============================================================================

p1 <- results_full %>%
    filter(!is.na(objective)) %>%
    arrange(objective) %>%
    mutate(rank = row_number()) %>%
    ggplot(aes(x = rank, y = objective)) +
    geom_point(aes(colour = rank <= 5), size = 2.5) +
    geom_hline(yintercept = best_obj, linetype = "dashed", colour = "red") +
    scale_colour_manual(values = c("FALSE" = "grey60", "TRUE" = "#2166ac"),
                        labels = c("demais", "top 5"), name = "") +
    labs(title    = "Função objetivo SMM por rodada (rankeada)",
         subtitle = sprintf("Mínimo = %.6f (rodada %d)", best_obj, best_idx),
         x = "Rank", y = "Objetivo SMM") +
    theme_light()

ggsave(file.path(output_dir, "smm_objective.png"), p1,
       width = 6, height = 4, dpi = 150)

top20 <- results_full %>%
    arrange(objective) %>%
    head(20) %>%
    select(run_id, def_rate_sim, gdp_growth_sim, yield_growth_sim) %>%
    tidyr::pivot_longer(-run_id, names_to = "momento", values_to = "simulado") %>%
    mutate(
        momento = gsub("_sim", "", momento),
        alvo    = moments_target[momento]
    )

p2 <- ggplot(top20, aes(x = reorder(as.factor(run_id), simulado))) +
    geom_point(aes(y = simulado), colour = "#2166ac", size = 2.5) +
    geom_hline(aes(yintercept = alvo), colour = "red",
               linetype = "dashed", linewidth = 0.8) +
    facet_wrap(~momento, scales = "free_y", ncol = 3) +
    labs(title    = "Top 20 rodadas — momentos simulados vs. alvo (trimestral)",
         subtitle = "Linha vermelha = momento-alvo (dados reais trimestrais)",
         x = "Rodada (ordenada por objetivo)", y = "Valor") +
    theme_light(base_size = 10) +
    theme(axis.text.x = element_blank())

ggsave(file.path(output_dir, "smm_moments.png"), p2,
       width = 9, height = 4, dpi = 150)

cat("\nArquivos salvos em smm_results/:\n")
cat("  smm_design.csv     — design LHS\n")
cat("  smm_results.csv    — objetivo + momentos + parâmetros por rodada\n")
cat("  smm_objective.png  — função objetivo rankeada\n")
cat("  smm_moments.csv    — momentos simulados vs. alvo (top 20)\n")
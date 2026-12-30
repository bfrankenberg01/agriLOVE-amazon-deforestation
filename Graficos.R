### Graficos para analise
# Gerar um por um, porque o Report.Rmd não funciona

#==========================#
# Mean Farm Output

library(dplyr)
library(ggplot2)

# média do output ao longo de TODAS as células e MCs, por tempo
mean_output_time <- data %>%
    group_by(time) %>%
    summarise(mean_output = mean(output, na.rm = TRUE), .groups = "drop")

ggplot(mean_output_time, aes(x = time, y = mean_output)) +
    geom_line(size = 1.1) +
    labs(title = "Mean Farm Output (todas as células e MCs)", x = "Time", y = "Mean output") +
    theme_minimal()

#=========================#

# Mean Farm Labor

mean_labor_time <- data %>%
    group_by(time) %>%
    summarise(mean_labor = mean(L, na.rm = TRUE), .groups = "drop")

ggplot(mean_labor_time, aes(x = time, y = mean_labor)) +
    geom_line(size = 1.1, color = "darkblue") +
    labs(title = "Mean Farm Labor (todas as células e MCs)",
         x = "Time",
         y = "Mean labor") +
    theme_minimal()

#==========================#

# Excess Demand

mean_excess_demand_time <- data_t %>%
    group_by(time) %>%
    summarise(mean_excess_demand = mean(excess_demand, na.rm = TRUE), .groups = "drop")

g_excess <- ggplot(mean_excess_demand_time, aes(x = time, y = mean_excess_demand)) +
    geom_line(size = 1.1, color = "firebrick") +
    labs(title = "Mean Excess Demand over Time",
         x = "Time", y = "Excess Demand") +
    theme_minimal()

#===============================# 

# θ médio considerando TODAS as células 
theta_time_all <- data %>%
    group_by(time, mc) %>%
    summarise(theta_mean_mc = mean(theta, na.rm = TRUE), .groups = "drop") %>%
    group_by(time) %>%
    summarise(
        theta_mean = mean(theta_mean_mc),
        se = sd(theta_mean_mc) / sqrt(n()),
        .groups = "drop"
    )

ggplot(theta_time_all, aes(x = time, y = theta_mean)) +
    geom_line(size = 1.1) +
    geom_ribbon(aes(ymin = theta_mean - 1.96*se, ymax = theta_mean + 1.96*se),
                alpha = 0.15, size = 0) +
    labs(title = "θ médio ao longo do tempo (MC mean)",
         x = "Tempo", y = "θ médio") +
    theme_minimal()


#=================================================#
# Produtividade das fazendas

library(tidyverse)

mc_to_plot <- if (exists("mc_sel")) mc_sel else 1L
transient  <- 0  # ajuste se quiser cortar o início

data %>%
    filter(mc == mc_to_plot, producer != 0, time > transient) %>%
    mutate(theta = na_if(theta, 0)) %>%                 # evita zeros virarem infinito
    group_by(lat, lon) %>%                              # uma “fazenda” = célula (lat,lon)
    mutate(
        farm_id     = paste(lat, lon),
        theta_norm  = theta / min(theta, na.rm = TRUE) * 100
    ) %>%
    ungroup() %>%
    ggplot(aes(x = time, y = theta_norm, group = farm_id, color = farm_id)) +
    geom_line(size = 0.25, alpha = 0.7) +
    labs(
        title = "Farm Productivity (Single MC, Min = 100)",
        x = NULL, y = NULL
    ) +
    theme_minimal(base_size = 11) +
    theme(
        legend.position = "none",
        panel.grid.minor = element_blank()
    )



#============================================#

#Riqueza media ao longo do tempo

wealth_time <- data %>%
    filter(producer != 0) %>%                                   # só fazendas
    group_by(time, mc) %>%
    summarise(mean_wealth_mc = mean(wealth, na.rm = TRUE), .groups = "drop") %>%
    group_by(time) %>%
    summarise(
        mean_wealth = mean(mean_wealth_mc),
        se          = sd(mean_wealth_mc) / sqrt(n()),
        .groups = "drop"
    )

ggplot(wealth_time, aes(x = time, y = mean_wealth)) +
    geom_line(size = 1.1, color = "darkgreen") +
    geom_ribbon(aes(ymin = mean_wealth - 1.96*se, ymax = mean_wealth + 1.96*se),
                alpha = 0.15, fill = "darkgreen") +
    labs(
        title = "Wealth médio ao longo do tempo (MC mean)",
        x = "Tempo", y = "Wealth médio"
    ) +
    theme_minimal()


library(tidyverse)


#=========================#

#Relação K/L ao longo do tempo

library(tidyverse)
library(reshape2)   # só precisa na opção B

mc_to_plot <- 1L    # escolha o MC a visualizar

if ("K" %in% names(data)) {
    
    df_kl <- data %>%
        filter(mc == mc_to_plot, producer != 0) %>%
        mutate(
            farm_id = paste(lat, lon),
            KL = ifelse(L > 0, K / L, NA_real_)
        )
    
} else {

    K_tidy <- melt(K,
                   varnames = c("lat","lon","time","mc"),
                   value.name = "K") %>%
        as_tibble()
    
    df_kl <- data %>%
        filter(mc == mc_to_plot) %>%
        select(lat, lon, time, mc, L, producer) %>%
        left_join(K_tidy, by = c("lat","lon","time","mc")) %>%
        filter(producer != 0) %>%
        mutate(
            farm_id = paste(lat, lon),
            KL = ifelse(L > 0, K / L, NA_real_)
        )
}


# grafico: uma linha por célula
ggplot(df_kl, aes(x = time, y = KL, group = farm_id, color = farm_id)) +
    geom_line(size = 0.25, alpha = 0.7) +
    labs(
        title = "Relação K/L por célula (MC único)",
        x = "Tempo", y = "K/L"
    ) +
    theme_minimal() +
    theme(
        legend.position = "none",
        panel.grid.minor = element_blank()
    )

#==================================#

#Grafico L por fazenda

library(tidyverse)

mc_to_plot <- 1L   # escolha qual MC visualizar

data %>%
    filter(mc == mc_to_plot, producer != 0) %>%
    mutate(farm_id = paste(lat, lon)) %>%
    ggplot(aes(x = time, y = L, group = farm_id, color = farm_id)) +
    geom_line(size = 0.25, alpha = 0.7) +
    labs(
        title = "Labor (L) por fazenda (MC único)",
        x = "Tempo", y = "L"
    ) +
    theme_minimal() +
    theme(
        legend.position = "none",
        panel.grid.minor = element_blank()
    )


#=====================================#

#Grafico K por fazenda

library(tidyverse)
library(reshape2)

mc_to_plot <- 1L  # mesmo padrão do gráfico de L

# --- prepara df no mesmo formato do gráfico de L ---
if ("K" %in% names(data)) {
    df_k <- data %>%
        filter(mc == mc_to_plot, producer != 0) %>%
        mutate(farm_id = paste(lat, lon))
} else {
    K_tidy <- melt(K,
                   varnames = c("lat","lon","time","mc"),
                   value.name = "K") %>%
        as_tibble()
    
    df_k <- data %>%
        filter(mc == mc_to_plot, producer != 0) %>%
        select(lat, lon, time, mc, producer) %>%
        left_join(K_tidy, by = c("lat","lon","time","mc")) %>%
        mutate(farm_id = paste(lat, lon))
}

# --- gráfico no mesmo estilo do de L ---
ggplot(df_k, aes(x = time, y = K, group = farm_id, color = farm_id)) +
    geom_line(size = 0.25, alpha = 0.7) +
    labs(
        title = "Capital (K) por fazenda (MC único)",
        x = "Tempo", y = "K"
    ) +
    theme_minimal() +
    theme(
        legend.position = "none",
        panel.grid.minor = element_blank()
    )


# ==================== #
# Tipo de floresta no tempo


library(dplyr)
library(ggplot2)

types_forest <- c(1, 2, 3)
type_labels  <- c("Privada", "Pública não destinada", "Protegida")

forest_ts <- data.frame()

for(t in 1:500){
    
    # células florestais no período t (ajuste se sua regra de floresta for outra)
    forest_cells <- which(world[,,t,p] == 0, arr.ind = TRUE)
    
    for(tf in types_forest){
        
        n_tf <- 0
        if(nrow(forest_cells) > 0){
            n_tf <- sum(
                forest_type[
                    forest_cells[,"row"],
                    forest_cells[,"col"],
                    t, p
                ] == tf,
                na.rm = TRUE
            )
        }
        
        forest_ts <- rbind(
            forest_ts,
            data.frame(t = t, type = tf, n = n_tf)
        )
    }
}

forest_ts <- forest_ts %>%
    group_by(type) %>%
    # período base: primeiro t com n>0 (evita dividir por zero)
    mutate(t0 = ifelse(any(n > 0), min(t[n > 0]), NA_integer_)) %>%
    mutate(n0 = ifelse(!is.na(t0), n[t == t0][1], NA_real_)) %>%
    mutate(index = 100 * (n / n0)) %>%
    ungroup() %>%
    mutate(type = factor(type, levels = types_forest, labels = type_labels))

ggplot(forest_ts, aes(x = t, y = index, color = type)) +
    geom_hline(yintercept = 100, linewidth = 0.6) +
    geom_line(linewidth = 1.2) +
    labs(
        x = "Tempo",
        y = "Índice de estoque florestal (base = 100)",
        color = "Tipo de floresta"
    ) +
    theme_minimal(base_size = 13)



library(dplyr)
library(stringr)
library(DescTools)

dir_path <- "/Users/bernardofrankenberg/Desktop/Monografia/Dados_v4_calibragem/rds"

read_any <- function(path) {
    ext <- tools::file_ext(path)
    if (tolower(ext) == "rds") return(readRDS(path))
    if (tolower(ext) %in% c("rdata", "rda")) {
        e <- new.env(parent = emptyenv())
        objs <- load(path, envir = e)
        fname <- basename(path)
        target <- dplyr::case_when(
            str_detect(fname, "_data_market_conc") ~ "data_market_conc",
            str_detect(fname, "_data_t")           ~ "data_t",
            str_detect(fname, "_data_p")           ~ "data_p",
            str_detect(fname, "_data")             ~ "data",
            TRUE ~ NA_character_
        )
        if (!is.na(target) && target %in% objs) return(e[[target]])
        if (length(objs) == 1) return(e[[objs[1]]])
        stop("Múltiplos objetos sem padrão: ", path)
    }
    stop("Extensão não suportada: ", path)
}

files <- list.files(dir_path, pattern = "\\.(rds|RData|rdata|rda)$", full.names = TRUE)

meta <- tibble(path = files) %>%
    mutate(
        file       = basename(path),
        simulation = str_remove(file, "_data(_t|_p|_market_conc)?\\..*$"),
        base       = case_when(
            str_detect(file, "_data_market_conc\\.") ~ "data_market_conc",
            str_detect(file, "_data_t\\.")           ~ "data_t",
            str_detect(file, "_data_p\\.")           ~ "data_p",
            str_detect(file, "_data\\.")             ~ "data",
            TRUE ~ NA_character_
        )
    ) %>%
    filter(!is.na(base))

# ── all_data_t ────────────────────────────────────────────────────────────────
message("── Carregando all_data_t ...")
obj_t <- lapply(meta$path[meta$base == "data_t"], read_any)
obj_t <- Map(function(x, s) { x <- as.data.frame(x); if (!"simulation" %in% names(x)) x$simulation <- s; x },
             obj_t, meta$simulation[meta$base == "data_t"])
all_data_t <- bind_rows(obj_t); rm(obj_t); gc()

# ── all_data_market_conc ──────────────────────────────────────────────────────
message("── Carregando all_data_market_conc ...")
obj_mc <- lapply(meta$path[meta$base == "data_market_conc"], read_any)
obj_mc <- Map(function(x, s) { x <- as.data.frame(x); if (!"simulation" %in% names(x)) x$simulation <- s; x },
              obj_mc, meta$simulation[meta$base == "data_market_conc"])
all_data_market_conc <- bind_rows(obj_mc); rm(obj_mc); gc()

# ── all_data_p: Gini + wealth persistence ────────────────────────────────────
message("── Agregando all_data_p (Gini + Wealth Persistence) ...")
gini_list    <- vector("list", sum(meta$base == "data_p"))
persist_list <- vector("list", sum(meta$base == "data_p"))
idx <- 0

for (i in which(meta$base == "data_p")) {
    idx <- idx + 1
    sim <- meta$simulation[i]
    message("   ", sim)
    df <- as.data.frame(read_any(meta$path[i]))
    if (!"simulation" %in% names(df)) df$simulation <- sim
    
    gini_list[[idx]] <- df %>%
        group_by(simulation, mc, time) %>%
        summarise(gini_mc = Gini(p_wealth, na.rm = TRUE), .groups = "drop")
    
    # correlação de Spearman ENTRE produtores, t-1 x t
    persist_list[[idx]] <- df %>%
        arrange(simulation, mc, producer, time) %>%
        group_by(simulation, mc, producer) %>%
        mutate(
            consec       = time - lag(time) == 1,
            wealth_lag   = if_else(consec, lag(p_wealth), NA),
            mktshare_lag = if_else(consec, lag(mkt_shares), NA)
        ) %>%
        group_by(simulation, mc, time) %>%
        filter(!is.na(wealth_lag)) %>%
        summarise(
            spearman_wealth   = cor(p_wealth,   wealth_lag,   method = "spearman", use = "complete.obs"),
            spearman_mktshare = cor(mkt_shares, mktshare_lag, method = "spearman", use = "complete.obs"),
            .groups = "drop"
        )
    
    rm(df); gc()
}

gini_agg             <- bind_rows(gini_list);    rm(gini_list);    gc()
persist_agg          <- bind_rows(persist_list); rm(persist_list); gc()
wealth_persist_agg   <- persist_agg %>% select(simulation, mc, time, spearman_wealth)
mktshare_persist_agg <- persist_agg %>% select(simulation, mc, time, spearman_mktshare)
rm(persist_agg); gc()

# ── all_data: theta + landint + tdist + theta persistence ────────────────────
t_snaps <- c(100, 200, 300, 400, 500)

message("── Agregando all_data (theta + landint + tdist + theta persistence) ...")
theta_list         <- vector("list", sum(meta$base == "data"))
landint_list       <- vector("list", sum(meta$base == "data"))
tdist_list         <- vector("list", sum(meta$base == "data"))
theta_persist_list <- vector("list", sum(meta$base == "data"))
tsd_list           <- vector("list", sum(meta$base == "data")) 
idx <- 0

for (i in which(meta$base == "data")) {
    idx <- idx + 1
    sim <- meta$simulation[i]
    message("   ", sim)
    df <- as.data.frame(read_any(meta$path[i]))
    if (!"simulation" %in% names(df)) df$simulation <- sim
    
    theta_list[[idx]] <- df %>%
        select(simulation, mc, time, theta) %>%
        group_by(simulation, mc, time) %>%
        summarise(theta_mc = mean(theta, na.rm = TRUE), .groups = "drop")
    
    landint_list[[idx]] <- df %>%
        filter(agri == 1) %>%
        select(simulation, mc, time, output) %>%
        group_by(simulation, mc, time) %>%
        summarise(li_mc = mean(output, na.rm = TRUE), .groups = "drop")
    
    # dentro do loop de data, adicione:
    tsd_list[[idx]] <- df %>%
        filter(agri == 1, is.finite(theta), theta > 0) %>%
        group_by(simulation, mc, time) %>%
        summarise(sd_mc = sd(theta, na.rm = TRUE), .groups = "drop")
    
    tdist_list[[idx]] <- df %>%
        filter(time %in% t_snaps, agri == 1, is.finite(theta), theta > 0) %>%
        select(simulation, mc, time, theta)
    
    # correlação de Spearman ENTRE fazendas, t-1 x t
    theta_persist_list[[idx]] <- df %>%
        filter(agri == 1, is.finite(theta), theta > 0) %>%
        select(simulation, mc, time, lat, lon, theta) %>%
        arrange(simulation, mc, lat, lon, time) %>%
        group_by(simulation, mc, lat, lon) %>%   # unidade: fazenda
        mutate(theta_lag = if_else(time - lag(time) == 1, lag(theta), NA)) %>%
        group_by(simulation, mc, time) %>%
        filter(!is.na(theta_lag)) %>%
        summarise(
            spearman_theta = cor(theta, theta_lag, method = "spearman"),
            .groups = "drop"
        )
    
    rm(df); gc()
}

theta_agg         <- bind_rows(theta_list);         rm(theta_list);         gc()
landint_agg       <- bind_rows(landint_list);        rm(landint_list);       gc()
tdist_agg         <- bind_rows(tdist_list);          rm(tdist_list);         gc()
theta_persist_agg <- bind_rows(theta_persist_list);  rm(theta_persist_list); gc()
tsd_agg <- bind_rows(tsd_list); rm(tsd_list); gc()
library(dplyr)
library(stringr)
library(ggplot2)
library(data.table)

dir_path <- "/Users/bernardofrankenberg/Desktop/Monografia/Dados_v1/rds"
t_start_plot <- 50

policy_cols <- c(
    "BAU"                  = "#4D4D4D",
    "Enforcement"          = "#D55E00",
    "Public Laboratory"    = "#0072B2",
    "Moratorium"           = "#009E73",
    "PubLab + Enforcement" = "#CC79A7",
    "PubLab + Moratorium"  = "#56B4E9"
)

theme_paper <- function() {
    theme_classic(base_size = 12) +
        theme(
            plot.title = element_text(size = 12, face = "plain", hjust = 0),
            plot.subtitle = element_text(size = 10, color = "grey30"),
            axis.title = element_text(size = 11),
            axis.text = element_text(size = 10, color = "black"),
            axis.line = element_line(color = "black", linewidth = 0.4),
            axis.ticks = element_line(color = "black", linewidth = 0.4),
            axis.ticks.length = unit(0.15, "cm"),
            panel.border = element_blank(),
            panel.grid.major.y = element_line(color = "grey88", linewidth = 0.35),
            panel.grid.minor = element_blank(),
            panel.grid.major.x = element_blank(),
            legend.position = "bottom",
            legend.direction = "horizontal",
            legend.title = element_blank(),
            legend.text = element_text(size = 10),
            legend.key = element_blank(),
            legend.margin = margin(t = 2, b = 2),
            plot.margin = margin(8, 10, 8, 8)
        )
}

read_any <- function(path) {
    ext <- tools::file_ext(path)
    
    if (tolower(ext) == "rds") {
        return(readRDS(path))
    }
    
    if (tolower(ext) %in% c("rdata", "rda")) {
        e <- new.env(parent = emptyenv())
        objs <- load(path, envir = e)
        
        fname <- basename(path)
        
        target <- dplyr::case_when(
            str_detect(fname, "_data\\.") ~ "data",
            TRUE ~ NA_character_
        )
        
        if (!is.na(target) && target %in% objs) return(e[[target]])
        if (length(objs) == 1) return(e[[objs[1]]])
        
        stop("Arquivo .RData com múltiplos objetos e nenhum padrão identificado: ", path)
    }
    
    stop("Extensão não suportada: ", path)
}

files_data <- list.files(
    dir_path,
    pattern = "_data\\.(rds|RData|rdata|rda)$",
    full.names = TRUE
)

files_data <- files_data[!str_detect(basename(files_data), "_data_t\\.|_data_p\\.|_data_market_conc\\.")]

theta_parts <- vector("list", length(files_data))
land_parts  <- vector("list", length(files_data))

for (i in seq_along(files_data)) {
    path <- files_data[i]
    file <- basename(path)
    sim  <- str_remove(file, "_data\\..*$")
    
    x <- read_any(path)
    x <- as.data.table(x)
    
    if (!"simulation" %in% names(x)) {
        x[, simulation := sim]
    }
    
    sim_now <- unique(x$simulation)
    sim_now <- sim_now[!is.na(sim_now)][1]
    
    if (length(sim_now) == 0 || !(sim_now %in% names(policy_cols))) {
        rm(x)
        gc()
        next
    }
    
    if (!all(c("mc", "time", "theta") %in% names(x))) {
        rm(x)
        gc()
        next
    }
    
    theta_parts[[i]] <- x[
        time >= t_start_plot,
        .(theta_mc = mean(theta, na.rm = TRUE)),
        by = .(simulation, mc, time)
    ][
        , .(theta = mean(theta_mc, na.rm = TRUE)),
        by = .(simulation, time)
    ]
    
    if (all(c("agri", "output") %in% names(x))) {
        land_parts[[i]] <- x[
            time >= t_start_plot & agri == 1,
            .(land_intensity_mc = sum(output, na.rm = TRUE) / .N),
            by = .(simulation, mc, time)
        ][
            , .(land_intensity = mean(land_intensity_mc, na.rm = TRUE)),
            by = .(simulation, time)
        ]
    }
    
    rm(x)
    gc()
}

df_theta <- rbindlist(theta_parts, fill = TRUE)
df_theta <- unique(df_theta)

df_land_int <- rbindlist(land_parts, fill = TRUE)
df_land_int <- unique(df_land_int)

p_theta <- ggplot(df_theta, aes(x = time, y = theta, color = simulation)) +
    geom_line(linewidth = 1.2) +
    scale_color_manual(values = policy_cols) +
    labs(x = "time", y = "Mean productivity — MC mean", color = NULL) +
    theme_paper()

print(p_theta)

p_land_int <- ggplot(df_land_int, aes(x = time, y = land_intensity, color = simulation)) +
    geom_line(linewidth = 1.2) +
    scale_color_manual(values = policy_cols) +
    labs(x = "time", y = "Land use intensity (output / active farms) — MC mean", color = NULL) +
    theme_paper()

print(p_land_int)
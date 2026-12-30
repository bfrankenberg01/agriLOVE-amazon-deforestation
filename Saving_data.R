# ============================================================
# Salvar data, data_t e data_p como .RData (compatível com load())
# com coluna simulation = tag
# ============================================================

base_dir <- "/Users/bernardofrankenberg/Desktop/Monografia/Dados_v3_calibragem"

# Customizável
tag    <- "No degradation" 
subdir <- "rds"   # pode manter o nome da pasta; o formato do arquivo será .RData

out_dir <- file.path(base_dir, subdir)
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

add_simulation_col <- function(df, tag, col = "simulation") {
    df <- as.data.frame(df)
    if (col %in% names(df)) {
        df[[col]] <- tag
    } else {
        df[[col]] <- tag
    }
    df
}

save_rdata_tagged <- function(obj, obj_name, tag, out_dir) {
    stopifnot(is.character(obj_name), length(obj_name) == 1,
              is.character(tag), length(tag) == 1,
              dir.exists(out_dir))
    
    obj_name <- gsub("\\s+", "_", obj_name)
    tag      <- gsub("\\s+", "_", tag)
    
    file_path <- file.path(out_dir, paste0(tag, "_", obj_name, ".RData"))
    
    # salva com o nome do objeto preservado dentro do arquivo
    tmp_env <- new.env(parent = emptyenv())
    tmp_env[[obj_name]] <- obj
    save(list = obj_name, file = file_path, envir = tmp_env)
    
    message("Saved: ", file_path)
    invisible(file_path)
}

# -----------------------
# 1) adiciona coluna simulation
# -----------------------
data   <- add_simulation_col(data,   tag)
data_t <- add_simulation_col(data_t, tag)
data_p <- add_simulation_col(data_p, tag)
data_market_conc <- add_simulation_col(data_market_conc, tag)

# -----------------------
# 2) salva em .RData (abre com load())
# -----------------------
save_rdata_tagged(data,   "data",   tag, out_dir)
save_rdata_tagged(data_t, "data_t", tag, out_dir)
save_rdata_tagged(data_p, "data_p", tag, out_dir)
save_rdata_tagged(data_market_conc, "data_market_conc", tag, out_dir)

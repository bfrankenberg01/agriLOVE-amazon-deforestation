g_grid_theta_with_forest_types <- data %>%
    filter(time == 1, mc == 1) %>%
    mutate(
        is_forest    = (producer == 0),
        is_wasteland = (producer == 9999),
        land_type_f  = factor(
            land_type,
            levels = c(1, 2, 3),
            labels = c("Private", "Undesignated (U)", "Protected (P)")
        ),
        theta_plot = ifelse(is_forest | is_wasteland, NA_real_, theta)
    ) %>%
    ggplot(aes(x = lon, y = lat)) +
    
    # 1) Forest cells — todos os níveis, mesmo ausentes, via override manual
    geom_tile(
        data = ~ dplyr::filter(.x, is_forest),
        aes(fill = land_type_f),
        color = NA
    ) +
    scale_fill_manual(
        values = c(
            "Undesignated (U)" = "#74c476",
            "Protected (P)"    = "#006d2c",
            "Private"          = "#a1d99b"
        ),
        name   = "Forest type",
        breaks = c("Undesignated (U)", "Protected (P)"),  # só mostra estes dois
        # força ambos a aparecer mesmo sem dados:
        limits = c("Undesignated (U)", "Protected (P)", "Private")
    ) +
    
    new_scale_fill() +
    
    # 2) Embargoed wasteland
    geom_tile(
        data = ~ dplyr::filter(.x, is_wasteland),
        aes(fill = "Embargoed land"),
        color = NA
    ) +
    scale_fill_manual(
        values = c("Embargoed land" = "#9ecae1"),
        name = ""
    ) +
    
    new_scale_fill() +
    
    # 3) Agricultural: theta contínuo
    geom_tile(
        data = ~ dplyr::filter(.x, !is_forest & !is_wasteland),
        aes(fill = theta_plot),
        color = NA
    ) +
    scale_fill_gradient(
        low      = "#fff7bc",
        high     = "#8c510a",
        na.value = "grey92",
        name     = "Productivity"
    ) +
    
    coord_equal(expand = FALSE) +
    labs(x = NULL, y = NULL) +
    theme_minimal(base_size = 9) +
    theme(
        axis.text       = element_blank(),
        axis.ticks      = element_blank(),
        panel.grid      = element_blank(),
        panel.border    = element_rect(color = "grey40", fill = NA, linewidth = 0.4),
        legend.position = "right",
        legend.title    = element_text(size = 8),
        legend.text     = element_text(size = 7.5),
        legend.key.size = unit(0.4, "cm"),
        # evita corte: deixa a legenda se organizar em múltiplas linhas se precisar
        legend.box           = "horizontal",
        legend.box.just      = "left",
        legend.margin        = margin(t = 6),
        plot.margin          = margin(4, 4, 4, 4)
    )

save_fig(g_grid_theta_with_forest_types, "map", width = 12, height = 8)


å

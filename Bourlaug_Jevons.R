

# ══════════════════════════════════════════════════════════════════════════════
#  LAND SPARING – Borlaug, Jevons ou poupança parcial?
#
#  Rodar depois de carregar os dados, na mesma sessão do grafs_2.R.
#  Precisa de dois objetos, com uma linha por simulation x mc x time:
#    all_data_t  : coluna supply  (produto total)
#    landint_agg : coluna li_mc   (produto / fazendas ativas)
#
#  Conta:  dlog(Y) = dlog(y) + dlog(A),  com A = Y / y
#          E = dlog(A) / dlog(y)
#          -E    = parcela da intensificação que poupa terra
#          1 + E = parcela que vira produto
#
#  Saídas: figuras/land_sparing_plane.pdf
#          tabelas/land_sparing_table.tex
#          tabelas/land_sparing_points.csv
#          tabelas/land_sparing_stability.csv
# ══════════════════════════════════════════════════════════════════════════════

library(ggplot2)
library(dplyr)

# ── Parâmetros ────────────────────────────────────────────────────────────────
t_ref       <- 300                 # período de referência
half_window <- 10                  # média em t_ref +/- half_window
t_check     <- seq(200, 350, 25)   # períodos do teste de estabilidade
n_boot      <- 2000                # reamostragens das rodadas Monte Carlo
n_cells     <- 225                 # tamanho do grid (15 x 15, main.R)
n_forest0   <- 36                  # floresta inicial (init_forest_n, initialization.R)

fig_dir <- "figuras"
tab_dir <- "tabelas"
for (d in c(fig_dir, tab_dir)) if (!dir.exists(d)) dir.create(d, recursive = TRUE)

scenarios <- c("BAU", "Enforcement", "Moratorium", "Public Laboratory",
               "Public Lab + Enforcement", "Public Lab + Moratorium")

# Efeito de acrescentar o laboratório: de -> para
lab_pairs <- data.frame(
    added_to = c("BAU", "Moratorium", "Enforcement"),
    with_lab = c("Public Laboratory", "Public Lab + Moratorium", "Public Lab + Enforcement"),
    stringsAsFactors = FALSE
)

# ── Produto e fazendas ativas por rodada ──────────────────────────────────────
stopifnot(
    "all_data_t não encontrado: carregue os dados antes"  = exists("all_data_t"),
    "landint_agg não encontrado: carregue os dados antes" = exists("landint_agg"),
    "all_data_t precisa de simulation, mc, time, supply" =
        all(c("simulation", "mc", "time", "supply") %in% names(all_data_t)),
    "landint_agg precisa de simulation, mc, time, li_mc" =
        all(c("simulation", "mc", "time", "li_mc") %in% names(landint_agg))
)

runs <- inner_join(
    as.data.frame(all_data_t)  %>% transmute(simulation = as.character(simulation), mc, time, Y = supply),
    as.data.frame(landint_agg) %>% transmute(simulation = as.character(simulation), mc, time, y = li_mc),
    by = c("simulation", "mc", "time")
) %>%
    filter(simulation %in% scenarios, is.finite(Y), is.finite(y), y > 0) %>%
    mutate(A = Y / y)

missing_sims <- setdiff(scenarios, unique(runs$simulation))
if (length(missing_sims) > 0) stop("Cenários ausentes: ", paste(missing_sims, collapse = ", "))
if (anyDuplicated(runs[c("simulation", "mc", "time")])) {
    stop("Há mais de uma linha por simulation x mc x time.")
}

# ── Funções ───────────────────────────────────────────────────────────────────
# Matriz mc x (Y, A) por cenário, com a média da janela em cada rodada
window_runs <- function(t0) {
    w <- runs %>%
        filter(time >= t0 - half_window, time <= t0 + half_window) %>%
        group_by(simulation, mc) %>%
        summarise(Y = mean(Y), A = mean(A), .groups = "drop")
    lapply(split(w, w$simulation), function(d) as.matrix(d[, c("Y", "A")]))
}

# Variação de b em relação a a, em pontos de log x 100
log_change <- function(ma, mb) {
    dY <- 100 * log(mean(mb[, "Y"]) / mean(ma[, "Y"]))
    dA <- 100 * log(mean(mb[, "A"]) / mean(ma[, "A"]))
    dy <- dY - dA
    c(d_int = dy, d_area = dA, d_out = dY, spares = -100 * dA / dy, output = 100 * (1 + dA / dy))
}

# A razão é calculada sobre as médias entre rodadas, e o IC vem do bootstrap das
# rodadas. Fazer a razão rodada a rodada seria instável (denominador perto de 0).
compare <- function(w, a, b) {
    est  <- log_change(w[[a]], w[[b]])
    draw <- function(m) m[sample.int(nrow(m), replace = TRUE), , drop = FALSE]
    bs   <- replicate(n_boot, log_change(draw(w[[a]]), draw(w[[b]])))
    ci   <- apply(bs, 1, quantile, probs = c(0.025, 0.975), na.rm = TRUE)
    data.frame(from = a, to = b, t(est),
               lo = t(ci[1, ]), hi = t(ci[2, ]), check.names = TRUE)
}

set.seed(1)
w_ref <- window_runs(t_ref)

# ── 1. Pontos da figura (todos em relação ao BAU) ─────────────────────────────
points <- bind_rows(
    data.frame(from = "BAU", to = "BAU", d_int = 0, d_area = 0, d_out = 0),
    bind_rows(lapply(setdiff(scenarios, "BAU"), function(s) compare(w_ref, "BAU", s)))
)
write.csv(points, file.path(tab_dir, "land_sparing_points.csv"), row.names = FALSE)

# ── 2. Tabela: efeito de acrescentar o laboratório ────────────────────────────
lab_effect <- bind_rows(Map(function(a, b) compare(w_ref, a, b),
                            lab_pairs$added_to, lab_pairs$with_lab))

num  <- function(x, d) sub("^-(.*)$", "$-\\1$", formatC(x, format = "f", digits = d))
cell <- function(v, d = 1, suf = "") paste0(num(lab_effect[[v]], d), suf)
cint <- function(v, d = 1) paste0("[", num(lab_effect[[paste0("lo.", v)]], d), ", ",
                                  num(lab_effect[[paste0("hi.", v)]], d), "]")

row_est <- paste(lab_effect$from, cell("d_int"), cell("d_area"), cell("d_out"),
                 cell("spares", 0, "\\%"), cell("output", 0, "\\%"), sep = " & ")
row_ci  <- paste("", cint("d_int"), cint("d_area"), cint("d_out"),
                 cint("spares", 0), cint("output", 0), sep = " & ")

tex <- c(
    "\\begin{table}[htbp]",
    "    \\centering",
    "    \\caption{Effect of adding the public laboratory under each policy regime}",
    "    \\label{tab:margins}",
    "    \\small",
    "    \\begin{tabular}{lccccc}",
    "        \\toprule",
    "        & \\multicolumn{3}{c}{Change (log points $\\times 100$)}",
    "        & \\multicolumn{2}{c}{Share of intensification} \\\\",
    "        \\cmidrule(lr){2-4} \\cmidrule(lr){5-6}",
    "        Added to & Intensity & Farmland & Output & Spares land & Raises output \\\\",
    "        \\midrule",
    as.vector(rbind(paste0("        ", row_est, " \\\\"),
                    paste0("        ", row_ci,  " \\\\"))),
    "        \\bottomrule",
    "    \\end{tabular}",
    "",
    "    \\smallskip",
    sprintf(paste0("    \\footnotesize Note: averages over $t=%d$--$%d$. Each row compares a scenario ",
                   "with and without the public laboratory. Intensity is output per active farm, farmland ",
                   "is the number of active farms, and output is total agricultural production. Changes are ",
                   "log differences multiplied by 100. Bootstrap 95\\%% confidence intervals across %d Monte ",
                   "Carlo runs in brackets."),
            t_ref - half_window, t_ref + half_window, min(sapply(w_ref, nrow))),
    "\\end{table}"
)
writeLines(tex, file.path(tab_dir, "land_sparing_table.tex"))

# ── 3. Estabilidade: o resultado depende do período? ──────────────────────────
# Limites impostos pelo grid: se E_min > -1, Borlaug pleno já não é alcançável;
# se E_max for perto de 0, Jevons já não é alcançável.
stability <- bind_rows(lapply(t_check, function(t0) {
    w <- window_runs(t0)
    r <- compare(w, "BAU", "Public Laboratory")
    A_bau <- mean(w[["BAU"]][, "A"])
    data.frame(t = t0, E = r$d_area / r$d_int,
               output_share = r$output, lo = r$lo.output, hi = r$hi.output,
               E_min = 100 * log((n_cells - n_forest0) / A_bau) / r$d_int,
               E_max = 100 * log(n_cells / A_bau) / r$d_int)
}))
write.csv(stability, file.path(tab_dir, "land_sparing_stability.csv"), row.names = FALSE)

# ── 4. Figura ─────────────────────────────────────────────────────────────────
A_bau <- mean(w_ref[["BAU"]][, "A"])
y_hi  <- 100 * log(n_cells / A_bau)                  # toda a floresta vira fazenda
y_lo  <- 100 * log((n_cells - n_forest0) / A_bau)    # nenhuma floresta é derrubada
x_lo  <- min(0, points$lo.d_int, na.rm = TRUE) - 3
x_hi  <- max(points$hi.d_int, points$d_int, na.rm = TRUE) + 6

regions <- rbind(
    data.frame(region = "jevons",  x = c(x_lo, x_hi, x_hi, x_lo),    y = c(0, 0, y_hi, y_hi)),
    data.frame(region = "partial", x = c(0, x_hi, x_hi, -y_lo),      y = c(0, 0, y_lo, y_lo)),
    data.frame(region = "borlaug", x = c(x_lo, 0, -y_lo, x_lo),      y = c(0, 0, y_lo, y_lo))
)

# Rótulos: posição em relação ao ponto
lab_pos <- data.frame(
    to    = scenarios,
    label = c("BAU", "Enforcement", "Moratorium", "Public Lab",
              "Public Lab +\nEnforcement", "Public Lab +\nMoratorium"),
    dx    = c(0.45, -0.5, -0.5, 0.5, 0.5, 0.5),
    dy    = c(0.55, -0.45, -0.45, 0.45, -0.75, 0.75),
    hjust = c(0, 1, 1, 0, 0, 0)
)
pts <- points %>%
    left_join(lab_pos, by = "to") %>%
    mutate(has_lab = grepl("Public", to))

arrows <- data.frame(
    x    = pts$d_int[match(lab_pairs$added_to, pts$to)],
    y    = pts$d_area[match(lab_pairs$added_to, pts$to)],
    xend = pts$d_int[match(lab_pairs$with_lab, pts$to)],
    yend = pts$d_area[match(lab_pairs$with_lab, pts$to)]
)
# encurta a seta para não cobrir os pontos
arrows <- arrows %>% mutate(
    x1 = x + 0.04 * (xend - x), y1 = y + 0.04 * (yend - y),
    x2 = x + 0.95 * (xend - x), y2 = y + 0.95 * (yend - y)
)

col_lab <- "#0072B2"
p_plane <- ggplot() +
    geom_polygon(data = regions, aes(x, y, fill = region), show.legend = FALSE) +
    scale_fill_manual(values = c(jevons = "#F3DFD8", partial = "#E6EEF6", borlaug = "#E3EFDD")) +
    geom_hline(yintercept = 0, color = "grey40", linewidth = 0.35) +
    annotate("segment", x = 0, y = 0, xend = -y_lo, yend = y_lo,
             color = "#3F7D3A", linetype = "dashed", linewidth = 0.6) +
    annotate("text", x = (x_lo + x_hi) / 2, y = y_hi * 0.55, size = 3.1, fontface = "bold",
             color = "#7A2E1A", lineheight = 0.95,
             label = "Jevons\nmore farmland than BAU") +
    annotate("text", x = x_hi - 0.6, y = -0.9, hjust = 1, size = 3.1, fontface = "bold",
             color = "#1D4A7D", label = "Partial sparing") +
    annotate("text", x = x_lo + 0.4, y = y_lo * 0.88, hjust = 0, size = 3.1, fontface = "bold",
             color = "#2F6130", lineheight = 0.95,
             label = "Borlaug (dashed line)\nsame output as BAU,\nless farmland") +
    geom_errorbar(data = filter(pts, to != "BAU"),
                  aes(x = d_int, ymin = lo.d_area, ymax = hi.d_area),
                  width = 0, linewidth = 0.35, color = "grey45") +
    geom_segment(data = filter(pts, to != "BAU"),
                 aes(x = lo.d_int, xend = hi.d_int, y = d_area, yend = d_area),
                 linewidth = 0.35, color = "grey45") +
    geom_segment(data = arrows, aes(x = x1, y = y1, xend = x2, yend = y2),
                 color = col_lab, linewidth = 0.6,
                 arrow = arrow(length = unit(0.16, "cm"), type = "closed")) +
    geom_point(data = pts, aes(d_int, d_area, color = has_lab), size = 2.6, show.legend = FALSE) +
    scale_color_manual(values = c(`FALSE` = "grey15", `TRUE` = col_lab)) +
    geom_text(data = pts, aes(d_int + dx, d_area + dy, label = label, hjust = hjust),
              size = 3, lineheight = 0.9) +
    coord_cartesian(xlim = c(x_lo, x_hi), ylim = c(y_lo, y_hi), expand = FALSE) +
    labs(x = "Land use intensity, log difference from BAU (x100)",
         y = "Active farmland, log difference from BAU (x100)") +
    theme_classic(base_size = 9) +
    theme(axis.text  = element_text(size = 8, color = "black"),
          axis.title = element_text(size = 9, color = "black"),
          axis.line  = element_line(linewidth = 0.35),
          axis.ticks = element_line(linewidth = 0.35, color = "black"),
          plot.margin = margin(6, 8, 4, 6))

ggsave(file.path(fig_dir, "land_sparing_plane.pdf"), p_plane,
       width = 16 / 2.54, height = 11 / 2.54, units = "in", device = "pdf")

# ── Resumo no console ─────────────────────────────────────────────────────────
message("\nEfeito de acrescentar o laboratório (t = ", t_ref, "):")
print(with(lab_effect, data.frame(
    added_to = from, intensity = round(d_int, 1), farmland = round(d_area, 1), output = round(d_out, 1),
    spares_pct = round(spares), output_pct = round(output),
    output_pct_ci = paste0("[", round(lo.output), ", ", round(hi.output), "]"))), row.names = FALSE)
message("\nEstabilidade (laboratório vs. BAU):")
print(stability %>% mutate(across(-t, ~ round(.x, 2))), row.names = FALSE)
message("\nSalvos em ", fig_dir, "/ e ", tab_dir, "/")
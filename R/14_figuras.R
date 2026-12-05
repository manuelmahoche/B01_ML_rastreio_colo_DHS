# =============================================================================
# 14_figuras.R | figuras do artigo, a partir das tabelas já gravadas
# Cada figura sai em PNG (600 dpi) e PDF vetorial em output/figuras/.
# Larguras seguem colunas de revista (85, 114 e 174 mm); sem título interno.
# Principais:  Fig1 fluxo | Fig2 prevalência por país | Fig3 subgrupos | Fig4 gradiente
#              Fig5 desigualdades | Fig6 calibração | Fig7 AUROC entre países
#              Fig8 curva de decisão | Fig9 equidade | Fig10 SHAP
# Suplemento:  ausentes, associação entre preditores, inclinação e O/E, dependência SHAP
# =============================================================================
source(here::here("R", "00_config.R"))
for (p in c("ragg", "systemfonts")) if (!requireNamespace(p, quietly = TRUE))
  stop("Instale o pacote ", p, ": install.packages(\"", p, "\")", call. = FALSE)

tab    <- function(f) read.csv(file.path(DIR_TAB, f), check.names = FALSE)
existe <- function(f) file.exists(file.path(DIR_TAB, f))
tentar <- function(nome, expr) tryCatch({ expr; message("ok: ", nome) },
                                        error = function(e) message("FALHA em ", nome, ": ", conditionMessage(e)))
rot <- function(v) unname(ifelse(v %in% names(ROTULOS), ROTULOS[v], v))
txt <- rotulo_nivel
fmt_n <- function(x) formatC(x, format = "d", big.mark = " ")

# =============================================================================
# Figura 1 | Fluxo de inquéritos e participantes
# =============================================================================
tentar("Fig1 fluxo", {
  inv <- tab("01_inventario_inqueritos.csv"); fl <- tab("02_fluxograma_selecao.csv")
  tot <- fl[fl$pais == "Total", ]; pr <- tab("04_prevalencia_nunca_rastreio_pais.csv")
  p_nunca <- pr$prev_nunca[pr$pais == "Total"]
  n_inc <- sum(inv$incluido)
  fora_fase <- sum(is.na(inv$fase_dhs) | inv$fase_dhs < FASE_MINIMA)   # fase não identificável = inquérito antigo
  sem_resp  <- sum(!is.na(inv$fase_dhs) & inv$fase_dhs >= FASE_MINIMA & inv$n_resposta_valida == 0)
  mais_antigo <- sum(inv$elegivel & !inv$incluido)
  n15 <- sum(inv$n_mulheres_15_49[inv$incluido])
  n2549_bruto <- tot$n_25_49 + tot$excl_peso_zero_25_49
  H <- 11; WM <- 50; WS <- 40; XM <- 30; XS <- 78
  prin <- tibble(
    y = c(94, 77, 60, 43, 26, 9),
    texto = c(sprintf("Inquéritos DHS (arquivo IR) na pasta\nn = %d", nrow(inv)),
              sprintf("Inquéritos incluídos: DHS-8, pergunta de rastreio\nrespondida, mais recente do país (n = %d países)", n_inc),
              sprintf("Mulheres de 15 a 49 anos nos inquéritos incluídos\nn = %s", fmt_n(n15)),
              sprintf("Mulheres de 25 a 49 anos com peso amostral\nn = %s", fmt_n(tot$n_25_49)),
              sprintf("Mulheres de 30 a 49 anos\nn = %s", fmt_n(tot$n_30_49)),
              sprintf("Amostra analítica (resposta válida)\nn = %s", fmt_n(tot$n_analitico_30_49))))
  lado <- tibble(
    y = c(85.5, 51.5, 34.5, 17.5),
    texto = c(sprintf("Excluídos: fora da fase DHS-8 (n = %d);\nsem resposta na pergunta (n = %d);\nmais antigo do mesmo país (n = %d)", fora_fase, sem_resp, mais_antigo),
              sprintf("Excluídas: 15 a 24 anos (n = %s);\npeso amostral zero (n = %s)", fmt_n(n15 - n2549_bruto), fmt_n(tot$excl_peso_zero_25_49)),
              sprintf("Excluídas da análise principal: 25 a 29 anos\n(n = %s; usadas na sensibilidade)", fmt_n(tot$n_25_49 - tot$n_30_49)),
              sprintf("Excluídas: \"não sabe\" (n = %s);\npergunta não aplicada ou sem resposta\n(n = %s)", fmt_n(tot$excl_nao_sabe), fmt_n(tot$excl_ausente))))
  final <- tibble(x = c(17, 43), y = -8, w = 25,
                  texto = c(sprintf("Nunca rastreadas\nn = %s (%s%%)", fmt_n(tot$n_nunca_rastreadas), txt_num(p_nunca)),
                            sprintf("Já rastreadas\nn = %s (%s%%)", fmt_n(tot$n_rastreadas), txt_num(100 - p_nunca))))
  setas <- bind_rows(
    tibble(x = XM, xend = XM, y = prin$y[-6] - H / 2, yend = prin$y[-1] + H / 2),
    tibble(x = XM, xend = XM - 13, y = prin$y[6] - H / 2, yend = final$y[1] + H / 2),
    tibble(x = XM, xend = XM + 13, y = prin$y[6] - H / 2, yend = final$y[2] + H / 2))
  setas_lado <- tibble(x = XM + 2, xend = XS - WS / 2, y = lado$y, yend = lado$y)
  g <- ggplot() +
    geom_rect(data = prin, aes(xmin = XM - WM / 2, xmax = XM + WM / 2, ymin = y - H / 2, ymax = y + H / 2),
              fill = "white", colour = "grey25", linewidth = 0.3) +
    geom_text(data = prin, aes(XM, y, label = texto), size = 2.55, family = FIG_FAMILIA, lineheight = 1) +
    geom_rect(data = lado, aes(xmin = XS - WS / 2, xmax = XS + WS / 2, ymin = y - H / 2, ymax = y + H / 2),
              fill = "grey96", colour = "grey55", linewidth = 0.3) +
    geom_text(data = lado, aes(XS, y, label = texto), size = 2.4, family = FIG_FAMILIA, lineheight = 1) +
    geom_rect(data = final, aes(xmin = x - w / 2, xmax = x + w / 2, ymin = y - H / 2, ymax = y + H / 2),
              fill = c("#D7E8F3", "#FBE3D0"), colour = "grey25", linewidth = 0.3) +
    geom_text(data = final, aes(x, y, label = texto), size = 2.55, family = FIG_FAMILIA, lineheight = 1) +
    geom_segment(data = setas, aes(x = x, xend = xend, y = y, yend = yend), colour = "grey25", linewidth = 0.3,
                 arrow = arrow(length = grid::unit(1.6, "mm"), type = "closed")) +
    geom_segment(data = setas_lado, aes(x = x, xend = xend, y = y, yend = yend), colour = "grey55", linewidth = 0.3,
                 arrow = arrow(length = grid::unit(1.4, "mm"), type = "closed")) +
    coord_cartesian(xlim = c(0, 100), ylim = c(-16, 101), expand = FALSE) + theme_void(base_family = FIG_FAMILIA)
  salvar_figura(g, "Fig1_fluxo_participantes", "dupla", 150)
})

# =============================================================================
# Figura 2 | Prevalência de nunca rastreio por país
# =============================================================================
tentar("Fig2 prevalência por país", {
  pp <- tab("04_prevalencia_nunca_rastreio_pais.csv"); mp <- tab("04_prevalencia_metanalise.csv")
  tot <- pp[pp$pais == "Total", ]
  d <- pp[pp$pais != "Total", ] |> arrange(prev_nunca) |>
    transmute(rotulo = sprintf("%s (n = %s)", nome_pais, fmt_n(n)), est = prev_nunca, inf = ic_inf, sup = ic_sup, tipo = "pais")
  comb <- "Combinado (efeitos aleatórios)"
  d <- bind_rows(d, tibble(rotulo = comb, est = mp$prev_combinada, inf = mp$ic_inf, sup = mp$ic_sup, tipo = "comb"))
  d$rotulo <- factor(d$rotulo, levels = c(comb, setdiff(d$rotulo, comb)))
  d$txt <- sprintf("%s (%s a %s)", txt_num(d$est), txt_num(d$inf), txt_num(d$sup))
  g <- ggplot(d, aes(est, rotulo)) +
    geom_vline(xintercept = tot$prev_nunca, linetype = 2, colour = "grey50", linewidth = 0.3) +
    geom_hline(yintercept = 1.5, colour = "grey80", linewidth = 0.3) +
    geom_linerange(data = tibble(rotulo = factor(comb, levels(d$rotulo)), x1 = mp$ip_inf, x2 = mp$ip_sup),
                   aes(y = rotulo, xmin = x1, xmax = x2), inherit.aes = FALSE, linewidth = 2.2, colour = "grey75") +
    geom_pointrange(data = filter(d, tipo == "pais"), aes(xmin = inf, xmax = sup), size = 0.28, colour = COR_PRINCIPAL) +
    geom_pointrange(data = filter(d, tipo == "comb"), aes(xmin = inf, xmax = sup), shape = 18, size = 0.6, colour = COR_DESTAQUE) +
    geom_text(aes(x = 104, label = txt), hjust = 0, size = 2.5, family = FIG_FAMILIA) +
    annotate("text", x = 104, y = nlevels(d$rotulo) + 0.9, label = "% (IC 95%)", hjust = 0, size = 2.6,
             fontface = "bold", family = FIG_FAMILIA) +
    scale_x_continuous(breaks = seq(0, 100, 20), labels = f_num(1)) +
    coord_cartesian(xlim = c(0, 100), clip = "off") +
    labs(x = "Mulheres de 30 a 49 anos nunca rastreadas (%)", y = NULL) +
    tema_artigo() + theme(plot.margin = margin(3, 36, 3, 3, "mm"), panel.grid.major.y = element_blank())
  salvar_figura(g, "Fig2_prevalencia_pais", "dupla", 85)
  file.copy(file.path(DIR_FIG, "Fig2_prevalencia_pais.png"), file.path(DIR_FIG, "04_prevalencia_nunca_rastreio_pais.png"), overwrite = TRUE)
})

# =============================================================================
# Figura 3 | Prevalência por subgrupo (13 países, peso principal)
# =============================================================================
tentar("Fig3 subgrupos", {
  b <- tab("04_bivariada_categoricas.csv"); pr <- tab("04_prevalencia_nunca_rastreio_pais.csv")
  tot <- pr$prev_nunca[pr$pais == "Total"]
  vars_fig <- c("faixa_etaria", "escolaridade", "riqueza", "residencia", "estado_civil", "paridade",
                "seguro_saude", "visitou_us", "contracepcao", "testou_hiv", "internet_12m")
  d <- b |> filter(variavel %in% vars_fig, nivel != "ausente", !is.na(prev_linha)) |>
    arrange(match(variavel, vars_fig), ordem)
  d$rotulo <- factor(d$rotulo, levels = unique(d$rotulo))
  d$chave <- factor(paste(d$variavel, d$nivel, sep = "___"), levels = rev(paste(d$variavel, d$nivel, sep = "___")))
  g <- ggplot(d, aes(prev_linha, chave)) +
    geom_vline(xintercept = tot, linetype = 2, colour = "grey50", linewidth = 0.3) +
    geom_pointrange(aes(xmin = lic, xmax = lsc), size = 0.25, colour = COR_PRINCIPAL) +
    facet_wrap(~rotulo, scales = "free_y", ncol = 3) +
    scale_y_discrete(labels = function(x) txt(sub("^.*___", "", x))) +
    scale_x_continuous(limits = c(75, 100), breaks = seq(75, 100, 5), labels = f_num(1)) +
    labs(x = "Mulheres de 30 a 49 anos nunca rastreadas (%, IC 95%)", y = NULL) + tema_artigo()
  salvar_figura(g, "Fig3_prevalencia_subgrupos", "dupla", 165)
  file.copy(file.path(DIR_FIG, "Fig3_prevalencia_subgrupos.png"), file.path(DIR_FIG, "04_prevalencia_subgrupos.png"), overwrite = TRUE)
})

# =============================================================================
# Figura 4 | Gradiente de riqueza por país
# =============================================================================
tentar("Fig4 gradiente de riqueza", {
  d <- tab("04_prevalencia_pais_subgrupo.csv") |> filter(eixo == "riqueza") |>
    mutate(pais = factor(NOMES_PAIS[pais], levels = sort(unname(NOMES_PAIS[unique(pais)]))))
  g <- ggplot(d, aes(nivel, prev_nunca, group = 1)) +
    geom_ribbon(aes(ymin = ic_inf, ymax = ic_sup), fill = COR_PRINCIPAL, alpha = 0.2) +
    geom_line(colour = COR_PRINCIPAL, linewidth = 0.5) + geom_point(colour = COR_PRINCIPAL, size = 1) +
    facet_wrap(~pais, ncol = 5) +
    scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25), labels = f_num(1)) +
    labs(x = "Quintil de riqueza (Q1 = mais pobre)", y = "Nunca rastreadas (%, IC 95%)") + tema_artigo(7.5)
  salvar_figura(g, "Fig4_gradiente_riqueza_pais", "dupla", 100)
  file.copy(file.path(DIR_FIG, "Fig4_gradiente_riqueza_pais.png"), file.path(DIR_FIG, "04_gradiente_riqueza_pais.png"), overwrite = TRUE)
})

# =============================================================================
# Figura 5 | Desigualdades absolutas por país
# =============================================================================
tentar("Fig5 desigualdades", {
  d <- tab("04_desigualdades_pais.csv")
  rot_eixo <- c(riqueza = "Quintil de riqueza\n(Q1 menos Q5)", escolaridade = "Escolaridade\n(nenhuma menos secundária+)",
                residencia = "Residência\n(rural menos urbana)")
  ordem <- d |> filter(eixo == "riqueza") |> arrange(dif_pp) |> pull(pais)
  d <- d |> mutate(eixo = factor(rot_eixo[eixo], levels = rot_eixo),
                   pais = factor(NOMES_PAIS[pais], levels = NOMES_PAIS[ordem]))
  g <- ggplot(d, aes(dif_pp, pais)) +
    geom_vline(xintercept = 0, colour = "grey40", linewidth = 0.3) +
    geom_pointrange(aes(xmin = ic_inf, xmax = ic_sup), size = 0.25, colour = COR_PRINCIPAL) +
    facet_wrap(~eixo, nrow = 1) +
    scale_x_continuous(labels = f_num(1)) +
    labs(x = "Diferença absoluta na prevalência de nunca rastreio (pontos percentuais, IC 95%)", y = NULL) + tema_artigo()
  salvar_figura(g, "Fig5_desigualdades_pais", "dupla", 90)
})

# =============================================================================
# Figura 6 | Calibração na validação cruzada agrupada
# =============================================================================
tentar("Fig6 calibração", {
  stopifnot(TEM[["patchwork"]], file.exists(file.path(DIR_MOD, "06_previsoes_cv.parquet")))
  library(patchwork)
  cvp <- arrow::read_parquet(file.path(DIR_MOD, "06_previsoes_cv.parquet")) |> mutate(modelo = nome_modelo(modelo))
  curvas <- cvp |> group_by(modelo) |> group_modify(~ curva_calib(.x$y, .x$p, .x$w)$curva) |> ungroup()
  g_a <- ggplot(curvas, aes(prevista, observada, colour = modelo)) +
    geom_abline(linetype = 2, colour = "grey50", linewidth = 0.3) +
    geom_line(linewidth = 0.6) + escala_cor_modelos() +
    scale_x_continuous(labels = f_num(0.1)) + scale_y_continuous(labels = f_num(0.1)) +
    coord_cartesian(xlim = c(0, 1), ylim = c(0, 1)) +
    labs(x = NULL, y = "Proporção observada de nunca rastreio") + tema_artigo()
  g_b <- ggplot(cvp, aes(p, colour = modelo)) + geom_density(linewidth = 0.4, adjust = 1.5, show.legend = FALSE) + escala_cor_modelos() +
    scale_x_continuous(labels = f_num(0.1)) + coord_cartesian(xlim = c(0, 1)) +
    labs(x = "Probabilidade prevista de nunca rastreio", y = "Densidade") + tema_artigo() +
    theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank())
  g <- (g_a / g_b) + plot_layout(heights = c(3, 1), guides = "collect") & theme(legend.position = "bottom")
  salvar_figura(g, "Fig6_calibracao_cv", "meia", 125)
  file.copy(file.path(DIR_FIG, "Fig6_calibracao_cv.png"), file.path(DIR_FIG, "06_calibracao_cv.png"), overwrite = TRUE)
})

# =============================================================================
# Figura 7 | Desempenho entre países (um país fora): AUROC; suplemento: inclinação e O/E
# =============================================================================
pm <- if (existe("07_loco_medidas_por_pais.csv")) tab("07_loco_medidas_por_pais.csv") else NULL
mt_all <- if (existe("07_loco_metanalise.csv")) tab("07_loco_metanalise.csv") else NULL
if (!is.null(pm) && "cenario" %in% names(pm)) { pm <- filter(pm, cenario == "principal"); mt_all <- filter(mt_all, cenario == "principal") }

floresta <- function(var, se_var, trans, inv, xlab, ref, med, nome, escala_log = FALSE) {
  d <- pm |> mutate(modelo = nome_modelo(modelo), est = .data[[var]],
                    inf = inv(trans(est) - 1.96 * .data[[se_var]]), sup = inv(trans(est) + 1.96 * .data[[se_var]]),
                    rotulo = paste0(NOMES_PAIS[pais_fora], ifelse(ressalva_auroc, " *", "")), tipo = "pais")
  mt <- mt_all |> filter(medida == med, !excluiu_paises_com_ressalva) |> mutate(modelo = nome_modelo(modelo))
  comb <- "Combinado (REML)"
  ordem <- d |> group_by(rotulo) |> summarise(m = mean(est)) |> arrange(m) |> pull(rotulo)
  d <- bind_rows(d, transmute(mt, modelo, est = estimativa, inf = ic_inf, sup = ic_sup, ip_inf, ip_sup, rotulo = comb, tipo = "comb"))
  d$rotulo <- factor(d$rotulo, levels = c(comb, ordem))
  g <- ggplot(d, aes(est, rotulo, colour = modelo)) +
    geom_vline(xintercept = ref, linetype = 2, colour = "grey50", linewidth = 0.3) +
    geom_hline(yintercept = 1.5, colour = "grey80", linewidth = 0.3) +
    geom_linerange(data = filter(d, tipo == "comb"), aes(xmin = ip_inf, xmax = ip_sup), linewidth = 2.2, alpha = 0.3) +
    geom_pointrange(data = filter(d, tipo == "pais"), aes(xmin = inf, xmax = sup), size = 0.2) +
    geom_pointrange(data = filter(d, tipo == "comb"), aes(xmin = inf, xmax = sup), shape = 18, size = 0.5) +
    facet_wrap(~modelo, nrow = 1) + escala_cor_modelos() + guides(colour = "none") +
    labs(x = xlab, y = NULL) + tema_artigo(7.5) + theme(panel.grid.major.y = element_blank())
  g <- g + if (escala_log) scale_x_log10(labels = f_num(0.1)) else scale_x_continuous(labels = f_num(0.1))
  salvar_figura(g, nome, "dupla", 100)
}
if (!is.null(pm)) {
  tentar("Fig7 AUROC entre países", {
    floresta("auroc", "se_logit_auc", logit, plogis, "AUROC (IC 95%)", 0.5, "auroc", "Fig7_floresta_auroc_loco")
    file.copy(file.path(DIR_FIG, "Fig7_floresta_auroc_loco.png"), file.path(DIR_FIG, "07_floresta_auroc_loco.png"), overwrite = TRUE)
  })
  tentar("FigS inclinação entre países",
         floresta("inclinacao", "se_inclinacao", identity, identity, "Inclinação de calibração (IC 95%)", 1, "inclinacao", "FigS_floresta_inclinacao_loco"))
  tentar("FigS O/E entre países",
         floresta("oe", "se_log_oe", log, exp, "Razão observados/esperados (IC 95%, escala log)", 1, "oe", "FigS_floresta_oe_loco", TRUE))
}

# =============================================================================
# Figura 8 | Curva de decisão (validação entre países)
# =============================================================================
tentar("Fig8 curva de decisão", {
  d <- tab("08_curva_decisao_loco.csv")
  mods <- d |> transmute(limiar, estrategia = as.character(nome_modelo(modelo)), nb = nb_modelo)
  ref <- d |> filter(modelo == first(modelo)) |>
    transmute(limiar, `Rastrear todas` = nb_todas, `Nenhuma` = nb_nenhuma) |>
    pivot_longer(-limiar, names_to = "estrategia", values_to = "nb")
  dd <- bind_rows(mods, ref) |> mutate(estrategia = factor(estrategia, levels = c(names(PAL_MODELOS), "Rastrear todas", "Nenhuma")))
  dd <- filter(dd, !is.na(estrategia))
  g <- ggplot(dd, aes(limiar, nb, colour = estrategia, linetype = estrategia)) +
    geom_line(linewidth = 0.55) +
    scale_colour_manual(values = c(PAL_MODELOS, "Rastrear todas" = "black", "Nenhuma" = "grey55"), drop = TRUE) +
    scale_linetype_manual(values = c(setNames(rep("solid", length(PAL_MODELOS)), names(PAL_MODELOS)),
                                     "Rastrear todas" = "dashed", "Nenhuma" = "dotted"), drop = TRUE) +
    scale_x_continuous(labels = function(x) paste0(f_num(1)(100 * x), "%")) + scale_y_continuous(labels = f_num(0.01)) +
    coord_cartesian(ylim = c(-0.05, max(dd$nb) * 1.05)) +
    labs(x = "Probabilidade-limiar para priorizar a mulher", y = "Benefício líquido") + tema_artigo()
  salvar_figura(g, "Fig8_curva_decisao", "meia", 90)
  file.copy(file.path(DIR_FIG, "Fig8_curva_decisao.png"), file.path(DIR_FIG, "08_curva_decisao.png"), overwrite = TRUE)
})

# =============================================================================
# Figura 9 | Desempenho por subgrupo (equidade)
# =============================================================================
tentar("Fig9 equidade", {
  rot_sub <- c(riqueza = "Quintil de riqueza", residencia = "Residência", escolaridade = "Escolaridade",
               faixa_10 = "Faixa etária (anos)", hiv_status = "Estado de HIV")
  d <- tab("08_equidade_subgrupos.csv") |> filter(previsoes == "LOCO", subgrupo != "pais") |>
    mutate(modelo = nome_modelo(modelo), sub_lab = factor(rot_sub[subgrupo], levels = rot_sub),
           nivel = factor(txt(nivel), levels = rev(unique(txt(nivel)))))
  g <- ggplot(d, aes(auroc, nivel, colour = modelo)) +
    geom_vline(xintercept = 0.5, linetype = 2, colour = "grey50", linewidth = 0.3) +
    geom_pointrange(aes(xmin = auroc_inf, xmax = auroc_sup), position = position_dodge(width = 0.7), size = 0.18) +
    facet_grid(rows = vars(sub_lab), scales = "free_y", space = "free_y", switch = "y") +
    escala_cor_modelos() + scale_x_continuous(labels = f_num(0.1)) +
    guides(colour = guide_legend(nrow = 2)) +
    labs(x = "AUROC (IC 95%), validação entre países", y = NULL) + tema_artigo(7.5) +
    theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 0, hjust = 1),
          panel.grid.major.y = element_blank())
  salvar_figura(g, "Fig9_equidade_auroc", "meia", 150)
  file.copy(file.path(DIR_FIG, "Fig9_equidade_auroc.png"), file.path(DIR_FIG, "08_equidade_auroc.png"), overwrite = TRUE)
})

# =============================================================================
# Figura 10 | Importância preditiva (SHAP, xgboost) e dependência
# =============================================================================
tentar("Fig10 SHAP importância", {
  imp <- tab("09_shap_importancia_global.csv") |> slice_head(n = 15) |>
    mutate(rotulo = reorder(rotulo, media_abs_shap))
  g <- ggplot(imp, aes(media_abs_shap, rotulo)) +
    geom_col(fill = COR_PRINCIPAL, width = 0.7) +
    geom_text(aes(label = f_num(0.01)(media_abs_shap)), hjust = -0.15, size = 2.4, family = FIG_FAMILIA) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.12)), labels = f_num(0.1)) +
    labs(x = "Média do |SHAP| (escala log-odds)", y = NULL) + tema_artigo() + theme(panel.grid.major.y = element_blank())
  salvar_figura(g, "Fig10_shap_importancia", "meia", 100)
  file.copy(file.path(DIR_FIG, "Fig10_shap_importancia.png"), file.path(DIR_FIG, "09_shap_importancia.png"), overwrite = TRUE)
})

tentar("FigS SHAP dependência", {
  arq <- file.path(DIR_MOD, "09_shap_amostra.parquet")
  stopifnot(file.exists(arq))
  dep <- arrow::read_parquet(arq)
  num_dep <- filter(dep, !is.na(valor_num)); cat_dep <- filter(dep, is.na(valor_num)) |> mutate(valor = rotulo_nivel(valor))
  if (nrow(num_dep)) {
    g <- ggplot(num_dep, aes(valor_num, shap)) +
      geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.3) +
      geom_point(alpha = 0.15, size = 0.4, colour = "grey35") +
      geom_smooth(se = FALSE, colour = COR_DESTAQUE, linewidth = 0.7, method = "loess", formula = y ~ x) +
      facet_wrap(~variavel, scales = "free") + labs(x = NULL, y = "SHAP (log-odds)") +
      scale_x_continuous(labels = f_num(0.01)) + scale_y_continuous(labels = f_num(0.1)) + tema_artigo()
    salvar_figura(g, "FigS_shap_dependencia_numericas", "dupla", 90)
  }
  if (nrow(cat_dep)) {
    g <- ggplot(cat_dep, aes(valor, shap)) +
      geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.3) +
      geom_boxplot(outlier.size = 0.3, fill = "grey92", colour = "grey30", linewidth = 0.3) +
      facet_wrap(~variavel, scales = "free") + coord_flip() + labs(x = NULL, y = "SHAP (log-odds)") +
      scale_y_continuous(labels = f_num(0.1)) + tema_artigo()
    salvar_figura(g, "FigS_shap_dependencia_categoricas", "dupla", 110)
  }
})

# =============================================================================
# Suplemento | dados ausentes e associação entre preditores
# =============================================================================
tentar("FigS ausentes", {
  d <- tab("04_ausentes_preditores.csv") |> filter(!grupo %in% c("Nunca rastreada", "Já rastreada")) |>
    mutate(rotulo = reorder(rotulo, pct_ausente, FUN = max), grupo = factor(grupo, levels = c(levels(factor(setdiff(grupo, "Total"))), "Total")))
  g <- ggplot(d, aes(grupo, rotulo, fill = pct_ausente)) +
    geom_tile(colour = "white", linewidth = 0.4) +
    geom_text(aes(label = ifelse(pct_ausente >= 0.5, f_num(1)(pct_ausente), "")), size = 2.2, family = FIG_FAMILIA) +
    scale_fill_gradient(low = "white", high = COR_DESTAQUE, limits = c(0, 100), name = "% ausente") +
    labs(x = NULL, y = NULL) + tema_artigo() +
    theme(panel.grid = element_blank(), legend.position = "right", legend.title = element_text(size = 7))
  salvar_figura(g, "FigS_ausentes_preditores", "dupla", 100)
  file.copy(file.path(DIR_FIG, "FigS_ausentes_preditores.png"), file.path(DIR_FIG, "04_ausentes_preditores.png"), overwrite = TRUE)
})

tentar("FigS associação entre preditores", {
  a <- tab("04_associacao_preditores.csv")
  vars <- unique(c(a$a, a$b))
  d <- a |> mutate(a = factor(rot(a), levels = rot(vars)), b = factor(rot(b), levels = rev(rot(vars))))
  g <- ggplot(d, aes(a, b, fill = v_cramer)) +
    geom_tile(colour = "white", linewidth = 0.4) +
    geom_text(aes(label = ifelse(v_cramer >= 0.3, f_num(0.01)(v_cramer), "")), size = 2, family = FIG_FAMILIA) +
    scale_fill_gradient(low = "white", high = COR_PRINCIPAL, limits = c(0, 1), name = "V de Cramér") +
    labs(x = NULL, y = NULL) + tema_artigo(7.5) +
    theme(axis.text.x = element_text(angle = 55, hjust = 1), panel.grid = element_blank(), legend.position = "right")
  salvar_figura(g, "FigS_associacao_preditores", "dupla", 150)
  file.copy(file.path(DIR_FIG, "FigS_associacao_preditores.png"), file.path(DIR_FIG, "04_associacao_preditores.png"), overwrite = TRUE)
})

message("Figuras gravadas em ", DIR_FIG)

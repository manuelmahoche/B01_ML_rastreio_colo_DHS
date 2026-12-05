# =============================================================================
# 17_preditor_unico_hiv.R | benchmark de um unico preditor (teste de HIV)
# -----------------------------------------------------------------------------
# Responde ao comentario do revisor/coautor: quanto da discriminacao do modelo
# e carregada apenas por "ja testou HIV"? Ajusta o preditor unico na validacao
# entre paises (LOCO) e compara com os modelos completos. As medidas por pais,
# a metanalise, a captura e a curva de decisao usam as mesmas rotinas do estudo.
# Nao altera nenhum resultado existente; so acrescenta tabelas em output/tabelas.
# =============================================================================
source(here::here("R", "00_config.R"))

base <- arrow::read_parquet(file.path(DIR_DERIV, "base_analitica_pesos.parquet"))
an   <- base_analitica(base, "primario")

# ---- LOCO com um unico preditor: testou_hiv ---------------------------------
# glmnet exige >= 2 colunas, entao o preditor unico (fator: nao, sim, ausente)
# e ajustado como logistica ponderada de um fator: a probabilidade prevista e a
# prevalencia ponderada do desfecho em cada categoria, estimada nos 12 paises de
# treino (pesos w_treino reescalonados para media 1, como em rodar_loco). Nivel
# sem observacao no treino recebe a prevalencia ponderada geral do treino.
loco1 <- dplyr::bind_rows(lapply(levels(droplevels(an$pais)), function(j) {
  tr <- an[an$pais != j, ]; te <- an[an$pais == j, ]
  w_tr <- tr$w_treino / mean(tr$w_treino)
  prev_geral <- sum(w_tr * tr$nunca_rastreada) / sum(w_tr)
  prev_nivel <- tapply(w_tr * tr$nunca_rastreada, tr$testou_hiv, sum) / tapply(w_tr, tr$testou_hiv, sum)
  p <- unname(prev_nivel[as.character(te$testou_hiv)])
  p[is.na(p)] <- prev_geral
  tibble::tibble(cenario = "preditor_unico_hiv", modelo = "hiv_unico", pais_fora = j,
                 linha = which(an$pais == j), p = p)
})) |>
  dplyr::mutate(y = an$nunca_rastreada[linha], w = an$w_dhs[linha], conglom = an$conglom[linha])
loco1$w_agregado <- an$w_treino[loco1$linha]   # peso do esquema principal (agregado)

# ---- Desempenho por pais + metanalise (mesma rotina do script 07/07b) -------
por_pais <- medidas_loco(loco1, B = BOOT_PAIS, com_ici = FALSE)   # ICI nao se aplica (poucos valores previstos)
meta     <- meta_loco(por_pais)
auroc_meta <- meta[meta$medida == "auroc", ]

# ---- Captura no topo do risco e curva de decisao (agregado) -----------------
cap <- captura_topo(loco1$y, loco1$p, loco1$w_agregado)
dca <- beneficio_liquido(loco1$y, loco1$p, loco1$w_agregado)
ganho <- dca$nb_modelo - pmax(dca$nb_todas, dca$nb_nenhuma)
ganho_max <- max(ganho)
lim_ganho <- if (any(ganho > 0.001)) range(dca$limiar[ganho > 0.001]) else c(NA_real_, NA_real_)

# Regra "nunca testou HIV" (testou_hiv == "nao") como classificacao unica, mulheres da amostra
# analitica, peso do esquema principal. Ausente de teste = nao priorizada.
regra <- an$testou_hiv == "nao"; yy <- an$nunca_rastreada; ww <- an$w_treino
sens <- sum(ww[regra & yy == 1]) / sum(ww[yy == 1]); espec <- sum(ww[!regra & yy == 0]) / sum(ww[yy == 0])
ppv  <- sum(ww[regra & yy == 1]) / sum(ww[regra]); frac <- sum(ww[regra]) / sum(ww)

# ---- Resumo para preencher o texto do manuscrito ----------------------------
resumo <- tibble::tibble(
  medida = c("auroc_metanalitica_within_pais", "ic_inf", "ic_sup", "ip_inf", "ip_sup", "i2",
             "auroc_media_within_pais",
             "auroc_agregada_todas_mulheres",
             "captura_top10", "captura_top20", "captura_top30",
             "ganho_maximo_dca_sobre_rastrear_todas", "limiar_ganho_min", "limiar_ganho_max",
             "regra_nunca_testou_hiv_fracao_priorizada", "regra_sensibilidade", "regra_especificidade", "regra_vpp"),
  valor  = c(auroc_meta$estimativa, auroc_meta$ic_inf, auroc_meta$ic_sup,
             auroc_meta$ip_inf, auroc_meta$ip_sup, auroc_meta$i2,
             mean(por_pais$auroc, na.rm = TRUE),
             auc_w(loco1$y, loco1$p, loco1$w_agregado),
             cap$captura[cap$fracao_priorizada == 0.10],
             cap$captura[cap$fracao_priorizada == 0.20],
             cap$captura[cap$fracao_priorizada == 0.30],
             ganho_max, lim_ganho[1], lim_ganho[2], frac, sens, espec, ppv))

write.csv(por_pais, file.path(DIR_TAB, "17_preditor_unico_hiv_por_pais.csv"), row.names = FALSE)
write.csv(meta,     file.path(DIR_TAB, "17_preditor_unico_hiv_metanalise.csv"), row.names = FALSE)
write.csv(resumo,   file.path(DIR_TAB, "17_preditor_unico_hiv_resumo.csv"), row.names = FALSE)

cat("\n=== Benchmark de um unico preditor (testou_hiv), validacao LOCO ===\n")
print(resumo, n = Inf)
cat("\nComparar com o modelo completo (Tabela 4: AUROC metanalitica 0.701;",
    "agregada 0.763; captura top-10% = 11.2%).\n")

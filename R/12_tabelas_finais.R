# =============================================================================
# 12_tabelas_finais.R | reúne os resultados numa planilha Excel organizada
# Saída: output/07_resultados_rastreio_colo.xlsx
#   LEIA_ME      índice: aba, grupo, conteúdo, uso no manuscrito, CSV de origem
#   T1..T9       tabelas do texto principal, já formatadas (estimativa e IC 95%)
#   S1..S8       tabelas do suplemento
#   x_<csv>      uma aba por CSV de output/tabelas (números sem arredondar demais)
# As abas T e S são derivadas dos CSV; nenhum número é recalculado aqui.
# =============================================================================
source(here::here("R", "00_config.R"))
suppressPackageStartupMessages(library(openxlsx))

lê <- function(nome) read.csv(file.path(DIR_TAB, paste0(nome, ".csv")), check.names = FALSE)
f1 <- function(x, d = 3) formatC(x, format = "f", digits = d)
ic <- function(est, lo, hi, d = 3) ifelse(is.na(lo), f1(est, d), sprintf("%s (%s a %s)", f1(est, d), f1(lo, d), f1(hi, d)))

NOMES_MOD <- c(glmnet = "Elastic net", ranger = "Random forest", xgboost = "XGBoost",
               lightgbm = "LightGBM", parcimonioso = "Parcimonioso", glmer = "Intercepto aleatório")
ORD_MOD   <- names(NOMES_MOD)
mod_nome  <- function(x) factor(NOMES_MOD[as.character(x)], levels = unname(NOMES_MOD))
ROT_MEDIDA <- c(auroc = "AUROC", auprc = "AUPRC", brier = "Brier", brier_escalonado = "Brier escalonado",
                intercepto = "Intercepto de calibração", inclinacao = "Inclinação de calibração",
                oe = "Observado/esperado", ici = "ICI")

# ---- Abas T e S ---------------------------------------------------------------
abas <- list(); info <- list()
add <- function(nome, df, grupo, conteudo, uso, origem) {
  abas[[nome]] <<- df
  info[[nome]] <<- data.frame(aba = nome, grupo = grupo, conteudo = conteudo, uso_no_manuscrito = uso, origem = origem)
}

# T1: características por desfecho (n e % ponderada, com ausentes)
add("T1_Caracteristicas", lê("04_tabela1_por_desfecho_sem_ausentes"), "Texto principal",
    "Características das mulheres de 30-49 anos por desfecho: n (% ponderada entre as com informação; ausentes em coluna própria), p de Rao-Scott e ajustado por país, tamanho do efeito",
    "Tabela 1", "04_tabela1_por_desfecho_sem_ausentes.csv")

# T2: inquéritos e prevalência por país
t2 <- lê("04_caracteristicas_inqueritos") |>
  left_join(select(lê("03_pesos_diagnostico"), pais, N_30_49_WPP = N_30_49, n_efetivo_kish, deff_pesos), by = "pais") |>
  transmute(País = nome_pais, Ano = ano, `Fonte do desfecho` = fonte_desfecho, Conglomerados = n_conglomerados,
            `Mulheres 30-49 anos (antes das exclusões)` = n_30_49 + excl_peso_zero_30_49, `Excluídas (não sabe)` = excl_nao_sabe,
            `Excluídas (sem resposta)` = excl_ausente, `Excluídas (peso zero)` = excl_peso_zero_30_49,
            `Amostra analítica` = n_analitico, `Nunca rastreadas (n)` = n_nunca, `Já rastreadas (n)` = n_rastreadas,
            `Nunca rastreada, % ponderada` = prev_nunca, `IC 95% inferior` = ic_inf, `IC 95% superior` = ic_sup,
            `Mulheres 30-49 anos, WPP` = round(N_30_49_WPP), `n efetivo (Kish)` = round(n_efetivo_kish), `Efeito do desenho dos pesos` = deff_pesos)
tot <- lê("04_prevalencia_nunca_rastreio_pais") |> filter(pais == "Total")
t2 <- bind_rows(t2, tibble(País = "Agregado (peso populacional)", `Amostra analítica` = tot$n, `Já rastreadas (n)` = tot$n_rastreadas,
                           `Nunca rastreadas (n)` = tot$n - tot$n_rastreadas, `Nunca rastreada, % ponderada` = tot$prev_nunca,
                           `IC 95% inferior` = tot$ic_inf, `IC 95% superior` = tot$ic_sup))
add("T2_Inqueritos_prevalencia", t2, "Texto principal", "Inquéritos incluídos, exclusões, amostra analítica e prevalência de nunca rastreio por país",
    "Tabela 2; Figura 2", "04_caracteristicas_inqueritos.csv; 03_pesos_diagnostico.csv; 04_prevalencia_nunca_rastreio_pais.csv")

meta_prev <- lê("04_prevalencia_metanalise")
add("T2b_Metanalise_prevalencia", meta_prev, "Texto principal", "Prevalência combinada (REML) com IC, intervalo de predição, I² e Q",
    "Resultados, prevalência", "04_prevalencia_metanalise.csv")

# T3: desempenho na validação cruzada
cv <- lê("06_cv_medidas_globais") |> filter(medida %in% names(ROT_MEDIDA)) |>
  mutate(Modelo = mod_nome(modelo), v = ic(estimativa, ic_inf, ic_sup), Medida = ROT_MEDIDA[medida])
t3 <- cv |> select(Cenario = cenario, Modelo, Medida, v) |>
  tidyr::pivot_wider(names_from = Medida, values_from = v) |> arrange(Modelo) |> select(-Cenario)
add("T3_Desempenho_CV", t3, "Texto principal",
    "Validação cruzada agrupada por conglomerado (5 partições x 3 repetições), desfecho primário, IC 95% por bootstrap de conglomerados",
    "Tabela 3", "06_cv_medidas_globais.csv")

# T4: validação entre países (metanálise)
loco <- lê("07_loco_metanalise") |> filter(medida %in% c("auroc", "inclinacao", "intercepto", "oe", "brier")) |>
  mutate(Modelo = mod_nome(modelo), Medida = ROT_MEDIDA[medida],
         dd = ifelse(medida == "auroc", 3, 2),
         `Estimativa combinada (IC 95%)` = ic(estimativa, ic_inf, ic_sup, dd),
         `Intervalo de predição 95%` = sprintf("%s a %s", f1(ip_inf, dd), f1(ip_sup, dd)),
         `I2 (%)` = round(i2, 1), `Países` = k,
         Conjunto = ifelse(excluiu_paises_com_ressalva, "Sem RD Congo (< 100 rastreadas)", "13 países"))
add("T4_Validacao_entre_paises", loco |> select(Conjunto, Modelo, Medida, Países, `Estimativa combinada (IC 95%)`, `Intervalo de predição 95%`, `I2 (%)`) |>
      arrange(desc(Conjunto == "13 países"), Modelo, Medida),
    "Texto principal", "Validação com um país fora por vez: metanálise REML do desempenho nos países retirados",
    "Tabela 4; Figura 7", "07_loco_metanalise.csv")

# T5: desempenho por país (AUROC e calibração), todos os modelos
lp <- lê("07_loco_medidas_por_pais") |> filter(cenario == "principal") |> mutate(Modelo = mod_nome(modelo))
t5 <- lp |> transmute(País = nome_pais, Modelo, `Nunca rastreada (%)` = round(100 * prevalencia, 1),
                      `Rastreadas (n)` = n_neg, AUROC = round(auroc, 3), `Inclinação` = round(inclinacao, 2),
                      `Intercepto` = round(intercepto, 2), `O/E` = round(oe, 2), Brier = round(brier, 3),
                      `Brier recalibrado` = round(brier_recalibrado, 3), `Ressalva (< 100 rastreadas)` = ressalva_auroc) |>
  arrange(País, Modelo)
add("T5_Validacao_por_pais", t5, "Texto principal", "Desempenho em cada país retirado do treino, por modelo (AUROC, calibração, Brier antes e depois de recalibrar o intercepto)",
    "Figura 7; Tabela suplementar", "07_loco_medidas_por_pais.csv")

# T6: benefício líquido e captura no topo do risco
cap <- lê("08_captura_topo_risco") |> filter(pais == "Agregado") |> mutate(Modelo = mod_nome(modelo))
t6a <- lê("08_curva_decisao_resumo") |> mutate(Modelo = mod_nome(modelo)) |>
  transmute(Modelo, `Limiares em que supera "rastrear todas"` = limiares_com_ganho,
            `Ganho máximo no benefício líquido` = round(ganho_maximo, 3), `Limiar do ganho máximo` = limiar_ganho_maximo)
t6b <- cap |> transmute(Modelo, `Fração priorizada` = fracao_priorizada, `Captura de nunca rastreadas` = round(captura, 3),
                        `VPP entre priorizadas` = round(ppv, 3)) |> arrange(Modelo, `Fração priorizada`)
add("T6a_Curva_decisao", t6a, "Texto principal", "Análise de curva de decisão (previsões da validação entre países, ponderadas)", "Tabela 5; Figura 8", "08_curva_decisao_resumo.csv")
add("T6b_Captura_topo_risco", t6b, "Texto principal", "Proporção das nunca rastreadas captada ao priorizar 10, 20 e 30% de maior risco", "Texto", "08_captura_topo_risco.csv")
add("T6c_Classificacao_limiares", lê("08_classificacao_limiares") |> mutate(Modelo = mod_nome(modelo), .before = 1) |> select(-modelo), "Texto principal",
    "Sensibilidade, especificidade, VPP e VPN em limiares de referência", "Material suplementar", "08_classificacao_limiares.csv")

# T7: equidade (modelo elastic net, previsões da validação entre países)
eq <- lê("08_equidade_subgrupos")
t7 <- eq |> filter(modelo == "glmnet") |>
  transmute(Subgrupo = subgrupo, Nível = nivel, n, `Rastreadas (n)` = n_rastreadas, `Nunca rastreada (%)` = round(100 * prevalencia, 1),
            `AUROC (IC 95%)` = ic(auroc, auroc_inf, auroc_sup), `O/E (IC 95%)` = ic(oe, oe_inf, oe_sup, 2),
            `Inclinação` = round(inclinacao, 2), Sensibilidade = round(sensibilidade, 3), Especificidade = round(especificidade, 3),
            `Limiar` = limiar_sens, `Previsões` = previsoes)
add("T7_Equidade", t7, "Texto principal", "Desempenho por riqueza, residência, escolaridade, faixa etária, país e HIV (elastic net)", "Figura 9; Tabela suplementar", "08_equidade_subgrupos.csv")

# T8: modelo parcimonioso
add("T8_Parcimonioso_OR", lê("09_parcimonioso_or") |> transmute(Preditor = variavel, Termo = termo, OR = round(or, 3),
      `IC 95% inferior` = round(ic_inf, 3), `IC 95% superior` = round(ic_sup, 3)), "Texto principal",
    "Odds ratio do modelo parcimonioso (oito preditores), ajuste no conjunto completo", "Tabela 6", "09_parcimonioso_or.csv")

# T9: importância SHAP
add("T9_SHAP_importancia", lê("09_shap_importancia_global") |> left_join(select(lê("09_shap_estabilidade_postos"), variavel, posto_mediano, posto_min, posto_max, pct_top10), by = "variavel") |>
      transmute(Posto = ordem, Preditor = rotulo, `Média do |SHAP|` = round(media_abs_shap, 3), `Posto mediano nas partições` = posto_mediano,
                `Posto mínimo` = posto_min, `Posto máximo` = posto_max, `% das partições no top 10` = round(pct_top10, 0)),
    "Texto principal", "Importância global por SHAP (XGBoost) e estabilidade da ordenação nas partições da validação cruzada", "Figura 10", "09_shap_importancia_global.csv; 09_shap_estabilidade_postos.csv")

# Suplemento
sens <- lê("10_sensibilidade")
# cenário adicional (auditoria de nov/2026): sem seguro de saúde, ausente para todo o Quênia (10b_sensibilidade_adicional.R)
sens_b <- lê("10b_sens_cv_medidas_globais") |> filter(cenario == "Sem seguro_saude") |>
  filter(medida %in% c("n_pos", "n_neg", "auroc", "auprc", "brier_escalonado", "intercepto", "inclinacao", "oe", "ici")) |>
  select(modelo, medida, estimativa) |> tidyr::pivot_wider(names_from = medida, values_from = estimativa) |>
  mutate(cenario = "Sem seguro de saúde (ausente no Quênia)", .before = 1)
ordem <- unique(sens$cenario); ordem <- append(ordem, "Sem seguro de saúde (ausente no Quênia)", after = which(ordem == "Só preditores individuais"))
sens <- bind_rows(sens, sens_b) |> arrange(match(cenario, ordem)) |> mutate(Modelo = mod_nome(modelo))
add("S1_Sensibilidade", sens |> transmute(Cenário = cenario, Modelo, `Positivos (n)` = n_pos, `Negativos (n)` = n_neg,
      AUROC = round(auroc, 3), AUPRC = round(auprc, 3), `Brier escalonado` = round(brier_escalonado, 3),
      Intercepto = round(intercepto, 3), Inclinação = round(inclinacao, 3), `O/E` = round(oe, 3), ICI = round(ici, 4)),
    "Suplemento", "Análises de sensibilidade (validação cruzada)", "Tabela S1", "10_sensibilidade.csv")
cv2 <- lê("11_sec_cv_medidas_globais") |> filter(medida %in% names(ROT_MEDIDA)) |>
  mutate(Modelo = mod_nome(modelo), v = ic(estimativa, ic_inf, ic_sup), Medida = ROT_MEDIDA[medida])
add("S2_Secundario_CV", cv2 |> select(Modelo, Medida, v) |> tidyr::pivot_wider(names_from = Medida, values_from = v) |> arrange(Modelo),
    "Suplemento", "Desfecho secundário (oportunidade perdida): validação cruzada", "Tabela S2", "11_sec_cv_medidas_globais.csv")
loco2 <- lê("11_sec_loco_metanalise") |> filter(medida %in% c("auroc", "inclinacao", "intercepto", "oe", "brier")) |>
  transmute(Conjunto = ifelse(excluiu_paises_com_ressalva, "Sem RD Congo", "13 países"), Modelo = mod_nome(modelo), Medida = ROT_MEDIDA[medida],
            Países = k, `Estimativa combinada (IC 95%)` = ic(estimativa, ic_inf, ic_sup, 2),
            `Intervalo de predição 95%` = sprintf("%s a %s", f1(ip_inf, 2), f1(ip_sup, 2)), `I2 (%)` = round(i2, 1)) |>
  arrange(desc(Conjunto == "13 países"), Modelo, Medida)
add("S3_Secundario_entre_paises", loco2, "Suplemento", "Desfecho secundário: validação entre países, metanálise", "Tabela S3", "11_sec_loco_metanalise.csv")
add("S4_Riley", lê("05_tamanho_amostra_riley"), "Suplemento", "Tamanho de amostra mínimo (critérios de Riley) e amostra disponível", "Métodos", "05_tamanho_amostra_riley.csv")
add("S5_Acuracia_F1", lê("06_suplemento_acuracia_f1"), "Suplemento", "Acurácia e F1, apenas para comparação com a literatura", "Tabela S5", "06_suplemento_acuracia_f1.csv")
add("S6_Prevalencia_subgrupos", lê("04_prevalencia_por_subgrupo"), "Suplemento", "Prevalência de nunca rastreio por subgrupo (peso populacional)", "Figura 3", "04_prevalencia_por_subgrupo.csv")
add("S7_Desigualdades_pais", lê("04_desigualdades_pais"), "Suplemento", "Diferenças absolutas (pontos percentuais) por riqueza, escolaridade e residência, por país", "Figura 5", "04_desigualdades_pais.csv")
add("S8_Ausentes_preditores", lê("04_ausentes_preditores_wide"), "Suplemento", "Dados ausentes por preditor e país, n (%)", "Figura S, métodos", "04_ausentes_preditores_wide.csv")
add("S9_Oportunidade_perdida", lê("04_prevalencia_oportunidade_perdida_pais"), "Suplemento", "Prevalência da oportunidade perdida por país", "Resultados, desfecho secundário", "04_prevalencia_oportunidade_perdida_pais.csv")
add("S10_Coef_elastic_net", lê("09_glmnet_coeficientes"), "Suplemento", "Coeficientes e odds ratio do elastic net final", "Material suplementar", "09_glmnet_coeficientes.csv")

# S11: AUROC agrupada x AUROC dentro do país, e sensibilidades da validação entre países (10b_sensibilidade_adicional.R)
tA <- lê("10b_auroc_agrupada_vs_dentro_pais")
mP <- lê("07_loco_metanalise") |> filter(!excluiu_paises_com_ressalva, medida %in% c("auroc", "inclinacao", "oe"))
mS <- lê("10b_sens_loco_metanalise") |> filter(medida %in% c("auroc", "inclinacao", "oe"))
cvS <- lê("10b_sens_cv_glmnet")
res_s11 <- function(cen, mod, a_cv, d_cv, a_lo, d_lo, m) {
  g <- function(me) m[m$medida == me, ]
  tibble(Cenário = cen, Modelo = mod_nome(mod), `AUROC agrupada (validação cruzada)` = round(a_cv, 3),
         `AUROC média dentro do país (validação cruzada)` = round(d_cv, 3), `AUROC agrupada (entre países)` = round(a_lo, 3),
         `AUROC média dentro do país (entre países)` = round(d_lo, 3),
         `AUROC metanalítica (IC 95%)` = ic(g("auroc")$estimativa, g("auroc")$ic_inf, g("auroc")$ic_sup),
         `Inclinação combinada` = round(g("inclinacao")$estimativa, 2), `O/E combinada` = round(g("oe")$estimativa, 2))
}
s11 <- bind_rows(
  purrr::pmap_dfr(tA, function(modelo, auroc_agrupada_cv, auroc_agrupada_loco, auroc_dentro_pais_cv, auroc_dentro_pais_loco)
    res_s11("Principal", modelo, auroc_agrupada_cv, auroc_dentro_pais_cv, auroc_agrupada_loco, auroc_dentro_pais_loco, mP[mP$modelo == modelo, ])),
  purrr::map_dfr(names(c("Sem seguro_saude" = 1, "Pesos iguais por país no treino" = 1)), function(cen) {
    m <- mS[mS$cenario == cen, ]; cv <- cvS[cvS$cenario == cen, ]
    res_s11(c("Sem seguro_saude" = "Sem seguro de saúde (ausente no Quênia)", "Pesos iguais por país no treino" = "Pesos iguais por país no treino")[[cen]],
            "glmnet", cv$auroc_agrupada_cv, cv$auroc_dentro_pais_cv, m$auroc_agrupada_loco[1], m$auroc_dentro_pais_loco[1], m)
  }))
add("S11_AUROC_agrupada_vs_intrapais", s11, "Suplemento", "AUROC agrupada e AUROC média dentro do país, na validação cruzada e na validação entre países, e sensibilidades da validação entre países", "Tabela S11", "10b_auroc_agrupada_vs_dentro_pais.csv; 10b_sens_loco_metanalise.csv; 10b_sens_cv_glmnet.csv")

# ---- Abas x_: todos os CSV ----------------------------------------------------
arqs <- sort(list.files(DIR_TAB, pattern = "\\.csv$", full.names = TRUE))
brutas <- lapply(arqs, function(a) {
  d <- read.csv(a, check.names = FALSE)
  d[] <- lapply(d, function(x) if (is.numeric(x)) signif(x, 6) else x)
  d
})
nm_br <- make.unique(substr(paste0("x_", sub("\\.csv$", "", basename(arqs))), 1, 31), sep = "_")
names(brutas) <- nm_br
leia_br <- data.frame(aba = nm_br, grupo = "Tabela bruta", conteudo = basename(arqs),
                      uso_no_manuscrito = "—", origem = basename(arqs))

leia <- bind_rows(bind_rows(unname(info)), leia_br)
leia$proveniencia <- paste0("output/proveniencia/3.output__tabelas__", leia$origem, ".txt")
leia$proveniencia[leia$grupo != "Tabela bruta"] <- "ver o CSV de origem"
todas <- c(list(LEIA_ME = leia), abas, brutas)
stopifnot(!anyDuplicated(names(todas)), all(nchar(names(todas)) <= 31))

# ---- Gravação com formatação ---------------------------------------------------
wb <- createWorkbook()
est_cab  <- createStyle(textDecoration = "bold", fgFill = "#DCE6F1", border = "bottom", wrapText = TRUE, valign = "top")
est_texto <- createStyle(wrapText = TRUE, valign = "top")
for (nm in names(todas)) {
  addWorksheet(wb, nm, tabColour = switch(substr(nm, 1, 1), L = "#7F7F7F", T = "#0072B2", S = "#009E73", x = "#BFBFBF"))
  d <- as.data.frame(todas[[nm]])
  writeData(wb, nm, d, headerStyle = est_cab)
  freezePane(wb, nm, firstRow = TRUE)
  larg <- vapply(seq_along(d), function(j) {
    m <- max(nchar(c(names(d)[j], as.character(head(d[[j]], 200)))), na.rm = TRUE)
    min(max(m + 2, 8), if (nm == "LEIA_ME") 60 else 45)
  }, numeric(1))
  setColWidths(wb, nm, cols = seq_along(d), widths = larg)
  if (nm == "LEIA_ME") addStyle(wb, nm, est_texto, rows = 2:(nrow(d) + 1), cols = seq_along(d), gridExpand = TRUE)
}
# links do índice para as abas (o texto da célula continua sendo o nome da aba)
lk <- sprintf("#'%s'!A1", leia$aba); names(lk) <- leia$aba; class(lk) <- "hyperlink"
writeData(wb, "LEIA_ME", lk, startRow = 2, startCol = 1)
saveWorkbook(wb, file.path(DIR_OUT, "07_resultados_rastreio_colo.xlsx"), overwrite = TRUE)
message("Planilha gravada: ", length(abas), " abas T/S e ", length(brutas), " abas brutas.")

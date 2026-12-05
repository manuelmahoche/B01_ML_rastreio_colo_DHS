# =============================================================================
# 08_decisao_equidade.R | curva de decisão, captura no topo do risco e
# desempenho por subgrupo. Usa as previsões da validação entre países (LOCO),
# que imitam a aplicação a um país novo; a CV interna entra como comparação.
# =============================================================================
source(here::here("R", "00_config.R"))

base <- arrow::read_parquet(file.path(DIR_DERIV, "base_analitica_pesos.parquet"))
an <- base_analitica(base, "primario")
loco <- arrow::read_parquet(file.path(DIR_MOD, "07_previsoes_loco.parquet"))
cvp  <- arrow::read_parquet(file.path(DIR_MOD, "06_previsoes_cv.parquet"))

# Medidas agregadas entre países usam o peso do esquema principal
loco$w_agregado <- an$w_treino[loco$linha]

# ---- Curva de decisão (agregada e por país) ---------------------------------
dca <- loco |>
  group_by(modelo) |>
  group_modify(~ beneficio_liquido(.x$y, .x$p, .x$w_agregado)) |>
  ungroup()
write.csv(dca, file.path(DIR_TAB, "08_curva_decisao_loco.csv"), row.names = FALSE)

dca_pais <- loco |>
  group_by(modelo, pais_fora) |>
  group_modify(~ beneficio_liquido(.x$y, .x$p, .x$w)) |>
  ungroup()
write.csv(dca_pais, file.path(DIR_TAB, "08_curva_decisao_loco_por_pais.csv"), row.names = FALSE)

# Em que limiares o modelo supera "rastrear todas" e "nenhuma"?
vantagem <- dca |>
  mutate(ganho_sobre_todas = nb_modelo - pmax(nb_todas, nb_nenhuma)) |>
  group_by(modelo) |>
  summarise(limiares_com_ganho = paste(range(limiar[ganho_sobre_todas > 0.001]), collapse = " a "),
            ganho_maximo = max(ganho_sobre_todas),
            limiar_ganho_maximo = limiar[which.max(ganho_sobre_todas)])
write.csv(vantagem, file.path(DIR_TAB, "08_curva_decisao_resumo.csv"), row.names = FALSE)

# Curva de decisão: 14_figuras.R (a partir de 08_curva_decisao_loco.csv)

# ---- Captura das nunca rastreadas no topo do risco --------------------------
captura <- bind_rows(
  loco |> group_by(modelo) |> group_modify(~ captura_topo(.x$y, .x$p, .x$w_agregado)) |>
    ungroup() |> mutate(pais = "Agregado"),
  loco |> group_by(modelo, pais = pais_fora) |> group_modify(~ captura_topo(.x$y, .x$p, .x$w)) |> ungroup())
write.csv(captura, file.path(DIR_TAB, "08_captura_topo_risco.csv"), row.names = FALSE)

# ---- Classificação em limiares de referência --------------------------------
lim_ref <- c(vantagem$limiar_ganho_maximo, 0.80, 0.90) |> unique() |> sort()
classif <- loco |>
  group_by(modelo) |>
  group_modify(function(d, ...) purrr::map_dfr(lim_ref, ~ as_tibble(as.list(classificacao(d$y, d$p, d$w_agregado, .x))))) |>
  ungroup()
write.csv(classif, file.path(DIR_TAB, "08_classificacao_limiares.csv"), row.names = FALSE)

# ---- Equidade: desempenho por subgrupo --------------------------------------
an$faixa_10 <- ifelse(an$idade < 40, "30-39", "40-49")
subgrupos <- c("riqueza", "residencia", "escolaridade", "faixa_10", "pais", "hiv_status")
lim_sens <- 0.80   # limiar para sensibilidade por subgrupo (ajustar após a DCA)

equidade <- function(prev, rotulo) {
  for (s in subgrupos) prev[[s]] <- as.character(an[[s]][prev$linha])
  purrr::map_dfr(subgrupos, function(s) {
    prev |>
      filter(!is.na(.data[[s]]), .data[[s]] != "ausente") |>
      group_by(modelo, nivel = as.character(.data[[s]])) |>
      filter(sum(y == 1) >= 10, sum(y == 0) >= 10) |>
      group_modify(function(d, ...) {
        m <- medidas(d$y, d$p, d$w_eq, com_ici = FALSE)
        ic <- boot_medidas(d$y, d$p, d$w_eq, d$conglom, B = min(BOOT_IC, 200))
        cl <- classificacao(d$y, d$p, d$w_eq, lim_sens)
        tibble(n = m["n"], n_rastreadas = m["n_neg"], prevalencia = m["prevalencia"],
               auroc = m["auroc"], auroc_inf = ic["auroc", 1], auroc_sup = ic["auroc", 2],
               oe = m["oe"], oe_inf = ic["oe", 1], oe_sup = ic["oe", 2],
               inclinacao = m["inclinacao"], sensibilidade = cl["sensibilidade"],
               especificidade = cl["especificidade"])
      }) |>
      ungroup() |>
      mutate(subgrupo = s, .before = 1)
  }) |> mutate(previsoes = rotulo, limiar_sens = lim_sens)
}

loco$w_eq <- an$w_treino[loco$linha]
cvp_m <- cvp |> mutate(w_eq = w)
eq <- bind_rows(equidade(loco, "LOCO"), equidade(cvp_m, "CV interna"))
write.csv(eq, file.path(DIR_TAB, "08_equidade_subgrupos.csv"), row.names = FALSE)

# Figura de equidade: 14_figuras.R (a partir de 08_equidade_subgrupos.csv)

print(vantagem)

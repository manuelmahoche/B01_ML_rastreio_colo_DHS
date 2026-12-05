# =============================================================================
# 10b_sensibilidade_adicional.R | auditoria de novembro de 2026
#  A. AUROC AGRUPADA (todos os países juntos) vs AUROC DENTRO DO PAÍS, na validação
#     cruzada e na validação por país deixado de fora (a partir das previsões salvas).
#     Mostra que a queda de 0,80 para 0,70 compara métricas diferentes.
#  B. Sem `seguro_saude` (100% ausente no Quênia: vira indicador de país na CV).
#  C. Validação por país deixado de fora com PESOS IGUAIS POR PAÍS no treino
#     (o peso populacional dá 49% do peso a Nigéria + RD Congo).
# Apenas elastic net (glmnet, grade completa de alpha) nos cenários B e C.
# Saídas: output/tabelas/10b_*.csv
# =============================================================================
source(here::here("R", "00_config.R"))

base <- arrow::read_parquet(file.path(DIR_DERIV, "base_analitica_pesos.parquet"))
an <- base_analitica(base, "primario")
preds <- preditores_para("primario")

# ---- A. agrupada vs dentro do país (previsões salvas) -------------------------
cv <- arrow::read_parquet(file.path(DIR_MOD, "06_previsoes_cv.parquet"))
lo <- arrow::read_parquet(file.path(DIR_MOD, "07_previsoes_loco.parquet")) |>
  mutate(w_pool = an$w_treino[linha], pais = an$pais[linha])
dentro <- function(d, pais, w) {
  d |> mutate(.g = .data[[pais]]) |> group_by(.g) |>
    summarise(a = auc_w(y, p, .data[[w]]), .groups = "drop") |> pull(a)
}
tabA <- purrr::map_dfr(unique(cv$modelo), function(m) {
  c1 <- filter(cv, modelo == m); l1 <- filter(lo, modelo == m)
  tibble(modelo = m,
         auroc_agrupada_cv = auc_w(c1$y, c1$p, c1$w),
         auroc_agrupada_loco = auc_w(l1$y, l1$p, l1$w_pool),
         auroc_dentro_pais_cv = mean(dentro(c1, "pais", "w")),
         auroc_dentro_pais_loco = mean(dentro(l1, "pais", "w")))
})
write.csv(tabA, file.path(DIR_TAB, "10b_auroc_agrupada_vs_dentro_pais.csv"), row.names = FALSE)

# ---- B e C. cenários com elastic net -----------------------------------------
cenarios <- list(
  list(nome = "Principal (referência)",           preds = preds,                         peso = "w_treino"),
  list(nome = "Sem seguro_saude",                 preds = setdiff(preds, "seguro_saude"), peso = "w_treino"),
  list(nome = "Pesos iguais por país no treino",  preds = preds,                         peso = "w_igual_pais"))

res_meta <- list(); res_pais <- list(); res_cv <- list(); res_cvg <- list()
for (cn in cenarios) {
  message("== ", cn$nome)
  # CV agrupada (1 repetição; os cenários são comparados entre si nas mesmas condições)
  cv1 <- rodar_cv(an, cn$preds, "glmnet", peso = cn$peso, repeticoes = 1, rotulo = cn$nome)
  r <- resumir_cv(an, cv1, B = 0)
  res_cvg[[cn$nome]] <- r$global |> mutate(cenario = cn$nome, n = nrow(an), .before = 1)
  res_cv[[cn$nome]] <- tibble(cenario = cn$nome,
    auroc_agrupada_cv = r$global$estimativa[r$global$medida == "auroc"],
    auroc_dentro_pais_cv = mean(dentro(r$oof, "pais", "w")))
  # LOCO
  l <- rodar_loco(an, cn$preds, "glmnet", peso = cn$peso, rotulo = cn$nome)
  pp <- medidas_loco(l)
  res_pais[[cn$nome]] <- pp |> mutate(cenario = cn$nome, .before = 1)
  res_meta[[cn$nome]] <- meta_loco(pp) |> mutate(cenario = cn$nome) |>
    mutate(auroc_agrupada_loco = auc_w(l$y, l$p, an$w_treino[l$linha]),
           auroc_dentro_pais_loco = mean(dentro(mutate(l, pais = an$pais[linha]), "pais", "w")))
}
write.csv(bind_rows(res_cv), file.path(DIR_TAB, "10b_sens_cv_glmnet.csv"), row.names = FALSE)
write.csv(bind_rows(res_cvg), file.path(DIR_TAB, "10b_sens_cv_medidas_globais.csv"), row.names = FALSE)
write.csv(bind_rows(res_pais), file.path(DIR_TAB, "10b_sens_loco_por_pais.csv"), row.names = FALSE)
write.csv(bind_rows(res_meta), file.path(DIR_TAB, "10b_sens_loco_metanalise.csv"), row.names = FALSE)

cat("\n== A ==\n"); print(mutate(tabA, across(where(is.numeric), ~ round(.x, 3))))
cat("\n== CV ==\n"); print(mutate(bind_rows(res_cv), across(where(is.numeric), ~ round(.x, 3))))
cat("\n== LOCO (metanálise) ==\n")
print(bind_rows(res_meta) |> filter(medida %in% c("auroc", "inclinacao")) |>
        select(cenario, medida, k, estimativa, ic_inf, ic_sup, ip_inf, ip_sup, i2, auroc_agrupada_loco, auroc_dentro_pais_loco) |>
        mutate(across(where(is.numeric), ~ round(.x, 3))), n = 50)

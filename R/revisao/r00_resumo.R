# r00_resumo.R | leitura das previsões em cache e medidas no formato das tabelas
le_pred <- function(cenario, validacao, modelo = NULL) {
  pad <- paste0("^", validacao, "_", cenario, "_", if (is.null(modelo)) "[a-z]+" else modelo, "_([A-Z]{2}|[0-9]+_[0-9]+)\\.rds$")
  f <- list.files(file.path(DIR_MOD, "cache"), pattern = pad, full.names = TRUE)
  stopifnot(length(f) > 0)
  bind_rows(lapply(f, function(a) readRDS(a)$pred))
}
le_hiper <- function(cenario, validacao) {
  pad <- paste0("^", validacao, "_", cenario, "_[a-z]+_([A-Z]{2}|[0-9]+_[0-9]+)\\.rds$")
  bind_rows(lapply(list.files(file.path(DIR_MOD, "cache"), pattern = pad, full.names = TRUE), function(a) readRDS(a)$hiper))
}
dados_de <- function(cenario) {
  base <- arrow::read_parquet(file.path(DIR_DERIV, "base_analitica_pesos.parquet"))
  an <- base_analitica(base, "primario")
  if (cenario == "sem_CD") an <- droplevels(filter(an, pais != "CD")) |> mutate(w_treino = w_treino / mean(w_treino))
  an
}
# previsão fora da partição: média entre repetições (como em resumir_cv)
oof_de <- function(pred, an) pred |>
  group_by(cenario, modelo, linha) |> summarise(p = mean(p), .groups = "drop") |>
  mutate(y = an$nunca_rastreada[linha], w = an$w_treino[linha], conglom = an$conglom[linha], pais = an$pais[linha])
loco_de <- function(pred, an) pred |>
  mutate(y = an$nunca_rastreada[linha], w = an$w_dhs[linha], w_pool = an$w_treino[linha],
         conglom = an$conglom[linha], pais = an$pais[linha])

dentro_pais <- function(d, w) mean(vapply(split(d, droplevels(d$pais)), function(z) auc_w(z$y, z$p, z[[w]]), 0))

# uma linha por modelo: validação cruzada
linha_cv <- function(oof) oof |> group_by(cenario, modelo) |>
  group_modify(function(d, ...) {
    m <- medidas(d$y, d$p, d$w, com_ici = FALSE)
    tibble(auroc_agrupada = m[["auroc"]], auroc_dentro_pais = dentro_pais(d, "w"),
           inclinacao = m[["inclinacao"]], oe = m[["oe"]], brier = m[["brier"]], brier_escalonado = m[["brier_escalonado"]])
  }) |> ungroup()

# uma linha por modelo: validação entre países (agregada e metanálise)
linha_loco <- function(lo, com_ici = TRUE) {
  agg <- lo |> group_by(cenario, modelo) |> group_modify(function(d, ...) {
    m <- medidas(d$y, d$p, d$w_pool, com_ici = FALSE)
    tibble(auroc_agrupada = m[["auroc"]], auroc_dentro_pais = dentro_pais(d, "w"),
           inclinacao_agrupada = m[["inclinacao"]], oe_agrupada = m[["oe"]],
           brier = m[["brier"]], brier_escalonado = m[["brier_escalonado"]])
  }) |> ungroup()
  pp <- medidas_loco(mutate(lo, pais_fora = as.character(pais_fora)), com_ici = com_ici)
  me <- meta_loco(pp)
  fmt <- me |> select(cenario, modelo, medida, estimativa, ic_inf, ic_sup, ip_inf, ip_sup, i2) |>
    tidyr::pivot_wider(names_from = medida, values_from = c(estimativa, ic_inf, ic_sup, ip_inf, ip_sup, i2), names_glue = "meta_{medida}_{.value}")
  list(linha = left_join(agg, fmt, by = c("cenario", "modelo")), por_pais = pp, meta = me)
}
salvar <- function(x, nome) { write.csv(x, file.path(DIR_OUT, "revisao", nome), row.names = FALSE); invisible(x) }

# =============================================================================
# 10_sensibilidade.R | análises de sensibilidade pré-especificadas
# Cada cenário é avaliado por CV agrupada (1 repetição) com os modelos em
# MODELOS_SENS. Resultado: AUROC, calibração e Brier por cenário.
# =============================================================================
source(here::here("R", "00_config.R"))

base <- arrow::read_parquet(file.path(DIR_DERIV, "base_analitica_pesos.parquet"))
an <- base_analitica(base, "primario")
preds <- preditores_para("primario")
MODELOS_SENS <- intersect(c("glmnet", "xgboost"), MODELOS)

paises_ressalva <- an |> group_by(pais) |> summarise(r = sum(nunca_rastreada == 0)) |>
  filter(r < MIN_RASTREADAS) |> pull(pais) |> as.character()

# variáveis com categoria "ausente" (para a análise de casos completos)
tem_ausente <- function(d) {
  rowSums(sapply(preds[vapply(d[preds], is.factor, logical(1))], function(v) d[[v]] == "ausente")) > 0
}

cenarios <- list(
  list(nome = "Principal (referência)", dados = an, preds = preds, peso = "w_treino"),
  list(nome = "Idade 25-49", dados = base_analitica(base, "primario", idade_min = 25), preds = preds, peso = "w_treino"),
  list(nome = "Pesos iguais por país", dados = an, preds = preds, peso = "w_igual_pais"),
  list(nome = "Sem pesos", dados = an, preds = preds, peso = "w_nenhum"),
  list(nome = "Só preditores individuais", dados = an, preds = intersect(preds, PRED_INDIVIDUAIS), peso = "w_treino"),
  list(nome = "Com indicador de país", dados = an, preds = c(preds, "pais"), peso = "w_treino"),
  list(nome = "Casos completos", dados = an[!tem_ausente(an), ], preds = preds, peso = "w_treino"),
  list(nome = paste0("Sem países com < ", MIN_RASTREADAS, " rastreadas"),
       dados = droplevels(filter(an, !pais %in% paises_ressalva)), preds = preds, peso = "w_treino"),
  list(nome = "Pesos de classe", dados = an |>
         mutate(w_classe = w_treino * ifelse(nunca_rastreada == 1,
                                             sum(w_treino[nunca_rastreada == 0]) / sum(w_treino[nunca_rastreada == 1]), 1)),
       preds = preds, peso = "w_classe")
)

res <- purrr::map_dfr(cenarios, function(cn) {
  message("Cenário: ", cn$nome)
  d <- cn$dados |> mutate(w_treino = w_treino / mean(w_treino))
  cv <- rodar_cv(d, cn$preds, MODELOS_SENS, peso = cn$peso, repeticoes = 1, rotulo = cn$nome)
  # avaliação sempre com o peso principal, para comparar cenários na mesma escala
  r <- resumir_cv(d, cv, peso_avaliacao = "w_treino", B = 0)
  r$global |> mutate(n = nrow(d))
})

# Intercepto aleatório por país (lme4), se disponível. Usa as variáveis do
# modelo parcimonioso final (09) quando existem, para evitar matriz deficiente.
arq_fin <- file.path(DIR_MOD, "09_modelos_finais.rds")
vars_re <- if (file.exists(arq_fin)) readRDS(arq_fin)$parcimonioso$vars else intersect(preds, PRED_INDIVIDUAIS)
if (TEM["lme4"]) tryCatch({
  message("Cenário: intercepto aleatório por país")
  fold <- folds_grupo(an$conglom, CV_PARTICOES)
  p <- numeric(nrow(an))
  for (k in seq_len(CV_PARTICOES)) {
    tr <- an[fold != k, ]; tr$w_treino_fold <- tr$w_treino / mean(tr$w_treino)
    obj <- ajustar_modelo("glm_pais", tr, vars_re, peso = "w_treino_fold")
    p[fold == k] <- as.numeric(predict(obj$fit, an[fold == k, ], type = "response", re.form = NULL, allow.new.levels = TRUE))
  }
  m <- medidas(an$nunca_rastreada, p, an$w_treino)
  res <- bind_rows(res, tibble(cenario = "Intercepto aleatório por país (efeitos individuais)", modelo = "glmer",
                               medida = names(m), estimativa = as.numeric(m), n = nrow(an)))
}, error = function(e) message("Cenário com intercepto aleatório não convergiu: ", conditionMessage(e)))

tab <- res |>
  filter(medida %in% c("n_pos", "n_neg", "auroc", "auprc", "brier_escalonado", "intercepto", "inclinacao", "oe", "ici")) |>
  select(cenario, modelo, medida, estimativa) |>
  pivot_wider(names_from = medida, values_from = estimativa)
write.csv(tab, file.path(DIR_TAB, "10_sensibilidade.csv"), row.names = FALSE)
print(mutate(tab, across(where(is.numeric), ~ round(.x, 3))), n = 100)

# =============================================================================
# 09_interpretacao.R | modelos finais (toda a base) e importância preditiva
#  - xgboost: valores SHAP exatos (TreeSHAP nativo) agregados por variável
#  - glmnet: coeficientes; parcimonioso: OR e frequência de seleção
#  - estabilidade da ordenação SHAP entre as partições da CV (script 06)
# A importância é PREDITIVA: não indica efeito causal nem onde intervir.
# =============================================================================
source(here::here("R", "00_config.R"))

base <- arrow::read_parquet(file.path(DIR_DERIV, "base_analitica_pesos.parquet"))
an <- base_analitica(base, "primario")
preds <- preditores_para("primario")
rot <- function(v) ifelse(v %in% names(ROTULOS), ROTULOS[v], v)

finais <- list()
for (m in MODELOS) {
  message("Ajustando modelo final: ", m)
  finais[[m]] <- ajustar_modelo(m, an, if (m == "parcimonioso") intersect(preds, PRED_INDIVIDUAIS) else preds,
                                peso = "w_treino", boot_parc = PARC_BOOT)
}
saveRDS(finais, file.path(DIR_MOD, "09_modelos_finais.rds"))

# ---- Parcimonioso: OR e estabilidade ----------------------------------------
if ("parcimonioso" %in% names(finais)) {
  pc <- finais$parcimonioso
  write.csv(pc$estabilidade, file.path(DIR_TAB, "09_parcimonioso_frequencia_selecao.csv"), row.names = FALSE)
  # erros-padrão robustos por conglomerado não estão em glm.fit: refaz com survey
  des <- pc$des
  X <- as.data.frame(aplicar_desenho(des, an)); X$y <- an$nunca_rastreada
  X$conglom <- an$conglom; X$estrato <- paste(an$estrato); X$w <- an$w_treino
  ds <- survey::svydesign(ids = ~conglom, strata = ~estrato, weights = ~w, data = X, nest = TRUE)
  termos <- setdiff(names(X), c("y", "conglom", "estrato", "w"))
  f <- survey::svyglm(as.formula(paste("y ~", paste(sprintf("`%s`", termos), collapse = " + "))),
                      design = ds, family = quasibinomial())
  ci <- suppressMessages(confint(f))
  or <- tibble(termo = gsub("`", "", names(coef(f))), or = exp(coef(f)),
               ic_inf = exp(ci[, 1]), ic_sup = exp(ci[, 2])) |>
    mutate(variavel = rot(variavel_origem(termo)), .before = 1)
  write.csv(or, file.path(DIR_TAB, "09_parcimonioso_or.csv"), row.names = FALSE)
}

# ---- glmnet: coeficientes ---------------------------------------------------
if ("glmnet" %in% names(finais)) {
  b <- as.matrix(coef(finais$glmnet$fit, s = "lambda.min"))
  write.csv(tibble(termo = rownames(b), coef = b[, 1], or = exp(b[, 1])) |> filter(coef != 0),
            file.path(DIR_TAB, "09_glmnet_coeficientes.csv"), row.names = FALSE)
}

# ---- SHAP (xgboost) ---------------------------------------------------------
if ("xgboost" %in% names(finais)) {
  obj <- finais$xgboost
  set.seed(SEMENTE)
  idx <- unlist(lapply(split(seq_len(nrow(an)), an$pais), function(i) sample(i, min(length(i), 600))))
  X <- aplicar_desenho(obj$des, an[idx, ])
  s <- predict(obj$fit, xgboost::xgb.DMatrix(X), predcontrib = TRUE)
  s <- s[, !colnames(s) %in% c("BIAS", "(Intercept)"), drop = FALSE]
  orig <- variavel_origem(colnames(s))
  S <- sapply(unique(orig), function(v) rowSums(s[, orig == v, drop = FALSE]))
  w <- an$w_dhs[idx]

  imp <- tibble(variavel = colnames(S), media_abs_shap = colSums(abs(S) * w) / sum(w)) |>
    arrange(desc(media_abs_shap)) |> mutate(rotulo = rot(variavel), ordem = row_number())
  write.csv(imp, file.path(DIR_TAB, "09_shap_importancia_global.csv"), row.names = FALSE)

  # dependência: valor da variável x SHAP, para as 6 mais importantes
  top <- head(imp$variavel, 6)
  dep <- purrr::map_dfr(top, function(v) {
    x <- an[[v]][idx]
    tibble(variavel = rot(v), valor = if (is.numeric(x)) as.character(round(x, 2)) else as.character(x),
           valor_num = if (is.numeric(x)) x else NA_real_, shap = S[, v])
  })
  # amostra de valores SHAP para as figuras de dependência (14_figuras.R)
  arrow::write_parquet(dep, file.path(DIR_MOD, "09_shap_amostra.parquet"))

  # estabilidade da ordenação entre partições da CV
  arq_f <- file.path(DIR_TAB, "06_cv_shap_por_particao.csv")
  if (file.exists(arq_f)) {
    sf <- read.csv(arq_f) |>
      group_by(repeticao, particao) |>
      mutate(posto = rank(-media_abs_shap)) |>
      ungroup()
    est <- sf |>
      group_by(variavel) |>
      summarise(posto_mediano = median(posto), posto_min = min(posto), posto_max = max(posto),
                pct_top10 = 100 * mean(posto <= 10)) |>
      arrange(posto_mediano) |>
      mutate(rotulo = rot(variavel))
    write.csv(est, file.path(DIR_TAB, "09_shap_estabilidade_postos.csv"), row.names = FALSE)
  }
}
message("Interpretação concluída.")

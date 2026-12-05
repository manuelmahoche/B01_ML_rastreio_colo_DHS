# =============================================================================
# 09b_boruta_selecao.R | robustez da seleção do modelo parcimonioso (Boruta)
# -----------------------------------------------------------------------------
# Sugestão de revisão interna: usar Boruta para estabelecer um ponto de
# corte de variáveis relevantes (importância acima da variabilidade aleatória,
# via "shadow features"), com o LightGBM — o algoritmo de melhor desempenho —
# como motor de importância.
#
# Objetivo: NÃO substitui o parcimonioso logístico (09_interpretacao.R), que
# segue como entregável interpretável (ORs, Tabela 6). Este script é uma
# ANÁLISE DE ROBUSTEZ: a lista parcimoniosa muda conforme o método de seleção?
#
# Desenho: só preditores individuais (PRED_INDIVIDUAIS), o mesmo universo do
# parcimonioso. Boruta decide por VARIÁVEL (cada variável = 1 coluna; as dummies
# são agregadas dentro do motor de importância). Pesos de importância w_treino
# entram no ajuste. Limitação: o Boruta não reamostra por conglomerado como o
# resto do pipeline — é uma triagem de relevância, não inferência.
# =============================================================================
# NOTA: reescrito em 05/12/2026 porque o original não estava disponível neste
# computador. Cabeçalho, parâmetros e saídas seguem o registo do original.
# =============================================================================
source(here::here("R", "00_config.R"))

stopifnot(TEM["lightgbm"], requireNamespace("Boruta", quietly = TRUE))
set.seed(SEMENTE)

base <- arrow::read_parquet(file.path(DIR_DERIV, "base_analitica_pesos.parquet"))
an <- base_analitica(base, "primario")
preds <- intersect(preditores_para("primario"), PRED_INDIVIDUAIS)
rot <- function(v) ifelse(v %in% names(ROTULOS), ROTULOS[v], v)

X_df <- as.data.frame(an[preds])
for (v in preds) if (is.character(X_df[[v]])) X_df[[v]] <- factor(X_df[[v]])
y  <- factor(an$nunca_rastreada, levels = c(0, 1))
wv <- an$w_treino / mean(an$w_treino)
message(sprintf("Boruta: %d mulheres, %d preditores individuais, prevalência %.3f",
                nrow(X_df), length(preds), mean(an$nunca_rastreada)))

# ---- Motor de importância LightGBM para o Boruta ----------------------------
# Boruta chama getImp(x, y) a cada iteração; x traz as variáveis reais + as
# "shadow" (cópias permutadas). Converte-se o quadro (com fatores) em matriz
# numérica one-hot, ajusta-se um LightGBM e a importância (ganho) de cada
# coluna original é a soma do ganho das suas dummies. Retorna um vetor alinhado
# a names(x). wv entra como peso de caso (fechamento sobre o vetor global).
getImpLgb <- function(x, y, wv_local = wv,
                      num_leaves = 31L, nrounds = 150L, lr = 0.1, ...) {
  M <- do.call(cbind, lapply(names(x), function(v) {
    z <- x[[v]]
    if (is.factor(z)) {
      m <- vapply(levels(z), function(l) as.numeric(z == l), numeric(length(z)))
      colnames(m) <- paste0(v, "__", levels(z))
      m
    } else matrix(as.numeric(z), ncol = 1, dimnames = list(NULL, v))
  }))
  ds <- lightgbm::lgb.Dataset(M, label = as.integer(as.character(y)), weight = wv_local)
  bst <- lightgbm::lgb.train(
    params = list(objective = "binary", num_leaves = num_leaves, learning_rate = lr,
                  num_threads = N_THREADS, verbosity = -1, seed = SEMENTE),
    data = ds, nrounds = nrounds, verbose = -1)
  imp <- lightgbm::lgb.importance(bst)
  ganho <- tapply(imp$Gain, variavel_origem(imp$Feature), sum)
  out <- setNames(as.numeric(ganho[names(x)]), names(x))
  out[is.na(out)] <- 0
  out
}

# ---- Boruta com motor LightGBM ----------------------------------------------
message("Rodando Boruta (motor LightGBM)...")
bo_lgb <- Boruta::Boruta(x = X_df, y = y, getImp = getImpLgb,
                         maxRuns = 200, doTrace = 1)

# decisão e importância (mediana, mínimo e máximo entre execuções) por variável
resumo_boruta <- function(bo, motor) {
  est <- Boruta::attStats(bo)
  tibble::tibble(variavel = rownames(est),
                 motor = motor,
                 decisao = as.character(est$decision),
                 imp_mediana = est$medianImp, imp_min = est$minImp, imp_max = est$maxImp) |>
    dplyr::arrange(dplyr::desc(imp_mediana)) |>
    dplyr::mutate(posto_boruta = dplyr::row_number(), rotulo = rot(variavel))
}
res_lgb <- resumo_boruta(bo_lgb, "lightgbm")
# Grava já o resultado do LightGBM (motor pedido pelo revisor), antes do ranger.
write.csv(res_lgb, file.path(DIR_TAB, "09b_boruta_lightgbm.csv"), row.names = FALSE)

# ---- Verificação cruzada com ranger (subamostra, rápida) --------------------
# O Boruta com random forest na base inteira é lento; como verificação cruzada,
# uma subamostra de ~25k mantém poder de sobra para a decisão de relevância.
message("Rodando Boruta (motor ranger) numa subamostra para verificação cruzada...")
set.seed(SEMENTE)
sub <- sample.int(nrow(X_df), min(25000, nrow(X_df)))
bo_rf <- Boruta::Boruta(x = X_df[sub, ], y = y[sub], getImp = Boruta::getImpRfZ,
                        case.weights = wv[sub],
                        num.trees = 300, num.threads = N_THREADS,
                        maxRuns = 100, doTrace = 0)
res_rf <- resumo_boruta(bo_rf, "ranger")
write.csv(dplyr::bind_rows(res_lgb, res_rf), file.path(DIR_TAB, "09b_boruta_selecao.csv"), row.names = FALSE)

# ---- Comparação com a seleção por estabilidade do LASSO e com o SHAP --------
lasso <- read.csv(file.path(DIR_TAB, "09_parcimonioso_frequencia_selecao.csv"),
                  stringsAsFactors = FALSE)
parc8 <- head(lasso$variavel, PARC_N_VARS)                  # os 8 do parcimonioso atual
shap <- read.csv(file.path(DIR_TAB, "09_shap_importancia_global.csv"), stringsAsFactors = FALSE)
shap_ind <- shap$variavel[shap$variavel %in% preds]         # ordem do SHAP entre os individuais
freq <- grep("^freq", names(lasso), value = TRUE)[1]

comp <- res_lgb |>
  dplyr::transmute(variavel, rotulo, decisao_lgb = decisao, imp_mediana_lgb = imp_mediana,
                   posto_boruta_lgb = posto_boruta) |>
  dplyr::left_join(dplyr::transmute(res_rf, variavel, decisao_rf = decisao, posto_boruta_rf = posto_boruta),
                   by = "variavel") |>
  dplyr::mutate(freq_lasso = lasso[[freq]][match(variavel, lasso$variavel)],
                posto_lasso = match(variavel, lasso$variavel),
                no_parcimonioso_atual = variavel %in% parc8,
                posto_shap = match(variavel, shap_ind))
write.csv(comp, file.path(DIR_TAB, "09b_boruta_vs_lasso.csv"), row.names = FALSE)

cat("\nTop-8 Boruta/LightGBM vs parcimonioso atual (LASSO):\n")
print(as.data.frame(utils::head(comp[, c("rotulo", "decisao_lgb", "decisao_rf", "posto_boruta_lgb",
                                         "posto_lasso", "no_parcimonioso_atual")], 12)), row.names = FALSE)
top8_boruta <- utils::head(res_lgb$variavel, PARC_N_VARS)
cat(sprintf("\nConcordância top-8 (Boruta/LightGBM ∩ parcimonioso): %d de 8\n",
            length(intersect(top8_boruta, parc8))))

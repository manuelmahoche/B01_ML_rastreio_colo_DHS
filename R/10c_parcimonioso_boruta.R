# =============================================================================
# 10c_parcimonioso_boruta.R | modelo parcimonioso enxugado segundo o Boruta
# -----------------------------------------------------------------------------
# O Boruta (09b) confirmou seis dos oito preditores do parcimonioso como
# relevantes acima do ruído e rejeitou riqueza e parto institucional.
# Pergunta: enxugar o modelo parcimonioso de 8 -> 6 (ou 7, mantendo riqueza)
# muda a discriminação e a calibração? Mesma validação cruzada agrupada do 06.
# =============================================================================
# NOTA: reescrito em 05/12/2026 porque o original não estava disponível neste
# computador. Pergunta, conjuntos de variáveis e colunas seguem o registo.
# =============================================================================
source(here::here("R", "00_config.R"))

base <- arrow::read_parquet(file.path(DIR_DERIV, "base_analitica_pesos.parquet"))
an <- base_analitica(base, "primario")

lasso <- read.csv(file.path(DIR_TAB, "09_parcimonioso_frequencia_selecao.csv"), stringsAsFactors = FALSE)
PARC8   <- head(lasso$variavel, PARC_N_VARS)
BORUTA6 <- c("testou_hiv", "idade", "seguro_saude", "internet_12m", "visitou_us", "contracepcao")
BORUTA7 <- c(BORUTA6, "riqueza")                             # + riqueza (equidade; confirmada pelo RF)
conjuntos <- list(parc8_atual = PARC8, boruta6 = BORUTA6, boruta7 = BORUTA7)

# regressão logística ponderada com variáveis fixas (mesmo desenho do parcimonioso)
logistica <- function(tr, vars) {
  des <- preparar_desenho(tr, vars, splines_idade = TRUE)
  X <- aplicar_desenho(des, tr)
  wv <- tr$w_treino_fold / mean(tr$w_treino_fold)
  fit <- suppressWarnings(glm.fit(cbind(1, X), tr$nunca_rastreada, weights = wv, family = binomial()))
  list(tipo = "parcimonioso", des = des, coef = setNames(fit$coefficients, c("(Intercept)", colnames(X))))
}

avaliar <- function(nome) {
  vars <- conjuntos[[nome]]
  oof <- matrix(NA_real_, nrow(an), CV_REPETICOES)
  for (r in seq_len(CV_REPETICOES)) {
    fold <- folds_grupo(an$conglom, CV_PARTICOES, semente = SEMENTE + r)
    for (k in seq_len(CV_PARTICOES)) {
      tr <- an[fold != k, ]
      tr$w_treino_fold <- tr$w_treino / mean(tr$w_treino)
      oof[fold == k, r] <- prever(logistica(tr, vars), an[fold == k, ])
    }
  }
  p <- rowMeans(oof); y <- an$nunca_rastreada; w <- an$w_treino
  m <- medidas(y, p, w)
  ic <- boot_medidas(y, p, w, an$conglom, B = BOOT_IC)
  dp <- vapply(split(seq_len(nrow(an)), droplevels(an$pais)), function(i) auc_w(y[i], p[i], w[i]), numeric(1))
  message("avaliado: ", nome)
  tibble::tibble(modelo = nome, n_vars = length(vars),
                 auroc_agrupada = m[["auroc"]], auroc_agr_ic_inf = ic["auroc", 1], auroc_agr_ic_sup = ic["auroc", 2],
                 auprc = m[["auprc"]], brier_escalonado = m[["brier_escalonado"]],
                 inclinacao = m[["inclinacao"]], oe = m[["oe"]], ici = m[["ici"]],
                 auroc_dentro_pais = mean(dp), auroc_dp_min = min(dp), auroc_dp_max = max(dp))
}

res <- purrr::map_dfr(names(conjuntos), avaliar)
write.csv(res, file.path(DIR_TAB, "10c_parcimonioso_boruta.csv"), row.names = FALSE)
print(as.data.frame(res), digits = 4)

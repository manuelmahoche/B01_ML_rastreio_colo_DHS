# r12_modelos_finais.R | análise 2: hiperparâmetros dos modelos finais (toda a base), como no script 09
RAIZ <- here::here()
source(file.path(RAIZ, "R", "00_config.R")); source(file.path(RAIZ, "R", "revisao", "r00_resumo.R"))
N_THREADS <- 2L
an <- dados_de("principal"); preds <- preditores_para("primario")
finais <- list(); tab <- list()
for (m in c("glmnet", "xgboost", "lightgbm", "parcimonioso", "ranger")) {
  t0 <- Sys.time(); message("Modelo final: ", m)
  finais[[m]] <- ajustar_modelo(m, an, if (m == "parcimonioso") intersect(preds, PRED_INDIVIDUAIS) else preds, peso = "w_treino", boot_parc = PARC_BOOT)
  h <- finais[[m]]$hiper
  if (length(h)) tab[[m]] <- tibble(modelo = m, parametro = names(h), valor = as.character(unlist(h)))
  message("  ", round(difftime(Sys.time(), t0, units = "mins"), 1), " min")
  salvar(bind_rows(tab), "T2_hiperparametros_finais.csv")
}
saveRDS(finais, file.path(DIR_MOD, "r12_modelos_finais.rds"))
pc <- finais$parcimonioso
if (!is.null(pc$estabilidade)) salvar(pc$estabilidade, "T2_parcimonioso_frequencia_selecao.csv")
b <- as.matrix(coef(finais$glmnet$fit, s = "lambda.min"))
salvar(tibble(termo = rownames(b), coef = b[, 1], or = exp(b[, 1])), "T2_glmnet_coeficientes_finais.csv")
print(as.data.frame(bind_rows(tab))); print(pc$preds)
sessionInfo()

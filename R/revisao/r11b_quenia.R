# r11b_quenia.R | análise 10: de onde vem a diferença na validação cruzada (seguro de saúde não recolhido no Quénia)
# Previsões com imputação: média das 20 imputações; análise principal: primeira repetição.
suppressMessages({source("R/00_config.R"); source("R/revisao/r00_resumo.R"); source("R/revisao/r00_boot.R")})
an <- dados_de("principal")
d <- bind_rows(lapply(file.path(DIR_MOD, "cache", paste0("r11_cv_", 1:5, ".rds")), function(f) readRDS(f)$pred))
y <- an$nunca_rastreada; w <- an$w_treino; ke <- an$pais == "KE"
auc <- function(i, p) auc_rapida(prep_auc(y[i], p[i]), w[i])
tab <- bind_rows(lapply(c("glmnet", "xgboost"), function(mod) {
  mi <- d |> filter(modelo == mod) |> group_by(linha) |> summarise(p = mean(p), n = n(), .groups = "drop") |> arrange(linha)
  rf <- le_pred("principal", "cv", mod) |> filter(repeticao == 1) |> arrange(linha)
  stopifnot(nrow(mi) == nrow(an), all(mi$n == 20), all(rf$linha == mi$linha))
  bind_rows(lapply(list(imputacao = mi$p, categoria_ausente = rf$p), function(p) tibble(
    oe_quenia = sum(w[ke] * y[ke]) / sum(w[ke] * p[ke]), previsto_quenia = sum(w[ke] * p[ke]) / sum(w[ke]),
    observado_quenia = sum(w[ke] * y[ke]) / sum(w[ke]), auroc_quenia = auc(ke, p),
    auroc_agrupada_sem_quenia = auc(!ke, p), auroc_agrupada = auc(rep(TRUE, length(y)), p))), .id = "abordagem") |>
    mutate(modelo = mod, .before = 1)
}))
salvar(tab, "T10_imputacao_quenia_cv.csv")
print(as.data.frame(tab), digits = 6)

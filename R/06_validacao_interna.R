# =============================================================================
# 06_validacao_interna.R | validação cruzada agrupada por conglomerado
# Desfecho primário (nunca rastreada), mulheres de 30 a 49 anos.
# Saídas: medidas globais com IC 95%, medidas por partição, hiperparâmetros,
#         curvas de calibração e previsões fora da partição.
# =============================================================================
source(here::here("R", "00_config.R"))

base <- arrow::read_parquet(file.path(DIR_DERIV, "base_analitica_pesos.parquet"))
an <- base_analitica(base, "primario")
preds <- preditores_para("primario")

t0 <- Sys.time()
cv <- rodar_cv(an, preds, MODELOS, rotulo = "principal")
res <- resumir_cv(an, cv)
message("Validação interna concluída em ", round(difftime(Sys.time(), t0, units = "mins"), 1), " min")

write.csv(res$global, file.path(DIR_TAB, "06_cv_medidas_globais.csv"), row.names = FALSE)
write.csv(res$por_particao, file.path(DIR_TAB, "06_cv_medidas_por_particao.csv"), row.names = FALSE)
write.csv(cv$hiper, file.path(DIR_TAB, "06_cv_hiperparametros.csv"), row.names = FALSE)
if (nrow(cv$shap_folds)) write.csv(cv$shap_folds, file.path(DIR_TAB, "06_cv_shap_por_particao.csv"), row.names = FALSE)
arrow::write_parquet(res$oof, file.path(DIR_MOD, "06_previsoes_cv.parquet"))

# Acurácia e F1 (só suplemento, para comparação com a literatura)
sup <- res$oof |>
  group_by(modelo) |>
  summarise(as_tibble(as.list(acc_f1(y, p, w))))
write.csv(sup, file.path(DIR_TAB, "06_suplemento_acuracia_f1.csv"), row.names = FALSE)

# Curvas de calibração: 14_figuras.R (a partir de 06_previsoes_cv.parquet)

print(res$global |> filter(medida %in% c("auroc", "auprc", "brier_escalonado", "intercepto", "inclinacao", "ici")) |>
        mutate(across(where(is.numeric), ~ round(.x, 3))), n = 100)

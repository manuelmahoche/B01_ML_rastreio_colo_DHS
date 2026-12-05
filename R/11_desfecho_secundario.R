# =============================================================================
# 11_desfecho_secundario.R | oportunidade perdida
# Nunca rastreada entre mulheres de 30-49 anos que visitaram unidade de saúde
# nos 12 meses anteriores (v394 = 1). Repete validação interna, LOCO,
# metanálise e curva de decisão. "visitou_us" sai dos preditores.
# =============================================================================
source(here::here("R", "00_config.R"))

base <- arrow::read_parquet(file.path(DIR_DERIV, "base_analitica_pesos.parquet"))
an <- base_analitica(base, "secundario")
preds <- preditores_para("secundario")
message("Desfecho secundário: n = ", nrow(an), "; prevalência ponderada = ",
        round(100 * weighted.mean(an$nunca_rastreada, an$w_treino), 1), "%")

cv <- rodar_cv(an, preds, MODELOS, repeticoes = max(1, CV_REPETICOES - 1), rotulo = "secundario")
res <- resumir_cv(an, cv)
write.csv(res$global, file.path(DIR_TAB, "11_sec_cv_medidas_globais.csv"), row.names = FALSE)

loco <- rodar_loco(an, preds, MODELOS, rotulo = "secundario")
arrow::write_parquet(loco, file.path(DIR_MOD, "11_sec_previsoes_loco.parquet"))
por_pais <- medidas_loco(loco)
meta <- bind_rows(meta_loco(por_pais), meta_loco(por_pais, excluir_ressalva = TRUE))
write.csv(por_pais, file.path(DIR_TAB, "11_sec_loco_medidas_por_pais.csv"), row.names = FALSE)
write.csv(meta, file.path(DIR_TAB, "11_sec_loco_metanalise.csv"), row.names = FALSE)

loco$w_agregado <- an$w_treino[loco$linha]
dca <- loco |> group_by(modelo) |> group_modify(~ beneficio_liquido(.x$y, .x$p, .x$w_agregado)) |> ungroup()
write.csv(dca, file.path(DIR_TAB, "11_sec_curva_decisao.csv"), row.names = FALSE)

print(filter(meta, !excluiu_paises_com_ressalva, medida %in% c("auroc", "inclinacao", "oe")) |>
        select(modelo, medida, estimativa, ip_inf, ip_sup) |> mutate(across(where(is.numeric), ~ round(.x, 3))))

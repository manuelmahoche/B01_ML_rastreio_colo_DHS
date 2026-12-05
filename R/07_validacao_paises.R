# =============================================================================
# 07_validacao_paises.R | validação interna-externa (um país fora de cada vez)
# Cada país é previsto por um modelo treinado só com os demais. Medidas por
# país (peso DHS original), EP por bootstrap de conglomerados e metanálise
# de efeitos aleatórios (REML) com intervalo de predição de 95%.
# =============================================================================
source(here::here("R", "00_config.R"))

base <- arrow::read_parquet(file.path(DIR_DERIV, "base_analitica_pesos.parquet"))
an <- base_analitica(base, "primario")
preds <- preditores_para("primario")

t0 <- Sys.time()
loco <- rodar_loco(an, preds, MODELOS, rotulo = "principal")
message("LOCO concluído em ", round(difftime(Sys.time(), t0, units = "mins"), 1), " min")
arrow::write_parquet(loco, file.path(DIR_MOD, "07_previsoes_loco.parquet"))

por_pais <- medidas_loco(loco)
meta <- bind_rows(meta_loco(por_pais), meta_loco(por_pais, excluir_ressalva = TRUE))

write.csv(por_pais |> mutate(nome_pais = NOMES_PAIS[pais_fora], .after = pais_fora),
          file.path(DIR_TAB, "07_loco_medidas_por_pais.csv"), row.names = FALSE)
write.csv(meta, file.path(DIR_TAB, "07_loco_metanalise.csv"), row.names = FALSE)

# Gráficos de floresta: 14_figuras.R (a partir de 07_loco_medidas_por_pais.csv e 07_loco_metanalise.csv)

print(filter(meta, !excluiu_paises_com_ressalva) |> select(modelo, medida, estimativa, ic_inf, ic_sup, ip_inf, ip_sup) |>
        mutate(across(where(is.numeric), ~ round(.x, 3))), n = 100)

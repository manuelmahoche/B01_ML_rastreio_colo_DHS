# =============================================================================
# 05_tamanho_amostra.R | critérios de Riley et al. (2020) para desenvolvimento
# e contagem de eventos por país para a validação externa
# =============================================================================
source(here::here("R", "00_config.R"))

base <- arrow::read_parquet(file.path(DIR_DERIV, "base_analitica_pesos.parquet"))
an <- filter(base, pop_principal, rastreio_resposta == "valida")

des <- preparar_desenho(an, PRED_PRINCIPAIS, splines_idade = TRUE)
p_param <- ncol(aplicar_desenho(des, an[1:10, ]))
prev <- weighted.mean(an$nunca_rastreada, an$w_treino)

# R² de Cox-Snell antecipado: 15% do máximo (conservador, sem estudo prévio)
riley <- bind_rows(
  riley_n(p_param, prev, frac_max = 0.15) |> mutate(cenario = "R2cs = 15% do máximo"),
  riley_n(p_param, prev, frac_max = 0.10) |> mutate(cenario = "R2cs = 10% do máximo (mais conservador)")
) |> mutate(n_disponivel = nrow(an), suficiente = n_disponivel >= n_minimo)
write.csv(riley, file.path(DIR_TAB, "05_tamanho_amostra_riley.csv"), row.names = FALSE)

# Validação externa: o limite está na classe minoritária (rastreadas)
ext <- an |>
  group_by(pais) |>
  summarise(n = n(), nunca_rastreadas = sum(nunca_rastreada == 1),
            rastreadas = sum(nunca_rastreada == 0)) |>
  mutate(classe_minoritaria = pmin(nunca_rastreadas, rastreadas),
         auroc_com_ressalva = classe_minoritaria < MIN_RASTREADAS)
write.csv(ext, file.path(DIR_TAB, "05_eventos_por_pais_validacao_externa.csv"), row.names = FALSE)

message(sprintf("Parâmetros candidatos: %d | n mínimo (cenário 15%%): %d | disponível: %d",
                p_param, riley$n_minimo[1], nrow(an)))

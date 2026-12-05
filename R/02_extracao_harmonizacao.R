# =============================================================================
# 02_extracao_harmonizacao.R | base analítica agregada
# Parte dos bancos em texto preparados no 02a (rótulos, não códigos numéricos),
# harmoniza desfecho e preditores, liga o HIV (AR) quando disponível e grava
# data/derivados/base_analitica.parquet
# =============================================================================
source(here::here("R", "00_config.R"))

inv <- read.csv(file.path(DIR_TAB, "01_inventario_inqueritos.csv"))
incl <- filter(inv, incluido)
stopifnot(nrow(incl) > 0)

base <- purrr::map_dfr(seq_len(nrow(incl)), function(i) {
  a <- file.path(DIR_DERIV, "bancos_pais", sub("\\.parquet$", "_texto.parquet", incl$arquivo[i]))
  if (!file.exists(a)) stop("Banco preparado não encontrado: ", a, ". Rode antes 02a_preparo_bancos.R.", call. = FALSE)
  message("Harmonizando ", incl$arquivo[i])
  d <- harmonizar_ir(arrow::read_parquet(a), incl$arquivo[i])
  if (!is.na(incl$arquivo_ar[i])) {
    d <- ligar_hiv(d, file.path(DIR_PARQUET, "AR", incl$arquivo_ar[i]))
  } else {
    d$hiv_status <- NA_character_
  }
  d
})

# Conglomerados com uma única mulher não têm média leave-one-out:
# usa a média do país (afeta pouquíssimas mulheres; contagem registrada).
n_cg_na <- sum(is.na(base$cg_secundaria) | is.na(base$cg_rico) | is.na(base$cg_visitou_us))
base <- base |>
  group_by(pais) |>
  mutate(across(c(cg_secundaria, cg_rico, cg_visitou_us),
                ~ ifelse(is.na(.x), mean(.x, na.rm = TRUE), .x))) |>
  ungroup() |>
  mutate(pop_principal = idade >= IDADE_MIN_PRINCIPAL,
         pais = factor(pais))

# v005 = 0 marca casos fora da amostra ponderada (em Malaui 2024, 24 conglomerados
# inteiros). Convenção DHS: excluir. Contados no fluxograma.
excl_peso_zero <- base |>
  group_by(pais) |>
  summarise(excl_peso_zero_25_49 = sum(w_dhs == 0),
            excl_peso_zero_30_49 = sum(w_dhs == 0 & pop_principal))
base <- filter(base, w_dhs > 0)

# ---- Fluxograma de seleção ---------------------------------------------------
fluxo <- base |>
  group_by(pais) |>
  summarise(n_25_49 = n(),
            n_30_49 = sum(pop_principal),
            excl_nao_sabe = sum(pop_principal & rastreio_resposta == "nao_sabe"),
            excl_ausente  = sum(pop_principal & rastreio_resposta == "ausente"),
            n_analitico_30_49 = sum(pop_principal & rastreio_resposta == "valida"),
            n_nunca_rastreadas = sum(pop_principal & nunca_rastreada %in% 1),
            n_rastreadas = sum(pop_principal & nunca_rastreada %in% 0),
            n_analitico_25_49 = sum(rastreio_resposta == "valida"),
            n_secundario_visitou_us = sum(pop_principal & rastreio_resposta == "valida" & visitou_us_12m %in% 1),
            n_com_hiv = sum(pop_principal & rastreio_resposta == "valida" & !is.na(hiv_status))) |>
  left_join(excl_peso_zero, by = "pais") |>
  mutate(nome_pais = NOMES_PAIS[as.character(pais)], .after = pais)
fluxo <- bind_rows(fluxo, summarise(fluxo, across(where(is.numeric), sum)) |>
                     mutate(pais = factor("Total"), nome_pais = "Total"))
write.csv(fluxo, file.path(DIR_TAB, "02_fluxograma_selecao.csv"), row.names = FALSE)

# ---- Dicionário de completude dos preditores --------------------------------
compl <- base |>
  filter(pop_principal, rastreio_resposta == "valida") |>
  group_by(pais) |>
  summarise(across(all_of(PRED_PRINCIPAIS),
                   ~ round(100 * mean(if (is.factor(.x)) .x == "ausente" else is.na(.x)), 1))) |>
  pivot_longer(-pais, names_to = "preditor", values_to = "pct_ausente") |>
  pivot_wider(names_from = pais, values_from = pct_ausente)
write.csv(compl, file.path(DIR_TAB, "02_pct_ausente_preditores.csv"), row.names = FALSE)

arrow::write_parquet(base, file.path(DIR_DERIV, "base_analitica.parquet"))
message(sprintf("Base analítica: %d mulheres de 25-49 anos em %d países; %d com média de conglomerado imputada pela média do país.",
                nrow(base), dplyr::n_distinct(base$pais), n_cg_na))

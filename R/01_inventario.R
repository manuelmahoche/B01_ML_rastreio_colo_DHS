# =============================================================================
# 01_inventario.R | quais inquéritos têm a pergunta de rastreio do colo?
# Varre todos os IR em DIR_PARQUET/IR e decide a elegibilidade com base nos
# dados, não numa lista fixa. Um inquérito é elegível se for DHS-8 e tiver
# pelo menos uma resposta válida (0/1) em v484b ou chd27 entre 30 e 49 anos.
# Saída: output/tabelas/01_inventario_inqueritos.csv
# =============================================================================
source(here::here("R", "00_config.R"))

arqs_ir <- list.files(file.path(DIR_PARQUET, "IR"), pattern = "^[A-Z]{2}IR.*\\.parquet$",
                      full.names = TRUE)
stopifnot(length(arqs_ir) > 0)

inv <- purrr::map_dfr(arqs_ir, function(a) {
  cols <- colunas_parquet(a)
  d <- ler_parquet_cols(a, c("v000", "v005", "v007", "v012", VARS_DESFECHO, "chd28"))
  d <- mutate(d, across(-v000, num))
  alvo <- filter(d, v012 >= IDADE_MIN_PRINCIPAL, v012 <= IDADE_MAX)
  desf <- dplyr::coalesce(alvo$v484b, alvo$chd27)
  validos <- desf %in% c(0, 1)
  fase <- suppressWarnings(as.integer(substr(d$v000[1], 3, 3)))
  tibble(
    arquivo = basename(a),
    pais = substr(d$v000[1], 1, 2),
    nome_pais = unname(NOMES_PAIS[substr(d$v000[1], 1, 2)]),
    fase_dhs = fase,
    ano_campo = max(d$v007, na.rm = TRUE),
    n_mulheres_15_49 = nrow(d),
    n_mulheres_30_49 = nrow(alvo),
    tem_v484b = "v484b" %in% cols && any(alvo$v484b %in% c(0, 1)),
    tem_chd27 = "chd27" %in% cols && any(alvo$chd27 %in% c(0, 1)),
    n_resposta_valida = sum(validos),
    n_nao_sabe = sum(desf %in% 8),
    n_ausente = sum(is.na(desf)),
    n_rastreadas = sum(desf %in% 1),
    pct_nunca_rastreada_ponderada = if (any(validos))
      100 * weighted.mean(desf[validos] == 0, alvo$v005[validos]) else NA_real_,
    tem_anos_ult_teste = "chd28" %in% cols && any(!is.na(alvo$chd28))
  )
}) |>
  mutate(elegivel = !is.na(fase_dhs) & fase_dhs >= FASE_MINIMA & n_resposta_valida > 0) |>
  group_by(pais) |>
  # um inquérito por país: o mais recente entre os elegíveis
  mutate(mais_recente = elegivel & ano_campo == max(ano_campo[elegivel], -Inf)) |>
  ungroup() |>
  mutate(incluido = elegivel & mais_recente,
         ressalva_auroc = incluido & n_rastreadas < MIN_RASTREADAS,
         arquivo_ar = purrr::map_chr(arquivo, function(a) {
           ar <- file.path(DIR_PARQUET, "AR", sub("IR", "AR", a))
           if (file.exists(ar)) basename(ar) else NA_character_
         })) |>
  arrange(desc(incluido), pais)

write.csv(inv, file.path(DIR_TAB, "01_inventario_inqueritos.csv"), row.names = FALSE)

message(sprintf("Inquéritos lidos: %d | elegíveis e incluídos: %d (%s)",
                nrow(inv), sum(inv$incluido),
                paste(inv$pais[inv$incluido], collapse = ", ")))
if (any(inv$ressalva_auroc)) {
  message("Menos de ", MIN_RASTREADAS, " rastreadas (AUROC com ressalva): ",
          paste(inv$pais[inv$ressalva_auroc], collapse = ", "))
}

# =============================================================================
# 02a_preparo_bancos.R | prepara os bancos por país, em texto
# Para cada inquérito incluído no inventário, lê as variáveis do IR como texto
# (rótulo normalizado + código original), grava um Parquet por país e produz:
#   - dicionário de rótulos (país x variável x código x rótulo x n)
#   - auditoria: variáveis cujo esquema de rótulos difere entre países
# A harmonização (02) parte destes bancos, nunca dos códigos numéricos brutos.
# =============================================================================
source(here::here("R", "00_config.R"))

inv <- read.csv(file.path(DIR_TAB, "01_inventario_inqueritos.csv"))
incl <- filter(inv, incluido)
stopifnot(nrow(incl) > 0)

DIR_BANCOS <- file.path(DIR_DERIV, "bancos_pais")
dir.create(DIR_BANCOS, recursive = TRUE, showWarnings = FALSE)

prep <- purrr::map(seq_len(nrow(incl)), function(i) {
  a <- incl$arquivo[i]
  message("Preparando ", a)
  r <- ler_parquet_texto(file.path(DIR_PARQUET, "IR", a), VARS_IR)
  arrow::write_parquet(r$dados, file.path(DIR_BANCOS, sub("\\.parquet$", "_texto.parquet", a)))
  list(
    dic = mutate(r$dicionario, arquivo = a, pais = incl$pais[i], .before = 1),
    ausentes = if (length(r$ausentes)) tibble(arquivo = a, pais = incl$pais[i], variavel = r$ausentes)
  )
})

dic <- bind_rows(map(prep, "dic"))
write.csv(dic, file.path(DIR_TAB, "02a_dicionario_rotulos.csv"), row.names = FALSE)

aus <- bind_rows(map(prep, "ausentes"))
write.csv(aus, file.path(DIR_TAB, "02a_variaveis_ausentes_no_arquivo.csv"), row.names = FALSE)

aud <- auditar_rotulos(dic)
write.csv(aud, file.path(DIR_TAB, "02a_auditoria_rotulos.csv"), row.names = FALSE)

message(sprintf("Bancos preparados: %d países. Variáveis com esquema de rótulos divergente: %d (ver 02a_auditoria_rotulos.csv).",
                nrow(incl), sum(aud$n_esquemas > 1)))
if (nrow(aus)) message("Variáveis pedidas e ausentes em algum arquivo: ",
                       paste(unique(aus$variavel), collapse = ", "))
if (any(aud$n_sem_rotulo > 0)) {
  warning("Há códigos sem rótulo: ", paste(aud$variavel[aud$n_sem_rotulo > 0], collapse = ", "), call. = FALSE)
}

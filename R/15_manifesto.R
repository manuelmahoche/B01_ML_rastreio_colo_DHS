# =============================================================================
# 15_manifesto.R | proveniência de cada tabela, figura, modelo e base derivada
# Grava output/proveniencia/<arquivo>.txt (um por saída) e o INDICE_proveniencia
# (.txt e .csv). Cada registro diz de que dados e script a saída veio, com tamanho
# e hash das entradas, população, pesos, parâmetros, dimensões e colunas, para
# permitir auditar, reproduzir e melhorar. Rode depois de qualquer etapa.
# =============================================================================
source(here::here("R", "00_config.R"))

DIR_PROV <- file.path(DIR_OUT, "proveniencia")
unlink(DIR_PROV, recursive = TRUE); dir.create(DIR_PROV, recursive = TRUE, showWarnings = FALSE)
modo <- if (identical(Sys.getenv("P07_MODO"), "teste")) "TESTE (resultados sem valor inferencial)" else "completo"
rel <- function(x) ifelse(startsWith(x, DIR_PROJ), substring(x, nchar(DIR_PROJ) + 2), x)

alvos <- c(list.files(DIR_TAB, full.names = TRUE), list.files(DIR_FIG, full.names = TRUE),
           list.files(DIR_MOD, full.names = TRUE), list.files(DIR_OUT, pattern = "\\.xlsx$", full.names = TRUE),
           file.path(DIR_DERIV, c("base_analitica.parquet", "base_analitica_pesos.parquet", "esquema_peso_usado.txt")),
           list.files(DIR_EXT, full.names = TRUE), file.path(DIR_DERIV, "bancos_pais"))
alvos <- alvos[file.exists(alvos)]

entradas_de <- function(rel_arq, chave) {
  nome <- basename(rel_arq); base <- sub("\\.[^.]+$", "", nome)
  fonte <- if (base %in% names(PROV_LEGADO)) PROV_LEGADO[[base]] else base
  if (chave == "14" && fonte %in% names(PROV_FIG)) {
    return(ifelse(grepl("^\\.\\./modelos/", PROV_FIG[[fonte]]), sub("^\\.\\./modelos/", "output/modelos/", PROV_FIG[[fonte]]),
                  paste0("output/tabelas/", PROV_FIG[[fonte]])))
  }
  PROV[[chave]]$entradas
}

linhas_saida <- function(arq) {
  rel_arq <- rel(arq); nome <- basename(arq); chave <- chave_script(rel_arq)
  reg <- PROV[[chave]]
  eh_dir <- dir.exists(arq)
  base <- sub("\\.[^.]+$", "", nome)
  info <- file.info(arq)
  ent <- if (is.null(reg)) character() else entradas_de(rel_arq, chave)
  mt_ent <- vapply(ent, function(e) { r <- resolve_entrada(e); if (is.na(r$arq)) NA_real_ else as.numeric(file.info(r$arq)$mtime) }, 0)
  mais_nova <- if (all(is.na(mt_ent))) NA_real_ else max(mt_ent, na.rm = TRUE)
  situacao <- if (is.na(mais_nova)) "não verificável" else if (as.numeric(info$mtime) + 1 < mais_nova)
    sprintf("DESATUALIZADA: uma entrada é mais recente (%s) que esta saída; rode de novo o script gerador",
            format(as.POSIXct(mais_nova, origin = "1970-01-01"), "%Y-%m-%d %H:%M")) else "atualizada em relação às entradas"
  L <- c(sprintf("PROVENIÊNCIA | %s", rel_arq), strrep("=", 78),
         sprintf("Gerado por : R/%s", if (is.null(reg)) "(sem registro em f_proveniencia.R)" else reg$script),
         sprintf("Gerado em  : %s (modificação do arquivo)", format(info$mtime, "%Y-%m-%d %H:%M:%S")),
         sprintf("Situação   : %s", situacao),
         sprintf("Modo       : %s  [modo da sessão que gerou este registro; confirme se rodou o 15 isolado]", modo))
  if (base %in% names(PROV_LEGADO)) L <- c(L, sprintf("Observação : cópia com nome antigo de %s (mesmo conteúdo).", PROV_LEGADO[[base]]))
  if (!is.null(reg)) {
    L <- c(L, "", "O que faz o script:", paste0("    ", descricao_cabecalho(reg$script)), "",
           "Dados de entrada:")
    for (e in ent) { r <- resolve_entrada(e); L <- c(L, paste0("  - ", r$rotulo, if (!is.na(r$arq)) paste0("\n      ", descreve_arquivo(r$arq)) else "")) }
    L <- c(L, "", "População analítica:", paste0("  ", reg$populacao), "", "Pesos:", paste0("  ", reg$pesos))
    if (length(reg$parametros)) L <- c(L, "", "Parâmetros (00_config.R, valores desta sessão):", paste0("  ", vapply(reg$parametros, fmt_param, "")))
  }
  L <- c(L, "", "Conteúdo desta saída:")
  if (eh_dir) {
    arqs <- list.files(arq)
    L <- c(L, sprintf("  pasta com %d arquivos (um Parquet de texto por país, rótulo + código de cada variável)", length(arqs)),
           paste0("  - ", arqs))
  } else {
    L <- c(L, paste0("  ", descreve_arquivo(arq)))
    cols <- colunas_arquivo(arq)
    if (length(cols)) L <- c(L, "", sprintf("Colunas (%d):", length(cols)), paste0("  ", head(cols, 80)), if (length(cols) > 80) "  ..." )
  }
  L <- c(L, "", "Para refazer:",
         sprintf("  Rscript R/%s   (requer as entradas acima; ou source(\"run_all.R\") para o pipeline inteiro)",
                 if (is.null(reg)) "?" else reg$script),
         "  Pacotes e versões: output/logs/sessionInfo.txt")
  list(txt = L, situacao = situacao, chave = chave, script = if (is.null(reg)) NA_character_ else reg$script, rel = rel_arq, info = info, eh_dir = eh_dir)
}

indice <- purrr::map_dfr(alvos, function(a) {
  r <- linhas_saida(a)
  writeLines(r$txt, file.path(DIR_PROV, paste0(gsub("/", "__", sub("^3\\.output/", "", r$rel)), ".txt")), useBytes = TRUE)
  tibble(arquivo = r$rel, script = r$script, modificado = format(r$info$mtime, "%Y-%m-%d %H:%M"),
         md5 = if (r$eh_dir) NA_character_ else unname(tools::md5sum(a)), situacao = sub(":.*", "", r$situacao), modo = modo)
})
write.csv(indice, file.path(DIR_PROV, "INDICE_proveniencia.csv"), row.names = FALSE)
writeLines(c("ÍNDICE DE PROVENIÊNCIA | projeto 07", paste0("Gerado em ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " | modo ", modo),
             "Um .txt por saída em output/proveniencia/ (nome do arquivo com '/' trocado por '__').", "",
             sprintf("%-62s %-26s %-16s %s", "arquivo", "script", "modificado", "situação"),
             sprintf("%-62s %-26s %-16s %s", indice$arquivo, ifelse(is.na(indice$script), "-", indice$script), indice$modificado, indice$situacao)),
           file.path(DIR_PROV, "INDICE_proveniencia.txt"), useBytes = TRUE)
semreg <- indice$arquivo[is.na(indice$script)]
message(sprintf("Proveniência: %d registros em %s", nrow(indice), DIR_PROV))
n_desat <- sum(indice$situacao == "DESATUALIZADA")
if (n_desat) message("ATENÇÃO: ", n_desat, " saídas estão desatualizadas em relação às entradas (ver INDICE_proveniencia.txt).")
if (length(semreg)) warning("Saídas sem script no registro (acrescente em f_proveniencia.R): ", paste(semreg, collapse = ", "), call. = FALSE)

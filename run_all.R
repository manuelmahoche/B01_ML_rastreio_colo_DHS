# run_all.R | runs the analysis in order. Each step runs in a separate R process.
# Set P07_DIR_PARQUET if the DHS files are not in data-raw/Parquet_DHS. Run from the project root.
passos <- list(
  c("R/01_inventario.R"), c("R/02a_preparo_bancos.R"), c("R/02_extracao_harmonizacao.R"),
  c("R/03a_populacao_wpp.R"), c("R/03_pesos.R"), c("R/04_descritiva.R"),
  c("R/05_tamanho_amostra.R"), c("R/06_validacao_interna.R"), c("R/07_validacao_paises.R"),
  c("R/07b_metanalise_ip_t.R"), c("R/08_decisao_equidade.R"), c("R/09_interpretacao.R"),
  c("R/09b_boruta_selecao.R"), c("R/10_sensibilidade.R"), c("R/10b_sensibilidade_adicional.R"),
  c("R/10c_parcimonioso_boruta.R"), c("R/11_desfecho_secundario.R"), c("R/17_preditor_unico_hiv.R"),
  c("R/18_tabela_coeficientes_suplemento.R"), c("R/12_tabelas_finais.R"), c("R/14_figuras.R"),
  c("R/14c_curvas_figuras.R"), c("R/15_manifesto.R"),
  c("R/revisao/r01_ajustes.R"), c("R/revisao/r10_resumo_125.R"), c("R/revisao/r04_referencias.R"),
  c("R/revisao/r03_diferencas.R"), c("R/revisao/r09_equidade.R"), c("R/revisao/r06_atualizacao_local.R"),
  c("R/revisao/r07_curva_aprendizagem.R"),
  c("R/revisao/r08_estabilidade.R", "R8_PARTE=boruta"), c("R/revisao/r08c_boruta_pesos.R", "", "1", "100"),
  c("R/revisao/r11_imputacao.R"), c("R/revisao/r11b_quenia.R"), c("R/revisao/r12_modelos_finais.R"),
  c("R/revisao/r13_shap_calibrado.R"), c("R/revisao/r14_figura4.R"),
  c("R/revisao/r15_sem_contacto.R"), c("R/99_versions.R")
)
Sys.setenv(P07_XLSX = normalizePath("output/main_analysis/07_resultados_rastreio_colo.xlsx"))
if (!nzchar(Sys.getenv("R_WORKERS"))) Sys.setenv(R_WORKERS = "3")  # 3-4 for 8 GB of memory
dir.create("output/logs", recursive = TRUE, showWarnings = FALSE)
tempos <- NULL
for (p in passos) {
  nome <- paste0(tools::file_path_sans_ext(basename(p[1])), if (length(p) > 1 && nzchar(p[2])) paste0("_", sub(".*=", "", p[2])) else "")
  message("== ", nome)
  t0 <- Sys.time()
  st <- system2(file.path(R.home("bin"), "Rscript"), c(p[1], if (length(p) > 2) p[3:length(p)]),
                env = if (length(p) > 1 && nzchar(p[2])) p[2] else character(),
                stdout = file.path("output/logs", paste0(nome, ".log")), stderr = file.path("output/logs", paste0(nome, ".log")))
  tempos <- rbind(tempos, data.frame(step = nome, minutes = round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), exit = st))
  write.csv(tempos, "output/logs/run_times.csv", row.names = FALSE)
  if (st != 0) stop("Step failed: ", nome, " (see output/logs)")
}

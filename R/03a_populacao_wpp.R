# =============================================================================
# 03a_populacao_wpp.R | população feminina por faixa etária (UN WPP 2024)
# Baixa o arquivo oficial da ONU (população por grupo etário de 5 anos, variante
# média) para uma pasta temporária, extrai mulheres de 15-49, 25-49 e 30-49 dos
# países incluídos (2015-2025) e grava data/externos/populacao_mulheres_wpp2024.csv.
# Se o CSV já existir, nada é baixado. O arquivo bruto não é guardado no projeto.
# Valores em número de mulheres (o WPP publica em milhares), referidos a 1º de julho.
# =============================================================================
source(here::here("R", "00_config.R"))

if (file.exists(ARQ_POP)) {
  message("Já existe ", basename(ARQ_POP), "; nada a baixar. Apague o arquivo para refazer.")
} else {
  url <- paste0("https://population.un.org/wpp/assets/Excel%20Files/1_Indicator%20(Standard)/",
                "CSV_FILES/WPP2024_PopulationByAge5GroupSex_Medium.csv.gz")
  inv <- read.csv(file.path(DIR_TAB, "01_inventario_inqueritos.csv")) |> filter(incluido)
  tmp <- file.path(tempdir(), "wpp2024"); dir.create(tmp, showWarnings = FALSE)
  gz  <- file.path(tmp, "wpp_age5.csv.gz")
  message("Baixando o WPP 2024 (cerca de 30 MB)...")
  utils::download.file(url, gz, mode = "wb", quiet = TRUE)
  w <- read.csv(gzfile(gz), check.names = FALSE, fileEncoding = "UTF-8-BOM") |>
    transmute(pais = ISO2_code, ano = Time, faixa = AgeGrp, mulheres = PopFemale * 1000) |>
    filter(pais %in% inv$pais, ano >= 2015, ano <= 2025)
  faltam <- setdiff(inv$pais, w$pais)
  if (length(faltam)) stop("Países ausentes no WPP: ", paste(faltam, collapse = ", "), call. = FALSE)
  soma <- function(f) tapply(w$mulheres[w$faixa %in% f], list(w$pais[w$faixa %in% f], w$ano[w$faixa %in% f]), sum)
  g15 <- c("15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49")
  pop <- w |>
    group_by(pais, ano) |>
    summarise(pop_15_49 = sum(mulheres[faixa %in% g15]),
              pop_25_49 = sum(mulheres[faixa %in% g15[3:7]]),
              pop_30_49 = sum(mulheres[faixa %in% g15[4:7]]), .groups = "drop") |>
    mutate(referencia = "1 de julho",
           fonte = "UN WPP 2024, variante média, mulheres por grupo etário de 5 anos",
           baixado_em = as.character(Sys.Date()))
  write.csv(pop, ARQ_POP, row.names = FALSE)
  message("Gravado ", ARQ_POP, " (", nrow(pop), " linhas).")
}

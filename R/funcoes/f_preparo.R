# =============================================================================
# f_preparo.R | leitura dos Parquet como TEXTO (rótulo + código) e auditoria
# A DHS codifica as mesmas perguntas de formas diferentes entre países (ex.: o
# local do parto, m15_1, tem esquema próprio em cada inquérito). Por isso o
# banco de trabalho guarda, para cada variável rotulada, o rótulo em texto e o
# código original, e a harmonização mapeia pelo rótulo.
# =============================================================================

# Variáveis sem rótulo de categorias: seguem numéricas (ids, pesos, contagens)
VARS_IR_NUM <- c("v001", "v002", "v003", "v005", "v007", "v008", "v012", "v021", "v201",
                 "m14_1", "chd28")
VARS_IR_ID  <- c("caseid", "v000")

# Rótulo padronizado: minúsculas, sem hífens decorativos ("---home---"), sem espaços duplos
normaliza_rotulo <- function(x) {
  x <- tolower(as.character(x))
  x <- gsub("^[-\\s]+|[-\\s]+$", "", x, perl = TRUE)
  gsub("\\s+", " ", trimws(x))
}

# Converte uma coluna rotulada (haven_labelled) em rótulo normalizado.
# Valores com código sem rótulo viram "sem_rotulo:<código>" e aparecem na auditoria.
rotulo_texto <- function(x) {
  lab <- attr(x, "labels")
  cod <- as.vector(unclass(x))
  if (is.null(lab)) return(rep(NA_character_, length(cod)))
  nomes <- normaliza_rotulo(names(lab))
  out <- nomes[match(cod, as.vector(lab))]
  out[!is.na(cod) & is.na(out)] <- paste0("sem_rotulo:", cod[!is.na(cod) & is.na(out)])
  out
}

# Lê as colunas pedidas e devolve um tibble de texto:
#   <var>      rótulo normalizado (variáveis rotuladas) ou o valor (ids)
#   <var>__cod código original como texto (variáveis rotuladas)
#   numéricas  inalteradas
# Também devolve o dicionário (código, rótulo, n) das variáveis rotuladas.
ler_parquet_texto <- function(arq, cols) {
  existentes <- intersect(cols, colunas_parquet(arq))
  d <- as.data.frame(arrow::read_parquet(arq, col_select = dplyr::all_of(existentes)))
  out <- list(); dic <- list()
  for (v in existentes) {
    x <- d[[v]]
    if (v %in% VARS_IR_ID) {
      out[[v]] <- as.character(x)
    } else if (v %in% VARS_IR_NUM) {
      out[[v]] <- as.numeric(as.vector(unclass(x)))
    } else {
      cod <- as.vector(unclass(x))
      out[[v]] <- rotulo_texto(x)
      out[[paste0(v, "__cod")]] <- as.character(cod)
      dic[[v]] <- data.frame(variavel = v, codigo = as.character(cod),
                             rotulo = out[[v]], stringsAsFactors = FALSE) |>
        dplyr::filter(!is.na(codigo)) |>
        dplyr::count(variavel, codigo, rotulo, name = "n")
    }
  }
  # colunas pedidas e ausentes no arquivo ficam NA (registradas na auditoria)
  for (v in setdiff(cols, existentes)) out[[v]] <- NA_character_
  list(dados = tibble::as_tibble(out), dicionario = dplyr::bind_rows(dic),
       ausentes = setdiff(cols, existentes))
}

# Mapeia rótulos para categorias do estudo e PARA se surgir rótulo não previsto.
# `mapa`: vetor nomeado (rótulo normalizado -> categoria; NA_character_ = descartar).
mapear_rotulo <- function(x, mapa, var, arquivo) {
  x <- as.character(x)
  novos <- setdiff(unique(x[!is.na(x)]), names(mapa))
  if (length(novos)) {
    stop(sprintf("[%s] %s: rótulo(s) sem regra de harmonização: %s. Acrescente-os ao mapa em f_dados.R.",
                 arquivo, var, paste0("'", novos, "'", collapse = ", ")), call. = FALSE)
  }
  unname(mapa[x])
}

# Auditoria entre países: para cada variável, quantos esquemas de rótulo distintos
# existem e quais países divergem do esquema mais comum.
auditar_rotulos <- function(dic) {
  esq <- dic |>
    dplyr::group_by(arquivo, pais, variavel) |>
    dplyr::arrange(suppressWarnings(as.numeric(codigo)), .by_group = TRUE) |>
    dplyr::summarise(esquema = paste(paste(codigo, rotulo, sep = "="), collapse = " | "),
                     n_sem_rotulo = sum(n[grepl("^sem_rotulo", rotulo)]), .groups = "drop")
  esq |>
    dplyr::group_by(variavel) |>
    dplyr::mutate(esquema_id = match(esquema, names(sort(table(esquema), decreasing = TRUE)))) |>
    dplyr::summarise(
      n_paises = dplyr::n(),
      n_esquemas = dplyr::n_distinct(esquema),
      paises_divergentes = paste(pais[esquema_id > 1], collapse = ","),
      n_sem_rotulo = sum(n_sem_rotulo),
      status = dplyr::case_when(n_sem_rotulo > 0 ~ "ATENCAO: codigo sem rotulo",
                                n_esquemas == 1 ~ "uniforme",
                                TRUE ~ "diverge: conferir mapa"),
      .groups = "drop") |>
    dplyr::arrange(dplyr::desc(n_esquemas), variavel)
}

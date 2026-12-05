# =============================================================================
# 03_pesos.R | pesos para a base agregada
#  w_dhs        : v005/1e6. Vale só DENTRO de cada inquérito (cada um tem a sua
#                 normalização); não compara países nem pode ser somado entre eles.
#  w_pop        : w_dhs * f_j, com f_j = (mulheres 30-49 no país, WPP, na data do
#                 inquérito) / (soma de w_dhs nas mulheres 30-49 com resposta válida).
#                 A soma de w_pop na população-alvo de cada país reproduz o seu
#                 tamanho real. Como a calibração usa só quem respondeu, ela também
#                 corrige as subamostras de domicílios do Quênia (sshort) e do
#                 Lesoto (módulo chd), em que metade das mulheres não foi perguntada,
#                 e os "não sabe" excluídos.
#  w_igual_pais : cada país com a mesma soma de pesos na população-alvo
#  w_treino     : esquema principal, reescalonado para média 1 na população-alvo
#  w_nenhum     : 1
# =============================================================================
source(here::here("R", "00_config.R"))

base <- arrow::read_parquet(file.path(DIR_DERIV, "base_analitica.parquet"))
inv  <- read.csv(file.path(DIR_TAB, "01_inventario_inqueritos.csv")) |> filter(incluido)
if (!file.exists(ARQ_POP)) stop("Falta ", ARQ_POP, ". Rode antes 03a_populacao_wpp.R.", call. = FALSE)
pop <- read.csv(ARQ_POP)

stopifnot(is.numeric(base$w_dhs), all(base$w_dhs > 0), !anyNA(base$w_dhs))

# ---- Data de cada inquérito: mediana das entrevistas (v008, mês-código) ------
data_inquerito <- function(arq) {
  b <- arrow::read_parquet(file.path(DIR_DERIV, "bancos_pais", sub("\\.parquet$", "_texto.parquet", arq)),
                           col_select = "v008")
  cmc <- stats::median(b$v008, na.rm = TRUE)
  1900 + ((cmc - 1) %/% 12) + (((cmc - 1) %% 12) + 0.5) / 12   # ano fracionário
}
t_inq <- tibble(pais = inv$pais, t_inquerito = purrr::map_dbl(inv$arquivo, data_inquerito))

# População do WPP interpolada linearmente para a data do inquérito (WPP: 1º de julho)
pop_na_data <- function(pc, t, col) {
  p <- pop[pop$pais == pc, ]
  y <- stats::approx(p$ano + 0.5, p[[col]], xout = t, rule = 1)$y
  if (is.na(y)) stop("Data do inquérito fora da cobertura do WPP para ", pc, call. = FALSE)
  y
}
alvo <- t_inq |>
  mutate(N_30_49 = purrr::map2_dbl(pais, t_inquerito, pop_na_data, col = "pop_30_49"),
         N_25_49 = purrr::map2_dbl(pais, t_inquerito, pop_na_data, col = "pop_25_49"))

# ---- Fator de calibração por país --------------------------------------------
base <- base |>
  mutate(pais_chr = as.character(pais),
         no_alvo = pop_principal & rastreio_resposta == "valida")
fator <- base |>
  group_by(pais_chr) |>
  summarise(n_alvo = sum(no_alvo), soma_w_alvo = sum(w_dhs[no_alvo])) |>
  left_join(alvo, by = c(pais_chr = "pais")) |>
  mutate(f_pop = N_30_49 / soma_w_alvo)
stopifnot(all(fator$n_alvo > 0), all(is.finite(fator$f_pop)))

base <- base |>
  left_join(select(fator, pais_chr, f_pop, soma_w_alvo), by = "pais_chr") |>
  mutate(w_pop        = w_dhs * f_pop,
         w_igual_pais = w_dhs / soma_w_alvo)          # soma 1 na população-alvo de cada país
# reescalona para média 1 na população-alvo (só muda a unidade, não as razões)
esc <- function(w) w / mean(w[base$no_alvo])
base$w_pop        <- esc(base$w_pop)
base$w_igual_pais <- esc(base$w_igual_pais)

esquema <- ESQUEMA_PESO_PRINCIPAL
base$w_treino <- switch(esquema, populacional = base$w_pop, igual_pais = base$w_igual_pais)
base$w_nenhum <- 1
attr(base, "esquema_peso") <- esquema

# ---- Conferências ------------------------------------------------------------
# a soma de w_pop (na unidade original) na população-alvo deve igualar N_30-49
conf <- base |> group_by(pais_chr) |> summarise(s = sum((w_dhs * f_pop)[no_alvo])) |>
  left_join(alvo, by = c(pais_chr = "pais"))
stopifnot(all(abs(conf$s / conf$N_30_49 - 1) < 1e-8))
stopifnot(!anyNA(base$w_treino[base$no_alvo]), all(base$w_treino[base$no_alvo] > 0))

# checagem independente: o total de 25-49 implícito nos pesos deve ficar perto do WPP
impl25 <- base |> filter(rastreio_resposta == "valida") |> group_by(pais_chr) |>
  summarise(N_25_49_implicito = sum(w_dhs * f_pop))

base <- select(base, -pais_chr, -no_alvo, -f_pop, -soma_w_alvo)
arrow::write_parquet(base, file.path(DIR_DERIV, "base_analitica_pesos.parquet"))
writeLines(esquema, file.path(DIR_DERIV, "esquema_peso_usado.txt"))

# ---- Diagnóstico por país ----------------------------------------------------
kish <- function(w) sum(w)^2 / sum(w^2)
diag <- base |>
  mutate(no_alvo = pop_principal & rastreio_resposta == "valida") |>
  group_by(pais) |>
  summarise(
    n_30_49_total      = sum(pop_principal),
    n_alvo             = sum(no_alvo),
    pct_respondeu      = round(100 * n_alvo / n_30_49_total, 1),
    soma_w_dhs_alvo    = sum(w_dhs[no_alvo]),
    n_efetivo_kish     = kish(w_dhs[no_alvo]),
    deff_pesos         = n_alvo / n_efetivo_kish,
    peso_max_sobre_mediana = max(w_dhs[no_alvo]) / median(w_dhs[no_alvo]),
    pct_peso_treino    = 100 * sum(w_treino[no_alvo]) / sum(base$w_treino[base$pop_principal & base$rastreio_resposta == "valida"]),
    pct_peso_igual     = 100 * sum(w_igual_pais[no_alvo]) / sum(base$w_igual_pais[base$pop_principal & base$rastreio_resposta == "valida"])) |>
  left_join(mutate(alvo, pais = factor(pais, levels(base$pais))), by = "pais") |>
  left_join(mutate(impl25, pais = factor(pais_chr, levels(base$pais))), by = "pais") |>
  mutate(razao_25_49_implicito_wpp = N_25_49_implicito / N_25_49,
         across(c(soma_w_dhs_alvo, N_30_49, N_25_49, N_25_49_implicito), round),
         across(c(n_efetivo_kish, deff_pesos, peso_max_sobre_mediana, pct_peso_treino, pct_peso_igual, razao_25_49_implicito_wpp), ~ round(.x, 3)),
         t_inquerito = round(t_inquerito, 2)) |>
  relocate(t_inquerito, N_30_49, N_25_49, .after = pais)
write.csv(diag, file.path(DIR_TAB, "03_pesos_diagnostico.csv"), row.names = FALSE)
write.csv(select(diag, pais, n = n_alvo, pct_peso_treino, pct_peso_igual),
          file.path(DIR_TAB, "03_contribuicao_pesos_pais.csv"), row.names = FALSE)

message("Esquema de peso usado: ", esquema)
print(as.data.frame(select(diag, pais, t_inquerito, N_30_49, n_alvo, pct_respondeu, n_efetivo_kish, deff_pesos, pct_peso_treino, razao_25_49_implicito_wpp)))

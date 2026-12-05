# =============================================================================
# f_dados.R | leitura dos Parquet, recodificação e preditores
# =============================================================================

# Nomes de colunas sem carregar o arquivo inteiro
colunas_parquet <- function(arq) {
  names(arrow::open_dataset(arq)$schema)
}

# Lê só as colunas pedidas que existem no arquivo e remove rótulos haven
ler_parquet_cols <- function(arq, cols) {
  existentes <- intersect(cols, colunas_parquet(arq))
  d <- arrow::read_parquet(arq, col_select = dplyr::all_of(existentes))
  d <- as.data.frame(d)
  for (v in names(d)) {
    x <- d[[v]]
    if (inherits(x, "haven_labelled") || !is.null(attr(x, "labels"))) {
      x <- as.vector(unclass(x)); attributes(x) <- NULL
    }
    d[[v]] <- x
  }
  # colunas pedidas e ausentes entram como NA (facilita a harmonização)
  for (v in setdiff(cols, existentes)) d[[v]] <- NA_real_
  tibble::as_tibble(d[, cols, drop = FALSE])
}

num <- function(x) suppressWarnings(as.numeric(x))

# Fator com categoria explícita para ausência (uso no serviço: informação pode faltar)
fator_na <- function(x, niveis, rotulo_na = "ausente") {
  x <- as.character(x)
  x[is.na(x)] <- rotulo_na
  factor(x, levels = unique(c(niveis, rotulo_na)))
}

# Média do conglomerado excluindo a própria mulher (leave-one-out)
media_loo <- function(x, grupo) {
  ok  <- !is.na(x)
  s   <- ave(ifelse(ok, x, 0), grupo, FUN = sum)
  n   <- ave(as.numeric(ok), grupo, FUN = sum)
  out <- (s - ifelse(ok, x, 0)) / (n - as.numeric(ok))
  out[!is.finite(out)] <- NA_real_
  out
}

# Variáveis brutas usadas na harmonização
VARS_IR <- c(
  "caseid", "v000", "v001", "v002", "v003", "v005", "v007", "v008", "v021", "v022", "v023",
  "v012", "v106", "v501", "v201", "v714", "v190", "v025", "v151",
  "v481", "v467b", "v467c", "v467d", "v467f", "v394", "v313", "v781",
  "v157", "v158", "v159", "v171a", "v169a", "v743a", "v213",
  "m14_1", "m15_1", "v484a", "v484b", "chd27", "chd28"
)

# ---- Mapas de harmonização (rótulo normalizado -> categoria do estudo) ----------
# Chaves em minúsculas, como saem de normaliza_rotulo(). NA = descartar (vira "ausente").
# Um rótulo observado que não esteja aqui interrompe o pipeline (ver mapear_rotulo).
MAPA_SN <- c("no" = "nao", "yes" = "sim")
MAPA_ESCOLARIDADE <- c("no education" = "nenhuma", "primary" = "primaria",
                       "secondary" = "secundaria_mais", "higher" = "secundaria_mais",
                       "don't know" = NA)
MAPA_ESTADO_CIVIL <- c("never in union" = "nunca_unida", "married" = "unida",
                       "living with partner" = "unida", "widowed" = "ex_unida",
                       "divorced" = "ex_unida", "no longer living together/separated" = "ex_unida",
                       "nullified" = NA)
MAPA_RIQUEZA <- c("poorest" = "Q1", "poorer" = "Q2", "middle" = "Q3", "richer" = "Q4", "richest" = "Q5")
MAPA_RESIDENCIA <- c("urban" = "urbana", "rural" = "rural")
MAPA_CHEFE <- c("male" = "nao", "female" = "sim")                      # chefe do domicílio mulher?
MAPA_PROBLEMA <- c("big problem" = "sim", "not a big problem" = "nao")
MAPA_CONTRACEPCAO <- c("no method" = "nenhum", "folkloric method" = "tradicional",
                       "traditional method" = "tradicional", "modern method" = "moderno")
MAPA_MIDIA <- c("not at all" = "nao", "less than once a week" = "nao",
                "at least once a week" = "sim", "almost every day" = "sim")  # almost every day: só ZM
MAPA_INTERNET <- c("never" = "nao", "yes, before last 12 months" = "nao", "yes, last 12 months" = "sim")
MAPA_GRAVIDA <- c("no or unsure" = "nao", "yes" = "sim")
MAPA_DECIDE <- c("respondent alone" = "participa", "respondent and husband/partner" = "participa",
                 "respondent and someone else" = "participa", "husband/partner alone" = "nao_participa",
                 "someone else" = "nao_participa", "other" = "nao_participa")
# Sem união/viuvez/separação: a pergunta de quem decide não se aplica
RUPTURA_UNIAO <- c("never in union", "widowed", "divorced", "no longer living together/separated")
MAPA_DESFECHO <- c("no" = "nao", "yes" = "sim", "don't know" = "nao_sabe")
# Local do parto (m15_1): o esquema de códigos e rótulos é próprio de cada inquérito.
# Cruza o rótulo com o grupo de código da DHS (1x domicílio, 2x-5x unidade, 96 outro) e
# interrompe se divergirem, em vez de assumir que o código sozinho está certo.
ROTULOS_PARTO_DOMICILIO <- c("respondent's home", "her home", "other home", "tba premises",
                             "on the way to the hospital")
classe_local_parto <- function(rotulo, codigo, arquivo) {
  cod <- suppressWarnings(as.numeric(codigo))
  em_dom <- rotulo %in% ROTULOS_PARTO_DOMICILIO
  grupo_dom <- !is.na(cod) & cod >= 10 & cod < 20
  grupo_us  <- !is.na(cod) & cod >= 20 & cod < 60
  outro     <- !is.na(cod) & cod == 96 & rotulo %in% "other"
  incoerente <- !is.na(rotulo) & !(
    (grupo_dom & em_dom) | (grupo_us & !em_dom) | outro | (!is.na(cod) & cod %in% c(98, 99) & grepl("know|missing", rotulo)))
  if (any(incoerente)) {
    ex <- unique(paste0(codigo[incoerente], "=", rotulo[incoerente]))
    stop(sprintf("[%s] m15_1: código e rótulo incoerentes: %s", arquivo, paste(ex, collapse = "; ")), call. = FALSE)
  }
  dplyr::case_when(is.na(rotulo) ~ "sem_nascimento_recente", grupo_dom ~ "nao", grupo_us ~ "sim",
                   TRUE ~ "outro_nao_sabe")
}

# Harmoniza um inquérito IR já preparado em texto (02a). Uma linha por mulher de 25 a 49 anos.
harmonizar_ir <- function(d, arquivo) {
  mp <- function(var, mapa) mapear_rotulo(d[[var]], mapa, var, arquivo)
  sn01 <- function(var) as.integer(mp(var, MAPA_SN) == "sim")

  # Médias do conglomerado com TODAS as mulheres de 15 a 49 anos, excluindo a
  # própria mulher; só depois restringimos à faixa etária do estudo.
  esc <- mp("v106", MAPA_ESCOLARIDADE)
  d$cg_secundaria <- media_loo(as.numeric(esc %in% "secundaria_mais"), d$v001)
  riq <- mp("v190", MAPA_RIQUEZA)
  d$cg_rico       <- media_loo(ifelse(is.na(riq), NA, as.numeric(riq %in% c("Q4", "Q5"))), d$v001)
  d$cg_visitou_us <- media_loo(sn01("v394"), d$v001)
  d <- d |>
    mutate(across(all_of(c("v001", "v002", "v003", "v005", "v007", "v012", "v201", "m14_1", "chd28")), num)) |>
    filter(v012 >= IDADE_MIN_EXTRAIDA, v012 <= IDADE_MAX)
  # recalcula os mapas sobre as linhas restantes
  mp <- function(var, mapa) mapear_rotulo(d[[var]], mapa, var, arquivo)
  sn01 <- function(var) as.integer(mp(var, MAPA_SN) == "sim")

  pais_cod <- substr(d$v000[1], 1, 2)
  desf_rot <- dplyr::coalesce(d$v484b, d$chd27)
  desf     <- mapear_rotulo(desf_rot, MAPA_DESFECHO, "v484b/chd27", arquivo)
  prob <- cbind(mp("v467b", MAPA_PROBLEMA), mp("v467c", MAPA_PROBLEMA),
                mp("v467d", MAPA_PROBLEMA), mp("v467f", MAPA_PROBLEMA))
  semanal <- cbind(mp("v157", MAPA_MIDIA), mp("v158", MAPA_MIDIA), mp("v159", MAPA_MIDIA))
  uniao_rompida <- d$v501 %in% RUPTURA_UNIAO

  tibble(
    arquivo   = arquivo,
    pais      = pais_cod,
    ano       = max(d$v007, na.rm = TRUE),
    caseid    = d$caseid,
    v001      = d$v001, v002 = d$v002, v003 = d$v003,
    conglom   = paste(pais_cod, d$v001, sep = "_"),
    estrato   = paste(pais_cod, d$v022__cod, sep = "_"),
    w_dhs     = d$v005 / 1e6,

    # ---- desfecho ----
    rastreio_resposta = dplyr::case_when(
      desf %in% c("nao", "sim") ~ "valida",
      desf %in% "nao_sabe"      ~ "nao_sabe",
      TRUE                      ~ "ausente"),
    nunca_rastreada = ifelse(desf %in% c("nao", "sim"), as.integer(desf == "nao"), NA_integer_),
    fonte_desfecho  = ifelse(!is.na(d$v484b), "v484b", ifelse(!is.na(d$chd27), "chd27", NA)),
    exame_mama      = ifelse(d$v484a %in% c("no", "yes"), as.integer(d$v484a == "yes"), NA),   # NÃO é preditor

    # ---- uso de serviços que define o desfecho secundário ----
    visitou_us_12m  = sn01("v394"),

    # ---- preditores individuais ----
    idade        = d$v012,
    faixa_etaria = cut(d$v012, c(24, 29, 34, 39, 44, 49),
                       labels = c("25-29", "30-34", "35-39", "40-44", "45-49")),
    escolaridade = fator_na(mp("v106", MAPA_ESCOLARIDADE), c("nenhuma", "primaria", "secundaria_mais")),
    estado_civil = fator_na(mp("v501", MAPA_ESTADO_CIVIL), c("unida", "nunca_unida", "ex_unida")),
    paridade     = fator_na(cut(d$v201, c(-1, 0, 2, 4, Inf),
                                labels = c("0", "1-2", "3-4", "5+")), c("0", "1-2", "3-4", "5+")),
    trabalha     = fator_na(mp("v714", MAPA_SN), c("nao", "sim")),
    riqueza      = fator_na(mp("v190", MAPA_RIQUEZA), paste0("Q", 1:5)),
    residencia   = fator_na(mp("v025", MAPA_RESIDENCIA), c("urbana", "rural")),
    chefe_mulher = fator_na(mp("v151", MAPA_CHEFE), c("nao", "sim")),
    seguro_saude = fator_na(mp("v481", MAPA_SN), c("nao", "sim")),
    prob_permissao = fator_na(prob[, 1], c("nao", "sim")),
    prob_dinheiro  = fator_na(prob[, 2], c("nao", "sim")),
    prob_distancia = fator_na(prob[, 3], c("nao", "sim")),
    prob_sozinha   = fator_na(prob[, 4], c("nao", "sim")),
    n_problemas_acesso = rowSums(prob == "sim", na.rm = TRUE),
    visitou_us   = fator_na(mp("v394", MAPA_SN), c("nao", "sim")),
    contracepcao = fator_na(mp("v313", MAPA_CONTRACEPCAO), c("nenhum", "tradicional", "moderno")),
    testou_hiv   = fator_na(mp("v781", MAPA_SN), c("nao", "sim")),
    midia_semanal = fator_na(ifelse(rowSums(!is.na(semanal)) == 0, NA,
                                    ifelse(rowSums(semanal == "sim", na.rm = TRUE) > 0, "sim", "nao")),
                             c("nao", "sim")),
    internet_12m = fator_na(mp("v171a", MAPA_INTERNET), c("nao", "sim")),
    celular      = fator_na(mp("v169a", MAPA_SN), c("nao", "sim")),
    decide_saude = fator_na(ifelse(uniao_rompida, "nao_se_aplica", mp("v743a", MAPA_DECIDE)),
                            c("participa", "nao_participa", "nao_se_aplica")),
    gravida      = fator_na(mp("v213", MAPA_GRAVIDA), c("nao", "sim")),
    pn_ult_nasc  = fator_na(dplyr::case_when(
      is.na(d$m14_1) ~ "sem_nascimento_recente",
      d$m14_1 == 0 ~ "0", d$m14_1 %in% 1:3 ~ "1-3",
      d$m14_1 >= 4 & d$m14_1 < 90 ~ "4+",
      TRUE ~ "nao_sabe"), c("sem_nascimento_recente", "0", "1-3", "4+", "nao_sabe")),
    parto_inst   = fator_na(classe_local_parto(d$m15_1, d$m15_1__cod, arquivo),
                            c("sem_nascimento_recente", "nao", "sim", "outro_nao_sabe")),

    # ---- preditores de conglomerado (leave-one-out) ----
    cg_secundaria = d$cg_secundaria,
    cg_rico       = d$cg_rico,
    cg_visitou_us = d$cg_visitou_us,
    anos_ult_teste = d$chd28
  )
}

# Liga o resultado do teste de HIV (arquivo AR) quando o inquérito tem biomarcador
ligar_hiv <- function(base, arq_ar) {
  ar <- ler_parquet_cols(arq_ar, c("hivclust", "hivnumb", "hivline", "hiv03")) |>
    mutate(across(everything(), num))
  base |>
    left_join(ar, by = c(v001 = "hivclust", v002 = "hivnumb", v003 = "hivline")) |>
    mutate(hiv_status = dplyr::case_when(
      hiv03 == 0 ~ "negativo", hiv03 %in% 1:3 ~ "positivo", TRUE ~ NA_character_)) |>
    select(-hiv03)
}

# ---- Especificação dos preditores -------------------------------------------
PRED_INDIVIDUAIS <- c(
  "idade", "escolaridade", "estado_civil", "paridade", "trabalha", "riqueza",
  "residencia", "chefe_mulher", "seguro_saude", "prob_permissao", "prob_dinheiro",
  "prob_distancia", "prob_sozinha", "visitou_us", "contracepcao", "testou_hiv",
  "midia_semanal", "internet_12m", "celular", "decide_saude", "gravida",
  "pn_ult_nasc", "parto_inst")
PRED_CONGLOMERADO <- c("cg_secundaria", "cg_rico", "cg_visitou_us")
PRED_PRINCIPAIS   <- c(PRED_INDIVIDUAIS, PRED_CONGLOMERADO)

# Rótulos para tabelas e figuras
ROTULOS <- c(
  idade = "Idade", escolaridade = "Escolaridade", estado_civil = "Estado civil",
  paridade = "Paridade", trabalha = "Trabalha", riqueza = "Quintil de riqueza",
  residencia = "Residência", chefe_mulher = "Chefe do domicílio mulher",
  seguro_saude = "Seguro de saúde", prob_permissao = "Problema: permissão",
  prob_dinheiro = "Problema: dinheiro", prob_distancia = "Problema: distância",
  prob_sozinha = "Problema: ir sozinha", visitou_us = "Visitou unidade (12 m)",
  contracepcao = "Contracepção", testou_hiv = "Já testou HIV",
  midia_semanal = "Mídia semanal", internet_12m = "Internet (12 m)",
  celular = "Tem celular", decide_saude = "Decide sobre a própria saúde",
  gravida = "Grávida", pn_ult_nasc = "Pré-natal, último nascimento",
  parto_inst = "Parto institucional, último nascimento",
  cg_secundaria = "Conglomerado: % secundária+", cg_rico = "Conglomerado: % Q4-Q5",
  cg_visitou_us = "Conglomerado: % visitou unidade",
  faixa_etaria = "Faixa etária (anos)", n_problemas_acesso = "Nº de problemas de acesso (0-4)",
  hiv_status = "Estado de HIV")

NOMES_PAIS <- c(
  BF = "Burkina Faso", CD = "RD Congo", CI = "Côte d'Ivoire", ET = "Etiópia",
  GH = "Gana", KE = "Quênia", LS = "Lesoto", ML = "Mali", MW = "Malawi",
  MZ = "Moçambique", NG = "Nigéria", RW = "Ruanda", SN = "Senegal",
  TZ = "Tanzânia", ZM = "Zâmbia", AO = "Angola", GM = "Gâmbia", MD = "Madagascar")

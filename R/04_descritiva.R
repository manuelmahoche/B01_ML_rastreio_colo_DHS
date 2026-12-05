# =============================================================================
# 04_descritiva.R | análise exploratória para o artigo
# Estimativas com o desenho amostral (estrato e conglomerado por país):
#   - dentro do país: peso DHS original (w_dhs)
#   - agregado: peso do esquema principal (w_treino)
# n é a contagem bruta; as porcentagens são ponderadas.
# Saídas (output/tabelas):
#   04_caracteristicas_inqueritos       descrição dos 13 inquéritos
#   04_prevalencia_nunca_rastreio_pais  prevalência por país e agregada (IC 95%)
#   04_prevalencia_metanalise           efeitos aleatórios, I2 e intervalo de predição
#   04_prevalencia_oportunidade_perdida_pais
#   04_tabela1_por_desfecho_{com,sem}_ausentes   Tabela 1 por desfecho, com p-valores
#   04_bivariada_categoricas / _numericas        versão numérica completa
#   04_tabela1_caracteristicas[_sem_ausentes]    Tabela 1 por país
#   04_ausentes_preditores[_wide]                dados ausentes por preditor e país
#   04_prevalencia_por_subgrupo, 04_prevalencia_pais_subgrupo, 04_desigualdades_pais
#   04_associacao_preditores                     V de Cramér entre preditores
# Figuras: 14_figuras.R
# =============================================================================
source(here::here("R", "00_config.R"))
library(survey)

base <- arrow::read_parquet(file.path(DIR_DERIV, "base_analitica_pesos.parquet"))
esquema <- readLines(file.path(DIR_DERIV, "esquema_peso_usado.txt"))
G_NUNCA <- "Nunca rastreada"; G_JA <- "Já rastreada"

an <- base |>
  filter(pop_principal, rastreio_resposta == "valida") |>
  mutate(desfecho = factor(ifelse(nunca_rastreada == 1, G_NUNCA, G_JA), levels = c(G_NUNCA, G_JA)),
         pais = droplevels(pais), pais_chr = as.character(pais), y = as.integer(nunca_rastreada == 1))

desenho <- function(d, w) svydesign(ids = ~conglom, strata = ~estrato, weights = as.formula(paste0("~", w)),
                                    data = d, nest = TRUE)
ds_all <- desenho(an, "w_treino")

# ---- Utilitários -------------------------------------------------------------
fmt_p  <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
fmt_np <- function(n, p) ifelse(is.na(p), as.character(n), sprintf("%d (%.1f)", n, p))
wm  <- function(x, w) sum(w * x) / sum(w)
wsd <- function(x, w) sqrt(sum(w * (x - wm(x, w))^2) / sum(w))

ROT <- c(ROTULOS, faixa_etaria = "Faixa etária (anos)", n_problemas_acesso = "Nº de problemas de acesso (0-4)")
rot <- function(v) unname(ifelse(v %in% names(ROT), ROT[v], v))
txt <- rotulo_nivel

CATS <- c(PRED_INDIVIDUAIS[vapply(an[PRED_INDIVIDUAIS], is.factor, logical(1))], "faixa_etaria")
CATS <- c("faixa_etaria", setdiff(CATS, "faixa_etaria"))
NUMS <- c("idade", "n_problemas_acesso", PRED_CONGLOMERADO)
ESC  <- c(idade = 1, n_problemas_acesso = 1, cg_secundaria = 100, cg_rico = 100, cg_visitou_us = 100)
ROT["cg_secundaria"] <- "Conglomerado: % com secundária+"; ROT["cg_rico"] <- "Conglomerado: % em Q4-Q5"
ROT["cg_visitou_us"] <- "Conglomerado: % que visitou unidade"
ORDEM <- c("idade", CATS, "n_problemas_acesso", PRED_CONGLOMERADO)

# Contagens e porcentagens (com e sem a categoria "ausente") por grupo
contagens <- function(dl, v) {
  niv <- levels(an[[v]])
  dl |>
    transmute(grupo, nivel = as.character(.data[[v]]), wt) |>
    group_by(grupo, nivel) |> summarise(n = n(), w = sum(wt), .groups = "drop") |>
    complete(grupo, nivel = niv, fill = list(n = 0L, w = 0)) |>
    group_by(grupo) |>
    mutate(pct_com = 100 * w / sum(w),
           pct_sem = ifelse(nivel == "ausente", NA_real_, 100 * w / sum(w[nivel != "ausente"]))) |>
    ungroup() |>
    mutate(variavel = v, ordem = match(nivel, niv))
}
resumo_num <- function(dl, v) {
  dl |> group_by(grupo) |>
    summarise(n = n(), media = wm(.data[[v]], wt) * ESC[[v]], dp = wsd(.data[[v]], wt) * ESC[[v]], .groups = "drop") |>
    mutate(variavel = v)
}

# =============================================================================
# 1. Inquéritos e prevalência por país
# =============================================================================
prev_pais <- purrr::map_dfr(split(an, an$pais), function(d) {
  ds <- desenho(d, "w_dhs")
  e <- svyciprop(~I(nunca_rastreada == 1), ds, method = "logit")
  tibble(pais = as.character(d$pais[1]), nome_pais = NOMES_PAIS[as.character(d$pais[1])],
         n = nrow(d), n_rastreadas = sum(d$nunca_rastreada == 0), n_nunca = sum(d$nunca_rastreada == 1),
         prev_nunca = 100 * as.numeric(e), ic_inf = 100 * attr(e, "ci")[1], ic_sup = 100 * attr(e, "ci")[2])
})
e <- svyciprop(~I(nunca_rastreada == 1), ds_all, method = "logit")
prev_pais <- bind_rows(prev_pais, tibble(
  pais = "Total", nome_pais = paste0("Agregado (peso ", esquema, ")"),
  n = nrow(an), n_rastreadas = sum(an$nunca_rastreada == 0), n_nunca = sum(an$nunca_rastreada == 1),
  prev_nunca = 100 * as.numeric(e), ic_inf = 100 * attr(e, "ci")[1], ic_sup = 100 * attr(e, "ci")[2]))
write.csv(select(prev_pais, -n_nunca), file.path(DIR_TAB, "04_prevalencia_nunca_rastreio_pais.csv"), row.names = FALSE)

# Metanálise da prevalência (logit, efeitos aleatórios): heterogeneidade entre países
meta_prev <- meta_prevalencia(prev_pais)   # IC normal e intervalo de predição t(K-2): funcoes/f_pipeline.R
write.csv(meta_prev, file.path(DIR_TAB, "04_prevalencia_metanalise.csv"), row.names = FALSE)

# Descrição dos inquéritos incluídos
fluxo <- read.csv(file.path(DIR_TAB, "02_fluxograma_selecao.csv")) |> filter(pais != "Total")
carac_inq <- an |>
  group_by(pais = pais_chr) |>
  summarise(ano = max(ano), fonte_desfecho = paste(sort(unique(fonte_desfecho)), collapse = "/"),
            n_conglomerados = n_distinct(conglom), n_estratos = n_distinct(estrato),
            idade_media = wm(idade, w_dhs)) |>
  left_join(select(fluxo, pais, n_30_49, excl_nao_sabe, excl_ausente, excl_peso_zero_30_49), by = "pais") |>
  left_join(select(prev_pais, pais, nome_pais, n_analitico = n, n_nunca, n_rastreadas, prev_nunca, ic_inf, ic_sup), by = "pais") |>
  mutate(pct_respondeu = round(100 * n_analitico / n_30_49, 1), idade_media = round(idade_media, 1)) |>
  relocate(nome_pais, .after = pais)
write.csv(carac_inq, file.path(DIR_TAB, "04_caracteristicas_inqueritos.csv"), row.names = FALSE)

# Desfecho secundário: entre as que visitaram unidade nos 12 meses
an2 <- filter(an, visitou_us_12m %in% 1)
prev_sec <- purrr::map_dfr(split(an2, an2$pais), function(d) {
  ds <- desenho(d, "w_dhs")
  e <- svyciprop(~I(nunca_rastreada == 1), ds, method = "logit")
  tibble(pais = as.character(d$pais[1]), n = nrow(d), prev_oportunidade_perdida = 100 * as.numeric(e),
         ic_inf = 100 * attr(e, "ci")[1], ic_sup = 100 * attr(e, "ci")[2])
})
write.csv(prev_sec, file.path(DIR_TAB, "04_prevalencia_oportunidade_perdida_pais.csv"), row.names = FALSE)

# =============================================================================
# 2. Tabela 1 por desfecho: bivariada com p-valores
# =============================================================================
dl_out <- bind_rows(mutate(an, grupo = as.character(desfecho), wt = w_treino),
                    mutate(an, grupo = "Total", wt = w_treino))

# V de Cramér
cramer <- function(a, b) {
  t <- table(a, b); t <- t[rowSums(t) > 0, colSums(t) > 0, drop = FALSE]
  if (min(dim(t)) < 2) return(NA_real_)
  as.numeric(sqrt(suppressWarnings(chisq.test(t, correct = FALSE)$statistic) / (sum(t) * (min(dim(t)) - 1))))
}
sem_aus <- function(x) { x <- as.character(x); x[x == "ausente"] <- NA; factor(x) }

bivar_cat <- purrr::map_dfr(CATS, function(v) {
  ct <- contagens(dl_out, v)
  x  <- sem_aus(an[[v]])
  # testes só entre as observadas: Rao-Scott e Wald ajustado por país (quasibinomial)
  d <- ds_all; d$variables$vobs <- x
  d <- subset(d, !is.na(vobs))
  p_rs <- tryCatch(suppressWarnings(svychisq(~vobs + desfecho, d, statistic = "F")$p.value), error = function(e) NA_real_)
  p_aj <- tryCatch(suppressWarnings(
    regTermTest(svyglm(y ~ pais + vobs, d, family = quasibinomial()), ~vobs, method = "Wald")$p),
    error = function(e) NA_real_)
  # prevalência de nunca rastreio dentro de cada categoria (linha)
  d2 <- ds_all; d2$variables$nv <- as.character(an[[v]])
  pr <- tryCatch(suppressWarnings(
    svyby(~y, ~nv, d2, svyciprop, method = "logit", vartype = "ci")), error = function(e) NULL)
  pr <- if (is.null(pr)) tibble(nivel = character(), prev_linha = numeric(), lic = numeric(), lsc = numeric()) else
    tibble(nivel = as.character(pr$nv), prev_linha = 100 * pr$y, lic = 100 * pr$ci_l, lsc = 100 * pr$ci_u)
  ct |>
    pivot_wider(id_cols = c(variavel, nivel, ordem), names_from = grupo, values_from = c(n, pct_com, pct_sem)) |>
    left_join(pr, by = "nivel") |>
    mutate(p_rao_scott = p_rs, p_ajustado_pais = p_aj, v_cramer = cramer(x, an$desfecho),
           n_ausente_total = sum(an[[v]] == "ausente"), pct_ausente_total = 100 * wm(an[[v]] == "ausente", an$w_treino))
}) |>
  filter(n_Total > 0) |>   # categorias vazias na população-alvo (ex.: 25-29, ausente)
  mutate(rotulo = rot(variavel), .after = variavel)
names(bivar_cat) <- gsub(G_NUNCA, "nunca", gsub(G_JA, "ja", names(bivar_cat)))
write.csv(bivar_cat, file.path(DIR_TAB, "04_bivariada_categoricas.csv"), row.names = FALSE)

bivar_num <- purrr::map_dfr(NUMS, function(v) {
  r <- resumo_num(dl_out, v) |> select(grupo, media, dp) |>
    pivot_wider(names_from = grupo, values_from = c(media, dp))
  d <- ds_all; d$variables$x <- an[[v]]
  p_t  <- tryCatch(svyttest(x ~ desfecho, d)$p.value, error = function(e) NA_real_)
  p_aj <- tryCatch(suppressWarnings(regTermTest(svyglm(y ~ pais + x, d, family = quasibinomial()), ~x, method = "Wald")$p),
                   error = function(e) NA_real_)
  g1 <- an$desfecho == G_NUNCA
  dpool <- sqrt((wsd(an[[v]][g1], an$w_treino[g1])^2 + wsd(an[[v]][!g1], an$w_treino[!g1])^2) / 2)
  mutate(r, variavel = v, rotulo = rot(v), p_svyttest = p_t, p_ajustado_pais = p_aj,
         dpm = (wm(an[[v]][g1], an$w_treino[g1]) - wm(an[[v]][!g1], an$w_treino[!g1])) / dpool, .before = 1)
})
names(bivar_num) <- gsub(G_NUNCA, "nunca", gsub(G_JA, "ja", names(bivar_num)))
write.csv(bivar_num, file.path(DIR_TAB, "04_bivariada_numericas.csv"), row.names = FALSE)

# ---- Tabela 1 formatada (por desfecho) ---------------------------------------
formatar_desfecho <- function(sem) {
  pc <- if (sem) "pct_sem" else "pct_com"
  cab <- tibble(Variável = "N (mulheres de 30-49 anos)", Categoria = "",
                Total = sprintf("%d", sum(an$desfecho == G_NUNCA) + sum(an$desfecho == G_JA)),
                `Nunca rastreada` = sprintf("%d (%.1f)", sum(an$desfecho == G_NUNCA), 100 * wm(an$y, an$w_treino)),
                `Já rastreada` = sprintf("%d (%.1f)", sum(an$desfecho == G_JA), 100 * (1 - wm(an$y, an$w_treino))),
                `Ausentes, n (%)` = "", `Prevalência na categoria, % (IC 95%)` = "",
                `p (Rao-Scott)` = "", `p (ajustado por país)` = "", `Tamanho do efeito` = "")
  corpo <- purrr::map_dfr(ORDEM, function(v) {
    if (v %in% NUMS) {
      b <- bivar_num[bivar_num$variavel == v, ]
      f <- function(g) sprintf("%.1f (%.1f)", b[[paste0("media_", g)]], b[[paste0("dp_", g)]])
      return(tibble(Variável = rot(v), Categoria = "média (DP)", Total = f("Total"), `Nunca rastreada` = f("nunca"),
                    `Já rastreada` = f("ja"), `Ausentes, n (%)` = "0 (0.0)", `Prevalência na categoria, % (IC 95%)` = "",
                    `p (Rao-Scott)` = fmt_p(b$p_svyttest), `p (ajustado por país)` = fmt_p(b$p_ajustado_pais),
                    `Tamanho do efeito` = sprintf("DPM %.2f", b$dpm)))
    }
    b <- bivar_cat[bivar_cat$variavel == v, ] |> arrange(ordem)
    if (sem) b <- filter(b, nivel != "ausente")
    pct <- function(g) b[[paste0(pc, "_", g)]]
    tibble(Variável = c(rot(v), rep("", nrow(b) - 1)), Categoria = txt(b$nivel),
           Total = fmt_np(b$n_Total, pct("Total")), `Nunca rastreada` = fmt_np(b$n_nunca, pct("nunca")),
           `Já rastreada` = fmt_np(b$n_ja, pct("ja")),
           `Ausentes, n (%)` = c(sprintf("%d (%.1f)", b$n_ausente_total[1], b$pct_ausente_total[1]), rep("", nrow(b) - 1)),
           `Prevalência na categoria, % (IC 95%)` = ifelse(is.na(b$prev_linha), "",
              sprintf("%.1f (%.1f-%.1f)", b$prev_linha, b$lic, b$lsc)),
           `p (Rao-Scott)` = c(fmt_p(b$p_rao_scott[1]), rep("", nrow(b) - 1)),
           `p (ajustado por país)` = c(fmt_p(b$p_ajustado_pais[1]), rep("", nrow(b) - 1)),
           `Tamanho do efeito` = c(sprintf("V %.2f", b$v_cramer[1]), rep("", nrow(b) - 1)))
  })
  bind_rows(cab, corpo)
}
write.csv(formatar_desfecho(FALSE), file.path(DIR_TAB, "04_tabela1_por_desfecho_com_ausentes.csv"), row.names = FALSE)
write.csv(formatar_desfecho(TRUE),  file.path(DIR_TAB, "04_tabela1_por_desfecho_sem_ausentes.csv"), row.names = FALSE)

# =============================================================================
# 3. Tabela 1 por país (peso DHS dentro do país; peso principal no total)
# =============================================================================
dl_pais <- bind_rows(mutate(an, grupo = pais_chr, wt = w_dhs), mutate(an, grupo = "Total", wt = w_treino))
ordem_g <- c(levels(an$pais), "Total")
tab_pais_cat <- purrr::map_dfr(CATS, \(v) contagens(dl_pais, v))
tab_pais_num <- purrr::map_dfr(NUMS, \(v) resumo_num(dl_pais, v))

formatar_pais <- function(sem) {
  pc <- if (sem) "pct_sem" else "pct_com"
  cab <- dl_pais |> count(grupo) |> mutate(grupo = factor(grupo, ordem_g)) |> arrange(grupo) |>
    transmute(grupo, v = as.character(n)) |> pivot_wider(names_from = grupo, values_from = v) |>
    mutate(Variável = "N (mulheres de 30-49 anos)", Categoria = "", .before = 1)
  corpo <- purrr::map_dfr(ORDEM, function(v) {
    if (v %in% NUMS) {
      b <- filter(tab_pais_num, variavel == v) |> mutate(grupo = factor(grupo, ordem_g)) |> arrange(grupo)
      return(tibble(Variável = rot(v), Categoria = "média (DP)") |>
               bind_cols(setNames(as.list(sprintf("%.1f (%.1f)", b$media, b$dp)), as.character(b$grupo))))
    }
    b <- filter(tab_pais_cat, variavel == v)
    if (sem) b <- filter(b, nivel != "ausente")
    b <- filter(b, ave(n, nivel, FUN = sum) > 0)
    b |> mutate(txt_ = fmt_np(n, .data[[pc]]), grupo = factor(grupo, ordem_g)) |>
      select(ordem, nivel, grupo, txt_) |> pivot_wider(names_from = grupo, values_from = txt_) |> arrange(ordem) |>
      mutate(Variável = c(rot(v), rep("", n() - 1)), Categoria = txt(nivel), .before = 1) |> select(-ordem, -nivel)
  })
  bind_rows(cab, corpo)
}
write.csv(formatar_pais(FALSE), file.path(DIR_TAB, "04_tabela1_caracteristicas.csv"), row.names = FALSE)
write.csv(formatar_pais(TRUE),  file.path(DIR_TAB, "04_tabela1_caracteristicas_sem_ausentes.csv"), row.names = FALSE)

# =============================================================================
# 4. Dados ausentes por preditor (contagens brutas)
# =============================================================================
vars_cat_pred <- PRED_PRINCIPAIS[vapply(an[PRED_PRINCIPAIS], is.factor, logical(1))]
aus_long <- purrr::map_dfr(vars_cat_pred, function(v) {
  falt <- an[[v]] == "ausente"
  bind_rows(
    tibble(grupo = an$pais_chr, falt) |> group_by(grupo) |> summarise(n = n(), n_ausente = sum(falt), .groups = "drop"),
    tibble(grupo = "Total", n = length(falt), n_ausente = sum(falt)),
    tibble(grupo = as.character(an$desfecho), falt) |> group_by(grupo) |> summarise(n = n(), n_ausente = sum(falt), .groups = "drop")
  ) |> mutate(variavel = v, rotulo = rot(v), pct_ausente = 100 * n_ausente / n,
              estrutural = n_ausente == n)    # variável não coletada naquele inquérito
})
write.csv(aus_long, file.path(DIR_TAB, "04_ausentes_preditores.csv"), row.names = FALSE)
aus_wide <- aus_long |> filter(!grupo %in% c(G_NUNCA, G_JA)) |>
  mutate(txt_ = sprintf("%d (%.1f)", n_ausente, pct_ausente), grupo = factor(grupo, ordem_g)) |>
  select(rotulo, grupo, txt_) |> pivot_wider(names_from = grupo, values_from = txt_)
write.csv(aus_wide, file.path(DIR_TAB, "04_ausentes_preditores_wide.csv"), row.names = FALSE)

# =============================================================================
# 5. Prevalência por subgrupo: agregada, por país e desigualdades
# =============================================================================
prev_sub <- bivar_cat |>
  filter(nivel != "ausente", !is.na(prev_linha)) |>
  transmute(variavel, nivel, n = n_Total, prev_nunca = prev_linha, ic_inf = lic, ic_sup = lsc)
write.csv(prev_sub, file.path(DIR_TAB, "04_prevalencia_por_subgrupo.csv"), row.names = FALSE)

EIXOS <- list(riqueza = c(ref = "Q1", comp = "Q5"),
              escolaridade = c(ref = "nenhuma", comp = "secundaria_mais"),
              residencia = c(ref = "rural", comp = "urbana"))
prev_ps <- list(); desig <- list()
for (p in levels(an$pais)) {
  dp <- filter(an, pais_chr == p); ds <- desenho(dp, "w_dhs")
  for (ax in names(EIXOS)) {
    ds$variables$nv <- as.character(dp[[ax]])
    r <- tryCatch(suppressWarnings(svyby(~y, ~nv, subset(ds, nv != "ausente"), svyciprop, method = "logit", vartype = "ci")),
                  error = function(e) NULL)
    if (!is.null(r)) prev_ps[[length(prev_ps) + 1]] <- tibble(
      pais = p, eixo = ax, nivel = as.character(r$nv), n = as.integer(table(dp[[ax]])[as.character(r$nv)]),
      prev_nunca = 100 * r$y, ic_inf = 100 * r$ci_l, ic_sup = 100 * r$ci_u)
    # diferença absoluta (referência desfavorecida menos favorecida), pontos percentuais
    dd <- subset(ds, nv %in% EIXOS[[ax]])
    dd$variables$favor <- as.integer(dd$variables$nv == EIXOS[[ax]][["comp"]])
    m <- tryCatch(suppressWarnings(svyglm(y ~ favor, dd)), error = function(e) NULL)
    if (!is.null(m)) {
      ci <- confint(m)["favor", ]
      desig[[length(desig) + 1]] <- tibble(pais = p, eixo = ax, referencia = EIXOS[[ax]][["ref"]],
        comparacao = EIXOS[[ax]][["comp"]], dif_pp = -100 * coef(m)[["favor"]],
        ic_inf = -100 * ci[[2]], ic_sup = -100 * ci[[1]])
    }
  }
}
prev_ps <- bind_rows(prev_ps); desig <- bind_rows(desig)
write.csv(prev_ps, file.path(DIR_TAB, "04_prevalencia_pais_subgrupo.csv"), row.names = FALSE)
write.csv(desig,   file.path(DIR_TAB, "04_desigualdades_pais.csv"), row.names = FALSE)

# =============================================================================
# 6. Associação entre preditores (colinearidade): V de Cramér, só observadas
# =============================================================================
cv <- vars_cat_pred
assoc <- expand.grid(a = cv, b = cv, stringsAsFactors = FALSE) |> filter(match(a, cv) < match(b, cv)) |>
  mutate(v_cramer = purrr::map2_dbl(a, b, function(x, y) {
    xa <- sem_aus(an[[x]]); xb <- sem_aus(an[[y]]); ok <- !is.na(xa) & !is.na(xb)
    cramer(xa[ok], xb[ok])
  }))
write.csv(assoc, file.path(DIR_TAB, "04_associacao_preditores.csv"), row.names = FALSE)

# As figuras saem do 14_figuras.R, a partir destas tabelas.
tot <- prev_pais$prev_nunca[prev_pais$pais == "Total"]
message("Prevalência agregada de nunca rastreio: ", round(tot, 1), "% | efeitos aleatórios: ",
        round(meta_prev$prev_combinada, 1), "% (I² ", round(meta_prev$I2), "%)")

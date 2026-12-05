# r04_referencias.R | análise 4: modelos de referência simples nas duas validações
#   logistica    regressão logística sem penalização, mesma matriz do elastic net
#   prevalencia  só a prevalência ponderada do país no treino (CV) ou dos países de treino (LOCO)
#   hiv          um único preditor (teste de HIV prévio): prevalência por categoria no treino (Tabela S14)
RAIZ <- here::here()
source(file.path(RAIZ, "R", "00_config.R")); source(file.path(RAIZ, "R", "revisao", "r00_resumo.R"))
suppressMessages({ library(future); library(furrr) })
an <- dados_de("principal"); preds <- preditores_para("primario")

ajusta_ref <- function(modelo, tr, te, semente, validacao) {
  tr$w_treino_fold <- tr$w_treino / mean(tr$w_treino)
  if (modelo == "logistica") {
    des <- preparar_desenho(tr, preds, splines_idade = TRUE)
    f <- suppressWarnings(glm.fit(cbind(1, aplicar_desenho(des, tr)), tr$nunca_rastreada, weights = tr$w_treino_fold, family = binomial()))
    b <- f$coefficients; b[is.na(b)] <- 0
    as.numeric(plogis(cbind(1, aplicar_desenho(des, te)) %*% b))
  } else if (modelo == "prevalencia") {
    geral <- weighted.mean(tr$nunca_rastreada, tr$w_treino_fold)
    if (validacao == "loco") return(rep(geral, nrow(te)))
    pp <- vapply(split(seq_len(nrow(tr)), droplevels(tr$pais)), function(i) weighted.mean(tr$nunca_rastreada[i], tr$w_treino_fold[i]), 0)
    as.numeric(pp[as.character(te$pais)])
  } else {
    # como na Tabela S14: risco = prevalência ponderada em cada categoria do teste de HIV no treino
    # (categoria sem mulheres no treino, p. ex. "ausente" quando o Mali fica de fora: prevalência global do treino)
    ct <- as.character(tr$testou_hiv)
    pc <- vapply(split(seq_len(nrow(tr)), ct), function(i) weighted.mean(tr$nunca_rastreada[i], tr$w_treino_fold[i]), 0)
    p <- as.numeric(pc[as.character(te$testou_hiv)])
    ifelse(is.na(p), weighted.mean(tr$nunca_rastreada, tr$w_treino_fold), p)
  }
}
modelos <- c("logistica", "prevalencia", "hiv")
gcv <- expand.grid(k = 1:CV_PARTICOES, r = 1:CV_REPETICOES, modelo = modelos, stringsAsFactors = FALSE)
glo <- expand.grid(pais = levels(droplevels(an$pais)), modelo = modelos, stringsAsFactors = FALSE)
um_cv <- function(i) {
  g <- gcv[i, ]; antes <- RNGkind("L'Ecuyer-CMRG"); fold <- folds_grupo(an$conglom, CV_PARTICOES, semente = SEMENTE + g$r); RNGkind(antes[1])  # mesmas partições dos modelos principais
  tibble(cenario = "referencia", modelo = g$modelo, repeticao = g$r, particao = g$k, linha = which(fold == g$k),
         p = ajusta_ref(g$modelo, an[fold != g$k, ], an[fold == g$k, ], SEMENTE + 100 * g$r + g$k, "cv"))
}
um_lo <- function(i) {
  g <- glo[i, ]
  tibble(cenario = "referencia", modelo = g$modelo, pais_fora = g$pais, linha = which(an$pais == g$pais),
         p = ajusta_ref(g$modelo, an[an$pais != g$pais, ], an[an$pais == g$pais, ], SEMENTE, "loco"))
}
cv <- bind_rows(lapply(seq_len(nrow(gcv)), um_cv))
lo <- bind_rows(lapply(seq_len(nrow(glo)), um_lo))
arrow::write_parquet(cv, file.path(DIR_MOD, "r04_cv.parquet")); arrow::write_parquet(lo, file.path(DIR_MOD, "r04_loco.parquet"))

tcv <- linha_cv(oof_de(cv, an)) |>
  mutate(across(c(inclinacao), ~ ifelse(is.finite(.x), .x, NA)))
salvar(tcv, "T4_referencias_cv.csv")
lo2 <- loco_de(lo, an)
r1 <- linha_loco(filter(lo2, modelo == "logistica"))
r2 <- linha_loco(filter(lo2, modelo != "logistica"), com_ici = FALSE)
salvar(bind_rows(r1$linha, r2$linha), "T4_referencias_loco.csv")
salvar(bind_rows(r1$por_pais, r2$por_pais), "T4_referencias_loco_por_pais.csv")
salvar(bind_rows(r1$meta, r2$meta), "T4_referencias_loco_metanalise.csv")
print(as.data.frame(tcv)); print(as.data.frame(bind_rows(r1$linha, r2$linha)[, 1:8]))
sessionInfo()

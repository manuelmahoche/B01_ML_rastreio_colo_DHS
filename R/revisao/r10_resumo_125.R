# r10_resumo_125.R | reprodução dos números do artigo e tabelas das análises 1, 2 e 5
set.seed(2025)
RAIZ <- here::here()
source(file.path(RAIZ, "R", "00_config.R")); source(file.path(RAIZ, "R", "revisao", "r00_resumo.R"))
source(file.path(RAIZ, "R", "revisao", "r00_boot.R"))
XLSX <- Sys.getenv("P07_XLSX")
an <- dados_de("principal")

# ---- Reprodução -------------------------------------------------------------
cvp <- le_pred("principal", "cv")
res <- resumir_cv(an, list(pred = cvp), B = BOOT_IC)
salvar(res$global, "R0_reproducao_cv_medidas_globais.csv")
ref <- readxl::read_excel(XLSX, "x_06_cv_medidas_globais")
comp <- inner_join(res$global, ref, by = c("modelo", "medida"), suffix = c("_novo", "_artigo")) |>
  mutate(dif = estimativa_novo - estimativa_artigo) |> select(modelo, medida, estimativa_artigo, estimativa_novo, dif)
salvar(comp, "R0_reproducao_cv_comparacao.csv")
lop <- loco_de(le_pred("principal", "loco"), an)
L <- linha_loco(lop)
salvar(L$linha, "R0_reproducao_loco_linha.csv"); salvar(L$por_pais, "R0_reproducao_loco_por_pais.csv"); salvar(L$meta, "R0_reproducao_loco_metanalise.csv")
refm <- readxl::read_excel(XLSX, "x_07_loco_metanalise") |> filter(!excluiu_paises_com_ressalva)
compm <- inner_join(L$meta, refm, by = c("modelo", "medida"), suffix = c("_novo", "_artigo")) |>
  mutate(dif = estimativa_novo - estimativa_artigo) |> select(modelo, medida, estimativa_artigo, estimativa_novo, dif)
salvar(compm, "R0_reproducao_loco_comparacao.csv")
cat("== Maior diferença CV (artigo x reprodução), por modelo\n")
print(comp |> filter(medida %in% c("auroc", "brier_escalonado", "inclinacao", "oe")) |> group_by(modelo) |> summarise(max_dif = max(abs(dif))))
cat("== Maior diferença LOCO (metanálise), por modelo\n")
print(compm |> filter(medida %in% c("auroc", "inclinacao", "oe")) |> group_by(modelo) |> summarise(max_dif = max(abs(dif))))
arrow::write_parquet(res$oof, file.path(DIR_MOD, "06_previsoes_cv.parquet"))
arrow::write_parquet(select(lop, -w_pool, -pais), file.path(DIR_MOD, "07_previsoes_loco.parquet"))

# ---- Análise 1: variáveis de conglomerado -------------------------------------
nomes <- c(principal = "Original (média do conglomerado sem a própria mulher)",
           cluster_treino = "Teste recebe só informação do treino", sem_cluster = "Sem variáveis de conglomerado")
t1 <- list(); t1lp <- list()
for (cn in names(nomes)) {
  c1 <- le_pred(cn, "cv"); c1 <- filter(c1, modelo %in% c("glmnet", "xgboost")) |> mutate(cenario = cn)
  l1 <- le_pred(cn, "loco"); l1 <- filter(l1, modelo %in% c("glmnet", "xgboost")) |> mutate(cenario = cn)
  a <- linha_cv(oof_de(c1, an)) |> mutate(validacao = "Validação cruzada")
  b <- linha_loco(loco_de(l1, an))
  t1[[cn]] <- bind_rows(a, mutate(b$linha, validacao = "Entre países"))
  t1lp[[cn]] <- b$por_pais
}
t1 <- bind_rows(t1) |> mutate(versao = nomes[cenario]) |> relocate(validacao, versao, modelo)
salvar(t1, "T1_cluster_original_vs_corrigido.csv"); salvar(bind_rows(t1lp), "T1_cluster_loco_por_pais.csv")

# ---- Análise 2: validação cruzada aninhada 5 x 5 -------------------------------
atual <- le_pred("principal", "cv") |> filter(repeticao == 1)
nest <- le_pred("aninhada5", "cv")
oa <- oof_de(atual, an); on <- oof_de(nest, an)
oa3 <- oof_de(le_pred("principal", "cv"), an)
B <- 2000; M <- multiplicidades(an$conglom, an$pais, B, 2025)
t2 <- bind_rows(lapply(unique(on$modelo), function(m) {
  x <- filter(on, modelo == m) |> arrange(linha); y1 <- filter(oa, modelo == m) |> arrange(linha); y3 <- filter(oa3, modelo == m) |> arrange(linha)
  A <- boot_auc(x$y, x$p, x$w, x$conglom, M); R1 <- boot_auc(y1$y, y1$p, y1$w, y1$conglom, M); R3 <- boot_auc(y3$y, y3$p, y3$w, y3$conglom, M)
  q <- function(v) unname(quantile(v, c(.025, .975)))
  tibble(modelo = m, auroc_aninhada_5x5 = A$est,
         auroc_atual_mesmas_particoes_interna3 = R1$est, otimismo_mesmas_particoes = R1$est - A$est,
         ic_inf = q(R1$boot - A$boot)[1], ic_sup = q(R1$boot - A$boot)[2],
         auroc_artigo_3_repeticoes = R3$est, otimismo_vs_artigo = R3$est - A$est,
         ic_inf_vs_artigo = q(R3$boot - A$boot)[1], ic_sup_vs_artigo = q(R3$boot - A$boot)[2])
}))
salvar(t2, "T2_cv_aninhada_otimismo.csv")
salvar(linha_cv(on), "T2_cv_aninhada_medidas.csv")
salvar(bind_rows(le_hiper("aninhada5", "cv"), le_hiper("principal", "cv"), le_hiper("principal", "loco")), "T2_hiperparametros_por_particao.csv")

# ---- Análise 5: validação entre países sem a RD Congo --------------------------
an5 <- dados_de("sem_CD")
lo5 <- loco_de(le_pred("sem_CD", "loco"), an5)
L5 <- linha_loco(lo5)
salvar(L5$linha, "T5_loco_sem_CD_linha.csv"); salvar(L5$por_pais, "T5_loco_sem_CD_por_pais.csv"); salvar(L5$meta, "T5_loco_sem_CD_metanalise.csv")

options(width = 200)
cat("\n== T1\n"); print(as.data.frame(t1[, c("validacao", "versao", "modelo", "auroc_agrupada", "auroc_dentro_pais", "inclinacao", "oe", "inclinacao_agrupada", "oe_agrupada", "brier_escalonado", "meta_auroc_estimativa", "meta_inclinacao_estimativa", "meta_oe_estimativa")]), digits = 3)
cat("\n== T2\n"); print(as.data.frame(t2), digits = 4)
cat("\n== T5\n"); print(as.data.frame(L5$linha[, 1:8]), digits = 3); print(as.data.frame(filter(L5$meta, medida %in% c("auroc", "inclinacao", "oe"))), digits = 3)
sessionInfo()

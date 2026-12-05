# =============================================================================
# 07b_metanalise_ip_t.R | recalcula as metanálises com intervalo de predição t(K-2)
# O intervalo de predição passou do quantil normal para t com K-2 graus de liberdade
# (ip_predicao em funcoes/f_pipeline.R). Como só muda a etapa de metanálise, os LOCO
# (horas de cálculo) não são refeitos: as tabelas por país salvas pelos scripts 07 e 11
# e a de prevalência do 04 são lidas e as metanálises são regravadas nos mesmos arquivos.
# Guarda o intervalo antigo (normal) em 07b_comparacao_ip_z_t.csv.
# =============================================================================
source(here::here("R", "00_config.R"))

ler <- function(nome) read.csv(file.path(DIR_TAB, paste0(nome, ".csv")))
cmp <- list()

for (par in list(c("07", "07_loco_medidas_por_pais", "07_loco_metanalise"),
                 c("11", "11_sec_loco_medidas_por_pais", "11_sec_loco_metanalise"))) {
  pp    <- ler(par[2])
  velho <- ler(par[3])
  novo  <- bind_rows(meta_loco(pp), meta_loco(pp, excluir_ressalva = TRUE))
  chave <- c("cenario", "modelo", "medida", "excluiu_paises_com_ressalva")
  stopifnot(nrow(novo) == nrow(velho))
  # a parte que não depende do intervalo de predição tem que reproduzir a tabela antiga
  m <- left_join(novo, velho, by = chave, suffix = c("", "_z"))
  stopifnot("estimativa, IC ou tau2 mudaram" = max(abs(c(m$estimativa - m$estimativa_z, m$ic_inf - m$ic_inf_z,
                                                       m$ic_sup - m$ic_sup_z, m$tau2 - m$tau2_z)), na.rm = TRUE) < 1e-8)
  cmp[[par[1]]] <- m |> transmute(etapa = par[1], cenario, modelo, medida, excluiu_paises_com_ressalva, k,
                                  ip_inf_z, ip_sup_z, ip_inf_t = ip_inf, ip_sup_t = ip_sup)
  write.csv(novo, file.path(DIR_TAB, paste0(par[3], ".csv")), row.names = FALSE)
}

prev_pais <- ler("04_prevalencia_nunca_rastreio_pais")
vp <- ler("04_prevalencia_metanalise")
np <- meta_prevalencia(prev_pais)
stopifnot("prevalência combinada mudou" = abs(np$prev_combinada - vp$prev_combinada) < 1e-8)
cmp[["04"]] <- tibble(etapa = "04", cenario = "prevalencia", modelo = NA_character_, medida = "nunca_rastreio_pct",
                      excluiu_paises_com_ressalva = FALSE, k = np$k,
                      ip_inf_z = vp$ip_inf, ip_sup_z = vp$ip_sup, ip_inf_t = np$ip_inf, ip_sup_t = np$ip_sup)
write.csv(np, file.path(DIR_TAB, "04_prevalencia_metanalise.csv"), row.names = FALSE)

cmp <- bind_rows(cmp)
write.csv(cmp, file.path(DIR_TAB, "07b_comparacao_ip_z_t.csv"), row.names = FALSE)
message("Metanálises regravadas com IP t(K-2). Maior aumento de largura do IP (p.p. na escala da medida): ",
        round(max((cmp$ip_sup_t - cmp$ip_inf_t) - (cmp$ip_sup_z - cmp$ip_inf_z), na.rm = TRUE), 3))

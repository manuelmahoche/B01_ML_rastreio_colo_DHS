# =============================================================================
# 14c_curvas_figuras.R | curvas exatas da Figura 6 (calibração e densidade) em CSV,
# para 5.manuscrito/Screening_figures_EN/build_data_json.py.
# Mesmo método de 14_figuras.R: GAM quasibinomial com spline em logit(p), k = 10,
# grade de 100 pontos entre os percentis 1 e 99; densidade sem peso, adjust = 1,5.
# Entrada : output/modelos/06_previsoes_cv.parquet
# Saída   : output/tabelas/14c_fig6_calibracao.csv, 14c_fig6_densidade.csv
# =============================================================================
source(here::here("R", "00_config.R"))
cv <- arrow::read_parquet(file.path(DIR_MOD, "06_previsoes_cv.parquet"))
cal <- cv |> group_by(modelo) |> group_modify(~ curva_calib(.x$y, .x$p, .x$w)$curva) |> ungroup()
dens <- cv |> group_by(modelo) |> group_modify(function(d, k) {
  de <- density(d$p, adjust = 1.5, from = min(d$p), to = max(d$p), n = 256)
  data.frame(p = de$x, densidade = de$y)
}) |> ungroup()
write.csv(cal, file.path(DIR_TAB, "14c_fig6_calibracao.csv"), row.names = FALSE)
write.csv(dens, file.path(DIR_TAB, "14c_fig6_densidade.csv"), row.names = FALSE)
cat("modelos:", paste(unique(cal$modelo), collapse = ", "), "| pontos por curva:", nrow(cal) / n_distinct(cal$modelo), "\n")

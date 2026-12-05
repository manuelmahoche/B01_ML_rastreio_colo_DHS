# =============================================================================
# f_figuras.R | tema, paleta e gravação das figuras do artigo
# Todas as figuras saem do 14_figuras.R, que lê as tabelas já gravadas; ajustar
# o visual não exige reexecutar modelos.
# =============================================================================

# Fonte: Arial ou Helvetica se existirem; senão a sans-serif do sistema
FIG_FAMILIA <- local({
  f <- systemfonts::system_fonts()$family
  achou <- intersect(c("Arial", "Helvetica", "Liberation Sans"), f)
  if (length(achou)) achou[1] else "sans"
})

# Larguras em mm (colunas de revista): 1 coluna, 1,5 coluna, página dupla
FIG_MM <- c(coluna = 85, meia = 114, dupla = 174)

# Paleta de Okabe-Ito (distinguível em daltonismo e em tons de cinza)
COR_PRINCIPAL <- "#0072B2"
COR_DESTAQUE  <- "#D55E00"
COR_NEUTRA    <- "grey35"
PAL_MODELOS <- c("Elastic net" = "#0072B2", "Random forest" = "#D55E00", "XGBoost" = "#009E73",
                 "LightGBM" = "#CC79A7", "Parcimonioso" = "#E69F00")
NOMES_MODELOS <- c(glmnet = "Elastic net", ranger = "Random forest", xgboost = "XGBoost",
                   lightgbm = "LightGBM", parcimonioso = "Parcimonioso")
nome_modelo <- function(x) {
  x <- as.character(x)
  r <- ifelse(x %in% names(NOMES_MODELOS), NOMES_MODELOS[x], x)
  factor(r, levels = c(names(PAL_MODELOS), setdiff(unique(r), names(PAL_MODELOS))))
}
escala_cor_modelos <- function(...) scale_colour_manual(values = PAL_MODELOS, ...)

# Categorias das variáveis harmonizadas, com acentuação, para tabelas e figuras
NIVEIS_PT <- c(nao = "não", sim = "sim", nenhuma = "nenhuma", primaria = "primária",
               secundaria_mais = "secundária ou mais", nunca_unida = "nunca unida", unida = "unida",
               ex_unida = "ex-unida", urbana = "urbana", rural = "rural", nenhum = "nenhum",
               tradicional = "tradicional", moderno = "moderno", participa = "participa",
               nao_participa = "não participa", nao_se_aplica = "não se aplica",
               sem_nascimento_recente = "sem nascimento recente", nao_sabe = "não sabe",
               outro_nao_sabe = "outro ou não sabe", ausente = "ausente")
rotulo_nivel <- function(x) {
  x <- as.character(x)
  ifelse(x %in% names(NIVEIS_PT), NIVEIS_PT[x], gsub("_", " ", x))
}

# Números com vírgula decimal e espaço como separador de milhares (português)
f_num <- function(acc = 0.1) scales::label_number(accuracy = acc, decimal.mark = ",", big.mark = " ")
f_pct <- function(acc = 1)   scales::label_number(accuracy = acc, decimal.mark = ",", big.mark = " ", suffix = "%")
txt_num <- function(x, d = 1) formatC(x, format = "f", digits = d, decimal.mark = ",", big.mark = " ")

tema_artigo <- function(base = 8) {
  theme_minimal(base_size = base, base_family = FIG_FAMILIA) +
    theme(
      text             = element_text(colour = "grey10"),
      axis.text        = element_text(colour = "grey15", size = base - 0.5),
      axis.title       = element_text(size = base),
      axis.line        = element_line(colour = "grey30", linewidth = 0.3),
      axis.ticks       = element_line(colour = "grey30", linewidth = 0.3),
      panel.grid.major = element_line(colour = "grey90", linewidth = 0.25),
      panel.grid.minor = element_blank(),
      strip.text       = element_text(face = "bold", size = base, hjust = 0),
      legend.position  = "bottom",
      legend.title     = element_blank(),
      legend.text      = element_text(size = base - 0.5),
      legend.key.size  = grid::unit(3.5, "mm"),
      legend.margin    = margin(0, 0, 0, 0),
      plot.margin      = margin(3, 4, 3, 3, "mm"),
      plot.caption     = element_text(size = base - 1.5, hjust = 0, colour = "grey30"))
}

# Grava PNG (600 dpi) e PDF vetorial com a fonte embutida. Sem título: a legenda
# da figura vai no manuscrito.
salvar_figura <- function(g, nome, largura = c("dupla", "meia", "coluna"), altura_mm = 100,
                          formatos = c("png", "pdf")) {
  largura <- FIG_MM[[match.arg(largura)]]
  for (fmt in formatos) {
    arq <- file.path(DIR_FIG, paste0(nome, ".", fmt))
    if (fmt == "png") {
      ggplot2::ggsave(arq, g, device = ragg::agg_png, width = largura, height = altura_mm,
                      units = "mm", dpi = 600, bg = "white")
    } else if (fmt == "pdf") {
      ggplot2::ggsave(arq, g, device = grDevices::cairo_pdf, width = largura, height = altura_mm,
                      units = "mm", bg = "white")
    }
  }
  invisible(g)
}

# r14_figura4.R | Figura 4 do artigo: média do |SHAP| (peso calibrado), 15 preditores principais
suppressMessages({library(ggplot2)})
a <- commandArgs(TRUE); ent <- if (length(a)) a[1] else "output/revisao/T12_shap_final.csv"
sai <- if (length(a) > 1) a[2] else "output/revisao/Figure4_shap_calibrated"
ROT <- c(testou_hiv = "Ever tested for HIV", cg_visitou_us = "Cluster: % visited a health facility",
  cg_secundaria = "Cluster: % secondary education or higher", cg_rico = "Cluster: % in wealth Q4–Q5", internet_12m = "Used the internet (12 mo)",
  visitou_us = "Visited a health facility (12 mo)", idade = "Age", contracepcao = "Contraceptive use", paridade = "Parity", seguro_saude = "Health insurance",
  celular = "Owns a mobile phone", riqueza = "Wealth quintile", midia_semanal = "Weekly media exposure", escolaridade = "Education",
  parto_inst = "Institutional delivery, last birth", estado_civil = "Marital status", prob_dinheiro = "Barrier: money",
  decide_saude = "Decides on own health", prob_distancia = "Barrier: distance", trabalha = "Currently working", pn_ult_nasc = "Antenatal visits, last birth",
  chefe_mulher = "Female household head", prob_sozinha = "Barrier: going alone", prob_permissao = "Barrier: permission", residencia = "Place of residence",
  gravida = "Currently pregnant")
d <- read.csv(ent); d <- d[order(-d$shap_w_treino), ][1:15, ]
stopifnot(all(d$variavel %in% names(ROT)))
d$rotulo <- factor(ROT[d$variavel], levels = rev(ROT[d$variavel]))
niv <- c("Individual-level", "Cluster-level (community)")
d$nivel <- factor(ifelse(grepl("^cg_", d$variavel), niv[2], niv[1]), levels = niv)
g <- ggplot(d, aes(shap_w_treino, rotulo, fill = nivel)) +
  geom_col(width = 0.68) +
  geom_text(aes(label = sprintf("%.2f", shap_w_treino)), hjust = -0.2, size = 2.5, family = "Arial") +
  scale_fill_manual(values = setNames(c("#0B3C74", "#6BAED6"), niv), name = NULL) +
  scale_x_continuous(limits = c(0, max(d$shap_w_treino) * 1.14), breaks = seq(0, 1, 0.1), expand = c(0, 0), labels = function(x) sprintf("%.1f", x)) +
  labs(x = "Mean |SHAP value| (log-odds scale)", y = NULL) +
  theme_minimal(base_size = 8, base_family = "Arial") +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(), panel.grid.major.x = element_line(linewidth = 0.25, colour = "grey90"),
        axis.line.x = element_line(linewidth = 0.35), axis.ticks.x = element_line(linewidth = 0.35),
        axis.text = element_text(colour = "black", size = 7.4), axis.title.x = element_text(size = 8),
        legend.position = "inside", legend.position.inside = c(0.84, 0.13), legend.key.height = unit(3, "mm"), legend.key.spacing.y = unit(0.8, "mm"), legend.key.width = unit(5, "mm"),
        legend.text = element_text(size = 7.2), plot.margin = margin(3, 3, 3, 3))
L <- 5774436 / 914400; A <- 3063240 / 914400
ggsave(paste0(sai, ".tiff"), g, width = L, height = A, dpi = 600, device = ragg::agg_tiff, compression = "lzw", bg = "white")
ggsave(paste0(sai, ".png"), g, width = L, height = A, dpi = 220, device = ragg::agg_png, bg = "white")
ggsave(paste0(sai, ".pdf"), g, width = L, height = A, device = cairo_pdf, bg = "white")
print(d[c("variavel", "shap_w_treino")], row.names = FALSE)

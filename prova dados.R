#install.packages("mgcv")
rm(list = ls(all.names = TRUE))
gc() 

library(tidyverse)
library(dplyr)
library(plm)
library(readxl)
library(mgcv)

dados <- read_excel("C:\\Users\\Sr.Gabriel\\Documents\\prova dados\\df_indicadores_e_ciclo.xlsx")
painel <- pdata.frame(dados, index = c("entidade","data"))
modelo <- gam(painel$roe ~ s(painel$valor_cycle), data = painel)
modelo2 <- gam(painel$vpa ~ s(painel$valor_cycle), data = painel)
modelo3 <- gam(painel$lpa ~ s(painel$valor_cycle), data = painel)

summary(modelo)
summary(modelo2)
summary(modelo3)

gam.check(modelo)

png("summary_modelo_1.png", width = 800, height = 600)
summary_modelo1 <- capture.output(summary(modelo))
plot.new()
text(0, 1, paste(summary_modelo1, collapse = "\n"), adj = c(0, 1), family = "mono", cex = 0.8)
dev.off()

png("summary_modelo_2.png", width = 800, height = 600)
summary_modelo2 <- capture.output(summary(modelo2))
plot.new()
text(0, 1, paste(summary_modelo2, collapse = "\n"), adj = c(0, 1), family = "mono", cex = 0.8)
dev.off()

png("summary_modelo_3.png", width = 800, height = 600)
summary_modelo3 <- capture.output(summary(modelo3))
plot.new()
text(0, 1, paste(summary_modelo3, collapse = "\n"), adj = c(0, 1), family = "mono", cex = 0.8)
dev.off()
# Plotar a função suave do modelo
plot(modelo, residuals = TRUE, se = TRUE)

#install.packages("ARDL")
setwd("/home/mugur/Desktop/Cibernetica")

library(ARDL)
library(ggplot2)
library(dplyr)

bd_nl <- read.csv("bd_nl.csv", dec = ",")
bd_ro <- read.csv("bd_ro.csv", dec = ",")

date <- data.frame(
  PIB_RO = bd_ro$PIB.per.capita,
  EN_RO = bd_ro$Energie.regenerabila,
  MC_RO = bd_ro$Materiale.circulare,
  IDC_RO = bd_ro$Investitii.in.dezvoltare.si.cercetare,
  
  PIB_NL = bd_nl$PIB.per.capita,
  EN_NL = bd_nl$Energie.Regenerabila,
  MC_NL = bd_nl$Materiale.circulare,
  IDC_NL = bd_nl$Investitii.in.dezvoltare.si.cercetare
)

row.names(date) <- 2010:2024

date$LEN_RO <- log(date$EN_RO)
date$LMC_RO <- log(date$MC_RO)
date$LIDC_RO <- log(date$IDC_RO)
model_ro <- ardl(
  PIB_RO ~ LEN_RO + LMC_RO + LIDC_RO,
  data = date,
  order = c(1, 0, 0, 0)
)

summary(model_ro)

date$LEN_NL <- log(date$EN_NL)
date$LMC_NL <- log(date$MC_NL)
date$LIDC_NL <- log(date$IDC_NL)
model_nl <- ardl(
  PIB_NL ~ LEN_NL + LMC_NL + LIDC_NL,
  data = date,
  order = c(1, 1, 1, 1)
)

summary(model_nl)

coef_df <- data.frame(
  Tara = rep(c("Romania", "Tarile de Jos"), each = 3),
  Variabila = rep(c("Energie regenerabila", "Materiale circulare", "Investitii in R&D"), 2),
  Coeficient = c(
    coef(model_ro)["LEN_RO"],
    coef(model_ro)["LMC_RO"],
    coef(model_ro)["LIDC_RO"],
    
    coef(model_nl)["LEN_NL"],
    coef(model_nl)["LMC_NL"],
    coef(model_nl)["LIDC_NL"]
  )
)

ggplot(coef_df, aes(x = Variabila, y = Coeficient, fill = Tara)) +
  geom_col(position = "dodge", width = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    title = "Impactul economiei circulare asupra creșterii PIB",
    subtitle = "Comparatie ARDL: Romania vs. Tarile de Jos",
    y = "Coeficient ARDL",
    x = ""
  ) +
  theme_minimal()

date2 <- date
date2$PIB_RO_fitted <- c(date2[1, "PIB_RO"], fitted(model_ro))
date2$PIB_NL_fitted <- c(date2[1, "PIB_NL"], fitted(model_nl))
date2$An <- row.names(date2)

ggplot(date2, aes(x = An)) +
  geom_line(aes(y = PIB_RO, group = "RO", color = "Romania"), linewidth = 1) +
  geom_line(aes(y = PIB_RO_fitted, group = "RO", color = "Romania (estimat)"), linetype = "dashed") +
  theme_minimal() +
  labs(
    title = "PIB observat vs. PIB estimat (ARDL)",
    subtitle = "Romania",
    y = "Crestere PIB (%)",
    x = "",
    color = "Tara"
  ) +
  scale_color_manual(values = c(
    "Romania" = "orchid",
    "Romania (estimat)" = "darkorchid",
    "Tarile de Jos" = "steelblue",
    "Tarile de Jos (estimat)" = "steelblue2"
  ))

ggplot(date2, aes(x = An)) +
  geom_line(aes(y = PIB_NL, group = "NL", color = "Tarile de Jos"), linewidth = 1) +
  geom_line(aes(y = PIB_NL_fitted, group = "NL", color = "Tarile de Jos (estimat)"), linetype = "dashed") +
  theme_minimal() +
  labs(
    title = "PIB observat vs. PIB estimat (ARDL)",
    subtitle = "Tarile de Jos",
    y = "Crestere PIB (%)",
    x = "",
    color = "Tara"
  ) +
  scale_color_manual(values = c(
    "Romania" = "orchid",
    "Romania (estimat)" = "darkorchid",
    "Tarile de Jos" = "steelblue",
    "Tarile de Jos (estimat)" = "steelblue2"
  ))

date2$PIB_RO2 <- date2$PIB_RO ^ 2
date2$PIB_NL2 <- date2$PIB_NL ^ 2
ekc_model_ro <- ardl(
  MC_RO ~ PIB_RO + PIB_RO2,
  data = date2,
  order = c(1, 0, 0)
)
ekc_model_nl <- ardl(
  MC_NL ~ PIB_NL + PIB_NL2,
  data = date2,
  order = c(1, 0, 0)
)
summary(ekc_model_ro)

date2$MC_RO_fitted <- c(date2[1, "MC_RO"], fitted(ekc_model_ro))
date2$MC_NL_fitted <- c(date2[1, "MC_NL"], fitted(ekc_model_nl))

ggplot(date2, aes(x = PIB_RO, y = MC_RO)) +
  geom_point() +
  geom_smooth(aes(y = MC_RO_fitted), color = "orchid") +
  theme_minimal() +
  labs(
    title = "Environmental Kuznets Curve (EKC) - Romania",
    subtitle = "Materiale circulare in functie de PIB",
    x = "PIB",
    y = "Materiale circulare"
  )


ggplot(date2, aes(x = PIB_NL, y = MC_NL)) +
  geom_point() +
  geom_smooth(aes(y = MC_NL_fitted), color = "steelblue") +
  theme_minimal() +
  labs(
    title = "Environmental Kuznets Curve (EKC) - Tarile de Jos",
    subtitle = "Materiale circulare in functie de PIB",
    x = "PIB",
    y = "Materiale circulare"
  )

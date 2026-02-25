table(salred$DIP7)
table(revent$DIP7)
write.csv(salred_REG2, "salred_REG2.csv", row.names = FALSE)
db<-salred_REG2
db$ouvrier_peu_qualifie <- ifelse(db$APCS1Q %in% c(52, 62), 1, 0)
freq.na(db$COMSAL_Y)

ibrary(tidyverse)
library(questionr)
library(dplyr)
salred_REG <- salred[, c("SALRED_Y", "AG", "DIP7", "COMSAL_Y", "HHABEMP", 
                         "ACL_EMPLOI", "SEXE", "APCS1Q","HHABEMP")]

salred_REG <- salred_REG %>%
  mutate(
    EXPE = pmax(AG - case_when(
      DIP7 == 7 ~ 16,  # Brevet → 16 ans
      DIP7 == 6 ~ 18,  # Bac → 18 ans
      DIP7 == 5 ~ 20,  # Bac+2 → 20 ans
      DIP7 == 4 ~ 22,  # Bac+3/4 → 22 ans
      DIP7 == 3 ~ 24,  # Bac+5 → 24 ans
      DIP7 %in% c(1, 2) ~ 25  # Diplômes très avancés
    ), 0)  # pmax garantit que EXPE ≥ 0
  )

salred$DIP7 <- ordered(salred$DIP7, 
                       levels = c(7,6,5, 4, 3, 2, 1))


salred_REG$ACL_EMPLOI <- salred_REG$ACL_EMPLOI %>%
  fct_recode(
    "A" = "A1",
    "A" = "A2",
    "A" = "A3",
    "A" = "A4",
    "B" = "B1",
    "B" = "B2",
    "B" = "B3",
    "B" = "B4",
    "C" = "C1",
    "C" = "C2",
    "C" = "C3",
    "C" = "C4",
    "D" = "D1",
    "D" = "D2",
    "D" = "D3",
    "D" = "D4"
  )
salred_REG$COMSAL_Y<-addNAstr(salred_REG$COMSAL_Y, value="manquant")
# Supprimer les observations où ACL_EMPLOI == 99
salred_REG <- salred_REG %>%
  filter(ACL_EMPLOI != 99)
salred_REG <- salred_REG %>%
  filter(SALRED_Y < 40000)
salred_REG <- salred_REG %>%
  filter(SALRED_Y > 300)
salred_REG$ACL_EMPLOI <- ordered(salred_REG$ACL_EMPLOI, 
                                 levels = c("D","C","B","A"))
salred_REG$ACL_EMPLOI <- factor(salred_REG$ACL_EMPLOI)
salred_REG$APCS1Q <- ordered(salred_REG$APCS1Q, 
                             levels = c("10", "62", "52", "61", "51", "40", "20", "30"))

salred_REG$APCS1Q <- factor(salred_REG$APCS1Q)
salred_REG$SEXE <- ifelse(salred_REG$SEXE == 1, 1, 0)
salred_REG$SEXE <- factor(salred_REG$SEXE)
freq.na(salred_REG$ACL_EMPLOI)
salred_REG<-na.rm(salred_REG,"ACL_EMPLOI")
# Conversion en numérique

salred_REG$DIP7 <- as.numeric(as.character(salred_REG$DIP7))
salred_REG$APCS1Q <- as.numeric(as.character(salred_REG$APCS1Q))


reg <- lm(log(salred_REG$SALRED_Y) ~ 
            salred_REG$AG+
            salred_REG$SEXE +            # Sexe (1 = Homme, 0 = Femme)
            salred_REG$EXPE +            # Expérience professionnelle
            I(salred_REG$EXPE^2) +       # Terme quadratique pour l'expérience
            salred_REG$DIP7 +            # Niveau de diplôme (ordonné)
            salred_REG$ACL_EMPLOI +      # Catégorie d'emploi (A1 à D4)
            salred_REG$APCS1Q +          # Catégorie socio-professionnelle
            salred_REG$COMSAL_Y )       # Complément de salaire (prime, etc.)
summary(reg)
write.csv(revent_REG, "reVENT.csv", row.names = FALSE)
freq(salred_REG$SALRED_Y)
freq(salred_REG$EXPE)
table(salred_REG$ACL_EMPLOI, salred_REG$APCS1Q)
cor(salred_REG$AG, salred_REG$EXPE)
table(salred_REG$DIP7, salred_REG$ACL_EMPLOI)

cor (salred_REG$EXPE,salred_REG$ACL_EMPLOI)
     ACL_EMPLOI

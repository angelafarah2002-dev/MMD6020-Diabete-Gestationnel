# Projet MMD6020 - Diabète gestationnel

# 1. Importation et exploration des données

data <- read.csv(file.choose())
View(data)
dim(data)
summary(data)
names(data)
head(data)
str(data)
colSums(is.na(data))
sum(duplicated(data))
doublons <- data[duplicated(data) |
                   +                      duplicated(data, fromLast = TRUE), ]
View(doublons)
nrow(doublons)
data_clean <- data[!duplicated(data), ]
dim(data_clean)
sum(duplicated(data_clean))
# Distribution du diabète gestationnel
table(data_clean$Gestational.Diabetes, useNA = "ifany")
# Distribution du diabète préexistant
table(data_clean$Preexisting.Diabetes, useNA = "ifany")
# Croisement des deux variables
table(data_clean$Preexisting.Diabetes,
      data_clean$Gestational.Diabetes,
      useNA = "ifany")
# Exclusion du diabète préexistant
data_clean <- subset(data_clean,
                     Preexisting.Diabetes == 0)

# Vérification
dim(data_clean)
table(data_clean$Gestational.Diabetes)

# Suppression des variables non retenues
data_clean$Preexisting.Diabetes <- NULL
data_clean$BS <- NULL
data_clean$Risk.Level <- NULL
# Vérification
dim(data_clean)
names(data_clean)

summary(data_clean)
sort(unique(data_clean$Age))
sort(unique(data_clean$BMI))
colSums(is.na(data_clean))

# 2.4. Traitement des valeurs aberrantes
# Remplacement de l'âge impossible par NA
data_clean$Age[data_clean$Age == 325] <- NA
# Vérification
summary(data_clean$Age)

# Vérification des âges extrêmes
subset(data_clean, Age <= 13 | Age >= 55)
# Vérification de la cohérence des pressions artérielles



# Nombre de valeurs manquantes par variable
colSums(is.na(data_clean))
# Nombre d'observations incomplètes
sum(!complete.cases(data_clean))
# Pourcentage d'observations incomplètes
mean(!complete.cases(data_clean)) * 100
# Distribution selon la présence ou l'absence du DG
table(data_clean$Gestational.Diabetes,
      complete.cases(data_clean))
# Proportion d'observations incomplètes dans chaque groupe
prop.table(table(data_clean$Gestational.Diabetes,
                 complete.cases(data_clean)), 1) * 100

# Suppression des observations incomplètes
data_final <- na.omit(data_clean)
# Vérification
dim(data_final)
colSums(is.na(data_final))
table(data_final$Gestational.Diabetes)


summary(data_final)
prop.table(table(data_final$Gestational.Diabetes)) * 100
sum(duplicated(data_final))

# 3. Analyse descriptive

# 3.1. Distribution des variables quantitatives

par(mfrow = c(2, 3))

hist(data_final$Age,
     main = "Distribution de l'âge",
     xlab = "Âge (ans)",
     col = "lightblue")

hist(data_final$BMI,
     main = "Distribution de l'IMC",
     xlab = "IMC (kg/m²)",
     col = "lightblue")

hist(data_final$Systolic.BP,
     main = "Pression systolique",
     xlab = "Pression (mmHg)",
     col = "lightblue")

hist(data_final$Diastolic,
     main = "Pression diastolique",
     xlab = "Pression (mmHg)",
     col = "lightblue")

hist(data_final$Body.Temp,
     main = "Température corporelle",
     xlab = "Température",
     col = "lightblue")

hist(data_final$Heart.Rate,
     main = "Fréquence cardiaque",
     xlab = "Fréquence (bpm)",
     col = "lightblue")

par(mfrow = c(1, 1))

# Statistiques des variables asymétriques
variables_asym <- c("Age", "BMI", "Systolic.BP",
                    "Diastolic", "Body.Temp")

round(t(sapply(data_final[variables_asym],
               function(x) c(
                 Mediane = median(x),
                 Q1 = quantile(x, 0.25, names = FALSE),
                 Q3 = quantile(x, 0.75, names = FALSE)
               ))), 2)

# Statistiques de la fréquence cardiaque
mean(data_final$Heart.Rate)
sd(data_final$Heart.Rate)

# 3.2. Analyse des variables qualitatives

# Complications antérieures
table(data_final$Previous.Complications)
round(prop.table(table(data_final$Previous.Complications)) * 100, 2)

# Santé mentale
table(data_final$Mental.Health)
round(prop.table(table(data_final$Mental.Health)) * 100, 2)

# Diabète gestationnel
table(data_final$Gestational.Diabetes)
round(prop.table(table(data_final$Gestational.Diabetes)) * 100, 2)
# Diagrammes en barres
par(mfrow = c(1, 3))

barplot(table(data_final$Previous.Complications),
        main = "Complications antérieures",
        names.arg = c("0", "1"),
        ylab = "Effectif",
        col = "lightblue")

barplot(table(data_final$Mental.Health),
        main = "Santé mentale",
        names.arg = c("0", "1"),
        ylab = "Effectif",
        col = "lightblue")

barplot(table(data_final$Gestational.Diabetes),
        main = "Diabète gestationnel",
        names.arg = c("Non", "Oui"),
        ylab = "Effectif",
        col = "lightblue")

par(mfrow = c(1, 1))

# 3.3. Comparaison des groupes avec et sans DG

# Comparaison des variables quantitatives

par(mfrow = c(2, 3))

boxplot(Age ~ Gestational.Diabetes,
        data = data_final,
        main = "Âge",
        ylab = "Âge (ans)",
        names = c("Sans DG", "Avec DG"),
        col = c("lightblue", "lightpink"))

boxplot(BMI ~ Gestational.Diabetes,
        data = data_final,
        main = "IMC",
        ylab = "IMC (kg/m²)",
        names = c("Sans DG", "Avec DG"),
        col = c("lightblue", "lightpink"))

boxplot(Systolic.BP ~ Gestational.Diabetes,
        data = data_final,
        main = "Pression systolique",
        ylab = "mmHg",
        names = c("Sans DG", "Avec DG"),
        col = c("lightblue", "lightpink"))

boxplot(Diastolic ~ Gestational.Diabetes,
        data = data_final,
        main = "Pression diastolique",
        ylab = "mmHg",
        names = c("Sans DG", "Avec DG"),
        col = c("lightblue", "lightpink"))

boxplot(Body.Temp ~ Gestational.Diabetes,
        data = data_final,
        main = "Température corporelle",
        ylab = "Température",
        names = c("Sans DG", "Avec DG"),
        col = c("lightblue", "lightpink"))

boxplot(Heart.Rate ~ Gestational.Diabetes,
        data = data_final,
        main = "Fréquence cardiaque",
        ylab = "bpm",
        names = c("Sans DG", "Avec DG"),
        col = c("lightblue", "lightpink"))

par(mfrow = c(1, 1))

# Statistiques descriptives par groupe

# Médiane et intervalle interquartile
aggregate(data_final[variables_asym],
          by = list(DG = data_final$Gestational.Diabetes),
          FUN = function(x) c(
            Mediane = median(x),
            Q1 = quantile(x, 0.25, names = FALSE),
            Q3 = quantile(x, 0.75, names = FALSE)
          ))

# Moyenne et écart-type de la fréquence cardiaque
aggregate(Heart.Rate ~ Gestational.Diabetes,
          data = data_final,
          FUN = function(x) c(
            Moyenne = mean(x),
            Ecart_type = sd(x)
          ))
# Comparaison des complications antérieures
table(data_final$Gestational.Diabetes,
      data_final$Previous.Complications)

round(prop.table(table(data_final$Gestational.Diabetes,
                       data_final$Previous.Complications), 1) * 100, 2)

# Comparaison de la santé mentale
table(data_final$Gestational.Diabetes,
      data_final$Mental.Health)

round(prop.table(table(data_final$Gestational.Diabetes,
                       data_final$Mental.Health), 1) * 100, 2)

install.packages("gtsummary")
install.packages("flextable")

# 3.3.D. Création du tableau descriptif

library(gtsummary)
library(flextable)

# Configuration de la langue
theme_gtsummary_language("fr", decimal.mark = ",")

# Création d'une copie pour le tableau
data_table <- data_final

# Nommer les deux groupes
data_table$Gestational.Diabetes <- factor(
  data_table$Gestational.Diabetes,
  levels = c(0, 1),
  labels = c("Sans DG", "Avec DG")
)

# Création du Tableau 1
tableau1 <- data_table |>
  tbl_summary(
    by = Gestational.Diabetes,
    
    include = c(Age, BMI, Systolic.BP, Diastolic,
                Body.Temp, Heart.Rate,
                Previous.Complications, Mental.Health),
    
    label = list(
      Age ~ "Âge (ans)",
      BMI ~ "IMC (kg/m²)",
      Systolic.BP ~ "Pression systolique (mmHg)",
      Diastolic ~ "Pression diastolique (mmHg)",
      Body.Temp ~ "Température corporelle",
      Heart.Rate ~ "Fréquence cardiaque (bpm)",
      Previous.Complications ~ "Complications antérieures (1)",
      Mental.Health ~ "Santé mentale (1)"
    ),
    
    type = list(
      c(Age, BMI, Systolic.BP, Diastolic,
        Body.Temp, Heart.Rate) ~ "continuous",
      c(Previous.Complications, Mental.Health) ~ "dichotomous"
    ),
    
    value = list(
      Previous.Complications ~ 1,
      Mental.Health ~ 1
    ),
    
    statistic = list(
      c(Age, BMI, Systolic.BP, Diastolic,
        Body.Temp) ~ "{median} [{p25}–{p75}]",
      Heart.Rate ~ "{mean} ± {sd}",
      all_dichotomous() ~ "{n} ({p} %)"
    ),
    
    digits = list(
      c(Age, Systolic.BP, Diastolic, Body.Temp) ~ 0,
      BMI ~ 1,
      Heart.Rate ~ 2,
      all_dichotomous() ~ c(0, 2)
    ),
    
    missing = "no"
  ) |>
  add_overall(col_label = "**Population totale** (n = {N})") |>
  modify_header(label = "**Variable**") |>
  bold_labels() |>
  modify_caption(
    "**Tableau 1. Caractéristiques maternelles selon la présence ou l’absence de diabète gestationnel**"
  )

# Affichage du tableau
tableau1

# Ajustement de la présentation du Tableau 1

tableau1 <- tableau1 |>
  modify_header(
    stat_1 = "**Sans DG** (n = {n})",
    stat_2 = "**Avec DG** (n = {n})"
  ) |>
  modify_footnote_header(
    footnote = "Médiane [Q1–Q3]; Moyenne ± ET; n (%)",
    columns = all_stat_cols()
  )

tableau1

variables_quant <- c("Age", "BMI", "Systolic.BP",
                     "Diastolic", "Body.Temp", "Heart.Rate")

# Corrélation de Spearman
correlation <- cor(data_final[variables_quant],
                   method = "spearman")

round(correlation, 2)
install.packages("corrplot")

library(corrplot)

corrplot(correlation,
         method = "color",
         type = "upper",
         addCoef.col = "black",
         tl.col = "black",
         tl.srt = 45,
         diag = FALSE)

# Exportation de la Figure A.1 - Boxplots

png("Figure_A1_Boxplots.png",
    width = 3000, height = 2000, res = 300)

par(mfrow = c(2, 3),
    mar = c(4, 4, 3, 1))

variables <- c("Age", "BMI", "Systolic.BP",
               "Diastolic", "Body.Temp", "Heart.Rate")

titres <- c("Âge", "IMC", "Pression systolique",
            "Pression diastolique",
            "Température corporelle",
            "Fréquence cardiaque")

unites <- c("Âge (ans)", "IMC (kg/m²)", "mmHg",
            "mmHg", "Température", "bpm")

for (i in seq_along(variables)) {
  
  boxplot(data_final[[variables[i]]] ~
            data_final$Gestational.Diabetes,
          main = titres[i],
          ylab = unites[i],
          xlab = "",
          names = c("Sans DG", "Avec DG"),
          col = c("lightblue", "lightpink"),
          cex.axis = 0.9,
          cex.main = 1)
}

dev.off()

# Régression logistique multivariée
modele_logit <- glm(
  Gestational.Diabetes ~ Age + BMI + Systolic.BP +
    Diastolic + Body.Temp + Heart.Rate +
    Previous.Complications + Mental.Health,
  data = data_final,
  family = binomial(link = "logit")
)

summary(modele_logit)

# Calcul des OR, IC 95 % et valeurs p

OR <- exp(coef(modele_logit))

IC <- exp(confint(modele_logit))

p_values <- summary(modele_logit)$coefficients[, 4]

# Tableau des résultats
resultats_logit <- data.frame(
  Variable = names(OR),
  OR = round(OR, 3),
  IC95_inf = round(IC[, 1], 3),
  IC95_sup = round(IC[, 2], 3),
  p_value = signif(p_values, 3)
)

# Retrait de l'intercept du tableau
resultats_logit <- resultats_logit[-1, ]

resultats_logit

install.packages("car")
library(car)

vif(modele_logit)

# Vérification de la linéarité du logit

library(splines)

for (v in variables_quant) {
  
  modele_non_lineaire <- update(
    modele_logit,
    as.formula(paste(". ~ . -", v,
                     "+ ns(", v, ", df = 3)"))
  )
  
  cat("\nVariable :", v, "\n")
  
  print(anova(modele_logit,
              modele_non_lineaire,
              test = "Chisq"))
}
install.packages("ggplot2")
# Forest plot des OR ajustés

library(ggplot2)

# Préparation des données
forest_data <- resultats_logit

forest_data$Variable <- c(
  "Âge",
  "IMC",
  "Pression systolique",
  "Pression diastolique",
  "Température corporelle",
  "Fréquence cardiaque",
  "Complications antérieures",
  "Santé mentale (1)"
)

# Identification des associations significatives
forest_data$Significativite <- ifelse(
  forest_data$p_value < 0.05,
  "Significatif",
  "Non significatif"
)

# Création du graphique
forest_plot <- ggplot(
  forest_data,
  aes(x = OR,
      y = reorder(Variable, -seq_along(Variable)),
      color = Significativite)
) +
  geom_vline(xintercept = 1,
             linetype = "dashed",
             color = "grey50") +
  geom_errorbar(
    aes(xmin = IC95_inf, xmax = IC95_sup),
    width = 0.15,
    orientation = "y",
    linewidth = 1
  ) +
  geom_point(size = 3.5) +
  scale_x_log10(
    breaks = c(0.8, 1, 2, 4, 8)
  )  +
  scale_color_manual(values = c(
    "Significatif" = "lightpink",
    "Non significatif" = "lightblue"
  )) +
  labs(
    x = "Rapport de cotes ajusté (OR)",
    y = NULL,
    color = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

# Affichage du graphique
forest_plot

# Exportation en haute résolution
ggsave(
  "Figure_A2_ForestPlot.png",
  plot = forest_plot,
  width = 8,
  height = 5,
  dpi = 300,
  bg = "white"
)

library(ggplot2)

# Préparation des données
forest_data <- resultats_logit

forest_data$Variable <- c(
  "Âge",
  "IMC",
  "Pression systolique",
  "Pression diastolique",
  "Température corporelle",
  "Fréquence cardiaque",
  "Complications antérieures",
  "Santé mentale (1)"
)

# Significativité
forest_data$Significativite <- ifelse(
  forest_data$p_value < 0.05,
  "Significatif",
  "Non significatif"
)

# Forest plot
forest_plot <- ggplot(
  forest_data,
  aes(
    x = OR,
    y = Variable,
    color = Significativite
  )
) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    color = "grey50"
  ) +
  geom_errorbar(
    aes(xmin = IC95_inf, xmax = IC95_sup),
    width = 0.18,
    linewidth = 1
  ) +
  geom_point(size = 3.5) +
  scale_x_log10(
    breaks = c(0.8, 1, 2, 4, 8),
    labels = c("0.8", "1", "2", "4", "8")
  ) +
  scale_color_manual(values = c(
    "Significatif" = "lightpink",
    "Non significatif" = "lightblue"
  )) +
  labs(
    x = "Rapport de cotes ajusté (OR)",
    y = NULL,
    color = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "top",
    axis.text.y = element_text(size = 11),
    axis.text.x = element_text(size = 10),
    axis.title.x = element_text(size = 12),
    panel.grid.minor = element_blank(),
    plot.margin = margin(10, 20, 10, 20)
  )

# Affichage
forest_plot

# Exportation
ggsave(
  "Figure_A2_ForestPlot.png",
  plot = forest_plot,
  width = 10,
  height = 6.5,
  dpi = 300,
  bg = "white"
)


# Lasso 
install.packages("glmnet")
library(glmnet)

X <- as.matrix(data_final[, c(
  "Age", "BMI", "Systolic.BP", "Diastolic",
  "Body.Temp", "Heart.Rate",
  "Previous.Complications", "Mental.Health"
)])

Y <- data_final$Gestational.Diabetes

dim(X)
table(Y)

# Validation croisée stratifiée et groupée

set.seed(123)

# Regroupement des profils explicatifs identiques
profils <- apply(X, 1, paste, collapse = "|")
groupes <- split(seq_along(Y), profils)

# Nombre de cas sans et avec DG par profil
effectifs <- t(sapply(groupes, function(i) {
  c(sum(Y[i] == 0), sum(Y[i] == 1))
}))

# Répartition équilibrée en 5 sous-groupes
k <- 5
foldid <- integer(length(Y))
effectifs_folds <- matrix(0, nrow = k, ncol = 2)
cible <- colSums(effectifs) / k

ordre <- order(-rowSums(effectifs),
               runif(nrow(effectifs)))

for (g in ordre) {
  score <- sapply(1:k, function(f) {
    sum(((effectifs_folds[f, ] + effectifs[g, ]) / cible)^2 -
          (effectifs_folds[f, ] / cible)^2)
  })
  
  choix <- which(score == min(score))
  f <- choix[sample.int(length(choix), 1)]
  
  foldid[groupes[[g]]] <- f
  effectifs_folds[f, ] <- effectifs_folds[f, ] + effectifs[g, ]
}

table(foldid, Y)

# 5.4. Optimisation du paramètre lambda

modele_lasso_cv <- cv.glmnet(
  x = X,
  y = Y,
  family = "binomial",
  alpha = 1,
  foldid = foldid,
  standardize = TRUE,
  type.measure = "deviance"
)

# Valeurs optimales de lambda
modele_lasso_cv$lambda.min
modele_lasso_cv$lambda.1se

# Courbe de validation croisée
plot(modele_lasso_cv)

#  Identification des variables sélectionnées

# Coefficients pour lambda.min
coef_min <- as.matrix(
  coef(modele_lasso_cv, s = "lambda.min")
)

# Coefficients pour lambda.1se
coef_1se <- as.matrix(
  coef(modele_lasso_cv, s = "lambda.1se")
)

# Comparaison des coefficients
resultats_lasso <- data.frame(
  Variable = rownames(coef_min),
  Lambda_min = as.numeric(coef_min),
  Lambda_1se = as.numeric(coef_1se)
)

# Retrait de l'intercept
resultats_lasso <- resultats_lasso[-1, ]

# Identification des variables retenues
resultats_lasso$Selection <- ifelse(
  resultats_lasso$Lambda_1se != 0,
  "Retenue",
  "Eliminée"
)

resultats_lasso
sum(resultats_lasso$Lambda_min != 0)
sum(resultats_lasso$Lambda_1se != 0)

#  Courbe de validation croisée du LASSO
library(ggplot2)

cv_data <- data.frame(
  Lambda = modele_lasso_cv$lambda,
  Erreur = modele_lasso_cv$cvm,
  SE = modele_lasso_cv$cvsd
)

figure_cv <- ggplot(cv_data,
                    aes(x = -log(Lambda), y = Erreur)) +
  geom_errorbar(
    aes(ymin = Erreur - SE, ymax = Erreur + SE),
    color = "grey70",
    width = 0.04
  ) +
  geom_line(color = "lightblue", linewidth = 1) +
  geom_point(color = "lightblue", size = 2) +
  geom_vline(
    xintercept = -log(modele_lasso_cv$lambda.min),
    color = "steelblue",
    linetype = "dashed"
  ) +
  geom_vline(
    xintercept = -log(modele_lasso_cv$lambda.1se),
    color = "deeppink3",
    linetype = "dashed"
  ) +
  annotate("text",
           x = -log(modele_lasso_cv$lambda.min),
           y = Inf, label = "λ.min",
           vjust = 1.5, color = "steelblue") +
  annotate("text",
           x = -log(modele_lasso_cv$lambda.1se),
           y = Inf, label = "λ.1se",
           vjust = 1.5, color = "deeppink3") +
  labs(
    x = "−log(λ)",
    y = "Déviance binomiale"
  ) +
  theme_minimal(base_size = 13)

figure_cv

ggsave("LASSO_Validation_Croisee.png",
       plot = figure_cv,
       width = 8, height = 5,
       dpi = 300, bg = "white")

# Trajectoires des coefficients LASSO

plot(modele_lasso_cv$glmnet.fit,
     xvar = "lambda",
     label = TRUE,
     xlab = "-log(lambda)",
     ylab = "Coefficients LASSO")

abline(v = -log(modele_lasso_cv$lambda.1se),
       col = "deeppink3", lty = 2, lwd = 2)

abline(v = -log(modele_lasso_cv$lambda.min),
       col = "steelblue", lty = 2, lwd = 2)

# Trajectoires des coefficients LASSO

library(ggplot2)

beta <- as.matrix(modele_lasso_cv$glmnet.fit$beta)

lasso_path <- data.frame(
  Lambda = rep(modele_lasso_cv$glmnet.fit$lambda,
               each = nrow(beta)),
  Variable = rep(rownames(beta), times = ncol(beta)),
  Coefficient = as.vector(beta)
)

# Noms des variables en français
lasso_path$Variable <- factor(
  lasso_path$Variable,
  levels = rownames(beta),
  labels = c(
    "Âge",
    "IMC",
    "Pression systolique",
    "Pression diastolique",
    "Température corporelle",
    "Fréquence cardiaque",
    "Complications antérieures",
    "Problèmes de santé mentale"
  )
)

# Création du graphique
figure_lasso <- ggplot(
  lasso_path,
  aes(x = -log(Lambda),
      y = Coefficient,
      color = Variable)
) +
  geom_line(linewidth = 1) +
  geom_hline(yintercept = 0,
             color = "grey60") +
  geom_vline(
    xintercept = -log(modele_lasso_cv$lambda.1se),
    linetype = "dashed",
    color = "deeppink3"
  ) +
  geom_vline(
    xintercept = -log(modele_lasso_cv$lambda.min),
    linetype = "dashed",
    color = "steelblue"
  ) +
  annotate("text",
           x = -log(modele_lasso_cv$lambda.1se),
           y = Inf, label = "λ.1se",
           vjust = 1.5, color = "deeppink3") +
  annotate("text",
           x = -log(modele_lasso_cv$lambda.min),
           y = Inf, label = "λ.min",
           vjust = 1.5, color = "steelblue") +
  labs(
    x = "−log(λ)",
    y = "Coefficients LASSO",
    color = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom") +
  guides(color = guide_legend(ncol = 2))

figure_lasso

# Exportation
ggsave(
  "LASSO_Trajectoires.png",
  plot = figure_lasso,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)



#random forest
install.packages("ranger")
library(ranger)

#Préparation des données

data_rf <- data_final

# Conversion de la variable dépendante en facteur
data_rf$Gestational.Diabetes <- factor(
  data_rf$Gestational.Diabetes,
  levels = c(0, 1),
  labels = c("Sans_DG", "Avec_DG")
)

# Vérification
str(data_rf)
table(data_rf$Gestational.Diabetes)

set.seed(123)

modele_rf_initial <- ranger(
  Gestational.Diabetes ~ .,
  data = data_rf,
  num.trees = 500,
  mtry = 3,
  min.node.size = 5,
  importance = "permutation",
  probability = TRUE
)

modele_rf_initial

grille_rf <- expand.grid(
  mtry = c(2, 3, 4, 6, 8),
  min.node.size = c(5, 10, 20)
)

grille_rf$Brier <- NA

grille_rf

# Validation croisée des configurations

set.seed(123)

for (i in seq_len(nrow(grille_rf))) {
  
  erreurs <- numeric(5)
  
  for (f in 1:5) {
    
    # Séparation entraînement / validation
    train <- data_rf[foldid != f, ]
    validation <- data_rf[foldid == f, ]
    
    # Entraînement du modèle
    modele_cv <- ranger(
      Gestational.Diabetes ~ .,
      data = train,
      num.trees = 500,
      mtry = grille_rf$mtry[i],
      min.node.size = grille_rf$min.node.size[i],
      probability = TRUE
    )
    
    # Prédiction des probabilités
    predictions <- predict(
      modele_cv,
      data = validation
    )$predictions[, "Avec_DG"]
    
    # Calcul du score de Brier
    reel <- as.numeric(
      validation$Gestational.Diabetes == "Avec_DG"
    )
    
    erreurs[f] <- mean((predictions - reel)^2)
  }
  
  grille_rf$Brier[i] <- mean(erreurs)
}

# Classement des configurations
grille_rf <- grille_rf[order(grille_rf$Brier), ]

grille_rf

# Hyperparamètres optimaux
meilleurs_parametres <- grille_rf[1, ]
meilleurs_parametres

set.seed(123)

modele_rf <- ranger(
  Gestational.Diabetes ~ .,
  data = data_rf,
  num.trees = 500,
  mtry = meilleurs_parametres$mtry,
  min.node.size = meilleurs_parametres$min.node.size,
  importance = "permutation",
  probability = TRUE
)

modele_rf

# Importance prédictive des variables
importance_rf <- data.frame(
  Variable = names(modele_rf$variable.importance),
  Importance = as.numeric(modele_rf$variable.importance)
)

# Classement par ordre décroissant
importance_rf <- importance_rf[
  order(-importance_rf$Importance), ]

# Ajout du rang
importance_rf$Rang <- seq_len(nrow(importance_rf))

importance_rf


# Graphique d'importance prédictive

library(ggplot2)

importance_plot <- importance_rf

# Noms des variables en français
importance_plot$Variable <- c(
  "IMC",
  "Fréquence cardiaque",
  "Complications antérieures",
  "Problèmes de santé mentale",
  "Âge",
  "Pression systolique",
  "Pression diastolique",
  "Température corporelle"
)

# Création du graphique
figure_rf <- ggplot(
  importance_plot,
  aes(x = Importance,
      y = reorder(Variable, Importance))
) +
  geom_col(
    fill = "lightblue",
    color = "#659CB5",
    width = 0.65
  ) +
  geom_text(
    aes(label = sprintf("%.5f", Importance)),
    hjust = -0.15,
    size = 3.8
  ) +
  scale_x_continuous(
    expand = expansion(mult = c(0, 0.20))
  ) +
  labs(
    x = "Importance prédictive par permutation",
    y = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  )

figure_rf

# Exportation en haute résolution
ggsave(
  "RandomForest_Importance.png",
  plot = figure_rf,
  width = 9,
  height = 5,
  dpi = 300,
  bg = "white"
)



# Validation et comparaison des modèles

# Préparation des prédictions
pred_logit <- numeric(nrow(data_final))
pred_lasso <- numeric(nrow(data_final))
pred_rf <- numeric(nrow(data_final))

# Validation croisée - Régression logistique

for (f in 1:5) {
  
  # Séparation des données
  train <- data_final[foldid != f, ]
  test <- data_final[foldid == f, ]
  
  # Entraînement du modèle
  modele_logit_cv <- glm(
    Gestational.Diabetes ~ .,
    data = train,
    family = binomial(link = "logit")
  )
  
  # Prédiction sur le groupe de test
  pred_logit[foldid == f] <- predict(
    modele_logit_cv,
    newdata = test,
    type = "response"
  )
}

# Vérification des probabilités prédites
summary(pred_logit)
length(pred_logit)


# Validation croisée imbriquée - LASSO

set.seed(123)

pred_lasso <- rep(NA_real_, nrow(X))
lambda_lasso <- numeric(5)

for (f in 1:5) {
  
  # Séparation entraînement / test
  idx_train <- foldid != f
  idx_test <- foldid == f
  
  X_train <- X[idx_train, , drop = FALSE]
  Y_train <- Y[idx_train]
  
  X_test <- X[idx_test, , drop = FALSE]
  
  # Répartition des 4 folds internes
  folds_internes <- match(
    foldid[idx_train],
    sort(unique(foldid[idx_train]))
  )
  
  # Optimisation interne de lambda
  lasso_interne <- cv.glmnet(
    x = X_train,
    y = Y_train,
    family = "binomial",
    alpha = 1,
    foldid = folds_internes,
    standardize = TRUE,
    type.measure = "deviance"
  )
  
  # Enregistrement du lambda retenu
  lambda_lasso[f] <- lasso_interne$lambda.1se
  
  # Prédiction sur le groupe de test externe
  pred_lasso[idx_test] <- as.numeric(
    predict(
      lasso_interne,
      newx = X_test,
      s = "lambda.1se",
      type = "response"
    )
  )
}

# Vérification des résultats
summary(pred_lasso)
length(pred_lasso)
sum(is.na(pred_lasso))

# Valeurs de lambda retenues
lambda_lasso

# Validation croisée imbriquée - Random Forest

set.seed(123)

pred_rf <- rep(NA_real_, nrow(data_rf))

parametres_rf_cv <- data.frame(
  Fold = 1:5,
  mtry = NA_integer_,
  min.node.size = NA_integer_,
  Brier = NA_real_
)

for (f in 1:5) {
  
  # Séparation entraînement / test externe
  train_ext <- data_rf[foldid != f, ]
  test_ext <- data_rf[foldid == f, ]
  
  folds_int <- foldid[foldid != f]
  
  # Grille des hyperparamètres
  grille_interne <- expand.grid(
    mtry = c(2, 3, 4, 6, 8),
    min.node.size = c(5, 10, 20)
  )
  
  grille_interne$Brier <- NA_real_
  
  # Optimisation par validation croisée interne
  for (i in seq_len(nrow(grille_interne))) {
    
    erreurs <- numeric(4)
    j <- 1
    
    for (g in sort(unique(folds_int))) {
      
      train_int <- train_ext[folds_int != g, ]
      valid_int <- train_ext[folds_int == g, ]
      
      rf_interne <- ranger(
        Gestational.Diabetes ~ .,
        data = train_int,
        num.trees = 500,
        mtry = grille_interne$mtry[i],
        min.node.size = grille_interne$min.node.size[i],
        probability = TRUE
      )
      
      p <- predict(
        rf_interne,
        data = valid_int
      )$predictions[, "Avec_DG"]
      
      reel <- as.numeric(
        valid_int$Gestational.Diabetes == "Avec_DG"
      )
      
      erreurs[j] <- mean((p - reel)^2)
      j <- j + 1
    }
    
    grille_interne$Brier[i] <- mean(erreurs)
  }
  
  # Sélection des meilleurs hyperparamètres
  meilleur <- grille_interne[
    which.min(grille_interne$Brier), ]
  
  parametres_rf_cv$mtry[f] <- meilleur$mtry
  parametres_rf_cv$min.node.size[f] <- meilleur$min.node.size
  parametres_rf_cv$Brier[f] <- meilleur$Brier
  
  # Entraînement sur le fold externe d'entraînement
  rf_externe <- ranger(
    Gestational.Diabetes ~ .,
    data = train_ext,
    num.trees = 500,
    mtry = meilleur$mtry,
    min.node.size = meilleur$min.node.size,
    probability = TRUE
  )
  
  # Prédiction sur le groupe de test externe
  pred_rf[foldid == f] <- predict(
    rf_externe,
    data = test_ext
  )$predictions[, "Avec_DG"]
  
  cat("Fold externe", f, "terminé\n")
}


summary(pred_rf)
length(pred_rf)
sum(is.na(pred_rf))

parametres_rf_cv

install.packages("yardstick")
# Comparaison des performances

library(yardstick)

predictions_finales <- data.frame(
  Reel = factor(Y, levels = c(0, 1),
                labels = c("Sans_DG", "Avec_DG")),
  Logistique = pred_logit,
  LASSO = pred_lasso,
  Random_Forest = pred_rf
)

head(predictions_finales)
colSums(is.na(predictions_finales))


# Fonction d'évaluation des performances

evaluer_modele <- function(probabilites, reel) {
  
  # Classification avec un seuil de 0.5
  classes <- factor(
    ifelse(probabilites >= 0.5, "Avec_DG", "Sans_DG"),
    levels = c("Sans_DG", "Avec_DG")
  )
  
  c(
    AUC_ROC = roc_auc_vec(
      reel, probabilites, event_level = "second"),
    
    AUC_PR = pr_auc_vec(
      reel, probabilites, event_level = "second"),
    
    Sensibilite = sens_vec(
      reel, classes, event_level = "second"),
    
    Specificite = spec_vec(
      reel, classes, event_level = "second"),
    
    Brier = mean(
      (probabilites - as.numeric(reel == "Avec_DG"))^2)
  )
}

# Tableau comparatif des trois modèles

performances <- rbind(
  
  Logistique = evaluer_modele(
    pred_logit, predictions_finales$Reel),
  
  LASSO = evaluer_modele(
    pred_lasso, predictions_finales$Reel),
  
  Random_Forest = evaluer_modele(
    pred_rf, predictions_finales$Reel)
)

round(performances, 4)




# Courbes ROC et PR

library(ggplot2)
library(yardstick)
library(dplyr)
library(tidyr)

predictions_long <- predictions_finales |>
  pivot_longer(
    cols = -Reel,
    names_to = "Modele",
    values_to = "Probabilite"
  )

predictions_long$Modele <- factor(
  predictions_long$Modele,
  levels = c("Logistique", "LASSO", "Random_Forest"),
  labels = c("Régression logistique", "LASSO", "Random Forest")
)

# Couleurs des trois modèles
couleurs_modeles <- c(
  "Régression logistique" = "#70A9C4",
  "LASSO" = "#E58CA6",
  "Random Forest" = "#9682C4"
)



# Calcul des courbes ROC
roc_data <- predictions_long |>
  group_by(Modele) |>
  roc_curve(Reel, Probabilite,
            event_level = "second")

figure_roc <- ggplot(
  roc_data,
  aes(x = 1 - specificity,
      y = sensitivity,
      color = Modele)
) +
  geom_path(linewidth = 1.2) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    color = "grey60"
  ) +
  scale_color_manual(values = couleurs_modeles) +
  coord_equal() +
  labs(
    x = "1 - Spécificité",
    y = "Sensibilité",
    color = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")

figure_roc

ggsave("Comparaison_ROC.png",
       plot = figure_roc,
       width = 8, height = 6,
       dpi = 300, bg = "white")



# Calcul des courbes PR

pr_data <- predictions_long |>
  group_by(Modele) |>
  pr_curve(Reel, Probabilite,
           event_level = "second")

figure_pr <- ggplot(
  pr_data,
  aes(x = recall,
      y = precision,
      color = Modele)
) +
  geom_path(linewidth = 1.2) +
  geom_hline(
    yintercept = mean(Y == 1),
    linetype = "dashed",
    color = "grey60"
  ) +
  scale_color_manual(values = couleurs_modeles) +
  labs(
    x = "Rappel (sensibilité)",
    y = "Précision",
    color = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")

figure_pr

ggsave("Comparaison_PR.png",
       plot = figure_pr,
       width = 8, height = 6,
       dpi = 300, bg = "white")

###############################################################
# DECISION TREE-INFORMED MODEL ENSEMBLING (QUESTION 6)
# Simulation simple inspirée de Agema et al.
###############################################################

# -----------------------------
# Packages
# -----------------------------
install.packages("tidyverse")
install.packages("rpart")
install.packages("rpart.plot")
library(tidyverse)
library(rpart)
library(rpart.plot)

set.seed(123)

# -----------------------------
# 1. SIMULER DES PATIENTS
# -----------------------------

n <- 100

patients <- data.frame(
  ID = 1:n,
  age = rnorm(n, 65, 10),
  weight = rnorm(n, 75, 15),
  egfr = rnorm(n, 80, 20)
)

# -----------------------------
# 2. SIMULER LA "VRAIE" CONCENTRATION
# (inconnue en pratique)
# -----------------------------

patients$true_conc <- 20 +
  0.05 * patients$weight -
  0.03 * patients$age +
  rnorm(n, 0, 2)

# -----------------------------
# 3. SIMULER 3 MODELES PK
# -----------------------------

models <- c("Model_A","Model_B","Model_C")

predictions <- patients %>%
  select(ID, age, weight, egfr, true_conc) %>%
  crossing(model = models) %>%
  mutate(
    pred_conc = case_when(
      model == "Model_A" ~ 20 + 0.04*weight - 0.02*age + rnorm(n()*1,0,3),
      model == "Model_B" ~ 18 + 0.06*weight - 0.01*age + rnorm(n()*1,0,3),
      model == "Model_C" ~ 22 + 0.03*weight - 0.05*age + rnorm(n()*1,0,3)
    )
  )

# -----------------------------
# 4. DEFINIR SI PREDICTION CORRECTE
# (±20% erreur)
# -----------------------------

predictions <- predictions %>%
  mutate(
    ratio = pred_conc / true_conc,
    Correct = ifelse(ratio > 0.8 & ratio < 1.2, "yes","no")
  )

# -----------------------------
# 5. DOSE PREDITE PAR MODELE
# (dose proportionnelle concentration)
# -----------------------------

target_conc <- 21

predictions <- predictions %>%
  mutate(pred_dose = 2000 * target_conc / pred_conc)

# -----------------------------
# 6. DECISION TREE PAR MODELE
# -----------------------------

model_scores <- data.frame(ID = patients$ID)

for(m in models){
  
  sub <- predictions %>%
    filter(model == m) %>%
    mutate(Correct = as.factor(Correct))
  
  # arbre décision
  tree <- rpart(
    Correct ~ age + weight + egfr,
    data = sub,
    method = "class"
  )
  
  # probabilité que le modèle soit correct
  score <- predict(tree, sub)[,2]
  
  model_scores[[m]] <- score
  
  # sauvegarde graphique arbre
  png(paste0("tree_",m,".png"), width=600, height=600)
  rpart.plot(tree)
  dev.off()
}

# -----------------------------
# 7. SELECTION DES MODELES
# (probabilité ≥ 50%)
# -----------------------------

scores_long <- model_scores %>%
  pivot_longer(-ID, names_to="model", values_to="score")

data_all <- predictions %>%
  left_join(scores_long, by=c("ID","model"))

# -----------------------------
# 8. COMBINAISON DES DOSES (MEDIANE)
# -----------------------------

final_dose <- data_all %>%
  mutate(selected_dose = ifelse(score >= 0.5, pred_dose, NA)) %>%
  group_by(ID) %>%
  summarise(
    final_dose = median(selected_dose, na.rm=TRUE)
  )

# si aucun modèle sélectionné → fallback best model
fallback <- data_all %>%
  group_by(ID) %>%
  slice_max(score, n=1) %>%
  select(ID, pred_dose)

final_dose <- final_dose %>%
  left_join(fallback, by="ID") %>%
  mutate(
    final_dose = ifelse(is.na(final_dose), pred_dose, final_dose)
  )

# -----------------------------
# 9. RESULTAT FINAL
# -----------------------------

head(final_dose)

#######################################################################################
#-------------------------------------------------------------------------------
# Script illustratif : Weighed Model Ensembling
#-------------------------------------------------------------------------------
library(tidyverse)
install.packages("gridExtra")
library(gridExtra)

#-------------------------------------------------------------------------------
# 1) Simulation des données
#-------------------------------------------------------------------------------

set.seed(123)

n_patients <- 50
models <- c("Model_A", "Model_B", "Model_C")

# Simuler un dataset
data <- expand.grid(ID = 1:n_patients, model = models) %>%
  mutate(
    pat_age = sample(20:80, n_patients, replace = TRUE)[ID],
    pat_weight = sample(50:100, n_patients, replace = TRUE)[ID],
    pat_height = sample(150:190, n_patients, replace = TRUE)[ID],
    Obs_conc = runif(n_patients, 10, 30)[ID],
    Pred_conc = Obs_conc * runif(n_patients * length(models), 0.8, 1.3)
  ) %>%
  mutate(pred_obs_percent = 100*Pred_conc/Obs_conc)

head(data)

#-------------------------------------------------------------------------------
# 2) Définir les quartiles et préparer les résultats
#-------------------------------------------------------------------------------

Parameter <- c("pat_age")
dfCoeff <- data.frame(Parameter) %>%
  mutate(
    T1 = quantile(data$pat_age, 0.25),
    T2 = quantile(data$pat_age, 0.50),
    T3 = quantile(data$pat_age, 0.75)
  )

rBias_pen <- -60
RMSE_pen <- -60

Percentages <- data.frame(model = models)

#-------------------------------------------------------------------------------
# 3) Fonction pour calculer scores et pourcentage par quartile
#-------------------------------------------------------------------------------

calculate_quartile_scores <- function(df_quart) {
  df_quart <- df_quart %>%
    group_by(model) %>%
    summarise(
      PE = median((Pred_conc - Obs_conc)/Obs_conc),
      RMSE = sqrt(mean((Pred_conc - Obs_conc)^2 / Obs_conc^2)),
      .groups = "drop"
    ) %>%
    mutate(
      score1 = exp(rBias_pen * abs(PE)),
      score2 = exp(RMSE_pen * RMSE),
      score = score1 * score2,
      percentage = score / sum(score)
    )
  return(df_quart)
}

#-------------------------------------------------------------------------------
# 4) Calculer les scores par quartile d'âge
#-------------------------------------------------------------------------------

quartiles <- list(
  Q1 = data %>% filter(pat_age < dfCoeff$T1),
  Q2 = data %>% filter(pat_age >= dfCoeff$T1 & pat_age < dfCoeff$T2),
  Q3 = data %>% filter(pat_age >= dfCoeff$T2 & pat_age < dfCoeff$T3),
  Q4 = data %>% filter(pat_age >= dfCoeff$T3)
)

Age_Infl <- list()
plots <- list()

for (i in 1:4) {
  qname <- paste0("Q", i)
  df_scores <- calculate_quartile_scores(quartiles[[qname]])
  Age_Infl[[qname]] <- df_scores$percentage
  p1 <- ggplot(df_scores, aes(x = model, y = PE)) + geom_col() + theme_bw() + ylim(-0.6,0.6) + ggtitle(paste("Relative Bias -", qname))
  p2 <- ggplot(df_scores, aes(x = model, y = RMSE)) + geom_col() + theme_bw() + ylim(0,0.8) + ggtitle(paste("RMSE -", qname))
  p3 <- ggplot(df_scores, aes(x = model, y = percentage)) + geom_col() + theme_bw() + ylim(0,1) + ggtitle(paste("Weight -", qname))
  plots[[qname]] <- list(p1, p2, p3)
}

# Afficher un exemple pour Q1
grid.arrange(grobs = plots$Q1, nrow = 3)

#-------------------------------------------------------------------------------
# 5) Déterminer l'influence de chaque quartile (proportion PO hors 80-125%)
#-------------------------------------------------------------------------------

data <- data %>%
  mutate(PO = pred_obs_percent)

misAGE <- sapply(1:4, function(i) {
  q <- quartiles[[i]]
  mean(q$pred_obs_percent < 80 | q$pred_obs_percent > 125)
})

names(misAGE) <- paste0("Q",1:4)
misAGE

#-------------------------------------------------------------------------------
# 6) Combinaison des poids et calcul de la prédiction finale
#-------------------------------------------------------------------------------

# Créer un dataframe avec les poids par modèle et quartile
weights_df <- data.frame(
  model = models,
  Q1 = Age_Infl[["Q1"]],
  Q2 = Age_Infl[["Q2"]],
  Q3 = Age_Infl[["Q3"]],
  Q4 = Age_Infl[["Q4"]]
)

# Ajouter le quartile à chaque patient
data_final <- data %>%
  mutate(
    quartile = case_when(
      pat_age < dfCoeff$T1 ~ "Q1",
      pat_age >= dfCoeff$T1 & pat_age < dfCoeff$T2 ~ "Q2",
      pat_age >= dfCoeff$T2 & pat_age < dfCoeff$T3 ~ "Q3",
      TRUE ~ "Q4"
    )
  ) %>%
  left_join(weights_df, by = "model") %>% 
  rowwise() %>%
  mutate(
    model_weight = case_when(
      quartile == "Q1" ~ Q1,
      quartile == "Q2" ~ Q2,
      quartile == "Q3" ~ Q3,
      quartile == "Q4" ~ Q4
    ),
    Age_Infl_quart = misAGE[as.numeric(substr(quartile,2,2))],
    final_weight = model_weight * Age_Infl_quart,
    weighted_pred = final_weight * Pred_conc
  ) %>%
  group_by(ID) %>%
  mutate(Predicted_conc = sum(weighted_pred)) %>%
  ungroup()

# Vérification
head(data_final)


#-------------------------------------------------------------------------------
# 7) Visualisation finale : prédictions par modèle vs pondérées
#-------------------------------------------------------------------------------

ggplot(data_final %>% filter(ID <= 10), aes(x = model, y = Pred_conc)) +
  geom_col(fill = "lightblue") +
  geom_point(aes(y = Predicted_conc), color = "red", size = 3) +
  facet_wrap(~ID) +
  theme_bw() +
  ggtitle("Prédictions originales (bleu) et prédictions pondérées (rouge)")


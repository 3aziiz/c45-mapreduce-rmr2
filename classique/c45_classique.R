library(RWeka)

train <- read.csv("data/processed/train.csv", stringsAsFactors = TRUE)
test  <- read.csv("data/processed/test.csv",  stringsAsFactors = TRUE)

# Les test doivent avoir les memes niveaux que train
for (col in names(test)) {
  test[[col]] <- factor(test[[col]], levels = levels(train[[col]]))
}

# Apprentissage C4.5 (J48) + mesure du temps
t <- system.time({
  modele <- J48(income ~ ., data = train)
})

# Prediction et evaluation
pred <- predict(modele, newdata = test)
accuracy <- mean(pred == test$income)
conf <- table(Reel = test$income, Predit = pred)

cat("\n=== C4.5 classique (J48) ===\n")
cat("Temps d'apprentissage (s) :", round(t["elapsed"], 2), "\n")
cat("Accuracy sur test :", round(accuracy * 100, 2), "%\n")
cat("Matrice de confusion :\n")
print(conf)
cat("Nombre de feuilles :", modele$classifier$measureNumLeaves(), "\n")
cat("Taille de l'arbre  :", modele$classifier$measureTreeSize(), "\n")



t2 <- system.time({
  modele_u <- J48(income ~ ., data = train, control = Weka_control(U = TRUE))
})
pred_u <- predict(modele_u, newdata = test)
cat("\n=== J48 sans elagage ===\n")
cat("Temps (s) :", round(t2["elapsed"], 2), "\n")
cat("Accuracy :", round(mean(pred_u == test$income) * 100, 2), "%\n")
cat("Feuilles :", modele_u$classifier$measureNumLeaves(), "\n")


# Sauvegarde des resultats pour la comparaison finale
saveRDS(list(temps = t["elapsed"], accuracy = accuracy, conf = conf),
        "results/resultat_classique.rds")
set.seed(42)

# 1. Lecture : "?" devient NA
d <- read.csv("data/raw/adult.csv", na.strings = "?", stringsAsFactors = TRUE)
cat("Avant nettoyage :", nrow(d), "lignes\n")

# 2. Suppression des lignes avec valeurs manquantes
d <- na.omit(d)
cat("Apres nettoyage :", nrow(d), "lignes\n")

# 3. Suppression des colonnes inutiles
d$fnlwgt <- NULL
d$education.num <- NULL

# 4. Discretisation des attributs numeriques
d$age <- cut(d$age, breaks = c(0, 25, 35, 45, 55, 65, Inf),
             labels = c("<=25", "26-35", "36-45", "46-55", "56-65", ">65"))
d$hours.per.week <- cut(d$hours.per.week, breaks = c(0, 30, 40, 50, Inf),
                        labels = c("<=30", "31-40", "41-50", ">50"))
d$capital.gain <- cut(d$capital.gain, breaks = c(-Inf, 0, 5000, Inf),
                      labels = c("0", "1-5000", ">5000"))
d$capital.loss <- cut(d$capital.loss, breaks = c(-Inf, 0, 1500, Inf),
                      labels = c("0", "1-1500", ">1500"))

# 5. Nettoyage des niveaux inutilises
d <- droplevels(d)

# 6. Split train / test (70 / 30)
idx   <- sample(nrow(d), size = 0.7 * nrow(d))
train <- d[idx, ]
test  <- d[-idx, ]

write.csv(train, "data/processed/train.csv", row.names = FALSE)
write.csv(test,  "data/processed/test.csv",  row.names = FALSE)

cat("Train :", nrow(train), "| Test :", nrow(test), "\n")
print(table(train$income))
str(train)
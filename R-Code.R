# ==============================================================================
# Machinelles Lernen
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. DATEN LADEN
# ------------------------------------------------------------------------------
setwd("C:/Users/tlili/Downloads/Hazem-Ilahi_Mohamed-Ben-Othman") # Pfad anpassen falls nötig
Daten <- read.csv("student_performance_data (1).csv", header=TRUE, sep=",", fill=TRUE, stringsAsFactors=TRUE)

# ------------------------------------------------------------------------------
# 2. DESKRIPTIVE ANALYSE & ABHÄNGIGKEITEN ZWISCHEN VARIABLEN
# ------------------------------------------------------------------------------
summary(Daten)

#zielvariable sind zwei: Grade und Overall_score

# Irrelevante Daten student-ID entfernen 
Daten$student_id <- NULL

cat("--- DATEN STRUKTUR ---\n")
summary(Daten)

# -- Nominale Daten visualisieren --
par(mfrow = c(2, 2))
plot(Daten$gender, main = "Gender", ylab = "Anzahl der Studenten") 
plot(Daten$internet_access, main = "Internet Access", ylab = "Anzahl der Studenten") 
plot(Daten$extra_classes, main = "Extra Classes", ylab = "Anzahl der Studenten") 
plot(Daten$parent_education, main = "Parent Education", ylab = "Anzahl der Studenten")

# -- Ordinale Zielvariable vorbereiten --
Daten$grade <- factor(Daten$grade, levels = c("A", "B", "C", "D", "F"), ordered = TRUE)
cat("\n--- VERTEILUNG DER ZIELVARIABLE (GRADE) ---\n")
print(table(Daten$grade))

# -- Metrische Daten visualisieren (Boxplots & Histogramme) --
par(mfrow = c(2, 4))
boxplot(Daten$study_hours_per_day, main = "Study Hours per Day")
boxplot(Daten$attendance_percentage, main = "Attendance Percentage")
boxplot(Daten$assignment_score, main = "Assignment Score")
boxplot(Daten$midterm_score, main = "Midterm Score")
boxplot(Daten$participation_score, main = "Participation Score")
boxplot(Daten$sleep_hours, main = "Sleep Hours")
boxplot(Daten$final_exam_score, main = "Final Exam Score")
boxplot(Daten$overall_score, main = "Overall Score")

par(mfrow = c(2, 4))
hist(Daten$study_hours_per_day, main = "Study Hours per Day", xlab = "Hours")
hist(Daten$attendance_percentage, main = "Attendance Percentage", xlab = "%")
hist(Daten$assignment_score, main = "Assignment Score", xlab = "Score")
hist(Daten$midterm_score, main = "Midterm Score", xlab = "Score")
hist(Daten$participation_score, main = "Participation Score", xlab = "Score")
hist(Daten$sleep_hours, main = "Sleep Hours", xlab = "Hours")
hist(Daten$final_exam_score, main = "Final Exam Score", xlab = "Score")
hist(Daten$overall_score, main = "Overall Score", xlab = "Score")

# -- Explorative Analyse: Abhängigkeiten --

# Abhängigkeit: Metrische Variablen vs. Grade
par(mfrow = c(2, 4))
boxplot(study_hours_per_day ~ grade, data = Daten, main = "Study Hours vs Grade")
boxplot(attendance_percentage ~ grade, data = Daten, main = "Attendance vs Grade")
boxplot(assignment_score ~ grade, data = Daten, main = "Assignment vs Grade")
boxplot(midterm_score ~ grade, data = Daten, main = "Midterm vs Grade")
boxplot(participation_score ~ grade, data = Daten, main = "Participation vs Grade")
boxplot(sleep_hours ~ grade, data = Daten, main = "Sleep Hours vs Grade")
boxplot(final_exam_score ~ grade, data = Daten, main = "Final Exam Final vs Grade")
boxplot(overall_score ~ grade, data = Daten, main = "Overall Score vs Grade")

# Kreuztabellen für nominale Variablen vs Grade
cat("\n--- KREUZTABELLEN NACH NOTENSTUFEN ---\n")
print(table(Daten$grade, Daten$gender))
print(table(Daten$grade, Daten$internet_access))
print(table(Daten$grade, Daten$extra_classes))
print(table(Daten$grade, Daten$parent_education))

# Korrelation zwischen metrischen Daten und dem Overall Score
# Nur numerische Spalten für die Korrelationsmatrix nutzen
num_cols <- sapply(Daten, is.numeric)
cor_matrix <- cor(Daten[, num_cols])
cat("\n--- KORRELATIONEN ZUM OVERALL SCORE ---\n")
print(cor_matrix["overall_score", ])

# Abhängigkeit: Nominale Variablen vs. Overall Score
par(mfrow = c(2,2))
boxplot(overall_score ~ gender, data = Daten, main = "Gender vs Overall Score")
boxplot(overall_score ~ internet_access, data = Daten, main = "Internet Access vs Overall Score")
boxplot(overall_score ~ extra_classes, data = Daten, main = "Extra Classes vs Overall Score")
boxplot(overall_score ~ parent_education, data = Daten, main = "Parent Education vs Overall Score")

# Klassenungleichgewicht visualisieren
par(mfrow = c(1,1))
barplot(table(Daten$grade), main = "Verteilung der Grades",
        col = c("darkgreen","lightgreen","yellow","orange","red"),
        ylab = "Anzahl Schüler")


# ==============================================================================
# 3. USE CASE 1: IDENTIFIZIERUNG GEFÄHRDETER STUDENTEN
#
# ==============================================================================

Daten_UC1 <- Daten
# Entfernung redundanter und nicht relevanter Variablen für diesen Use Case
Daten_UC1$overall_score <- NULL
Daten_UC1$final_exam_score <- NULL
Daten_UC1$study_hours_per_day <- NULL
Daten_UC1$sleep_hours <- NULL
Daten_UC1$gender <- NULL
Daten_UC1$internet_access <- NULL
Daten_UC1$extra_classes <- NULL
Daten_UC1$parent_education <- NULL

# Daten aufteilen (70% Train, 30% Test)
train_UC1 <- Daten_UC1[1:7000, ]
test_UC1  <- Daten_UC1[7001:10000, ]
y_test_UC1 <- test_UC1$grade

# --- Verfahren 1: Entscheidungsbaum ---
library(tree)
Baum <- tree(grade ~ attendance_percentage + assignment_score + midterm_score + participation_score, data = train_UC1)
tuning_tree <- cv.tree(Baum, K = 5)
t <- which.min(tuning_tree$dev) 
Anzahl.Endknoten <- tuning_tree$size[t]
if(length(Anzahl.Endknoten) == 0 || is.na(Anzahl.Endknoten)) { Anzahl.Endknoten <- 5 }
model_tree <- prune.tree(Baum, best = Anzahl.Endknoten)

par(mfrow = c(1, 1))
plot(model_tree)
text(model_tree, pretty = 0)

prognosen_tree <- predict(model_tree, test_UC1, type = "class")
cat("\n--- ERGEBNIS ENTSCHEIDUNGSBAUM ---\n")
print(table(Vorhersage = prognosen_tree, Wahrheit = y_test_UC1))
acc_tree <- mean(as.character(prognosen_tree) == as.character(y_test_UC1))
cat("Accuracy Entscheidungsbaum:", round(acc_tree, 4), "\n") #0.534

# --- Verfahren 2: K-nearest Neighbor ---
library(kknn)
tuning_knn <- train.kknn(grade ~ attendance_percentage + assignment_score + midterm_score + participation_score, data = train_UC1, kmax = 30)

# Das k mit dem geringsten Vorhersagefehler extrahieren
bestes_k_UC1 <- tuning_knn$best.parameters$k
model_knn_UC1 <- kknn(grade ~ attendance_percentage + assignment_score + midterm_score + participation_score,
                      train = train_UC1, test = test_UC1, k = bestes_k_UC1, scale = TRUE)
prognosen_knn_UC1 <- fitted(model_knn_UC1)
cat("\n--- [2] ERGEBNIS K-NN ---\n")
print(table(Vorhersage = as.character(prognosen_knn_UC1), Wahrheit = as.character(y_test_UC1)))
acc_knn_UC1 <- mean(as.character(prognosen_knn_UC1) == as.character(y_test_UC1))
cat("Accuracy K-NN:", round(acc_knn_UC1, 4), "\n") #0.5587


# --- Verfahren 3: Support Vector Machine  ---
library(e1071)
model_svm_UC1 <- svm(grade ~ attendance_percentage + assignment_score + midterm_score + participation_score, 
                     data = train_UC1, scale = TRUE, type = "C-classification", kernel = "radial")
prognosen_svm_UC1 <- predict(model_svm_UC1, test_UC1[, c("attendance_percentage", "assignment_score", "midterm_score", "participation_score")])
cat("\n--- [3] ERGEBNIS SVM ---\n")
print(table(Vorhersage = as.character(prognosen_svm_UC1), Wahrheit = as.character(y_test_UC1)))
acc_svm_UC1 <- mean(as.character(prognosen_svm_UC1) == as.character(y_test_UC1))
cat("Accuracy SVM:", round(acc_svm_UC1, 4), "\n")


# ==============================================================================
# 4. USE CASE 2: TOOL ZUR NOTENMAXIMIERUNG
#
# ==============================================================================
Daten_UC2 <- Daten


# Entfernung der Leistungsdaten.
Daten_UC2$grade <- NULL
Daten_UC2$midterm_score <- NULL
Daten_UC2$assignment_score <- NULL
Daten_UC2$attendance_percentage <- NULL
Daten_UC2$final_exam_score <- NULL
Daten_UC2$participation_score <- NULL

train_UC2 <- Daten_UC2[1:7000, ]
test_UC2  <- Daten_UC2[7001:10000, ]
y_test_UC2 <- test_UC2$overall_score

# Baseline (Naive Prognose: Mittelwert)
baseline_pred <- mean(train_UC2$overall_score)
mae_baseline <- mean(abs(y_test_UC2 - baseline_pred))
cat("MAE (Mittelwert-Strategie):", round(mae_baseline, 4), "\n")

# --- Regression (Vorhersage des exakten Scores) ---
model_lm_UC2 <- lm(overall_score ~ ., data = train_UC2)
prognosen_lm_UC2 <- predict(model_lm_UC2, test_UC2)
mae_lm_UC2 <- mean(abs(y_test_UC2 - prognosen_lm_UC2))

library(e1071)

# SVM UC2 mit Tuning
tune_svm_UC2 <- tune.svm(
  overall_score ~ .,
  data   = train_UC2,
  type   = "eps-regression",
  kernel = "radial",
  cost   = c(1, 4),
  gamma  = c(0.1, 0.25),
  tunecontrol = tune.control(cross = 3)
)
model_svm_UC2     <- tune_svm_UC2$best.model
prognosen_svm_UC2 <- predict(model_svm_UC2, test_UC2)
mae_svm_UC2       <- mean(abs(y_test_UC2 - prognosen_svm_UC2))
cat("SVM Regression MAE:", round(mae_svm_UC2, 4), "\n")

if(require(ANN2)){
  X_train_nn <- model.matrix(overall_score ~ . - 1, data = train_UC2)
  y_train_nn <- train_UC2$overall_score
  X_test_nn  <- model.matrix(overall_score ~ . - 1, data = test_UC2)
  
  model_nn_UC2 <- neuralnetwork(X_train_nn, y_train_nn, hidden.layers = c(5,5), 
                                regression = TRUE, loss.type = "absolute", 
                                learn.rates = 1e-04, n.epochs = 300, verbose = FALSE)
  prognosen_nn_UC2 <- predict(model_nn_UC2, X_test_nn)$predictions
  mae_nn_UC2 <- mean(abs(y_test_UC2 - prognosen_nn_UC2))
} else {
  mae_nn_UC2 <- NA
}

cat("--- ERGEBNISSE REGRESSION (Exakter Score) ---\n")
cat("Lineare Regression MAE:   ", round(mae_lm_UC2, 4), "\n") 
cat("SVM Regression MAE:       ", round(mae_svm_UC2, 4), "\n") 
if(!is.na(mae_nn_UC2)) cat("Neuronales Netz MAE:      ", round(mae_nn_UC2, 4), "\n")



# ==============================================================================
# UC3: TALENT-SCOUTING FÜR UNTERNEHMEN
# Anwendung des in UC1 trainierten SVM-Modells
# ==============================================================================

cat("\n--- USE CASE 3: HR-RECRUITING (TALENT SCOUTING) ---\n")

# Künstliche Bewerberdaten
bewerber_pool <- data.frame(
  Bewerber_ID           = c("B-01","B-02","B-03","B-04","B-05","B-06","B-07","B-08"),
  attendance_percentage = c(98, 70, 95, 60, 100, 85, 92, 75),
  assignment_score      = c(95, 65, 88, 55, 98, 78, 85, 60),
  midterm_score         = c(69, 60, 85, 50, 96, 75, 82, 58),
  participation_score   = c(90, 50, 85, 45, 100, 70, 80, 55)
)

# Nur Merkmale, die auch das SVM-Modell kennt
X_bewerber <- bewerber_pool[, c(
  "attendance_percentage",
  "assignment_score",
  "midterm_score",
  "participation_score"
)]

# Vorhersage mit dem in UC1 trainierten Modell
bewerber_pool$Predicted_Grade <- predict(model_svm_UC1, X_bewerber)

# Interview-Einladung für Top-Kandidaten
top_kandidaten <- subset(bewerber_pool, Predicted_Grade %in% c("A", "B"))

cat("Von 8 Bewerbern haben folgende Kandidaten das Potenzial für Top-Noten (A oder B).\n")
print(top_kandidaten[, c("Bewerber_ID", "Predicted_Grade")])
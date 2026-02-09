

dane <- read.csv("C:/Users/julka/Desktop/5 semestr/Eksploracja danych/case_study/bank-full.csv", sep=';')

head(dane)
tail(dane)

missing_values <- sum(is.na(dane))
print(missing_values)

summary(dane)
str(dane)

# -----------------------------
# rozklad zmiennej y
# -----------------------------
y_prop <- dane %>%
  group_by(y) %>%
  summarise(n = n(), .groups = "drop") %>%
  mutate(prop = n / sum(n))

ggplot(y_prop, aes(x = y, y = prop, fill = y)) +
  geom_bar(stat = "identity", width = 0.5) +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)), 
            vjust = -0.5, size = 4) +
  scale_fill_manual(values = c("pink", "lightgreen"), labels = c("Nie", "Tak")) +
  labs(
    title = "Rozklad decyzji klientów o zalozeniu lokaty",
    x = "Decyzja klienta",
    y = "Proporcja",
    fill = "Decyzja"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    axis.text.x = element_text(face = "bold")
  )

# -----------------------------
# histogram wieku
# -----------------------------
ggplot(dane, aes(x = age)) +
  geom_histogram(fill = "lightblue", color = "black", bins = 30) +
  labs(
    title = "Rozklad wieku klientów",
    x = "Wiek",
    y = "Liczba klientów"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5)
  )

# -----------------------------
# zawod
# -----------------------------
job_prop <- dane %>%
  group_by(job, y) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(job) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup()

job_order <- job_prop %>% filter(y=="yes") %>% arrange(prop) %>% pull(job)
job_prop$job <- factor(job_prop$job, levels = job_order)

ggplot(job_prop, aes(x = job, y = prop, fill = y)) +
  geom_bar(stat="identity", position=position_dodge(width=0.8)) +
  geom_text(aes(label = scales::percent(prop, accuracy=1)), 
            position=position_dodge(width=0.8), vjust=-0.5, size=3) +
  scale_fill_manual(values=c("pink","lightgreen"), labels=c("Nie","Tak")) +
  labs(
    title="Zaleznosc zawodu klienta od decyzji o lokacie",
    x="Zawód klienta",
    y="Proporcja decyzji",
    fill="Decyzja"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle=45, hjust=1))

# -----------------------------
# stn cywilny
# -----------------------------
marital_prop <- dane %>%
  group_by(marital, y) %>%
  summarise(n=n(), .groups="drop") %>%
  group_by(marital) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup()

marital_order <- marital_prop %>% filter(y=="yes") %>% arrange(prop) %>% pull(marital)
marital_prop$marital <- factor(marital_prop$marital, levels=marital_order)

ggplot(marital_prop, aes(x = marital, y = prop, fill = y)) +
  geom_bar(stat="identity", position=position_dodge(width=0.8)) +
  geom_text(aes(label=scales::percent(prop, accuracy=1)), 
            position=position_dodge(width=0.8), vjust=-0.5, size=3) +
  scale_fill_manual(values=c("pink","lightgreen"), labels=c("Nie","Tak")) +
  labs(
    title="Stan cywilny a decyzja o zalozeniu lokaty",
    x="Stan cywilny",
    y="Proporcja decyzji",
    fill="Decyzja"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle=45, hjust=1))

# -----------------------------
# edukacja
# -----------------------------
education_prop <- dane %>%
  
  group_by(education, y) %>%
  summarise(n=n(), .groups="drop") %>%
  group_by(education) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup()

education_order <- education_prop %>% filter(y=="yes") %>% arrange(prop) %>% pull(education)
education_prop$education <- factor(education_prop$education, levels=education_order)

ggplot(education_prop, aes(x = education, y = prop, fill = y)) +
  geom_bar(stat="identity", position=position_dodge(width=0.8)) +
  geom_text(aes(label=scales::percent(prop, accuracy=1)), 
            position=position_dodge(width=0.8), vjust=-0.5, size=3) +
  scale_fill_manual(values=c("pink","lightgreen"), labels=c("Nie","Tak")) +
  labs(
    title="Wyksztalcenie a decyzja o zalozeniu lokaty",
    x="Wyksztalcenie",
    y="Proporcja decyzji",
    fill="Decyzja"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle=45, hjust=1))

# -----------------------------
# przygotowanie danych binarnych do korelacji
# -----------------------------
dane_bin <- dane %>%
  mutate(
    y_num = ifelse(y=="yes",1,0),
    default_num = ifelse(default=="yes",1,0),
    housing_num = ifelse(housing=="yes",1,0),
    loan_num = ifelse(loan=="yes",1,0),
    previous_contact = ifelse(previous>0,"Tak","Nie")
  )

# -----------------------------
# wczesniejszy kontakt
# -----------------------------
prev_prop <- dane_bin %>%
  group_by(previous_contact, y) %>%
  summarise(n = n(), .groups="drop") %>%
  group_by(previous_contact) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup()

ggplot(prev_prop, aes(x=previous_contact, y=prop, fill=y)) +
  geom_bar(stat="identity", position=position_dodge(width=0.8)) +
  geom_text(aes(label=scales::percent(prop, accuracy=1)), 
            position=position_dodge(width=0.8), vjust=-0.5, size=3) +
  scale_fill_manual(values=c("pink","lightgreen"), labels=c("Nie","Tak")) +
  labs(
    title="Wczesniejszy kontakt a decyzja o lokacie",
    x="Byl wczesniejszy kontakt?",
    y="Proporcja decyzji",
    fill="Decyzja"
  ) +
  theme_minimal()

# -----------------------------
# czas trwania ostatniego kontaktu
# -----------------------------
ggplot(dane_bin, aes(x=duration, fill=y)) +
  geom_histogram(position="stack", bins=5, color="black") +
  scale_fill_manual(values=c("pink","lightgreen"), labels=c("Nie","Tak")) +
  labs(
    title="Czas trwania ostatniego kontaktu a decyzja o lokacie",
    x="Czas trwania kontaktu (sekundy)",
    y="Liczba klientów",
    fill="Decyzja"
  ) +
  theme_minimal()


# Tworzymy zmienna long_contact: dlugosc kontaktu powyzej 300 sekund = dlugi
dane <- dane %>% mutate(
  long_contact = ifelse(duration > 300, "Dlgi", "Krótki")
)

# Obliczamy proporcje yes/no w kazdej grupie
long_contact_prop <- dane %>%
  group_by(long_contact, y) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(long_contact) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup()

# Wykres slupkowy
ggplot(long_contact_prop, aes(x = long_contact, y = prop, fill = y)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  geom_text(aes(label = scales::percent(prop, accuracy = 1)), 
            position = position_dodge(width = 0.8), vjust = -0.5, size = 4) +
  scale_fill_manual(values = c("pink", "lightgreen"), labels = c("Nie", "Tak")) +
  labs(
    title = "Decyzja o zalozeniu lokaty w zaleznosci od dlugosci kontaktu",
    x = "Dlugosc kontaktu",
    y = "Proporcja decyzji",
    fill = "Decyzja"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(face = "bold"),
    plot.title = element_text(face = "bold", hjust = 0.5)
  )


# -----------------------------
# liczba kontaktów w kampanii
# -----------------------------
ggplot(dane_bin, aes(x=campaign, fill=y)) +
  geom_histogram(position="stack", bins=5, color="black") +
  scale_fill_manual(values=c("pink","lightgreen"), labels=c("Nie","Tak")) +
  labs(
    title="Liczba kontaktów w kampanii a decyzja o lokacie",
    x="Liczba kontaktów w kampanii",
    y="Liczba klientów",
    fill="Decyzja"
  ) +
  theme_minimal()

# -----------------------------
# pdays
# -----------------------------
ggplot(dane_bin, aes(x=pdays, fill=y)) +
  geom_histogram(position="stack", bins=30, color="black") +
  scale_fill_manual(values=c("pink","lightgreen"), labels=c("Nie","Tak")) +
  labs(
    title="Liczba dni od poprzedniego kontaktu a decyzja o lokacie",
    x="Liczba dni od poprzedniego kontaktu (-1 = brak)",
    y="Liczba klientów",
    fill="Decyzja"
  ) +
  theme_minimal()

# -----------------------------
# macierz korelacji 
# -----------------------------
vars_to_cor <- c("age","balance","duration","campaign","pdays","previous","day",
                 "y_num","default_num","housing_num","loan_num")

cor_matrix <- cor(dane_bin[, vars_to_cor])

corrplot(cor_matrix, method="color", addCoef.col="black",
         number.cex=0.7, tl.cex=0.8, tl.srt=45,
         title="Macierz wspólczynników liniowej korelacji Pearsona",
         mar=c(0,0,1,0))




# -----------------------------
# wybór zmiennych istotnych do modelu
# ----------------------------
dane <- dane %>%
  mutate(long_contact = ifelse(duration > 300, "Dlugi", "Krótki"))
dane <- dane %>% 
  mutate(previous_contact = ifelse(previous >0, "tak", "nie" ))



vars_model <- c("long_contact", "poutcome", "job", 
                "marital", "education", "previous_contact", "y")

dane_model <- dane[, vars_model]
dane$y <- as.factor(dane$y)


# -----------------------------
# podzial na zbiór treningowy i walidacyjny (80/20)
# -----------------------------
set.seed(123)
train_index <- sample(seq_len(nrow(dane_model)), size = 0.7*nrow(dane_model))
train_data <- dane_model[train_index, ]
validation_data <- dane_model[-train_index, ]

# -----------------------------
# CART bez przycinania
# -----------------------------
cart_model <- rpart(y ~ ., data=train_data, method="class",parms = list(prior = c("no" = 0.3, "yes" = 0.7)))

rpart.plot(cart_model, main="Drzewo CART bez przycinania")

cart_pred_val <- predict(cart_model, validation_data, type = "class")
cart_prob_val <- predict(cart_model, validation_data, type = "prob")[, "yes"]
validation_data$y <- factor(validation_data$y, levels = c("no", "yes"))
cart_pred_val <- factor(cart_pred_val, levels = c("no", "yes"))

cart_cm <- confusionMatrix(cart_pred_val, validation_data$y, positive="yes")
print(cart_cm)

cart_roc <- roc(response = validation_data$y, predictor = cart_prob_val, levels=c("no","yes"))
print(paste("AUC CART (bez przycinania):", auc(cart_roc)))

plot(cart_roc, main="Krzywa ROC dla CART bez przycinania")

# -----------------------------
# pruning
# -----------------------------
printcp(cart_model)
plotcp(cart_model)

opt <- which.min(cart_model$cptable[,'xerror'])
cp <- cart_model$cptable[opt, 'CP']

pruned_cart <- prune(cart_model, cp)
rpart.plot(pruned_cart, main="Drzewo CART po przycinaniu")

pruned_cart_pred_val <- predict(pruned_cart, validation_data, type = "class")
pruned_cart_prob_val <- predict(pruned_cart, validation_data, type = "prob")[, "yes"]

pruned_cart_cm <- confusionMatrix(pruned_cart_pred_val, validation_data$y, positive="yes")
print(pruned_cart_cm)

pruned_cart_roc <- roc(response = validation_data$y, predictor = pruned_cart_prob_val, levels=c("no","yes"))
print(paste("AUC CART (po przycinaniu):", auc(pruned_cart_roc)))
plot(pruned_cart_roc, main="Krzywa ROC dla CART po przycinaniu")

# -----------------------------
# rndom Forest
# -----------------------------
table(train_data$y)
train_data$y <- factor(train_data$y, levels = c("no", "yes"))
validation_data$y <- factor(validation_data$y, levels = c("no", "yes"))

set.seed(123)
rf_model <- randomForest(
  y ~ ., 
  data = train_data, 
  ntree = 500, 
  mtry = 3, 
  importance = TRUE,
  sampsize = c("no" = 3723, "yes" = 3723)  # równowazymy klasy
)

rf_pred_val <- predict(rf_model, validation_data, type = "class")
rf_prob_val <- predict(rf_model, validation_data, type = "prob")[, "yes"]

rf_cm <- confusionMatrix(rf_pred_val, validation_data$y, positive="yes")
print(rf_cm)

rf_roc <- roc(response = validation_data$y, predictor = rf_prob_val, levels=c("no","yes"))
print(paste("AUC RF:", auc(rf_roc)))
plot(rf_roc, main="Krzywa ROC dla Random Forest")

importance(rf_model)
varImpPlot(rf_model, main="Waznosc zmiennych w Random Forest")
# -----------------------------
#predykcja dla 4 obserwacji
# ----------------------------
set.seed(63)
#set.seed(64)
#set.seed(65)


test4 <- dane_model[sample(nrow(dane_model), 4), ]

y_true <- test4$y
cart_pred4 <- predict(cart_model, test4, type = "class")
cart_prob4 <- predict(cart_model, test4, type = "prob")[, "yes"]

rf_pred4 <- predict(rf_model, test4, type = "class")
rf_prob4 <- predict(rf_model, test4, type = "prob")[, "yes"]

predictions_combined <- data.frame(
  Obserwacja = 1:4,
  Rzeczywista_klasa = y_true,
  CART_predykcja = cart_pred4,
  CART_prob_yes = round(cart_prob4, 3),
  RF_predykcja = rf_pred4,
  RF_prob_yes = round(rf_prob4, 3)
)

print("Porównanie predykcji dla CART i Random Forest")
print(predictions_combined)




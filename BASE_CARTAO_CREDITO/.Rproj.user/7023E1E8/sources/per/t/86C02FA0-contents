############################################################
# PROJETO - COMPARAÇÃO DE MODELOS DE MACHINE LEARNING
# DATASET: DEFAULT OF CREDIT CARD CLIENTS
# OBJETIVO:
# Comparar algoritmos utilizando:
# - Dados RAW
# - SMOTE
# - SMOTE + Downsampling
# E posteriormente aplicar seleção de variáveis no Random Forest
############################################################



# ==========================================================
# INSTALAÇÃO E CARREGAMENTO DE PACOTES
# ==========================================================

# Lista de pacotes necessários
pacotes <- c(
  "readxl",
  "smotefamily",
  "caret",
  "FactoMineR",
  "factoextra",
  "FSelector",
  "rpart",
  "randomForest",
  "class",
  "e1071",
  "naivebayes",
  "dplyr"
)

# Verifica quais não estão instalados
novos_pacotes <- pacotes[!(pacotes %in% installed.packages()[,"Package"])]

# Instala só os que faltam
if(length(novos_pacotes)) {
  install.packages(novos_pacotes)
}

# Carrega todos
lapply(pacotes, library, character.only = TRUE)


# ==========================================================
# LEITURA DOS DADOS
# ==========================================================
data_credit <- read_excel("default of credit card clients.xls", skip = 1)

head(data_credit)



# ==========================================================
# PREPROCESSAMENTO
# ==========================================================

# Removendo ID
data_credit$ID <- NULL

# Renomeando variável alvo
colnames(data_credit)[colnames(data_credit) ==
                        "default payment next month"] <- "default.payment.next.month"

# Transformando em fator
data_credit$default.payment.next.month <- 
  as.factor(data_credit$default.payment.next.month)

# Ajustando valores inválidos de EDUCATION
data_credit$EDUCATION[data_credit$EDUCATION %in% c(0,5,6)] <- 4

summary(data_credit)



# ==========================================================
# SMOTE (Balanceamento de dados)
# ==========================================================

set.seed(123)
data_credit_smote <- SMOTE(
  data_credit[,-24],
  data_credit[,24],
  K = 5,
  dup_size = 2
)

data_smote <- data_credit_smote$data
data_smote$class <- as.factor(data_smote$class)

# Ajustando variáveis categóricas
data_smote$SEX <- round(data_smote$SEX)
data_smote$EDUCATION <- round(data_smote$EDUCATION)
data_smote$MARRIAGE <- round(data_smote$MARRIAGE)



# ==========================================================
# DOWNSAMPLING
# ==========================================================

set.seed(123)
data_smote_down <- downSample(
  data_smote[, -24],
  data_smote$class,
  list = FALSE
)

data_smote_down <- as.data.frame(data_smote_down)
rownames(data_smote_down) <- NULL

# Ajuste final
data_smote_down$SEX <- round(data_smote_down$SEX)
data_smote_down$EDUCATION <- round(data_smote_down$EDUCATION)
data_smote_down$MARRIAGE <- round(data_smote_down$MARRIAGE)


# ==========================================================
# PCA - DADOS ORIGINAIS
# ==========================================================

set.seed(123)
res_original.pca <- PCA(scale(data_credit[,-24]), graph = FALSE)

summary(res_original.pca)

# Scree Plot
fviz_eig(
  res_original.pca,
  addlabels = TRUE,
  ylim = c(0, 40),
  title = "Variância explicada - RAW"
)

# PCA indivíduos
fviz_pca_ind(
  res_original.pca,
  geom.ind = "point",
  col.ind = data_credit$default.payment.next.month,
  palette = c("#00AFBB","#E7B800"),
  alpha.ind = 0.4,
  pointsize = 1.5,
  addEllipses = TRUE,
  legend.title = "Groups",
  title = "PCA - RAW DATA"
)


# ==========================================================
# PCA - SMOTE
# ==========================================================

set.seed(123)
res_smote.pca <- PCA(scale(data_smote[,-24]), graph = FALSE)

# Scree Plot
fviz_eig(
  res_smote.pca,
  addlabels = TRUE,
  ylim = c(0,40),
  title = "Variância explicada - SMOTE"
)

# PCA indivíduos
fviz_pca_ind(
  res_smote.pca,
  geom.ind = "point",
  col.ind = data_smote$class,
  palette = c("#00AFBB","#E7B800"),
  alpha.ind = 0.4,
  pointsize = 1.5,
  addEllipses = TRUE,
  legend.title = "Groups",
  title = "PCA - SMOTE"
)


# ==========================================================
# PCA - SMOTE + DOWN
# ==========================================================

set.seed(123)
res_smote_down.pca <- PCA(scale(data_smote_down[,-24]), graph = FALSE)

summary(res_smote_down.pca)

# Scree Plot
fviz_eig(
  res_smote_down.pca,
  addlabels = TRUE,
  ylim = c(0,40),
  title = "Variância explicada - SMOTE + DOWN"
)

# PCA indivíduos
fviz_pca_ind(
  res_smote_down.pca,
  geom.ind = "point",
  col.ind = data_smote_down$Class,
  palette = c("#00AFBB","#E7B800"),
  alpha.ind = 0.4,
  pointsize = 1.5,
  addEllipses = TRUE,
  legend.title = "Groups",
  title = "PCA - SMOTE + DOWN"
)


# ==========================================================
# CONTRIBUIÇÃO DAS VARIÁVEIS NO PCA
# ==========================================================

# Variáveis mais importantes para Dim1
fviz_contrib(
  res_smote_down.pca,
  choice = "var",
  axes = 1,
  top = 10
)

# Variáveis mais importantes para Dim2
fviz_contrib(
  res_smote_down.pca,
  choice = "var",
  axes = 2,
  top = 10
)


# ==========================================================
# TRANSFORMAÇÃO DE VARIÁVEIS CATEGÓRICAS
# ==========================================================

data_smote_down$SEX <- as.factor(data_smote_down$SEX)
data_smote_down$EDUCATION <- as.factor(data_smote_down$EDUCATION)
data_smote_down$MARRIAGE <- as.factor(data_smote_down$MARRIAGE)
data_smote_down$Class <- as.factor(data_smote_down$Class)


# ==========================================================
# SELEÇÃO DE VARIÁVEIS
# ==========================================================

# CFS
set.seed(123)
cfs <- cfs(Class ~ ., data_smote_down)
cfs

# Chi-Squared
set.seed(123)
chi <- chi.squared(Class ~ ., data_smote_down)

chi <- as.data.frame(chi)

chi_sorted <- chi[order(-chi$attr_importance), , drop = FALSE]

head(chi_sorted, 4)


# ==========================================================
# DIVISÃO TREINO / TESTE
# ==========================================================

# RAW
set.seed(123)
train_index_raw <- createDataPartition(
  data_credit$default.payment.next.month,
  p = 0.7,
  list = FALSE
)

train_raw <- data_credit[train_index_raw, ]
test_raw  <- data_credit[-train_index_raw, ]

# SMOTE
set.seed(123)
train_index_smote <- createDataPartition(
  data_smote$class,
  p = 0.7,
  list = FALSE
)

train_smote <- data_smote[train_index_smote, ]
test_smote  <- data_smote[-train_index_smote, ]

# SMOTE + DOWN
set.seed(123)
train_index_smote_down <- createDataPartition(
  data_smote_down$Class,
  p = 0.7,
  list = FALSE
)

train_smote_down <- data_smote_down[train_index_smote_down, ]
test_smote_down  <- data_smote_down[-train_index_smote_down, ]


# ==========================================================
# CONTROLE DO CARET
# ==========================================================

ctrl_cv5 <- trainControl(
  method = "cv",
  number = 5,
)


# ==========================================================
# FUNÇÃO DE AVALIAÇÃO
# ==========================================================

avaliar_modelo <- function(modelo, test_data, nome_classe){
  
  pred <- predict(modelo, test_data)
  cm <- confusionMatrix(pred, test_data[[nome_classe]])
  
  return(list(
    Accuracy = as.numeric(cm$overall["Accuracy"]),
    Sensitivity = as.numeric(cm$byClass["Sensitivity"]),
    Specificity = as.numeric(cm$byClass["Specificity"])
  ))
}


# ==========================================================
# TREINAMENTO DOS MODELOS
# ==========================================================

# DECISION TREE
set.seed(123)
model_dt_raw <- train(
  default.payment.next.month ~ .,
  data = train_raw,
  method = "rpart",
  trControl = ctrl_cv5
)

set.seed(123)
model_dt_smote <- train(
  class ~ .,
  data = train_smote,
  method = "rpart",
  trControl = ctrl_cv5
)

set.seed(123)
model_dt_smote_down <- train(
  Class ~ .,
  data = train_smote_down,
  method = "rpart",
  trControl = ctrl_cv5
)

res_dt_raw <- avaliar_modelo(model_dt_raw, test_raw, "default.payment.next.month")
res_dt_smote <- avaliar_modelo(model_dt_smote, test_smote, "class")
res_dt_smote_down <- avaliar_modelo(model_dt_smote_down, test_smote_down, "Class")

# RANDOM FOREST
set.seed(123)
model_rf_raw <- train(
  default.payment.next.month ~ .,
  data = train_raw,
  method = "rf",
  trControl = ctrl_cv5,
  tuneLength = 3,
  ntree = 200
)

set.seed(123)
model_rf_smote <- train(
  class ~ .,
  data = train_smote,
  method = "rf",
  trControl = ctrl_cv5,
  tuneLength = 3,
  ntree = 200
)

set.seed(123)
model_rf_smote_down <- train(
  Class ~ .,
  data = train_smote_down,
  method = "rf",
  trControl = ctrl_cv5,
  tuneLength = 3,
  ntree = 200
)

res_rf_raw <- avaliar_modelo(model_rf_raw, test_raw, "default.payment.next.month")
res_rf_smote <- avaliar_modelo(model_rf_smote, test_smote, "class")
res_rf_smote_down <- avaliar_modelo(model_rf_smote_down, test_smote_down, "Class")

# KNN
set.seed(123)
model_knn_raw <- train(
  default.payment.next.month ~ .,
  data = train_raw,
  method = "knn",
  trControl = ctrl_cv5,
  tuneLength = 5,
  preProcess = c("center","scale")
)

set.seed(123)
model_knn_smote <- train(
  class ~ .,
  data = train_smote,
  method = "knn",
  trControl = ctrl_cv5,
  tuneLength = 5,
  preProcess = c("center","scale")
)

set.seed(123)
model_knn_smote_down <- train(
  Class ~ .,
  data = train_smote_down,
  method = "knn",
  trControl = ctrl_cv5,
  tuneLength = 5,
  preProcess = c("center","scale")
)

res_knn_raw <- avaliar_modelo(model_knn_raw, test_raw, "default.payment.next.month")
res_knn_smote <- avaliar_modelo(model_knn_smote, test_smote, "class")
res_knn_smote_down <- avaliar_modelo(model_knn_smote_down, test_smote_down, "Class")

# SVM
set.seed(123)
model_svm_raw <- train(
  default.payment.next.month ~ .,
  data = train_raw,
  method = "svmRadial",
  trControl = ctrl_cv5,
  tuneLength = 3
)

set.seed(123)
model_svm_smote <- train(
  class ~ .,
  data = train_smote,
  method = "svmRadial",
  trControl = ctrl_cv5,
  tuneLength = 3
)

set.seed(123)
model_svm_smote_down <- train(
  Class ~ .,
  data = train_smote_down,
  method = "svmRadial",
  trControl = ctrl_cv5,
  tuneLength = 3
)
res_svm_raw <- avaliar_modelo(model_svm_raw, test_raw, "default.payment.next.month")
res_svm_smote <- avaliar_modelo(model_svm_smote, test_smote, "class")
res_svm_smote_down <- avaliar_modelo(model_svm_smote_down, test_smote_down, "Class")

# REGRESSÃO LOGÍSTICA
set.seed(123)
model_log_raw <- train(
  default.payment.next.month ~ .,
  data = train_raw,
  method = "glm",
  family = "binomial",
  trControl = ctrl_cv5
)

set.seed(123)
model_log_smote <- train(
  class ~ .,
  data = train_smote,
  method = "glm",
  family = "binomial",
  trControl = ctrl_cv5
)

set.seed(123)
model_log_smote_down <- train(
  Class ~ .,
  data = train_smote_down,
  method = "glm",
  family = "binomial",
  trControl = ctrl_cv5
)

res_log_raw <- avaliar_modelo(model_log_raw, test_raw, "default.payment.next.month")
res_log_smote <- avaliar_modelo(model_log_smote, test_smote, "class")
res_log_smote_down <- avaliar_modelo(model_log_smote_down, test_smote_down, "Class")

# NAIVE BAYES
set.seed(123)
model_nb_raw <- train(
  default.payment.next.month ~ .,
  data = train_raw,
  method = "nb",
  trControl = ctrl_cv5,
  tuneLength = 3
)

set.seed(123)
model_nb_smote <- train(
  class ~ .,
  data = train_smote,
  method = "nb",
  trControl = ctrl_cv5,
  tuneLength = 3
)

set.seed(123)
model_nb_smote_down <- train(
  Class ~ .,
  data = train_smote_down,
  method = "nb",
  trControl = ctrl_cv5,
  tuneLength = 3
)

res_nb_raw <- avaliar_modelo(model_nb_raw, test_raw, "default.payment.next.month")
res_nb_smote <- avaliar_modelo(model_nb_smote, test_smote, "class")
res_nb_smote_down <- avaliar_modelo(model_nb_smote_down, test_smote_down, "Class")


# ==========================================================
# TABELA FINAL COM TODOS OS MODELOS
# ==========================================================

tabela_final <- data.frame(
  Algoritmo = rep(c("Decision Tree","Random Forest","KNN",
                    "SVM","Logistic Regression","Naive Bayes"), each=3),
  
  Dataset = rep(c("RAW","SMOTE","SMOTE + DOWN"), times=6),
  
  Accuracy = c(
    res_dt_raw$Accuracy, res_dt_smote$Accuracy, res_dt_smote_down$Accuracy,
    res_rf_raw$Accuracy, res_rf_smote$Accuracy, res_rf_smote_down$Accuracy,
    res_knn_raw$Accuracy, res_knn_smote$Accuracy, res_knn_smote_down$Accuracy,
    res_svm_raw$Accuracy, res_svm_smote$Accuracy, res_svm_smote_down$Accuracy,
    res_log_raw$Accuracy, res_log_smote$Accuracy, res_log_smote_down$Accuracy,
    res_nb_raw$Accuracy, res_nb_smote$Accuracy, res_nb_smote_down$Accuracy
  ),
  
  Sensitivity = c(
    res_dt_raw$Sensitivity, res_dt_smote$Sensitivity, res_dt_smote_down$Sensitivity,
    res_rf_raw$Sensitivity, res_rf_smote$Sensitivity, res_rf_smote_down$Sensitivity,
    res_knn_raw$Sensitivity, res_knn_smote$Sensitivity, res_knn_smote_down$Sensitivity,
    res_svm_raw$Sensitivity, res_svm_smote$Sensitivity, res_svm_smote_down$Sensitivity,
    res_log_raw$Sensitivity, res_log_smote$Sensitivity, res_log_smote_down$Sensitivity,
    res_nb_raw$Sensitivity, res_nb_smote$Sensitivity, res_nb_smote_down$Sensitivity
  ),
  
  Specificity = c(
    res_dt_raw$Specificity, res_dt_smote$Specificity, res_dt_smote_down$Specificity,
    res_rf_raw$Specificity, res_rf_smote$Specificity, res_rf_smote_down$Specificity,
    res_knn_raw$Specificity, res_knn_smote$Specificity, res_knn_smote_down$Specificity,
    res_svm_raw$Specificity, res_svm_smote$Specificity, res_svm_smote_down$Specificity,
    res_log_raw$Specificity, res_log_smote$Specificity, res_log_smote_down$Specificity,
    res_nb_raw$Specificity, res_nb_smote$Specificity, res_nb_smote_down$Specificity
  )
)

tabela_final


# ==========================================================
# GRÁFICOS DE COMPARAÇÃO
# ==========================================================

# Accuracy
ggplot(tabela_final, aes(x = Algoritmo, y = Accuracy, fill = Dataset)) +
  geom_bar(stat = "identity", position = "dodge") +
  theme_minimal() +
  labs(
    title = "Comparação de Accuracy por Algoritmo",
    x = "Algoritmo",
    y = "Accuracy"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Sensitivity
ggplot(tabela_final, aes(x = Algoritmo, y = Sensitivity, fill = Dataset)) +
  geom_bar(stat = "identity", position = "dodge") +
  theme_minimal() +
  labs(
    title = "Comparação de Sensitivity",
    x = "Algoritmo",
    y = "Sensitivity"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Specificity
ggplot(tabela_final, aes(x = Algoritmo, y = Specificity, fill = Dataset)) +
  geom_bar(stat = "identity", position = "dodge") +
  theme_minimal() +
  labs(
    title = "Comparação de Specificity",
    x = "Algoritmo",
    y = "Specificity"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# ==========================================================
# SELEÇÃO DE VARIÁVEIS APENAS PARA RANDOM FOREST
# USANDO SMOTE + DOWN
# ==========================================================

# Seleção
vars_cfs <- cfs
top_n <- 10
vars_chi <- rownames(chi_sorted)[1:top_n]

# Criando datasets

train_sd_cfs <- train_smote_down[, c(vars_cfs, "Class")]
test_sd_cfs  <- test_smote_down[,  c(vars_cfs, "Class")]
train_sd_chi <- train_smote_down[, c(vars_chi, "Class")]
test_sd_chi  <- test_smote_down[,  c(vars_chi, "Class")]

# Treinamento

set.seed(123)
rf_sd_cfs <- train(
  Class ~ .,
  data = train_sd_cfs,
  method = "rf",
  trControl = ctrl_cv5,
  tuneLength = 3,
  ntree = 200
)


set.seed(123)
rf_sd_chi <- train(
  Class ~ .,
  data = train_sd_chi,
  method = "rf",
  trControl = ctrl_cv5,
  tuneLength = 3,
  ntree = 200
)

# Avaliação
res_rf_sd_cfs <- avaliar_modelo(rf_sd_cfs, test_sd_cfs, "Class")
res_rf_sd_chi <- avaliar_modelo(rf_sd_chi, test_sd_chi, "Class")

# Tabela final
tabela_rf_sd <- data.frame(
  Modelo = c("RF SMOTE+DOWN", "RF SMOTE+DOWN CFS", "RF SMOTE+DOWN CHI"),
  
  Accuracy = c(
    res_rf_smote_down$Accuracy,
    res_rf_sd_cfs$Accuracy,
    res_rf_sd_chi$Accuracy
  ),
  
  Sensitivity = c(
    res_rf_smote_down$Sensitivity,
    res_rf_sd_cfs$Sensitivity,
    res_rf_sd_chi$Sensitivity
  ),
  
  Specificity = c(
    res_rf_smote_down$Specificity,
    res_rf_sd_cfs$Specificity,
    res_rf_sd_chi$Specificity
  )
)

tabela_rf_sd
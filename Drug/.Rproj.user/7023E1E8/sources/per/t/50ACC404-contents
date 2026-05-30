# ==========================================================
# INSTALAR PACOTES (APENAS SE NÃO ESTIVEREM INSTALADOS)
# ==========================================================
if (!require(readxl)) install.packages("readxl")
if (!require(FactoMineR)) install.packages("FactoMineR")
if (!require(factoextra)) install.packages("factoextra")
if (!require(FSelector)) install.packages("FSelector")
if (!require(caret)) install.packages("caret")
if (!require(ggplot2)) install.packages("ggplot2")


# ==========================================================
# LEITURA DOS DADOS
# ==========================================================
dataset_uci <- read_excel("dataset-uci.xlsx")

colnames(dataset_uci) <- make.names(colnames(dataset_uci))

# Visualização (opcional)
# View(dataset_uci)

colnames(dataset_uci)

# Distribuição da variável alvo
table(dataset_uci[,1])

# ==========================================================
# PREPROCESSAMENTO
# ==========================================================

summary(dataset_uci)

# Transformando variável alvo em fator
dataset_uci$Gallstone.Status <- as.factor(dataset_uci$Gallstone.Status)

# ==========================================================
# PCA
# ==========================================================

set.seed(123)

# IMPORTANTE: remover coluna alvo corretamente
dados_numericos <- dataset_uci[, -1]

# PCA com número máximo de componentes
dataset_uci.pca <- PCA(
  dados_numericos,
  scale.unit = TRUE,   # já padroniza (não precisa usar scale())
  ncp = ncol(dados_numericos), 
  graph = FALSE
)

# Resumo
summary(dataset_uci.pca)

# ==========================================================
# VISUALIZAÇÃO DOS INDIVÍDUOS
# ==========================================================
fviz_pca_ind(
  dataset_uci.pca,
  geom.ind = "point",
  col.ind = dataset_uci$Gallstone.Status,
  palette = c("#00AFBB","#E7B800"),
  alpha.ind = 0.4,
  pointsize = 1.5,
  addEllipses = TRUE,
  legend.title = "Groups",
  title = "PCA - RAW DATA"
)

# ==========================================================
# VARIÁVEIS MAIS IMPORTANTES
# ==========================================================

# Dimensão 1
fviz_contrib(
  dataset_uci.pca,
  choice = "var",
  axes = 1,
  top = 10
)

# Dimensão 2
fviz_contrib(
  dataset_uci.pca,
  choice = "var",
  axes = 2,
  top = 10
)

# ==========================================================
# SCREE PLOT
# ==========================================================
fviz_eig(
  dataset_uci.pca,
  addlabels = TRUE,
  ylim = c(0, 40),
  title = "Variância explicada - RAW"
)

# ==========================================================
# DADOS TRANSFORMADOS (PCA)
# ==========================================================

dados_pca <- as.data.frame(dataset_uci.pca$ind$coord)

summary(dados_pca)

ncol(dados_pca)

# ==========================================================
# TRANSFORMAÇÃO DE VARIÁVEIS CATEGÓRICAS
# ==========================================================
dataset_uci$Gender <- as.factor(dataset_uci$Gender)
dataset_uci$Coronary.Artery.Disease..CAD. <- as.factor(dataset_uci$Coronary.Artery.Disease..CAD.)
dataset_uci$Hypothyroidism <- as.factor(dataset_uci$Hypothyroidism)
dataset_uci$Hyperlipidemia <- as.factor(dataset_uci$Hyperlipidemia)
dataset_uci$Diabetes.Mellitus..DM. <- as.factor(dataset_uci$Diabetes.Mellitus..DM.)
dataset_uci$Comorbidity <- as.factor(dataset_uci$Comorbidity)
dataset_uci$Hepatic.Fat.Accumulation..HFA. <- as.factor(dataset_uci$Hepatic.Fat.Accumulation..HFA.)

# ==========================================================
# Seleção de variaveis
# ==========================================================

# PCA 10 dim
dataset_pca_10 <- dados_pca[, 1:10]
dataset_pca_10$classe <- dataset_uci$Gallstone.Status
summary(dataset_pca_10)

# PCA 15 dim
dataset_pca_15 <- dados_pca[, 1:15]
dataset_pca_15$classe <- dataset_uci$Gallstone.Status
summary(dataset_pca_15)

# PCA 20 dim 
dataset_pca_20 <- dados_pca[, 1:20]
dataset_pca_20$classe <- dataset_uci$Gallstone.Status
summary(dataset_pca_20)

# CFS
dataset_cfs <- dataset_uci
colnames(dataset_cfs)[1] <- "Classe"
set.seed(123)
resultado_cfs <- cfs(Classe ~ ., data = dataset_cfs)
features_selecionadas <- resultado_cfs
dataset_cfs <- dataset_cfs[, c(features_selecionadas, "Classe")]
summary(dataset_cfs)

# Chi-Squared
set.seed(123)

dataset_chi_base <- dataset_uci
colnames(dataset_chi_base)[1] <- "Classe"

chi <- chi.squared(Classe ~ ., dataset_chi_base)
chi <- as.data.frame(chi)
chi_sorted <- chi[order(-chi$attr_importance), , drop = FALSE]

top5  <- rownames(head(chi_sorted, 5))
top10 <- rownames(head(chi_sorted, 10))
top15 <- rownames(head(chi_sorted, 15))

dataset_chi_5  <- dataset_chi_base[, c(top5, "Classe")]
dataset_chi_10 <- dataset_chi_base[, c(top10, "Classe")]
dataset_chi_15 <- dataset_chi_base[, c(top15, "Classe")]


# ==========================================================
# DIVISÃO TREINO / TESTE (80/20)
# ==========================================================

set.seed(123)

# ---------------------------
# DATASET ORIGINAL
# ---------------------------
train_index_raw <- createDataPartition(
  dataset_uci$Gallstone.Status,
  p = 0.8,
  list = FALSE
)

train_raw <- dataset_uci[train_index_raw, ]
test_raw  <- dataset_uci[-train_index_raw, ]

# ---------------------------
# PCA 10
# ---------------------------
train_pca_10 <- dataset_pca_10[train_index_raw, ]
test_pca_10  <- dataset_pca_10[-train_index_raw, ]

# ---------------------------
# PCA 15
# ---------------------------
train_pca_15 <- dataset_pca_15[train_index_raw, ]
test_pca_15  <- dataset_pca_15[-train_index_raw, ]

# ---------------------------
# PCA 20
# ---------------------------
train_pca_20 <- dataset_pca_20[train_index_raw, ]
test_pca_20  <- dataset_pca_20[-train_index_raw, ]

# ---------------------------
# CFS
# ---------------------------
train_cfs <- dataset_cfs[train_index_raw, ]
test_cfs  <- dataset_cfs[-train_index_raw, ]

# ---------------------------
# CHI-SQUARED TOP 5
# ---------------------------
train_chi_5 <- dataset_chi_5[train_index_raw, ]
test_chi_5  <- dataset_chi_5[-train_index_raw, ]

# ---------------------------
# CHI-SQUARED TOP 10
# ---------------------------
train_chi_10 <- dataset_chi_10[train_index_raw, ]
test_chi_10  <- dataset_chi_10[-train_index_raw, ]

# ---------------------------
# CHI-SQUARED TOP 15
# ---------------------------
train_chi_15 <- dataset_chi_15[train_index_raw, ]
test_chi_15  <- dataset_chi_15[-train_index_raw, ]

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
# CONTROLE DO CARET
# ==========================================================

ctrl_cv5 <- trainControl(
  method = "cv",
  number = 5,
)

# ==========================================================
# TREINAMENTO DOS MODELOS
# ==========================================================

# ---------------------------
# Decision Tree
# ---------------------------

colnames(dataset_uci)
#RAW
set.seed(123)
model_dt_raw <- train(
  Gallstone.Status ~ .,
  data = train_raw,
  method = "rpart",
  trControl = ctrl_cv5
)

# PCA 10
set.seed(123)
model_dt_pca10 <- train(
  classe ~ .,
  data = train_pca_10,
  method = "rpart",
  trControl = ctrl_cv5
)

# PCA 15
set.seed(123)
model_dt_pca15 <- train(
  classe ~ .,
  data = train_pca_15,
  method = "rpart",
  trControl = ctrl_cv5
)

# PCA 20
set.seed(123)
model_dt_pca20 <- train(
  classe ~ .,
  data = train_pca_20,
  method = "rpart",
  trControl = ctrl_cv5
)

# CFS
set.seed(123)
model_dt_cfs <- train(
  Classe ~ .,
  data = train_cfs,
  method = "rpart",
  trControl = ctrl_cv5
)

# CHI 5
set.seed(123)
model_dt_chi5 <- train(Classe ~ ., data = train_chi_5, method = "rpart", trControl = ctrl_cv5)

# CHI 10
set.seed(123)
model_dt_chi10 <- train(Classe ~ ., data = train_chi_10, method = "rpart", trControl = ctrl_cv5)

# CHI 15
set.seed(123)
model_dt_chi15 <- train(Classe ~ ., data = train_chi_15, method = "rpart", trControl = ctrl_cv5)

# AVALIAÇÃO DOS MODELOS
res_dt_raw   <- avaliar_modelo(model_dt_raw, test_raw, "Gallstone.Status")
res_dt_pca10 <- avaliar_modelo(model_dt_pca10, test_pca_10, "classe")
res_dt_pca15 <- avaliar_modelo(model_dt_pca15, test_pca_15, "classe")
res_dt_pca20 <- avaliar_modelo(model_dt_pca20, test_pca_20, "classe")
res_dt_cfs   <- avaliar_modelo(model_dt_cfs, test_cfs, "Classe")
res_dt_chi5  <- avaliar_modelo(model_dt_chi5, test_chi_5, "Classe")
res_dt_chi10 <- avaliar_modelo(model_dt_chi10, test_chi_10, "Classe")
res_dt_chi15 <- avaliar_modelo(model_dt_chi15, test_chi_15, "Classe")


# ---------------------------
# Random Forest
# ---------------------------

# RAW
set.seed(123)
model_rf_raw <- train(
  Gallstone.Status ~ .,
  data = train_raw,
  method = "rf",
  trControl = ctrl_cv5
)

# PCA 10
set.seed(123)
model_rf_pca10 <- train(
  classe ~ .,
  data = train_pca_10,
  method = "rf",
  trControl = ctrl_cv5
)

# PCA 15
set.seed(123)
model_rf_pca15 <- train(
  classe ~ .,
  data = train_pca_15,
  method = "rf",
  trControl = ctrl_cv5
)

# PCA 20
set.seed(123)
model_rf_pca20 <- train(
  classe ~ .,
  data = train_pca_20,
  method = "rf",
  trControl = ctrl_cv5
)

# CFS
set.seed(123)
model_rf_cfs <- train(
  Classe ~ .,
  data = train_cfs,
  method = "rf",
  trControl = ctrl_cv5
)

# CHI
set.seed(123)
model_rf_chi5  <- train(Classe ~ ., data = train_chi_5, method = "rf", trControl = ctrl_cv5)
set.seed(123)
model_rf_chi10 <- train(Classe ~ ., data = train_chi_10, method = "rf", trControl = ctrl_cv5)
set.seed(123)
model_rf_chi15 <- train(Classe ~ ., data = train_chi_15, method = "rf", trControl = ctrl_cv5)
set.seed(123)


# AVALIAÇÃO DOS MODELOS
res_rf_raw   <- avaliar_modelo(model_rf_raw, test_raw, "Gallstone.Status")
res_rf_pca10 <- avaliar_modelo(model_rf_pca10, test_pca_10, "classe")
res_rf_pca15 <- avaliar_modelo(model_rf_pca15, test_pca_15, "classe")
res_rf_pca20 <- avaliar_modelo(model_rf_pca20, test_pca_20, "classe")
res_rf_cfs   <- avaliar_modelo(model_rf_cfs, test_cfs, "Classe")
res_rf_chi5  <- avaliar_modelo(model_rf_chi5, test_chi_5, "Classe")
res_rf_chi10 <- avaliar_modelo(model_rf_chi10, test_chi_10, "Classe")
res_rf_chi15 <- avaliar_modelo(model_rf_chi15, test_chi_15, "Classe")

# ---------------------------
# SVM
# ---------------------------

# RAW
set.seed(123)
model_svm_raw <- train(
  Gallstone.Status ~ .,
  data = train_raw,
  method = "svmRadial",
  trControl = ctrl_cv5
)

# PCA 10
set.seed(123)
model_svm_pca10 <- train(
  classe ~ .,
  data = train_pca_10,
  method = "svmRadial",
  trControl = ctrl_cv5
)

# PCA 15
set.seed(123)
model_svm_pca15 <- train(
  classe ~ .,
  data = train_pca_15,
  method = "svmRadial",
  trControl = ctrl_cv5
)

# PCA 20
set.seed(123)
model_svm_pca20 <- train(
  classe ~ .,
  data = train_pca_20,
  method = "svmRadial",
  trControl = ctrl_cv5
)

# CFS
set.seed(123)
model_svm_cfs <- train(
  Classe ~ .,
  data = train_cfs,
  method = "svmRadial",
  trControl = ctrl_cv5
)
set.seed(123)
model_svm_chi5  <- train(Classe ~ ., data = train_chi_5, method = "svmRadial", trControl = ctrl_cv5)
set.seed(123)
model_svm_chi10 <- train(Classe ~ ., data = train_chi_10, method = "svmRadial", trControl = ctrl_cv5)
set.seed(123)
model_svm_chi15 <- train(Classe ~ ., data = train_chi_15, method = "svmRadial", trControl = ctrl_cv5)


# AVALIAÇÃO DOS MODELOS
res_svm_raw   <- avaliar_modelo(model_svm_raw, test_raw, "Gallstone.Status")
res_svm_pca10 <- avaliar_modelo(model_svm_pca10, test_pca_10, "classe")
res_svm_pca15 <- avaliar_modelo(model_svm_pca15, test_pca_15, "classe")
res_svm_pca20 <- avaliar_modelo(model_svm_pca20, test_pca_20, "classe")
res_svm_cfs   <- avaliar_modelo(model_svm_cfs, test_cfs, "Classe")
res_svm_chi5  <- avaliar_modelo(model_svm_chi5, test_chi_5, "Classe")
res_svm_chi10 <- avaliar_modelo(model_svm_chi10, test_chi_10, "Classe")
res_svm_chi15 <- avaliar_modelo(model_svm_chi15, test_chi_15, "Classe")

# ---------------------------
# KNN
# ---------------------------

# RAW
set.seed(123)
model_knn_raw <- train(
  Gallstone.Status ~ .,
  data = train_raw,
  method = "knn",
  trControl = ctrl_cv5,
  preProcess = c("center", "scale")
)

# PCA 10
set.seed(123)
model_knn_pca10 <- train(
  classe ~ .,
  data = train_pca_10,
  method = "knn",
  trControl = ctrl_cv5,
  preProcess = c("center", "scale")
)

# PCA 15
set.seed(123)
model_knn_pca15 <- train(
  classe ~ .,
  data = train_pca_15,
  method = "knn",
  trControl = ctrl_cv5,
  preProcess = c("center", "scale")
)

# PCA 20
set.seed(123)
model_knn_pca20 <- train(
  classe ~ .,
  data = train_pca_20,
  method = "knn",
  trControl = ctrl_cv5,
  preProcess = c("center", "scale")
)

# CFS
set.seed(123)
model_knn_cfs <- train(
  Classe ~ .,
  data = train_cfs,
  method = "knn",
  trControl = ctrl_cv5,
  preProcess = c("center", "scale")
)

# CHI
set.seed(123)
model_knn_chi5 <- train(Classe ~ ., data = train_chi_5, method = "knn", trControl = ctrl_cv5, preProcess = c("center","scale"))
set.seed(123)
model_knn_chi10 <- train(Classe ~ ., data = train_chi_10, method = "knn", trControl = ctrl_cv5, preProcess = c("center","scale"))
set.seed(123)
model_knn_chi15 <- train(Classe ~ ., data = train_chi_15, method = "knn", trControl = ctrl_cv5, preProcess = c("center","scale"))


# AVALIAÇÃO DOS MODELOS
res_knn_raw   <- avaliar_modelo(model_knn_raw, test_raw, "Gallstone.Status")
res_knn_pca10 <- avaliar_modelo(model_knn_pca10, test_pca_10, "classe")
res_knn_pca15 <- avaliar_modelo(model_knn_pca15, test_pca_15, "classe")
res_knn_pca20 <- avaliar_modelo(model_knn_pca20, test_pca_20, "classe")
res_knn_cfs   <- avaliar_modelo(model_knn_cfs, test_cfs, "Classe")
res_knn_chi5  <- avaliar_modelo(model_knn_chi5, test_chi_5, "Classe")
res_knn_chi10 <- avaliar_modelo(model_knn_chi10, test_chi_10, "Classe")
res_knn_chi15 <- avaliar_modelo(model_knn_chi15, test_chi_15, "Classe")

# ---------------------------
# Regressão Logística
# ---------------------------

# RAW
set.seed(123)
model_glm_raw <- train(
  Gallstone.Status ~ .,
  data = train_raw,
  method = "glm",
  family = "binomial",
  trControl = ctrl_cv5
)

# PCA 10
set.seed(123)
model_glm_pca10 <- train(
  classe ~ .,
  data = train_pca_10,
  method = "glm",
  family = "binomial",
  trControl = ctrl_cv5
)

# PCA 15
set.seed(123)
model_glm_pca15 <- train(
  classe ~ .,
  data = train_pca_15,
  method = "glm",
  family = "binomial",
  trControl = ctrl_cv5
)

# PCA 20
set.seed(123)
model_glm_pca20 <- train(
  classe ~ .,
  data = train_pca_20,
  method = "glm",
  family = "binomial",
  trControl = ctrl_cv5
)

# CFS
set.seed(123)
model_glm_cfs <- train(
  Classe ~ .,
  data = train_cfs,
  method = "glm",
  family = "binomial",
  trControl = ctrl_cv5
)

# CHI
set.seed(123)
model_glm_chi5 <- train(Classe ~ ., data = train_chi_5, method = "glm", family="binomial", trControl = ctrl_cv5)
set.seed(123)
model_glm_chi10 <- train(Classe ~ ., data = train_chi_10, method = "glm", family="binomial", trControl = ctrl_cv5)
set.seed(123)
model_glm_chi15 <- train(Classe ~ ., data = train_chi_15, method = "glm", family="binomial", trControl = ctrl_cv5)


# AVALIAÇÃO DOS MODELOS
res_glm_raw   <- avaliar_modelo(model_glm_raw, test_raw, "Gallstone.Status")
res_glm_pca10 <- avaliar_modelo(model_glm_pca10, test_pca_10, "classe")
res_glm_pca15 <- avaliar_modelo(model_glm_pca15, test_pca_15, "classe")
res_glm_pca20 <- avaliar_modelo(model_glm_pca20, test_pca_20, "classe")
res_glm_cfs   <- avaliar_modelo(model_glm_cfs, test_cfs, "Classe")
res_glm_chi5  <- avaliar_modelo(model_glm_chi5, test_chi_5, "Classe")
res_glm_chi10 <- avaliar_modelo(model_glm_chi10, test_chi_10, "Classe")
res_glm_chi15 <- avaliar_modelo(model_glm_chi15, test_chi_15, "Classe")

# ---------------------------
# Naive Bayes
# ---------------------------

# RAW
set.seed(123)
model_nb_raw <- train(
  Gallstone.Status ~ .,
  data = train_raw,
  method = "nb",
  trControl = ctrl_cv5
)

# PCA 10
set.seed(123)
model_nb_pca10 <- train(
  classe ~ .,
  data = train_pca_10,
  method = "nb",
  trControl = ctrl_cv5
)

# PCA 15
set.seed(123)
model_nb_pca15 <- train(
  classe ~ .,
  data = train_pca_15,
  method = "nb",
  trControl = ctrl_cv5
)

# PCA 20
set.seed(123)
model_nb_pca20 <- train(
  classe ~ .,
  data = train_pca_20,
  method = "nb",
  trControl = ctrl_cv5
)

# CFS
set.seed(123)
model_nb_cfs <- train(
  Classe ~ .,
  data = train_cfs,
  method = "nb",
  trControl = ctrl_cv5
)
set.seed(123)
model_nb_chi5 <- train(Classe ~ ., data = train_chi_5, method = "nb", trControl = ctrl_cv5)
set.seed(123)
model_nb_chi10 <- train(Classe ~ ., data = train_chi_10, method = "nb", trControl = ctrl_cv5)
set.seed(123)
model_nb_chi15 <- train(Classe ~ ., data = train_chi_15, method = "nb", trControl = ctrl_cv5)


# AVALIAÇÃO DOS MODELOS
res_nb_raw   <- avaliar_modelo(model_nb_raw, test_raw, "Gallstone.Status")
res_nb_pca10 <- avaliar_modelo(model_nb_pca10, test_pca_10, "classe")
res_nb_pca15 <- avaliar_modelo(model_nb_pca15, test_pca_15, "classe")
res_nb_pca20 <- avaliar_modelo(model_nb_pca20, test_pca_20, "classe")
res_nb_cfs   <- avaliar_modelo(model_nb_cfs, test_cfs, "Classe")
res_nb_chi5  <- avaliar_modelo(model_nb_chi5, test_chi_5, "Classe")
res_nb_chi10 <- avaliar_modelo(model_nb_chi10, test_chi_10, "Classe")
res_nb_chi15 <- avaliar_modelo(model_nb_chi15, test_chi_15, "Classe")


# Função para converter lista em data.frame corretamente
to_df <- function(res){
  data.frame(
    Accuracy = res$Accuracy,
    Sensitivity = res$Sensitivity,
    Specificity = res$Specificity
  )
}

tabela_geral <- rbind(
  data.frame(Algoritmo="Decision Tree", Dataset=c("RAW","PCA10","PCA15","PCA20","CFS","CHI5","CHI10","CHI15"),
             rbind(
               to_df(res_dt_raw), to_df(res_dt_pca10), to_df(res_dt_pca15), to_df(res_dt_pca20),
               to_df(res_dt_cfs), to_df(res_dt_chi5), to_df(res_dt_chi10), to_df(res_dt_chi15)
             )),
  
  data.frame(Algoritmo="Random Forest", Dataset=c("RAW","PCA10","PCA15","PCA20","CFS","CHI5","CHI10","CHI15"),
             rbind(
               to_df(res_rf_raw), to_df(res_rf_pca10), to_df(res_rf_pca15), to_df(res_rf_pca20),
               to_df(res_rf_cfs), to_df(res_rf_chi5), to_df(res_rf_chi10), to_df(res_rf_chi15)
             )),
  
  data.frame(Algoritmo="SVM", Dataset=c("RAW","PCA10","PCA15","PCA20","CFS","CHI5","CHI10","CHI15"),
             rbind(
               to_df(res_svm_raw), to_df(res_svm_pca10), to_df(res_svm_pca15), to_df(res_svm_pca20),
               to_df(res_svm_cfs), to_df(res_svm_chi5), to_df(res_svm_chi10), to_df(res_svm_chi15)
             )),
  
  data.frame(Algoritmo="KNN", Dataset=c("RAW","PCA10","PCA15","PCA20","CFS","CHI5","CHI10","CHI15"),
             rbind(
               to_df(res_knn_raw), to_df(res_knn_pca10), to_df(res_knn_pca15), to_df(res_knn_pca20),
               to_df(res_knn_cfs), to_df(res_knn_chi5), to_df(res_knn_chi10), to_df(res_knn_chi15)
             )),
  
  data.frame(Algoritmo="Logistic Regression", Dataset=c("RAW","PCA10","PCA15","PCA20","CFS","CHI5","CHI10","CHI15"),
             rbind(
               to_df(res_glm_raw), to_df(res_glm_pca10), to_df(res_glm_pca15), to_df(res_glm_pca20),
               to_df(res_glm_cfs), to_df(res_glm_chi5), to_df(res_glm_chi10), to_df(res_glm_chi15)
             )),
  
  data.frame(Algoritmo="Naive Bayes", Dataset=c("RAW","PCA10","PCA15","PCA20","CFS","CHI5","CHI10","CHI15"),
             rbind(
               to_df(res_nb_raw), to_df(res_nb_pca10), to_df(res_nb_pca15), to_df(res_nb_pca20),
               to_df(res_nb_cfs), to_df(res_nb_chi5), to_df(res_nb_chi10), to_df(res_nb_chi15)
             ))
)

tabela_geral

# ==========================================================
# GRÁFICOS DE DESEMPENHO
# ==========================================================
# ---------------------------
# ACCURACY
# ---------------------------
ggplot(tabela_geral, aes(x=Dataset, y=Accuracy, fill=Algoritmo)) +
  geom_bar(stat="identity", position="dodge") +
  theme_minimal() +
  ggtitle("Accuracy por Modelo e Dataset")

# ---------------------------
# SENSITIVITY
# ---------------------------
ggplot(tabela_geral, aes(x=Dataset, y=Sensitivity, fill=Algoritmo)) +
  geom_bar(stat="identity", position="dodge") +
  theme_minimal() +
  ggtitle("Sensitivity por Modelo e Dataset")

# ---------------------------
# SPECIFICITY
# ---------------------------
ggplot(tabela_geral, aes(x=Dataset, y=Specificity, fill=Algoritmo)) +
  geom_bar(stat="identity", position="dodge") +
  theme_minimal() +
  ggtitle("Specificity por Modelo e Dataset")


# ==========================================================
# RANKING DOS MODELOS
# ==========================================================

# Criando score médio
tabela_geral$Score <- rowMeans(tabela_geral[, c("Accuracy", "Sensitivity", "Specificity")])

# Criando identificador único 
tabela_geral$Modelo <- paste(tabela_geral$Algoritmo, tabela_geral$Dataset, sep=" - ")

# Ordenando
ranking_modelos <- tabela_geral[order(-tabela_geral$Score), ]
ranking_modelos
ranking_modelos$Modelo <- factor(
  ranking_modelos$Modelo,
  levels = ranking_modelos$Modelo
)

# Gráfico
ggplot(ranking_modelos, aes(x = Modelo, y = Score, fill = Algoritmo)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  ggtitle("Ranking Geral dos Modelos") +
  xlab("Modelo") +
  ylab("Score Médio") +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 8)
  )

# ==========================================================
# RANKING DE VARIÁVEIS CHI-SQUARED
# ==========================================================

ranking_variaveis <- chi_sorted

# Top 15 variáveis
top_vars <- head(ranking_variaveis, 15)

top_vars$Variavel <- rownames(top_vars)

ggplot(top_vars, aes(x = reorder(Variavel, attr_importance), 
                     y = attr_importance,
                     fill = attr_importance)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  scale_fill_gradient(low = "gold", high = "red") +
  ggtitle("Top 15 Variáveis (Chi-Squared)") +
  xlab("Variáveis") +
  ylab("Importância") +
  theme_minimal() +
  labs(fill = "Importância") +
  theme(
    axis.text.y = element_text(size = 10),
    plot.title = element_text(hjust = 0.5)
  )

# ==========================================================
# GRÁFICO DAS DIMENSÕES DO PCA 
# ==========================================================

eig <- as.data.frame(dataset_uci.pca$eig)
colnames(eig) <- c("Eigenvalue", "Variance", "Cumulative")
eig$Dim <- paste0("Dim", 1:nrow(eig))
eig$Dim <- factor(eig$Dim, levels = eig$Dim)
eig_top <- head(eig, 20)

# Gráfico
ggplot(eig_top, aes(x = Dim)) +
  geom_bar(aes(y = Variance, fill = Variance), stat = "identity") +
  geom_text(aes(y = Variance, label = round(Variance,1)), vjust = -0.5, size = 3) +
  geom_line(aes(y = Cumulative, group = 1), linewidth = 1) +
  geom_point(aes(y = Cumulative), size = 2) +
  scale_fill_gradient(low = "gold", high = "red") +
  ylim(0, 40) +
  ggtitle("Variância Explicada - PCA") +
  xlab("Dimensões") +
  ylab("Variância (%)") +
  labs(fill = "Variância") +
  theme_minimal()
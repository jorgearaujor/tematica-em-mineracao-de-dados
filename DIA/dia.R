# ==========================================================
# BIBLIOTECAS
# ==========================================================
pacotes <- c("readr","dplyr","caret","ggplot2","factoextra","FSelector","smotefamily","tidyr")

# instala só se não tiver
for(p in pacotes){
  if(!require(p, character.only = TRUE)){
    install.packages(p)
    library(p, character.only = TRUE)
  }
}

# ==========================================================
# CARREGAR DADOS
# ==========================================================
test  <- read_csv("DIA_testset_RDKit_descriptors.csv")
train <- read_csv("DIA_trainingset_RDKit_descriptors.csv")
# ==========================================================
# PRÉ-PROCESSAMENTO
# ==========================================================

train$Label <- as.factor(make.names(train$Label))
test$Label  <- as.factor(make.names(test$Label))

# Remover SMILES
train <- train %>% select(-any_of(c("SMILES","smiles","Smile","smile")))
test  <- test  %>% select(-any_of(c("SMILES","smiles","Smile","smile")))

# Remover baixa variância
preditores_train <- train %>% select(-Label)
nzv <- nearZeroVar(preditores_train)

if(length(nzv) > 0){
  train <- train[, -nzv]
  test  <- test[, -nzv]
}

# ==========================================================
# SMOTE
# ==========================================================
X <- train %>%
  select(-Label) %>%
  mutate(across(everything(), as.numeric))

# Salvar os níveis originais ("X0", "X1", etc.)
niveis_originais <- levels(train$Label)

# Converter temporariamente para numérico para o SMOTE (1 e 2)
y <- as.numeric(train$Label)

smote_result <- SMOTE(X, y, K = 5, dup_size = 2)

train_bal <- smote_result$data
colnames(train_bal)[ncol(train_bal)] <- "Label"

# Mapear o 1 e 2 de volta para os níveis originais EXATOS do teste
train_bal$Label <- factor(train_bal$Label, levels = c(1, 2), labels = niveis_originais)

# ==========================================================
# FILTRO BASE E LIMPEZA PÓS-SMOTE
# ==========================================================

# 1. Identificar colunas numéricas com desvio padrão zero 
colunas_zero_var <- train_bal %>%
  select(where(is.numeric)) %>%
  select(where(~ sd(.) == 0)) %>%
  colnames()

# 2. Remover essas colunas permanentemente do train_bal
if(length(colunas_zero_var) > 0){
  train_bal <- train_bal %>% select(-all_of(colunas_zero_var))
}

# 3. Calcular a matriz de correlação de forma segura
dados_num <- train_bal %>% select(where(is.numeric))
cor_matrix <- cor(dados_num)

# 4. Encontrar e remover as variáveis altamente correlacionadas
high_corr_idx <- findCorrelation(cor_matrix, cutoff = 0.9)

if(length(high_corr_idx) > 0) {
  colunas_remover <- colnames(cor_matrix)[high_corr_idx]
  dados <- train_bal %>% select(-all_of(colunas_remover))
} else {
  dados <- train_bal
}

# ==========================================================
# CHI-SQUARED (TOP 5 / 10 / 15 / 30)
# ==========================================================
chi <- chi.squared(Label ~ ., dados)
chi <- as.data.frame(chi)
chi_sorted <- chi[order(-chi$attr_importance), , drop = FALSE]

top5  <- rownames(head(chi_sorted, 5))
top10 <- rownames(head(chi_sorted, 10))
top15 <- rownames(head(chi_sorted, 15))
top30 <- rownames(head(chi_sorted, 30))

dataset_chi_5  <- dados[, c(top5, "Label")]
dataset_chi_10 <- dados[, c(top10, "Label")]
dataset_chi_15 <- dados[, c(top15, "Label")]
dataset_chi_30 <- dados[, c(top30, "Label")]    

# ==========================================================
# CFS
# ==========================================================
set.seed(123)

cfs_features <- cfs(Label ~ ., dados)

dataset_cfs <- dados[, c(cfs_features, "Label")]

# ==========================================================
# RANDOM FOREST IMPORTANCE
# ==========================================================
set.seed(123)

rf_imp <- random.forest.importance(Label ~ ., data = dados)
rf_sorted <- rf_imp[order(-rf_imp$attr_importance), , drop = FALSE]

rf_top10 <- rownames(rf_sorted)[1:10]
rf_top20 <- rownames(rf_sorted)[1:20]
rf_top30 <- rownames(rf_sorted)[1:30]

dataset_rf_10 <- dados[, c(rf_top10, "Label")]
dataset_rf_20 <- dados[, c(rf_top20, "Label")]
dataset_rf_30 <- dados[, c(rf_top30, "Label")]

# ==========================================================
# PCA 
# ==========================================================

preproc <- preProcess(dados, method = c("center", "scale"))
dados_norm <- predict(preproc, dados)

pca <- prcomp(select(dados_norm, -Label), scale. = TRUE)

var_exp <- pca$sdev^2 / sum(pca$sdev^2)

test_norm <- predict(preproc, test)

test_pca <- predict(pca, select(test_norm, -Label))
test_pca <- as.data.frame(test_pca)

test_pca$Label <- test_norm$Label

plot(cumsum(var_exp), type="b", main="Variância acumulada")
abline(h=0.9, col="red")

dados_pca <- as.data.frame(pca$x)

dados_pca

# múltiplos datasets PCA
dataset_pca_10 <- dados_pca[,1:10]
dataset_pca_10$Label <- dados_norm$Label

dataset_pca_20 <- dados_pca[,1:20]
dataset_pca_20$Label <- dados_norm$Label

dataset_pca_30 <- dados_pca[,1:30]
dataset_pca_30$Label <- dados_norm$Label

# ==========================================================
# 📊 VISUAL PCA
# ==========================================================
fviz_pca_ind(
  pca,
  geom.ind = "point",
  col.ind = dados_norm$Label,
  palette = "jco",
  addEllipses = TRUE
)

summary(dataset_cfs)
summary(dataset_chi_5)
summary(dataset_chi_10)
summary(dataset_chi_15)
summary(dataset_chi_30)
summary(dataset_rf_10)
summary(dataset_rf_20)
summary(dataset_rf_30)
summary(dataset_pca_10)
summary(dataset_pca_20)
summary(dataset_pca_30)
# ==========================================================
# FUNÇÃO DE AVALIAÇÃO
# ==========================================================
avaliar_modelo <- function(dataset, nome_dataset){
  
  X_train <- dataset %>% select(-Label)
  y_train <- dataset$Label
  
  # Escolher teste correto
  if(grepl("PCA", nome_dataset)){
    X_test <- test_pca[, colnames(X_train), drop = FALSE]
    y_test <- test_pca$Label
  } else {
    common_cols <- intersect(colnames(X_train), colnames(test))
    X_test <- test[, common_cols, drop = FALSE]
    y_test <- test$Label
  }
  
  ctrl <- trainControl(method = "cv", number = 10)
  resultados <- data.frame()
  
  classe_positiva <- levels(y_test)[2] 
  
  # ================= FUNÇÃO AUXILIAR =================
  rodar_modelo <- function(metodo, nome_modelo){
    
    # ---> Feedback visual de INÍCIO do treino <---
    cat(sprintf("\n[PROCESSANDO] Algoritmo: %-15s | Dataset: %s ...", nome_modelo, nome_dataset))
    
    tryCatch({
      set.seed(123)
      model <- train(
        x = X_train, 
        y = y_train,
        method = metodo,
        trControl = ctrl,
        preProcess = c("center", "scale")
      )
      
      pred <- predict(model, X_test)
      pred <- factor(pred, levels = levels(y_test))
      
      cm <- confusionMatrix(pred, y_test, positive = classe_positiva)
      
      # ---> Feedback visual de CONCLUSÃO do treino <---
      cat(sprintf(" OK! (Acurácia: %.2f%%)", as.numeric(cm$overall["Accuracy"]) * 100))
      
      return(data.frame(
        Dataset = nome_dataset,
        Modelo = nome_modelo,
        Acuracia = as.numeric(cm$overall["Accuracy"]),
        Sensibilidade = as.numeric(cm$byClass["Sensitivity"]),
        Especificidade = as.numeric(cm$byClass["Specificity"])
      ))
      
    }, error = function(e){
      # Feedback em caso de erro
      cat(sprintf(" ERRO!\n   -> Detalhe: %s\n", e$message))
      return(NULL)
    })
  }
  
  # ================= EXECUTAR =================
  resultados <- rbind(resultados,
                      rodar_modelo("rf", "Random Forest"),
                      rodar_modelo("svmRadial", "SVM"),
                      rodar_modelo("knn", "KNN"))
  
  return(resultados)
}
# ==========================================================
# EXECUTAR TODOS
# ==========================================================

avaliar_modelo(train, "original")

avaliar_modelo(dataset_chi_5,  "CHI-5")
avaliar_modelo(dataset_chi_10, "CHI-10")
avaliar_modelo(dataset_chi_15, "CHI-15")
avaliar_modelo(dataset_chi_30, "CHI-30")

avaliar_modelo(dataset_cfs, "CFS")

avaliar_modelo(dataset_rf_10, "RF-10")
avaliar_modelo(dataset_rf_20, "RF-20")
avaliar_modelo(dataset_rf_30, "RF-30")

avaliar_modelo(dataset_pca_10, "PCA-10")
avaliar_modelo(dataset_pca_20, "PCA-20")
avaliar_modelo(dataset_pca_30, "PCA-30")

tabela_resultados <- rbind(
  avaliar_modelo(train, "original"),
  
  avaliar_modelo(dataset_chi_5,  "CHI-5"),
  avaliar_modelo(dataset_chi_10, "CHI-10"),
  avaliar_modelo(dataset_chi_15, "CHI-15"),
  avaliar_modelo(dataset_chi_30, "CHI-30"),
  
  avaliar_modelo(dataset_cfs, "CFS"),
  
  avaliar_modelo(dataset_rf_10, "RF-10"),
  avaliar_modelo(dataset_rf_20, "RF-20"),
  avaliar_modelo(dataset_rf_30, "RF-30"),
  
  avaliar_modelo(dataset_pca_10, "PCA-10"),
  avaliar_modelo(dataset_pca_20, "PCA-20"),
  avaliar_modelo(dataset_pca_30, "PCA-30")
)

# Visualizar
print(tabela_resultados)
View(tabela_resultados)

# ==========================================================
# Graficos
# ==========================================================

# Converter para formato longo (melhor para ggplot)
resultados_long <- tabela_resultados %>%
  pivot_longer(
    cols = c(Acuracia, Sensibilidade, Especificidade),
    names_to = "Metrica",
    values_to = "Valor"
  )

ggplot(resultados_long, aes(x = Dataset, y = Valor, fill = Metrica)) +
  geom_bar(stat = "identity", position = "dodge") +
  facet_wrap(~Modelo) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(
    title = "Comparação de Datasets por Métrica",
    y = "Valor",
    x = "Dataset"
  )

ranking <- tabela_resultados %>%
  mutate(Media = (Acuracia + Sensibilidade + Especificidade)/3) %>%
  arrange(desc(Media))

ggplot(ranking, aes(x = reorder(Dataset, Media), y = Media, fill = Modelo)) +
  geom_bar(stat = "identity", position = "dodge") +
  coord_flip() +
  theme_minimal() +
  labs(
    title = "Ranking Geral dos Datasets por Modelo",
    x = "Dataset",
    y = "Média das Métricas",
    fill = "Modelo"
  )

ggplot(tabela_resultados, aes(x = Dataset, y = Acuracia, fill = Modelo)) +
  geom_bar(stat = "identity", position = "dodge") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(
    title = "Acurácia por Modelo em Cada Dataset"
  )

# média por dataset
dados_dataset <- tabela_resultados %>%
  group_by(Dataset) %>%
  summarise(
    Sensibilidade = mean(Sensibilidade),
    Especificidade = mean(Especificidade)
  )

ggplot(dados_dataset, aes(x = Sensibilidade, y = Especificidade)) +
  geom_point(size = 4, color = "#2E86AB") +
  
  geom_text(aes(label = Dataset), vjust = -0.7, size = 3.5) +
  
  # linha de equilíbrio
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  
  theme_minimal() +
  labs(
    title = "Sensibilidade vs Especificidade",
    subtitle = "Média dos modelos por dataset",
    x = "Sensibilidade",
    y = "Especificidade"
  )


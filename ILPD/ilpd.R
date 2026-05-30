# ==========================================================
# INSTALAÇÃO E CARREGAMENTO DE PACOTES
# ==========================================================
pacotes <- c("readr","dplyr","smotefamily","FactoMineR","factoextra",
             "FSelector","caret","randomForest","ggplot2","tidyr")

for (p in pacotes) {
  if (!require(p, character.only = TRUE)) {
    install.packages(p)
    library(p, character.only = TRUE)
  }
}

# ==========================================================
# LEITURA DO DATASET
# ==========================================================
dataset <- read_csv("Indian Liver Patient Dataset (ILPD).csv", col_names = FALSE)

# ==========================================================
# PRÉ-PROCESSAMENTO
# ==========================================================
colnames(dataset) <- c(
  "Age","Gender","Total_Bilirubin","Direct_Bilirubin",
  "Alkaline_Phosphatase","Alanine_Aminotransferase",
  "Aspartate_Aminotransferase","Total_Proteins",
  "Albumin","Albumin_Globulin_Ratio","Selector"
)

dataset <- na.omit(dataset)

# Gender como numérico (IMPORTANTE PARA PCA)
dataset$Gender <- ifelse(dataset$Gender == "Male", 1, 0)

dataset$Selector <- as.factor(dataset$Selector)

# ==========================================================
# SMOTE (BALANCEAMENTO)
# ==========================================================
X <- dataset %>% select(-Selector)
y <- dataset$Selector

smote_result <- SMOTE(X, y, K = 5, dup_size = 2)

dataset_bal <- smote_result$data

# Manter numérico
dataset_bal$Gender <- as.numeric(round(dataset_bal$Gender))

dataset_bal$Selector <- as.factor(dataset_bal$class)
dataset_bal$class <- NULL

# ==========================================================
# PREPARAÇÃO
# ==========================================================
dataset_fs <- dataset_bal
colnames(dataset_fs)[ncol(dataset_fs)] <- "Classe"

# ==========================================================
# PCA (ROBUSTO)
# ==========================================================
dados_bal <- dataset_bal %>%
  select(-Selector) %>%
  mutate(across(everything(), as.numeric))

pca_bal <- PCA(dados_bal, scale.unit = TRUE, graph = FALSE)

dados_pca <- as.data.frame(pca_bal$ind$coord)

num_comp <- ncol(dados_pca)

dataset_pca_3 <- dados_pca[, 1:min(3, num_comp)]
dataset_pca_5 <- dados_pca[, 1:min(5, num_comp)]
dataset_pca_8 <- dados_pca[, 1:min(8, num_comp)]

dataset_pca_3$Classe <- dataset_fs$Classe
dataset_pca_5$Classe <- dataset_fs$Classe
dataset_pca_8$Classe <- dataset_fs$Classe

# ==========================================================
# RANDOM FOREST FS
# ==========================================================
set.seed(123)
rf_model <- randomForest(Classe ~ ., data = dataset_fs, importance = TRUE)

rf_imp <- as.data.frame(importance(rf_model))
rf_sorted <- rf_imp[order(-rf_imp$MeanDecreaseGini), , drop = FALSE]

dataset_rf_3 <- dataset_fs[,c(rownames(head(rf_sorted,3)),"Classe")]
dataset_rf_5 <- dataset_fs[,c(rownames(head(rf_sorted,5)),"Classe")]
dataset_rf_8 <- dataset_fs[,c(rownames(head(rf_sorted,8)),"Classe")]

# ==========================================================
# CHI-SQUARED
# ==========================================================
chi <- chi.squared(Classe ~ ., dataset_fs)
chi <- as.data.frame(chi)
chi_sorted <- chi[order(-chi$attr_importance), , drop = FALSE]

dataset_chi_3 <- dataset_fs[,c(rownames(head(chi_sorted,3)),"Classe")]
dataset_chi_5 <- dataset_fs[,c(rownames(head(chi_sorted,5)),"Classe")]
dataset_chi_8 <- dataset_fs[,c(rownames(head(chi_sorted,8)),"Classe")]

# ==========================================================
# CFS
# ==========================================================
features_cfs <- cfs(Classe ~ ., dataset_fs)
dataset_cfs <- dataset_fs[,c(features_cfs,"Classe")]

# ==========================================================
# LISTA DE DATASETS
# ==========================================================
lista_datasets <- list(
  "Original" = dataset_fs,
  "PCA3" = dataset_pca_3,
  "PCA5" = dataset_pca_5,
  "PCA8" = dataset_pca_8,
  "RF3" = dataset_rf_3,
  "RF5" = dataset_rf_5,
  "RF8" = dataset_rf_8,
  "CHI3" = dataset_chi_3,
  "CHI5" = dataset_chi_5,
  "CHI8" = dataset_chi_8,
  "CFS" = dataset_cfs
)

# ==========================================================
# FUNÇÃO DE AVALIAÇÃO
# ==========================================================
avaliar <- function(df, nome){
  set.seed(123)
  
  idx <- createDataPartition(df$Classe, p=0.7, list=FALSE)
  treino <- df[idx,]
  teste <- df[-idx,]
  
  modelo <- train(Classe~., data=treino, method="rf",
                  trControl=trainControl(method="cv", number=10))
  
  pred <- predict(modelo, teste)
  cm <- confusionMatrix(pred, teste$Classe)
  
  data.frame(
    Dataset = nome,
    Acuracia = as.numeric(cm$overall["Accuracy"]),
    Sensibilidade = as.numeric(cm$byClass["Sensitivity"])
  )
}

# ==========================================================
# TREINAMENTO
# ==========================================================
cat("Treinando modelos...\n")

resultados <- do.call(rbind,
                      lapply(names(lista_datasets), function(n)
                        avaliar(lista_datasets[[n]], n)
                      )
)

# ==========================================================
# BOXPLOTS
# ==========================================================
plot_boxplot <- function(df, nome){
  
  df_long <- df %>%
    select(-Classe) %>%
    pivot_longer(cols = everything(),
                 names_to = "Variavel",
                 values_to = "Valor")
  
  g <- ggplot(df_long, aes(x = Variavel, y = Valor)) +
    geom_boxplot(fill="lightblue") +
    theme_minimal() +
    labs(title = paste("Boxplot -", nome)) +
    theme(axis.text.x = element_text(angle=45, hjust=1))
  
  print(g)
}

cat("Gerando boxplots...\n")

lapply(names(lista_datasets), function(n){
  plot_boxplot(lista_datasets[[n]], n)
})

# ==========================================================
# GRÁFICO ACURÁCIA + SENSITIVIDADE
# ==========================================================
resultados_long <- resultados %>%
  pivot_longer(cols = c(Acuracia, Sensibilidade),
               names_to = "Metrica",
               values_to = "Valor")

grafico_metricas <- ggplot(resultados_long,
                           aes(x = Dataset, y = Valor, fill = Metrica)) +
  geom_bar(stat="identity", position="dodge") +
  coord_flip() +
  theme_minimal() +
  labs(
    title="Comparação de Modelos",
    subtitle="Acurácia vs Sensitividade",
    x="Dataset",
    y="Valor"
  )

print(grafico_metricas)

# ==========================================================
# RESULTADOS
# ==========================================================
print(resultados)

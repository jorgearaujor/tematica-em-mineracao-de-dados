# ==========================================================
# 1) INSTALAÇÃO DE PACOTES
# ==========================================================

if (!require(readr)) install.packages("readr")
if (!require(smotefamily)) install.packages("smotefamily")
if (!require(FSelector)) install.packages("FSelector")
if (!require(reshape2)) install.packages("reshape2")
if (!require(randomForest)) install.packages("randomForest")
if (!require(caret)) install.packages("caret")
if (!require(ggplot2)) install.packages("ggplot2")
if (!require(dplyr)) install.packages("dplyr")

library(readr)
library(smotefamily)
library(FSelector)
library(reshape2)
library(randomForest)
library(caret)
library(ggplot2)
library(dplyr)

# ==========================================================
# 2) LEITURA DOS DADOS
# ==========================================================

drug_consumption <- read_csv("drug_consumption.data", col_names = FALSE)

colnames(drug_consumption) <- c(
  "ID","Age","Gender","Education","Country","Ethnicity",
  "Nscore","Escore","Oscore","Ascore","Cscore",
  "Impulsive","SS",
  "Alcohol","Amphet","Amyl","Benzos","Caff","Cannabis",
  "Choc","Coke","Crack","Ecstasy","Heroin","Ketamine",
  "Legalh","LSD","Meth","Mushrooms","Nicotine","Semer","VSA"
)

View(drug_consumption)
summary(drug_consumption)

# ==========================================================
# 3) PREPROCESSAMENTO
# ==========================================================

# Lista de drogas alvo
drogas <- c(
  "Alcohol","Amphet","Amyl","Benzos","Caff","Cannabis",
  "Choc","Coke","Crack","Ecstasy","Heroin","Ketamine",
  "Legalh","LSD","Meth","Mushrooms","Nicotine","Semer","VSA"
)

# Converter para binário
drug_consumption[drogas] <- lapply(drug_consumption[drogas], function(x) {
  ifelse(x %in% c("CL0","CL1"), 0, 1)
})

# Ajustes de variáveis categóricas
drug_consumption$Gender <- ifelse(drug_consumption$Gender == 0.48246, "Female", "Male")

drug_consumption$Age <- factor(
  drug_consumption$Age,
  levels = c(-0.95197, -0.07854, 0.49788, 1.09449, 1.82213, 2.59171),
  labels = c("18-24","25-34","35-44","45-54","55-64","65+")
)

drug_consumption$Education <- factor(drug_consumption$Education)
drug_consumption$Country   <- factor(drug_consumption$Country)
drug_consumption$Ethnicity <- factor(drug_consumption$Ethnicity)

# Remover ID
drug_consumption$ID <- NULL

# ==========================================================
# 4) CONVERSÃO PARA NUMÉRICO (para SMOTE)
# ==========================================================

converter_para_numerico <- function(df) {
  df$Gender    <- ifelse(df$Gender == "Female", 0, 1)
  df$Age       <- as.numeric(df$Age)
  df$Education <- as.numeric(as.factor(df$Education))
  df$Country   <- as.numeric(as.factor(df$Country))
  df$Ethnicity <- as.numeric(as.factor(df$Ethnicity))
  return(df)
}

drug_consumption <- converter_para_numerico(drug_consumption)

# ==========================================================
# 5) CRIAÇÃO DOS DATASETS
# ==========================================================

datasets_target_com_drogas <- list()
datasets_target_sem_drogas <- list()

for (droga in drogas) {
  
  cat("Processando:", droga, "\n")
  
  target <- drug_consumption[[droga]]
  
  # COM outras drogas
  dados_full <- drug_consumption[, !(names(drug_consumption) %in% droga)]
  dados_full$target <- target
  
  # SEM outras drogas
  dados_clean <- drug_consumption[, !(names(drug_consumption) %in% drogas)]
  dados_clean$target <- target
  
  datasets_target_com_drogas[[droga]] <- dados_full
  datasets_target_sem_drogas[[droga]] <- dados_clean
}

# ==========================================================
# 6) BALANCEAMENTO COM SMOTE
# ==========================================================

balancear_smote_family <- function(df) {
  
  X <- df[, !(names(df) %in% "target")]
  y <- as.numeric(df$target)
  
  # cálculo automático de duplicação
  dup_size <- max(table(y)) / min(table(y))
  dup_size <- round(dup_size) - 1
  if (dup_size < 1) dup_size <- 1
  
  smote <- SMOTE(X, y, K = 5, dup_size = dup_size)
  
  df_bal <- smote$data
  colnames(df_bal)[ncol(df_bal)] <- "target"
  
  # corrigir variáveis categóricas
  cols_categoricas <- c("Gender","Age","Education","Country","Ethnicity")
  for (col in cols_categoricas) {
    if (col %in% names(df_bal)) df_bal[[col]] <- round(df_bal[[col]])
  }
  
  # garantir binário
  for (col in drogas) {
    if (col %in% names(df_bal)) df_bal[[col]] <- ifelse(df_bal[[col]] >= 0.5, 1, 0)
  }
  
  df_bal$target <- ifelse(df_bal$target >= 0.5, 1, 0)
  
  return(df_bal)
}

datasets_target_com_drogas_bal <- lapply(datasets_target_com_drogas, balancear_smote_family)
datasets_target_sem_drogas_bal <- lapply(datasets_target_sem_drogas, balancear_smote_family)

# ==========================================================
# 7) CONVERSÃO PARA FATOR
# ==========================================================

converter_target_para_fator <- function(lista) {
  lapply(lista, function(df) {
    df$target <- as.factor(df$target)
    return(df)
  })
}

datasets_target_com_drogas     <- converter_target_para_fator(datasets_target_com_drogas)
datasets_target_com_drogas_bal <- converter_target_para_fator(datasets_target_com_drogas_bal)
datasets_target_sem_drogas     <- converter_target_para_fator(datasets_target_sem_drogas)
datasets_target_sem_drogas_bal <- converter_target_para_fator(datasets_target_sem_drogas_bal)

# ==========================================================
# 8) FEATURE SELECTION (CHI-SQUARED)
# ==========================================================

aplicar_chi_squared_importance <- function(lista) {
  
  lapply(names(lista), function(nome) {
    
    df <- lista[[nome]]
    df$target <- as.factor(df$target)
    
    chi <- chi.squared(target ~ ., df)
    chi <- as.data.frame(chi)
    
    chi$Variavel <- rownames(chi)
    chi$Dataset <- nome
    
    colnames(chi)[1] <- "Importance"
    chi <- chi[order(-chi$Importance), ]
    
    chi[, c("Dataset","Variavel","Importance")]
  })
}

resultado_chi_com <- aplicar_chi_squared_importance(datasets_target_com_drogas_bal)
resultado_chi_sem <- aplicar_chi_squared_importance(datasets_target_sem_drogas_bal)

# ==========================================================
# 9) TREINAMENTO DOS MODELOS
# ==========================================================

set.seed(123)

treinar_modelos <- function(lista, nome_lista) {
  
  resultados <- list()
  ctrl <- trainControl(method = "none")
  
  for (nome in names(lista)) {
    
    cat("\nTreinando:", nome, "|", nome_lista, "\n")
    
    df <- lista[[nome]]
    df$target <- factor(df$target, levels = c(0,1))
    
    index <- createDataPartition(df$target, p = 0.7, list = FALSE)
    treino <- df[index, ]
    teste  <- df[-index, ]
    
    # Random Forest
    modelo_rf <- train(target ~ ., data = treino, method = "rf", trControl = ctrl)
    pred_rf <- predict(modelo_rf, teste)
    cm_rf <- confusionMatrix(pred_rf, teste$target)
    
    # Regressão Logística
    modelo_glm <- train(target ~ ., data = treino, method = "glm",
                        family = "binomial", trControl = ctrl)
    
    pred_glm <- predict(modelo_glm, teste)
    pred_glm <- factor(pred_glm, levels = levels(teste$target))
    cm_glm <- confusionMatrix(pred_glm, teste$target)
    
    resultados[[nome]] <- list(
      random_forest = cm_rf,
      regressao_logistica = cm_glm
    )
  }
  
  return(resultados)
}

# Execução
resultados_com     <- treinar_modelos(datasets_target_com_drogas, "COM")
resultados_com_bal <- treinar_modelos(datasets_target_com_drogas_bal, "COM_BAL")
resultados_sem     <- treinar_modelos(datasets_target_sem_drogas, "SEM")
resultados_sem_bal <- treinar_modelos(datasets_target_sem_drogas_bal, "SEM_BAL")

# ==========================================================
# 10) EXTRAÇÃO DE MÉTRICAS
# ==========================================================

extrair_metricas <- function(cm) {
  c(
    Accuracy = as.numeric(cm$overall["Accuracy"]),
    Sensibilidade = as.numeric(cm$byClass["Sensitivity"]),
    Especificidade = as.numeric(cm$byClass["Specificity"])
  )
}

organizar_resultados <- function(lista, nome_dataset) {
  
  do.call(rbind, lapply(names(lista), function(nome) {
    
    rf  <- extrair_metricas(lista[[nome]]$random_forest)
    glm <- extrair_metricas(lista[[nome]]$regressao_logistica)
    
    data.frame(
      Droga = nome,
      Dataset = nome_dataset,
      Modelo = c("RandomForest","RegressaoLogistica"),
      Accuracy = c(rf["Accuracy"], glm["Accuracy"]),
      Sensibilidade = c(rf["Sensibilidade"], glm["Sensibilidade"]),
      Especificidade = c(rf["Especificidade"], glm["Especificidade"])
    )
  }))
}

resultado_final <- rbind(
  organizar_resultados(resultados_com, "COM"),
  organizar_resultados(resultados_com_bal, "COM_BAL"),
  organizar_resultados(resultados_sem, "SEM"),
  organizar_resultados(resultados_sem_bal, "SEM_BAL")
)

View(resultado_final)

# ==========================================================
# 11) COMPARAÇÃO FINAL
# ==========================================================

comparar_acuracia_balanceados <- function(df) {
  
  df_bal <- df[df$Dataset %in% c("COM_BAL","SEM_BAL"), ]
  
  com <- df_bal[df_bal$Dataset == "COM_BAL", ]
  sem <- df_bal[df_bal$Dataset == "SEM_BAL", ]
  
  colnames(com)[4] <- "Accuracy_COM"
  colnames(sem)[4] <- "Accuracy_SEM"
  
  df_merge <- merge(com[,c("Droga","Modelo","Accuracy_COM")],
                    sem[,c("Droga","Modelo","Accuracy_SEM")],
                    by = c("Droga","Modelo"))
  
  df_merge$Diferenca <- df_merge$Accuracy_COM - df_merge$Accuracy_SEM
  
  return(df_merge)
}

tabela_comparacao <- comparar_acuracia_balanceados(resultado_final)

# ==========================================================
# 12) GRÁFICOS
# ==========================================================

# Top 10 por acurácia média
top_drogas <- resultado_final %>%
  group_by(Droga) %>%
  summarise(media = mean(Accuracy)) %>%
  arrange(desc(media)) %>%
  slice(1:10) %>%
  pull(Droga)

df_top <- resultado_final %>%
  filter(Droga %in% top_drogas)

ggplot(df_top, aes(x = reorder(Droga, Accuracy), y = Accuracy, fill = Modelo)) +
  geom_col(position = "dodge") +
  coord_flip() +
  facet_wrap(~Dataset, ncol = 2) +
  scale_fill_manual(values = c("#4CAF50", "#FF9800")) +
  theme_minimal(base_size = 13) +
  labs(
    title = "Top 10 Drogas - Acurácia por Modelo",
    x = "",
    y = "Acurácia"
  )

df_melt <- reshape2::melt(resultado_final,
                          id.vars = c("Droga", "Dataset", "Modelo"),
                          measure.vars = c("Sensibilidade", "Especificidade")
)

df_top_melt <- df_melt %>%
  filter(Droga %in% top_drogas)

ggplot(df_top_melt, aes(x = reorder(Droga, value), y = value, fill = variable)) +
  geom_col(position = "dodge") +
  coord_flip() +
  facet_grid(Modelo ~ Dataset) +
  scale_fill_manual(values = c("#2196F3", "#E91E63")) +
  theme_minimal(base_size = 12) +
  labs(
    title = "Sensibilidade vs Especificidade (Top 10)",
    x = "",
    y = "Valor",
    fill = "Métrica"
  )

ggplot(tabela_comparacao, aes(x = reorder(Droga, Diferenca), y = Diferenca, fill = Modelo)) +
  geom_col(position = "dodge") +
  coord_flip() +
  geom_hline(yintercept = 0, linetype = "dashed", size = 1) +
  scale_fill_manual(values = c("#673AB7", "#009688")) +
  theme_minimal(base_size = 13) +
  labs(
    title = "Impacto de usar outras drogas como feature",
    x = "",
    y = "Δ Acurácia (COM - SEM)"
  )


# ==========================================
# ANÁLISE SENSORIAL DE CREAM CHEESE
# PCA + HCPC
# ==========================================

# ============
# BIBLIOTECAS
# ============

library(readxl)
library(dplyr)

library(FactoMineR)
library(factoextra)

library(cluster)

library(pheatmap)

library(ggplot2)

# ============
# IMPORTAÇÃO
# ============

cheese <- read_excel("cheese.xls")

# ======================
# RENOMEANDO COLUNAS
# ======================

colnames(cheese) <- c(
  "Nome_Produto",
  "Numero_Produto",
  "Avaliador",
  "Repeticao",
  "Sessao",
  "Ordem_Apresentacao",
  
  "Aroma_Cremoso",
  "Aroma_Acido",
  "Aroma_Amanteigado",
  "Aroma_Leite_Velho",
  
  "Aparencia_Branca",
  "Aparencia_Cinza",
  "Aparencia_Amarela",
  "Aparencia_Esverdeada",
  "Resistencia_Toque",
  "Aparencia_Granulada",
  "Aparencia_Brilhante",
  
  "Firmeza",
  "Derretimento_Boca",
  "Resistencia_Boca",
  "Cremosidade",
  "Granulosidade",
  "Sensacao_Farinhenta",
  "Sabor_Cremoso",
  "Sensacao_Gordura",
  "Sabor_Amanteigado",
  "Salgado",
  "Azedo",
  "Doce"
)

# ======================
# ESTRUTURA DOS DADOS
# ======================

cat("\n=============================\n")
cat("ESTRUTURA DOS DADOS\n")
cat("=============================\n")

head(cheese)

summary(cheese)

sum(is.na(cheese))

str(cheese)

# =====================================================
# MÉDIA DOS PRODUTOS
# REDUZINDO RUÍDO DOS AVALIADORES
# =====================================================

dados_produtos <- cheese %>%
  group_by(Nome_Produto) %>%
  summarise(
    across(
      Aroma_Cremoso:Doce,
      mean
    )
  )

# =====================================================
# TRANSFORMANDO EM DATA FRAME
# =====================================================

dados_produtos <- as.data.frame(dados_produtos)

# =====================================================
# DEFININDO NOMES DAS LINHAS
# =====================================================

rownames(dados_produtos) <- dados_produtos$Nome_Produto

# =====================================================
# MATRIZ SENSORIAL
# =====================================================

dados_filtrados <- dados_produtos[, -1]

cat("\n=============================\n")
cat("MATRIZ SENSORIAL\n")
cat("=============================\n")

print(dados_filtrados)

# =====================================================
# PADRONIZAÇÃO
# =====================================================

dados_scaled <- scale(dados_filtrados)

# =====================================================
# PCA
# =====================================================

pca <- PCA(
  dados_scaled,
  graph = FALSE
)

# =====================================================
# VARIÂNCIA EXPLICADA
# =====================================================

fviz_eig(
  pca,
  addlabels = TRUE,
  ylim = c(0,70)
) +
  ggtitle("Scree Plot - PCA") +
  theme_minimal(base_size = 14)

# =====================================================
# CONTRIBUIÇÃO DAS VARIÁVEIS
# =====================================================

fviz_pca_var(
  pca,
  col.var = "contrib",
  gradient.cols = c("blue", "yellow", "red"),
  repel = TRUE
) +
  ggtitle("Contribuição das Variáveis") +
  theme_minimal(base_size = 14)

# =====================================================
# BIPLOT PCA
# =====================================================

fviz_pca_biplot(
  pca,
  repel = TRUE,
  col.var = "red",
  col.ind = "blue",
  pointsize = 4
) +
  ggtitle("PCA Sensorial dos Cream Cheese") +
  theme_minimal(base_size = 14)

# =====================================================
# VARIÂNCIA EXPLICADA
# =====================================================

cat("\n=============================\n")
cat("VARIÂNCIA EXPLICADA\n")
cat("=============================\n")

eig <- get_eigenvalue(pca)

print(eig)

# =====================================================
# CONTRIBUIÇÃO DAS VARIÁVEIS
# =====================================================

cat("\n=============================\n")
cat("CONTRIBUIÇÃO DAS VARIÁVEIS\n")
cat("=============================\n")

print(
  round(
    pca$var$contrib[,1:2],
    2
  )
)

# =====================================================
# HCPC
# =====================================================

hcpc <- HCPC(
  pca,
  graph = FALSE
)



# =====================================================
# VISUALIZAÇÃO HCPC
# =====================================================

fviz_cluster(
  hcpc,
  repel = TRUE,
  show.clust.cent = TRUE,
  palette = "jco",
  ggtheme = theme_minimal()
) +
  ggtitle("HCPC - Clusters Sensoriais")

# =====================================================
# PRODUTOS POR CLUSTER
# =====================================================

cat("\n=============================\n")
cat("PRODUTOS POR CLUSTER\n")
cat("=============================\n")

clusters_produtos <- data.frame(
  Produto = rownames(dados_filtrados),
  Cluster = hcpc$data.clust$clust
)

print(clusters_produtos)

# =====================================================
# PERFIL MÉDIO DOS CLUSTERS
# =====================================================

perfil_hcpc <- aggregate(
  dados_filtrados,
  by = list(cluster = hcpc$data.clust$clust),
  mean
)

perfil_hcpc[, -1] <- round(
  perfil_hcpc[, -1],
  2
)

cat("\n=============================\n")
cat("PERFIL MÉDIO DOS CLUSTERS\n")
cat("=============================\n")

print(perfil_hcpc)


# =====================================================
# VARIÁVEIS MAIS IMPORTANTES
# =====================================================

cat("\n=============================\n")
cat("VARIÁVEIS MAIS IMPORTANTES\n")
cat("=============================\n")

print(hcpc$desc.var$quanti)



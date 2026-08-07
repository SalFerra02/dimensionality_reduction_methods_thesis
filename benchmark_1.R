library(readxl)
library(factoextra)
library(dplyr)
# da fare su ogni dataset:
# PARTIZIONARE. PER OGNI ANALISI, CALCOLARE MEDIA E DEVIAZIONE STANDARD.
# selezione iperparametro k isomap (k minimo, 1-R^2), confronto errore di ricostruzione
# tra dissimilarità originale e dissimilarità euclidea nello spazio embedding (PCA vs ISOMAP
# per dimensionalità embedding diverse), stress function.

# Clustering: PAM con distanze geodetiche ed euclidee, confronto CHC

vino <- read.csv("datasets/wine+quality/winequality-red.csv", sep = ";")
vino_bianco <- read.csv("datasets/wine+quality/winequality-white.csv", sep=";")
vinone <- bind_rows(vino,vino_bianco)
#campionamento stratificato su quality
set.seed(78)
vinone_split <- caret::createFolds(vinone$quality, k = 5)
vinone_1 <- vinone[vinone_split[[1]],-12]
vinone_2 <- vinone[vinone_split[[2]],-12]
vinone_3 <- vinone[vinone_split[[3]],-12]
vinone_4 <- vinone[vinone_split[[4]],-12]
vinone_5 <- vinone[vinone_split[[5]],-12]

vinone_1 <- scale(vinone_1)
vinone_2 <- scale(vinone_2)
vinone_3 <- scale(vinone_3)
vinone_4 <- scale(vinone_4)
vinone_5 <- scale(vinone_5)

comprinc_vino1 <- princomp(vinone_1)
comprinc_vino2 <- princomp(vinone_2)
comprinc_vino3 <- princomp(vinone_3)
comprinc_vino4 <- princomp(vinone_4)
comprinc_vino5 <- princomp(vinone_5)

vino_euc_1 <- dist(vinone_1)
vino_euc_2 <- dist(vinone_2)
vino_euc_3 <- dist(vinone_3)
vino_euc_4 <- dist(vinone_4)
vino_euc_5 <- dist(vinone_5)

library(vegan)


vino1_5 <- isomapdist(vino_euc_1, k = 5)
vino1_6 <- isomapdist(vino_euc_1, k = 6)
vino1_7 <- isomapdist(vino_euc_1, k = 7)
vino1_8 <- isomapdist(vino_euc_1, k = 8)
vino1_9 <- isomapdist(vino_euc_1, k = 9)
vino1_10 <- isomapdist(vino_euc_1, k = 10)
vino1_11 <- isomapdist(vino_euc_1, k = 11)
vino1_12 <- isomapdist(vino_euc_1, k = 12)
vino1_13 <- isomapdist(vino_euc_1, k = 13)
vino1_14 <- isomapdist(vino_euc_1, k = 14)
vino1_15 <- isomapdist(vino_euc_1, k = 15)
vino1_16 <- isomapdist(vino_euc_1, k = 16)
vino1_17 <- isomapdist(vino_euc_1, k = 17)
vino1_18 <- isomapdist(vino_euc_1, k = 18)
vino1_19 <- isomapdist(vino_euc_1, k = 19)
vino1_20 <- isomapdist(vino_euc_1, k = 20)
vino1_21 <- isomapdist(vino_euc_1, k = 21)
vino1_22 <- isomapdist(vino_euc_1, k = 22)
vino1_23 <- isomapdist(vino_euc_1, k = 23)
vino1_24 <- isomapdist(vino_euc_1, k = 24)
vino1_25 <- isomapdist(vino_euc_1, k = 25)
vino1_26 <- isomapdist(vino_euc_1, k = 26)
vino1_27 <- isomapdist(vino_euc_1, k = 27)
vino1_28 <- isomapdist(vino_euc_1, k = 28)
vino1_29 <- isomapdist(vino_euc_1, k = 29)
vino1_30 <- isomapdist(vino_euc_1, k = 30)
vino1_31 <- isomapdist(vino_euc_1, k = 31)
vino1_32 <- isomapdist(vino_euc_1, k = 32)
vino1_33 <- isomapdist(vino_euc_1, k = 33)
vino1_34 <- isomapdist(vino_euc_1, k = 34)
vino1_35 <- isomapdist(vino_euc_1, k = 35)



vino2_5 <- isomapdist(vino_euc_2, k = 5)
vino2_6 <- isomapdist(vino_euc_2, k = 6)
vino2_7 <- isomapdist(vino_euc_2, k = 7)
vino2_8 <- isomapdist(vino_euc_2, k = 8)
vino2_9 <- isomapdist(vino_euc_2, k = 9)
vino2_10 <- isomapdist(vino_euc_2, k = 10)
vino2_11 <- isomapdist(vino_euc_2, k = 11)
vino2_12 <- isomapdist(vino_euc_2, k = 12)
vino2_13 <- isomapdist(vino_euc_2, k = 13)
vino2_14 <- isomapdist(vino_euc_2, k = 14)
vino2_15 <- isomapdist(vino_euc_2, k = 15)
vino2_16 <- isomapdist(vino_euc_2, k = 16)
vino2_17 <- isomapdist(vino_euc_2, k = 17)
vino2_18 <- isomapdist(vino_euc_2, k = 18)
vino2_19 <- isomapdist(vino_euc_2, k = 19)
vino2_20 <- isomapdist(vino_euc_2, k = 20)
vino2_21 <- isomapdist(vino_euc_2, k = 21)
vino2_22 <- isomapdist(vino_euc_2, k = 22)
vino2_23 <- isomapdist(vino_euc_2, k = 23)
vino2_24 <- isomapdist(vino_euc_2, k = 24)
vino2_25 <- isomapdist(vino_euc_2, k = 25)
vino2_26 <- isomapdist(vino_euc_2, k = 26)
vino2_27 <- isomapdist(vino_euc_2, k = 27)
vino2_28 <- isomapdist(vino_euc_2, k = 28)
vino2_29 <- isomapdist(vino_euc_2, k = 29)
vino2_30 <- isomapdist(vino_euc_2, k = 30)
vino2_31 <- isomapdist(vino_euc_2, k = 31)
vino2_32 <- isomapdist(vino_euc_2, k = 32)
vino2_33 <- isomapdist(vino_euc_2, k = 33)
vino2_34 <- isomapdist(vino_euc_2, k = 34)
vino2_35 <- isomapdist(vino_euc_2, k = 35)



vino3_5 <- isomapdist(vino_euc_3, k = 5)
vino3_6 <- isomapdist(vino_euc_3, k = 6)
vino3_7 <- isomapdist(vino_euc_3, k = 7)
vino3_8 <- isomapdist(vino_euc_3, k = 8)
vino3_9 <- isomapdist(vino_euc_3, k = 9)
vino3_10 <- isomapdist(vino_euc_3, k = 10)
vino3_11 <- isomapdist(vino_euc_3, k = 11)
vino3_12 <- isomapdist(vino_euc_3, k = 12)
vino3_13 <- isomapdist(vino_euc_3, k = 13)
vino3_14 <- isomapdist(vino_euc_3, k = 14)
vino3_15 <- isomapdist(vino_euc_3, k = 15)
vino3_16 <- isomapdist(vino_euc_3, k = 16)
vino3_17 <- isomapdist(vino_euc_3, k = 17)
vino3_18 <- isomapdist(vino_euc_3, k = 18)
vino3_19 <- isomapdist(vino_euc_3, k = 19)
vino3_20 <- isomapdist(vino_euc_3, k = 20)
vino3_21 <- isomapdist(vino_euc_3, k = 21)
vino3_22 <- isomapdist(vino_euc_3, k = 22)
vino3_23 <- isomapdist(vino_euc_3, k = 23)
vino3_24 <- isomapdist(vino_euc_3, k = 24)
vino3_25 <- isomapdist(vino_euc_3, k = 25)
vino3_26 <- isomapdist(vino_euc_3, k = 26)
vino3_27 <- isomapdist(vino_euc_3, k = 27)
vino3_28 <- isomapdist(vino_euc_3, k = 28)
vino3_29 <- isomapdist(vino_euc_3, k = 29)
vino3_30 <- isomapdist(vino_euc_3, k = 30)
vino3_31 <- isomapdist(vino_euc_3, k = 31)
vino3_32 <- isomapdist(vino_euc_3, k = 32)
vino3_33 <- isomapdist(vino_euc_3, k = 33)
vino3_34 <- isomapdist(vino_euc_3, k = 34)
vino3_35 <- isomapdist(vino_euc_3, k = 35)



vino4_5 <- isomapdist(vino_euc_4, k = 5)
vino4_6 <- isomapdist(vino_euc_4, k = 6)
vino4_7 <- isomapdist(vino_euc_4, k = 7)
vino4_8 <- isomapdist(vino_euc_4, k = 8)
vino4_9 <- isomapdist(vino_euc_4, k = 9)
vino4_10 <- isomapdist(vino_euc_4, k = 10)
vino4_11 <- isomapdist(vino_euc_4, k = 11)
vino4_12 <- isomapdist(vino_euc_4, k = 12)
vino4_13 <- isomapdist(vino_euc_4, k = 13)
vino4_14 <- isomapdist(vino_euc_4, k = 14)
vino4_15 <- isomapdist(vino_euc_4, k = 15)
vino4_16 <- isomapdist(vino_euc_4, k = 16)
vino4_17 <- isomapdist(vino_euc_4, k = 17)
vino4_18 <- isomapdist(vino_euc_4, k = 18)
vino4_19 <- isomapdist(vino_euc_4, k = 19)
vino4_20 <- isomapdist(vino_euc_4, k = 20)
vino4_21 <- isomapdist(vino_euc_4, k = 21)
vino4_22 <- isomapdist(vino_euc_4, k = 22)
vino4_23 <- isomapdist(vino_euc_4, k = 23)
vino4_24 <- isomapdist(vino_euc_4, k = 24)
vino4_25 <- isomapdist(vino_euc_4, k = 25)
vino4_26 <- isomapdist(vino_euc_4, k = 26)
vino4_27 <- isomapdist(vino_euc_4, k = 27)
vino4_28 <- isomapdist(vino_euc_4, k = 28)
vino4_29 <- isomapdist(vino_euc_4, k = 29)
vino4_30 <- isomapdist(vino_euc_4, k = 30)
vino4_31 <- isomapdist(vino_euc_4, k = 31)
vino4_32 <- isomapdist(vino_euc_4, k = 32)
vino4_33 <- isomapdist(vino_euc_4, k = 33)
vino4_34 <- isomapdist(vino_euc_4, k = 34)
vino4_35 <- isomapdist(vino_euc_4, k = 35)



vino5_5 <- isomapdist(vino_euc_5, k = 5)
vino5_6 <- isomapdist(vino_euc_5, k = 6)
vino5_7 <- isomapdist(vino_euc_5, k = 7)
vino5_8 <- isomapdist(vino_euc_5, k = 8)
vino5_9 <- isomapdist(vino_euc_5, k = 9)
vino5_10 <- isomapdist(vino_euc_5, k = 10)
vino5_11 <- isomapdist(vino_euc_5, k = 11)
vino5_12 <- isomapdist(vino_euc_5, k = 12)
vino5_13 <- isomapdist(vino_euc_5, k = 13)
vino5_14 <- isomapdist(vino_euc_5, k = 14)
vino5_15 <- isomapdist(vino_euc_5, k = 15)
vino5_16 <- isomapdist(vino_euc_5, k = 16)
vino5_17 <- isomapdist(vino_euc_5, k = 17)
vino5_18 <- isomapdist(vino_euc_5, k = 18)
vino5_19 <- isomapdist(vino_euc_5, k = 19)
vino5_20 <- isomapdist(vino_euc_5, k = 20)
vino5_21 <- isomapdist(vino_euc_5, k = 21)
vino5_22 <- isomapdist(vino_euc_5, k = 22)
vino5_23 <- isomapdist(vino_euc_5, k = 23)
vino5_24 <- isomapdist(vino_euc_5, k = 24)
vino5_25 <- isomapdist(vino_euc_5, k = 25)
vino5_26 <- isomapdist(vino_euc_5, k = 26)
vino5_27 <- isomapdist(vino_euc_5, k = 27)
vino5_28 <- isomapdist(vino_euc_5, k = 28)
vino5_29 <- isomapdist(vino_euc_5, k = 29)
vino5_30 <- isomapdist(vino_euc_5, k = 30)
vino5_31 <- isomapdist(vino_euc_5, k = 31)
vino5_32 <- isomapdist(vino_euc_5, k = 32)
vino5_33 <- isomapdist(vino_euc_5, k = 33)
vino5_34 <- isomapdist(vino_euc_5, k = 34)
vino5_35 <- isomapdist(vino_euc_5, k = 35)



# embedding manuali

embedding <- function(distanza) {
  matrice <- as.matrix(distanza)
  righe <- nrow(matrice)
  C_n <- diag(righe)-matrix(1/righe,righe,righe)
  dist_c <- -0.5*(C_n%*%matrice^2%*%C_n)
  eigendecomposition <- eigen(dist_c, symmetric = TRUE)
  lambda_pos <- eigendecomposition$values[eigendecomposition$values > 1e-10]
  
  var_explained <- lambda_pos / sum(lambda_pos) * 100
  var_cum <- cumsum(var_explained)
  
  embeddings_2 <- eigendecomposition$vectors[,1:2]%*%diag(sqrt(pmax(eigendecomposition$values[1:2],0)))
  embeddings_3 <- eigendecomposition$vectors[,1:3]%*%diag(sqrt(pmax(eigendecomposition$values[1:3],0)))
  embeddings_4 <- eigendecomposition$vectors[,1:4]%*%diag(sqrt(pmax(eigendecomposition$values[1:4],0)))
  embeddings_5 <- eigendecomposition$vectors[,1:5]%*%diag(sqrt(pmax(eigendecomposition$values[1:5],0)))
  embeddings_6 <- eigendecomposition$vectors[,1:6]%*%diag(sqrt(pmax(eigendecomposition$values[1:6],0)))
  embeddings_7 <- eigendecomposition$vectors[,1:7]%*%diag(sqrt(pmax(eigendecomposition$values[1:7],0)))
  embeddings_8 <- eigendecomposition$vectors[,1:8]%*%diag(sqrt(pmax(eigendecomposition$values[1:8],0)))
  embeddings_9 <- eigendecomposition$vectors[,1:9]%*%diag(sqrt(pmax(eigendecomposition$values[1:9],0)))
  embeddings_10 <- eigendecomposition$vectors[,1:10]%*%diag(sqrt(pmax(eigendecomposition$values[1:10],0)))
  
  nomi_output <- c("eigendecomposition", "var_explained", "var_cum", paste0("embeddings_", 2:10))
  
  return(mget(nomi_output))
}

embedding_1_5 <- embedding(vino1_5)
embedding_1_6 <- embedding(vino1_6)
embedding_1_7 <- embedding(vino1_7)
embedding_1_8 <- embedding(vino1_8)
embedding_1_9 <- embedding(vino1_9)
embedding_1_10 <- embedding(vino1_10)
embedding_1_11 <- embedding(vino1_11)
embedding_1_12 <- embedding(vino1_12)
embedding_1_13 <- embedding(vino1_13)
embedding_1_14 <- embedding(vino1_14)
embedding_1_15 <- embedding(vino1_15)
embedding_1_16 <- embedding(vino1_16)
embedding_1_17 <- embedding(vino1_17)
embedding_1_18 <- embedding(vino1_18)
embedding_1_19 <- embedding(vino1_19)
embedding_1_20 <- embedding(vino1_20)
embedding_1_21 <- embedding(vino1_21)
embedding_1_22 <- embedding(vino1_22)
embedding_1_23 <- embedding(vino1_23)
embedding_1_24 <- embedding(vino1_24)
embedding_1_25 <- embedding(vino1_25)
embedding_1_26 <- embedding(vino1_26)
embedding_1_27 <- embedding(vino1_27)
embedding_1_28 <- embedding(vino1_28)
embedding_1_29 <- embedding(vino1_29)
embedding_1_30 <- embedding(vino1_30)
embedding_1_31 <- embedding(vino1_31)
embedding_1_32 <- embedding(vino1_32)
embedding_1_33 <- embedding(vino1_33)
embedding_1_34 <- embedding(vino1_34)
embedding_1_35 <- embedding(vino1_35)


embedding_2_5 <- embedding(vino2_5)
embedding_2_6 <- embedding(vino2_6)
embedding_2_7 <- embedding(vino2_7)
embedding_2_8 <- embedding(vino2_8)
embedding_2_9 <- embedding(vino2_9)
embedding_2_10 <- embedding(vino2_10)
embedding_2_11 <- embedding(vino2_11)
embedding_2_12 <- embedding(vino2_12)
embedding_2_13 <- embedding(vino2_13)
embedding_2_14 <- embedding(vino2_14)
embedding_2_15 <- embedding(vino2_15)
embedding_2_16 <- embedding(vino2_16)
embedding_2_17 <- embedding(vino2_17)
embedding_2_18 <- embedding(vino2_18)
embedding_2_19 <- embedding(vino2_19)
embedding_2_20 <- embedding(vino2_20)
embedding_2_21 <- embedding(vino2_21)
embedding_2_22 <- embedding(vino2_22)
embedding_2_23 <- embedding(vino2_23)
embedding_2_24 <- embedding(vino2_24)
embedding_2_25 <- embedding(vino2_25)
embedding_2_26 <- embedding(vino2_26)
embedding_2_27 <- embedding(vino2_27)
embedding_2_28 <- embedding(vino2_28)
embedding_2_29 <- embedding(vino2_29)
embedding_2_30 <- embedding(vino2_30)
embedding_2_31 <- embedding(vino2_31)
embedding_2_32 <- embedding(vino2_32)
embedding_2_33 <- embedding(vino2_33)
embedding_2_34 <- embedding(vino2_34)
embedding_2_35 <- embedding(vino2_35)


embedding_3_5 <- embedding(vino3_5)
embedding_3_6 <- embedding(vino3_6)
embedding_3_7 <- embedding(vino3_7)
embedding_3_8 <- embedding(vino3_8)
embedding_3_9 <- embedding(vino3_9)
embedding_3_10 <- embedding(vino3_10)
embedding_3_11 <- embedding(vino3_11)
embedding_3_12 <- embedding(vino3_12)
embedding_3_13 <- embedding(vino3_13)
embedding_3_14 <- embedding(vino3_14)
embedding_3_15 <- embedding(vino3_15)
embedding_3_16 <- embedding(vino3_16)
embedding_3_17 <- embedding(vino3_17)
embedding_3_18 <- embedding(vino3_18)
embedding_3_19 <- embedding(vino3_19)
embedding_3_20 <- embedding(vino3_20)
embedding_3_21 <- embedding(vino3_21)
embedding_3_22 <- embedding(vino3_22)
embedding_3_23 <- embedding(vino3_23)
embedding_3_24 <- embedding(vino3_24)
embedding_3_25 <- embedding(vino3_25)
embedding_3_26 <- embedding(vino3_26)
embedding_3_27 <- embedding(vino3_27)
embedding_3_28 <- embedding(vino3_28)
embedding_3_29 <- embedding(vino3_29)
embedding_3_30 <- embedding(vino3_30)
embedding_3_31 <- embedding(vino3_31)
embedding_3_32 <- embedding(vino3_32)
embedding_3_33 <- embedding(vino3_33)
embedding_3_34 <- embedding(vino3_34)
embedding_3_35 <- embedding(vino3_35)


embedding_4_5 <- embedding(vino4_5)
embedding_4_6 <- embedding(vino4_6)
embedding_4_7 <- embedding(vino4_7)
embedding_4_8 <- embedding(vino4_8)
embedding_4_9 <- embedding(vino4_9)
embedding_4_10 <- embedding(vino4_10)
embedding_4_11 <- embedding(vino4_11)
embedding_4_12 <- embedding(vino4_12)
embedding_4_13 <- embedding(vino4_13)
embedding_4_14 <- embedding(vino4_14)
embedding_4_15 <- embedding(vino4_15)
embedding_4_16 <- embedding(vino4_16)
embedding_4_17 <- embedding(vino4_17)
embedding_4_18 <- embedding(vino4_18)
embedding_4_19 <- embedding(vino4_19)
embedding_4_20 <- embedding(vino4_20)
embedding_4_21 <- embedding(vino4_21)
embedding_4_22 <- embedding(vino4_22)
embedding_4_23 <- embedding(vino4_23)
embedding_4_24 <- embedding(vino4_24)
embedding_4_25 <- embedding(vino4_25)
embedding_4_26 <- embedding(vino4_26)
embedding_4_27 <- embedding(vino4_27)
embedding_4_28 <- embedding(vino4_28)
embedding_4_29 <- embedding(vino4_29)
embedding_4_30 <- embedding(vino4_30)
embedding_4_31 <- embedding(vino4_31)
embedding_4_32 <- embedding(vino4_32)
embedding_4_33 <- embedding(vino4_33)
embedding_4_34 <- embedding(vino4_34)
embedding_4_35 <- embedding(vino4_35)


embedding_5_5 <- embedding(vino5_5)
embedding_5_6 <- embedding(vino5_6)
embedding_5_7 <- embedding(vino5_7)
embedding_5_8 <- embedding(vino5_8)
embedding_5_9 <- embedding(vino5_9)
embedding_5_10 <- embedding(vino5_10)
embedding_5_11 <- embedding(vino5_11)
embedding_5_12 <- embedding(vino5_12)
embedding_5_13 <- embedding(vino5_13)
embedding_5_14 <- embedding(vino5_14)
embedding_5_15 <- embedding(vino5_15)
embedding_5_16 <- embedding(vino5_16)
embedding_5_17 <- embedding(vino5_17)
embedding_5_18 <- embedding(vino5_18)
embedding_5_19 <- embedding(vino5_19)
embedding_5_20 <- embedding(vino5_20)
embedding_5_21 <- embedding(vino5_21)
embedding_5_22 <- embedding(vino5_22)
embedding_5_23 <- embedding(vino5_23)
embedding_5_24 <- embedding(vino5_24)
embedding_5_25 <- embedding(vino5_25)
embedding_5_26 <- embedding(vino5_26)
embedding_5_27 <- embedding(vino5_27)
embedding_5_28 <- embedding(vino5_28)
embedding_5_29 <- embedding(vino5_29)
embedding_5_30 <- embedding(vino5_30)
embedding_5_31 <- embedding(vino5_31)
embedding_5_32 <- embedding(vino5_32)
embedding_5_33 <- embedding(vino5_33)
embedding_5_34 <- embedding(vino5_34)
embedding_5_35 <- embedding(vino5_35)


k51 <- c(embedding_1_5$var_cum[1],embedding_2_5$var_cum[1],embedding_3_5$var_cum[1],embedding_4_5$var_cum[1],embedding_5_5$var_cum[1])
k52 <- c(embedding_1_5$var_cum[2],embedding_2_5$var_cum[2],embedding_3_5$var_cum[2],embedding_4_5$var_cum[2],embedding_5_5$var_cum[2])
k53 <- c(embedding_1_5$var_cum[3],embedding_2_5$var_cum[3],embedding_3_5$var_cum[3],embedding_4_5$var_cum[3],embedding_5_5$var_cum[3])
k54 <- c(embedding_1_5$var_cum[4],embedding_2_5$var_cum[4],embedding_3_5$var_cum[4],embedding_4_5$var_cum[4],embedding_5_5$var_cum[4])
k55 <- c(embedding_1_5$var_cum[5],embedding_2_5$var_cum[5],embedding_3_5$var_cum[5],embedding_4_5$var_cum[5],embedding_5_5$var_cum[5])
k56 <- c(embedding_1_5$var_cum[6],embedding_2_5$var_cum[6],embedding_3_5$var_cum[6],embedding_4_5$var_cum[6],embedding_5_5$var_cum[6])
k57 <- c(embedding_1_5$var_cum[7],embedding_2_5$var_cum[7],embedding_3_5$var_cum[7],embedding_4_5$var_cum[7],embedding_5_5$var_cum[7])
k58 <- c(embedding_1_5$var_cum[8],embedding_2_5$var_cum[8],embedding_3_5$var_cum[8],embedding_4_5$var_cum[8],embedding_5_5$var_cum[8])
k59 <- c(embedding_1_5$var_cum[9],embedding_2_5$var_cum[9],embedding_3_5$var_cum[9],embedding_4_5$var_cum[9],embedding_5_5$var_cum[9])
k510 <- c(embedding_1_5$var_cum[10],embedding_2_5$var_cum[10],embedding_3_5$var_cum[10],embedding_4_5$var_cum[10],embedding_5_5$var_cum[10])

k5 <- c(mean(k51),mean(k52),mean(k53),mean(k54),mean(k55),mean(k56),mean(k57),
        mean(k58),mean(k59),mean(k510))
s5 <- c(sd(k51),sd(k52),sd(k53),sd(k54),sd(k55),sd(k56),sd(k57),sd(k58),sd(k59),
        sd(k510))

k61 <- c(embedding_1_6$var_cum[1],embedding_2_6$var_cum[1],embedding_3_6$var_cum[1],embedding_4_6$var_cum[1],embedding_5_6$var_cum[1])
k62 <- c(embedding_1_6$var_cum[2],embedding_2_6$var_cum[2],embedding_3_6$var_cum[2],embedding_4_6$var_cum[2],embedding_5_6$var_cum[2])
k63 <- c(embedding_1_6$var_cum[3],embedding_2_6$var_cum[3],embedding_3_6$var_cum[3],embedding_4_6$var_cum[3],embedding_5_6$var_cum[3])
k64 <- c(embedding_1_6$var_cum[4],embedding_2_6$var_cum[4],embedding_3_6$var_cum[4],embedding_4_6$var_cum[4],embedding_5_6$var_cum[4])
k65 <- c(embedding_1_6$var_cum[5],embedding_2_6$var_cum[5],embedding_3_6$var_cum[5],embedding_4_6$var_cum[5],embedding_5_6$var_cum[5])
k66 <- c(embedding_1_6$var_cum[6],embedding_2_6$var_cum[6],embedding_3_6$var_cum[6],embedding_4_6$var_cum[6],embedding_5_6$var_cum[6])
k67 <- c(embedding_1_6$var_cum[7],embedding_2_6$var_cum[7],embedding_3_6$var_cum[7],embedding_4_6$var_cum[7],embedding_5_6$var_cum[7])
k68 <- c(embedding_1_6$var_cum[8],embedding_2_6$var_cum[8],embedding_3_6$var_cum[8],embedding_4_6$var_cum[8],embedding_5_6$var_cum[8])
k69 <- c(embedding_1_6$var_cum[9],embedding_2_6$var_cum[9],embedding_3_6$var_cum[9],embedding_4_6$var_cum[9],embedding_5_6$var_cum[9])
k610 <- c(embedding_1_6$var_cum[10],embedding_2_6$var_cum[10],embedding_3_6$var_cum[10],embedding_4_6$var_cum[10],embedding_5_6$var_cum[10])

k6 <- c(mean(k61),mean(k62),mean(k63),mean(k64),mean(k65),mean(k66),mean(k67),
        mean(k68),mean(k69),mean(k610))
s6 <- c(sd(k61),sd(k62),sd(k63),sd(k64),sd(k65),sd(k66),sd(k67),sd(k68),sd(k69),
        sd(k610))

k71 <- c(embedding_1_7$var_cum[1],embedding_2_7$var_cum[1],embedding_3_7$var_cum[1],embedding_4_7$var_cum[1],embedding_5_7$var_cum[1])
k72 <- c(embedding_1_7$var_cum[2],embedding_2_7$var_cum[2],embedding_3_7$var_cum[2],embedding_4_7$var_cum[2],embedding_5_7$var_cum[2])
k73 <- c(embedding_1_7$var_cum[3],embedding_2_7$var_cum[3],embedding_3_7$var_cum[3],embedding_4_7$var_cum[3],embedding_5_7$var_cum[3])
k74 <- c(embedding_1_7$var_cum[4],embedding_2_7$var_cum[4],embedding_3_7$var_cum[4],embedding_4_7$var_cum[4],embedding_5_7$var_cum[4])
k75 <- c(embedding_1_7$var_cum[5],embedding_2_7$var_cum[5],embedding_3_7$var_cum[5],embedding_4_7$var_cum[5],embedding_5_7$var_cum[5])
k76 <- c(embedding_1_7$var_cum[6],embedding_2_7$var_cum[6],embedding_3_7$var_cum[6],embedding_4_7$var_cum[6],embedding_5_7$var_cum[6])
k77 <- c(embedding_1_7$var_cum[7],embedding_2_7$var_cum[7],embedding_3_7$var_cum[7],embedding_4_7$var_cum[7],embedding_5_7$var_cum[7])
k78 <- c(embedding_1_7$var_cum[8],embedding_2_7$var_cum[8],embedding_3_7$var_cum[8],embedding_4_7$var_cum[8],embedding_5_7$var_cum[8])
k79 <- c(embedding_1_7$var_cum[9],embedding_2_7$var_cum[9],embedding_3_7$var_cum[9],embedding_4_7$var_cum[9],embedding_5_7$var_cum[9])
k710 <- c(embedding_1_7$var_cum[10],embedding_2_7$var_cum[10],embedding_3_7$var_cum[10],embedding_4_7$var_cum[10],embedding_5_7$var_cum[10])

k7 <- c(mean(k71),mean(k72),mean(k73),mean(k74),mean(k75),mean(k76),mean(k77),
        mean(k78),mean(k79),mean(k710))
s7 <- c(sd(k71),sd(k72),sd(k73),sd(k74),sd(k75),sd(k76),sd(k77),sd(k78),sd(k79),
        sd(k710))

k81 <- c(embedding_1_8$var_cum[1],embedding_2_8$var_cum[1],embedding_3_8$var_cum[1],embedding_4_8$var_cum[1],embedding_5_8$var_cum[1])
k82 <- c(embedding_1_8$var_cum[2],embedding_2_8$var_cum[2],embedding_3_8$var_cum[2],embedding_4_8$var_cum[2],embedding_5_8$var_cum[2])
k83 <- c(embedding_1_8$var_cum[3],embedding_2_8$var_cum[3],embedding_3_8$var_cum[3],embedding_4_8$var_cum[3],embedding_5_8$var_cum[3])
k84 <- c(embedding_1_8$var_cum[4],embedding_2_8$var_cum[4],embedding_3_8$var_cum[4],embedding_4_8$var_cum[4],embedding_5_8$var_cum[4])
k85 <- c(embedding_1_8$var_cum[5],embedding_2_8$var_cum[5],embedding_3_8$var_cum[5],embedding_4_8$var_cum[5],embedding_5_8$var_cum[5])
k86 <- c(embedding_1_8$var_cum[6],embedding_2_8$var_cum[6],embedding_3_8$var_cum[6],embedding_4_8$var_cum[6],embedding_5_8$var_cum[6])
k87 <- c(embedding_1_8$var_cum[7],embedding_2_8$var_cum[7],embedding_3_8$var_cum[7],embedding_4_8$var_cum[7],embedding_5_8$var_cum[7])
k88 <- c(embedding_1_8$var_cum[8],embedding_2_8$var_cum[8],embedding_3_8$var_cum[8],embedding_4_8$var_cum[8],embedding_5_8$var_cum[8])
k89 <- c(embedding_1_8$var_cum[9],embedding_2_8$var_cum[9],embedding_3_8$var_cum[9],embedding_4_8$var_cum[9],embedding_5_8$var_cum[9])
k810 <- c(embedding_1_8$var_cum[10],embedding_2_8$var_cum[10],embedding_3_8$var_cum[10],embedding_4_8$var_cum[10],embedding_5_8$var_cum[10])

k8 <- c(mean(k81),mean(k82),mean(k83),mean(k84),mean(k85),mean(k86),mean(k87),
        mean(k88),mean(k89),mean(k810))
s8 <- c(sd(k81),sd(k82),sd(k83),sd(k84),sd(k85),sd(k86),sd(k87),sd(k88),sd(k89),
        sd(k810))

k91 <- c(embedding_1_9$var_cum[1],embedding_2_9$var_cum[1],embedding_3_9$var_cum[1],embedding_4_9$var_cum[1],embedding_5_9$var_cum[1])
k92 <- c(embedding_1_9$var_cum[2],embedding_2_9$var_cum[2],embedding_3_9$var_cum[2],embedding_4_9$var_cum[2],embedding_5_9$var_cum[2])
k93 <- c(embedding_1_9$var_cum[3],embedding_2_9$var_cum[3],embedding_3_9$var_cum[3],embedding_4_9$var_cum[3],embedding_5_9$var_cum[3])
k94 <- c(embedding_1_9$var_cum[4],embedding_2_9$var_cum[4],embedding_3_9$var_cum[4],embedding_4_9$var_cum[4],embedding_5_9$var_cum[4])
k95 <- c(embedding_1_9$var_cum[5],embedding_2_9$var_cum[5],embedding_3_9$var_cum[5],embedding_4_9$var_cum[5],embedding_5_9$var_cum[5])
k96 <- c(embedding_1_9$var_cum[6],embedding_2_9$var_cum[6],embedding_3_9$var_cum[6],embedding_4_9$var_cum[6],embedding_5_9$var_cum[6])
k97 <- c(embedding_1_9$var_cum[7],embedding_2_9$var_cum[7],embedding_3_9$var_cum[7],embedding_4_9$var_cum[7],embedding_5_9$var_cum[7])
k98 <- c(embedding_1_9$var_cum[8],embedding_2_9$var_cum[8],embedding_3_9$var_cum[8],embedding_4_9$var_cum[8],embedding_5_9$var_cum[8])
k99 <- c(embedding_1_9$var_cum[9],embedding_2_9$var_cum[9],embedding_3_9$var_cum[9],embedding_4_9$var_cum[9],embedding_5_9$var_cum[9])
k910 <- c(embedding_1_9$var_cum[10],embedding_2_9$var_cum[10],embedding_3_9$var_cum[10],embedding_4_9$var_cum[10],embedding_5_9$var_cum[10])

k9 <- c(mean(k91),mean(k92),mean(k93),mean(k94),mean(k95),mean(k96),mean(k97),
        mean(k98),mean(k99),mean(k910))
s9 <- c(sd(k91),sd(k92),sd(k93),sd(k94),sd(k95),sd(k96),sd(k97),sd(k98),sd(k99),
        sd(k910))

k101 <- c(embedding_1_10$var_cum[1],embedding_2_10$var_cum[1],embedding_3_10$var_cum[1],embedding_4_10$var_cum[1],embedding_5_10$var_cum[1])
k102 <- c(embedding_1_10$var_cum[2],embedding_2_10$var_cum[2],embedding_3_10$var_cum[2],embedding_4_10$var_cum[2],embedding_5_10$var_cum[2])
k103 <- c(embedding_1_10$var_cum[3],embedding_2_10$var_cum[3],embedding_3_10$var_cum[3],embedding_4_10$var_cum[3],embedding_5_10$var_cum[3])
k104 <- c(embedding_1_10$var_cum[4],embedding_2_10$var_cum[4],embedding_3_10$var_cum[4],embedding_4_10$var_cum[4],embedding_5_10$var_cum[4])
k105 <- c(embedding_1_10$var_cum[5],embedding_2_10$var_cum[5],embedding_3_10$var_cum[5],embedding_4_10$var_cum[5],embedding_5_10$var_cum[5])
k106 <- c(embedding_1_10$var_cum[6],embedding_2_10$var_cum[6],embedding_3_10$var_cum[6],embedding_4_10$var_cum[6],embedding_5_10$var_cum[6])
k107 <- c(embedding_1_10$var_cum[7],embedding_2_10$var_cum[7],embedding_3_10$var_cum[7],embedding_4_10$var_cum[7],embedding_5_10$var_cum[7])
k108 <- c(embedding_1_10$var_cum[8],embedding_2_10$var_cum[8],embedding_3_10$var_cum[8],embedding_4_10$var_cum[8],embedding_5_10$var_cum[8])
k109 <- c(embedding_1_10$var_cum[9],embedding_2_10$var_cum[9],embedding_3_10$var_cum[9],embedding_4_10$var_cum[9],embedding_5_10$var_cum[9])
k1010 <- c(embedding_1_10$var_cum[10],embedding_2_10$var_cum[10],embedding_3_10$var_cum[10],embedding_4_10$var_cum[10],embedding_5_10$var_cum[10])

k10 <- c(mean(k101),mean(k102),mean(k103),mean(k104),mean(k105),mean(k106),mean(k107),
        mean(k108),mean(k109),mean(k1010))
s10 <- c(sd(k101),sd(k102),sd(k103),sd(k104),sd(k105),sd(k106),sd(k107),sd(k108),sd(k109),
        sd(k1010))

k111 <- c(embedding_1_11$var_cum[1],embedding_2_11$var_cum[1],embedding_3_11$var_cum[1],embedding_4_11$var_cum[1],embedding_5_11$var_cum[1])
k112 <- c(embedding_1_11$var_cum[2],embedding_2_11$var_cum[2],embedding_3_11$var_cum[2],embedding_4_11$var_cum[2],embedding_5_11$var_cum[2])
k113 <- c(embedding_1_11$var_cum[3],embedding_2_11$var_cum[3],embedding_3_11$var_cum[3],embedding_4_11$var_cum[3],embedding_5_11$var_cum[3])
k114 <- c(embedding_1_11$var_cum[4],embedding_2_11$var_cum[4],embedding_3_11$var_cum[4],embedding_4_11$var_cum[4],embedding_5_11$var_cum[4])
k115 <- c(embedding_1_11$var_cum[5],embedding_2_11$var_cum[5],embedding_3_11$var_cum[5],embedding_4_11$var_cum[5],embedding_5_11$var_cum[5])
k116 <- c(embedding_1_11$var_cum[6],embedding_2_11$var_cum[6],embedding_3_11$var_cum[6],embedding_4_11$var_cum[6],embedding_5_11$var_cum[6])
k117 <- c(embedding_1_11$var_cum[7],embedding_2_11$var_cum[7],embedding_3_11$var_cum[7],embedding_4_11$var_cum[7],embedding_5_11$var_cum[7])
k118 <- c(embedding_1_11$var_cum[8],embedding_2_11$var_cum[8],embedding_3_11$var_cum[8],embedding_4_11$var_cum[8],embedding_5_11$var_cum[8])
k119 <- c(embedding_1_11$var_cum[9],embedding_2_11$var_cum[9],embedding_3_11$var_cum[9],embedding_4_11$var_cum[9],embedding_5_11$var_cum[9])
k1110 <- c(embedding_1_11$var_cum[10],embedding_2_11$var_cum[10],embedding_3_11$var_cum[10],embedding_4_11$var_cum[10],embedding_5_11$var_cum[10])

k11 <- c(mean(k111),mean(k112),mean(k113),mean(k114),mean(k115),mean(k116),mean(k117),
         mean(k118),mean(k119),mean(k1110))
s11 <- c(sd(k111),sd(k112),sd(k113),sd(k114),sd(k115),sd(k116),sd(k117),sd(k118),sd(k119),
         sd(k1110))

k121 <- c(embedding_1_12$var_cum[1],embedding_2_12$var_cum[1],embedding_3_12$var_cum[1],embedding_4_12$var_cum[1],embedding_5_12$var_cum[1])
k122 <- c(embedding_1_12$var_cum[2],embedding_2_12$var_cum[2],embedding_3_12$var_cum[2],embedding_4_12$var_cum[2],embedding_5_12$var_cum[2])
k123 <- c(embedding_1_12$var_cum[3],embedding_2_12$var_cum[3],embedding_3_12$var_cum[3],embedding_4_12$var_cum[3],embedding_5_12$var_cum[3])
k124 <- c(embedding_1_12$var_cum[4],embedding_2_12$var_cum[4],embedding_3_12$var_cum[4],embedding_4_12$var_cum[4],embedding_5_12$var_cum[4])
k125 <- c(embedding_1_12$var_cum[5],embedding_2_12$var_cum[5],embedding_3_12$var_cum[5],embedding_4_12$var_cum[5],embedding_5_12$var_cum[5])
k126 <- c(embedding_1_12$var_cum[6],embedding_2_12$var_cum[6],embedding_3_12$var_cum[6],embedding_4_12$var_cum[6],embedding_5_12$var_cum[6])
k127 <- c(embedding_1_12$var_cum[7],embedding_2_12$var_cum[7],embedding_3_12$var_cum[7],embedding_4_12$var_cum[7],embedding_5_12$var_cum[7])
k128 <- c(embedding_1_12$var_cum[8],embedding_2_12$var_cum[8],embedding_3_12$var_cum[8],embedding_4_12$var_cum[8],embedding_5_12$var_cum[8])
k129 <- c(embedding_1_12$var_cum[9],embedding_2_12$var_cum[9],embedding_3_12$var_cum[9],embedding_4_12$var_cum[9],embedding_5_12$var_cum[9])
k1210 <- c(embedding_1_12$var_cum[10],embedding_2_12$var_cum[10],embedding_3_12$var_cum[10],embedding_4_12$var_cum[10],embedding_5_12$var_cum[10])

k12 <- c(mean(k121),mean(k122),mean(k123),mean(k124),mean(k125),mean(k126),mean(k127),
         mean(k128),mean(k129),mean(k1210))
s12 <- c(sd(k121),sd(k122),sd(k123),sd(k124),sd(k125),sd(k126),sd(k127),sd(k128),sd(k129),
         sd(k1210))

k131 <- c(embedding_1_13$var_cum[1],embedding_2_13$var_cum[1],embedding_3_13$var_cum[1],embedding_4_13$var_cum[1],embedding_5_13$var_cum[1])
k132 <- c(embedding_1_13$var_cum[2],embedding_2_13$var_cum[2],embedding_3_13$var_cum[2],embedding_4_13$var_cum[2],embedding_5_13$var_cum[2])
k133 <- c(embedding_1_13$var_cum[3],embedding_2_13$var_cum[3],embedding_3_13$var_cum[3],embedding_4_13$var_cum[3],embedding_5_13$var_cum[3])
k134 <- c(embedding_1_13$var_cum[4],embedding_2_13$var_cum[4],embedding_3_13$var_cum[4],embedding_4_13$var_cum[4],embedding_5_13$var_cum[4])
k135 <- c(embedding_1_13$var_cum[5],embedding_2_13$var_cum[5],embedding_3_13$var_cum[5],embedding_4_13$var_cum[5],embedding_5_13$var_cum[5])
k136 <- c(embedding_1_13$var_cum[6],embedding_2_13$var_cum[6],embedding_3_13$var_cum[6],embedding_4_13$var_cum[6],embedding_5_13$var_cum[6])
k137 <- c(embedding_1_13$var_cum[7],embedding_2_13$var_cum[7],embedding_3_13$var_cum[7],embedding_4_13$var_cum[7],embedding_5_13$var_cum[7])
k138 <- c(embedding_1_13$var_cum[8],embedding_2_13$var_cum[8],embedding_3_13$var_cum[8],embedding_4_13$var_cum[8],embedding_5_13$var_cum[8])
k139 <- c(embedding_1_13$var_cum[9],embedding_2_13$var_cum[9],embedding_3_13$var_cum[9],embedding_4_13$var_cum[9],embedding_5_13$var_cum[9])
k1310 <- c(embedding_1_13$var_cum[10],embedding_2_13$var_cum[10],embedding_3_13$var_cum[10],embedding_4_13$var_cum[10],embedding_5_13$var_cum[10])

k13 <- c(mean(k131),mean(k132),mean(k133),mean(k134),mean(k135),mean(k136),mean(k137),
         mean(k138),mean(k139),mean(k1310))
s13 <- c(sd(k131),sd(k132),sd(k133),sd(k134),sd(k135),sd(k136),sd(k137),sd(k138),sd(k139),
         sd(k1310))

k141 <- c(embedding_1_14$var_cum[1],embedding_2_14$var_cum[1],embedding_3_14$var_cum[1],embedding_4_14$var_cum[1],embedding_5_14$var_cum[1])
k142 <- c(embedding_1_14$var_cum[2],embedding_2_14$var_cum[2],embedding_3_14$var_cum[2],embedding_4_14$var_cum[2],embedding_5_14$var_cum[2])
k143 <- c(embedding_1_14$var_cum[3],embedding_2_14$var_cum[3],embedding_3_14$var_cum[3],embedding_4_14$var_cum[3],embedding_5_14$var_cum[3])
k144 <- c(embedding_1_14$var_cum[4],embedding_2_14$var_cum[4],embedding_3_14$var_cum[4],embedding_4_14$var_cum[4],embedding_5_14$var_cum[4])
k145 <- c(embedding_1_14$var_cum[5],embedding_2_14$var_cum[5],embedding_3_14$var_cum[5],embedding_4_14$var_cum[5],embedding_5_14$var_cum[5])
k146 <- c(embedding_1_14$var_cum[6],embedding_2_14$var_cum[6],embedding_3_14$var_cum[6],embedding_4_14$var_cum[6],embedding_5_14$var_cum[6])
k147 <- c(embedding_1_14$var_cum[7],embedding_2_14$var_cum[7],embedding_3_14$var_cum[7],embedding_4_14$var_cum[7],embedding_5_14$var_cum[7])
k148 <- c(embedding_1_14$var_cum[8],embedding_2_14$var_cum[8],embedding_3_14$var_cum[8],embedding_4_14$var_cum[8],embedding_5_14$var_cum[8])
k149 <- c(embedding_1_14$var_cum[9],embedding_2_14$var_cum[9],embedding_3_14$var_cum[9],embedding_4_14$var_cum[9],embedding_5_14$var_cum[9])
k1410 <- c(embedding_1_14$var_cum[10],embedding_2_14$var_cum[10],embedding_3_14$var_cum[10],embedding_4_14$var_cum[10],embedding_5_14$var_cum[10])

k14 <- c(mean(k141),mean(k142),mean(k143),mean(k144),mean(k145),mean(k146),mean(k147),
         mean(k148),mean(k149),mean(k1410))
s14 <- c(sd(k141),sd(k142),sd(k143),sd(k144),sd(k145),sd(k146),sd(k147),sd(k148),sd(k149),
         sd(k1410))

k151 <- c(embedding_1_15$var_cum[1],embedding_2_15$var_cum[1],embedding_3_15$var_cum[1],embedding_4_15$var_cum[1],embedding_5_15$var_cum[1])
k152 <- c(embedding_1_15$var_cum[2],embedding_2_15$var_cum[2],embedding_3_15$var_cum[2],embedding_4_15$var_cum[2],embedding_5_15$var_cum[2])
k153 <- c(embedding_1_15$var_cum[3],embedding_2_15$var_cum[3],embedding_3_15$var_cum[3],embedding_4_15$var_cum[3],embedding_5_15$var_cum[3])
k154 <- c(embedding_1_15$var_cum[4],embedding_2_15$var_cum[4],embedding_3_15$var_cum[4],embedding_4_15$var_cum[4],embedding_5_15$var_cum[4])
k155 <- c(embedding_1_15$var_cum[5],embedding_2_15$var_cum[5],embedding_3_15$var_cum[5],embedding_4_15$var_cum[5],embedding_5_15$var_cum[5])
k156 <- c(embedding_1_15$var_cum[6],embedding_2_15$var_cum[6],embedding_3_15$var_cum[6],embedding_4_15$var_cum[6],embedding_5_15$var_cum[6])
k157 <- c(embedding_1_15$var_cum[7],embedding_2_15$var_cum[7],embedding_3_15$var_cum[7],embedding_4_15$var_cum[7],embedding_5_15$var_cum[7])
k158 <- c(embedding_1_15$var_cum[8],embedding_2_15$var_cum[8],embedding_3_15$var_cum[8],embedding_4_15$var_cum[8],embedding_5_15$var_cum[8])
k159 <- c(embedding_1_15$var_cum[9],embedding_2_15$var_cum[9],embedding_3_15$var_cum[9],embedding_4_15$var_cum[9],embedding_5_15$var_cum[9])
k1510 <- c(embedding_1_15$var_cum[10],embedding_2_15$var_cum[10],embedding_3_15$var_cum[10],embedding_4_15$var_cum[10],embedding_5_15$var_cum[10])

k15 <- c(mean(k151),mean(k152),mean(k153),mean(k154),mean(k155),mean(k156),mean(k157),
         mean(k158),mean(k159),mean(k1510))
s15 <- c(sd(k151),sd(k152),sd(k153),sd(k154),sd(k155),sd(k156),sd(k157),sd(k158),sd(k159),
         sd(k1510))

k161 <- c(embedding_1_16$var_cum[1],embedding_2_16$var_cum[1],embedding_3_16$var_cum[1],embedding_4_16$var_cum[1],embedding_5_16$var_cum[1])
k162 <- c(embedding_1_16$var_cum[2],embedding_2_16$var_cum[2],embedding_3_16$var_cum[2],embedding_4_16$var_cum[2],embedding_5_16$var_cum[2])
k163 <- c(embedding_1_16$var_cum[3],embedding_2_16$var_cum[3],embedding_3_16$var_cum[3],embedding_4_16$var_cum[3],embedding_5_16$var_cum[3])
k164 <- c(embedding_1_16$var_cum[4],embedding_2_16$var_cum[4],embedding_3_16$var_cum[4],embedding_4_16$var_cum[4],embedding_5_16$var_cum[4])
k165 <- c(embedding_1_16$var_cum[5],embedding_2_16$var_cum[5],embedding_3_16$var_cum[5],embedding_4_16$var_cum[5],embedding_5_16$var_cum[5])
k166 <- c(embedding_1_16$var_cum[6],embedding_2_16$var_cum[6],embedding_3_16$var_cum[6],embedding_4_16$var_cum[6],embedding_5_16$var_cum[6])
k167 <- c(embedding_1_16$var_cum[7],embedding_2_16$var_cum[7],embedding_3_16$var_cum[7],embedding_4_16$var_cum[7],embedding_5_16$var_cum[7])
k168 <- c(embedding_1_16$var_cum[8],embedding_2_16$var_cum[8],embedding_3_16$var_cum[8],embedding_4_16$var_cum[8],embedding_5_16$var_cum[8])
k169 <- c(embedding_1_16$var_cum[9],embedding_2_16$var_cum[9],embedding_3_16$var_cum[9],embedding_4_16$var_cum[9],embedding_5_16$var_cum[9])
k1610 <- c(embedding_1_16$var_cum[10],embedding_2_16$var_cum[10],embedding_3_16$var_cum[10],embedding_4_16$var_cum[10],embedding_5_16$var_cum[10])

k16 <- c(mean(k161),mean(k162),mean(k163),mean(k164),mean(k165),mean(k166),mean(k167),
         mean(k168),mean(k169),mean(k1610))
s16 <- c(sd(k161),sd(k162),sd(k163),sd(k164),sd(k165),sd(k166),sd(k167),sd(k168),sd(k169),
         sd(k1610))


means <- list(
  k5  = k5,
  k6  = k6,
  k7  = k7,
  k8  = k8,
  k9  = k9,
  k10 = k10,
  k11 = k11,
  k12 = k12,
  k13 = k13,
  k14 = k14,
  k15 = k15,
  k16 = k16
)

sds <- list(
  k5  = s5,
  k6  = s6,
  k7  = s7,
  k8  = s8,
  k9  = s9,
  k10 = s10,
  k11 = s11,
  k12 = s12,
  k13 = s13,
  k14 = s14,
  k15 = s15,
  k16 = s16
)

ks <- c(5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16)
x  <- 1:10

plot_scree_error <- function(mean, sd, k) {
  ylim <- range(mean - sd, mean + sd)
  
  plot(x, mean, type = "b", pch = 19,
       ylim = ylim,
       xlab = "Componente principale",
       ylab = "Varianza spiegata cumulata (%)",
       main = paste("ISOMAP – Scree plot medio (k =", k, ")"))
  
  arrows(x, mean - sd,
         x, mean + sd,
         angle = 90, code = 3, length = 0.05)
}


par(mfrow = c(4, 3), mar = c(4, 4, 3, 1))

for (i in seq_along(ks)) {
  plot_scree_error(means[[i]], sds[[i]], ks[i])
}


# Dal momento che B ha dimensione (n \times n), anche le matrici degli autovettori
# e degli autovalori hanno dimensione (n \times n); di conseguenza, in aggiunta
# al fatto che B non sia necessariamente semidefinita positiva, può accadere che
# i primi p autovettori - dove p è il numero di variabili del dataset
# originale, che è completamente irrilevante per l'ISOMAP - non cumulino una varianza soddisfacente all'interno dello spazio
# della matrice di Gram. Ciò accade soprattutto quando la dimensionalità intrinseca dei
# dati non è inferiore rispetto al numero di variabili originali.

# Criterio dell'elbow: lavoro con embeddings ottodimensionali (p = 8)

# selezione di k tramite residual variance

rv5 <- rep(0,5)
rv6 <- rep(0,5)
rv7 <- rep(0,5)
rv8 <- rep(0,5)
rv9 <- rep(0,5)
rv10 <- rep(0,5)
rv11 <- rep(0,5)
rv12 <- rep(0,5)
rv13 <- rep(0,5)
rv14 <- rep(0,5)
rv15 <- rep(0,5)
rv16 <- rep(0,5)
rv17 <- rep(0,5)
rv18 <- rep(0,5)
rv19 <- rep(0,5)
rv20 <- rep(0,5)
rv21 <- rep(0,5)
rv22 <- rep(0,5)
rv23 <- rep(0,5)
rv24 <- rep(0,5)
rv25 <- rep(0,5)
rv26 <- rep(0,5)
rv27 <- rep(0,5)
rv28 <- rep(0,5)
rv29 <- rep(0,5)
rv30 <- rep(0,5)
rv31 <- rep(0,5)
rv32 <- rep(0,5)
rv33 <- rep(0,5)
rv34 <- rep(0,5)
rv35 <- rep(0,5)


rv5[1] <- 1-cor(c(as.matrix(dist(embedding_1_5$embeddings_8))), c(as.matrix(vino1_5)))^2
rv5[2] <- 1-cor(c(as.matrix(dist(embedding_2_5$embeddings_8))), c(as.matrix(vino2_5)))^2
rv5[3] <- 1-cor(c(as.matrix(dist(embedding_3_5$embeddings_8))), c(as.matrix(vino3_5)))^2
rv5[4] <- 1-cor(c(as.matrix(dist(embedding_4_5$embeddings_8))), c(as.matrix(vino4_5)))^2
rv5[5] <- 1-cor(c(as.matrix(dist(embedding_5_5$embeddings_8))), c(as.matrix(vino5_5)))^2

rv6[1] <- 1-cor(c(as.matrix(dist(embedding_1_6$embeddings_8))), c(as.matrix(vino1_6)))^2
rv6[2] <- 1-cor(c(as.matrix(dist(embedding_2_6$embeddings_8))), c(as.matrix(vino2_6)))^2
rv6[3] <- 1-cor(c(as.matrix(dist(embedding_3_6$embeddings_8))), c(as.matrix(vino3_6)))^2
rv6[4] <- 1-cor(c(as.matrix(dist(embedding_4_6$embeddings_8))), c(as.matrix(vino4_6)))^2
rv6[5] <- 1-cor(c(as.matrix(dist(embedding_5_6$embeddings_8))), c(as.matrix(vino5_6)))^2

rv7[1] <- 1-cor(c(as.matrix(dist(embedding_1_7$embeddings_8))), c(as.matrix(vino1_7)))^2
rv7[2] <- 1-cor(c(as.matrix(dist(embedding_2_7$embeddings_8))), c(as.matrix(vino2_7)))^2
rv7[3] <- 1-cor(c(as.matrix(dist(embedding_3_7$embeddings_8))), c(as.matrix(vino3_7)))^2
rv7[4] <- 1-cor(c(as.matrix(dist(embedding_4_7$embeddings_8))), c(as.matrix(vino4_7)))^2
rv7[5] <- 1-cor(c(as.matrix(dist(embedding_5_7$embeddings_8))), c(as.matrix(vino5_7)))^2

rv8[1] <- 1-cor(c(as.matrix(dist(embedding_1_8$embeddings_8))), c(as.matrix(vino1_8)))^2
rv8[2] <- 1-cor(c(as.matrix(dist(embedding_2_8$embeddings_8))), c(as.matrix(vino2_8)))^2
rv8[3] <- 1-cor(c(as.matrix(dist(embedding_3_8$embeddings_8))), c(as.matrix(vino3_8)))^2
rv8[4] <- 1-cor(c(as.matrix(dist(embedding_4_8$embeddings_8))), c(as.matrix(vino4_8)))^2
rv8[5] <- 1-cor(c(as.matrix(dist(embedding_5_8$embeddings_8))), c(as.matrix(vino5_8)))^2

rv9[1] <- 1-cor(c(as.matrix(dist(embedding_1_9$embeddings_8))), c(as.matrix(vino1_9)))^2
rv9[2] <- 1-cor(c(as.matrix(dist(embedding_2_9$embeddings_8))), c(as.matrix(vino2_9)))^2
rv9[3] <- 1-cor(c(as.matrix(dist(embedding_3_9$embeddings_8))), c(as.matrix(vino3_9)))^2
rv9[4] <- 1-cor(c(as.matrix(dist(embedding_4_9$embeddings_8))), c(as.matrix(vino4_9)))^2
rv9[5] <- 1-cor(c(as.matrix(dist(embedding_5_9$embeddings_8))), c(as.matrix(vino5_9)))^2

rv10[1] <- 1-cor(c(as.matrix(dist(embedding_1_10$embeddings_8))), c(as.matrix(vino1_10)))^2
rv10[2] <- 1-cor(c(as.matrix(dist(embedding_2_10$embeddings_8))), c(as.matrix(vino2_10)))^2
rv10[3] <- 1-cor(c(as.matrix(dist(embedding_3_10$embeddings_8))), c(as.matrix(vino3_10)))^2
rv10[4] <- 1-cor(c(as.matrix(dist(embedding_4_10$embeddings_8))), c(as.matrix(vino4_10)))^2
rv10[5] <- 1-cor(c(as.matrix(dist(embedding_5_10$embeddings_8))), c(as.matrix(vino5_10)))^2

rv11[1] <- 1-cor(c(as.matrix(dist(embedding_1_11$embeddings_8))), c(as.matrix(vino1_11)))^2
rv11[2] <- 1-cor(c(as.matrix(dist(embedding_2_11$embeddings_8))), c(as.matrix(vino2_11)))^2
rv11[3] <- 1-cor(c(as.matrix(dist(embedding_3_11$embeddings_8))), c(as.matrix(vino3_11)))^2
rv11[4] <- 1-cor(c(as.matrix(dist(embedding_4_11$embeddings_8))), c(as.matrix(vino4_11)))^2
rv11[5] <- 1-cor(c(as.matrix(dist(embedding_5_11$embeddings_8))), c(as.matrix(vino5_11)))^2

rv12[1] <- 1-cor(c(as.matrix(dist(embedding_1_12$embeddings_8))), c(as.matrix(vino1_12)))^2
rv12[2] <- 1-cor(c(as.matrix(dist(embedding_2_12$embeddings_8))), c(as.matrix(vino2_12)))^2
rv12[3] <- 1-cor(c(as.matrix(dist(embedding_3_12$embeddings_8))), c(as.matrix(vino3_12)))^2
rv12[4] <- 1-cor(c(as.matrix(dist(embedding_4_12$embeddings_8))), c(as.matrix(vino4_12)))^2
rv12[5] <- 1-cor(c(as.matrix(dist(embedding_5_12$embeddings_8))), c(as.matrix(vino5_12)))^2

rv13[1] <- 1-cor(c(as.matrix(dist(embedding_1_13$embeddings_8))), c(as.matrix(vino1_13)))^2
rv13[2] <- 1-cor(c(as.matrix(dist(embedding_2_13$embeddings_8))), c(as.matrix(vino2_13)))^2
rv13[3] <- 1-cor(c(as.matrix(dist(embedding_3_13$embeddings_8))), c(as.matrix(vino3_13)))^2
rv13[4] <- 1-cor(c(as.matrix(dist(embedding_4_13$embeddings_8))), c(as.matrix(vino4_13)))^2
rv13[5] <- 1-cor(c(as.matrix(dist(embedding_5_13$embeddings_8))), c(as.matrix(vino5_13)))^2

rv14[1] <- 1-cor(c(as.matrix(dist(embedding_1_14$embeddings_8))), c(as.matrix(vino1_14)))^2
rv14[2] <- 1-cor(c(as.matrix(dist(embedding_2_14$embeddings_8))), c(as.matrix(vino2_14)))^2
rv14[3] <- 1-cor(c(as.matrix(dist(embedding_3_14$embeddings_8))), c(as.matrix(vino3_14)))^2
rv14[4] <- 1-cor(c(as.matrix(dist(embedding_4_14$embeddings_8))), c(as.matrix(vino4_14)))^2
rv14[5] <- 1-cor(c(as.matrix(dist(embedding_5_14$embeddings_8))), c(as.matrix(vino5_14)))^2

rv15[1] <- 1-cor(c(as.matrix(dist(embedding_1_15$embeddings_8))), c(as.matrix(vino1_15)))^2
rv15[2] <- 1-cor(c(as.matrix(dist(embedding_2_15$embeddings_8))), c(as.matrix(vino2_15)))^2
rv15[3] <- 1-cor(c(as.matrix(dist(embedding_3_15$embeddings_8))), c(as.matrix(vino3_15)))^2
rv15[4] <- 1-cor(c(as.matrix(dist(embedding_4_15$embeddings_8))), c(as.matrix(vino4_15)))^2
rv15[5] <- 1-cor(c(as.matrix(dist(embedding_5_15$embeddings_8))), c(as.matrix(vino5_15)))^2

rv16[1] <- 1-cor(c(as.matrix(dist(embedding_1_16$embeddings_8))), c(as.matrix(vino1_16)))^2
rv16[2] <- 1-cor(c(as.matrix(dist(embedding_2_16$embeddings_8))), c(as.matrix(vino2_16)))^2
rv16[3] <- 1-cor(c(as.matrix(dist(embedding_3_16$embeddings_8))), c(as.matrix(vino3_16)))^2
rv16[4] <- 1-cor(c(as.matrix(dist(embedding_4_16$embeddings_8))), c(as.matrix(vino4_16)))^2
rv16[5] <- 1-cor(c(as.matrix(dist(embedding_5_16$embeddings_8))), c(as.matrix(vino5_16)))^2

rv17[1] <- 1-cor(c(as.matrix(dist(embedding_1_17$embeddings_8))), c(as.matrix(vino1_17)))^2
rv17[2] <- 1-cor(c(as.matrix(dist(embedding_2_17$embeddings_8))), c(as.matrix(vino2_17)))^2
rv17[3] <- 1-cor(c(as.matrix(dist(embedding_3_17$embeddings_8))), c(as.matrix(vino3_17)))^2
rv17[4] <- 1-cor(c(as.matrix(dist(embedding_4_17$embeddings_8))), c(as.matrix(vino4_17)))^2
rv17[5] <- 1-cor(c(as.matrix(dist(embedding_5_17$embeddings_8))), c(as.matrix(vino5_17)))^2

rv18[1] <- 1-cor(c(as.matrix(dist(embedding_1_18$embeddings_8))), c(as.matrix(vino1_18)))^2
rv18[2] <- 1-cor(c(as.matrix(dist(embedding_2_18$embeddings_8))), c(as.matrix(vino2_18)))^2
rv18[3] <- 1-cor(c(as.matrix(dist(embedding_3_18$embeddings_8))), c(as.matrix(vino3_18)))^2
rv18[4] <- 1-cor(c(as.matrix(dist(embedding_4_18$embeddings_8))), c(as.matrix(vino4_18)))^2
rv18[5] <- 1-cor(c(as.matrix(dist(embedding_5_18$embeddings_8))), c(as.matrix(vino5_18)))^2

rv19[1] <- 1-cor(c(as.matrix(dist(embedding_1_19$embeddings_8))), c(as.matrix(vino1_19)))^2
rv19[2] <- 1-cor(c(as.matrix(dist(embedding_2_19$embeddings_8))), c(as.matrix(vino2_19)))^2
rv19[3] <- 1-cor(c(as.matrix(dist(embedding_3_19$embeddings_8))), c(as.matrix(vino3_19)))^2
rv19[4] <- 1-cor(c(as.matrix(dist(embedding_4_19$embeddings_8))), c(as.matrix(vino4_19)))^2
rv19[5] <- 1-cor(c(as.matrix(dist(embedding_5_19$embeddings_8))), c(as.matrix(vino5_19)))^2

rv20[1] <- 1-cor(c(as.matrix(dist(embedding_1_20$embeddings_8))), c(as.matrix(vino1_20)))^2
rv20[2] <- 1-cor(c(as.matrix(dist(embedding_2_20$embeddings_8))), c(as.matrix(vino2_20)))^2
rv20[3] <- 1-cor(c(as.matrix(dist(embedding_3_20$embeddings_8))), c(as.matrix(vino3_20)))^2
rv20[4] <- 1-cor(c(as.matrix(dist(embedding_4_20$embeddings_8))), c(as.matrix(vino4_20)))^2
rv20[5] <- 1-cor(c(as.matrix(dist(embedding_5_20$embeddings_8))), c(as.matrix(vino5_20)))^2

rv21[1] <- 1-cor(c(as.matrix(dist(embedding_1_21$embeddings_8))), c(as.matrix(vino1_21)))^2
rv21[2] <- 1-cor(c(as.matrix(dist(embedding_2_21$embeddings_8))), c(as.matrix(vino2_21)))^2
rv21[3] <- 1-cor(c(as.matrix(dist(embedding_3_21$embeddings_8))), c(as.matrix(vino3_21)))^2
rv21[4] <- 1-cor(c(as.matrix(dist(embedding_4_21$embeddings_8))), c(as.matrix(vino4_21)))^2
rv21[5] <- 1-cor(c(as.matrix(dist(embedding_5_21$embeddings_8))), c(as.matrix(vino5_21)))^2

rv22[1] <- 1-cor(c(as.matrix(dist(embedding_1_22$embeddings_8))), c(as.matrix(vino1_22)))^2
rv22[2] <- 1-cor(c(as.matrix(dist(embedding_2_22$embeddings_8))), c(as.matrix(vino2_22)))^2
rv22[3] <- 1-cor(c(as.matrix(dist(embedding_3_22$embeddings_8))), c(as.matrix(vino3_22)))^2
rv22[4] <- 1-cor(c(as.matrix(dist(embedding_4_22$embeddings_8))), c(as.matrix(vino4_22)))^2
rv22[5] <- 1-cor(c(as.matrix(dist(embedding_5_22$embeddings_8))), c(as.matrix(vino5_22)))^2

rv23[1] <- 1-cor(c(as.matrix(dist(embedding_1_23$embeddings_8))), c(as.matrix(vino1_23)))^2
rv23[2] <- 1-cor(c(as.matrix(dist(embedding_2_23$embeddings_8))), c(as.matrix(vino2_23)))^2
rv23[3] <- 1-cor(c(as.matrix(dist(embedding_3_23$embeddings_8))), c(as.matrix(vino3_23)))^2
rv23[4] <- 1-cor(c(as.matrix(dist(embedding_4_23$embeddings_8))), c(as.matrix(vino4_23)))^2
rv23[5] <- 1-cor(c(as.matrix(dist(embedding_5_23$embeddings_8))), c(as.matrix(vino5_23)))^2

rv24[1] <- 1-cor(c(as.matrix(dist(embedding_1_24$embeddings_8))), c(as.matrix(vino1_24)))^2
rv24[2] <- 1-cor(c(as.matrix(dist(embedding_2_24$embeddings_8))), c(as.matrix(vino2_24)))^2
rv24[3] <- 1-cor(c(as.matrix(dist(embedding_3_24$embeddings_8))), c(as.matrix(vino3_24)))^2
rv24[4] <- 1-cor(c(as.matrix(dist(embedding_4_24$embeddings_8))), c(as.matrix(vino4_24)))^2
rv24[5] <- 1-cor(c(as.matrix(dist(embedding_5_24$embeddings_8))), c(as.matrix(vino5_24)))^2

rv25[1] <- 1-cor(c(as.matrix(dist(embedding_1_25$embeddings_8))), c(as.matrix(vino1_25)))^2
rv25[2] <- 1-cor(c(as.matrix(dist(embedding_2_25$embeddings_8))), c(as.matrix(vino2_25)))^2
rv25[3] <- 1-cor(c(as.matrix(dist(embedding_3_25$embeddings_8))), c(as.matrix(vino3_25)))^2
rv25[4] <- 1-cor(c(as.matrix(dist(embedding_4_25$embeddings_8))), c(as.matrix(vino4_25)))^2
rv25[5] <- 1-cor(c(as.matrix(dist(embedding_5_25$embeddings_8))), c(as.matrix(vino5_25)))^2

rv26[1] <- 1-cor(c(as.matrix(dist(embedding_1_26$embeddings_8))), c(as.matrix(vino1_26)))^2
rv26[2] <- 1-cor(c(as.matrix(dist(embedding_2_26$embeddings_8))), c(as.matrix(vino2_26)))^2
rv26[3] <- 1-cor(c(as.matrix(dist(embedding_3_26$embeddings_8))), c(as.matrix(vino3_26)))^2
rv26[4] <- 1-cor(c(as.matrix(dist(embedding_4_26$embeddings_8))), c(as.matrix(vino4_26)))^2
rv26[5] <- 1-cor(c(as.matrix(dist(embedding_5_26$embeddings_8))), c(as.matrix(vino5_26)))^2

rv27[1] <- 1-cor(c(as.matrix(dist(embedding_1_27$embeddings_8))), c(as.matrix(vino1_27)))^2
rv27[2] <- 1-cor(c(as.matrix(dist(embedding_2_27$embeddings_8))), c(as.matrix(vino2_27)))^2
rv27[3] <- 1-cor(c(as.matrix(dist(embedding_3_27$embeddings_8))), c(as.matrix(vino3_27)))^2
rv27[4] <- 1-cor(c(as.matrix(dist(embedding_4_27$embeddings_8))), c(as.matrix(vino4_27)))^2
rv27[5] <- 1-cor(c(as.matrix(dist(embedding_5_27$embeddings_8))), c(as.matrix(vino5_27)))^2

rv28[1] <- 1-cor(c(as.matrix(dist(embedding_1_28$embeddings_8))), c(as.matrix(vino1_28)))^2
rv28[2] <- 1-cor(c(as.matrix(dist(embedding_2_28$embeddings_8))), c(as.matrix(vino2_28)))^2
rv28[3] <- 1-cor(c(as.matrix(dist(embedding_3_28$embeddings_8))), c(as.matrix(vino3_28)))^2
rv28[4] <- 1-cor(c(as.matrix(dist(embedding_4_28$embeddings_8))), c(as.matrix(vino4_28)))^2
rv28[5] <- 1-cor(c(as.matrix(dist(embedding_5_28$embeddings_8))), c(as.matrix(vino5_28)))^2

rv29[1] <- 1-cor(c(as.matrix(dist(embedding_1_29$embeddings_8))), c(as.matrix(vino1_29)))^2
rv29[2] <- 1-cor(c(as.matrix(dist(embedding_2_29$embeddings_8))), c(as.matrix(vino2_29)))^2
rv29[3] <- 1-cor(c(as.matrix(dist(embedding_3_29$embeddings_8))), c(as.matrix(vino3_29)))^2
rv29[4] <- 1-cor(c(as.matrix(dist(embedding_4_29$embeddings_8))), c(as.matrix(vino4_29)))^2
rv29[5] <- 1-cor(c(as.matrix(dist(embedding_5_29$embeddings_8))), c(as.matrix(vino5_29)))^2

rv30[1] <- 1-cor(c(as.matrix(dist(embedding_1_30$embeddings_8))), c(as.matrix(vino1_30)))^2
rv30[2] <- 1-cor(c(as.matrix(dist(embedding_2_30$embeddings_8))), c(as.matrix(vino2_30)))^2
rv30[3] <- 1-cor(c(as.matrix(dist(embedding_3_30$embeddings_8))), c(as.matrix(vino3_30)))^2
rv30[4] <- 1-cor(c(as.matrix(dist(embedding_4_30$embeddings_8))), c(as.matrix(vino4_30)))^2
rv30[5] <- 1-cor(c(as.matrix(dist(embedding_5_30$embeddings_8))), c(as.matrix(vino5_30)))^2

rv31[1] <- 1-cor(c(as.matrix(dist(embedding_1_31$embeddings_8))), c(as.matrix(vino1_31)))^2
rv31[2] <- 1-cor(c(as.matrix(dist(embedding_2_31$embeddings_8))), c(as.matrix(vino2_31)))^2
rv31[3] <- 1-cor(c(as.matrix(dist(embedding_3_31$embeddings_8))), c(as.matrix(vino3_31)))^2
rv31[4] <- 1-cor(c(as.matrix(dist(embedding_4_31$embeddings_8))), c(as.matrix(vino4_31)))^2
rv31[5] <- 1-cor(c(as.matrix(dist(embedding_5_31$embeddings_8))), c(as.matrix(vino5_31)))^2

rv32[1] <- 1-cor(c(as.matrix(dist(embedding_1_32$embeddings_8))), c(as.matrix(vino1_32)))^2
rv32[2] <- 1-cor(c(as.matrix(dist(embedding_2_32$embeddings_8))), c(as.matrix(vino2_32)))^2
rv32[3] <- 1-cor(c(as.matrix(dist(embedding_3_32$embeddings_8))), c(as.matrix(vino3_32)))^2
rv32[4] <- 1-cor(c(as.matrix(dist(embedding_4_32$embeddings_8))), c(as.matrix(vino4_32)))^2
rv32[5] <- 1-cor(c(as.matrix(dist(embedding_5_32$embeddings_8))), c(as.matrix(vino5_32)))^2

rv33[1] <- 1-cor(c(as.matrix(dist(embedding_1_33$embeddings_8))), c(as.matrix(vino1_33)))^2
rv33[2] <- 1-cor(c(as.matrix(dist(embedding_2_33$embeddings_8))), c(as.matrix(vino2_33)))^2
rv33[3] <- 1-cor(c(as.matrix(dist(embedding_3_33$embeddings_8))), c(as.matrix(vino3_33)))^2
rv33[4] <- 1-cor(c(as.matrix(dist(embedding_4_33$embeddings_8))), c(as.matrix(vino4_33)))^2
rv33[5] <- 1-cor(c(as.matrix(dist(embedding_5_33$embeddings_8))), c(as.matrix(vino5_33)))^2

rv34[1] <- 1-cor(c(as.matrix(dist(embedding_1_34$embeddings_8))), c(as.matrix(vino1_34)))^2
rv34[2] <- 1-cor(c(as.matrix(dist(embedding_2_34$embeddings_8))), c(as.matrix(vino2_34)))^2
rv34[3] <- 1-cor(c(as.matrix(dist(embedding_3_34$embeddings_8))), c(as.matrix(vino3_34)))^2
rv34[4] <- 1-cor(c(as.matrix(dist(embedding_4_34$embeddings_8))), c(as.matrix(vino4_34)))^2
rv34[5] <- 1-cor(c(as.matrix(dist(embedding_5_34$embeddings_8))), c(as.matrix(vino5_34)))^2

rv35[1] <- 1-cor(c(as.matrix(dist(embedding_1_35$embeddings_8))), c(as.matrix(vino1_35)))^2
rv35[2] <- 1-cor(c(as.matrix(dist(embedding_2_35$embeddings_8))), c(as.matrix(vino2_35)))^2
rv35[3] <- 1-cor(c(as.matrix(dist(embedding_3_35$embeddings_8))), c(as.matrix(vino3_35)))^2
rv35[4] <- 1-cor(c(as.matrix(dist(embedding_4_35$embeddings_8))), c(as.matrix(vino4_35)))^2
rv35[5] <- 1-cor(c(as.matrix(dist(embedding_5_35$embeddings_8))), c(as.matrix(vino5_35)))^2

medie_rv <- c(mean(rv5),mean(rv6),mean(rv7),mean(rv8),mean(rv9),mean(rv10),
              mean(rv11),mean(rv12),mean(rv13),mean(rv14),mean(rv15),mean(rv16),
              mean(rv17),mean(rv18),mean(rv19),mean(rv20),mean(rv21),mean(rv22),
              mean(rv23),mean(rv24),mean(rv25),mean(rv26),
              mean(rv27),mean(rv28),mean(rv29),mean(rv30),mean(rv31),mean(rv32),
              mean(rv33),mean(rv34),mean(rv35))
sd_rv <- c(sd(rv5),sd(rv6),sd(rv7),sd(rv8),sd(rv9),sd(rv10),sd(rv11),sd(rv12),
           sd(rv13),sd(rv14),sd(rv15),sd(rv16),sd(rv17),sd(rv18),sd(rv19),
           sd(rv20),sd(rv21),sd(rv22),sd(rv23),sd(rv24),sd(rv25),sd(rv26),sd(rv27),sd(rv28),sd(rv29),
           sd(rv30),sd(rv31),sd(rv32),sd(rv33),sd(rv34),sd(rv35))

plot_rv_error <- function(mean, sd) {
  ylim <- range(mean - sd, mean + sd)
  
  plot(c(5:35), mean, type = "b", pch = 19,
       ylim = ylim,
       xlab = "k",
       ylab = "Varianza residua")
  
  arrows(c(5:35), mean - sd,
         c(5:35), mean + sd,
         angle = 90, code = 3, length = 0.05)
}

par(mfrow=c(1,1))
plot_rv_error(medie_rv, sd_rv)

# k che minimizza la varianza residua = 35

# Confronto con PCA

medie_pca <- c(27.6,22.72,14.16,8.84,6.56,5.54,4.78,4.44,3.04,2.04)
sd_pca <- c(0.3937004,0.3271085,0.1341641,0.427785,0.2073644,0.05477226,0.1643168,0.1516575,0.08944272,0.05477226)

plot_pca_error <- function(mean, sd) {
  ylim <- range(mean - sd, mean + sd)
  
  plot(c(1:10), mean, type = "b", pch = 19,
       ylim = ylim,
       xlab = "Componente Principale",
       ylab = "Varianza spiegata (%)")
  
  arrows(c(1:10), mean - sd,
         c(1:10), mean + sd,
         angle = 90, code = 3, length = 0.05)
}

plot_pca_error(medie_pca, sd_pca)



library(SMFilter)

# ricorda: p = 8, k = 35

# considerazione: lavorare con embedding 8-dimensionali implica salvare una matrice
# di dimensioni (n \times 8), il che significa, se n=1300, che devo salvare in memoria
# 1300*8=10400 unità. Lavorare invece sulle prime 8 Componenti Principali della PCA
# implica salvare in memoria le prime 8 colonne della matrice degli scores
# (quindi, 1300 \times 8 elementi) e le prime 8 righe della matrice dei loadings
# trasposta (quindi, 8 \times 11 elementi, dove 11 è il numero di variabili del wine dataset),
# per un totale di 8*(1300+11) = 10488 elementi.

# Sebbene gli embeddings rappresentino un aspetto differente della distribuzione
# dei dati, essendo il loro spazio quello che meglio approssima le distanze
# geodetiche stimate, rispetto a quello dato dalla PCA, che invece ci consente
# di meglio approssimare le osservazioni nello spazio delle features tramite una
# matrice di rango inferiore, l'ideale è quello di mettere a confronto
# i due metodi di riduzione della dimensionalità sulla base del numero di elementi conservati
# in memoria. Per cui, si ritiene opportuno confrontare la PCA e l'ISOMAP
# sui cinque campionamenti del wine dataset mantenendo quanto più simile possibile
# il numero di elementi salvati in memoria. Sulla base della selezione di k e p
# svolte nei punti precedenti, per l'ISOMAP scegliamo k = 16 e p = 8, mentre
# per la PCA scegliamo di lavorare con le prime 8 componenti principali.

# Il confronto avverrà tramite il calcolo della distanza di Frobenius tra
# la matrice delle distanze originali (geodetiche stimate ed euclidee rispettivamente)
# e la matrice delle distanze euclidee nello spazio embedding.

a1 <- sqrt(FDist2(as.matrix(dist(embedding_1_35$embeddings_8)), as.matrix(vino1_35)))
a2 <- sqrt(FDist2(as.matrix(vino_euc_1), as.matrix(dist(comprinc_vino1$scores[,1:8]%*%t(comprinc_vino1$loadings[,1:8])))))

b1 <- sqrt(FDist2(as.matrix(dist(embedding_2_35$embeddings_8)), as.matrix(vino2_35)))
b2 <- sqrt(FDist2(as.matrix(vino_euc_2), as.matrix(dist(comprinc_vino2$scores[,1:8]%*%t(comprinc_vino2$loadings[,1:8])))))

c1 <- sqrt(FDist2(as.matrix(dist(embedding_3_35$embeddings_8)), as.matrix(vino3_35)))
c2 <- sqrt(FDist2(as.matrix(vino_euc_3), as.matrix(dist(comprinc_vino3$scores[,1:8]%*%t(comprinc_vino3$loadings[,1:8])))))

d1 <- sqrt(FDist2(as.matrix(dist(embedding_4_35$embeddings_8)), as.matrix(vino4_35)))
d2 <- sqrt(FDist2(as.matrix(vino_euc_4), as.matrix(dist(comprinc_vino4$scores[,1:8]%*%t(comprinc_vino4$loadings[,1:8])))))

e1 <- sqrt(FDist2(as.matrix(dist(embedding_5_35$embeddings_8)), as.matrix(vino5_35)))
e2 <- sqrt(FDist2(as.matrix(vino_euc_5), as.matrix(dist(comprinc_vino5$scores[,1:8]%*%t(comprinc_vino5$loadings[,1:8])))))

confr_isomap <- c(mean(a1,b1,c1,d1,e1),sd(c(a1,b1,c1,d1,e1)))
confr_pca <- c(mean(a2,b2,c2,d2,e2),sd(c(a2,b2,c2,d2,e2)))

confr_isomap # media = 607.14710, sd = 29.22176
confr_pca # media = 196.35921, sd = 12.94666


stress_kruskal <- function(delta, Y) {
  # delta: oggetto dist o matrice delle distanze target
  # Y: embedding (n x p)
  
  if (inherits(delta, "dist")) {
    delta <- as.matrix(delta)
  }
  
  dY <- as.matrix(dist(Y))
  
  num <- sum((dY - delta)^2) / 2
  den <- sum(delta^2) / 2
  
  sqrt(num / den)
}



stress_iso_1 <- stress_kruskal(vino1_35, embedding_1_35$embeddings_8)
stress_iso_2 <- stress_kruskal(vino2_35, embedding_2_35$embeddings_8)
stress_iso_3 <- stress_kruskal(vino3_35, embedding_3_35$embeddings_8)
stress_iso_4 <- stress_kruskal(vino4_35, embedding_4_35$embeddings_8)
stress_iso_5 <- stress_kruskal(vino5_35, embedding_5_35$embeddings_8)

stress_pca_1 <- stress_kruskal(
  vino_euc_1,
  comprinc_vino1$scores[, 1:8]
)

stress_pca_2 <- stress_kruskal(
  vino_euc_2,
  comprinc_vino2$scores[, 1:8]
)

stress_pca_3 <- stress_kruskal(
  vino_euc_3,
  comprinc_vino3$scores[, 1:8]
)

stress_pca_4 <- stress_kruskal(
  vino_euc_4,
  comprinc_vino4$scores[, 1:8]
)

stress_pca_5 <- stress_kruskal(
  vino_euc_5,
  comprinc_vino5$scores[, 1:8]
)



mean(stress_iso_1, stress_iso_2, stress_iso_3, stress_iso_4, stress_iso_5)
sd(c(stress_iso_1, stress_iso_2, stress_iso_3, stress_iso_4, stress_iso_5))

mean(stress_pca_1, stress_pca_2, stress_pca_3, stress_pca_4, stress_pca_5)
sd(c(stress_pca_1, stress_pca_2, stress_pca_3, stress_pca_4, stress_pca_5))

#ISOMAP: media: 0.07348012, sd: 0.003198779
#PCA: media: 0.04862178, sd: 0.002098427

# In questo caso, stanti le scelte di p e k precedentemente discusse, a
# parità di costo in termini di memoria, possiamo
# asserire come la PCA presenti una minor distorsione delle distanze euclidee
# nello spazio delle features rispetto a quella apportata dall'ISOMAP
# nei confronti delle distanze geodetiche approssimate.


# parte trustworthiness

trustworthiness <- function(X, Y, k = 10) {
  # X = dati originali (n x p)
  # Y = embedding (n x d)
  # k = numero di vicini
  
  n <- nrow(X)
  
  # Distanze
  Dx <- as.matrix(dist(X))
  Dy <- as.matrix(dist(Y))
  
  # Rank delle distanze
  Rx <- apply(Dx, 1, rank, ties.method = "average")
  Ry <- apply(Dy, 1, rank, ties.method = "average")
  
  t_sum <- 0
  
  for (i in 1:n) {
    
    # k vicini nello spazio embedding
    neighbors_Y <- order(Dy[i, ])[2:(k+1)]
    
    # k vicini nello spazio originale
    neighbors_X <- order(Dx[i, ])[2:(k+1)]
    
    # punti che sono vicini in Y ma non in X
    U <- setdiff(neighbors_Y, neighbors_X)
    
    if (length(U) > 0) {
      t_sum <- t_sum + sum(Rx[i, U] - k)
    }
  }
  
  T <- 1 - (2 / (n * k * (2*n - 3*k - 1))) * t_sum
  
  return(T)
}

trust_1_pca <- trustworthiness(vinone_1, comprinc_vino1$scores[,1:8],45)
trust_2_pca <- trustworthiness(vinone_2, comprinc_vino2$scores[,1:8],45)
trust_3_pca <- trustworthiness(vinone_3, comprinc_vino3$scores[,1:8],45)
trust_4_pca <- trustworthiness(vinone_4, comprinc_vino4$scores[,1:8],45)
trust_5_pca <- trustworthiness(vinone_5, comprinc_vino5$scores[,1:8],45)

trust_1_isomap <- trustworthiness(as.matrix(vino1_35), embedding_1_35$embeddings_8,45)
trust_2_isomap <- trustworthiness(as.matrix(vino2_35), embedding_2_35$embeddings_8,45)
trust_3_isomap <- trustworthiness(as.matrix(vino3_35), embedding_3_35$embeddings_8,45)
trust_4_isomap <- trustworthiness(as.matrix(vino4_35), embedding_4_35$embeddings_8,45)
trust_5_isomap <- trustworthiness(as.matrix(vino5_35), embedding_5_35$embeddings_8,45)

mean(c(trust_1_pca,trust_2_pca,trust_3_pca,trust_4_pca,trust_5_pca)) #0.9879611
sd(c(trust_1_pca,trust_2_pca,trust_3_pca,trust_4_pca,trust_5_pca)) #0.001201098

mean(c(trust_1_isomap,trust_2_isomap,trust_3_isomap,trust_4_isomap,trust_5_isomap)) #0.9541829
sd(c(trust_1_isomap,trust_2_isomap,trust_3_isomap,trust_4_isomap,trust_5_isomap)) #0.002270033

library(cluster)

# CLUSTERING
embedding_pca_1 <- comprinc_vino1$scores[,1:8]%*%t(comprinc_vino1$loadings[,1:8])
embedding_pca_2 <- comprinc_vino2$scores[,1:8]%*%t(comprinc_vino2$loadings[,1:8])
embedding_pca_3 <- comprinc_vino3$scores[,1:8]%*%t(comprinc_vino3$loadings[,1:8])
embedding_pca_4 <- comprinc_vino4$scores[,1:8]%*%t(comprinc_vino4$loadings[,1:8])
embedding_pca_5 <- comprinc_vino5$scores[,1:8]%*%t(comprinc_vino5$loadings[,1:8])

clustering_pca_1_2 <- pam(embedding_pca_1, 2)
clustering_pca_1_3 <- pam(embedding_pca_1, 3)
clustering_pca_1_4 <- pam(embedding_pca_1, 4)
clustering_pca_1_5 <- pam(embedding_pca_1, 5)
clustering_pca_1_6 <- pam(embedding_pca_1, 6)
clustering_pca_1_7 <- pam(embedding_pca_1, 7)
clustering_pca_1_8 <- pam(embedding_pca_1, 8)
clustering_pca_1_9 <- pam(embedding_pca_1, 9)
clustering_pca_1_10 <- pam(embedding_pca_1, 10)

clustering_pca_2_2 <- pam(embedding_pca_2, 2)
clustering_pca_2_3 <- pam(embedding_pca_2, 3)
clustering_pca_2_4 <- pam(embedding_pca_2, 4)
clustering_pca_2_5 <- pam(embedding_pca_2, 5)
clustering_pca_2_6 <- pam(embedding_pca_2, 6)
clustering_pca_2_7 <- pam(embedding_pca_2, 7)
clustering_pca_2_8 <- pam(embedding_pca_2, 8)
clustering_pca_2_9 <- pam(embedding_pca_2, 9)
clustering_pca_2_10 <- pam(embedding_pca_2, 10)

clustering_pca_3_2 <- pam(embedding_pca_3, 2)
clustering_pca_3_3 <- pam(embedding_pca_3, 3)
clustering_pca_3_4 <- pam(embedding_pca_3, 4)
clustering_pca_3_5 <- pam(embedding_pca_3, 5)
clustering_pca_3_6 <- pam(embedding_pca_3, 6)
clustering_pca_3_7 <- pam(embedding_pca_3, 7)
clustering_pca_3_8 <- pam(embedding_pca_3, 8)
clustering_pca_3_9 <- pam(embedding_pca_3, 9)
clustering_pca_3_10 <- pam(embedding_pca_3, 10)

clustering_pca_4_2 <- pam(embedding_pca_4, 2)
clustering_pca_4_3 <- pam(embedding_pca_4, 3)
clustering_pca_4_4 <- pam(embedding_pca_4, 4)
clustering_pca_4_5 <- pam(embedding_pca_4, 5)
clustering_pca_4_6 <- pam(embedding_pca_4, 6)
clustering_pca_4_7 <- pam(embedding_pca_4, 7)
clustering_pca_4_8 <- pam(embedding_pca_4, 8)
clustering_pca_4_9 <- pam(embedding_pca_4, 9)
clustering_pca_4_10 <- pam(embedding_pca_4, 10)


clustering_pca_5_2 <- pam(embedding_pca_5, 2)
clustering_pca_5_3 <- pam(embedding_pca_5, 3)
clustering_pca_5_4 <- pam(embedding_pca_5, 4)
clustering_pca_5_5 <- pam(embedding_pca_5, 5)
clustering_pca_5_6 <- pam(embedding_pca_5, 6)
clustering_pca_5_7 <- pam(embedding_pca_5, 7)
clustering_pca_5_8 <- pam(embedding_pca_5, 8)
clustering_pca_5_9 <- pam(embedding_pca_5, 9)
clustering_pca_5_10 <- pam(embedding_pca_5, 10)


# chc

library(fpc)


pca1 <- c(cluster.stats(vino_euc_1, clustering_pca_1_2$clustering)$ch,
          cluster.stats(vino_euc_1, clustering_pca_1_3$clustering)$ch,
          cluster.stats(vino_euc_1, clustering_pca_1_4$clustering)$ch,
          cluster.stats(vino_euc_1, clustering_pca_1_5$clustering)$ch,
          cluster.stats(vino_euc_1, clustering_pca_1_6$clustering)$ch,
          cluster.stats(vino_euc_1, clustering_pca_1_7$clustering)$ch,
          cluster.stats(vino_euc_1, clustering_pca_1_8$clustering)$ch,
          cluster.stats(vino_euc_1, clustering_pca_1_9$clustering)$ch,
          cluster.stats(vino_euc_1, clustering_pca_1_10$clustering)$ch)

pca2 <- c(cluster.stats(vino_euc_2, clustering_pca_2_2$clustering)$ch,
          cluster.stats(vino_euc_2, clustering_pca_2_3$clustering)$ch,
          cluster.stats(vino_euc_2, clustering_pca_2_4$clustering)$ch,
          cluster.stats(vino_euc_2, clustering_pca_2_5$clustering)$ch,
          cluster.stats(vino_euc_2, clustering_pca_2_6$clustering)$ch,
          cluster.stats(vino_euc_2, clustering_pca_2_7$clustering)$ch,
          cluster.stats(vino_euc_2, clustering_pca_2_8$clustering)$ch,
          cluster.stats(vino_euc_2, clustering_pca_2_9$clustering)$ch,
          cluster.stats(vino_euc_2, clustering_pca_2_10$clustering)$ch)

pca3 <- c(cluster.stats(vino_euc_3, clustering_pca_3_2$clustering)$ch,
          cluster.stats(vino_euc_3, clustering_pca_3_3$clustering)$ch,
          cluster.stats(vino_euc_3, clustering_pca_3_4$clustering)$ch,
          cluster.stats(vino_euc_3, clustering_pca_3_5$clustering)$ch,
          cluster.stats(vino_euc_3, clustering_pca_3_6$clustering)$ch,
          cluster.stats(vino_euc_3, clustering_pca_3_7$clustering)$ch,
          cluster.stats(vino_euc_3, clustering_pca_3_8$clustering)$ch,
          cluster.stats(vino_euc_3, clustering_pca_3_9$clustering)$ch,
          cluster.stats(vino_euc_3, clustering_pca_3_10$clustering)$ch)

pca4 <- c(cluster.stats(vino_euc_4, clustering_pca_4_2$clustering)$ch,
          cluster.stats(vino_euc_4, clustering_pca_4_3$clustering)$ch,
          cluster.stats(vino_euc_4, clustering_pca_4_4$clustering)$ch,
          cluster.stats(vino_euc_4, clustering_pca_4_5$clustering)$ch,
          cluster.stats(vino_euc_4, clustering_pca_4_6$clustering)$ch,
          cluster.stats(vino_euc_4, clustering_pca_4_7$clustering)$ch,
          cluster.stats(vino_euc_4, clustering_pca_4_8$clustering)$ch,
          cluster.stats(vino_euc_4, clustering_pca_4_9$clustering)$ch,
          cluster.stats(vino_euc_4, clustering_pca_4_10$clustering)$ch)

pca5 <- c(cluster.stats(vino_euc_5, clustering_pca_5_2$clustering)$ch,
          cluster.stats(vino_euc_5, clustering_pca_5_3$clustering)$ch,
          cluster.stats(vino_euc_5, clustering_pca_5_4$clustering)$ch,
          cluster.stats(vino_euc_5, clustering_pca_5_5$clustering)$ch,
          cluster.stats(vino_euc_5, clustering_pca_5_6$clustering)$ch,
          cluster.stats(vino_euc_5, clustering_pca_5_7$clustering)$ch,
          cluster.stats(vino_euc_5, clustering_pca_5_8$clustering)$ch,
          cluster.stats(vino_euc_5, clustering_pca_5_9$clustering)$ch,
          cluster.stats(vino_euc_5, clustering_pca_5_10$clustering)$ch)

pca_medie <- c(mean(c(pca1[1],pca2[1],pca3[1],pca4[1],pca5[1])),
               mean(c(pca1[2],pca2[2],pca3[2],pca4[2],pca5[2])),
               mean(c(pca1[3],pca2[3],pca3[3],pca4[3],pca5[3])),
               mean(c(pca1[4],pca2[4],pca3[4],pca4[4],pca5[4])),
               mean(c(pca1[5],pca2[5],pca3[5],pca4[5],pca5[5])),
               mean(c(pca1[6],pca2[6],pca3[6],pca4[6],pca5[6])),
               mean(c(pca1[7],pca2[7],pca3[7],pca4[7],pca5[7])),
               mean(c(pca1[8],pca2[8],pca3[8],pca4[8],pca5[8])),
               mean(c(pca1[9],pca2[9],pca3[9],pca4[9],pca5[9]))
               )

pca_sd <- c(sd(c(pca1[1],pca2[1],pca3[1],pca4[1],pca5[1])),
               sd(c(pca1[2],pca2[2],pca3[2],pca4[2],pca5[2])),
               sd(c(pca1[3],pca2[3],pca3[3],pca4[3],pca5[3])),
               sd(c(pca1[4],pca2[4],pca3[4],pca4[4],pca5[4])),
               sd(c(pca1[5],pca2[5],pca3[5],pca4[5],pca5[5])),
               sd(c(pca1[6],pca2[6],pca3[6],pca4[6],pca5[6])),
               sd(c(pca1[7],pca2[7],pca3[7],pca4[7],pca5[7])),
               sd(c(pca1[8],pca2[8],pca3[8],pca4[8],pca5[8])),
               sd(c(pca1[9],pca2[9],pca3[9],pca4[9],pca5[9]))
)



clustering_isomap_1_2 <- pam(embedding_1_35$embeddings_8, 2)
clustering_isomap_1_3 <- pam(embedding_1_35$embeddings_8, 3)
clustering_isomap_1_4 <- pam(embedding_1_35$embeddings_8, 4)
clustering_isomap_1_5 <- pam(embedding_1_35$embeddings_8, 5)
clustering_isomap_1_6 <- pam(embedding_1_35$embeddings_8, 6)
clustering_isomap_1_7 <- pam(embedding_1_35$embeddings_8, 7)
clustering_isomap_1_8 <- pam(embedding_1_35$embeddings_8, 8)
clustering_isomap_1_9 <- pam(embedding_1_35$embeddings_8, 9)
clustering_isomap_1_10 <- pam(embedding_1_35$embeddings_8, 10)

clustering_isomap_2_2 <- pam(embedding_2_35$embeddings_8, 2)
clustering_isomap_2_3 <- pam(embedding_2_35$embeddings_8, 3)
clustering_isomap_2_4 <- pam(embedding_2_35$embeddings_8, 4)
clustering_isomap_2_5 <- pam(embedding_2_35$embeddings_8, 5)
clustering_isomap_2_6 <- pam(embedding_2_35$embeddings_8, 6)
clustering_isomap_2_7 <- pam(embedding_2_35$embeddings_8, 7)
clustering_isomap_2_8 <- pam(embedding_2_35$embeddings_8, 8)
clustering_isomap_2_9 <- pam(embedding_2_35$embeddings_8, 9)
clustering_isomap_2_10 <- pam(embedding_2_35$embeddings_8, 10)

clustering_isomap_3_2 <- pam(embedding_3_35$embeddings_8, 2)
clustering_isomap_3_3 <- pam(embedding_3_35$embeddings_8, 3)
clustering_isomap_3_4 <- pam(embedding_3_35$embeddings_8, 4)
clustering_isomap_3_5 <- pam(embedding_3_35$embeddings_8, 5)
clustering_isomap_3_6 <- pam(embedding_3_35$embeddings_8, 6)
clustering_isomap_3_7 <- pam(embedding_3_35$embeddings_8, 7)
clustering_isomap_3_8 <- pam(embedding_3_35$embeddings_8, 8)
clustering_isomap_3_9 <- pam(embedding_3_35$embeddings_8, 9)
clustering_isomap_3_10 <- pam(embedding_3_35$embeddings_8, 10)

clustering_isomap_4_2 <- pam(embedding_4_35$embeddings_8, 2)
clustering_isomap_4_3 <- pam(embedding_4_35$embeddings_8, 3)
clustering_isomap_4_4 <- pam(embedding_4_35$embeddings_8, 4)
clustering_isomap_4_5 <- pam(embedding_4_35$embeddings_8, 5)
clustering_isomap_4_6 <- pam(embedding_4_35$embeddings_8, 6)
clustering_isomap_4_7 <- pam(embedding_4_35$embeddings_8, 7)
clustering_isomap_4_8 <- pam(embedding_4_35$embeddings_8, 8)
clustering_isomap_4_9 <- pam(embedding_4_35$embeddings_8, 9)
clustering_isomap_4_10 <- pam(embedding_4_35$embeddings_8, 10)

clustering_isomap_5_2 <- pam(embedding_5_35$embeddings_8, 2)
clustering_isomap_5_3 <- pam(embedding_5_35$embeddings_8, 3)
clustering_isomap_5_4 <- pam(embedding_5_35$embeddings_8, 4)
clustering_isomap_5_5 <- pam(embedding_5_35$embeddings_8, 5)
clustering_isomap_5_6 <- pam(embedding_5_35$embeddings_8, 6)
clustering_isomap_5_7 <- pam(embedding_5_35$embeddings_8, 7)
clustering_isomap_5_8 <- pam(embedding_5_35$embeddings_8, 8)
clustering_isomap_5_9 <- pam(embedding_5_35$embeddings_8, 9)
clustering_isomap_5_10 <- pam(embedding_5_35$embeddings_8, 10)


isomap1 <- c(cluster.stats(vino1_35, clustering_isomap_1_2$clustering)$ch,
          cluster.stats(vino1_35, clustering_isomap_1_3$clustering)$ch,
          cluster.stats(vino1_35, clustering_isomap_1_4$clustering)$ch,
          cluster.stats(vino1_35, clustering_isomap_1_5$clustering)$ch,
          cluster.stats(vino1_35, clustering_isomap_1_6$clustering)$ch,
          cluster.stats(vino1_35, clustering_isomap_1_7$clustering)$ch,
          cluster.stats(vino1_35, clustering_isomap_1_8$clustering)$ch,
          cluster.stats(vino1_35, clustering_isomap_1_9$clustering)$ch,
          cluster.stats(vino1_35, clustering_isomap_1_10$clustering)$ch)

isomap2 <- c(cluster.stats(vino2_35, clustering_isomap_2_2$clustering)$ch,
             cluster.stats(vino2_35, clustering_isomap_2_3$clustering)$ch,
             cluster.stats(vino2_35, clustering_isomap_2_4$clustering)$ch,
             cluster.stats(vino2_35, clustering_isomap_2_5$clustering)$ch,
             cluster.stats(vino2_35, clustering_isomap_2_6$clustering)$ch,
             cluster.stats(vino2_35, clustering_isomap_2_7$clustering)$ch,
             cluster.stats(vino2_35, clustering_isomap_2_8$clustering)$ch,
             cluster.stats(vino2_35, clustering_isomap_2_9$clustering)$ch,
             cluster.stats(vino2_35, clustering_isomap_2_10$clustering)$ch)

isomap3 <- c(cluster.stats(vino3_35, clustering_isomap_3_2$clustering)$ch,
             cluster.stats(vino3_35, clustering_isomap_3_3$clustering)$ch,
             cluster.stats(vino3_35, clustering_isomap_3_4$clustering)$ch,
             cluster.stats(vino3_35, clustering_isomap_3_5$clustering)$ch,
             cluster.stats(vino3_35, clustering_isomap_3_6$clustering)$ch,
             cluster.stats(vino3_35, clustering_isomap_3_7$clustering)$ch,
             cluster.stats(vino3_35, clustering_isomap_3_8$clustering)$ch,
             cluster.stats(vino3_35, clustering_isomap_3_9$clustering)$ch,
             cluster.stats(vino3_35, clustering_isomap_3_10$clustering)$ch)

isomap4 <- c(cluster.stats(vino4_35, clustering_isomap_4_2$clustering)$ch,
             cluster.stats(vino4_35, clustering_isomap_4_3$clustering)$ch,
             cluster.stats(vino4_35, clustering_isomap_4_4$clustering)$ch,
             cluster.stats(vino4_35, clustering_isomap_4_5$clustering)$ch,
             cluster.stats(vino4_35, clustering_isomap_4_6$clustering)$ch,
             cluster.stats(vino4_35, clustering_isomap_4_7$clustering)$ch,
             cluster.stats(vino4_35, clustering_isomap_4_8$clustering)$ch,
             cluster.stats(vino4_35, clustering_isomap_4_9$clustering)$ch,
             cluster.stats(vino4_35, clustering_isomap_4_10$clustering)$ch)

isomap5 <- c(cluster.stats(vino5_35, clustering_isomap_5_2$clustering)$ch,
             cluster.stats(vino5_35, clustering_isomap_5_3$clustering)$ch,
             cluster.stats(vino5_35, clustering_isomap_5_4$clustering)$ch,
             cluster.stats(vino5_35, clustering_isomap_5_5$clustering)$ch,
             cluster.stats(vino5_35, clustering_isomap_5_6$clustering)$ch,
             cluster.stats(vino5_35, clustering_isomap_5_7$clustering)$ch,
             cluster.stats(vino5_35, clustering_isomap_5_8$clustering)$ch,
             cluster.stats(vino5_35, clustering_isomap_5_9$clustering)$ch,
             cluster.stats(vino5_35, clustering_isomap_5_10$clustering)$ch)


isomap_medie <- c(mean(c(isomap1[1],isomap2[1],isomap3[1],isomap4[1],isomap5[1])),
               mean(c(isomap1[2],isomap2[2],isomap3[2],isomap4[2],isomap5[2])),
               mean(c(isomap1[3],isomap2[3],isomap3[3],isomap4[3],isomap5[3])),
               mean(c(isomap1[4],isomap2[4],isomap3[4],isomap4[4],isomap5[4])),
               mean(c(isomap1[5],isomap2[5],isomap3[5],isomap4[5],isomap5[5])),
               mean(c(isomap1[6],isomap2[6],isomap3[6],isomap4[6],isomap5[6])),
               mean(c(isomap1[7],isomap2[7],isomap3[7],isomap4[7],isomap5[7])),
               mean(c(isomap1[8],isomap2[8],isomap3[8],isomap4[8],isomap5[8])),
               mean(c(isomap1[9],isomap2[9],isomap3[9],isomap4[9],isomap5[9]))
)

isomap_sd <- c(sd(c(isomap1[1],isomap2[1],isomap3[1],isomap4[1],isomap5[1])),
            sd(c(isomap1[2],isomap2[2],isomap3[2],isomap4[2],isomap5[2])),
            sd(c(isomap1[3],isomap2[3],isomap3[3],isomap4[3],isomap5[3])),
            sd(c(isomap1[4],isomap2[4],isomap3[4],isomap4[4],isomap5[4])),
            sd(c(isomap1[5],isomap2[5],isomap3[5],isomap4[5],isomap5[5])),
            sd(c(isomap1[6],isomap2[6],isomap3[6],isomap4[6],isomap5[6])),
            sd(c(isomap1[7],isomap2[7],isomap3[7],isomap4[7],isomap5[7])),
            sd(c(isomap1[8],isomap2[8],isomap3[8],isomap4[8],isomap5[8])),
            sd(c(isomap1[9],isomap2[9],isomap3[9],isomap4[9],isomap5[9])))

isomap_medie
isomap_sd

pca_medie
pca_sd

# asw

pca1_2_asw <- mean(silhouette(clustering_pca_1_2$clustering, vino_euc_1)[,3])
pca1_3_asw <- mean(silhouette(clustering_pca_1_3$clustering, vino_euc_1)[,3])
pca1_4_asw <- mean(silhouette(clustering_pca_1_4$clustering, vino_euc_1)[,3])
pca1_5_asw <- mean(silhouette(clustering_pca_1_5$clustering, vino_euc_1)[,3])
pca1_6_asw <- mean(silhouette(clustering_pca_1_6$clustering, vino_euc_1)[,3])
pca1_7_asw <- mean(silhouette(clustering_pca_1_7$clustering, vino_euc_1)[,3])
pca1_8_asw <- mean(silhouette(clustering_pca_1_8$clustering, vino_euc_1)[,3])
pca1_9_asw <- mean(silhouette(clustering_pca_1_9$clustering, vino_euc_1)[,3])
pca1_10_asw <- mean(silhouette(clustering_pca_1_10$clustering, vino_euc_1)[,3])

pca2_2_asw <- mean(silhouette(clustering_pca_2_2$clustering, vino_euc_2)[,3])
pca2_3_asw <- mean(silhouette(clustering_pca_2_3$clustering, vino_euc_2)[,3])
pca2_4_asw <- mean(silhouette(clustering_pca_2_4$clustering, vino_euc_2)[,3])
pca2_5_asw <- mean(silhouette(clustering_pca_2_5$clustering, vino_euc_2)[,3])
pca2_6_asw <- mean(silhouette(clustering_pca_2_6$clustering, vino_euc_2)[,3])
pca2_7_asw <- mean(silhouette(clustering_pca_2_7$clustering, vino_euc_2)[,3])
pca2_8_asw <- mean(silhouette(clustering_pca_2_8$clustering, vino_euc_2)[,3])
pca2_9_asw <- mean(silhouette(clustering_pca_2_9$clustering, vino_euc_2)[,3])
pca2_10_asw <- mean(silhouette(clustering_pca_2_10$clustering, vino_euc_2)[,3])

pca3_2_asw <- mean(silhouette(clustering_pca_3_2$clustering, vino_euc_3)[,3])
pca3_3_asw <- mean(silhouette(clustering_pca_3_3$clustering, vino_euc_3)[,3])
pca3_4_asw <- mean(silhouette(clustering_pca_3_4$clustering, vino_euc_3)[,3])
pca3_5_asw <- mean(silhouette(clustering_pca_3_5$clustering, vino_euc_3)[,3])
pca3_6_asw <- mean(silhouette(clustering_pca_3_6$clustering, vino_euc_3)[,3])
pca3_7_asw <- mean(silhouette(clustering_pca_3_7$clustering, vino_euc_3)[,3])
pca3_8_asw <- mean(silhouette(clustering_pca_3_8$clustering, vino_euc_3)[,3])
pca3_9_asw <- mean(silhouette(clustering_pca_3_9$clustering, vino_euc_3)[,3])
pca3_10_asw <- mean(silhouette(clustering_pca_3_10$clustering, vino_euc_3)[,3])

pca4_2_asw <- mean(silhouette(clustering_pca_4_2$clustering, vino_euc_4)[,3])
pca4_3_asw <- mean(silhouette(clustering_pca_4_3$clustering, vino_euc_4)[,3])
pca4_4_asw <- mean(silhouette(clustering_pca_4_4$clustering, vino_euc_4)[,3])
pca4_5_asw <- mean(silhouette(clustering_pca_4_5$clustering, vino_euc_4)[,3])
pca4_6_asw <- mean(silhouette(clustering_pca_4_6$clustering, vino_euc_4)[,3])
pca4_7_asw <- mean(silhouette(clustering_pca_4_7$clustering, vino_euc_4)[,3])
pca4_8_asw <- mean(silhouette(clustering_pca_4_8$clustering, vino_euc_4)[,3])
pca4_9_asw <- mean(silhouette(clustering_pca_4_9$clustering, vino_euc_4)[,3])
pca4_10_asw <- mean(silhouette(clustering_pca_4_10$clustering, vino_euc_4)[,3])

pca5_2_asw <- mean(silhouette(clustering_pca_5_2$clustering, vino_euc_5)[,3])
pca5_3_asw <- mean(silhouette(clustering_pca_5_3$clustering, vino_euc_5)[,3])
pca5_4_asw <- mean(silhouette(clustering_pca_5_4$clustering, vino_euc_5)[,3])
pca5_5_asw <- mean(silhouette(clustering_pca_5_5$clustering, vino_euc_5)[,3])
pca5_6_asw <- mean(silhouette(clustering_pca_5_6$clustering, vino_euc_5)[,3])
pca5_7_asw <- mean(silhouette(clustering_pca_5_7$clustering, vino_euc_5)[,3])
pca5_8_asw <- mean(silhouette(clustering_pca_5_8$clustering, vino_euc_5)[,3])
pca5_9_asw <- mean(silhouette(clustering_pca_5_9$clustering, vino_euc_5)[,3])
pca5_10_asw <- mean(silhouette(clustering_pca_5_10$clustering, vino_euc_5)[,3])

pca_asw_medie <- c(mean(c(pca1_2_asw, pca2_2_asw, pca3_2_asw, pca4_2_asw, pca5_2_asw)),
                   mean(c(pca1_3_asw, pca2_3_asw, pca3_3_asw, pca4_3_asw, pca5_3_asw)),
                   mean(c(pca1_4_asw, pca2_4_asw, pca3_4_asw, pca4_4_asw, pca5_4_asw)),
                   mean(c(pca1_5_asw, pca2_5_asw, pca3_5_asw, pca4_5_asw, pca5_5_asw)),
                   mean(c(pca1_6_asw, pca2_6_asw, pca3_6_asw, pca4_6_asw, pca5_6_asw)),
                   mean(c(pca1_7_asw, pca2_7_asw, pca3_7_asw, pca4_7_asw, pca5_7_asw)),
                   mean(c(pca1_8_asw, pca2_8_asw, pca3_8_asw, pca4_8_asw, pca5_8_asw)),
                   mean(c(pca1_9_asw, pca2_9_asw, pca3_9_asw, pca4_9_asw, pca5_9_asw)),
                   mean(c(pca1_10_asw, pca2_10_asw, pca3_10_asw, pca4_10_asw, pca5_10_asw)))

pca_asw_sd <- c(sd(c(pca1_2_asw, pca2_2_asw, pca3_2_asw, pca4_2_asw, pca5_2_asw)),
                   sd(c(pca1_3_asw, pca2_3_asw, pca3_3_asw, pca4_3_asw, pca5_3_asw)),
                   sd(c(pca1_4_asw, pca2_4_asw, pca3_4_asw, pca4_4_asw, pca5_4_asw)),
                   sd(c(pca1_5_asw, pca2_5_asw, pca3_5_asw, pca4_5_asw, pca5_5_asw)),
                   sd(c(pca1_6_asw, pca2_6_asw, pca3_6_asw, pca4_6_asw, pca5_6_asw)),
                   sd(c(pca1_7_asw, pca2_7_asw, pca3_7_asw, pca4_7_asw, pca5_7_asw)),
                   sd(c(pca1_8_asw, pca2_8_asw, pca3_8_asw, pca4_8_asw, pca5_8_asw)),
                   sd(c(pca1_9_asw, pca2_9_asw, pca3_9_asw, pca4_9_asw, pca5_9_asw)),
                   sd(c(pca1_10_asw, pca2_10_asw, pca3_10_asw, pca4_10_asw, pca5_10_asw)))




isomap1_2_asw <- mean(silhouette(clustering_isomap_1_2$clustering, vino1_35)[,3])
isomap1_3_asw <- mean(silhouette(clustering_isomap_1_3$clustering, vino1_35)[,3])
isomap1_4_asw <- mean(silhouette(clustering_isomap_1_4$clustering, vino1_35)[,3])
isomap1_5_asw <- mean(silhouette(clustering_isomap_1_5$clustering, vino1_35)[,3])
isomap1_6_asw <- mean(silhouette(clustering_isomap_1_6$clustering, vino1_35)[,3])
isomap1_7_asw <- mean(silhouette(clustering_isomap_1_7$clustering, vino1_35)[,3])
isomap1_8_asw <- mean(silhouette(clustering_isomap_1_8$clustering, vino1_35)[,3])
isomap1_9_asw <- mean(silhouette(clustering_isomap_1_9$clustering, vino1_35)[,3])
isomap1_10_asw <- mean(silhouette(clustering_isomap_1_10$clustering, vino1_35)[,3])

isomap2_2_asw <- mean(silhouette(clustering_isomap_2_2$clustering, vino2_35)[,3])
isomap2_3_asw <- mean(silhouette(clustering_isomap_2_3$clustering, vino2_35)[,3])
isomap2_4_asw <- mean(silhouette(clustering_isomap_2_4$clustering, vino2_35)[,3])
isomap2_5_asw <- mean(silhouette(clustering_isomap_2_5$clustering, vino2_35)[,3])
isomap2_6_asw <- mean(silhouette(clustering_isomap_2_6$clustering, vino2_35)[,3])
isomap2_7_asw <- mean(silhouette(clustering_isomap_2_7$clustering, vino2_35)[,3])
isomap2_8_asw <- mean(silhouette(clustering_isomap_2_8$clustering, vino2_35)[,3])
isomap2_9_asw <- mean(silhouette(clustering_isomap_2_9$clustering, vino2_35)[,3])
isomap2_10_asw <- mean(silhouette(clustering_isomap_2_10$clustering, vino2_35)[,3])

isomap3_2_asw <- mean(silhouette(clustering_isomap_3_2$clustering, vino3_35)[,3])
isomap3_3_asw <- mean(silhouette(clustering_isomap_3_3$clustering, vino3_35)[,3])
isomap3_4_asw <- mean(silhouette(clustering_isomap_3_4$clustering, vino3_35)[,3])
isomap3_5_asw <- mean(silhouette(clustering_isomap_3_5$clustering, vino3_35)[,3])
isomap3_6_asw <- mean(silhouette(clustering_isomap_3_6$clustering, vino3_35)[,3])
isomap3_7_asw <- mean(silhouette(clustering_isomap_3_7$clustering, vino3_35)[,3])
isomap3_8_asw <- mean(silhouette(clustering_isomap_3_8$clustering, vino3_35)[,3])
isomap3_9_asw <- mean(silhouette(clustering_isomap_3_9$clustering, vino3_35)[,3])
isomap3_10_asw <- mean(silhouette(clustering_isomap_3_10$clustering, vino3_35)[,3])

isomap4_2_asw <- mean(silhouette(clustering_isomap_4_2$clustering, vino4_35)[,3])
isomap4_3_asw <- mean(silhouette(clustering_isomap_4_3$clustering, vino4_35)[,3])
isomap4_4_asw <- mean(silhouette(clustering_isomap_4_4$clustering, vino4_35)[,3])
isomap4_5_asw <- mean(silhouette(clustering_isomap_4_5$clustering, vino4_35)[,3])
isomap4_6_asw <- mean(silhouette(clustering_isomap_4_6$clustering, vino4_35)[,3])
isomap4_7_asw <- mean(silhouette(clustering_isomap_4_7$clustering, vino4_35)[,3])
isomap4_8_asw <- mean(silhouette(clustering_isomap_4_8$clustering, vino4_35)[,3])
isomap4_9_asw <- mean(silhouette(clustering_isomap_4_9$clustering, vino4_35)[,3])
isomap4_10_asw <- mean(silhouette(clustering_isomap_4_10$clustering, vino4_35)[,3])

isomap5_2_asw <- mean(silhouette(clustering_isomap_5_2$clustering, vino5_35)[,3])
isomap5_3_asw <- mean(silhouette(clustering_isomap_5_3$clustering, vino5_35)[,3])
isomap5_4_asw <- mean(silhouette(clustering_isomap_5_4$clustering, vino5_35)[,3])
isomap5_5_asw <- mean(silhouette(clustering_isomap_5_5$clustering, vino5_35)[,3])
isomap5_6_asw <- mean(silhouette(clustering_isomap_5_6$clustering, vino5_35)[,3])
isomap5_7_asw <- mean(silhouette(clustering_isomap_5_7$clustering, vino5_35)[,3])
isomap5_8_asw <- mean(silhouette(clustering_isomap_5_8$clustering, vino5_35)[,3])
isomap5_9_asw <- mean(silhouette(clustering_isomap_5_9$clustering, vino5_35)[,3])
isomap5_10_asw <- mean(silhouette(clustering_isomap_5_10$clustering, vino5_35)[,3])


isomap_asw_medie <- c(mean(c(isomap1_2_asw, isomap2_2_asw, isomap3_2_asw, isomap4_2_asw, isomap5_2_asw)),
                   mean(c(isomap1_3_asw, isomap2_3_asw, isomap3_3_asw, isomap4_3_asw, isomap5_3_asw)),
                   mean(c(isomap1_4_asw, isomap2_4_asw, isomap3_4_asw, isomap4_4_asw, isomap5_4_asw)),
                   mean(c(isomap1_5_asw, isomap2_5_asw, isomap3_5_asw, isomap4_5_asw, isomap5_5_asw)),
                   mean(c(isomap1_6_asw, isomap2_6_asw, isomap3_6_asw, isomap4_6_asw, isomap5_6_asw)),
                   mean(c(isomap1_7_asw, isomap2_7_asw, isomap3_7_asw, isomap4_7_asw, isomap5_7_asw)),
                   mean(c(isomap1_8_asw, isomap2_8_asw, isomap3_8_asw, isomap4_8_asw, isomap5_8_asw)),
                   mean(c(isomap1_9_asw, isomap2_9_asw, isomap3_9_asw, isomap4_9_asw, isomap5_9_asw)),
                   mean(c(isomap1_10_asw, isomap2_10_asw, isomap3_10_asw, isomap4_10_asw, isomap5_10_asw)))

isomap_asw_sd <- c(sd(c(isomap1_2_asw, isomap2_2_asw, isomap3_2_asw, isomap4_2_asw, isomap5_2_asw)),
                sd(c(isomap1_3_asw, isomap2_3_asw, isomap3_3_asw, isomap4_3_asw, isomap5_3_asw)),
                sd(c(isomap1_4_asw, isomap2_4_asw, isomap3_4_asw, isomap4_4_asw, isomap5_4_asw)),
                sd(c(isomap1_5_asw, isomap2_5_asw, isomap3_5_asw, isomap4_5_asw, isomap5_5_asw)),
                sd(c(isomap1_6_asw, isomap2_6_asw, isomap3_6_asw, isomap4_6_asw, isomap5_6_asw)),
                sd(c(isomap1_7_asw, isomap2_7_asw, isomap3_7_asw, isomap4_7_asw, isomap5_7_asw)),
                sd(c(isomap1_8_asw, isomap2_8_asw, isomap3_8_asw, isomap4_8_asw, isomap5_8_asw)),
                sd(c(isomap1_9_asw, isomap2_9_asw, isomap3_9_asw, isomap4_9_asw, isomap5_9_asw)),
                sd(c(isomap1_10_asw, isomap2_10_asw, isomap3_10_asw, isomap4_10_asw, isomap5_10_asw)))

pca_asw_medie
pca_asw_sd

isomap_asw_medie
isomap_asw_sd


# CHC e ASW per PCA su distanze geodetiche stimate


pca1_bis <- c(cluster.stats(vino1_35, clustering_pca_1_2$clustering)$ch,
          cluster.stats(vino1_35, clustering_pca_1_3$clustering)$ch,
          cluster.stats(vino1_35, clustering_pca_1_4$clustering)$ch,
          cluster.stats(vino1_35, clustering_pca_1_5$clustering)$ch,
          cluster.stats(vino1_35, clustering_pca_1_6$clustering)$ch,
          cluster.stats(vino1_35, clustering_pca_1_7$clustering)$ch,
          cluster.stats(vino1_35, clustering_pca_1_8$clustering)$ch,
          cluster.stats(vino1_35, clustering_pca_1_9$clustering)$ch,
          cluster.stats(vino1_35, clustering_pca_1_10$clustering)$ch)

pca2_bis <- c(cluster.stats(vino2_35, clustering_pca_2_2$clustering)$ch,
          cluster.stats(vino2_35, clustering_pca_2_3$clustering)$ch,
          cluster.stats(vino2_35, clustering_pca_2_4$clustering)$ch,
          cluster.stats(vino2_35, clustering_pca_2_5$clustering)$ch,
          cluster.stats(vino2_35, clustering_pca_2_6$clustering)$ch,
          cluster.stats(vino2_35, clustering_pca_2_7$clustering)$ch,
          cluster.stats(vino2_35, clustering_pca_2_8$clustering)$ch,
          cluster.stats(vino2_35, clustering_pca_2_9$clustering)$ch,
          cluster.stats(vino2_35, clustering_pca_2_10$clustering)$ch)

pca3_bis <- c(cluster.stats(vino3_35, clustering_pca_3_2$clustering)$ch,
          cluster.stats(vino3_35, clustering_pca_3_3$clustering)$ch,
          cluster.stats(vino3_35, clustering_pca_3_4$clustering)$ch,
          cluster.stats(vino3_35, clustering_pca_3_5$clustering)$ch,
          cluster.stats(vino3_35, clustering_pca_3_6$clustering)$ch,
          cluster.stats(vino3_35, clustering_pca_3_7$clustering)$ch,
          cluster.stats(vino3_35, clustering_pca_3_8$clustering)$ch,
          cluster.stats(vino3_35, clustering_pca_3_9$clustering)$ch,
          cluster.stats(vino3_35, clustering_pca_3_10$clustering)$ch)

pca4_bis <- c(cluster.stats(vino4_35, clustering_pca_4_2$clustering)$ch,
          cluster.stats(vino4_35, clustering_pca_4_3$clustering)$ch,
          cluster.stats(vino4_35, clustering_pca_4_4$clustering)$ch,
          cluster.stats(vino4_35, clustering_pca_4_5$clustering)$ch,
          cluster.stats(vino4_35, clustering_pca_4_6$clustering)$ch,
          cluster.stats(vino4_35, clustering_pca_4_7$clustering)$ch,
          cluster.stats(vino4_35, clustering_pca_4_8$clustering)$ch,
          cluster.stats(vino4_35, clustering_pca_4_9$clustering)$ch,
          cluster.stats(vino4_35, clustering_pca_4_10$clustering)$ch)

pca5_bis <- c(cluster.stats(vino5_35, clustering_pca_5_2$clustering)$ch,
          cluster.stats(vino5_35, clustering_pca_5_3$clustering)$ch,
          cluster.stats(vino5_35, clustering_pca_5_4$clustering)$ch,
          cluster.stats(vino5_35, clustering_pca_5_5$clustering)$ch,
          cluster.stats(vino5_35, clustering_pca_5_6$clustering)$ch,
          cluster.stats(vino5_35, clustering_pca_5_7$clustering)$ch,
          cluster.stats(vino5_35, clustering_pca_5_8$clustering)$ch,
          cluster.stats(vino5_35, clustering_pca_5_9$clustering)$ch,
          cluster.stats(vino5_35, clustering_pca_5_10$clustering)$ch)

pca_medie_bis <- c(mean(c(pca1_bis[1],pca2_bis[1],pca3_bis[1],pca4_bis[1],pca5_bis[1])),
               mean(c(pca1_bis[2],pca2_bis[2],pca3_bis[2],pca4_bis[2],pca5_bis[2])),
               mean(c(pca1_bis[3],pca2_bis[3],pca3_bis[3],pca4_bis[3],pca5_bis[3])),
               mean(c(pca1_bis[4],pca2_bis[4],pca3_bis[4],pca4_bis[4],pca5_bis[4])),
               mean(c(pca1_bis[5],pca2_bis[5],pca3_bis[5],pca4_bis[5],pca5_bis[5])),
               mean(c(pca1_bis[6],pca2_bis[6],pca3_bis[6],pca4_bis[6],pca5_bis[6])),
               mean(c(pca1_bis[7],pca2_bis[7],pca3_bis[7],pca4_bis[7],pca5_bis[7])),
               mean(c(pca1_bis[8],pca2_bis[8],pca3_bis[8],pca4_bis[8],pca5_bis[8])),
               mean(c(pca1_bis[9],pca2_bis[9],pca3_bis[9],pca4_bis[9],pca5_bis[9]))
)

pca_sd_bis <- c(sd(c(pca1_bis[1],pca2_bis[1],pca3_bis[1],pca4_bis[1],pca5_bis[1])),
            sd(c(pca1_bis[2],pca2_bis[2],pca3_bis[2],pca4_bis[2],pca5_bis[2])),
            sd(c(pca1_bis[3],pca2_bis[3],pca3_bis[3],pca4_bis[3],pca5_bis[3])),
            sd(c(pca1_bis[4],pca2_bis[4],pca3_bis[4],pca4_bis[4],pca5_bis[4])),
            sd(c(pca1_bis[5],pca2_bis[5],pca3_bis[5],pca4_bis[5],pca5_bis[5])),
            sd(c(pca1_bis[6],pca2_bis[6],pca3_bis[6],pca4_bis[6],pca5_bis[6])),
            sd(c(pca1_bis[7],pca2_bis[7],pca3_bis[7],pca4_bis[7],pca5_bis[7])),
            sd(c(pca1_bis[8],pca2_bis[8],pca3_bis[8],pca4_bis[8],pca5_bis[8])),
            sd(c(pca1_bis[9],pca2_bis[9],pca3_bis[9],pca4_bis[9],pca5_bis[9]))
)



pca1_2_asw_bis <- mean(silhouette(clustering_pca_1_2$clustering, vino1_35)[,3])
pca1_3_asw_bis <- mean(silhouette(clustering_pca_1_3$clustering, vino1_35)[,3])
pca1_4_asw_bis <- mean(silhouette(clustering_pca_1_4$clustering, vino1_35)[,3])
pca1_5_asw_bis <- mean(silhouette(clustering_pca_1_5$clustering, vino1_35)[,3])
pca1_6_asw_bis <- mean(silhouette(clustering_pca_1_6$clustering, vino1_35)[,3])
pca1_7_asw_bis <- mean(silhouette(clustering_pca_1_7$clustering, vino1_35)[,3])
pca1_8_asw_bis <- mean(silhouette(clustering_pca_1_8$clustering, vino1_35)[,3])
pca1_9_asw_bis <- mean(silhouette(clustering_pca_1_9$clustering, vino1_35)[,3])
pca1_10_asw_bis <- mean(silhouette(clustering_pca_1_10$clustering, vino1_35)[,3])

pca2_2_asw_bis <- mean(silhouette(clustering_pca_2_2$clustering, vino2_35)[,3])
pca2_3_asw_bis <- mean(silhouette(clustering_pca_2_3$clustering, vino2_35)[,3])
pca2_4_asw_bis <- mean(silhouette(clustering_pca_2_4$clustering, vino2_35)[,3])
pca2_5_asw_bis <- mean(silhouette(clustering_pca_2_5$clustering, vino2_35)[,3])
pca2_6_asw_bis <- mean(silhouette(clustering_pca_2_6$clustering, vino2_35)[,3])
pca2_7_asw_bis <- mean(silhouette(clustering_pca_2_7$clustering, vino2_35)[,3])
pca2_8_asw_bis <- mean(silhouette(clustering_pca_2_8$clustering, vino2_35)[,3])
pca2_9_asw_bis <- mean(silhouette(clustering_pca_2_9$clustering, vino2_35)[,3])
pca2_10_asw_bis <- mean(silhouette(clustering_pca_2_10$clustering, vino2_35)[,3])

pca3_2_asw_bis <- mean(silhouette(clustering_pca_3_2$clustering, vino3_35)[,3])
pca3_3_asw_bis <- mean(silhouette(clustering_pca_3_3$clustering, vino3_35)[,3])
pca3_4_asw_bis <- mean(silhouette(clustering_pca_3_4$clustering, vino3_35)[,3])
pca3_5_asw_bis <- mean(silhouette(clustering_pca_3_5$clustering, vino3_35)[,3])
pca3_6_asw_bis <- mean(silhouette(clustering_pca_3_6$clustering, vino3_35)[,3])
pca3_7_asw_bis <- mean(silhouette(clustering_pca_3_7$clustering, vino3_35)[,3])
pca3_8_asw_bis <- mean(silhouette(clustering_pca_3_8$clustering, vino3_35)[,3])
pca3_9_asw_bis <- mean(silhouette(clustering_pca_3_9$clustering, vino3_35)[,3])
pca3_10_asw_bis <- mean(silhouette(clustering_pca_3_10$clustering, vino3_35)[,3])

pca4_2_asw_bis <- mean(silhouette(clustering_pca_4_2$clustering, vino4_35)[,3])
pca4_3_asw_bis <- mean(silhouette(clustering_pca_4_3$clustering, vino4_35)[,3])
pca4_4_asw_bis <- mean(silhouette(clustering_pca_4_4$clustering, vino4_35)[,3])
pca4_5_asw_bis <- mean(silhouette(clustering_pca_4_5$clustering, vino4_35)[,3])
pca4_6_asw_bis <- mean(silhouette(clustering_pca_4_6$clustering, vino4_35)[,3])
pca4_7_asw_bis <- mean(silhouette(clustering_pca_4_7$clustering, vino4_35)[,3])
pca4_8_asw_bis <- mean(silhouette(clustering_pca_4_8$clustering, vino4_35)[,3])
pca4_9_asw_bis <- mean(silhouette(clustering_pca_4_9$clustering, vino4_35)[,3])
pca4_10_asw_bis <- mean(silhouette(clustering_pca_4_10$clustering, vino4_35)[,3])

pca5_2_asw_bis <- mean(silhouette(clustering_pca_5_2$clustering, vino5_35)[,3])
pca5_3_asw_bis <- mean(silhouette(clustering_pca_5_3$clustering, vino5_35)[,3])
pca5_4_asw_bis <- mean(silhouette(clustering_pca_5_4$clustering, vino5_35)[,3])
pca5_5_asw_bis <- mean(silhouette(clustering_pca_5_5$clustering, vino5_35)[,3])
pca5_6_asw_bis <- mean(silhouette(clustering_pca_5_6$clustering, vino5_35)[,3])
pca5_7_asw_bis <- mean(silhouette(clustering_pca_5_7$clustering, vino5_35)[,3])
pca5_8_asw_bis <- mean(silhouette(clustering_pca_5_8$clustering, vino5_35)[,3])
pca5_9_asw_bis <- mean(silhouette(clustering_pca_5_9$clustering, vino5_35)[,3])
pca5_10_asw_bis <- mean(silhouette(clustering_pca_5_10$clustering, vino5_35)[,3])

pca_asw_medie_bis <- c(mean(c(pca1_2_asw_bis, pca2_2_asw_bis, pca3_2_asw_bis, pca4_2_asw_bis, pca5_2_asw_bis)),
                   mean(c(pca1_3_asw_bis, pca2_3_asw_bis, pca3_3_asw_bis, pca4_3_asw_bis, pca5_3_asw_bis)),
                   mean(c(pca1_4_asw_bis, pca2_4_asw_bis, pca3_4_asw_bis, pca4_4_asw_bis, pca5_4_asw_bis)),
                   mean(c(pca1_5_asw_bis, pca2_5_asw_bis, pca3_5_asw_bis, pca4_5_asw_bis, pca5_5_asw_bis)),
                   mean(c(pca1_6_asw_bis, pca2_6_asw_bis, pca3_6_asw_bis, pca4_6_asw_bis, pca5_6_asw_bis)),
                   mean(c(pca1_7_asw_bis, pca2_7_asw_bis, pca3_7_asw_bis, pca4_7_asw_bis, pca5_7_asw_bis)),
                   mean(c(pca1_8_asw_bis, pca2_8_asw_bis, pca3_8_asw_bis, pca4_8_asw_bis, pca5_8_asw_bis)),
                   mean(c(pca1_9_asw_bis, pca2_9_asw_bis, pca3_9_asw_bis, pca4_9_asw_bis, pca5_9_asw_bis)),
                   mean(c(pca1_10_asw_bis, pca2_10_asw_bis, pca3_10_asw_bis, pca4_10_asw_bis, pca5_10_asw_bis)))

pca_asw_sd_bis <- c(sd(c(pca1_2_asw_bis, pca2_2_asw_bis, pca3_2_asw_bis, pca4_2_asw_bis, pca5_2_asw_bis)),
                sd(c(pca1_3_asw_bis, pca2_3_asw_bis, pca3_3_asw_bis, pca4_3_asw_bis, pca5_3_asw_bis)),
                sd(c(pca1_4_asw_bis, pca2_4_asw_bis, pca3_4_asw_bis, pca4_4_asw_bis, pca5_4_asw_bis)),
                sd(c(pca1_5_asw_bis, pca2_5_asw_bis, pca3_5_asw_bis, pca4_5_asw_bis, pca5_5_asw_bis)),
                sd(c(pca1_6_asw_bis, pca2_6_asw_bis, pca3_6_asw_bis, pca4_6_asw_bis, pca5_6_asw_bis)),
                sd(c(pca1_7_asw_bis, pca2_7_asw_bis, pca3_7_asw_bis, pca4_7_asw_bis, pca5_7_asw_bis)),
                sd(c(pca1_8_asw_bis, pca2_8_asw_bis, pca3_8_asw_bis, pca4_8_asw_bis, pca5_8_asw_bis)),
                sd(c(pca1_9_asw_bis, pca2_9_asw_bis, pca3_9_asw_bis, pca4_9_asw_bis, pca5_9_asw_bis)),
                sd(c(pca1_10_asw_bis, pca2_10_asw_bis, pca3_10_asw_bis, pca4_10_asw_bis, pca5_10_asw_bis)))


#checkpoint: workspace_1.RData
save.image("workspace_1.RData")

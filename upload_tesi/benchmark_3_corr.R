vino <- read.csv("datasets/genes/data.csv")
labels_pazienti <- read.csv("datasets/genes/labels.csv")
vino <- cbind(vino,labels_pazienti)

# aggiungere considerazioni su Distance Concentration (Aggarwal et al., "On the surprising
# behavior of distance metrics in High Dimensional Space")

# Poiché vogliamo lavorare con una matrice in cui il numero di features sia
# sensibilmente minore del numero di osservazioni, possiamo compiere una PCA
# preliminare sui dati standardizzati, considerando come spazio di partenza
# quello delle prime 100 colonne della matrice degli scores, cumulando circa
# il 72% della varianza del dataset originale e mantenendoci in un regime
# particolarmente favorevole per considerazioni di tipo metrico.

vino_scaled <- scale(vino[,-c(1,20533,20534)])
pca_pre <- prcomp(vino_scaled[, -which(is.na(colSums(vino_scaled)))], rank.=100)
vino_pre <- pca_pre$x # 801 x 100
dist_vino_pre <- dist(vino_pre)


vino_scaled_5 <- isomapdist(dist_vino_pre, k = 5)
vino_scaled_6 <- isomapdist(dist_vino_pre, k = 6)
vino_scaled_7 <- isomapdist(dist_vino_pre, k = 7)
vino_scaled_8 <- isomapdist(dist_vino_pre, k = 8)
vino_scaled_9 <- isomapdist(dist_vino_pre, k = 9)
vino_scaled_10 <- isomapdist(dist_vino_pre, k = 10)
vino_scaled_11 <- isomapdist(dist_vino_pre, k = 11)
vino_scaled_12 <- isomapdist(dist_vino_pre, k = 12)
vino_scaled_13 <- isomapdist(dist_vino_pre, k = 13)
vino_scaled_14 <- isomapdist(dist_vino_pre, k = 14)
vino_scaled_15 <- isomapdist(dist_vino_pre, k = 15)
vino_scaled_16 <- isomapdist(dist_vino_pre, k = 16)




#importa funzione embedding

embedding_5 <- embedding(vino_scaled_5)
embedding_6 <- embedding(vino_scaled_6)
embedding_7 <- embedding(vino_scaled_7)
embedding_8 <- embedding(vino_scaled_8)
embedding_9 <- embedding(vino_scaled_9)
embedding_10 <- embedding(vino_scaled_10)
embedding_11 <- embedding(vino_scaled_11)
embedding_12 <- embedding(vino_scaled_12)
embedding_13 <- embedding(vino_scaled_13)
embedding_14 <- embedding(vino_scaled_14)
embedding_15 <- embedding(vino_scaled_15)
embedding_16 <- embedding(vino_scaled_16)


par(mfrow = c(4, 3), mar = c(4, 4, 3, 1))
plot(c(1:17),embedding_5$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")
plot(c(1:17),embedding_6$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")
plot(c(1:17),embedding_7$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")
plot(c(1:17),embedding_8$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")
plot(c(1:17),embedding_9$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")
plot(c(1:17),embedding_10$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")
plot(c(1:17),embedding_11$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")
plot(c(1:17),embedding_12$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")
plot(c(1:17),embedding_13$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")
plot(c(1:17),embedding_14$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")
plot(c(1:17),embedding_15$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")
plot(c(1:17),embedding_16$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")

# scelgo p = 7. Da notare come, per valori crescenti di k, la varianza spiegata dai primi
# p' autovalori della matrice di Gram diventi sempre più bassa.

rv5 <- 1-cor(c(as.matrix(dist(embedding_5$embeddings_7))), c(as.matrix(vino_scaled_5)))^2
rv6 <- 1-cor(c(as.matrix(dist(embedding_6$embeddings_7))), c(as.matrix(vino_scaled_6)))^2
rv7 <- 1-cor(c(as.matrix(dist(embedding_7$embeddings_7))), c(as.matrix(vino_scaled_7)))^2
rv8 <- 1-cor(c(as.matrix(dist(embedding_8$embeddings_7))), c(as.matrix(vino_scaled_8)))^2
rv9 <- 1-cor(c(as.matrix(dist(embedding_9$embeddings_7))), c(as.matrix(vino_scaled_9)))^2
rv10 <- 1-cor(c(as.matrix(dist(embedding_10$embeddings_7))), c(as.matrix(vino_scaled_10)))^2
rv11 <- 1-cor(c(as.matrix(dist(embedding_11$embeddings_7))), c(as.matrix(vino_scaled_11)))^2
rv12 <- 1-cor(c(as.matrix(dist(embedding_12$embeddings_7))), c(as.matrix(vino_scaled_12)))^2
rv13 <- 1-cor(c(as.matrix(dist(embedding_13$embeddings_7))), c(as.matrix(vino_scaled_13)))^2
rv14 <- 1-cor(c(as.matrix(dist(embedding_14$embeddings_7))), c(as.matrix(vino_scaled_14)))^2
rv15 <- 1-cor(c(as.matrix(dist(embedding_15$embeddings_7))), c(as.matrix(vino_scaled_15)))^2
rv16 <- 1-cor(c(as.matrix(dist(embedding_16$embeddings_7))), c(as.matrix(vino_scaled_16)))^2

par(mfrow=c(1,1))
plot(c(5:16),c(rv5,rv6,rv7,rv8,rv9,rv10,rv11,rv12,rv13,rv14,rv15,rv16), type="b",
     pch=19, xlab = "k",ylab="Varianza residua")

# scelgo k=7. In particolare, per p=7 e k=7, la varianza spiegata nello spazio della matrice
# di Gram è pari a:

embedding_7$var_cum[7] # 70.02196%

# confronto con PCA

l <- pca_pre$sdev^2
cv <- cumsum(l) / sum(l) * 100
par(mfrow=c(1,1))
plot(cv, t='l', col =2, lwd = 2,
     ylab = "Varianza cumulata [%]",
     xlab = "Componente Principale")
grid()

cv

# Considerando le prime 85 PC cumulo circa il 70.14% della varianza nello spazio
# delle features standardizzate; scegliendo invece di lavorare con le prime
# 7 componenti principali (principio dello spazio occupato in memoria),
# cumuliamo circa il 41.57% della varianza.

# k=7, p=7

dist_emb <- sqrt(FDist2(as.matrix(dist(embedding_7$embeddings_7)),as.matrix(vino_scaled_7)))
dist_prcomp_85 <- sqrt(FDist2(as.matrix(dist_vino_pre),as.matrix(dist(vino_pre[,1:85]))))
dist_prcomp_7 <- sqrt(FDist2(as.matrix(dist_vino_pre),as.matrix(dist(vino_pre[,1:7]))))

# dist_emb = 37073.82
# dist_prcomp_7 = 39369.19
# dist_prcomp_85 = 2373.118

stress_iso <- stress_kruskal(vino_scaled_7, embedding_7$embeddings_7)
stress_prcomp_85 <- stress_kruskal(dist_vino_pre, vino_pre[,1:85])
stress_prcomp_7 <- stress_kruskal(dist_vino_pre, vino_pre[,1:7])

# stress_iso = 0.089
# stress_prcomp_7 = 0.288
# stress_prcomp_85 = 0.017

trust_iso <- trustworthiness(as.matrix(vino_scaled_7), embedding_7$embeddings_7,15)
trust_prcomp_85 <- trustworthiness(vino_pre, vino_pre[,1:85],15)
trust_prcomp_7 <- trustworthiness(vino_pre, vino_pre[,1:7],15)

# trust_iso = 0.980
# trust_prcomp_7 = 0.955
# trust_prcomp_85 = 0.996

# Se volessimo confrontare l'ISOMAP e la PCA a parità di varianze cumulate
# rispettivamente nello spazio della matrice di Gram e della matrice
# dei dati standardizzati, possiamo notare come le metriche relative alla
# PCA siano di gran lunga migliori rispetto a quelle dell'ISOMAP; tuttavia,
# ciò è anche dovuto dal fatto che stiamo confrontando le distanze euclidee nell'
# embedding della PCA con le distanze nell'embedding di dimensioni (801 x 100)
# dato dalla PCA stessa, in ossequio al comportamento delle distanze in matrici
# ad alta dimensionalità discusso in precedenza - per cui il confronto con
# le distanze euclidee nello spazio dei dati standardizzati è alquanto fuorviante - .
# Tuttavia, a parità di dimensione dell'embedding (801 x 7), i risultati ottenuti
# dall'ISOMAP sono di gran lunga superiori rispetto a quelli conseguiti dalla PCA,
# soprattutto in termini di Kruskal Stress-1. Ciò potrebbe essere dovuto dal fatto
# che l'ISOMAP riesca a catturare meglio relazioni non lineari tra le osservazioni
# a parità di spazio occupato in memoria rispetto a quanto non faccia la PCA.

# CLUSTERING

clustering_pca_85_2 <- pam(vino_pre[,1:85], 2)
clustering_pca_85_3 <- pam(vino_pre[,1:85], 3)
clustering_pca_85_4 <- pam(vino_pre[,1:85], 4)
clustering_pca_85_5 <- pam(vino_pre[,1:85], 5)
clustering_pca_85_6 <- pam(vino_pre[,1:85], 6)
clustering_pca_85_7 <- pam(vino_pre[,1:85], 7)
clustering_pca_85_8 <- pam(vino_pre[,1:85], 8)
clustering_pca_85_9 <- pam(vino_pre[,1:85], 9)
clustering_pca_85_10 <- pam(vino_pre[,1:85], 10)

clustering_pca_7_2 <- pam(vino_pre[,1:7], 2)
clustering_pca_7_3 <- pam(vino_pre[,1:7], 3)
clustering_pca_7_4 <- pam(vino_pre[,1:7], 4)
clustering_pca_7_5 <- pam(vino_pre[,1:7], 5)
clustering_pca_7_6 <- pam(vino_pre[,1:7], 6)
clustering_pca_7_7 <- pam(vino_pre[,1:7], 7)
clustering_pca_7_8 <- pam(vino_pre[,1:7], 8)
clustering_pca_7_9 <- pam(vino_pre[,1:7], 9)
clustering_pca_7_10 <- pam(vino_pre[,1:7], 10)

clustering_isomap_2 <- pam(embedding_7$embeddings_7, 2)
clustering_isomap_3 <- pam(embedding_7$embeddings_7, 3)
clustering_isomap_4 <- pam(embedding_7$embeddings_7, 4)
clustering_isomap_5 <- pam(embedding_7$embeddings_7, 5)
clustering_isomap_6 <- pam(embedding_7$embeddings_7, 6)
clustering_isomap_7 <- pam(embedding_7$embeddings_7, 7)
clustering_isomap_8 <- pam(embedding_7$embeddings_7, 8)
clustering_isomap_9 <- pam(embedding_7$embeddings_7, 9)
clustering_isomap_10 <- pam(embedding_7$embeddings_7, 10)


# chc

pca85 <- c(cluster.stats(dist_vino_pre, clustering_pca_85_2$clustering)$ch,
           cluster.stats(dist_vino_pre, clustering_pca_85_3$clustering)$ch,
           cluster.stats(dist_vino_pre, clustering_pca_85_4$clustering)$ch,
           cluster.stats(dist_vino_pre, clustering_pca_85_5$clustering)$ch,
           cluster.stats(dist_vino_pre, clustering_pca_85_6$clustering)$ch,
           cluster.stats(dist_vino_pre, clustering_pca_85_7$clustering)$ch,
           cluster.stats(dist_vino_pre, clustering_pca_85_8$clustering)$ch,
           cluster.stats(dist_vino_pre, clustering_pca_85_9$clustering)$ch,
           cluster.stats(dist_vino_pre, clustering_pca_85_10$clustering)$ch
)

pca7 <- c(cluster.stats(dist_vino_pre, clustering_pca_7_2$clustering)$ch,
          cluster.stats(dist_vino_pre, clustering_pca_7_3$clustering)$ch,
          cluster.stats(dist_vino_pre, clustering_pca_7_4$clustering)$ch,
          cluster.stats(dist_vino_pre, clustering_pca_7_5$clustering)$ch,
          cluster.stats(dist_vino_pre, clustering_pca_7_6$clustering)$ch,
          cluster.stats(dist_vino_pre, clustering_pca_7_7$clustering)$ch,
          cluster.stats(dist_vino_pre, clustering_pca_7_8$clustering)$ch,
          cluster.stats(dist_vino_pre, clustering_pca_7_9$clustering)$ch,
          cluster.stats(dist_vino_pre, clustering_pca_7_10$clustering)$ch
)

isomapchc <- c(cluster.stats(vino_scaled_7, clustering_isomap_2$clustering)$ch,
               cluster.stats(vino_scaled_7, clustering_isomap_3$clustering)$ch,
               cluster.stats(vino_scaled_7, clustering_isomap_4$clustering)$ch,
               cluster.stats(vino_scaled_7, clustering_isomap_5$clustering)$ch,
               cluster.stats(vino_scaled_7, clustering_isomap_6$clustering)$ch,
               cluster.stats(vino_scaled_7, clustering_isomap_7$clustering)$ch,
               cluster.stats(vino_scaled_7, clustering_isomap_8$clustering)$ch,
               cluster.stats(vino_scaled_7, clustering_isomap_9$clustering)$ch,
               cluster.stats(vino_scaled_7, clustering_isomap_10$clustering)$ch)

isomapchc

# Il numero di cluster che massimizza la CHC per i clustering ottenuti tramite
# k-Medoids sullo spazio delle prime 85 e delle prime 7 componenti principali è 2.
# Tuttavia, nel caso dell'ISOMAP, il CHC viene massimizzato per 5 cluster.
# Probabilmente, guardando alle distanze geodetiche stimate, si riscontano più
# cluster che sono maggiormente dissimili tra loro in termini non lineari.


# asw

pca85_asw <- c(mean(silhouette(clustering_pca_85_2$clustering, dist_vino_pre)[,3]),
               mean(silhouette(clustering_pca_85_3$clustering, dist_vino_pre)[,3]),
               mean(silhouette(clustering_pca_85_4$clustering, dist_vino_pre)[,3]),
               mean(silhouette(clustering_pca_85_5$clustering, dist_vino_pre)[,3]),
               mean(silhouette(clustering_pca_85_6$clustering, dist_vino_pre)[,3]),
               mean(silhouette(clustering_pca_85_7$clustering, dist_vino_pre)[,3]),
               mean(silhouette(clustering_pca_85_8$clustering, dist_vino_pre)[,3]),
               mean(silhouette(clustering_pca_85_9$clustering, dist_vino_pre)[,3]),
               mean(silhouette(clustering_pca_85_10$clustering, dist_vino_pre)[,3]))

pca7_asw <- c(mean(silhouette(clustering_pca_7_2$clustering, dist_vino_pre)[,3]),
              mean(silhouette(clustering_pca_7_3$clustering, dist_vino_pre)[,3]),
              mean(silhouette(clustering_pca_7_4$clustering, dist_vino_pre)[,3]),
              mean(silhouette(clustering_pca_7_5$clustering, dist_vino_pre)[,3]),
              mean(silhouette(clustering_pca_7_6$clustering, dist_vino_pre)[,3]),
              mean(silhouette(clustering_pca_7_7$clustering, dist_vino_pre)[,3]),
              mean(silhouette(clustering_pca_7_8$clustering, dist_vino_pre)[,3]),
              mean(silhouette(clustering_pca_7_9$clustering, dist_vino_pre)[,3]),
              mean(silhouette(clustering_pca_7_10$clustering, dist_vino_pre)[,3]))

isomap_asw <- c(mean(silhouette(clustering_isomap_2$clustering, vino_scaled_7)[,3]),
                mean(silhouette(clustering_isomap_3$clustering, vino_scaled_7)[,3]),
                mean(silhouette(clustering_isomap_4$clustering, vino_scaled_7)[,3]),
                mean(silhouette(clustering_isomap_5$clustering, vino_scaled_7)[,3]),
                mean(silhouette(clustering_isomap_6$clustering, vino_scaled_7)[,3]),
                mean(silhouette(clustering_isomap_7$clustering, vino_scaled_7)[,3]),
                mean(silhouette(clustering_isomap_8$clustering, vino_scaled_7)[,3]),
                mean(silhouette(clustering_isomap_9$clustering, vino_scaled_7)[,3]),
                mean(silhouette(clustering_isomap_10$clustering, vino_scaled_7)[,3]))


# Se, nel caso dell'ISOMAP, il numero di cluster che massimizza l'ASW è 5 - lo stesso
# che massimizza anche il CHC - , nel caso della PCA - sia sulle prime 7 che sulle
# prime 85 componenti principali - il numero di cluster che massimizza l'ASW è 5, a differenza
# di quanto avviene per il CHC (in quel caso, la massimizzazione si ha per 2 cluster).
# La differenza in termini
# di numero di cluster che massimizza l'ASW e il CHC nel caso della PCA potrebbe
# essere dovuta dal fatto che, in termini lineari, vi siano dei punti che cumulino
# molta dissimilarità all'interno di determinati cluster rispetto ai cluster più
# vicini a loro, aspetto che potrebbe non essere valutato dall'ASW, essendo, a differenza
# del CHC, una metrica globale di separazione, laddove l'ASW è una media di
# separazioni locali.

#to_plot_clust_isomap <- isomap(dist_vino_pre, 7, k=7)
to_plot_clust_isomap_1 <- embedding_7$embeddings_7
#plot(to_plot_clust_isomap, col = clustering_isomap_5$clustering)
plot(to_plot_clust_isomap_1[,1:2], col = clustering_isomap_5$clustering,
     xlab = "Dim1", ylab = "Dim2")
# preferisco "liberarmi" degli archi del grafo.
plot(pca_pre$x, col = clustering_pca_85_5$clustering)

# Possiamo approfondire la questione inerente il clustering nell'ISOMAP guardando
# alla rappresentazione delle osservazioni nelle prime due dimensioni dello
# spazio embedding dell'ISOMAP con k=7, evidenziando con diversi colori le osservazioni appartenenti ai
# diversi cluster. Possiamo notare come il solo scatter dei punti nello spazio
# delle prime due dimensioni embedding suggerisca una suddivisione in diversi
# cluster, a differenza di quanto avviene guardando allo scatter delle prime due
# componenti principali, in cui solo una regione di punti - quelli più a destra -
# appare più distaccata rispetto al resto dello scatter.
# Ciò suggerisce come i dati possano presentare forti strutture non lineari, dal momento
# che queste vengono catturate molto bene dalle prime due componenti dello
# spazio embedding ISOMAP.

# Domanda fondamentale: i risultati precedentemente riscontrati sono dovuti
# alla selezione del numero di componenti principali iniziali, oppure non sono
# sensibili a questa scelta?

# Ripeto gli stessi esperimenti per le prime 50 e le prime 200 PC.


# 50 PC


pca_pre_50 <- prcomp(vino_scaled[, -which(is.na(colSums(vino_scaled)))], rank.=50)
vino_pre_50 <- pca_pre_50$x # 801 x 50
dist_vino_pre_50 <- dist(vino_pre_50)


vino_scaled_5_50 <- isomapdist(dist_vino_pre_50, k = 5)
vino_scaled_6_50 <- isomapdist(dist_vino_pre_50, k = 6)
vino_scaled_7_50 <- isomapdist(dist_vino_pre_50, k = 7)
vino_scaled_8_50 <- isomapdist(dist_vino_pre_50, k = 8)
vino_scaled_9_50 <- isomapdist(dist_vino_pre_50, k = 9)
vino_scaled_10_50 <- isomapdist(dist_vino_pre_50, k = 10)
vino_scaled_11_50 <- isomapdist(dist_vino_pre_50, k = 11)
vino_scaled_12_50 <- isomapdist(dist_vino_pre_50, k = 12)
vino_scaled_13_50 <- isomapdist(dist_vino_pre_50, k = 13)
vino_scaled_14_50 <- isomapdist(dist_vino_pre_50, k = 14)
vino_scaled_15_50 <- isomapdist(dist_vino_pre_50, k = 15)
vino_scaled_16_50 <- isomapdist(dist_vino_pre_50, k = 16)




#importa funzione embedding

embedding_5_50 <- embedding(vino_scaled_5_50)
embedding_6_50 <- embedding(vino_scaled_6_50)
embedding_7_50 <- embedding(vino_scaled_7_50)
embedding_8_50 <- embedding(vino_scaled_8_50)
embedding_9_50 <- embedding(vino_scaled_9_50)
embedding_10_50 <- embedding(vino_scaled_10_50)
embedding_11_50 <- embedding(vino_scaled_11_50)
embedding_12_50 <- embedding(vino_scaled_12_50)
embedding_13_50 <- embedding(vino_scaled_13_50)
embedding_14_50 <- embedding(vino_scaled_14_50)
embedding_15_50 <- embedding(vino_scaled_15_50)
embedding_16_50 <- embedding(vino_scaled_16_50)


par(mfrow = c(4, 3), mar = c(4, 4, 3, 1))
plot(c(1:17),embedding_5_50$var_cum[1:17],type="b",pch=19, ylim = c(16,82),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)", main = "k=5")
plot(c(1:17),embedding_6_50$var_cum[1:17],type="b",pch=19, ylim = c(16,82),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)", main = "k=6")
plot(c(1:17),embedding_7_50$var_cum[1:17],type="b",pch=19, ylim = c(16,82),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)", main = "k=7")
plot(c(1:17),embedding_8_50$var_cum[1:17],type="b",pch=19, ylim = c(16,82),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)", main = "k=8")
plot(c(1:17),embedding_9_50$var_cum[1:17],type="b",pch=19, ylim = c(16,82),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)", main = "k=9")
plot(c(1:17),embedding_10_50$var_cum[1:17],type="b",pch=19, ylim = c(16,82),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)", main = "k=10")
plot(c(1:17),embedding_11_50$var_cum[1:17],type="b",pch=19, ylim = c(16,82),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)", main = "k=11")
plot(c(1:17),embedding_12_50$var_cum[1:17],type="b",pch=19, ylim = c(16,82),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)", main = "k=12")
plot(c(1:17),embedding_13_50$var_cum[1:17],type="b",pch=19, ylim = c(16,82),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)", main = "k=13")
plot(c(1:17),embedding_14_50$var_cum[1:17],type="b",pch=19, ylim = c(16,82),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)", main = "k=14")
plot(c(1:17),embedding_15_50$var_cum[1:17],type="b",pch=19, ylim = c(16,82),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)", main = "k=15")
plot(c(1:17),embedding_16_50$var_cum[1:17],type="b",pch=19, ylim = c(16,82),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)", main = "k=16")

# scelgo p = 7. Da notare come, per valori crescenti di k, la varianza spiegata dai primi
# p' autovalori della matrice di Gram diventi sempre più bassa.

rv5_50 <- 1-cor(c(as.matrix(dist(embedding_5_50$embeddings_7))), c(as.matrix(vino_scaled_5_50)))^2
rv6_50 <- 1-cor(c(as.matrix(dist(embedding_6_50$embeddings_7))), c(as.matrix(vino_scaled_6_50)))^2
rv7_50 <- 1-cor(c(as.matrix(dist(embedding_7_50$embeddings_7))), c(as.matrix(vino_scaled_7_50)))^2
rv8_50 <- 1-cor(c(as.matrix(dist(embedding_8_50$embeddings_7))), c(as.matrix(vino_scaled_8_50)))^2
rv9_50 <- 1-cor(c(as.matrix(dist(embedding_9_50$embeddings_7))), c(as.matrix(vino_scaled_9_50)))^2
rv10_50 <- 1-cor(c(as.matrix(dist(embedding_10_50$embeddings_7))), c(as.matrix(vino_scaled_10_50)))^2
rv11_50 <- 1-cor(c(as.matrix(dist(embedding_11_50$embeddings_7))), c(as.matrix(vino_scaled_11_50)))^2
rv12_50 <- 1-cor(c(as.matrix(dist(embedding_12_50$embeddings_7))), c(as.matrix(vino_scaled_12_50)))^2
rv13_50 <- 1-cor(c(as.matrix(dist(embedding_13_50$embeddings_7))), c(as.matrix(vino_scaled_13_50)))^2
rv14_50 <- 1-cor(c(as.matrix(dist(embedding_14_50$embeddings_7))), c(as.matrix(vino_scaled_14_50)))^2
rv15_50 <- 1-cor(c(as.matrix(dist(embedding_15_50$embeddings_7))), c(as.matrix(vino_scaled_15_50)))^2
rv16_50 <- 1-cor(c(as.matrix(dist(embedding_16_50$embeddings_7))), c(as.matrix(vino_scaled_16_50)))^2

par(mfrow=c(1,1))
plot(c(5:16),c(rv5_50,rv6_50,rv7_50,rv8_50,rv9_50,rv10_50,rv11_50,rv12_50,rv13_50,rv14_50,rv15_50,rv16_50), type="b",
     pch=19, xlab = "k",ylab="Varianza residua")

# scelgo k=7. In particolare, per p=7 e k=7, la varianza spiegata nello spazio della matrice
# di Gram è pari a:

embedding_7_50$var_cum[7] # 70.55438%

# confronto con PCA

l_50 <- pca_pre_50$sdev^2
cv_50 <- cumsum(l_50) / sum(l_50) * 100
par(mfrow=c(1,1))
plot(cv_50, t='l', col =2, lwd = 2,
     ylab = "Varianza cumulata [%]",
     xlab = "Componente Principale")
grid()

cv_50

# Scegliendo di lavorare con le prime 7 componenti principali
# (principio dello spazio occupato in memoria), cumuliamo circa il 41.57%
# della varianza nello spazio delle features standardizzate.

# k=7, p=7

dist_emb_50 <- sqrt(FDist2(as.matrix(dist(embedding_7_50$embeddings_7)),as.matrix(vino_scaled_7_50)))
dist_prcomp_7_50 <- sqrt(FDist2(as.matrix(dist_vino_pre_50),as.matrix(dist(vino_pre_50[,1:7]))))

# dist_emb_50 = 30786.26
# dist_prcomp_7_50 = 30329.95

stress_iso_50 <- stress_kruskal(vino_scaled_7_50, embedding_7_50$embeddings_7)
stress_prcomp_7_50 <- stress_kruskal(dist_vino_pre_50, vino_pre_50[,1:7])

# stress_iso_50 = 0.082
# stress_prcomp_7_50 = 0.236

trust_iso_50 <- trustworthiness(as.matrix(vino_scaled_7_50), embedding_7_50$embeddings_7,15)
trust_prcomp_7_50 <- trustworthiness(vino_pre_50, vino_pre_50[,1:7],15)

# trust_iso_50 = 0.982
# trust_prcomp_7_50 = 0.967

# A parità di dimensionalità degli embedding (801 x 7), non otteniamo metriche
# troppo differenti (in termini di trustworthiness e stress) né per quanto riguarda l'ISOMAP,
# né per quanto concerne la PCA sulle prime 7 componenti principali.

# CLUSTERING

clustering_pca_7_2_50 <- pam(vino_pre_50[,1:7], 2)
clustering_pca_7_3_50 <- pam(vino_pre_50[,1:7], 3)
clustering_pca_7_4_50 <- pam(vino_pre_50[,1:7], 4)
clustering_pca_7_5_50 <- pam(vino_pre_50[,1:7], 5)
clustering_pca_7_6_50 <- pam(vino_pre_50[,1:7], 6)
clustering_pca_7_7_50 <- pam(vino_pre_50[,1:7], 7)
clustering_pca_7_8_50 <- pam(vino_pre_50[,1:7], 8)
clustering_pca_7_9_50 <- pam(vino_pre_50[,1:7], 9)
clustering_pca_7_10_50 <- pam(vino_pre_50[,1:7], 10)

clustering_isomap_2_50 <- pam(embedding_7_50$embeddings_7, 2)
clustering_isomap_3_50 <- pam(embedding_7_50$embeddings_7, 3)
clustering_isomap_4_50 <- pam(embedding_7_50$embeddings_7, 4)
clustering_isomap_5_50 <- pam(embedding_7_50$embeddings_7, 5)
clustering_isomap_6_50 <- pam(embedding_7_50$embeddings_7, 6)
clustering_isomap_7_50 <- pam(embedding_7_50$embeddings_7, 7)
clustering_isomap_8_50 <- pam(embedding_7_50$embeddings_7, 8)
clustering_isomap_9_50 <- pam(embedding_7_50$embeddings_7, 9)
clustering_isomap_10_50 <- pam(embedding_7_50$embeddings_7, 10)


# chc



pca7_50 <- c(cluster.stats(dist_vino_pre_50, clustering_pca_7_2_50$clustering)$ch,
          cluster.stats(dist_vino_pre_50, clustering_pca_7_3_50$clustering)$ch,
          cluster.stats(dist_vino_pre_50, clustering_pca_7_4_50$clustering)$ch,
          cluster.stats(dist_vino_pre_50, clustering_pca_7_5_50$clustering)$ch,
          cluster.stats(dist_vino_pre_50, clustering_pca_7_6_50$clustering)$ch,
          cluster.stats(dist_vino_pre_50, clustering_pca_7_7_50$clustering)$ch,
          cluster.stats(dist_vino_pre_50, clustering_pca_7_8_50$clustering)$ch,
          cluster.stats(dist_vino_pre_50, clustering_pca_7_9_50$clustering)$ch,
          cluster.stats(dist_vino_pre_50, clustering_pca_7_10_50$clustering)$ch
)

isomapchc_50 <- c(cluster.stats(vino_scaled_7_50, clustering_isomap_2_50$clustering)$ch,
               cluster.stats(vino_scaled_7_50, clustering_isomap_3_50$clustering)$ch,
               cluster.stats(vino_scaled_7_50, clustering_isomap_4_50$clustering)$ch,
               cluster.stats(vino_scaled_7_50, clustering_isomap_5_50$clustering)$ch,
               cluster.stats(vino_scaled_7_50, clustering_isomap_6_50$clustering)$ch,
               cluster.stats(vino_scaled_7_50, clustering_isomap_7_50$clustering)$ch,
               cluster.stats(vino_scaled_7_50, clustering_isomap_8_50$clustering)$ch,
               cluster.stats(vino_scaled_7_50, clustering_isomap_9_50$clustering)$ch,
               cluster.stats(vino_scaled_7_50, clustering_isomap_10_50$clustering)$ch)

isomapchc_50
pca7_50

# In questo caso, per l'ISOMAP il numero di cluster che massimizza il CHC
# è 6; inoltre, per la PCA il numero di cluster che massimizza il CHC è 4.


# asw


pca7_asw_50 <- c(mean(silhouette(clustering_pca_7_2_50$clustering, dist_vino_pre_50)[,3]),
              mean(silhouette(clustering_pca_7_3_50$clustering, dist_vino_pre_50)[,3]),
              mean(silhouette(clustering_pca_7_4_50$clustering, dist_vino_pre_50)[,3]),
              mean(silhouette(clustering_pca_7_5_50$clustering, dist_vino_pre_50)[,3]),
              mean(silhouette(clustering_pca_7_6_50$clustering, dist_vino_pre_50)[,3]),
              mean(silhouette(clustering_pca_7_7_50$clustering, dist_vino_pre_50)[,3]),
              mean(silhouette(clustering_pca_7_8_50$clustering, dist_vino_pre_50)[,3]),
              mean(silhouette(clustering_pca_7_9_50$clustering, dist_vino_pre_50)[,3]),
              mean(silhouette(clustering_pca_7_10_50$clustering, dist_vino_pre_50)[,3]))

isomap_asw_50 <- c(mean(silhouette(clustering_isomap_2_50$clustering, vino_scaled_7_50)[,3]),
                mean(silhouette(clustering_isomap_3_50$clustering, vino_scaled_7_50)[,3]),
                mean(silhouette(clustering_isomap_4_50$clustering, vino_scaled_7_50)[,3]),
                mean(silhouette(clustering_isomap_5_50$clustering, vino_scaled_7_50)[,3]),
                mean(silhouette(clustering_isomap_6_50$clustering, vino_scaled_7_50)[,3]),
                mean(silhouette(clustering_isomap_7_50$clustering, vino_scaled_7_50)[,3]),
                mean(silhouette(clustering_isomap_8_50$clustering, vino_scaled_7_50)[,3]),
                mean(silhouette(clustering_isomap_9_50$clustering, vino_scaled_7_50)[,3]),
                mean(silhouette(clustering_isomap_10_50$clustering, vino_scaled_7_50)[,3]))


# Per quanto concerne l'ISOMAP, la massimizzazione dell'ASW avviene per 6 cluster,
# mentre per la PCA la massimizzazione si ha per 5 cluster.

# Per uniformità, valuto la suddivisione in 5 cluster sia nello spazio della matrice
# degli scores, sia nello spazio embedding dell'ISOMAP.


to_plot_clust_isomap_1_50 <- embedding_7_50$embeddings_7
plot(to_plot_clust_isomap_1_50[,1:2], col = clustering_isomap_5_50$clustering,
     xlab = "Dim1", ylab = "Dim2")
plot(pca_pre_50$x, col = clustering_pca_7_5_50$clustering)


# Possiamo notare, in questo caso, non solo come le osservazioni si dispongano
# in maniera piuttosto differente all'interno dello spazio embedding dell'ISOMAP,
# ma anche come vi sia un cluster, in linea retta, sovrapposto a un altro, a differenza
# di quanto accadeva considerando, preliminarmente, le prime 100 colonne
# della matrice degli scores delle PC per la costruzione della matrice delle distanze.
# In ogni caso, gli altri cluster sono molto ben separati tra loro, cosa che non
# avviene nel caso della PCA.


# 200 PC


pca_pre_200 <- prcomp(vino_scaled[, -which(is.na(colSums(vino_scaled)))], rank.=200)
vino_pre_200 <- pca_pre_200$x # 801 x 200
dist_vino_pre_200 <- dist(vino_pre_200)


vino_scaled_5_200 <- isomapdist(dist_vino_pre_200, k = 5)
vino_scaled_6_200 <- isomapdist(dist_vino_pre_200, k = 6)
vino_scaled_7_200 <- isomapdist(dist_vino_pre_200, k = 7)
vino_scaled_8_200 <- isomapdist(dist_vino_pre_200, k = 8)
vino_scaled_9_200 <- isomapdist(dist_vino_pre_200, k = 9)
vino_scaled_10_200 <- isomapdist(dist_vino_pre_200, k = 10)
vino_scaled_11_200 <- isomapdist(dist_vino_pre_200, k = 11)
vino_scaled_12_200 <- isomapdist(dist_vino_pre_200, k = 12)
vino_scaled_13_200 <- isomapdist(dist_vino_pre_200, k = 13)
vino_scaled_14_200 <- isomapdist(dist_vino_pre_200, k = 14)
vino_scaled_15_200 <- isomapdist(dist_vino_pre_200, k = 15)
vino_scaled_16_200 <- isomapdist(dist_vino_pre_200, k = 16)




#importa funzione embedding

embedding_5_200 <- embedding(vino_scaled_5_200)
embedding_6_200 <- embedding(vino_scaled_6_200)
embedding_7_200 <- embedding(vino_scaled_7_200)
embedding_8_200 <- embedding(vino_scaled_8_200)
embedding_9_200 <- embedding(vino_scaled_9_200)
embedding_10_200 <- embedding(vino_scaled_10_200)
embedding_11_200 <- embedding(vino_scaled_11_200)
embedding_12_200 <- embedding(vino_scaled_12_200)
embedding_13_200 <- embedding(vino_scaled_13_200)
embedding_14_200 <- embedding(vino_scaled_14_200)
embedding_15_200 <- embedding(vino_scaled_15_200)
embedding_16_200 <- embedding(vino_scaled_16_200)


par(mfrow = c(4, 3), mar = c(4, 4, 3, 1))
plot(c(1:17),embedding_5_200$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")
plot(c(1:17),embedding_6_200$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")
plot(c(1:17),embedding_7_200$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")
plot(c(1:17),embedding_8_200$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")
plot(c(1:17),embedding_9_200$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")
plot(c(1:17),embedding_10_200$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")
plot(c(1:17),embedding_11_200$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")
plot(c(1:17),embedding_12_200$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")
plot(c(1:17),embedding_13_200$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")
plot(c(1:17),embedding_14_200$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")
plot(c(1:17),embedding_15_200$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")
plot(c(1:17),embedding_16_200$var_cum[1:17],type="b",pch=19, ylim = c(16,77),xlab = "Componente principale",
     ylab = "Varianza spiegata cumulata (%)")

# scelgo p = 7. Da notare come, per valori crescenti di k, la varianza spiegata dai primi
# p' autovalori della matrice di Gram diventi sempre più bassa.

rv5_200 <- 1-cor(c(as.matrix(dist(embedding_5_200$embeddings_7))), c(as.matrix(vino_scaled_5_200)))^2
rv6_200 <- 1-cor(c(as.matrix(dist(embedding_6_200$embeddings_7))), c(as.matrix(vino_scaled_6_200)))^2
rv7_200 <- 1-cor(c(as.matrix(dist(embedding_7_200$embeddings_7))), c(as.matrix(vino_scaled_7_200)))^2
rv8_200 <- 1-cor(c(as.matrix(dist(embedding_8_200$embeddings_7))), c(as.matrix(vino_scaled_8_200)))^2
rv9_200 <- 1-cor(c(as.matrix(dist(embedding_9_200$embeddings_7))), c(as.matrix(vino_scaled_9_200)))^2
rv10_200 <- 1-cor(c(as.matrix(dist(embedding_10_200$embeddings_7))), c(as.matrix(vino_scaled_10_200)))^2
rv11_200 <- 1-cor(c(as.matrix(dist(embedding_11_200$embeddings_7))), c(as.matrix(vino_scaled_11_200)))^2
rv12_200 <- 1-cor(c(as.matrix(dist(embedding_12_200$embeddings_7))), c(as.matrix(vino_scaled_12_200)))^2
rv13_200 <- 1-cor(c(as.matrix(dist(embedding_13_200$embeddings_7))), c(as.matrix(vino_scaled_13_200)))^2
rv14_200 <- 1-cor(c(as.matrix(dist(embedding_14_200$embeddings_7))), c(as.matrix(vino_scaled_14_200)))^2
rv15_200 <- 1-cor(c(as.matrix(dist(embedding_15_200$embeddings_7))), c(as.matrix(vino_scaled_15_200)))^2
rv16_200 <- 1-cor(c(as.matrix(dist(embedding_16_200$embeddings_7))), c(as.matrix(vino_scaled_16_200)))^2

par(mfrow=c(1,1))
plot(c(5:16),c(rv5_200,rv6_200,rv7_200,rv8_200,rv9_200,rv10_200,rv11_200,rv12_200,rv13_200,rv14_200,rv15_200,rv16_200), type="b",
     pch=19, xlab = "k",ylab="Varianza residua")

# scelgo k=7. In particolare, per p=7 e k=7, la varianza spiegata nello spazio della matrice
# di Gram è pari a:

embedding_7_200$var_cum[7] # 68.5534%

# confronto con PCA

l_200 <- pca_pre_200$sdev^2
cv_200 <- cumsum(l_200) / sum(l_200) * 100
par(mfrow=c(1,1))
plot(cv_200, t='l', col =2, lwd = 2,
     ylab = "Varianza cumulata [%]",
     xlab = "Componente Principale")
grid()

cv_200

# Scegliendo di lavorare con le prime 7 componenti principali
# (principio dello spazio occupato in memoria), cumuliamo circa il 41.57%
# della varianza nello spazio delle features standardizzate.

# k=7, p=7

dist_emb_200 <- sqrt(FDist2(as.matrix(dist(embedding_7_200$embeddings_7)),as.matrix(vino_scaled_7_200)))
dist_prcomp_7_200 <- sqrt(FDist2(as.matrix(dist_vino_pre_200),as.matrix(dist(vino_pre_200[,1:7]))))

# dist_emb_200 = 41573.15
# dist_prcomp_7_50 = 48154.97

stress_iso_200 <- stress_kruskal(vino_scaled_7_200, embedding_7_200$embeddings_7)
stress_prcomp_7_200 <- stress_kruskal(dist_vino_pre_200, vino_pre_200[,1:7])

# stress_iso_200 = 0.093
# stress_prcomp_7_200 = 0.331

trust_iso_200 <- trustworthiness(as.matrix(vino_scaled_7_200), embedding_7_200$embeddings_7,15)
trust_prcomp_7_200 <- trustworthiness(vino_pre_200, vino_pre_200[,1:7],15)

# trust_iso_200 = 0.979
# trust_prcomp_7_200 = 0.942

# A parità di dimensionalità degli embedding (801 x 7), non otteniamo metriche
# troppo differenti (in termini di trustworthiness e stress) né per quanto riguarda l'ISOMAP,
# né per quanto concerne la PCA sulle prime 7 componenti principali. Il peggioramento
# nelle metriche relative alla PCA potrebbe essere dovuto dal fatto che, in questo caso,
# stiamo considerando le distanze lungo le prime 200 colonne della matrice degli scores,
# mentre in precedenza, considerando solo le prime 50, a parità di componenti principali
# le distanze venivano preservate meglio.

# CLUSTERING

clustering_pca_7_2_200 <- pam(vino_pre_200[,1:7], 2)
clustering_pca_7_3_200 <- pam(vino_pre_200[,1:7], 3)
clustering_pca_7_4_200 <- pam(vino_pre_200[,1:7], 4)
clustering_pca_7_5_200 <- pam(vino_pre_200[,1:7], 5)
clustering_pca_7_6_200 <- pam(vino_pre_200[,1:7], 6)
clustering_pca_7_7_200 <- pam(vino_pre_200[,1:7], 7)
clustering_pca_7_8_200 <- pam(vino_pre_200[,1:7], 8)
clustering_pca_7_9_200 <- pam(vino_pre_200[,1:7], 9)
clustering_pca_7_10_200 <- pam(vino_pre_200[,1:7], 10)

clustering_isomap_2_200 <- pam(embedding_7_200$embeddings_7, 2)
clustering_isomap_3_200 <- pam(embedding_7_200$embeddings_7, 3)
clustering_isomap_4_200 <- pam(embedding_7_200$embeddings_7, 4)
clustering_isomap_5_200 <- pam(embedding_7_200$embeddings_7, 5)
clustering_isomap_6_200 <- pam(embedding_7_200$embeddings_7, 6)
clustering_isomap_7_200 <- pam(embedding_7_200$embeddings_7, 7)
clustering_isomap_8_200 <- pam(embedding_7_200$embeddings_7, 8)
clustering_isomap_9_200 <- pam(embedding_7_200$embeddings_7, 9)
clustering_isomap_10_200 <- pam(embedding_7_200$embeddings_7, 10)


# chc



pca7_200 <- c(cluster.stats(dist_vino_pre_200, clustering_pca_7_2_200$clustering)$ch,
             cluster.stats(dist_vino_pre_200, clustering_pca_7_3_200$clustering)$ch,
             cluster.stats(dist_vino_pre_200, clustering_pca_7_4_200$clustering)$ch,
             cluster.stats(dist_vino_pre_200, clustering_pca_7_5_200$clustering)$ch,
             cluster.stats(dist_vino_pre_200, clustering_pca_7_6_200$clustering)$ch,
             cluster.stats(dist_vino_pre_200, clustering_pca_7_7_200$clustering)$ch,
             cluster.stats(dist_vino_pre_200, clustering_pca_7_8_200$clustering)$ch,
             cluster.stats(dist_vino_pre_200, clustering_pca_7_9_200$clustering)$ch,
             cluster.stats(dist_vino_pre_200, clustering_pca_7_10_200$clustering)$ch
)

isomapchc_200 <- c(cluster.stats(vino_scaled_7_200, clustering_isomap_2_200$clustering)$ch,
                  cluster.stats(vino_scaled_7_200, clustering_isomap_3_200$clustering)$ch,
                  cluster.stats(vino_scaled_7_200, clustering_isomap_4_200$clustering)$ch,
                  cluster.stats(vino_scaled_7_200, clustering_isomap_5_200$clustering)$ch,
                  cluster.stats(vino_scaled_7_200, clustering_isomap_6_200$clustering)$ch,
                  cluster.stats(vino_scaled_7_200, clustering_isomap_7_200$clustering)$ch,
                  cluster.stats(vino_scaled_7_200, clustering_isomap_8_200$clustering)$ch,
                  cluster.stats(vino_scaled_7_200, clustering_isomap_9_200$clustering)$ch,
                  cluster.stats(vino_scaled_7_200, clustering_isomap_10_200$clustering)$ch)

isomapchc_200
pca7_200

# Anche in questo caso, per l'ISOMAP il numero di cluster che massimizza il CHC
# è 5, mentre per la PCA il numero di cluster che massimizza il CHC è 2.


# asw


pca7_asw_200 <- c(mean(silhouette(clustering_pca_7_2_200$clustering, dist_vino_pre_200)[,3]),
                 mean(silhouette(clustering_pca_7_3_200$clustering, dist_vino_pre_200)[,3]),
                 mean(silhouette(clustering_pca_7_4_200$clustering, dist_vino_pre_200)[,3]),
                 mean(silhouette(clustering_pca_7_5_200$clustering, dist_vino_pre_200)[,3]),
                 mean(silhouette(clustering_pca_7_6_200$clustering, dist_vino_pre_200)[,3]),
                 mean(silhouette(clustering_pca_7_7_200$clustering, dist_vino_pre_200)[,3]),
                 mean(silhouette(clustering_pca_7_8_200$clustering, dist_vino_pre_200)[,3]),
                 mean(silhouette(clustering_pca_7_9_200$clustering, dist_vino_pre_200)[,3]),
                 mean(silhouette(clustering_pca_7_10_200$clustering, dist_vino_pre_200)[,3]))

isomap_asw_200 <- c(mean(silhouette(clustering_isomap_2_200$clustering, vino_scaled_7_200)[,3]),
                   mean(silhouette(clustering_isomap_3_200$clustering, vino_scaled_7_200)[,3]),
                   mean(silhouette(clustering_isomap_4_200$clustering, vino_scaled_7_200)[,3]),
                   mean(silhouette(clustering_isomap_5_200$clustering, vino_scaled_7_200)[,3]),
                   mean(silhouette(clustering_isomap_6_200$clustering, vino_scaled_7_200)[,3]),
                   mean(silhouette(clustering_isomap_7_200$clustering, vino_scaled_7_200)[,3]),
                   mean(silhouette(clustering_isomap_8_200$clustering, vino_scaled_7_200)[,3]),
                   mean(silhouette(clustering_isomap_9_200$clustering, vino_scaled_7_200)[,3]),
                   mean(silhouette(clustering_isomap_10_200$clustering, vino_scaled_7_200)[,3]))

pca7_asw_200
isomap_asw_200

# Per quanto concerne l'ISOMAP, la massimizzazione dell'ASW avviene per 5 cluster,
# mentre anche per la PCA la massimizzazione si ha per 5 cluster.

# Per uniformità, valuto la suddivisione in 5 cluster sia nello spazio della matrice
# degli scores, sia nello spazio embedding dell'ISOMAP.


to_plot_clust_isomap_1_200 <- embedding_7_200$embeddings_7
plot(to_plot_clust_isomap_1_200[,1:2], col = clustering_isomap_5_200$clustering,
     xlab = "Dim1", ylab = "Dim2")
plot(pca_pre_200$x, col = clustering_pca_7_5_200$clustering)


# In questo caso, i cluster nello spazio embedding sono separati ancor meglio
# di quanto non avveniva considerando le prime 100 componenti principali.

# I risultati sopra discussi testimoniano come, a fronte di buone caratteristiche
# in termini di cattura di relazioni non lineari, le performance dell'ISOMAP
# sono comunque lievemente sensibili rispetto alla scelta del numero di componenti
# principali iniziali.

# checkpoint: workspace_3.RData

save.image("workspace_3.RData")
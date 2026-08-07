library(readxl)
vinone <- read_excel("datasets/dry+bean+dataset/DryBeanDataset/Dry_Bean_Dataset.xlsx")

# classi: Barbunya, Bombay, Cali, Dermason, Horoz, Seker, Sira

set.seed(44)
vinone_split <- caret::createFolds(vinone$Class, k = 5)
vinone_1 <- vinone[vinone_split[[1]],-17]
vinone_2 <- vinone[vinone_split[[2]],-17]
vinone_3 <- vinone[vinone_split[[3]],-17]
vinone_4 <- vinone[vinone_split[[4]],-17]
vinone_5 <- vinone[vinone_split[[5]],-17]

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



#vino3_22 <- isomapdist(vino_euc_3, k = 22)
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



#vino4_22 <- isomapdist(vino_euc_4, k = 22)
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



#vino5_22 <- isomapdist(vino_euc_5, k = 22)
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



# importa embedding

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


k221 <- c(embedding_1_22$var_cum[1],embedding_2_22$var_cum[1],embedding_3_22$var_cum[1],embedding_4_22$var_cum[1],embedding_5_22$var_cum[1])
k222 <- c(embedding_1_22$var_cum[2],embedding_2_22$var_cum[2],embedding_3_22$var_cum[2],embedding_4_22$var_cum[2],embedding_5_22$var_cum[2])
k223 <- c(embedding_1_22$var_cum[3],embedding_2_22$var_cum[3],embedding_3_22$var_cum[3],embedding_4_22$var_cum[3],embedding_5_22$var_cum[3])
k224 <- c(embedding_1_22$var_cum[4],embedding_2_22$var_cum[4],embedding_3_22$var_cum[4],embedding_4_22$var_cum[4],embedding_5_22$var_cum[4])
k225 <- c(embedding_1_22$var_cum[5],embedding_2_22$var_cum[5],embedding_3_22$var_cum[5],embedding_4_22$var_cum[5],embedding_5_22$var_cum[5])
k226 <- c(embedding_1_22$var_cum[6],embedding_2_22$var_cum[6],embedding_3_22$var_cum[6],embedding_4_22$var_cum[6],embedding_5_22$var_cum[6])
k227 <- c(embedding_1_22$var_cum[7],embedding_2_22$var_cum[7],embedding_3_22$var_cum[7],embedding_4_22$var_cum[7],embedding_5_22$var_cum[7])
k228 <- c(embedding_1_22$var_cum[8],embedding_2_22$var_cum[8],embedding_3_22$var_cum[8],embedding_4_22$var_cum[8],embedding_5_22$var_cum[8])
k229 <- c(embedding_1_22$var_cum[9],embedding_2_22$var_cum[9],embedding_3_22$var_cum[9],embedding_4_22$var_cum[9],embedding_5_22$var_cum[9])
k2210 <- c(embedding_1_22$var_cum[10],embedding_2_22$var_cum[10],embedding_3_22$var_cum[10],embedding_4_22$var_cum[10],embedding_5_22$var_cum[10])

k22 <- c(mean(k221),mean(k222),mean(k223),mean(k224),mean(k225),mean(k226),mean(k227),
         mean(k228),mean(k229),mean(k2210))
s22 <- c(sd(k221),sd(k222),sd(k223),sd(k224),sd(k225),sd(k226),sd(k227),sd(k228),sd(k229),
         sd(k2210))


k231 <- c(embedding_1_23$var_cum[1],embedding_2_23$var_cum[1],embedding_3_23$var_cum[1],embedding_4_23$var_cum[1],embedding_5_23$var_cum[1])
k232 <- c(embedding_1_23$var_cum[2],embedding_2_23$var_cum[2],embedding_3_23$var_cum[2],embedding_4_23$var_cum[2],embedding_5_23$var_cum[2])
k233 <- c(embedding_1_23$var_cum[3],embedding_2_23$var_cum[3],embedding_3_23$var_cum[3],embedding_4_23$var_cum[3],embedding_5_23$var_cum[3])
k234 <- c(embedding_1_23$var_cum[4],embedding_2_23$var_cum[4],embedding_3_23$var_cum[4],embedding_4_23$var_cum[4],embedding_5_23$var_cum[4])
k235 <- c(embedding_1_23$var_cum[5],embedding_2_23$var_cum[5],embedding_3_23$var_cum[5],embedding_4_23$var_cum[5],embedding_5_23$var_cum[5])
k236 <- c(embedding_1_23$var_cum[6],embedding_2_23$var_cum[6],embedding_3_23$var_cum[6],embedding_4_23$var_cum[6],embedding_5_23$var_cum[6])
k237 <- c(embedding_1_23$var_cum[7],embedding_2_23$var_cum[7],embedding_3_23$var_cum[7],embedding_4_23$var_cum[7],embedding_5_23$var_cum[7])
k238 <- c(embedding_1_23$var_cum[8],embedding_2_23$var_cum[8],embedding_3_23$var_cum[8],embedding_4_23$var_cum[8],embedding_5_23$var_cum[8])
k239 <- c(embedding_1_23$var_cum[9],embedding_2_23$var_cum[9],embedding_3_23$var_cum[9],embedding_4_23$var_cum[9],embedding_5_23$var_cum[9])
k2310 <- c(embedding_1_23$var_cum[10],embedding_2_23$var_cum[10],embedding_3_23$var_cum[10],embedding_4_23$var_cum[10],embedding_5_23$var_cum[10])

k23 <- c(mean(k231),mean(k232),mean(k233),mean(k234),mean(k235),mean(k236),mean(k237),
         mean(k238),mean(k239),mean(k2310))
s23 <- c(sd(k231),sd(k232),sd(k233),sd(k234),sd(k235),sd(k236),sd(k237),sd(k238),sd(k239),
         sd(k2310))


k241 <- c(embedding_1_24$var_cum[1],embedding_2_24$var_cum[1],embedding_3_24$var_cum[1],embedding_4_24$var_cum[1],embedding_5_24$var_cum[1])
k242 <- c(embedding_1_24$var_cum[2],embedding_2_24$var_cum[2],embedding_3_24$var_cum[2],embedding_4_24$var_cum[2],embedding_5_24$var_cum[2])
k243 <- c(embedding_1_24$var_cum[3],embedding_2_24$var_cum[3],embedding_3_24$var_cum[3],embedding_4_24$var_cum[3],embedding_5_24$var_cum[3])
k244 <- c(embedding_1_24$var_cum[4],embedding_2_24$var_cum[4],embedding_3_24$var_cum[4],embedding_4_24$var_cum[4],embedding_5_24$var_cum[4])
k245 <- c(embedding_1_24$var_cum[5],embedding_2_24$var_cum[5],embedding_3_24$var_cum[5],embedding_4_24$var_cum[5],embedding_5_24$var_cum[5])
k246 <- c(embedding_1_24$var_cum[6],embedding_2_24$var_cum[6],embedding_3_24$var_cum[6],embedding_4_24$var_cum[6],embedding_5_24$var_cum[6])
k247 <- c(embedding_1_24$var_cum[7],embedding_2_24$var_cum[7],embedding_3_24$var_cum[7],embedding_4_24$var_cum[7],embedding_5_24$var_cum[7])
k248 <- c(embedding_1_24$var_cum[8],embedding_2_24$var_cum[8],embedding_3_24$var_cum[8],embedding_4_24$var_cum[8],embedding_5_24$var_cum[8])
k249 <- c(embedding_1_24$var_cum[9],embedding_2_24$var_cum[9],embedding_3_24$var_cum[9],embedding_4_24$var_cum[9],embedding_5_24$var_cum[9])
k2410 <- c(embedding_1_24$var_cum[10],embedding_2_24$var_cum[10],embedding_3_24$var_cum[10],embedding_4_24$var_cum[10],embedding_5_24$var_cum[10])

k24 <- c(mean(k241),mean(k242),mean(k243),mean(k244),mean(k245),mean(k246),mean(k247),
         mean(k248),mean(k249),mean(k2410))
s24 <- c(sd(k241),sd(k242),sd(k243),sd(k244),sd(k245),sd(k246),sd(k247),sd(k248),sd(k249),
         sd(k2410))


k251 <- c(embedding_1_25$var_cum[1],embedding_2_25$var_cum[1],embedding_3_25$var_cum[1],embedding_4_25$var_cum[1],embedding_5_25$var_cum[1])
k252 <- c(embedding_1_25$var_cum[2],embedding_2_25$var_cum[2],embedding_3_25$var_cum[2],embedding_4_25$var_cum[2],embedding_5_25$var_cum[2])
k253 <- c(embedding_1_25$var_cum[3],embedding_2_25$var_cum[3],embedding_3_25$var_cum[3],embedding_4_25$var_cum[3],embedding_5_25$var_cum[3])
k254 <- c(embedding_1_25$var_cum[4],embedding_2_25$var_cum[4],embedding_3_25$var_cum[4],embedding_4_25$var_cum[4],embedding_5_25$var_cum[4])
k255 <- c(embedding_1_25$var_cum[5],embedding_2_25$var_cum[5],embedding_3_25$var_cum[5],embedding_4_25$var_cum[5],embedding_5_25$var_cum[5])
k256 <- c(embedding_1_25$var_cum[6],embedding_2_25$var_cum[6],embedding_3_25$var_cum[6],embedding_4_25$var_cum[6],embedding_5_25$var_cum[6])
k257 <- c(embedding_1_25$var_cum[7],embedding_2_25$var_cum[7],embedding_3_25$var_cum[7],embedding_4_25$var_cum[7],embedding_5_25$var_cum[7])
k258 <- c(embedding_1_25$var_cum[8],embedding_2_25$var_cum[8],embedding_3_25$var_cum[8],embedding_4_25$var_cum[8],embedding_5_25$var_cum[8])
k259 <- c(embedding_1_25$var_cum[9],embedding_2_25$var_cum[9],embedding_3_25$var_cum[9],embedding_4_25$var_cum[9],embedding_5_25$var_cum[9])
k2510 <- c(embedding_1_25$var_cum[10],embedding_2_25$var_cum[10],embedding_3_25$var_cum[10],embedding_4_25$var_cum[10],embedding_5_25$var_cum[10])

k25 <- c(mean(k251),mean(k252),mean(k253),mean(k254),mean(k255),mean(k256),mean(k257),
         mean(k258),mean(k259),mean(k2510))
s25 <- c(sd(k251),sd(k252),sd(k253),sd(k254),sd(k255),sd(k256),sd(k257),sd(k258),sd(k259),
         sd(k2510))


k261 <- c(embedding_1_26$var_cum[1],embedding_2_26$var_cum[1],embedding_3_26$var_cum[1],embedding_4_26$var_cum[1],embedding_5_26$var_cum[1])
k262 <- c(embedding_1_26$var_cum[2],embedding_2_26$var_cum[2],embedding_3_26$var_cum[2],embedding_4_26$var_cum[2],embedding_5_26$var_cum[2])
k263 <- c(embedding_1_26$var_cum[3],embedding_2_26$var_cum[3],embedding_3_26$var_cum[3],embedding_4_26$var_cum[3],embedding_5_26$var_cum[3])
k264 <- c(embedding_1_26$var_cum[4],embedding_2_26$var_cum[4],embedding_3_26$var_cum[4],embedding_4_26$var_cum[4],embedding_5_26$var_cum[4])
k265 <- c(embedding_1_26$var_cum[5],embedding_2_26$var_cum[5],embedding_3_26$var_cum[5],embedding_4_26$var_cum[5],embedding_5_26$var_cum[5])
k266 <- c(embedding_1_26$var_cum[6],embedding_2_26$var_cum[6],embedding_3_26$var_cum[6],embedding_4_26$var_cum[6],embedding_5_26$var_cum[6])
k267 <- c(embedding_1_26$var_cum[7],embedding_2_26$var_cum[7],embedding_3_26$var_cum[7],embedding_4_26$var_cum[7],embedding_5_26$var_cum[7])
k268 <- c(embedding_1_26$var_cum[8],embedding_2_26$var_cum[8],embedding_3_26$var_cum[8],embedding_4_26$var_cum[8],embedding_5_26$var_cum[8])
k269 <- c(embedding_1_26$var_cum[9],embedding_2_26$var_cum[9],embedding_3_26$var_cum[9],embedding_4_26$var_cum[9],embedding_5_26$var_cum[9])
k2610 <- c(embedding_1_26$var_cum[10],embedding_2_26$var_cum[10],embedding_3_26$var_cum[10],embedding_4_26$var_cum[10],embedding_5_26$var_cum[10])

k26 <- c(mean(k261),mean(k262),mean(k263),mean(k264),mean(k265),mean(k266),mean(k267),
         mean(k268),mean(k269),mean(k2610))
s26 <- c(sd(k261),sd(k262),sd(k263),sd(k264),sd(k265),sd(k266),sd(k267),sd(k268),sd(k269),
         sd(k2610))


k271 <- c(embedding_1_27$var_cum[1],embedding_2_27$var_cum[1],embedding_3_27$var_cum[1],embedding_4_27$var_cum[1],embedding_5_27$var_cum[1])
k272 <- c(embedding_1_27$var_cum[2],embedding_2_27$var_cum[2],embedding_3_27$var_cum[2],embedding_4_27$var_cum[2],embedding_5_27$var_cum[2])
k273 <- c(embedding_1_27$var_cum[3],embedding_2_27$var_cum[3],embedding_3_27$var_cum[3],embedding_4_27$var_cum[3],embedding_5_27$var_cum[3])
k274 <- c(embedding_1_27$var_cum[4],embedding_2_27$var_cum[4],embedding_3_27$var_cum[4],embedding_4_27$var_cum[4],embedding_5_27$var_cum[4])
k275 <- c(embedding_1_27$var_cum[5],embedding_2_27$var_cum[5],embedding_3_27$var_cum[5],embedding_4_27$var_cum[5],embedding_5_27$var_cum[5])
k276 <- c(embedding_1_27$var_cum[6],embedding_2_27$var_cum[6],embedding_3_27$var_cum[6],embedding_4_27$var_cum[6],embedding_5_27$var_cum[6])
k277 <- c(embedding_1_27$var_cum[7],embedding_2_27$var_cum[7],embedding_3_27$var_cum[7],embedding_4_27$var_cum[7],embedding_5_27$var_cum[7])
k278 <- c(embedding_1_27$var_cum[8],embedding_2_27$var_cum[8],embedding_3_27$var_cum[8],embedding_4_27$var_cum[8],embedding_5_27$var_cum[8])
k279 <- c(embedding_1_27$var_cum[9],embedding_2_27$var_cum[9],embedding_3_27$var_cum[9],embedding_4_27$var_cum[9],embedding_5_27$var_cum[9])
k2710 <- c(embedding_1_27$var_cum[10],embedding_2_27$var_cum[10],embedding_3_27$var_cum[10],embedding_4_27$var_cum[10],embedding_5_27$var_cum[10])

k27 <- c(mean(k271),mean(k272),mean(k273),mean(k274),mean(k275),mean(k276),mean(k277),
         mean(k278),mean(k279),mean(k2710))
s27 <- c(sd(k271),sd(k272),sd(k273),sd(k274),sd(k275),sd(k276),sd(k277),sd(k278),sd(k279),
         sd(k2710))


k281 <- c(embedding_1_28$var_cum[1],embedding_2_28$var_cum[1],embedding_3_28$var_cum[1],embedding_4_28$var_cum[1],embedding_5_28$var_cum[1])
k282 <- c(embedding_1_28$var_cum[2],embedding_2_28$var_cum[2],embedding_3_28$var_cum[2],embedding_4_28$var_cum[2],embedding_5_28$var_cum[2])
k283 <- c(embedding_1_28$var_cum[3],embedding_2_28$var_cum[3],embedding_3_28$var_cum[3],embedding_4_28$var_cum[3],embedding_5_28$var_cum[3])
k284 <- c(embedding_1_28$var_cum[4],embedding_2_28$var_cum[4],embedding_3_28$var_cum[4],embedding_4_28$var_cum[4],embedding_5_28$var_cum[4])
k285 <- c(embedding_1_28$var_cum[5],embedding_2_28$var_cum[5],embedding_3_28$var_cum[5],embedding_4_28$var_cum[5],embedding_5_28$var_cum[5])
k286 <- c(embedding_1_28$var_cum[6],embedding_2_28$var_cum[6],embedding_3_28$var_cum[6],embedding_4_28$var_cum[6],embedding_5_28$var_cum[6])
k287 <- c(embedding_1_28$var_cum[7],embedding_2_28$var_cum[7],embedding_3_28$var_cum[7],embedding_4_28$var_cum[7],embedding_5_28$var_cum[7])
k288 <- c(embedding_1_28$var_cum[8],embedding_2_28$var_cum[8],embedding_3_28$var_cum[8],embedding_4_28$var_cum[8],embedding_5_28$var_cum[8])
k289 <- c(embedding_1_28$var_cum[9],embedding_2_28$var_cum[9],embedding_3_28$var_cum[9],embedding_4_28$var_cum[9],embedding_5_28$var_cum[9])
k2810 <- c(embedding_1_28$var_cum[10],embedding_2_28$var_cum[10],embedding_3_28$var_cum[10],embedding_4_28$var_cum[10],embedding_5_28$var_cum[10])

k28 <- c(mean(k281),mean(k282),mean(k283),mean(k284),mean(k285),mean(k286),mean(k287),
         mean(k288),mean(k289),mean(k2810))
s28 <- c(sd(k281),sd(k282),sd(k283),sd(k284),sd(k285),sd(k286),sd(k287),sd(k288),sd(k289),
         sd(k2810))


k291 <- c(embedding_1_29$var_cum[1],embedding_2_29$var_cum[1],embedding_3_29$var_cum[1],embedding_4_29$var_cum[1],embedding_5_29$var_cum[1])
k292 <- c(embedding_1_29$var_cum[2],embedding_2_29$var_cum[2],embedding_3_29$var_cum[2],embedding_4_29$var_cum[2],embedding_5_29$var_cum[2])
k293 <- c(embedding_1_29$var_cum[3],embedding_2_29$var_cum[3],embedding_3_29$var_cum[3],embedding_4_29$var_cum[3],embedding_5_29$var_cum[3])
k294 <- c(embedding_1_29$var_cum[4],embedding_2_29$var_cum[4],embedding_3_29$var_cum[4],embedding_4_29$var_cum[4],embedding_5_29$var_cum[4])
k295 <- c(embedding_1_29$var_cum[5],embedding_2_29$var_cum[5],embedding_3_29$var_cum[5],embedding_4_29$var_cum[5],embedding_5_29$var_cum[5])
k296 <- c(embedding_1_29$var_cum[6],embedding_2_29$var_cum[6],embedding_3_29$var_cum[6],embedding_4_29$var_cum[6],embedding_5_29$var_cum[6])
k297 <- c(embedding_1_29$var_cum[7],embedding_2_29$var_cum[7],embedding_3_29$var_cum[7],embedding_4_29$var_cum[7],embedding_5_29$var_cum[7])
k298 <- c(embedding_1_29$var_cum[8],embedding_2_29$var_cum[8],embedding_3_29$var_cum[8],embedding_4_29$var_cum[8],embedding_5_29$var_cum[8])
k299 <- c(embedding_1_29$var_cum[9],embedding_2_29$var_cum[9],embedding_3_29$var_cum[9],embedding_4_29$var_cum[9],embedding_5_29$var_cum[9])
k2910 <- c(embedding_1_29$var_cum[10],embedding_2_29$var_cum[10],embedding_3_29$var_cum[10],embedding_4_29$var_cum[10],embedding_5_29$var_cum[10])


k29 <- c(mean(k291),mean(k292),mean(k293),mean(k294),mean(k295),mean(k296),mean(k297),
         mean(k298),mean(k299),mean(k2910))
s29 <- c(sd(k291),sd(k292),sd(k293),sd(k294),sd(k295),sd(k296),sd(k297),sd(k298),sd(k299),
         sd(k2910))

k301 <- c(embedding_1_30$var_cum[1],embedding_2_30$var_cum[1],embedding_3_30$var_cum[1],embedding_4_30$var_cum[1],embedding_5_30$var_cum[1])
k302 <- c(embedding_1_30$var_cum[2],embedding_2_30$var_cum[2],embedding_3_30$var_cum[2],embedding_4_30$var_cum[2],embedding_5_30$var_cum[2])
k303 <- c(embedding_1_30$var_cum[3],embedding_2_30$var_cum[3],embedding_3_30$var_cum[3],embedding_4_30$var_cum[3],embedding_5_30$var_cum[3])
k304 <- c(embedding_1_30$var_cum[4],embedding_2_30$var_cum[4],embedding_3_30$var_cum[4],embedding_4_30$var_cum[4],embedding_5_30$var_cum[4])
k305 <- c(embedding_1_30$var_cum[5],embedding_2_30$var_cum[5],embedding_3_30$var_cum[5],embedding_4_30$var_cum[5],embedding_5_30$var_cum[5])
k306 <- c(embedding_1_30$var_cum[6],embedding_2_30$var_cum[6],embedding_3_30$var_cum[6],embedding_4_30$var_cum[6],embedding_5_30$var_cum[6])
k307 <- c(embedding_1_30$var_cum[7],embedding_2_30$var_cum[7],embedding_3_30$var_cum[7],embedding_4_30$var_cum[7],embedding_5_30$var_cum[7])
k308 <- c(embedding_1_30$var_cum[8],embedding_2_30$var_cum[8],embedding_3_30$var_cum[8],embedding_4_30$var_cum[8],embedding_5_30$var_cum[8])
k309 <- c(embedding_1_30$var_cum[9],embedding_2_30$var_cum[9],embedding_3_30$var_cum[9],embedding_4_30$var_cum[9],embedding_5_30$var_cum[9])
k3010 <- c(embedding_1_30$var_cum[10],embedding_2_30$var_cum[10],embedding_3_30$var_cum[10],embedding_4_30$var_cum[10],embedding_5_30$var_cum[10])



k30 <- c(mean(k301),mean(k302),mean(k303),mean(k304),mean(k305),mean(k306),mean(k307),
         mean(k308),mean(k309),mean(k3010))
s30 <- c(sd(k301),sd(k302),sd(k303),sd(k304),sd(k305),sd(k306),sd(k307),sd(k308),sd(k309),
         sd(k3010))


k311 <- c(embedding_1_31$var_cum[1],embedding_2_31$var_cum[1],embedding_3_31$var_cum[1],embedding_4_31$var_cum[1],embedding_5_31$var_cum[1])
k312 <- c(embedding_1_31$var_cum[2],embedding_2_31$var_cum[2],embedding_3_31$var_cum[2],embedding_4_31$var_cum[2],embedding_5_31$var_cum[2])
k313 <- c(embedding_1_31$var_cum[3],embedding_2_31$var_cum[3],embedding_3_31$var_cum[3],embedding_4_31$var_cum[3],embedding_5_31$var_cum[3])
k314 <- c(embedding_1_31$var_cum[4],embedding_2_31$var_cum[4],embedding_3_31$var_cum[4],embedding_4_31$var_cum[4],embedding_5_31$var_cum[4])
k315 <- c(embedding_1_31$var_cum[5],embedding_2_31$var_cum[5],embedding_3_31$var_cum[5],embedding_4_31$var_cum[5],embedding_5_31$var_cum[5])
k316 <- c(embedding_1_31$var_cum[6],embedding_2_31$var_cum[6],embedding_3_31$var_cum[6],embedding_4_31$var_cum[6],embedding_5_31$var_cum[6])
k317 <- c(embedding_1_31$var_cum[7],embedding_2_31$var_cum[7],embedding_3_31$var_cum[7],embedding_4_31$var_cum[7],embedding_5_31$var_cum[7])
k318 <- c(embedding_1_31$var_cum[8],embedding_2_31$var_cum[8],embedding_3_31$var_cum[8],embedding_4_31$var_cum[8],embedding_5_31$var_cum[8])
k319 <- c(embedding_1_31$var_cum[9],embedding_2_31$var_cum[9],embedding_3_31$var_cum[9],embedding_4_31$var_cum[9],embedding_5_31$var_cum[9])
k3110 <- c(embedding_1_31$var_cum[10],embedding_2_31$var_cum[10],embedding_3_31$var_cum[10],embedding_4_31$var_cum[10],embedding_5_31$var_cum[10])



k31 <- c(mean(k311),mean(k312),mean(k313),mean(k314),mean(k315),mean(k316),mean(k317),
         mean(k318),mean(k319),mean(k3110))
s31 <- c(sd(k311),sd(k312),sd(k313),sd(k314),sd(k315),sd(k316),sd(k317),sd(k318),sd(k319),
         sd(k3110))


k321 <- c(embedding_1_32$var_cum[1],embedding_2_32$var_cum[1],embedding_3_32$var_cum[1],embedding_4_32$var_cum[1],embedding_5_32$var_cum[1])
k322 <- c(embedding_1_32$var_cum[2],embedding_2_32$var_cum[2],embedding_3_32$var_cum[2],embedding_4_32$var_cum[2],embedding_5_32$var_cum[2])
k323 <- c(embedding_1_32$var_cum[3],embedding_2_32$var_cum[3],embedding_3_32$var_cum[3],embedding_4_32$var_cum[3],embedding_5_32$var_cum[3])
k324 <- c(embedding_1_32$var_cum[4],embedding_2_32$var_cum[4],embedding_3_32$var_cum[4],embedding_4_32$var_cum[4],embedding_5_32$var_cum[4])
k325 <- c(embedding_1_32$var_cum[5],embedding_2_32$var_cum[5],embedding_3_32$var_cum[5],embedding_4_32$var_cum[5],embedding_5_32$var_cum[5])
k326 <- c(embedding_1_32$var_cum[6],embedding_2_32$var_cum[6],embedding_3_32$var_cum[6],embedding_4_32$var_cum[6],embedding_5_32$var_cum[6])
k327 <- c(embedding_1_32$var_cum[7],embedding_2_32$var_cum[7],embedding_3_32$var_cum[7],embedding_4_32$var_cum[7],embedding_5_32$var_cum[7])
k328 <- c(embedding_1_32$var_cum[8],embedding_2_32$var_cum[8],embedding_3_32$var_cum[8],embedding_4_32$var_cum[8],embedding_5_32$var_cum[8])
k329 <- c(embedding_1_32$var_cum[9],embedding_2_32$var_cum[9],embedding_3_32$var_cum[9],embedding_4_32$var_cum[9],embedding_5_32$var_cum[9])
k3210 <- c(embedding_1_32$var_cum[10],embedding_2_32$var_cum[10],embedding_3_32$var_cum[10],embedding_4_32$var_cum[10],embedding_5_32$var_cum[10])



k32 <- c(mean(k321),mean(k322),mean(k323),mean(k324),mean(k325),mean(k326),mean(k327),
         mean(k328),mean(k329),mean(k3210))
s32 <- c(sd(k321),sd(k322),sd(k323),sd(k324),sd(k325),sd(k326),sd(k327),sd(k328),sd(k329),
         sd(k3210))


k331 <- c(embedding_1_33$var_cum[1],embedding_2_33$var_cum[1],embedding_3_33$var_cum[1],embedding_4_33$var_cum[1],embedding_5_33$var_cum[1])
k332 <- c(embedding_1_33$var_cum[2],embedding_2_33$var_cum[2],embedding_3_33$var_cum[2],embedding_4_33$var_cum[2],embedding_5_33$var_cum[2])
k333 <- c(embedding_1_33$var_cum[3],embedding_2_33$var_cum[3],embedding_3_33$var_cum[3],embedding_4_33$var_cum[3],embedding_5_33$var_cum[3])
k334 <- c(embedding_1_33$var_cum[4],embedding_2_33$var_cum[4],embedding_3_33$var_cum[4],embedding_4_33$var_cum[4],embedding_5_33$var_cum[4])
k335 <- c(embedding_1_33$var_cum[5],embedding_2_33$var_cum[5],embedding_3_33$var_cum[5],embedding_4_33$var_cum[5],embedding_5_33$var_cum[5])
k336 <- c(embedding_1_33$var_cum[6],embedding_2_33$var_cum[6],embedding_3_33$var_cum[6],embedding_4_33$var_cum[6],embedding_5_33$var_cum[6])
k337 <- c(embedding_1_33$var_cum[7],embedding_2_33$var_cum[7],embedding_3_33$var_cum[7],embedding_4_33$var_cum[7],embedding_5_33$var_cum[7])
k338 <- c(embedding_1_33$var_cum[8],embedding_2_33$var_cum[8],embedding_3_33$var_cum[8],embedding_4_33$var_cum[8],embedding_5_33$var_cum[8])
k339 <- c(embedding_1_33$var_cum[9],embedding_2_33$var_cum[9],embedding_3_33$var_cum[9],embedding_4_33$var_cum[9],embedding_5_33$var_cum[9])
k3310 <- c(embedding_1_33$var_cum[10],embedding_2_33$var_cum[10],embedding_3_33$var_cum[10],embedding_4_33$var_cum[10],embedding_5_33$var_cum[10])



k33 <- c(mean(k331),mean(k332),mean(k333),mean(k334),mean(k335),mean(k336),mean(k337),
         mean(k338),mean(k339),mean(k3310))
s33 <- c(sd(k331),sd(k332),sd(k333),sd(k334),sd(k335),sd(k336),sd(k337),sd(k338),sd(k339),
         sd(k3310))



means <- list(
  k22 = k22,
  k23 = k23,
  k24 = k24,
  k25 = k25,
  k26 = k26,
  k27 = k27,
  k28 = k28,
  k29 = k29,
  k30 = k30,
  k31 = k31,
  k32 = k32,
  k33 = k33
)

sds <- list(
  k22 = s22,
  k23 = s23,
  k24 = s24,
  k25 = s25,
  k26 = s26,
  k27 = s27,
  k28 = s28,
  k29 = s29,
  k30 = s30,
  k31 = s31,
  k32 = s32,
  k33 = s33
)


ks <- c(22,23,24,25,26,27,28,29,30,31,32,33)
x  <- 1:10

#importa plot scree error

par(mfrow = c(4, 3), mar = c(4, 4, 3, 1))

for (i in seq_along(ks)) {
  plot_scree_error(means[[i]], sds[[i]], ks[i])
}


# L'andamento delle curve della varianza spiegata cumulata dello spazio della matrice
# di Gram al variare della dimensionalità dello spazio embedding è simile per ogni
# k compreso tra 22 e 33. Possiamo quindi applicare il criterio dell'elbow per
# scegliere la dimensionalità embedding, fissandola a 5, cumulando circa il 70%
# della varianza degli spazi di Gram.

# scelta di k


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

# Ricorda di cambiare la dimensionalità embedding una volta fatti i conti

rv22[1] <- 1-cor(c(as.matrix(dist(embedding_1_22$embeddings_5))), c(as.matrix(vino1_22)))^2
rv22[2] <- 1-cor(c(as.matrix(dist(embedding_2_22$embeddings_5))), c(as.matrix(vino2_22)))^2
rv22[3] <- 1-cor(c(as.matrix(dist(embedding_3_22$embeddings_5))), c(as.matrix(vino3_22)))^2
rv22[4] <- 1-cor(c(as.matrix(dist(embedding_4_22$embeddings_5))), c(as.matrix(vino4_22)))^2
rv22[5] <- 1-cor(c(as.matrix(dist(embedding_5_22$embeddings_5))), c(as.matrix(vino5_22)))^2

rv23[1] <- 1-cor(c(as.matrix(dist(embedding_1_23$embeddings_5))), c(as.matrix(vino1_23)))^2
rv23[2] <- 1-cor(c(as.matrix(dist(embedding_2_23$embeddings_5))), c(as.matrix(vino2_23)))^2
rv23[3] <- 1-cor(c(as.matrix(dist(embedding_3_23$embeddings_5))), c(as.matrix(vino3_23)))^2
rv23[4] <- 1-cor(c(as.matrix(dist(embedding_4_23$embeddings_5))), c(as.matrix(vino4_23)))^2
rv23[5] <- 1-cor(c(as.matrix(dist(embedding_5_23$embeddings_5))), c(as.matrix(vino5_23)))^2

rv24[1] <- 1-cor(c(as.matrix(dist(embedding_1_24$embeddings_5))), c(as.matrix(vino1_24)))^2
rv24[2] <- 1-cor(c(as.matrix(dist(embedding_2_24$embeddings_5))), c(as.matrix(vino2_24)))^2
rv24[3] <- 1-cor(c(as.matrix(dist(embedding_3_24$embeddings_5))), c(as.matrix(vino3_24)))^2
rv24[4] <- 1-cor(c(as.matrix(dist(embedding_4_24$embeddings_5))), c(as.matrix(vino4_24)))^2
rv24[5] <- 1-cor(c(as.matrix(dist(embedding_5_24$embeddings_5))), c(as.matrix(vino5_24)))^2

rv25[1] <- 1-cor(c(as.matrix(dist(embedding_1_25$embeddings_5))), c(as.matrix(vino1_25)))^2
rv25[2] <- 1-cor(c(as.matrix(dist(embedding_2_25$embeddings_5))), c(as.matrix(vino2_25)))^2
rv25[3] <- 1-cor(c(as.matrix(dist(embedding_3_25$embeddings_5))), c(as.matrix(vino3_25)))^2
rv25[4] <- 1-cor(c(as.matrix(dist(embedding_4_25$embeddings_5))), c(as.matrix(vino4_25)))^2
rv25[5] <- 1-cor(c(as.matrix(dist(embedding_5_25$embeddings_5))), c(as.matrix(vino5_25)))^2

rv26[1] <- 1-cor(c(as.matrix(dist(embedding_1_26$embeddings_5))), c(as.matrix(vino1_26)))^2
rv26[2] <- 1-cor(c(as.matrix(dist(embedding_2_26$embeddings_5))), c(as.matrix(vino2_26)))^2
rv26[3] <- 1-cor(c(as.matrix(dist(embedding_3_26$embeddings_5))), c(as.matrix(vino3_26)))^2
rv26[4] <- 1-cor(c(as.matrix(dist(embedding_4_26$embeddings_5))), c(as.matrix(vino4_26)))^2
rv26[5] <- 1-cor(c(as.matrix(dist(embedding_5_26$embeddings_5))), c(as.matrix(vino5_26)))^2

rv27[1] <- 1-cor(c(as.matrix(dist(embedding_1_27$embeddings_5))), c(as.matrix(vino1_27)))^2
rv27[2] <- 1-cor(c(as.matrix(dist(embedding_2_27$embeddings_5))), c(as.matrix(vino2_27)))^2
rv27[3] <- 1-cor(c(as.matrix(dist(embedding_3_27$embeddings_5))), c(as.matrix(vino3_27)))^2
rv27[4] <- 1-cor(c(as.matrix(dist(embedding_4_27$embeddings_5))), c(as.matrix(vino4_27)))^2
rv27[5] <- 1-cor(c(as.matrix(dist(embedding_5_27$embeddings_5))), c(as.matrix(vino5_27)))^2

rv28[1] <- 1-cor(c(as.matrix(dist(embedding_1_28$embeddings_5))), c(as.matrix(vino1_28)))^2
rv28[2] <- 1-cor(c(as.matrix(dist(embedding_2_28$embeddings_5))), c(as.matrix(vino2_28)))^2
rv28[3] <- 1-cor(c(as.matrix(dist(embedding_3_28$embeddings_5))), c(as.matrix(vino3_28)))^2
rv28[4] <- 1-cor(c(as.matrix(dist(embedding_4_28$embeddings_5))), c(as.matrix(vino4_28)))^2
rv28[5] <- 1-cor(c(as.matrix(dist(embedding_5_28$embeddings_5))), c(as.matrix(vino5_28)))^2

rv29[1] <- 1-cor(c(as.matrix(dist(embedding_1_29$embeddings_5))), c(as.matrix(vino1_29)))^2
rv29[2] <- 1-cor(c(as.matrix(dist(embedding_2_29$embeddings_5))), c(as.matrix(vino2_29)))^2
rv29[3] <- 1-cor(c(as.matrix(dist(embedding_3_29$embeddings_5))), c(as.matrix(vino3_29)))^2
rv29[4] <- 1-cor(c(as.matrix(dist(embedding_4_29$embeddings_5))), c(as.matrix(vino4_29)))^2
rv29[5] <- 1-cor(c(as.matrix(dist(embedding_5_29$embeddings_5))), c(as.matrix(vino5_29)))^2

rv30[1] <- 1-cor(c(as.matrix(dist(embedding_1_30$embeddings_5))), c(as.matrix(vino1_30)))^2
rv30[2] <- 1-cor(c(as.matrix(dist(embedding_2_30$embeddings_5))), c(as.matrix(vino2_30)))^2
rv30[3] <- 1-cor(c(as.matrix(dist(embedding_3_30$embeddings_5))), c(as.matrix(vino3_30)))^2
rv30[4] <- 1-cor(c(as.matrix(dist(embedding_4_30$embeddings_5))), c(as.matrix(vino4_30)))^2
rv30[5] <- 1-cor(c(as.matrix(dist(embedding_5_30$embeddings_5))), c(as.matrix(vino5_30)))^2

rv31[1] <- 1-cor(c(as.matrix(dist(embedding_1_31$embeddings_5))), c(as.matrix(vino1_31)))^2
rv31[2] <- 1-cor(c(as.matrix(dist(embedding_2_31$embeddings_5))), c(as.matrix(vino2_31)))^2
rv31[3] <- 1-cor(c(as.matrix(dist(embedding_3_31$embeddings_5))), c(as.matrix(vino3_31)))^2
rv31[4] <- 1-cor(c(as.matrix(dist(embedding_4_31$embeddings_5))), c(as.matrix(vino4_31)))^2
rv31[5] <- 1-cor(c(as.matrix(dist(embedding_5_31$embeddings_5))), c(as.matrix(vino5_31)))^2

rv32[1] <- 1-cor(c(as.matrix(dist(embedding_1_32$embeddings_5))), c(as.matrix(vino1_32)))^2
rv32[2] <- 1-cor(c(as.matrix(dist(embedding_2_32$embeddings_5))), c(as.matrix(vino2_32)))^2
rv32[3] <- 1-cor(c(as.matrix(dist(embedding_3_32$embeddings_5))), c(as.matrix(vino3_32)))^2
rv32[4] <- 1-cor(c(as.matrix(dist(embedding_4_32$embeddings_5))), c(as.matrix(vino4_32)))^2
rv32[5] <- 1-cor(c(as.matrix(dist(embedding_5_32$embeddings_5))), c(as.matrix(vino5_32)))^2

rv33[1] <- 1-cor(c(as.matrix(dist(embedding_1_33$embeddings_5))), c(as.matrix(vino1_33)))^2
rv33[2] <- 1-cor(c(as.matrix(dist(embedding_2_33$embeddings_5))), c(as.matrix(vino2_33)))^2
rv33[3] <- 1-cor(c(as.matrix(dist(embedding_3_33$embeddings_5))), c(as.matrix(vino3_33)))^2
rv33[4] <- 1-cor(c(as.matrix(dist(embedding_4_33$embeddings_5))), c(as.matrix(vino4_33)))^2
rv33[5] <- 1-cor(c(as.matrix(dist(embedding_5_33$embeddings_5))), c(as.matrix(vino5_33)))^2


medie_rv <- c(mean(rv22),mean(rv23),mean(rv24),mean(rv25),
              mean(rv26),mean(rv27),mean(rv28),mean(rv29),mean(rv30),mean(rv31),
              mean(rv32),mean(rv33))
sd_rv <- c(sd(rv22),sd(rv23),sd(rv24),sd(rv25),sd(rv26),sd(rv27),sd(rv28),sd(rv29),
           sd(rv30),sd(rv31),sd(rv32),sd(rv33))


plot_rv_error <- function(mean, sd) {
  ylim <- range(mean - sd, mean + sd)
  
  plot(c(22:33), mean, type = "b", pch = 19,
       ylim = ylim,
       xlab = "k",
       ylab = "Varianza residua")
  
  arrows(c(22:33), mean - sd,
         c(22:33), mean + sd,
         angle = 90, code = 3, length = 0.05)
}

par(mfrow=c(1,1))

plot_rv_error(medie_rv, sd_rv)

# La varianza residua al variare di k è, in media, molto stabile, seppur
# con una deviazione standard relativamente elevata. Possiamo scegliere
# k=27, essendo il valore di k che minimizza la varianza residua.

# confronto con PCA

pca1 <- c(54.5, 27.1, 8.2, 5.3, 2.8, 1.1, 0.7, 0.3, 0.1, 0)
pca2 <- c(56.3, 25.9, 7.8, 5, 2.8, 1.2, 0.7, 0.3, 0, 0)
pca3 <- c(54.9, 26.8, 8.3, 5.1, 2.6, 1.2, 0.7, 0.3, 0.1, 0)
pca4 <- c(55.8, 26.4, 7.9, 5.1, 2.7, 1.1, 0.7, 0.3, 0.1, 0)
pca5 <- c(56, 26, 7.8, 5.1, 2.8, 1.2, 0.7, 0.3, 0, 0)

medie_pca <- c(54.5, 27.1, 8.2, 5.3, 2.8, 1.1, 0.7, 0.3, 0.1, 0)
sd_pca <- c(0.7648529, 0.5128353, 0.2345208, 0.1095445, 0.08944272, 0.05477226,
            0, 0, 0.05477226, 0)

# importa plot pca error

plot_pca_error(medie_pca, sd_pca)

# Le prime due componenti principali, da sole, cumulano circa l'80% della varianza
# nello spazio delle features originali standardizzate. Possiamo affermare che
# le componenti principali siano molto più efficaci nel cumulare varianza nello
# spazio originale rispetto a quanto gli autovalori della matrice di Gram
# dell'ISOMAP non lo facciano per quest'ultima.


library(SMFilter)

# lavoro con embedding 5-dimensionali sia per PCA che per ISOMAP.


a1 <- sqrt(FDist2(as.matrix(dist(embedding_1_27$embeddings_5)), as.matrix(vino1_27)))
a2 <- sqrt(FDist2(as.matrix(vino_euc_1), as.matrix(dist(comprinc_vino1$scores[,1:5]))))

b1 <- sqrt(FDist2(as.matrix(dist(embedding_2_27$embeddings_5)), as.matrix(vino2_27)))
b2 <- sqrt(FDist2(as.matrix(vino_euc_2), as.matrix(dist(comprinc_vino2$scores[,1:5]))))

c1 <- sqrt(FDist2(as.matrix(dist(embedding_3_27$embeddings_5)), as.matrix(vino3_27)))
c2 <- sqrt(FDist2(as.matrix(vino_euc_3), as.matrix(dist(comprinc_vino3$scores[,1:5]))))

d1 <- sqrt(FDist2(as.matrix(dist(embedding_4_27$embeddings_5)), as.matrix(vino4_27)))
d2 <- sqrt(FDist2(as.matrix(vino_euc_4), as.matrix(dist(comprinc_vino4$scores[,1:5]))))

e1 <- sqrt(FDist2(as.matrix(dist(embedding_5_27$embeddings_5)), as.matrix(vino5_27)))
e2 <- sqrt(FDist2(as.matrix(vino_euc_5), as.matrix(dist(comprinc_vino5$scores[,1:5]))))

confr_isomap <- c(mean(a1,b1,c1,d1,e1),sd(c(a1,b1,c1,d1,e1)))
confr_pca <- c(mean(a2,b2,c2,d2,e2),sd(c(a2,b2,c2,d2,e2)))

confr_isomap # media = 838.84960, sd = 60.82591
confr_pca # media = 250.67578, sd = 9.15406

# importa stress kruskal

stress_iso_1 <- stress_kruskal(vino1_27, embedding_1_27$embeddings_5)
stress_iso_2 <- stress_kruskal(vino2_27, embedding_2_27$embeddings_5)
stress_iso_3 <- stress_kruskal(vino3_27, embedding_3_27$embeddings_5)
stress_iso_4 <- stress_kruskal(vino4_27, embedding_4_27$embeddings_5)
stress_iso_5 <- stress_kruskal(vino5_27, embedding_5_27$embeddings_5)

stress_pca_1 <- stress_kruskal(
  vino_euc_1,
  comprinc_vino1$scores[, 1:5]
)

stress_pca_2 <- stress_kruskal(
  vino_euc_2,
  comprinc_vino2$scores[, 1:5]
)

stress_pca_3 <- stress_kruskal(
  vino_euc_3,
  comprinc_vino3$scores[, 1:5]
)

stress_pca_4 <- stress_kruskal(
  vino_euc_4,
  comprinc_vino4$scores[, 1:5]
)

stress_pca_5 <- stress_kruskal(
  vino_euc_5,
  comprinc_vino5$scores[, 1:5]
)


mean(stress_iso_1, stress_iso_2, stress_iso_3, stress_iso_4, stress_iso_5)
sd(c(stress_iso_1, stress_iso_2, stress_iso_3, stress_iso_4, stress_iso_5))

mean(stress_pca_1, stress_pca_2, stress_pca_3, stress_pca_4, stress_pca_5)
sd(c(stress_pca_1, stress_pca_2, stress_pca_3, stress_pca_4, stress_pca_5))


#ISOMAP: media: 0.03233069, sd: 0.006667722
#PCA: media: 0.01627682, sd: 0.0005918626


# In questo caso, stanti le scelte di p e k precedentemente discusse, a
# parità di costo in termini di memoria, possiamo
# asserire come la PCA presenti una minor distorsione delle distanze euclidee
# nello spazio delle features rispetto a quella apportata dall'ISOMAP
# nei confronti delle distanze geodetiche approssimate.



# importa trustworthiness


trust_1_pca <- trustworthiness(vinone_1, comprinc_vino1$scores[,1:5],45)
trust_2_pca <- trustworthiness(vinone_2, comprinc_vino2$scores[,1:5],45)
trust_3_pca <- trustworthiness(vinone_3, comprinc_vino3$scores[,1:5],45)
trust_4_pca <- trustworthiness(vinone_4, comprinc_vino4$scores[,1:5],45)
trust_5_pca <- trustworthiness(vinone_5, comprinc_vino5$scores[,1:5],45)

trust_1_isomap <- trustworthiness(as.matrix(vino1_27), embedding_1_27$embeddings_5,45)
trust_2_isomap <- trustworthiness(as.matrix(vino2_27), embedding_2_27$embeddings_5,45)
trust_3_isomap <- trustworthiness(as.matrix(vino3_27), embedding_3_27$embeddings_5,45)
trust_4_isomap <- trustworthiness(as.matrix(vino4_27), embedding_4_27$embeddings_5,45)
trust_5_isomap <- trustworthiness(as.matrix(vino5_27), embedding_5_27$embeddings_5,45)

mean(c(trust_1_pca,trust_2_pca,trust_3_pca,trust_4_pca,trust_5_pca))
sd(c(trust_1_pca,trust_2_pca,trust_3_pca,trust_4_pca,trust_5_pca))

# media T. PCA: 0.9988915; sd: 7.719324e-05

mean(c(trust_1_isomap,trust_2_isomap,trust_3_isomap,trust_4_isomap,trust_5_isomap))
sd(c(trust_1_isomap,trust_2_isomap,trust_3_isomap,trust_4_isomap,trust_5_isomap))

# media T. ISOMAP: 0.985638, sd: 0.001144514

library(cluster)

# CLUSTERING
embedding_pca_1 <- comprinc_vino1$scores[,1:5]%*%t(comprinc_vino1$loadings[,1:5])
embedding_pca_2 <- comprinc_vino2$scores[,1:5]%*%t(comprinc_vino2$loadings[,1:5])
embedding_pca_3 <- comprinc_vino3$scores[,1:5]%*%t(comprinc_vino3$loadings[,1:5])
embedding_pca_4 <- comprinc_vino4$scores[,1:5]%*%t(comprinc_vino4$loadings[,1:5])
embedding_pca_5 <- comprinc_vino5$scores[,1:5]%*%t(comprinc_vino5$loadings[,1:5])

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



clustering_isomap_1_2 <- pam(embedding_1_27$embeddings_5, 2)
clustering_isomap_1_3 <- pam(embedding_1_27$embeddings_5, 3)
clustering_isomap_1_4 <- pam(embedding_1_27$embeddings_5, 4)
clustering_isomap_1_5 <- pam(embedding_1_27$embeddings_5, 5)
clustering_isomap_1_6 <- pam(embedding_1_27$embeddings_5, 6)
clustering_isomap_1_7 <- pam(embedding_1_27$embeddings_5, 7)
clustering_isomap_1_8 <- pam(embedding_1_27$embeddings_5, 8)
clustering_isomap_1_9 <- pam(embedding_1_27$embeddings_5, 9)
clustering_isomap_1_10 <- pam(embedding_1_27$embeddings_5, 10)

clustering_isomap_2_2 <- pam(embedding_2_27$embeddings_5, 2)
clustering_isomap_2_3 <- pam(embedding_2_27$embeddings_5, 3)
clustering_isomap_2_4 <- pam(embedding_2_27$embeddings_5, 4)
clustering_isomap_2_5 <- pam(embedding_2_27$embeddings_5, 5)
clustering_isomap_2_6 <- pam(embedding_2_27$embeddings_5, 6)
clustering_isomap_2_7 <- pam(embedding_2_27$embeddings_5, 7)
clustering_isomap_2_8 <- pam(embedding_2_27$embeddings_5, 8)
clustering_isomap_2_9 <- pam(embedding_2_27$embeddings_5, 9)
clustering_isomap_2_10 <- pam(embedding_2_27$embeddings_5, 10)

clustering_isomap_3_2 <- pam(embedding_3_27$embeddings_5, 2)
clustering_isomap_3_3 <- pam(embedding_3_27$embeddings_5, 3)
clustering_isomap_3_4 <- pam(embedding_3_27$embeddings_5, 4)
clustering_isomap_3_5 <- pam(embedding_3_27$embeddings_5, 5)
clustering_isomap_3_6 <- pam(embedding_3_27$embeddings_5, 6)
clustering_isomap_3_7 <- pam(embedding_3_27$embeddings_5, 7)
clustering_isomap_3_8 <- pam(embedding_3_27$embeddings_5, 8)
clustering_isomap_3_9 <- pam(embedding_3_27$embeddings_5, 9)
clustering_isomap_3_10 <- pam(embedding_3_27$embeddings_5, 10)

clustering_isomap_4_2 <- pam(embedding_4_27$embeddings_5, 2)
clustering_isomap_4_3 <- pam(embedding_4_27$embeddings_5, 3)
clustering_isomap_4_4 <- pam(embedding_4_27$embeddings_5, 4)
clustering_isomap_4_5 <- pam(embedding_4_27$embeddings_5, 5)
clustering_isomap_4_6 <- pam(embedding_4_27$embeddings_5, 6)
clustering_isomap_4_7 <- pam(embedding_4_27$embeddings_5, 7)
clustering_isomap_4_8 <- pam(embedding_4_27$embeddings_5, 8)
clustering_isomap_4_9 <- pam(embedding_4_27$embeddings_5, 9)
clustering_isomap_4_10 <- pam(embedding_4_27$embeddings_5, 10)

clustering_isomap_5_2 <- pam(embedding_5_27$embeddings_5, 2)
clustering_isomap_5_3 <- pam(embedding_5_27$embeddings_5, 3)
clustering_isomap_5_4 <- pam(embedding_5_27$embeddings_5, 4)
clustering_isomap_5_5 <- pam(embedding_5_27$embeddings_5, 5)
clustering_isomap_5_6 <- pam(embedding_5_27$embeddings_5, 6)
clustering_isomap_5_7 <- pam(embedding_5_27$embeddings_5, 7)
clustering_isomap_5_8 <- pam(embedding_5_27$embeddings_5, 8)
clustering_isomap_5_9 <- pam(embedding_5_27$embeddings_5, 9)
clustering_isomap_5_10 <- pam(embedding_5_27$embeddings_5, 10)


isomap1 <- c(cluster.stats(vino1_27, clustering_isomap_1_2$clustering)$ch,
             cluster.stats(vino1_27, clustering_isomap_1_3$clustering)$ch,
             cluster.stats(vino1_27, clustering_isomap_1_4$clustering)$ch,
             cluster.stats(vino1_27, clustering_isomap_1_5$clustering)$ch,
             cluster.stats(vino1_27, clustering_isomap_1_6$clustering)$ch,
             cluster.stats(vino1_27, clustering_isomap_1_7$clustering)$ch,
             cluster.stats(vino1_27, clustering_isomap_1_8$clustering)$ch,
             cluster.stats(vino1_27, clustering_isomap_1_9$clustering)$ch,
             cluster.stats(vino1_27, clustering_isomap_1_10$clustering)$ch)

isomap2 <- c(cluster.stats(vino2_27, clustering_isomap_2_2$clustering)$ch,
             cluster.stats(vino2_27, clustering_isomap_2_3$clustering)$ch,
             cluster.stats(vino2_27, clustering_isomap_2_4$clustering)$ch,
             cluster.stats(vino2_27, clustering_isomap_2_5$clustering)$ch,
             cluster.stats(vino2_27, clustering_isomap_2_6$clustering)$ch,
             cluster.stats(vino2_27, clustering_isomap_2_7$clustering)$ch,
             cluster.stats(vino2_27, clustering_isomap_2_8$clustering)$ch,
             cluster.stats(vino2_27, clustering_isomap_2_9$clustering)$ch,
             cluster.stats(vino2_27, clustering_isomap_2_10$clustering)$ch)

isomap3 <- c(cluster.stats(vino3_27, clustering_isomap_3_2$clustering)$ch,
             cluster.stats(vino3_27, clustering_isomap_3_3$clustering)$ch,
             cluster.stats(vino3_27, clustering_isomap_3_4$clustering)$ch,
             cluster.stats(vino3_27, clustering_isomap_3_5$clustering)$ch,
             cluster.stats(vino3_27, clustering_isomap_3_6$clustering)$ch,
             cluster.stats(vino3_27, clustering_isomap_3_7$clustering)$ch,
             cluster.stats(vino3_27, clustering_isomap_3_8$clustering)$ch,
             cluster.stats(vino3_27, clustering_isomap_3_9$clustering)$ch,
             cluster.stats(vino3_27, clustering_isomap_3_10$clustering)$ch)

isomap4 <- c(cluster.stats(vino4_27, clustering_isomap_4_2$clustering)$ch,
             cluster.stats(vino4_27, clustering_isomap_4_3$clustering)$ch,
             cluster.stats(vino4_27, clustering_isomap_4_4$clustering)$ch,
             cluster.stats(vino4_27, clustering_isomap_4_5$clustering)$ch,
             cluster.stats(vino4_27, clustering_isomap_4_6$clustering)$ch,
             cluster.stats(vino4_27, clustering_isomap_4_7$clustering)$ch,
             cluster.stats(vino4_27, clustering_isomap_4_8$clustering)$ch,
             cluster.stats(vino4_27, clustering_isomap_4_9$clustering)$ch,
             cluster.stats(vino4_27, clustering_isomap_4_10$clustering)$ch)

isomap5 <- c(cluster.stats(vino5_27, clustering_isomap_5_2$clustering)$ch,
             cluster.stats(vino5_27, clustering_isomap_5_3$clustering)$ch,
             cluster.stats(vino5_27, clustering_isomap_5_4$clustering)$ch,
             cluster.stats(vino5_27, clustering_isomap_5_5$clustering)$ch,
             cluster.stats(vino5_27, clustering_isomap_5_6$clustering)$ch,
             cluster.stats(vino5_27, clustering_isomap_5_7$clustering)$ch,
             cluster.stats(vino5_27, clustering_isomap_5_8$clustering)$ch,
             cluster.stats(vino5_27, clustering_isomap_5_9$clustering)$ch,
             cluster.stats(vino5_27, clustering_isomap_5_10$clustering)$ch)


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

isomap_medie # massimizzo per 4 cluster
isomap_sd

pca_medie # massimizzo per 2 cluster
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




isomap1_2_asw <- mean(silhouette(clustering_isomap_1_2$clustering, vino1_27)[,3])
isomap1_3_asw <- mean(silhouette(clustering_isomap_1_3$clustering, vino1_27)[,3])
isomap1_4_asw <- mean(silhouette(clustering_isomap_1_4$clustering, vino1_27)[,3])
isomap1_5_asw <- mean(silhouette(clustering_isomap_1_5$clustering, vino1_27)[,3])
isomap1_6_asw <- mean(silhouette(clustering_isomap_1_6$clustering, vino1_27)[,3])
isomap1_7_asw <- mean(silhouette(clustering_isomap_1_7$clustering, vino1_27)[,3])
isomap1_8_asw <- mean(silhouette(clustering_isomap_1_8$clustering, vino1_27)[,3])
isomap1_9_asw <- mean(silhouette(clustering_isomap_1_9$clustering, vino1_27)[,3])
isomap1_10_asw <- mean(silhouette(clustering_isomap_1_10$clustering, vino1_27)[,3])

isomap2_2_asw <- mean(silhouette(clustering_isomap_2_2$clustering, vino2_27)[,3])
isomap2_3_asw <- mean(silhouette(clustering_isomap_2_3$clustering, vino2_27)[,3])
isomap2_4_asw <- mean(silhouette(clustering_isomap_2_4$clustering, vino2_27)[,3])
isomap2_5_asw <- mean(silhouette(clustering_isomap_2_5$clustering, vino2_27)[,3])
isomap2_6_asw <- mean(silhouette(clustering_isomap_2_6$clustering, vino2_27)[,3])
isomap2_7_asw <- mean(silhouette(clustering_isomap_2_7$clustering, vino2_27)[,3])
isomap2_8_asw <- mean(silhouette(clustering_isomap_2_8$clustering, vino2_27)[,3])
isomap2_9_asw <- mean(silhouette(clustering_isomap_2_9$clustering, vino2_27)[,3])
isomap2_10_asw <- mean(silhouette(clustering_isomap_2_10$clustering, vino2_27)[,3])

isomap3_2_asw <- mean(silhouette(clustering_isomap_3_2$clustering, vino3_27)[,3])
isomap3_3_asw <- mean(silhouette(clustering_isomap_3_3$clustering, vino3_27)[,3])
isomap3_4_asw <- mean(silhouette(clustering_isomap_3_4$clustering, vino3_27)[,3])
isomap3_5_asw <- mean(silhouette(clustering_isomap_3_5$clustering, vino3_27)[,3])
isomap3_6_asw <- mean(silhouette(clustering_isomap_3_6$clustering, vino3_27)[,3])
isomap3_7_asw <- mean(silhouette(clustering_isomap_3_7$clustering, vino3_27)[,3])
isomap3_8_asw <- mean(silhouette(clustering_isomap_3_8$clustering, vino3_27)[,3])
isomap3_9_asw <- mean(silhouette(clustering_isomap_3_9$clustering, vino3_27)[,3])
isomap3_10_asw <- mean(silhouette(clustering_isomap_3_10$clustering, vino3_27)[,3])

isomap4_2_asw <- mean(silhouette(clustering_isomap_4_2$clustering, vino4_27)[,3])
isomap4_3_asw <- mean(silhouette(clustering_isomap_4_3$clustering, vino4_27)[,3])
isomap4_4_asw <- mean(silhouette(clustering_isomap_4_4$clustering, vino4_27)[,3])
isomap4_5_asw <- mean(silhouette(clustering_isomap_4_5$clustering, vino4_27)[,3])
isomap4_6_asw <- mean(silhouette(clustering_isomap_4_6$clustering, vino4_27)[,3])
isomap4_7_asw <- mean(silhouette(clustering_isomap_4_7$clustering, vino4_27)[,3])
isomap4_8_asw <- mean(silhouette(clustering_isomap_4_8$clustering, vino4_27)[,3])
isomap4_9_asw <- mean(silhouette(clustering_isomap_4_9$clustering, vino4_27)[,3])
isomap4_10_asw <- mean(silhouette(clustering_isomap_4_10$clustering, vino4_27)[,3])

isomap5_2_asw <- mean(silhouette(clustering_isomap_5_2$clustering, vino5_27)[,3])
isomap5_3_asw <- mean(silhouette(clustering_isomap_5_3$clustering, vino5_27)[,3])
isomap5_4_asw <- mean(silhouette(clustering_isomap_5_4$clustering, vino5_27)[,3])
isomap5_5_asw <- mean(silhouette(clustering_isomap_5_5$clustering, vino5_27)[,3])
isomap5_6_asw <- mean(silhouette(clustering_isomap_5_6$clustering, vino5_27)[,3])
isomap5_7_asw <- mean(silhouette(clustering_isomap_5_7$clustering, vino5_27)[,3])
isomap5_8_asw <- mean(silhouette(clustering_isomap_5_8$clustering, vino5_27)[,3])
isomap5_9_asw <- mean(silhouette(clustering_isomap_5_9$clustering, vino5_27)[,3])
isomap5_10_asw <- mean(silhouette(clustering_isomap_5_10$clustering, vino5_27)[,3])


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

pca_asw_medie # massimizzo per 2 cluster
pca_asw_sd

isomap_asw_medie # massimizzo per 2 cluster
isomap_asw_sd



# CHC e ASW per PCA su distanze geodetiche stimate


pca1_bis <- c(cluster.stats(vino1_27, clustering_pca_1_2$clustering)$ch,
              cluster.stats(vino1_27, clustering_pca_1_3$clustering)$ch,
              cluster.stats(vino1_27, clustering_pca_1_4$clustering)$ch,
              cluster.stats(vino1_27, clustering_pca_1_5$clustering)$ch,
              cluster.stats(vino1_27, clustering_pca_1_6$clustering)$ch,
              cluster.stats(vino1_27, clustering_pca_1_7$clustering)$ch,
              cluster.stats(vino1_27, clustering_pca_1_8$clustering)$ch,
              cluster.stats(vino1_27, clustering_pca_1_9$clustering)$ch,
              cluster.stats(vino1_27, clustering_pca_1_10$clustering)$ch)

pca2_bis <- c(cluster.stats(vino2_27, clustering_pca_2_2$clustering)$ch,
              cluster.stats(vino2_27, clustering_pca_2_3$clustering)$ch,
              cluster.stats(vino2_27, clustering_pca_2_4$clustering)$ch,
              cluster.stats(vino2_27, clustering_pca_2_5$clustering)$ch,
              cluster.stats(vino2_27, clustering_pca_2_6$clustering)$ch,
              cluster.stats(vino2_27, clustering_pca_2_7$clustering)$ch,
              cluster.stats(vino2_27, clustering_pca_2_8$clustering)$ch,
              cluster.stats(vino2_27, clustering_pca_2_9$clustering)$ch,
              cluster.stats(vino2_27, clustering_pca_2_10$clustering)$ch)

pca3_bis <- c(cluster.stats(vino3_27, clustering_pca_3_2$clustering)$ch,
              cluster.stats(vino3_27, clustering_pca_3_3$clustering)$ch,
              cluster.stats(vino3_27, clustering_pca_3_4$clustering)$ch,
              cluster.stats(vino3_27, clustering_pca_3_5$clustering)$ch,
              cluster.stats(vino3_27, clustering_pca_3_6$clustering)$ch,
              cluster.stats(vino3_27, clustering_pca_3_7$clustering)$ch,
              cluster.stats(vino3_27, clustering_pca_3_8$clustering)$ch,
              cluster.stats(vino3_27, clustering_pca_3_9$clustering)$ch,
              cluster.stats(vino3_27, clustering_pca_3_10$clustering)$ch)

pca4_bis <- c(cluster.stats(vino4_27, clustering_pca_4_2$clustering)$ch,
              cluster.stats(vino4_27, clustering_pca_4_3$clustering)$ch,
              cluster.stats(vino4_27, clustering_pca_4_4$clustering)$ch,
              cluster.stats(vino4_27, clustering_pca_4_5$clustering)$ch,
              cluster.stats(vino4_27, clustering_pca_4_6$clustering)$ch,
              cluster.stats(vino4_27, clustering_pca_4_7$clustering)$ch,
              cluster.stats(vino4_27, clustering_pca_4_8$clustering)$ch,
              cluster.stats(vino4_27, clustering_pca_4_9$clustering)$ch,
              cluster.stats(vino4_27, clustering_pca_4_10$clustering)$ch)

pca5_bis <- c(cluster.stats(vino5_27, clustering_pca_5_2$clustering)$ch,
              cluster.stats(vino5_27, clustering_pca_5_3$clustering)$ch,
              cluster.stats(vino5_27, clustering_pca_5_4$clustering)$ch,
              cluster.stats(vino5_27, clustering_pca_5_5$clustering)$ch,
              cluster.stats(vino5_27, clustering_pca_5_6$clustering)$ch,
              cluster.stats(vino5_27, clustering_pca_5_7$clustering)$ch,
              cluster.stats(vino5_27, clustering_pca_5_8$clustering)$ch,
              cluster.stats(vino5_27, clustering_pca_5_9$clustering)$ch,
              cluster.stats(vino5_27, clustering_pca_5_10$clustering)$ch)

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



pca1_2_asw_bis <- mean(silhouette(clustering_pca_1_2$clustering, vino1_27)[,3])
pca1_3_asw_bis <- mean(silhouette(clustering_pca_1_3$clustering, vino1_27)[,3])
pca1_4_asw_bis <- mean(silhouette(clustering_pca_1_4$clustering, vino1_27)[,3])
pca1_5_asw_bis <- mean(silhouette(clustering_pca_1_5$clustering, vino1_27)[,3])
pca1_6_asw_bis <- mean(silhouette(clustering_pca_1_6$clustering, vino1_27)[,3])
pca1_7_asw_bis <- mean(silhouette(clustering_pca_1_7$clustering, vino1_27)[,3])
pca1_8_asw_bis <- mean(silhouette(clustering_pca_1_8$clustering, vino1_27)[,3])
pca1_9_asw_bis <- mean(silhouette(clustering_pca_1_9$clustering, vino1_27)[,3])
pca1_10_asw_bis <- mean(silhouette(clustering_pca_1_10$clustering, vino1_27)[,3])

pca2_2_asw_bis <- mean(silhouette(clustering_pca_2_2$clustering, vino2_27)[,3])
pca2_3_asw_bis <- mean(silhouette(clustering_pca_2_3$clustering, vino2_27)[,3])
pca2_4_asw_bis <- mean(silhouette(clustering_pca_2_4$clustering, vino2_27)[,3])
pca2_5_asw_bis <- mean(silhouette(clustering_pca_2_5$clustering, vino2_27)[,3])
pca2_6_asw_bis <- mean(silhouette(clustering_pca_2_6$clustering, vino2_27)[,3])
pca2_7_asw_bis <- mean(silhouette(clustering_pca_2_7$clustering, vino2_27)[,3])
pca2_8_asw_bis <- mean(silhouette(clustering_pca_2_8$clustering, vino2_27)[,3])
pca2_9_asw_bis <- mean(silhouette(clustering_pca_2_9$clustering, vino2_27)[,3])
pca2_10_asw_bis <- mean(silhouette(clustering_pca_2_10$clustering, vino2_27)[,3])

pca3_2_asw_bis <- mean(silhouette(clustering_pca_3_2$clustering, vino3_27)[,3])
pca3_3_asw_bis <- mean(silhouette(clustering_pca_3_3$clustering, vino3_27)[,3])
pca3_4_asw_bis <- mean(silhouette(clustering_pca_3_4$clustering, vino3_27)[,3])
pca3_5_asw_bis <- mean(silhouette(clustering_pca_3_5$clustering, vino3_27)[,3])
pca3_6_asw_bis <- mean(silhouette(clustering_pca_3_6$clustering, vino3_27)[,3])
pca3_7_asw_bis <- mean(silhouette(clustering_pca_3_7$clustering, vino3_27)[,3])
pca3_8_asw_bis <- mean(silhouette(clustering_pca_3_8$clustering, vino3_27)[,3])
pca3_9_asw_bis <- mean(silhouette(clustering_pca_3_9$clustering, vino3_27)[,3])
pca3_10_asw_bis <- mean(silhouette(clustering_pca_3_10$clustering, vino3_27)[,3])

pca4_2_asw_bis <- mean(silhouette(clustering_pca_4_2$clustering, vino4_27)[,3])
pca4_3_asw_bis <- mean(silhouette(clustering_pca_4_3$clustering, vino4_27)[,3])
pca4_4_asw_bis <- mean(silhouette(clustering_pca_4_4$clustering, vino4_27)[,3])
pca4_5_asw_bis <- mean(silhouette(clustering_pca_4_5$clustering, vino4_27)[,3])
pca4_6_asw_bis <- mean(silhouette(clustering_pca_4_6$clustering, vino4_27)[,3])
pca4_7_asw_bis <- mean(silhouette(clustering_pca_4_7$clustering, vino4_27)[,3])
pca4_8_asw_bis <- mean(silhouette(clustering_pca_4_8$clustering, vino4_27)[,3])
pca4_9_asw_bis <- mean(silhouette(clustering_pca_4_9$clustering, vino4_27)[,3])
pca4_10_asw_bis <- mean(silhouette(clustering_pca_4_10$clustering, vino4_27)[,3])

pca5_2_asw_bis <- mean(silhouette(clustering_pca_5_2$clustering, vino5_27)[,3])
pca5_3_asw_bis <- mean(silhouette(clustering_pca_5_3$clustering, vino5_27)[,3])
pca5_4_asw_bis <- mean(silhouette(clustering_pca_5_4$clustering, vino5_27)[,3])
pca5_5_asw_bis <- mean(silhouette(clustering_pca_5_5$clustering, vino5_27)[,3])
pca5_6_asw_bis <- mean(silhouette(clustering_pca_5_6$clustering, vino5_27)[,3])
pca5_7_asw_bis <- mean(silhouette(clustering_pca_5_7$clustering, vino5_27)[,3])
pca5_8_asw_bis <- mean(silhouette(clustering_pca_5_8$clustering, vino5_27)[,3])
pca5_9_asw_bis <- mean(silhouette(clustering_pca_5_9$clustering, vino5_27)[,3])
pca5_10_asw_bis <- mean(silhouette(clustering_pca_5_10$clustering, vino5_27)[,3])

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

save.image("workspace_2_temp.RData")
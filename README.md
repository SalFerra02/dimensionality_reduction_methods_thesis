This repository contains all of the R scripts used for my BSc thesis in Statistical Learning, dealing with Dimensionality Reduction Methods, in particular PCA, MDS, and ISOMAP.

The thesis is composed of three main parts: a theoretical and didactic introduction, a graphical part, in which PCA and ISOMAP applications are shown on the Swiss Roll, and a benchmark on three different datasets (Wine Dataset, Dry Bean Dataset, and TCGA Cancer Dataset), with its most relevant result being a k-Medoids clustering improvement on the Cancer dataset (~6x increase in Calinski-Harabasz and ~3x in Average Silhouette Width for k=5) by applying ISOMAP embeddings in the Principal Component space.

Note: in order to load the Cancer dataset, you should first download it from the UCI Machine Learning Repository (https://archive.ics.uci.edu/dataset/401/gene+expression+cancer+rna+seq) and then extract the data.csv file in the datasets/genes folder.

Language: Italian

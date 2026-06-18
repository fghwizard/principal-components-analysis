install.packages("corrr")
library('corrr')

install.packages("FactoMineR")
library("FactoMineR")

library("factoextra")
library("devtools")

#Visualizacion de la bases de datos#
head(dataguasimo)

#Delimitar la matriz de datos para trabajar con la matriz completa
Data_2 <- data.matrix(dataguasimo)
Data <- data.matrix(dataguasimo)[1:36, 1681:2383]

#Delimitar la matriz de datos para trabajar con la region de huella digital
Data_Fingerprint_2 <- dataguasimo[, 1681:2383]
#Eliminar la columna "clase" antes del analisis de PCA#
Data_Fingerprint <- Data_Fingerprint_2 [, -703]

######################
#Paso 1. realizar el Analisis de Conglomerados Jerarquicos

# Compute hierarchical clustering and cut into 2 clusters
res <- hcut(Data, k = 3, stand = TRUE)
# Visualize
fviz_dend(res, rect = TRUE, cex = 1,
          k_colors = c("darkblue", "darkred", "darkgreen")) +   labs(title ="Clustering por muestra")

#Agrupacion de particion
# 1. Loading and preparing data
df <- scale(Data, center = TRUE, scale = FALSE)
# 2. Compute k-means
set.seed(123)
km.res <- kmeans(scale(Data), 3, iter.max = 10L, 
                 nstart = 2L, 
                 algorithm = c("Hartigan-Wong", "Lloyd", "Forgy", "MacQueen"), 
                 trace = FALSE)
library("factoextra")
fviz_cluster(km.res, data = df,
             palette = c("darkblue", "darkred", "darkgreen"),
             ggtheme = theme_minimal(),
             main = "Clustering por departamento") +   labs(title ="Clustering por departamento")

##################            

res.pca <- prcomp(Data, scale =TRUE, center = TRUE)


#fviz_pca_ind(): Graph of individuals
# Default plot
fviz_pca_ind(res.pca)

# Change title and axis labels
fviz_pca_ind(res.pca) +
  labs(title ="PCA Mucilago Guazimo", x = "PC1 (51%)", y = "PC2 (14.5%)")

# Change axis limits by specifying the min and max
fviz_pca_ind(res.pca) +
  xlim(-80, 80) + ylim (-60, 60) + geom_boxplot() labs(title ="PCA Mucilago Guazimo", x = "PC1 (51%)", y = "PC2 (14.5%)")
aes(res.pca)
# Use text only
fviz_pca_ind(res.pca, geom="text") +
  xlim(-80, 80) + ylim (-60, 60)  +
  labs(title ="PCA Mucilago Guazimo", x = "PC1 (44.6%)", y = "PC2 (19.8%)")

# Use points only
fviz_pca_ind(res.pca, geom="point") + 
  xlim(-80, 80) + ylim (-60, 60) +
  labs(title ="PCA Mucilago Guazimo", x = "PC1 (44.6%)", y = "PC2 (19.8%)")

# Change the size of points
fviz_pca_ind(res.pca, geom="point", pointsize = 2) +
  xlim(-80, 80) + ylim (-60, 60) +
  labs(title ="PCA Mucilago Guazimo", x = "PC1 (44.6%)", y = "PC2 (19.8%)")

# Change point color and theme
fviz_pca_ind(res.pca, col.ind = "blue") +
  xlim(-80, 80) + ylim (-60, 60) +
  theme_minimal() + labs(title ="PCA Mucilago Guazimo", x = "PC1 (44.6%)", y = "PC2 (19.8%)")

# Control automatically the color of individuals
# using the cos2 or the contributions
# cos2 = the quality of the individuals on the factor map
fviz_pca_ind(res.pca, col.ind="cos2") +
  xlim(-80, 80) + ylim (-60, 60) + labs(title ="PCA Mucilago Guazimo", x = "PC1 (44.6%)", y = "PC2 (19.8%)")

# Gradient color
fviz_pca_ind(res.pca, col.ind="cos2") +
  xlim(-80, 80) + ylim (-60, 60) +
  scale_color_gradient2(low="white", mid="blue",
                        high="red", midpoint=0.6) + labs(title ="PCA Mucilago Guazimo", x = "PC1 (44.6%)", y = "PC2 (19.8%)")

# Change the theme and use only points
fviz_pca_ind(res.pca, col.ind="cos2", geom = "point", pointsize = 4) +
  xlim(-80, 80) + ylim (-60,60) +
  scale_color_gradient2(low="white", mid="blue",
                        high="red", midpoint=0.6)+ theme_minimal() + labs(title ="PCA Mucilago Guazimo", x = "PC1 (44.6%)", y = "PC2 (19.8%)")

# Color by the contributions
fviz_pca_ind(res.pca, col.ind="contrib") +
  xlim(-80, 80) + ylim (-60, 60) +
  scale_color_gradient2(low="white", mid="blue",
                        high="red", midpoint=5) + labs(title ="PCA Mucilago Guazimo", x = "PC1 (44.6%)", y = "PC2 (19.8%)")

# Color individuals by groups
fviz_pca_ind(res.pca,  habillage=Data) +
  labs(x = "PC1 (44.6%)", y = "PC2 (19.8%)") +
  xlim(-80, 80) + ylim (-60, 60) +
  theme(axis.text.x = element_text(color="black", size=16),
        axis.text.y = element_text(color="black", size=16)) +
  theme(axis.title.x = element_text(color="black", size=18, face="bold"), 
        axis.title.y = element_text(color="black", size=18, face="bold")) +
  theme(legend.text = element_text(colour="black", size=12))+
  theme(legend.title = element_text(color="black", size = 12))

# Add ellipses
p <- fviz_pca_ind(res.pca, label="none", habillage=Data,
                  addEllipses=TRUE, ellipse.level=0.95)
warnings(res.pca)
print(p)

# Change group colors using RColorBrewer color palettes
p + scale_color_brewer(palette="Dark2") +
  labs(x = "PC1 (44.6%)", y = "PC2 (19.8%)") +
  theme(axis.text.x = element_text(color="black", size=16),
        axis.text.y = element_text(color="black", size=16)) +
  theme(axis.title.x = element_text(color="black", size=18, face="bold"), 
        axis.title.y = element_text(color="black", size=18, face="bold")) +
  theme(legend.text = element_text(colour="black", size=12))+
  theme(legend.title = element_text(color="black", size = 12))

p + scale_color_brewer(palette="Set1") +
  labs(x = "PC1 (73.1%)", y = "PC2 (13.2%)") +
  theme(axis.text.x = element_text(color="black", size=16),
        axis.text.y = element_text(color="black", size=16)) +
  theme(axis.title.x = element_text(color="black", size=18, face="bold"), 
        axis.title.y = element_text(color="black", size=18, face="bold")) +
  theme(legend.text = element_text(colour="black", size=12))+
  theme(legend.title = element_text(color="black", size = 12))

# Contributions of variables to PC1
fviz_contrib(res.pca, choice = "var", axes = 1, top = 20) +
  labs(x = "Numero de onda (cm-1)", y= "Contribucion (%)", title = "Contribucion de variables al PC1") +
  theme(axis.text.x = element_text(color="black", size=14),
        axis.text.y = element_text(color="black", size=14)) +
  theme(axis.title.x = element_text(color="black", size=16, face="bold"), 
        axis.title.y = element_text(color="black", size=16, face="bold")) +
  theme(legend.text = element_text(colour="black", size=12))+
  theme(legend.title = element_text(color="black", size = 12))

# Contributions of variables to PC2
fviz_contrib(res.pca, choice = "var", axes = 2, top = 20) +
  labs(x = "Número de onda (cm-1)", y= "Contribucion (%)", title = "Contribucion de variables al PC2") +
  theme(axis.text.x = element_text(color="black", size=14),
        axis.text.y = element_text(color="black", size=14)) +
  theme(axis.title.x = element_text(color="black", size=16, face="bold"), 
        axis.title.y = element_text(color="black", size=16, face="bold")) +
  theme(legend.text = element_text(colour="black", size=12))+
  theme(legend.title = element_text(color="black", size = 12))


###FIN###
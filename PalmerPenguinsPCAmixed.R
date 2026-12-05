###PalmerPenguinsPCAmixed

library(palmerpenguins)
library(tidyverse)
library(tidymodels)
library(FactoMineR)
library(factoextra)
library(gridExtra)
library(grid)
library(plotly)
library(PCAmixdata)
library(ade4)
library(dplyr)

data(package = 'palmerpenguins')

head(penguins)

dim(penguins)

glimpse(penguins)

###Valores faltantes

colSums(is.na(penguins))

penguins %>% summary()

###Imputamos

datos<-penguins

pinguins_recipe <- recipe( ~ ., data = datos)
  imputed_pinguins<- pinguins_recipe |>
  step_impute_knn(all_predictors(), neighbors = 5)|> 
  recipes::prep()

  
datos2<- imputed_pinguins |>
  bake(new_data = NULL)

dim(datos2)

datos2 |> summary()

###Ahora si, componentes principales
###Primero sin considerar las variables categoricas

pca_fit <- datos2 %>%
  select(where(is.numeric)) %>%
  scale() %>%
  prcomp()

pca_fit

pca_fit %>%
  tidy("pcs")

pca_fit %>%
  tidy("d")

pca_fit %>%
  tidy(matrix="eigenvalues")

pca_fit %>%
  tidy("pcs") %>%
  ggplot(aes(x=PC, y=percent))+
  geom_col(fill="magenta", alpha=0.7) +
  geom_point(size=4) +
  geom_line(color="darkred", size=2)+
  scale_y_continuous(labels=scales::label_percent(),
                     breaks = scales::breaks_pretty(n=6))+
  labs(y= "Variance explained",
       title="Scree plot")

pca_fit %>%
  tidy("pcs") %>%
  ggplot(aes(x=PC, y=cumulative))+
  geom_col(fill="darkblue", alpha=0.7) +
  geom_point(size=4) +
  geom_line(color="darkviolet", size=2)+
  scale_y_continuous(labels=scales::label_percent(),
                     breaks = scales::breaks_pretty(n=6))+
  labs(y= "Cumulative Variance explained",
       title="Scree plot")

variance_exp <- pca_fit %>%  
  tidy("pcs") %>% 
  pull(percent)

pca_fit %>%
  augment(datos2 %>% drop_na()) %>%
  rename_with(function(x){gsub(".fitted","",x)}) %>%
  ggplot(aes(x = PC1, y = PC2))+
  geom_point()+
  labs(x = paste0("PC1: ",round(variance_exp[1]*100), "%"),
       y = paste0("PC2: ",round(variance_exp[2]*100), "%"))

pca_fit %>%
  augment(datos2 %>% drop_na()) %>%
  rename_with(function(x){gsub(".fitted","",x)}) %>%
  ggplot(aes(x = PC1, y = PC2, color=species))+
  geom_point()+
  labs(x = paste0("PC1: ",round(variance_exp[1]*100), "%"),
       y = paste0("PC2: ",round(variance_exp[2]*100), "%"))

###Por islas

pca_fit %>%
  augment(datos2 %>% drop_na()) %>%
  rename_with(function(x){gsub(".fitted","",x)}) %>%
  ggplot(aes(x = PC1, y = PC2, color=island))+
  geom_point()+
  labs(x = paste0("PC1: ",round(variance_exp[1]*100), "%"),
       y = paste0("PC2: ",round(variance_exp[2]*100), "%"))

###Ahora incorporando las variables discretas

###PCAmixdata package

split <- splitmix(datos2)
X1 <- split$X.quanti ###variables cuantitativas (numericas)
X2 <- split$X.quali  ###variables cualitativas (categoricas)
res.pcamix <- PCAmix(X.quanti=X1, X.quali=X2,rename.level=TRUE,
                     graph=FALSE)

###

res.pcamix

res.pcamix$eig

res.pcamix$sqload

par(mfrow=c(2,2))
plot(res.pcamix,choice="ind",coloring.ind=X2,label=FALSE,
      posleg="bottomright", main="Observations")
plot(res.pcamix,choice="levels",xlim=c(-1.5,2.5), main="Levels")
plot(res.pcamix,choice="cor",main="Numerical variables")
plot(res.pcamix,choice="sqload",coloring.var=T, leg=TRUE,
     posleg="topright", main="All variables")

head(res.pcamix$scores)

res.pcamix$eig[,1]

sum(res.pcamix$eig[,1]) ###Varianza total o inercia total


var_exp<-res.pcamix$eig[,1]/sum(res.pcamix$eig[,1])
var_exp


###Solo para ilustrar como hacer graficas estilo ggplot2 con estos elementos

pcamix_data<-data.frame(res.pcamix$scores,species=datos2$species,island=datos2$island,sex=datos2$sex)
head(pcamix_data)

VE <- paste("Varianza explicada por dos componentes:"
                       ,round(var_exp[[1]]+var_exp[[2]], digits = 2),"%")
VE

pcamix_data %>%
  ggplot(aes(x = dim.1, y = dim.2,color = factor(species)))+
  geom_point(size = 2)+
  labs(x = paste0("PC1: ",round(var_exp[[1]],2), "%"),
       y = paste0("PC2: ",round(var_exp[[2]],2), "%"))+
  ggtitle(paste0("PalmerPenguins: Gráfica de componentes principales","\n",VE))

pcamix_data %>%
  ggplot(aes(x = dim.1, y = dim.2,color = factor(island)))+
  geom_point(size = 2)+
  labs(x = paste0("PC1: ",round(var_exp[[1]],2), "%"),
       y = paste0("PC2: ",round(var_exp[[2]],2), "%"))+
  ggtitle(paste0("PalmerPenguins: Gráfica de componentes principales","\n",VE))


pcamix_data %>%
  ggplot(aes(x = dim.1, y = dim.2,color = factor(sex)))+
  geom_point(size = 2)+
  labs(x = paste0("PC1: ",round(var_exp[[1]],2), "%"),
       y = paste0("PC2: ",round(var_exp[[2]],2), "%"))+
  ggtitle(paste0("PalmerPenguins: Gráfica de componentes principales","\n",VE))

#Variables: Squared loadings

res.pcamix$sqload

###Categóricas

res.pcamix$levels$coord

###Numericas

res.pcamix$quanti$coord

###Gráfica de las observaciones

plot(res.pcamix,choice="ind", lim.contrib.plot = 0.1, cex=0.8) ###lim.contrib.plot: contribución de la observación

###Correlation circle (variables numericas)

plot(res.pcamix, choice = "cor")

###Variables categoricas

plot(res.pcamix, choice = "levels", main="Niveles de las variables discretas")


###FactoMineR package

# FAMD (FactoMineR)

res.famd <- FAMD(datos2, graph = FALSE)

print(res.famd)

eig.val <- get_eigenvalue(res.famd)
eig.val 

fviz_screeplot(res.famd)

###Resultados sobre las variables

var <- get_famd_var(res.famd)
var

var$coord

var$contrib

# Plot of variables
fviz_famd_var(res.famd, repel = TRUE)

# Contribution to the first dimension
fviz_contrib(res.famd, "var", axes = 1)

# Contribution to the second dimension
fviz_contrib(res.famd, "var", axes = 2)

###Variables cuantitativas (numericas)

quanti.var <- get_famd_var(res.famd, "quanti.var")
quanti.var 

fviz_famd_var(res.famd, "quanti.var", repel = TRUE,col.var = "darkred")

fviz_famd_var(res.famd, "quanti.var", col.var = "contrib", 
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
             repel = TRUE)

###Variables cualitativas (discretas)

quali.var <- get_famd_var(res.famd, "quali.var")
quali.var 

fviz_famd_var(res.famd, "quali.var", col.var = "contrib", 
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"))

###Resultados sobre las observaciones (individuos)

ind <- get_famd_ind(res.famd)
ind

fviz_famd_ind(res.famd, col.ind = "cos2", 
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
             repel = TRUE)

fviz_mfa_ind(res.famd, 
             habillage = "species", # color by groups 
             palette = c("#00AFBB", "#E7B800", "#FC4E07"),
             addEllipses = TRUE, ellipse.type = "confidence", 
             repel = TRUE # Avoid text overlapping
             ) 

fviz_ellipses(res.famd, c("species", "sex"), repel = TRUE)

fviz_ellipses(res.famd, c("species", "island"), repel = TRUE)
























































belajar<-c(80,130,110,90,120,140,60,50,100,70,120,100,45)
gadget<-c(130,45,90,100,60,30,150,145,90,80,120,40,140)

dataku<-cbind(belajar,gadget)
dataku


rownames(dataku)<-c("Izan","Tiara","Sendy","Jimmy","Kiky","Mega","Ridha","Fian","Kia","Dewi","Sita","Irfan","Boki")
dataku
dim(dataku)

dataku[,2]
dataku[,1]


str(dataku)
dataku[,2]

dataku[10,2]

plot(dataku,cex=2,lwd=4,pch=1)
plot(dataku,cex=0.1,lwd=0.1,pch=1)
text(dataku,labels = row.names(dataku),cex=2)

x1<-c(90,90)
x2<-c(70,110)

yy<-cbind(x1,x2)
yy
points(yy,cex=2,lwd=4,col="red")


plot(dataku,cex=0.1,lwd=0.1,pch=1)
text(dataku,labels = row.names(dataku),cex=2)

points(yy,cex=2,lwd=4,col="red")
rownames(yy)<-c("C1","C2")
plot(dataku,cex=0.1,lwd=0.1,pch=1)
text(dataku,labels = row.names(dataku),cex=2)
points(yy,cex=0.1,lwd=0.1,col="red")
text(yy,labels=row.names(yy),cex=2,col="red")

help("kmeans")

klaster<-kmeans(dataku,2)
klaster

klaster$cluster

klaster$totss
klaster$centers

points(klaster$centers,col=2,pch=1,lwd=3)

help("points")

klaster$size
klaster$cluster
cbind(dataku,klaster$cluster)

dev.off()

library(ggplot2)
library(factoextra)

search()

ls(4)

help("fviz_cluster")

fviz_cluster(klaster, data = dataku,
             palette = c("#00AFBB", "#FC4E07"), 
             ellipse.type = "euclid", # Concentration ellipse
             star.plot = TRUE, # Add segments from centroids to items
             repel = TRUE, # Avoid label overplotting (slow)
             ggtheme = theme_minimal()
)

klaster

klaster3<-kmeans(dataku,3)
klaster3

cbind(dataku,klaster3$cluster)
dev.off()

plot(dataku)
points(klaster3$centers,col=2,pch=1,lwd=3)
klaster3$centers


fviz_cluster(klaster3, data = dataku,
             palette = c("#00AFBB", "#FC4E07", "#E7B800"), 
             ellipse.type = "euclid", # Concentration ellipse
             star.plot = TRUE, # Add segments from centroids to items
             repel = TRUE, # Avoid label overplotting (slow)
             ggtheme = theme_minimal()
)

install.packages("fpc")
library(fpc)
install.packages("NbClust")
library(NbClust)
install.packages("purrr")
library(purrr)

klastermodel2 <- eclust(dataku, "kmeans", k = 2, nstart = 25, graph = FALSE)
klastermodel2

# Visualize k-means clusters
fviz_cluster(klastermodel2, geom = "point", ellipse.type = "norm",
             palette = "jco", ggtheme = theme_minimal())
klastermodel2stats <- cluster.stats(dist(dataku),  klastermodel2$cluster)
klastermodel2stats
klastermodel2stats$dunn

klastermodel23 <- eclust(dataku, "kmeans", k = 3, nstart = 25, graph = FALSE)
klastermodel23

# Visualize k-means clusters
fviz_cluster(klastermodel23, geom = "point", ellipse.type = "norm",
             palette = "jco", ggtheme = theme_minimal())
klastermodel23stats <- cluster.stats(dist(dataku),  klastermodel23$cluster)
klastermodel23stats$dunn

#perbandingan dunn menggunakan wikipedia

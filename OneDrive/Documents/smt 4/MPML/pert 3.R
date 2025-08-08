if(!require(devtools)) install.packages("devtools")
devtools::install_github("kassambara/factoextra")
install.packages("cluster")
install.packages("dendextend")
library(cluster)
library(dendextend)
library(factoextra)

search()

x1<-c(2,8,9,1,8.5)
x2<-c(4,2,3,5,1)

ls(1)
ls(13)

data1<-data.frame(x1,x2)
colnames(data1)<-c("x1","x2")
rownames(data1)<-c("A","B","C","D","E")

data1

plot(data1, cex = 0.3)
text(data1,rownames(data1))

data1.hc<-hclust(dist(data1),"single")
plot(data1.hc,cex=0.6,hang=-1)

data1.hc
summary(data1.hc)

str(data1.hc)

data1.hc$merge

data1.cut<-cutree(data1.hc,2)
table(data1.cut)
rownames(data1)[data1.cut==1]
rownames(data1)[data1.cut==2]
rect.hclust(data1.hc, k = 2, border = 2:3)

x1<-c(2,8,9,1,8.5,4,6,3,5,7,6)
x2<-c(4,2,3,5,1,3,5,4,2,4,2)
data2<-data.frame(x1,x2)
colnames(data2)<-c("x1","x2")
rownames(data2)<-c("A","B","C","D","E","F","G","H","I","J","K")
data2
plot(data2,cex=0.3)
text(data2,rownames(data2))
data2.hc<-hclust(dist(data2),"average")
plot(data2.hc,cex=0.6,hang=-1)

data2.cut<-cutree(data2.hc,3)
table(data2.cut)
rownames(data2)[data2.cut==1]
rownames(data2)[data2.cut==2]
rownames(data2)[data2.cut==3]
rect.hclust(data2.hc, k = 3, border = 2:4)


fviz_nbclust(data2, FUN = hcut, method = "wss")

fviz_nbclust(data2, hcut, method = "wss") +
  geom_vline(xintercept = 2, linetype = 3)
fviz_nbclust(data2, hcut, method = "silhouette",
             hc_method = "complete")
fviz_cluster(list(data = data2, cluster = data2.cut))

search()
ls(5)

data2.dist <- dist(data2, method = "euclidean")

hc1 <- hclust(data2.dist, method = "single")
hc2 <- hclust(data2.dist, method = "complete")

dend1 <- as.dendrogram (hc1)
dend2 <- as.dendrogram (hc2)

# Create a list of dendrograms
dend_list <- dendlist(dend1, dend2)

par(mfrow=c(1,2))
plot(hc1, hang = -1)
plot(hc2, hang = -1)

dev.off()

tanglegram(dend1, dend2)
tanglegram(dend1, dend2,
           main = paste("entanglement =", round(entanglement(dend_list), 2))
)

gabung.dist<-dist(data2, method = "euclidean")

hc1 <- hclust(gabung.dist, method = "average")
hc2 <- hclust(gabung.dist, method = "ward.D2")

dend1 <- as.dendrogram (hc1)
dend2 <- as.dendrogram (hc2)

# Create a list of dendrograms
dend_list <- dendlist(dend1, dend2)

par(mfrow=c(1,2))
plot(hc1, hang = -1)
plot(hc2, hang = -1)

tanglegram(dend1, dend2)
tanglegram(dend1, dend2,
           main = paste("entanglement =", round(entanglement(dend_list), 2)))


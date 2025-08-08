#install.packages('dbscan')
#install.packages('factoextra')
library("factoextra")
set.seed(123456789)


library("dbscan")

search()
ls(2)
ls(3)

multishapes <- multishapes[, 1:2]

head(multishapes)
dim(multishapes)
plot(multishapes)

km_res <- kmeans(multishapes, 5, nstart = 25)
km_res
plot(multishapes, col=km_res$cluster+1, main="K-means")

dbscan_res <- dbscan(multishapes, eps = 0.15, minPts = 5)
dbscan_res
plot(multishapes, col=dbscan_res$cluster+1, main="DBSCAN")

# eps: 0.15 -> 0.4
# minPts stays the same
dbscan_res_changed <- dbscan(multishapes[c('x', 'y')], eps = 0.4, minPts = 5)
plot(multishapes, col=dbscan_res_changed$cluster+1, main="DBSCAN")

# eps: 0.15 (like in first run)
# minPts: 5 -> 40
dbscan_res_changed_2 <- dbscan(multishapes, eps = 0.15, minPts = 40)
plot(multishapes, col=dbscan_res_changed_2$cluster+1, main="DBSCAN")

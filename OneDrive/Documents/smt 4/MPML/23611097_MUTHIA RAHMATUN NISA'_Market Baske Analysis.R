library(Matrix)
library(arules)
library(grid)
library(arulesViz)

data1 = list(c("A"), c("A","B"))
data1
data1.tran = as(data1, "transactions")
data1.tran
dim(data1.tran)
class(data1.tran)
crossTable(data1.tran)
data1.ap = apriori(data1.tran, parameter = list(supp = 0.2, conf = 0.2))
inspect(sort(data1.ap))
as(data1.ap, "data.frame")
plot(data1.ap, method = "grouped")

data2 = list(c("A","B"), c("A","C"),c("C"))
data2.tran = as(data2, "transactions")
data2.tran
as(data2.tran, "data.frame")
data2.ap = apriori(data2.tran, parameter = list(supp = 0.2, conf = 0.2))
inspect(sort(data2.ap))
crossTable(data2.tran)
crossTable(data2.tran, sort = T)
crossTable(data2.tran, measure = 'lift', sort = T)
crossTable(data2.tran, measure = 'support') 
summary(data2.tran)
itemFrequencyPlot(data2.tran)
plot(data2.ap, method = "graph")
grosir = read.csv("C://Users//DELL 7389 2IN1//Downloads//KS01A.csv")
head(grosir)
dim(grosir)
trans = as(split(grosir[,"NAMA"],grosir[,"NO"]),"transactions")
trans
itemFrequencyPlot(trans, type = "absolute", topN = 10)
tabel = crossTable(trans, sort = TRUE)
tabel[1:4, 1:4]
summary(trans)
rules = apriori(trans, parameter = list(supp = 0.01, conf = 0.2))
rules
inspect(sort(rules))
crossTable(trans, measure = 'lift', sort = T)[1:5,1:5]
crossTable(trans, measure = 'support', sort = T)[1:5,1:5]
plot(sort(rules, by="lift"), method = "graph", control = list(type = "items"))
rules2 = apriori(trans, parameter = list(supp =0.001, conf = 0.05),
                 appearance = list(default ="rhs",lhs = "FILMA POUCH 1 LT"))
inspect(sort(rules2))
plot(sort(rules2, bye = "lift"), method = "graph", control = list(type = "items"))
plot(rules2,interactive = TRUE)

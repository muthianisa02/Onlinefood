install.packages("NLP")
library(NLP)
install.packages("tm")
library(tm)
install.packages("e1071")
library(e1071)
install.packages("naivebayes")
library(naivebayes)

# Naive Bayes
berita<-read.csv("C:\\Users\\ASUS\\OneDrive\\Documents\\smt 4\\MPML\\berita.csv", header=FALSE,quote ="", 
                 col.names=c("text","tag"),stringsAsFactors=FALSE)
berita

str(berita)
berita$text 
berita$tag

berita$tag <- factor(berita$tag)

beritacorpus <- VCorpus(VectorSource(berita$text))
beritacorpus

str(beritacorpus)

beritacorpus[[4]]$content

library(SnowballC)
beritaDTM<-DocumentTermMatrix(beritacorpus,control=list(tolower=TRUE,
                                                        removeNumbers=TRUE,
                                                        stopwords=TRUE,
                                                        removePunctuation=TRUE,
                                                        stemming=TRUE))
beritaDTM
inspect(beritaDTM)
str(beritaDTM)

beritaDTM$dimnames$Terms

beritafreq<-findFreqTerms(beritaDTM,1)
beritafreq

beritaDTM[,1]
beritaDTMfreq<-beritaDTM[,beritafreq]
beritaDTMfreq

convert_counts<-function(x){x<-ifelse(x>0,"yes","no")}
beritatrain<-apply(beritaDTMfreq,MARGIN=2,convert_counts)
beritatrain

beritatag <- factor(berita$tag)
beritatag

beritaklas<-naiveBayes(beritatrain,beritatag,laplace=1)
beritaklas

## Prediksi sebuah kalimat
tanya<-read.csv("C:\\Users\\ASUS\\OneDrive\\Documents\\smt 4\\MPML\\tanya.csv", header=FALSE,quote ="", 
                col.names=c("text","tag"), stringsAsFactors=FALSE)
tanya

tanyacorpus <- VCorpus(VectorSource(tanya$text))
tanyacorpus

tanyaDTM <-DocumentTermMatrix(tanyacorpus,control=list(tolower=TRUE,
                                                       removeNumbers=TRUE,
                                                       stopwords=TRUE,
                                                       removePunctuation=TRUE,
                                                       stemming=TRUE))
tanyaDTM

tanyafreq<-findFreqTerms(tanyaDTM,1)
tanyafreq

tanyaDTMfreq <- tanyaDTM[,tanyafreq]
tanyaDTMfreq

convert_counts<-function(y){y<-ifelse(y>0,"yes","no")}
tanyatest<-apply(tanyaDTMfreq,MARGIN=2,convert_counts)
tanyatest

hasil<-predict(beritaklas,tanyatest,type="class")
hasil

hasil<-predict(beritaklas,tanyatest,type="raw")
hasil

## dua berita
tanya<-read.csv("C:\\Users\\ASUS\\OneDrive\\Documents\\smt 4\\MPML\\tanya1.csv", header=FALSE,quote ="", 
                col.names=c("text","tag"), stringsAsFactors=FALSE)
tanya
tanyacorpus<-VCorpus(VectorSource(tanya$text))
tanyaDTM <-
  DocumentTermMatrix(tanyacorpus,control=list(tolower=TRUE,
                                              removeNumbers=TRUE,
                                              stopwords=TRUE,
                                              removePunctuation=TRUE,
                                              stemming=TRUE))
tanyafreq<-findFreqTerms(tanyaDTM,1)
tanyaDTMfreq<-tanyaDTM[,tanyafreq]
convert_counts<-function(y){y<-ifelse(y>0,"yes","no")}
tanyatest<-apply(tanyaDTMfreq,MARGIN=2,convert_counts)
hasil<-predict(beritaklas,tanyatest,type="class")
hasil
hasil<-predict(beritaklas,tanyatest,type="raw")
hasil

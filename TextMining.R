# Test Mining - customer reivews from Ziyafat resturant Google map , 30 customers and their rating 

#install.packages("tm", type = "binary")
#install.packages("SnowballC", type = "binary")
#install.packages("qdap", dependencies = TRUE, type = "binary")

library(tm)
library(SnowballC)
library(dplyr)
library(qdap)

getwd()

# load dataset
ZRF = read.csv("Ziyafat Resturant Dataset.csv")
View(ZRF)
head(ZRF)
str(ZRF)

# create extra variable positive - TRUE if rating > 3
ZRF = ZRF %>%
  mutate(Positive = Rating > 3)

head(ZRF)
View(ZRF)

# create a new variable for positive or negative rating , 0 = negative, 1 = positive
ZRF = ZRF %>%
  mutate(PNR = ifelse(Positive == FALSE, 0, 1))

head(ZRF)
View(ZRF)

# frequency of raw text reviews -before cleaning
Fr = freq_terms(ZRF$Customer , 20)
Fr
plot(Fr)

# create corpus from customer reviews
ZRFcrp = Corpus(VectorSource(ZRF$Customer))
inspect(ZRFcrp)

# check sample reviews
ZRFcrp[[8]]$content
content(ZRFcrp[[30]])

# convert text to lowercase
ZRFcrp = tm_map(ZRFcrp, content_transformer(tolower))
ZRFcrp[[8]]$content

# remove punctuation
ZRFcrp = tm_map(ZRFcrp, removePunctuation)
ZRFcrp[[8]]$content

# remove numbers
ZRFcrp = tm_map(ZRFcrp, removeNumbers)
ZRFcrp[[8]]$content

# remove stopwords and some words i want
ZRFcrp = tm_map(ZRFcrp, removeWords, c("kabul", "restaurant", stopwords("english")))
ZRFcrp[[8]]$content

# stemming words 
ZRFcrp = tm_map(ZRFcrp, stemDocument)
ZRFcrp[[7]]$content

# create Term Document Matrix
tdm = TermDocumentMatrix(ZRFcrp)
m = as.matrix(tdm)

# calculate word frequency after cleaning
word_freq = sort(rowSums(m), decreasing = TRUE)
head(word_freq, 20)

# plot most frequent words
barplot(head(word_freq, 15))

# remove sparse terms 
ZRFsparse = removeSparseTerms(tdm, 0.8)

# check structure of sparse matrix
str(ZRFsparse)
inspect(ZRFsparse)

# convert TDM into dataframe for modeling where customers must be rows
ZRF_review = as.data.frame(t(as.matrix(tdm)))
View(ZRF_review)

# sentiment 
rate = ZRF$Rating

ZRF = ZRF %>%
  mutate(Positive = Rating > 3)

ZRF = ZRF %>%
  mutate(y = ifelse(Positive == FALSE, 0, 1))

# add rating to word dataset
ZRF_review$Rate = rate

# decision tree model
library(rpart)
install.packages("rpart.plot")
library(rpart.plot)

ZRF_sent = rpart(Rate ~ .,
                 data = ZRF_review,
                 method = "class")

# plot decision tree
prp(ZRF_sent)
rpart.plot(ZRF_sent, extra = 104)


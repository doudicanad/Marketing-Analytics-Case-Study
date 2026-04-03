getwd()
me <- read.csv('360buy_SurveyDatanew.csv')
mean(me$CusAgeYr)
summary(me$CusAgeYr)
table(me$CusAgeYr)
prop.table(table(me$CusAgeYr))
prop.table(table(me$CusGen))
prop.table(table(me$LevEdn))
prop.table(table(me$LevIncome))
mean(me$LevIncome)
prop.table(table(me$CusAgeYr, me$CusGen),1)
# Choose the variables you want to segment on
seg_vars <- c("CusChoice", "ConstUp", "ReplacReminder",
              "ProdReturn", "ProInsuCov")

dat <- scale(me[ , seg_vars])

wss <- numeric(10)

for (k in 1:10) {
  km <- kmeans(dat, centers = k, nstart = 20)
  wss[k] <- km$tot.withinss
}

plot(1:10, wss, type = "b",
     xlab = "Number of clusters (k)",
     ylab = "Total within-cluster sum of squares",
     main = "Elbow Method (Base R)")

d <- dist(dat)
sil_width <- function(clusters, dist_mat) {
  n <- length(clusters)
  sil <- numeric(n)
  
  for (i in 1:n) {
    same <- clusters == clusters[i]
    other <- clusters != clusters[i]
    
    # a(i): average distance to own cluster
    a <- mean(dist_mat[i, same & seq_len(n) != i])
    
    # b(i): minimum average distance to other clusters
    b <- min(sapply(unique(clusters[other]), function(c) {
      mean(dist_mat[i, clusters == c])
    }))
    
    sil[i] <- (b - a) / max(a, b)
  }
  
  mean(sil)
}
sil_scores <- numeric(10)

for (k in 2:10) {
  km <- kmeans(dat, centers = k, nstart = 20)
  sil_scores[k] <- sil_width(km$cluster, as.matrix(d))
}

plot(2:10, sil_scores[2:10], type = "b",
     xlab = "Number of clusters (k)",
     ylab = "Average silhouette width",
     main = "Silhouette Method (Base R)")

d <- dist(dat)
hc <- hclust(d, method = "ward.D2")

plot(hc, main = "Dendrogram - Ward's Method")
clusters <- cutree(hc, k = 3)   # example: 3 segments
table(clusters)

seg_vars <- c("CusChoice", "ConstUp", "ReplacReminder",
              "ProdReturn", "ProInsuCov")

dat <- scale(me[ , seg_vars])

set.seed(123)
km <- kmeans(dat, centers = 3, nstart = 20)

me$segment <- km$cluster
aggregate(CusAgeYr ~ segment, data = me, mean)
aggregate(CusAgeYr ~ segment, data = me, range)
aggregate(CusGen ~ segment, data = me, mean)
aggregate(LevIncome ~ segment, data = me, mean)
table(me$segment, me$LevIncome)
table(me$segment, me$LevEdn)
aggregate(me[ , seg_vars], list(me$segment), mean)

table(me$CusAgeYr)
table(me$segment)
aggregate(CusAgeYr ~ segment, data = me, range)

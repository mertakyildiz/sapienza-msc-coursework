# dataset IRIS

X=iris[,1:4]
X=scale(X,center=TRUE,scale=TRUE)[,]

# function kmeans
iris.kmeans=kmeans(X,3,nstart=10, iter.max=1e+6)

# hard k-means without random starts
iris.res = HKMnoRS(X, 3,eps=1e-9, maxit=1e+6)
prova1 = iris.res$value
iris.res = HKMnoRS(X, 3,eps=1e-9, maxit=1e+6)
prova2 = iris.res$value
prova1
prova2

# hard k-means with random starts
iris.res = HKM(X, 3, RS=10, eps=1e-9, maxit=1e+6)
iris.res$H
iris.kmeans$centers
iris.res$U
iris.res$value
min(iris.res$value)
iris.res$cluster = max.col(iris.res$U)
iris.res$cluster
iris.res$value
iris.kmeans$cluster 
table(iris.res$cluster, iris.kmeans$cluster)

# fuzzy k-means without random starts
iris.res.fuzzy = FKmeansnoRS(X, 3,m=2,eps=1e-9, maxit=1e+6)
prova1 = iris.res.fuzzy$value
iris.res.fuzzy = FKmeansnoRS(X, 3,m=2,eps=1e-9, maxit=1e+6)
prova2 = iris.res.fuzzy$value
prova1
prova2

# fuzzy k-means with random starts
iris.res.fuzzy = FKmeans(X, 3,m=2, RS=10, eps=1e-9, maxit=1e+6)
round(iris.res.fuzzy$U)
iris.res.fuzzy$value

iris.res.fuzzy$cluster = max.col(iris.res.fuzzy$U)
table(iris.res$cluster, iris.kmeans$cluster)
table(iris.res.fuzzy$cluster, iris.kmeans$cluster)
table(iris.res.fuzzy$cluster, iris$Species)



# fuzzy k-means with noise cluster
n = nrow(X)
k= 3
Dd=matrix(0,nrow=n,ncol=k) 
Hd=FKmeans(X,k=3,m=2, RS=1,eps=1e-9, maxit=1e+6)$H
for (i in 1:n) 
{
  for (c in 1:k) 
  {
    Dd[i,c]=sum((X[i,]-Hd[c,])^2)
  }
}
delta=sqrt(mean(Dd))
delta
delta2=delta^2
noise.res=FKmeans.noise(X, k, 2, delta2, 10, 1e-9, 1e+6)
round(noise.res$U, 3)
which(rowSums(noise.res$U)<0.5)
noise.res$clus=max.col(noise.res$U)
noise.res$clus

# fuzzy k-medoids with random starts
iris.res.med = FKmedoids(X, 3,m=2, RS=10, eps=1e-9, maxit=1e+6)
round(iris.res.med$U)
iris.res.med$value

iris.res.med$cluster = max.col(iris.res.med$U)
table(iris.res.med$cluster, iris.res.fuzzy$cluster)
table(iris.res.med$cluster, iris$Species)


# FKmeans.GK
data(unemployment)
X=as.matrix(unemployment)
FKmeans.GK(X, k=3, m=2,vp=c(1,1,1), RS=10, eps=1e-9, maxit=1e+6)
clust <- FKM.gk(unemployment, k = 3, RS = 50, stand = 1)
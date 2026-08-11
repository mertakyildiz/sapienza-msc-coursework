rm(list=ls())


library("rgl")

myhat=function(x,u){
    (u>=0)*(u<=dnorm(x))*1
}

xgrid=seq(-4,4,length=500)
ugrid=seq(-1,10,length=500)
z=outer(xgrid,ugrid,myhat)

persp3d(xgrid,ugrid,z,xlim=c(-4,4),ylim=c(0,2),zlim=c(-1,3),xlab="x",ylab="u")


nbcol = 4
color = rev(rainbow(nbcol, start = 5/6, end = 1/6))
zcol  = cut(z, nbcol)

persp3d(xgrid,ugrid,z,xlim=c(-4,4),ylim=c(-1,2),zlim=c(-1,3),col=color[as.numeric(zcol)],xlab="x",ylab="u")



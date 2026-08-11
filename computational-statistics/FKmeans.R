FKmeans <-  function (X, k, m, RS, eps, maxit)
  {
    # X: data
    # k: number of clusters
    # m: parameter of fuzziness
    # RS: number of random starts
    # eps: convergence rate
    # maxit: maximum number of iterations
    # U: membership degree matrix
    # D: squared distance matrix
    # H: centroid/prototype matrix
    # value: optimization function value
    
    X = as.matrix(X)
    n = nrow(X)  # number of units/objects
    p = ncol(X)  # number of variables
    value=vector(length(RS),mode="numeric")
    it=vector(length(RS), mode="numeric")
    func.opt = 1e+10

    
    for (rs in 1:RS) 
    {
      # STEP 0 #
      U=matrix(runif(n*k,0,1), nrow=n, ncol=k)  # initialization U^(0)
      U=U/apply(U,1,sum)
      # end STEP 0 #
      
      D=matrix(0,nrow=n,ncol=k) # distance matrix
      H=matrix(0,nrow=k,ncol=p) # centroid matrix
      U.old=U+1
      iter=0
      
      
      while ((sum(abs(U.old-U))>eps) && (iter<maxit))  # convergence criteria
      {
        iter=iter+1
        U.old=U
        # STEP 1 #
        for (c in 1:k) 
          H[c,]=(t(U[,c]^m)%*%X)/sum(U[,c]^m)   # centroid update

        # end STEP 1 #
        
        # STEP 2 #
        # distance matrix
        # X[i,] is a length-p vector x_i; H[c,] is a length-p vector h_c
        for (i in 1:n) 
        {
          for (c in 1:k) 
          {
            D[i,c]=sum((X[i,]-H[c,])^2)  # component-wise difference
          }
        }
        
        # update membership
        for (i in 1:n)
        {
          if (min(D[i,])==0) # Case A: sitting exactly on a centroid (d=0)
            #If distance is 0, membership is 1. This prevents division by zero.
          {
            U[i,]=rep(0,k)
            U[i,which.min(D[i,])]=1   # compute membership matrix U
          }
          else # Case B: normal case
          { 
            for (c in 1:k)
            {
              U[i,c]=((1/D[i,c])^(1/(m-1)))/sum(((1/D[i,])^(1/(m-1))))   # compute membership matrix U
            }
          }
        }
        # end STEP 2 #
      }
      
      func=sum((U^m)*D)   # objective function
      value[rs]=func
      it[rs]=iter
      
      if (func<func.opt)  # check the behaviour of the objective function between random starts
      {
        U.opt=U
        H.opt=H 
        func.opt=func
      }
      
    }
    
    out=list()
    out$U=U.opt
    out$H=H.opt
    out$value=value
    out$iter=it
  
    return(out)
  }




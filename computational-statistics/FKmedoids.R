FKmedoids <-
  function (X, k, m, RS, eps, maxit)
  {
    # X: data
    # k: number of clusters
    # m: parameter of fuzziness
    # RS: number of random starts
    # eps: epsergence rate
    # maxit: maximum number of iterations
    # U: membership degree matrix
    # D: squared distance matrix
    # medoid: medoid indices
    # M: medoid matrix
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
      U=matrix(runif(n*k,0,1), nrow=n, ncol=k)
      U=U/apply(U,1,sum)    # initialization U^(0)
      # end STEP 0 #
      
      D=matrix(0,nrow=n,ncol=k)
      M=matrix(0,nrow=k,ncol=p)
      U.old=U+1
      iter=0
      
      while ((sum(abs(U.old-U))>eps) && (iter<maxit))    # covergence criteria
      {
        iter=iter+1
        U.old=U
        # STEP 1 #
        medoid=vector(mode='numeric',length=k)
        for (c in 1:k)
        {
          min.MED.old=10^5*sum(X^2)
          for (i in 1:n)
          {
            min.MED=0
            for (ii in 1:n) 
            {
              min.MED=min.MED+(U[ii,c]^m)*sum((X[i,]-X[ii,])^2)   # ii is i'
            }
            if ((min.MED<min.MED.old) & match(i,medoid,nomatch=0)==0)
            {
              min.MED.old=min.MED;
              medoid[c]=i
            }
          }
        }
        
        for (c in 1:k) 
        {
          M[c,]=X[medoid[c],]     # compute matrix M (medoids)
        }
        
        # end STEP 1 #
        # STEP 2 #
        for (i in 1:n) 
        {
          for (c in 1:k) 
          {
            D[i,c]=sum((X[i,]-M[c,])^2)   # compute distance matrix D
          }
        }
        for (i in 1:n)
        {
          if (match(i,medoid,nomatch=0)==0)
          {
            if (min(D[i,])==0)
            {
              U[i,]=rep(0,k)
              U[i,which.min(D[i,])]=1    # compute membership matrix U
            }
            else
            { 
              for (c in 1:k)
              {
                U[i,c]=((1/D[i,c])^(1/(m-1)))/sum(((1/D[i,])^(1/(m-1))))   # compute membership matrix U
              }
            }
          }
          else
          {
            U[i,]=0
            U[i, which(medoid==i,arr.ind=TRUE)]=1   # compute membership matrix U
          }
        }
        # end STEP 2 #
      }
      
      func=sum((U^m)*D);    # objective function
      value[rs]=func
      it[rs]=iter
      
      if (func<func.opt)   # check the behaviour of the objective function
      {
        U.opt=U
        medoid.opt=medoid
        func.opt=func
      }
    }
    
    M.opt=X[medoid.opt,]
    
    out=list()
    out$U=U.opt
    out$M=M.opt
    out$medoid=medoid.opt
    out$value=value
    out$iter=it
    
    return(out)
  }

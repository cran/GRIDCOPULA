
estimate.gridCopula <- function(X=NULL, U=NULL, k=NULL, m=NULL, method="ml",
                                D.ini=NULL, criterion="AIC") {
  if(is.null(X) & is.null(U)) {
    stop("A dataset is required")
  } else {
    if(is.null(U)) {
      U <- 0*X
      Fx.hat <- ecdf(x=X[, 1])
      U[, 1] <- Fx.hat(X[, 1])
      Fx.hat <- ecdf(x=X[, 2])
      U[, 2] <- Fx.hat(X[, 2])
    }
  }

	if(method=="ls") {
	  XIC <- c()
		if(is.null(k) & is.null(m)) {
			for(i in 2:20) {
				copula <- calculate_lsq(U=U, k=i, m=i)
				if(criterion == "AIC") {
				  XIC[i-1] <- aic.grid(copula)
				} else if(criterion == "BIC") {
				  XIC[i-1] <- bic.grid(copula)
				}
			}
			k <- which.min(XIC) + 1
			m <- k
		} else if(!is.null(k) & is.null(m)) {
		  m <- k
		} else if(is.null(k) & !is.null(m)) {
		  k <- m
		}
		k <- round(k,0)
		m <- round(m,0)
		result <- calculate_lsq(U=U, k=k, m=m)
	} else if(method=="ml") {
	  XIC <- c()
		if(is.null(k) & is.null(m)) {
		  for(i in 2:20) {
		    copula <- calculate.ml(U=U, k=i, m=i, D.ini=D.ini)
		    if(criterion == "AIC") {
		      XIC[i-1] <- aic.grid(copula)
		    } else if(criterion == "BIC") {
		      XIC[i-1] <- bic.grid(copula)
		    }
		  }
		  k <- which.min(XIC)+1
		  m <- k
		} else if(!is.null(k) & is.null(m)) {
		  m <- k
		} else if(is.null(k) & !is.null(m)) {
		  k <- m
		}
	  k <- round(k,0)
	  m <- round(m,0)
	  result <- calculate.ml(U=U, k=k, m=m, D.ini=D.ini)
	}else if(method=="pml"){
	  XIC <- c()
	  if(is.null(k) & is.null(m)) {
	    for(i in 2:20) {
	      copula <- calculate.pml(U=U, k=i, m=i, D.ini=D.ini)
	      if(criterion == "AIC") {
	        XIC[i-1] <- aic.grid(copula)
	      } else if(criterion == "BIC") {
	        XIC[i-1] <- bic.grid(copula)
	      }
	    }
	    k <- which.min(XIC)+1
	    m <- k
	  } else if(!is.null(k) & is.null(m)) {
	    m <- k
	  } else if(is.null(k) & !is.null(m)) {
	    k <- m
	  }
	  k <- round(k,0)
	  m <- round(m,0)
	  result <- calculate.pml(U=U, k=k, m=m, D.ini=D.ini)
	} else{
	  XIC <- c()
	  if(is.null(k) & is.null(m)) {
	    for(i in 2:20) {
	      copula <- calculate_lsq2(U=U, k=i, m=i)
	      if(criterion == "AIC") {
	        XIC[i-1] <- aic.grid(copula)
	      } else if(criterion == "BIC") {
	        XIC[i-1] <- bic.grid(copula)
	      }
	    }
	    k <- which.min(XIC)+1
	    m <- k
	  } else if(!is.null(k) & is.null(m)) {
	    m <- k
	  } else if(is.null(k) & !is.null(m)) {
	    k <- m
	  }
	  k <- round(k,0)
	  m <- round(m,0)
	  result <- calculate_lsq2(U=U, k=k, m = m)
	}
  result$X = X
  result$U = U
  return(result)
}

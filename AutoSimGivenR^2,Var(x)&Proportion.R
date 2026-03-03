library(lavaan)

#Grid with all conditions 
    #N = Sample Size
    #ProLinQuad = Proportion between explained Variance by linear and quadratic (Lin/Quad)
    #nItems = Amount of Items total
    #nItemsQuad = Amount of Items that contain a quadratic term
    #Rexp2 = Amount of variance that gets explained 
Conditions <- expand.grid(
  N = c(100, 200, 500, 1000),
  ProLinQuad = c((1/3), 1, 3),
  nItems = c(6, 12),
  nItemsQuad = c(0, 1, 3, 6),
  Rexp2 = c(0.25, 0.5, 0.75)
)

#nRep = Number of repetitions for each condition
nRep <- 10 
#Amount of seeds taht need to be created
    #For each row of Conditions nRep seeds are created
nSeeds <- nrow(Conditions) * nRep
set.seed(424242)
#Generating random number seeds
seeds <- sample(1:1000000, nSeeds)
#Used later to track which pre-generated seed is used
seedIndex <- 1


for(i in 1:nrow(Conditions)){
  for(rep in 1:nRep) {
    #Set seed for the repetition 
    set.seed(seeds[seedIndex])
    #Increase seedIndex to use next seed in next repetition
    seedIndex <- seedIndex + 1
  
    #Assiging the conditions for this repetition
    N <- Conditions$N[i]
    ProLinQuad <- Conditions$ProLinQuad[i]
    nItems <- Conditions$nItems[i]
    nItemsQuad <- Conditions$nItemsQuad[i]
    Rexp2 <- Conditions$Rexp2[i]
  }
    
    #Putting the standarddeviation of F1 to 1
    sigma_F <- 1
    
    #Generating N values for F1
    F1 <- rnorm(N, mean = 0, sd = sigma_F)
    #Generatung the values for F2 based on F1
    F2 <- F1^2 - mean(F1^2)
    
    #Checking the Correlation between factors F1 and F2
    FacCor <- cor(F1,F2)
    varF1 <- var(F1)
    varF2 <- var(F2)
    
    #Calculating the value for omega, based on the selected R^2 and the 
    #selected proportion between the linear and quadratic term 
    omega <- sqrt(Rexp2/(2*(ProLinQuad+1)))
    
    #Calculating the value for lambda for items including an quadratic term
    #based on the previously calculted omega and the selected proportion between
    #linear and quadratic term
    lambdaQuad <- omega*sqrt(2*ProLinQuad)
    
    #Calculating the residual for items with a quadratic term based on the 
    #calculated values for lambdaQuad and omega
    resQuad <- 1-(lambdaQuad^2+2*omega^2)
    
    #Calculating the lambda for Items with only a linear term 
    lambdaLin <- sqrt(Rexp2)
    #Calculating the residuals for Items with only a linear term 
    resLin <- 1-lambdaLin^2
    
    #Saving the simulated scores of the parameter 
    true_lambdaLin  <- lambdaLin
    true_lambdaQuad <- lambdaQuad
    true_omega      <- omega
    true_resLin     <- resLin
    true_resQuad    <- resQuad 
    
    #Creating a matrix (all 0s) with N rows and nItems columns 
    X <- matrix(0, nrow = N, ncol = nItems)
    
    #Simulating the items for different amounts of quadratic items 
    if(nItemsQuad == 0) {
      for(j in 1:nItems) {
        epsilonLin <- rnorm(N, mean = 0, sd = sqrt(resLin))
        X[,j] <- lambdaLin * F1 + epsilonLin
      }
    } else  {
      for(j in 1:nItemsQuad) {
        epsilonQuad <- rnorm(N, mean = 0, sd = sqrt(resQuad))
        X[,j] <- lambdaQuad * F1 + epsilonQuad + omega * F2
      }
      if(nItemsQuad < nItems) {
      for(j in (nItemsQuad+1):nItems) {
        epsilonLin <- rnorm(N, mean = 0, sd = sqrt(resLin))
        X[,j] <- lambdaLin * F1 + epsilonLin 
        }
      }
    }
    #Transforming the matrix into a data frame to prevent problems later on 
    X_df <- as.data.frame(X)
    
    #Renaming the columns for better interpretation
    colnames(X_df) <- paste0("X", 1:nItems)
    #Renaming the rows for better interpretation
    rownames(X_df) <- paste0("Obs", 1:N)   
    
    }
      
  }



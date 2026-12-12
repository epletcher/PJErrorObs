
// The input data
data {
  int<lower=0> p; // plots
  int<lower=0> s; // size class
  int<lower=0> yr; // year
  matrix[p,yr] x[s]; // true detection
  int y1[s,p,yr]; // observed data set 1, response
  int y2[s,p,yr]; // observed data set 2, response
}

// The parameters accepted by the model. Our model
parameters {
  real<lower=0,upper=1000> alpha1[s,yr];
  real<lower=0,upper=1000> alpha2[s,yr];
}

model {
  
  for(t in 1:yr) {
    
    for(i in 1:s) {
      
      for(j in 1:p) {
        
        
        if(y1[i,j,t]!=999 && x[i,j,t]!=999) { // in order to skip over NA's
    
          y1[i,j,t] ~ poisson((x[i,j,t]+0.01)*alpha1[i,t]);
    
          y2[i,j,t] ~ poisson((x[i,j,t]+0.01)*alpha2[i,t]);
          
        }
          // alpha priors
          alpha1[i,t]~normal(0,10); // alpha will be a single value, not a matrix when the prior is specified within the for loop
          alpha2[i,t]~normal(0,10);
          
      }
    
    }
    
  }
  
  // other priors (if any)
  }
  
  



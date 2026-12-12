// estimated error doesn't vary by size here

data {
  int<lower=0> i; // individual
  int<lower=0> yr; // year
  matrix[yr,i] a; //age
  int y1[yr,i]; // detected data set 1
  int y2[yr,i];// detected data set 2
  int y3[yr,i]; // detected data set 3
}

// The parameters accepted by the model
parameters {
  real beta0_1;
  real beta1_1;
  
  real beta0_2;
  real beta1_2;
  
  real beta0_3;
  real beta1_3;
  
  real gamma1[yr];
  real gamma2[yr];
  real gamma3[yr];

  //hyper parameters
  real<lower=0> tau1;
  //real<lower=0> tau2;
  //real<lower=0> tau3;
  
  }

// make this a binomial/bernoulli
model {
  
  for(t in 1:yr) {
    
    for(j in 1:i) { /// ** need to double check im indexing this right!!!
    
      if(y1[t,j]!=999) { // in order to skip over NA's
    
        y1[t,j] ~ bernoulli(inv_logit(beta0_1 + beta1_1*a[t,j]+gamma1[t])); //random effect gamma for image-year
        }
      
      if(y2[t,j]!=999) {
        
        y2[t,j] ~ bernoulli(inv_logit(beta0_2 + beta1_2*a[t,j]+gamma2[t])); 
        }
      
      if(y3[t,j]!=999) {
        
        y3[t,j] ~ bernoulli(inv_logit(beta0_3 + beta1_3*a[t,j]+gamma3[t])); 
        }
        
      }
      
    }
  
    
  //Prior
  beta0_1~normal(0,10); 
  beta1_1~normal(0,10);
  
  beta0_2~normal(0,10); 
  beta1_2~normal(0,10);
  
  beta0_3~normal(0,10); 
  beta1_3~normal(0,10);
  
  gamma1~normal(0,tau1);
  tau1~inv_gamma(1,1);
  
  gamma2~normal(0,tau2);
  tau2~inv_gamma(1,1);

  gamma3~normal(0,tau3);
  tau3~inv_gamma(1,1);
  
  }
  
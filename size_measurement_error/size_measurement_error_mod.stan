// estimated error doesn't vary by size here

data {
  int<lower=0> i; // individual
  vector[i] y; //Response
  vector[i] x1; // observed data set 1
  vector[i] x2; // observed data set 2
  vector[i] x3; // observed data set 3
}

// The parameters accepted by the model. Our model
parameters {
  real alpha1_1;
  real alpha1_2;
  real alpha1_3;
  
  real alpha0_1;
  real alpha0_2;
  real alpha0_3;
  
  real<lower=0,upper=1000> sigo1;
  real<lower=0,upper=1000> sigo2;
  real<lower=0,upper=1000> sigo3;
  
}

model {
  
  for(j in 1:i) {
    
    if(x1[j]!=999) { // in order to skip over NA's
    
    y[j] ~ normal(alpha0_1 + x1[j]*alpha1_1, sigo1);
    
    }
    
    if(x2[j]!=999) { // in order to skip over NA's
    
    y[j] ~ normal(alpha0_2 + x2[j]*alpha1_2, sigo2);
    
    }
    
    if(x3[j]!=999) { // in order to skip over NA's
    
    y[j] ~ normal(alpha0_3 + x3[j]*alpha1_3, sigo3);
    
    }
    
  }
    
  //Priors
  alpha0_1~normal(0,10);
  alpha0_2~normal(0,10);
  alpha0_3~normal(0,10);
  
  alpha1_1~normal(1,10);
  alpha1_2~normal(1,10);
  alpha1_3~normal(1,10);
  
  sigo1~inv_gamma(1,1);
  sigo2~inv_gamma(1,1);
  sigo3~inv_gamma(1,1);
  }
  
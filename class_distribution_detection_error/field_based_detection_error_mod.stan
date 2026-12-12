// this is the version of the observation model that will be used in the gridPopMod
// For this reason, i am only running it for the swa crowns, not local threshold

// The input data
data {
  int<lower=0> p; // plots
  int<lower=0> s; // size class
  int y1[s,p]; // observed data set 1
  int y2[s,p]; // observed data set 2
  int y3[s,p]; // observed data set 3
  vector[p] c; // plot-level covariate
  vector[p] x[s]; // field val data
  int site[p,2]; // site index
}

// The parameters accepted by the model. Our model
parameters {
  real alpha1[s];
  real alpha2[s];
  real alpha3[s];
  
  real gamma1[s];
  real gamma2[s];
  real gamma3[s];
  
  //try adding site effect
  real epsilon1[2];
  real<lower= 0> tau1;
  
  real epsilon2[2];
  real<lower= 0> tau2;
  
  real epsilon3[2];
  real<lower= 0> tau3;
  
}

model {
    for(i in 1:s) {
      for(ii in 1:p){
        // ** a note here that we also tried adding +1 to both and x and y and the model was not sensitive to this adjustment (if a reviewer asks)
        y1[i,ii] ~ poisson((x[i,ii]+0.01)*exp(alpha1[i] + gamma1[i]*c[ii]+epsilon1[site[ii,1]]));
  
        y2[i,ii] ~ poisson((x[i,ii]+0.01)*exp(alpha2[i] + gamma2[i]*c[ii]+epsilon2[site[ii,1]]));
    
        y3[i,ii] ~ poisson((x[i,ii]+0.01)*exp(alpha3[i] + gamma3[i]*c[ii]+epsilon3[site[ii,1]]));
    
      }
    }
    
  //Prior
  alpha1~normal(0,1);
  alpha2~normal(0,1);
  alpha3~normal(0,1);
  
  gamma1~normal(0,1);
  gamma2~normal(0,1);
  gamma3~normal(0,1);
  
  tau1 ~ inv_gamma(1,1);
  epsilon1 ~ normal(0,tau1); //random effect for site
  
  tau2 ~ inv_gamma(1,1);
  epsilon2 ~ normal(0,tau2); //random effect for site
  
  tau3 ~ inv_gamma(1,1);
  epsilon3 ~ normal(0,tau3); //random effect for site

  }
  
  



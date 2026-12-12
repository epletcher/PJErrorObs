library(tidyverse)
library(cowplot)
library(rstan)
library(shinystan)
library(abind) # for combining arrays

# * set working directory to data folder

## functions

# take list of csvs of plot level data and combine into 1 dataframe with year added as a column
# list.full = list of full file paths
# list.file = only file names 

dflist_2_df <- function(list.full, list.file)  { 
  
  dfs <- lapply(list.full, read.csv)
  
  years <- list.file  %>% as.data.frame() %>% 
    separate(., col = '.', sep = '_', into = c('year', 'no', 'buffer')) %>%
    separate(., col = year, sep = 's', into = c('site', 'year'))
  
  fulldf <- dfs[[1]] # df list starts the new dataframe
  fulldf <- fulldf %>% mutate(year = years[1,'year']) # add a year column
  
  for (i in 2:length(dfs)) {
    newdf <- dfs[[i]]
    newdf <- newdf %>% mutate(year = years[i,'year']) # add a year column
    fulldf <- full_join(fulldf, newdf)
  }
  return(fulldf) 
}


# -------- LOAD DATA ----------
# load 3 image detected datasets
# missing data dataframe
# cover covariate

# missing data plot-level
missingdat <- read.csv("Tree_Crown_Detection/missing_data_plot_level.csv")

# swa all years
trees.swa <-
  dflist_2_df(list.files("Tree_Crown_Detection/detected_trees_plot_level/swa/OR", pattern='ORplots*', full.names = TRUE), list.files("Data/Tree_Crown_Detection/detected_trees_plot_level/swa/OR", pattern='ORplots*', full.names = FALSE)) %>% 
  select(c(radius,area,fid_tile,plot_id,year)) %>% # remove columns we don't need
  unite('tree_id', c(fid_tile, plot_id, year), sep = '_', remove = FALSE) %>% # create unique id column
  mutate(sqrt.area = sqrt(area)) %>% # area.sqrt for all detected datasets
  mutate(obs_data = "swa") # area.sqrt for all detected datasets

# local threshold all years 
trees.lt <-
  dflist_2_df(list.files("Tree_Crown_Detection/detected_trees_plot_level/local_thresh/OR", pattern='OR*', full.names = TRUE), list.files("Data/Tree_Crown_Detection/detected_trees_plot_level/local_thresh/OR", pattern='OR*', full.names = FALSE)) %>% 
  select(c(area,fid_tile,plot_id,year)) %>% # remove columns we don't need
  unite('tree_id', c(fid_tile, plot_id, year), sep = '_', remove = FALSE) %>% # create unique id column
  mutate(sqrt.area = sqrt(area)) %>% # area.sqrt for all detected datasets
  mutate(obs_data = "lt")
#* error is just because filenames also have 'lt' but didn't cause issue

# hand delineated all years
trees.hand <-
  dflist_2_df(list.files("Tree_Crown_Detection/detected_trees_plot_level/hand_delineated/OR", pattern='OR*', full.names = TRUE), list.files("Data/Tree_Crown_Detection/detected_trees_plot_level/hand_delineated/OR", pattern='OR*', full.names = FALSE)) %>% 
  select(c(area,OBJECTID,plot_id,year)) %>% # remove columns we don't need
  unite('tree_id', c(OBJECTID, plot_id, year), sep = '_', remove = FALSE) %>% # create unique id column
  mutate(sqrt.area = sqrt(area)) %>% # area.sqrt for all detected datasets
  mutate(obs_data = "hand")
#* error is just because filenames also have 'hand' but didn't cause issue

# ------ DATA EXPLORATION -------
# combine all 3 datasets into one df
combined.dat <- trees.swa %>% full_join(trees.lt) %>% full_join(., trees.hand)

combined.dat %>%
ggplot(aes(x=sqrt.area)) +
  geom_density(aes(group = year, fill = as.numeric(year), col = as.numeric(year)), alpha = 0.6) +
  facet_wrap(~obs_data, nrow = 3) +
  theme(legend.position = '') + theme_bw()

# -------- CREATE SIZE CLASS - SQRT CROWN AREA -------
## use size classes create by detection algorithm
# square root of area should be our size variable

(class_breaks = seq(0,22,2))
(class_labels = as.character(seq(1,length(class_breaks)-1,1)))

#SWA trees
trees.swa$size_class =
  as.integer(cut(trees.swa$sqrt.area, breaks=class_breaks,labels=class_labels))

trees.swa[which(trees.swa[,'size_class'] > 5),'size_class']<-5

# Local Threshold trees
trees.lt$size_class =
  as.integer(cut(trees.lt$sqrt.area, breaks=class_breaks,labels=class_labels))

trees.lt[which(trees.lt[,'size_class'] > 5),'size_class']<-5

# hand trees
trees.hand$size_class =
  as.integer(cut(trees.hand$sqrt.area, breaks=class_breaks,labels=class_labels))

trees.hand[which(trees.hand[,'size_class'] > 5),'size_class']<-5

# ---- RE-PLOT HISTOGRAMS W/ SIZE CLASS ----
colstype <- c("hand" = "coral", "swa" = "dodgerblue", "lt" = "#c93867")

(hist.plot <- plot_grid(
  trees.hand %>% 
    mutate(size_class = as.numeric(size_class)) %>%
    ggplot(aes(x = size_class)) +
    geom_histogram(aes(fill = "hand"), col = "white", binwidth = 1, alpha = 0.7) + 
    facet_wrap(~year, nrow = 9) +
    ylim(0,250) +
    scale_fill_manual(name = '', values = colstype) +
    theme_classic() +
    theme(legend.position="none"),
  
  trees.swa %>% 
    mutate(size_class = as.numeric(size_class)) %>%
    ggplot(aes(x = size_class)) +
    geom_histogram(aes(fill = "swa"), col = "white", binwidth = 1, alpha = 0.7) + 
    facet_wrap(~year, nrow = 9) +
    ylim(0,250) +
    scale_fill_manual(name = '', values = colstype) +
    theme_classic() +
    theme(legend.position="none"),
  
 trees.lt %>% 
    mutate(size_class = as.numeric(size_class)) %>%
    ggplot(aes(x = size_class)) +
    geom_histogram(aes(fill = "lt"), col = "white", binwidth = 1, alpha = 0.7) + 
    facet_wrap(~year, nrow = 9) +
    ylim(0,250) +
    scale_fill_manual(name = '', values = colstype) +
    theme_classic() +
    theme(legend.position="none"),
  
  ncol = 3
  
))

# ------- CREATE SIZE CLASS COUNTS DATAFRAME ------

# hand trees
plot.hand <- trees.hand %>% group_by(plot_id,year) %>% count(size_class, name = "hand_count") %>%
  mutate(year = as.integer(year))

# SWA RS trees
plot.swa <- trees.swa %>% group_by(plot_id,year) %>% count(size_class, name = "swa_count") %>%
  mutate(year = as.integer(year))

# LT RS trees
plot.lt <- trees.lt %>% group_by(plot_id,year) %>% count(size_class, name = "lt_count") %>%
  mutate(year = as.integer(year))

## Create a dataframe with all size classes for every plot_id, for every yeear

# first column is plot id repeated n times depending on n size classes
plot.class <- data.frame(plot_id = vapply(unique(plot.swa$plot_id), rep, times = 5*length(unique(plot.swa$year)), numeric(5*length(unique(plot.swa$year)))) %>% as.vector())

# year
plot.class$year = vapply(as.integer(unique(plot.swa$year)), rep, times = 5, numeric(5)) %>% as.vector() %>% rep(.,length(unique(plot.swa$plot_id)))

# size class
plot.class$size_class = rep(1:5, times = length(unique(plot.swa$year))*length(unique(plot.swa$plot_id)))

# join
plot.dat <- plot.class %>% 
  full_join(., plot.hand, by = c("plot_id", "size_class", "year")) %>% 
  full_join(., plot.swa, by = c("plot_id", "size_class", "year")) %>%
  full_join(., plot.lt, by = c("plot_id", "size_class", "year")) %>%
  mutate(size_class = as.factor(size_class))

## convert NAs into zeros, because most of time NA's represent an empty size class for a given year and dataset
plot.dat[is.na(plot.dat)] <- 0

## Then go back and add NA's for image-years when there are actually missing values/NA's

# missing data
# year = 1963, missing plot 51,52,53,54,55,191,193,194
# year = 1970, missing plot 47,49,131,132,133,135,21,32,35
# year = 2023, missing plot 177 (field crowns only)
miss1963 <- c(51,52,53,54,55,191,193,194)
miss1970 <- c(47,49,131,132,133,135,21,32,35)

plot.dat[which(plot.dat$year==1963 & plot.dat$plot_id %in% miss1963),c('hand_count','swa_count','lt_count')]<-NA
plot.dat[which(plot.dat$year==1970 & plot.dat$plot_id %in% miss1970),c('hand_count','swa_count','lt_count')]<-NA

# -------- Prep Data for STAN model ------------
# y1 = swa observed
# y2 = lt observed
# x = hand crowns/truth

## rearrange data into arrays, [size_class,plot_id,year]
years <- sort(unique(plot.dat$year)) # vector of years

# obs. 1 (swa)
y1 <- plot.dat %>%  # specify first 
  filter(year==years[1]) %>%
  dplyr::select(c(swa_count, size_class, plot_id)) %>% 
  pivot_wider(names_from = plot_id, values_from = swa_count, names_prefix = "p_") %>%
  dplyr::select(-size_class) %>% 
  as.matrix()


for(i in 2:length(years)) {
  
  y1year <- plot.dat %>% 
    filter(year==years[i]) %>%
    dplyr::select(c(swa_count, size_class, plot_id)) %>% 
    pivot_wider(names_from = plot_id, values_from = swa_count, names_prefix = "p_") %>%
    dplyr::select(-size_class) %>% 
    as.matrix()
  
  y1 <- abind(y1, y1year, along = 3)  #stack year matrices
  
}

y1[is.na(y1)]<-999 # NA's as 999 for STAN

# obs. 2 (lt)

y2 <- plot.dat %>%  # specify first 
  filter(year==years[1]) %>%
  dplyr::select(c(lt_count, size_class, plot_id)) %>% 
  pivot_wider(names_from = plot_id, values_from = lt_count, names_prefix = "p_") %>%
  dplyr::select(-size_class) %>% 
  as.matrix()


for(i in 2:length(years)) {
  
  y2year <- plot.dat %>% 
    filter(year==years[i]) %>%
    dplyr::select(c(lt_count, size_class, plot_id)) %>% 
    pivot_wider(names_from = plot_id, values_from = lt_count, names_prefix = "p_") %>%
    dplyr::select(-size_class) %>% 
    as.matrix()
  
  y2 <- abind(y2, y2year, along = 3)  #stack 
  
}

y2[is.na(y2)]<-999 # NA's for STAN

# truth (hand crowns)

x <- plot.dat %>%  # specify first 
  filter(year==years[1]) %>%
  dplyr::select(c(hand_count, size_class, plot_id)) %>% 
  pivot_wider(names_from = plot_id, values_from = hand_count, names_prefix = "p_") %>%
  dplyr::select(-size_class) %>% 
  as.matrix()


for(i in 2:length(years)) {
  
  xyear <- plot.dat %>% 
    filter(year==years[i]) %>%
    dplyr::select(c(hand_count, size_class, plot_id)) %>% 
    pivot_wider(names_from = plot_id, values_from = hand_count, names_prefix = "p_") %>%
    dplyr::select(-size_class) %>% 
    as.matrix()
  
  x <- abind(x, xyear, along = 3)  #stack 
  
}

x[is.na(x)]<-999 # NA's for STAN

# ----------- Run STAN model ----------------

# dimensions
p = dim(y1)[2]
s = dim(y1)[1] # remove the last 4 size classes for now
yr = dim(y1)[3]

# specify data
modeldata <- list(p = p, s = s, yr = yr, y1 = y1, y2 = y2, x = x)

# Set initial values for parameters
# start <- list(list("lambda1" = rep(0.05,s), "lambda2" = rep(0.05,s)), list("lambda1" = rep(0.05,s), "lambda2" = rep(0.05,s)),list("lambda1" = rep(0.05,s), "lambda2" = rep(0.05,s)))

# fit model
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
options(mc.cores = parallel::detectCores())
fit1 <- stan(file='hand_delineated_based_detection_error_mod.stan', data=modeldata, chains=3, iter=3000, warmup=1500, refresh=5)

# inspect output
launch_shinystan(fit1)
fit1 

# --------- save the posterior estimates all in one dataframe ----------

alpha1<-extract(fit1, 'alpha1')
alpha2<-extract(fit1, 'alpha2')

## put each alpha's parameter estimates into a dataframe

# swa
alpha1.array <-  as.array(alpha1[[1]])
  
dimnames(alpha1.array) <- list(as.character(seq(1:4500)), c('a1s1_', 'a1s2_', 'a1s3_', 'a1s4_', 'a1s5_'), c('1963','1970','1974','1980','1989','2011','2014','2016','2020'))  

alpha1.dat <- as.data.frame(alpha1.array) %>% 
  mutate(iter = seq(1,dim(alpha1[[1]])[1], by = 1)) %>% # add a column for iteration
  pivot_longer(starts_with("a"), values_to = "alpha.est", names_to = "alpha_id")  %>%
  mutate('obs_data' = 'swa') %>%
  separate('alpha_id', sep = '_', c('size_class', 'year'), remove = F) %>%
  mutate(size_class = str_remove_all(size_class, "a1s")) %>%
  mutate(year = as.factor(sub('.', '',year)))


# lt
alpha2.array <-  as.array(alpha2[[1]])

dimnames(alpha2.array) <- list(as.character(seq(1:4500)), c('a2s1_', 'a2s2_', 'a2s3_', 'a2s4_', 'a2s5_'), c('1963','1970','1974','1980','1989','2011','2014','2016','2020'))  

alpha2.dat <- as.data.frame(alpha2.array) %>% 
  mutate(iter = seq(1,dim(alpha2[[1]])[1], by = 1)) %>% # add a column for iteration
  pivot_longer(starts_with("a"), values_to = "alpha.est", names_to = "alpha_id")  %>%
  mutate('obs_data' = 'lt') %>%
  separate('alpha_id', sep = '_', c('size_class', 'year'), remove = F) %>%
  mutate(size_class = str_remove_all(size_class, "a2s")) %>%
  mutate(year = as.factor(sub('.', '',year)))

# -------- filter estimates to the 90% CI ----

# filter each unique alpha id separately

## alpha 1 / SWA
alpha.names <- unique(alpha1.dat$alpha_id)

low.ci <- alpha1.dat %>% filter(alpha_id==alpha.names[1]) %>% pull(alpha.est) %>% quantile(., 0.05)
up.ci <- alpha1.dat %>% filter(alpha_id==alpha.names[1]) %>% pull(alpha.est) %>% quantile(., 0.95)

swa.90.ci <- alpha1.dat[which(alpha1.dat[,"alpha_id"]==alpha.names[1]
                                   & alpha1.dat[,"alpha.est"] < up.ci & 
                                alpha1.dat[,"alpha.est"] > low.ci),]

# loop over the other alphas 

for(i in 2:length(alpha.names)) {
  
  low.ci <- alpha1.dat %>% filter(alpha_id==alpha.names[i]) %>% pull(alpha.est) %>% quantile(., 0.05)
  up.ci <- alpha1.dat %>% filter(alpha_id==alpha.names[i]) %>% pull(alpha.est) %>% quantile(., 0.95)
  
  
  swa.90.ci <- rbind(swa.90.ci, alpha1.dat[which(alpha1.dat[,"alpha_id"]==alpha.names[i]
                                                           & alpha1.dat[,"alpha.est"] < up.ci & 
                                                             alpha1.dat[,"alpha.est"] > low.ci),])
  
}

## alpha 2 / LT
alpha.names <- unique(alpha2.dat$alpha_id)

low.ci <- alpha2.dat %>% filter(alpha_id==alpha.names[1]) %>% pull(alpha.est) %>% quantile(., 0.05)
up.ci <- alpha2.dat %>% filter(alpha_id==alpha.names[1]) %>% pull(alpha.est) %>% quantile(., 0.95)

lt.90.ci <- alpha2.dat[which(alpha2.dat[,"alpha_id"]==alpha.names[1]
                              & alpha2.dat[,"alpha.est"] < up.ci & 
                                alpha2.dat[,"alpha.est"] > low.ci),]

# loop over the other alphas 

for(i in 2:length(alpha.names)) {
  
  low.ci <- alpha2.dat %>% filter(alpha_id==alpha.names[i]) %>% pull(alpha.est) %>% quantile(., 0.05)
  up.ci <- alpha2.dat %>% filter(alpha_id==alpha.names[i]) %>% pull(alpha.est) %>% quantile(., 0.95)
  
  
  lt.90.ci <- rbind(lt.90.ci, alpha2.dat[which(alpha2.dat[,"alpha_id"]==alpha.names[i]
                                                 & alpha2.dat[,"alpha.est"] < up.ci & 
                                                   alpha2.dat[,"alpha.est"] > low.ci),])
  
}


# -------- Figure 3 (OR Site supplment) ------


## plot 90% posterior credible intervals
yr_pallete <- c('1963'='#f6e8c3','1970'='#dfc27d','1974'='#bf812d','1980'='#8c510a','1989'='#543005','2011'='#c7eae5','2014'='#80cdc1','2016'='#35978f','2020'='#01665e')

plot_grid(
  # swa
  swa.90.ci %>%  # 90% credible interval
    ggplot(aes(x = alpha.est)) + 
    geom_density(alpha = 0.5, aes(fill = year, col = year)) + 
    geom_vline(xintercept = 1, lty = 2, lwd = .75) + 
    facet_wrap(vars(size_class), scales = "free_y", nrow = 15, labeller = as_labeller(
      c("1" = "0-2", "2" = "2-4", "3" = "4-6", "4" = "6-8", "5" = "8+")), strip.position = "left") +
    scale_fill_manual(labels = c('1963','1970','1974','1980','1989','2011','2014','2016','2020'), name = '', values = yr_pallete) +
    scale_color_manual(labels = c('1963','1970','1974','1980','1989','2011','2014','2016','2020'), name = '', values = yr_pallete) +
    scale_x_log10(limits = c(0.0005,20), labels = scales::number_format(accuracy = 0.01)) +
    labs(y = expression(paste("Size range  ", (sqrt("crown area")))), x = expression(paste("estimated error parameter ", (lambda)))) + 
    theme(legend.position="none",
          text = element_text(size = 13),
          axis.text.y=element_blank(),
          axis.ticks.y=element_blank(),
          strip.background = element_blank(), strip.placement = "outside",
          panel.background = element_rect(linetype = "solid",fill = NA),
          panel.border = element_rect(linetype = "solid", fill = NA),
          panel.grid.major = element_line(colour = NA)),
  
  # lt 
  lt.90.ci %>%  # 90% credible interval
    ggplot(aes(x = alpha.est)) + 
    geom_density(alpha = 0.5, aes(fill = year, col = year)) + 
    geom_vline(xintercept = 1, lty = 2, lwd = .75) + 
    facet_wrap(vars(size_class), scales = "free_y", nrow = 15, strip.position = "left") +
    scale_fill_manual(labels = c('1963','1970','1974','1980','1989','2011','2014','2016','2020'), name = '', values = yr_pallete) +
    scale_color_manual(labels = c('1963','1970','1974','1980','1989','2011','2014','2016','2020'), name = '', values = yr_pallete) +
    scale_x_log10(limits = c(0.0005,20), labels = scales::number_format(accuracy = 0.01)) +
    labs(x = expression(paste("estimated error parameter ", (lambda))), y = "") + 
    theme(text = element_text(size = 13),
          strip.text = element_blank(),
          axis.text.y=element_blank(),
          axis.ticks.y=element_blank(),
          panel.background = element_rect(linetype = "solid",fill = NA),
          panel.border = element_rect(linetype = "solid", fill = NA),
          panel.grid.major = element_line(colour = NA)),
  
  rel_widths = c(1,1.2), 
  ncol = 2
)
dev.off()

# ---------- POSTERIOR PREDICTIVE CHECK ------------

## deviance

dev_ppc <- function(x,y,alpha,niter) {
  
  # x=x # debugging
  # y=y1
  # alpha=alpha1
  # phi=phi1
  # niter=length(unique((swa.params$iter)))
  # 
  ## Re-assign NA's to any missing values assigned 999
  y.obs <- y
  x.obs <- x
  
  y.obs[which(x==999)]<-NA
  x.obs[which(x==999)]<-NA
  
  # s = # of size classes
  yhat <- array(NA,c(dim(x)[2],s,yr,niter))
  prob <- array(NA,c(dim(x)[2],s,yr,niter))
  
  for (k in 1:niter) {
    
    # k=1
    
    for(t in 1:yr) {
      
      # t=1
      
      for(i in 1:s) {
        
        yhat[,i,t,k] <- rpois(n=dim(x.obs)[2],(x.obs[i,,t]+0.01)*alpha[[1]][k,i,t]) 
        
        prob[,i,t,k] <- (x.obs[i,,t]+0.01)*alpha[[1]][k,i,t]
        
      }
      
    }  
    
  }
  
  # Calculate bayesian p value using deviance
  devsim <- array(NA,c(s,yr,niter))
  devobs <- array(NA,c(s,yr,niter))
  
  pvals <- matrix(NA,yr,s)
  
  for(t in 1:yr) {
    
    for(i in 1:s) {
      
      for(k in 1:niter) {
        
        devobs[i,t,k] <- -2*sum(dpois(y.obs[i,,t],prob[,i,t,k],log = T), na.rm = T)
        devsim[i,t,k] <- -2*sum(dpois(yhat[,i,t,k],prob[,i,t,k],log = T), na.rm = T)
        
      }
      
      pval = 0
      
      for(k in 1:niter) {
        
        if(devsim[i,t,k]>devobs[i,t,k]) {pval=pval+1}
        
      }
      # between 0.1 and 0.9 indicates our model does a good job of capturing the distribution of the observed data in our model
      hist(devobs[i,t,], col=rgb(0,0,1,1/4), xlim=c(0,max(devobs[i,t,])), main = c(i,t))  
      hist(devsim[i,t,], col=rgb(1,0,0,1/4), add=T)  
      
      pvals[t,i] <- pval/niter
    }
    
  }
  
  return(pvals)
}

# swa
dev_ppc(x=x,y=y1,alpha=alpha1,niter=length(unique((alpha1.dat$iter))))
# lt
dev_ppc(x=x,y=y2,alpha=alpha2,niter=length(unique((alpha2.dat$iter))))

## mean
mean_ppc <- function(x,y,gamma,alpha,phi,niter) {
  
  # x=x # debugging
  # y=y1
  # alpha=alpha1
  # phi=phi1
  # niter=length(unique((swa.params$iter)))
  
  
  ## Re-assign NA's to any missing values assigned 999
  y.obs <- y
  x.obs <- x
  
  y.obs[which(x==999)]<-NA
  x.obs[which(x==999)]<-NA
  
  # predicted valuses
  yhat <- array(NA,c(dim(x)[2],s,yr,niter))
  
  for (k in 1:niter) {
    
    for(t in 1:yr) {
      
      for(i in 1:s) {
        
        yhat[,i,t,k] <- rpois(n=dim(x.obs)[2],(x.obs[i,,t]+0.01)*alpha[[1]][k,i,t])  
        
      }
      
    }
    
  }
  
  musim <- apply(yhat, MARGIN = c(2,3,4), FUN = mean, na.rm = T)
  muobs <- apply(y.obs, MARGIN = c(1,3), FUN = mean, na.rm = T)
  
  # bayes p val for each size class
  pvals <- matrix(NA,yr,s)
  
  for(t in 1:yr) {
    
    for(i in 1:s) {
      
      # print(c(i,t))
      
      pval = 0
      
      for(k in 1:niter) {
        
        if(musim[i,t,k]>muobs[i,t]) {pval=pval+1}
      }
      
      # print(pval/niter)
      
      hist(musim[i,t,], col=rgb(1,0,0,1/4), main=c(i,t))
      abline(v = quantile(musim[i,t,], probs = c(0.05, 0.95)),
             col = "red", lwd = 2)
      abline(v = muobs[i,t], col='blue', lwd = 2)  # blue
      
      pvals[t,i] <- pval/niter 
      
      
    }
    
  }
  
  return(pvals)
  
}

# swa
mean_ppc(x=x,y=y1,alpha=alpha1,niter=length(unique((alpha1.dat$iter))))
# lt
mean_ppc(x=x,y=y2,alpha=alpha2,niter=length(unique((alpha2.dat$iter))))

#
# ---------- Save posterior *point* estimates to file ------------
## SWA

# save mean, and sd
save.params.swa <- alpha1.dat %>% 
  group_by(year,size_class) %>%
  summarise(alphamean = mean(alpha.est, na.rm = T),
            alphasd = sd(alpha.est, na.rm = T), 
            lower_ci = quantile(alpha.est, na.rm = T, 0.05), 
            upper_ci = quantile(alpha.est, na.rm = T, 0.95)) %>%
  mutate(obs_data = 'swa', obs_model = 'manual_delineation_all_years')

## LT

# save median, lower and upper CIs
save.params.lt <- alpha2.dat %>% 
  group_by(year,size_class) %>%
  summarise(alphamean = mean(alpha.est, na.rm = T),
            alphasd = sd(alpha.est, na.rm = T), 
            lower_ci = quantile(alpha.est, na.rm = T, 0.05), 
            upper_ci = quantile(alpha.est, na.rm = T, 0.95)) %>%
  mutate(obs_data = 'lt', obs_model = 'manual_delineation_all_years')

## combine
save.alphas <- save.params.swa %>% 
  full_join(., save.params.lt) %>%
  mutate(obs_model = 'manual_delineation_all_years') %>%
  mutate(study_area = 'OR')

## save combined to file
save.alphas %>% write.csv(.,row.names = F,"class_based_obs_mod_par_ests_allyrs_or_inverse_v3.csv")

#
# -------- Save posterior distribution ----------
alpha1.dat %>% mutate(site = 'OR') %>% write.csv(.,row.names = F,"class_based_allyrs_or_inv_post_dist_v3_swa.csv")

alpha2.dat %>% mutate(site = 'OR') %>% write.csv(.,row.names = F,"class_based_allyrs_or_inv_post_dist_v3_lt.csv")


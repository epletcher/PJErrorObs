library(tidyverse)
library(rstan)
library(shinystan)
library(LaplacesDemon)

# ** SET WORKING DIRECTIONG TO DATA FILE LOCATION
# --------- load plot level data --------------
# detected y/no exists only for the the cut trees in the CANV area

## LOAD CANV field measurements
canv.trees <- read.csv("Processed_Field_Data/CANV_field_data/tree_level_data_full_xy_w_ab_w_ages.csv") %>% 
  dplyr::select(c(ID, mean_age)) %>% 
  rename(age_2022 = mean_age)

## LOAD Aged tree detection

# SWA
detect.swa <- read.csv("Tree_Crown_Detection/individual_crown_tracking/swa/detection_of_aged_field_trees.csv") %>% 
  dplyr::select(c(year, id, detected)) %>% 
  rename(ID = id) %>%
  rename('detect_swa' = detected)

# LT
detect.lt <- read.csv("Tree_Crown_Detection/individual_crown_tracking/local_thresh/detection_of_aged_field_trees_lt.csv") %>% 
  dplyr::select(c(year, id, detected)) %>% 
  rename(ID = id) %>%
  rename('detect_lt'=detected)

# Manual/hand delineated
detect.hand <- read.csv("Tree_Crown_Detection/individual_crown_tracking/hand_delineated/manual_detection_of_aged_field_trees.csv") %>% 
  dplyr::select(c(year, id, detected)) %>% 
  rename(ID = id) %>%
  rename('detect_hand'=detected)


# merge data sets
combined <- detect.swa %>% 
  left_join(detect.lt) %>%
  left_join(detect.hand) %>%
  left_join(canv.trees) %>%
  mutate(age = age_2022-(2022-year)) 

# ----- plot age vs. size --------

agevsize <- read.csv("Processed_Field_Data/CANV_field_data/tree_level_data_full_xy_w_ab_w_ages.csv") %>% 
  dplyr::select(c(ID, mean_age,axis.a,axis.b)) %>% 
  rename(age_2022 = mean_age) %>% 
  mutate(area = pi*axis.a*axis.b) %>%
  mutate(sqrt.area = sqrt(area))

(class_breaks = seq(0,22,2))
(class_labels = as.character(seq(1,length(class_breaks)-1,1)))

# SWA trees
agevsize$size_class =
  as.integer(cut(agevsize$sqrt.area, breaks=class_breaks,labels=class_labels))

agevsize[which(agevsize[,'size_class'] > 5),'size_class']<-5


agevsize %>% 
  filter(age_2022>0) %>% 
  ggplot(aes(x=age_2022,y=sqrt.area)) + 
  geom_point() + 
  theme_classic() + 
  labs(y = expression((sqrt("Crown area"))), x = "Age")

## ------- RUN STAN MODEL ----------

## with random effect for year

# prep data for stan model
y1 <- combined %>% filter(age > 0) %>% 
  select(c(year, detect_swa, ID)) %>% 
  pivot_wider(., values_from = detect_swa, names_from = ID) %>%
  select(-year) %>% as.matrix()

y1[is.na(y1)] <- 999 # convert NA's to 999 for stan to skip over

y2 <- combined %>% filter(age > 0) %>%
  select(c(year, detect_lt, ID)) %>% 
  pivot_wider(., values_from = detect_lt, names_from = ID) %>%
  select(-year) %>% as.matrix()

y2[is.na(y2)] <- 999

y3 <- combined %>% filter(age > 0) %>%
  select(c(year, detect_hand, ID)) %>% 
  pivot_wider(., values_from = detect_hand, names_from = ID) %>%
  select(-year) %>% as.matrix()

y3[is.na(y3)] <- 999

a <- combined %>% filter(age > 0) %>%
  select(c(year, age, ID)) %>% 
  pivot_wider(., values_from = age, names_from = ID) %>%
  select(-year) %>% as.matrix()

a[is.na(a)] <- 999

# dimensions
i = dim(y1)[2]
yr = dim(y1)[1]
# specify data
modeldata <- list(i = i, yr = yr, y1 = y1, y2 = y2, y3 = y3, a = a) 

# fit model
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
options(mc.cores = parallel::detectCores())
fit1 <- stan(file='age_based_detection_mod_random_year.stan', data=modeldata, chains=3, iter=3000, warmup=1500)

fit1

launch_shinystan(fit1)

# -------- EXTRACT PARAMETER EST. (w/ year effect) ------

# create a dataframe for each detection method

swa.betas <- as.matrix(fit1, pars = c("beta0_1","beta1_1")) %>% 
  as.data.frame()

swa.gammas <- as.matrix(fit1, pars = c("gamma1[1]","gamma1[2]","gamma1[3]","gamma1[4]",
                                       "gamma1[5]","gamma1[6]","gamma1[7]","gamma1[8]")) %>% 
  as.data.frame()

lt.betas <- as.matrix(fit1, pars = c("beta0_2","beta1_2")) %>% 
  as.data.frame()

lt.gammas <- as.matrix(fit1, pars = c("gamma2[1]","gamma2[2]","gamma2[3]","gamma2[4]",
                                      "gamma2[5]","gamma2[6]","gamma2[7]","gamma2[8]")) %>% 
  as.data.frame()

hand.betas <- as.matrix(fit1, pars = c("beta0_3","beta1_3")) %>% 
  as.data.frame()

hand.gammas <- as.matrix(fit1, pars = c("gamma3[1]","gamma3[2]","gamma3[3]","gamma3[4]",
                                        "gamma3[5]","gamma3[6]","gamma3[7]","gamma3[8]")) %>% 
  as.data.frame()

#

# -------- GENERATE PREDICTIONS (w/ year effect) --------

# vector of sizes
obs.range <- seq(0,175, 0.5)

# empty array for predictions, by size, iteration, and year
swa.pred.range <- lt.pred.range <- hand.pred.range <- array(NA,c(length(obs.range),yr,length(swa.betas$beta0_1)))

# loop over iterations and years, generate predictions
for (k in 1:length(swa.betas$beta0_1)) {
  
  for(t in 1:yr) {

swa.pred.range[,t,k] <- invlogit(swa.betas$beta0_1[k] + swa.betas$beta1_1[k]*obs.range + swa.gammas[k,t])

lt.pred.range[,t,k] <- invlogit(lt.betas$beta0_2[k] + lt.betas$beta1_2[k]*obs.range + lt.gammas[k,t])

hand.pred.range[,t,k] <- invlogit(hand.betas$beta0_3[k] + hand.betas$beta1_3[k]*obs.range + hand.gammas[k,t])

  }
  
}


# extract median and 90% credible intervals of detected size 
med.pred.swa <- apply(swa.pred.range, MARGIN = c(1,2), FUN = median)
colnames(med.pred.swa) <- c('1963', '1968', '1977', '2010', '2013', '2015', '2017', '2019')

low.pred.swa <- apply(swa.pred.range, MARGIN = c(1,2), FUN = quantile, 0.05) # low
colnames(low.pred.swa) <- c('1963', '1968', '1977', '2010', '2013', '2015', '2017', '2019')

up.pred.swa <- apply(swa.pred.range, MARGIN = c(1,2), FUN = quantile, 0.95) # up
colnames(up.pred.swa) <- c('1963', '1968', '1977', '2010', '2013', '2015', '2017', '2019')

med.pred.lt <- apply(lt.pred.range, MARGIN = c(1,2), FUN = median)
colnames(med.pred.lt) <- c('1963', '1968', '1977', '2010', '2013', '2015', '2017', '2019')

low.pred.lt <- apply(lt.pred.range, MARGIN = c(1,2), FUN = quantile, 0.05) # low
colnames(low.pred.lt) <- c('1963', '1968', '1977', '2010', '2013', '2015', '2017', '2019')

up.pred.lt <- apply(lt.pred.range, MARGIN = c(1,2), FUN = quantile, 0.95) # up
colnames(up.pred.lt) <- c('1963', '1968', '1977', '2010', '2013', '2015', '2017', '2019')

med.pred.hand <- apply(hand.pred.range, MARGIN = c(1,2), FUN = median)
colnames(med.pred.hand) <- c('1963', '1968', '1977', '2010', '2013', '2015', '2017', '2019')

low.pred.hand <- apply(hand.pred.range, MARGIN = c(1,2), FUN = quantile, 0.05) # low
colnames(low.pred.hand) <- c('1963', '1968', '1977', '2010', '2013', '2015', '2017', '2019')

up.pred.hand <- apply(hand.pred.range, MARGIN = c(1,2), FUN = quantile, 0.95) # up
colnames(up.pred.hand) <- c('1963', '1968', '1977', '2010', '2013', '2015', '2017', '2019')

#
# -------- PLOT PREDICTIONS (w/ year effect) ------------

## plot each method as its own graph with predictions for each year plotted separately
# swa df 
med.swa.df <- med.pred.swa %>% as.data.frame() %>% 
  mutate('age' = obs.range) %>% 
  pivot_longer(!age, names_to = 'year', values_to = 'med')

low.swa.df <- low.pred.swa %>% as.data.frame() %>% 
  mutate('age' = obs.range) %>% 
  pivot_longer(!age, names_to = 'year', values_to = 'low')

up.swa.df <- up.pred.swa %>% as.data.frame() %>% 
  mutate('age' = obs.range) %>% 
  pivot_longer(!age, names_to = 'year', values_to = 'up')

swa.plot.dat <- med.swa.df %>% 
  left_join(., low.swa.df) %>%
  left_join(., up.swa.df) %>%
  mutate('method' = rep('detect_swa',dim(med.swa.df)[1]))
  
# lt df 
med.lt.df <- med.pred.lt %>% as.data.frame() %>% 
  mutate('age' = obs.range) %>% 
  pivot_longer(!age, names_to = 'year', values_to = 'med')

low.lt.df <- low.pred.lt %>% as.data.frame() %>% 
  mutate('age' = obs.range) %>% 
  pivot_longer(!age, names_to = 'year', values_to = 'low')

up.lt.df <- up.pred.lt %>% as.data.frame() %>% 
  mutate('age' = obs.range) %>% 
  pivot_longer(!age, names_to = 'year', values_to = 'up')

lt.plot.dat <- med.lt.df %>% 
  left_join(., low.lt.df) %>%
  left_join(., up.lt.df) %>%
  mutate('method' = rep('detect_lt',dim(med.lt.df)[1]))

# hand df 
med.hand.df <- med.pred.hand %>% as.data.frame() %>% 
  mutate('age' = obs.range) %>% 
  pivot_longer(!age, names_to = 'year', values_to = 'med')

low.hand.df <- low.pred.hand %>% as.data.frame() %>% 
  mutate('age' = obs.range) %>% 
  pivot_longer(!age, names_to = 'year', values_to = 'low')

up.hand.df <- up.pred.hand %>% as.data.frame() %>% 
  mutate('age' = obs.range) %>% 
  pivot_longer(!age, names_to = 'year', values_to = 'up')

hand.plot.dat <- med.hand.df %>% 
  left_join(., low.hand.df) %>%
  left_join(., up.hand.df) %>%
  mutate('method' = rep('detect_hand',dim(med.hand.df)[1]))

# combined plot data
plot.dat.bayes <- swa.plot.dat %>% 
  full_join(lt.plot.dat) %>%
  full_join(.,hand.plot.dat) %>%
  mutate(method = factor(method, levels=c('detect_hand', 'detect_swa', 'detect_lt')))

recode.dat <- combined.long %>% 
  mutate(detected = if_else(detected==1,0.58,0))  %>%
  mutate(method = factor(method, levels=c('detect_hand', 'detect_swa', 'detect_lt')))

yr_pallete <- c('1963'='#dfc27d','1968'='#bf812d','1977'='#8c510a','2010'='#c7eae5','2013'='#80cdc1','2015'='#35978f','2017'='#01665e','2019'='#003c30')

plot.dat.bayes %>%
  ggplot(aes(x = age, y = med)) +
  geom_point(data = recode.dat, aes(x = age, y = detected, col = year), alpha = 0.4) +
  geom_ribbon(aes(ymin = low, ymax = up, group = year, fill = year), 
              alpha=0.15) +
  geom_line(aes(group = year, col = year), alpha = 0.8, lwd = 1.15) +
  facet_wrap(vars(method), labeller = as_labeller(
    c("detect_hand" = "Manual", "detect_swa" = "Auto: SWA", "detect_lt" = "Auto: local threshold"))) +
  scale_color_manual(values = yr_pallete) +
  scale_fill_manual(values = yr_pallete) +
  labs(x = "Age", y = "Probability of detection") +
  ylim(0,0.58) +
  xlim(0,180) +
  theme(
    strip.background = element_blank(), strip.placement = "outside",
    legend.justification = c("right", "top"),
    legend.title=element_blank(),
    legend.spacing.y = unit(-.2, 'cm'),
    legend.box.margin = margin(4,4,4,4),
    legend.key=element_blank(),
    legend.key.size = unit(0.75, 'cm'),
    legend.text=element_text(size=11),
    text = element_text(size=18),
    panel.background = element_rect(linetype = "solid",fill = NA),
    panel.border = element_rect(linetype = "solid", fill = NA)
  )

# ---------- Save posterior *point* estimates to file ------------

## save median, lower and upper CIs
# ** only saving calculated probability of detection for trees age = 150 years old.
save.params <- plot.dat.bayes %>% 
  filter(age==150) %>%
  rename('p_detectin_median' = med, 'p_detection_lower_ci' = low, 'p_detection_upper_ci' = up) %>%
  mutate(obs_model = 'field_based',study_area = 'CANV')


## save correct study areas to file
write.csv(save.params,row.names = F,"Tree_Crown_Detection/observation_error_param_ests/point_estimates_for_supplement/age_at_detection_mod_par_ests_canv.csv")

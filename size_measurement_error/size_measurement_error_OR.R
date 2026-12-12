library(tidyverse)
library(rstan)
library(shinystan)


## LOAD DATA

swa <- read.csv("G:/.shortcut-targets-by-id/1FPlPAVacVgAROSPXMiiOGb2Takzm2241/PJ_Photo/Data/Tree_Crown_Detection/individual_crown_tracking/swa/OR_fieldcrowns_for_size_error_swa.csv") %>% 
  mutate(field_area = axis.a*axis.b*pi) %>%
  select(c(ID, detected_area, field_area)) %>% 
  rename(swa_size = detected_area)

lt <- read.csv("G:/.shortcut-targets-by-id/1FPlPAVacVgAROSPXMiiOGb2Takzm2241/PJ_Photo/Data/Tree_Crown_Detection/individual_crown_tracking/local_thresh/OR_fieldcrowns_for_size_error_lt.csv")  %>% 
  mutate(field_area = axis.a*axis.b*pi) %>%
  select(c(ID, detected_area, field_area)) %>% 
  rename(lt_size = detected_area)

hand <- read.csv("G:/.shortcut-targets-by-id/1FPlPAVacVgAROSPXMiiOGb2Takzm2241/PJ_Photo/Data/Tree_Crown_Detection/individual_crown_tracking/hand_delineated/OR_fieldcrowns_for_size_error_hand.csv")  %>% 
  mutate(field_area = axis.a*axis.b*pi) %>%
  select(c(ID, detected_area, field_area)) %>% 
  rename(hand_size = detected_area)

## DATA EXPLORATION
# plot estimate size against true size all on one plots, for data exploration

plot.dat <- swa %>% 
  left_join(lt) %>% 
  left_join(., hand) %>% 
  pivot_longer(c(swa_size,hand_size,lt_size), names_to = "method", values_to = "detected_area") %>%
  mutate(sqrt_d_area = sqrt(detected_area)) %>%
  mutate(sqrt_f_area = sqrt(field_area))

colstype1 <- c("swa_size" = "dodgerblue", "lt_size" = "#c93867", "hand_size" = "coral")

plot.dat %>% ggplot(aes(x = sqrt_f_area, y = sqrt_d_area)) +
  geom_point(aes(group = method, col = method), alpha = 0.7) +
  geom_smooth(method = 'lm', aes(group = method, col = method, fill = method), alpha = 0.4) +
  scale_fill_manual(values = colstype1) +
  scale_color_manual(values = colstype1) + 
  geom_abline(col = "black", lty = 2) +
  xlab("field size") +
  ylab("detected size") +
  theme_classic() +
  theme(text = element_text(size = 14),
        legend.justification = c("right", "top"),
        legend.position = c(.95, .2),
        legend.key.size = unit(0.5, 'cm'),
        legend.text=element_text(size=10))

# name = "", labels = c('manual', 'LT', 'SWA')

## STAN MODEL

# prep data for stan model & convert NA's to 999
x1 <- swa %>% mutate(swa_sqrt_area = sqrt(swa_size)) %>% pull(swa_sqrt_area)
x1[is.na(x1)] <- 999

x2 <- lt %>% mutate(lt_sqrt_area = sqrt(lt_size)) %>% pull(lt_sqrt_area)
x2[is.na(x2)]<- 999

x3 <- hand %>% mutate(hand_sqrt_area = sqrt(hand_size)) %>% pull(hand_sqrt_area)
x3[is.na(x3)]<- 999

y <- swa %>% mutate(field_sqrt_area = sqrt(field_area)) %>% pull(field_sqrt_area)

# dimensions
i = length(x1)
# specify data
modeldata <- list(i = i, x1 = x1, x2 = x2, x3 = x3, y = y) 

# fit model
options(mc.cores = parallel::detectCores())
fit1 <- stan(file='C:/Save_local/Githubrepos/PJErrorQuant/size_measurement_error/size_measurement_error_mod.stan', data=modeldata, chains=3, iter=3000, warmup=1500)

fit1
launch_shinystan(fit1)
#
# ----------- SAVE WORKSPACE ---------------
save.image("G:/.shortcut-targets-by-id/1FPlPAVacVgAROSPXMiiOGb2Takzm2241/PJ_Photo/Scripts/crown_size_measurement_error/size_measurement_error_OR.RData")

#
# ----------- LOAD WORKSPACE ---------------

load("G:/.shortcut-targets-by-id/1FPlPAVacVgAROSPXMiiOGb2Takzm2241/PJ_Photo/Scripts/crown_size_measurement_error/size_measurement_error_OR.RData")

# -------- EXTRACT PARAMETER EST. ---------

# create a dataframe for each detection method
swa.params <- as.matrix(fit1, pars = c("alpha0_1","alpha1_1","sigo1")) %>% 
  as.data.frame() %>%
  mutate(obs_data = "swa")

lt.params <- as.matrix(fit1, pars = c("alpha0_2","alpha1_2","sigo2")) %>%
  as.data.frame() %>%
  mutate(obs_data = "lt")

hand.params <- as.matrix(fit1, pars = c("alpha0_3","alpha1_3","sigo3")) %>% 
  as.data.frame() %>%
  mutate(obs_data = "manual")

#
# -------- GENERATE PREDICTIONS --------

# convert 999's back to NA's
x1.obs <- swa %>% mutate(swa_sqrt_area = sqrt(swa_size)) %>% pull(swa_sqrt_area)

x2.obs <- lt %>% mutate(lt_sqrt_area = sqrt(lt_size)) %>% pull(lt_sqrt_area)

x3.obs <- hand %>% mutate(hand_sqrt_area = sqrt(hand_size)) %>% pull(hand_sqrt_area)

# vector of sizes
obs.range <- seq(0.6,12, 0.2)

# loop over iterations, generate predictions
swa.pred.range <- matrix(NA,length(obs.range),length(swa.params$alpha0_1))
lt.pred.range <- matrix(NA,length(obs.range),length(lt.params$alpha0_2))
hand.pred.range <- matrix(NA,length(obs.range),length(hand.params$alpha0_3))

for (k in 1:length(swa.params$alpha0_1)) {
  
  swa.pred.range[,k] <- swa.params$alpha0_1[k] + swa.params$alpha1_1[k]*obs.range # here we are interested in the mean relationship, not the stoachasiticty that gets added from the process error
  
  lt.pred.range[,k] <- lt.params$alpha0_2[k] + lt.params$alpha1_2[k]*obs.range
  
  hand.pred.range[,k] <- hand.params$alpha0_3[k] + hand.params$alpha1_3[k]*obs.range
  
}


# extract median and 90% credible intervals of detected size 
med.pred.swa <- apply(swa.pred.range, MARGIN = 1, FUN = median)
low.pred.swa <- apply(swa.pred.range, MARGIN = 1, FUN = quantile, 0.05) # low
up.pred.swa <- apply(swa.pred.range, MARGIN = 1, FUN = quantile, 0.95) # up

med.pred.lt <- apply(lt.pred.range, MARGIN = 1, FUN = median)
low.pred.lt <- apply(lt.pred.range, MARGIN = 1, FUN = quantile, 0.05) # low
up.pred.lt <- apply(lt.pred.range, MARGIN = 1, FUN = quantile, 0.95) # up

med.pred.hand <- apply(hand.pred.range, MARGIN = 1, FUN = median)
low.pred.hand <- apply(hand.pred.range, MARGIN = 1, FUN = quantile, 0.05) # low
up.pred.hand <- apply(hand.pred.range, MARGIN = 1, FUN = quantile, 0.95) # up

#
# -------- PLOT PREDICTIONS ------------

## reformat predictions

# swa df 
swa.plot.dat <- data.frame('med' = med.pred.swa,'low' = low.pred.swa, 'up' = up.pred.swa, 'method' = rep('auto: SWA',length(med.pred.swa))) %>% 
  mutate('detected_size' = obs.range)

# lt df 
lt.plot.dat <- data.frame('med' = med.pred.lt,'low' = low.pred.lt, 'up' = up.pred.lt, 'method' = rep('auto: local threshold',length(med.pred.swa))) %>% 
  mutate('detected_size' = obs.range)

# hand df 
hand.plot.dat <- data.frame('med' = med.pred.hand,'low' = low.pred.hand, 'up' = up.pred.hand, 'method' = rep('manual',length(med.pred.hand))) %>% 
  mutate('detected_size' = obs.range)

# combined plot data
plot.dat.bayes <- swa.plot.dat %>% 
  full_join(lt.plot.dat) %>%
  full_join(.,hand.plot.dat)

## plot
# rename obs data dataframe
plot.dat.rename <- plot.dat %>% mutate(method = if_else(method == 'swa_size', 'auto: SWA', if_else(method == 'lt_size', 'auto: local threshold', 'manual')))

colstype2 <- c("auto: SWA" = "dodgerblue", "auto: local threshold" = "#c93867", "manual" = "coral")
## plot
pdf("C:/Save_local/Githubrepos/PJErrorQuant/size_measurement_error/figures/measurement_error_OR.pdf",width = 6,height=6)

plot.dat.bayes %>% 
  ggplot(aes(x = detected_size, y = med)) +
  geom_point(data = plot.dat.rename, aes(x = sqrt_d_area, y = sqrt_f_area, col = method), alpha = 0.7) +
  geom_ribbon(aes(ymin = low, ymax = up, group = method, fill = method), 
              alpha=0.3) +
  scale_color_manual(values = colstype2) +
  scale_fill_manual(values = colstype2) +
  geom_line(aes(group = method, col = method), lwd = 1.25) +
  geom_abline(intercept = 0, slope = 1, lty = 2, col = 'black') +
  labs(x = expression(paste("remotely sensed size", (sqrt("crown area")))), y = expression(paste("field measured size", (sqrt("crown area"))))) +
  ylim(-0.5,12) +
  xlim(0,10) +
  theme(
    #legend.justification = c("right", "bottom"),
    legend.position = c(.25, .85),
    legend.title=element_blank(),
    legend.spacing.y = unit(-.2, 'cm'),
    legend.box.margin = margin(4,4,4,4),
    legend.key=element_blank(),
    legend.key.size = unit(0.75, 'cm'),
    legend.text=element_text(size=13),
    text = element_text(size=18),
    panel.background = element_rect(linetype = "solid",fill = NA),
    panel.border = element_rect(linetype = "solid", fill = NA)
  )

dev.off()
# 

# ---------- Save posterior *point* estimates to file ------------

## save median, lower and upper CIs for slope intercept and variance

swa.params.save <- swa.params %>%
  rename(beta0 = alpha0_1, beta1 = alpha1_1, sigo = sigo1)

lt.params.save <- lt.params %>%
  rename(beta0 = alpha0_2, beta1 = alpha1_2, sigo = sigo2)

hand.params.save <- hand.params %>%
  rename(beta0 = alpha0_3, beta1 = alpha1_3, sigo = sigo3)

save.params <-  swa.params.save %>% 
  full_join(., lt.params.save) %>%
  full_join(., hand.params.save) %>%
  pivot_longer(c(beta0, beta1, sigo), names_to = 'parameter', values_to = 'estimate') %>%
  group_by(parameter, obs_data) %>%
  summarise(median = median(estimate, na.rm = T), lower_ci = quantile(estimate, na.rm = T, 0.05), upper_ci = quantile(estimate, na.rm = T, 0.95)) %>%
  mutate(study_area = 'OR')

## save correct study areas to file
write.csv(save.params,row.names = F,"Data/Tree_Crown_Detection/observation_error_param_ests/point_estimates_for_supplement/size_measurement_error_par_ests_or.csv")

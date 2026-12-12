library(tidyverse)
library(cowplot)
library(rstan)
library(shinystan)

# * set working directory to folder w/ data

## NOTES: 
# script to organize and clean plot-level data, in order to model detection error related to image based crown detection methods for image-year 2019, compared against field collected crowns (2022). 

# this version of the detection error model is a slight adjustment on the original. Here we have only 5 size classes

# ------- LOAD OR DATA --------

## load info on missing plot-level data:
# only missing field plot data, no missing data for 2020 image year
missingdat.OR <- read.csv("Data/Tree_Crown_Detection/missing_data_plot_level.csv")

## load field collected data
# remove trees from plot 177 because this plot was only partially completed in the field
trees.field.OR <- read.csv("Data/Processed_Field_Data/OR_field_data/OR_tree_level_data_full_xy_w_ab.csv") %>%
  select(c(ID, axis.a,axis.b, species, plot_id)) %>% # remove columns we don't need
  filter(species != 'dead') %>% # filter out dead trees
  filter(plot_id != 177) %>% # remove partially completed plot 177
  mutate(plot_id = paste(plot_id, 'or', sep = "_")) # add a 'or' suffix to plot_id
  
## load image detected data

# swa
trees.swa.OR <- read.csv("Data/Tree_Crown_Detection/detected_trees_plot_level/swa/OR/ORplots2020_no_buffer.csv") %>% 
  select(c(radius, fid_tile, plot_id, area)) %>% # remove columns we don't need
  filter(plot_id != 177) %>%
  mutate(plot_id = paste(plot_id, 'or', sep = "_")) # add a 'or' suffix to plot_id
 
# local threshold
trees.lt.OR <- read.csv("Data/Tree_Crown_Detection/detected_trees_plot_level/local_thresh/OR/ORplots2020_lt_no_buffer.csv") %>% 
  select(c(area, fid_tile, plot_id)) %>% # remove columns we don't need
  filter(plot_id != 177) %>%
  mutate(plot_id = paste(plot_id, 'or', sep = "_")) # add a 'or' suffix to plot_id
  
# hand-delineated
trees.hand.OR <- read.csv("Data/Tree_Crown_Detection/detected_trees_plot_level/hand_delineated/OR/ORplots2020_hand_no_buffer.csv") %>%
  select(c(area, plot_id)) %>% # remove columns we don't need
  filter(plot_id != 177) %>%
  mutate(plot_id = paste(plot_id, 'or', sep = "_")) # add a 'or' suffix to plot_id

## load plot cover data (RAP)
cover.OR <- read.csv("Data/Tree_Crown_Detection/plot_level_covariates/or_plot_level_w_calculated_field_cover.csv") %>%
  filter(plot_id != 177) %>% # remove partially completed plot
  select(c(PERCENTAGE, plot_id)) %>%
  mutate(plot_id = paste(plot_id, 'or', sep = "_"))# add a 'or' suffix to plot_id

# -------- LOAD CANV DATA ----------

## load info on missing plot-level data:
# only missing field plot data, no missing data for 2019 image year
missingdat <- read.csv("Data/Tree_Crown_Detection/missing_data_plot_level.csv")

## load field collected data
# remove trees from plots 362 and 386 because these were only partially completed in the field
trees.field <- read.csv("Data/Processed_Field_Data/CANV_field_data/tree_level_data_full_xy_w_ab_w_ages_no_dead.csv") %>%
  # pull the plot from tree 'ID' column (retain ID as individual tree identifier)
  separate(ID, c("plot_id", "tree_num"), sep = "_", remove = FALSE) %>%
  # remove columns we don't need
  select(c(ID, axis.a,axis.b, ID, species, plot_id)) %>% 
  # remove partially completed plot 362 and 386
  filter(plot_id != 362&plot_id != 386) %>% 
  mutate(plot_id = as.integer(plot_id)) %>%
  mutate(plot_id = paste(plot_id, 'canv', sep = "_")) %>% # add site suffix to plot_id
  full_join(., trees.field.OR) # join w or data

## load image detected data

# swa
trees.swa <- read.csv("Data/Tree_Crown_Detection/detected_trees_plot_level/swa/CANV/CANVplots2019_no_buffer.csv") %>% 
  select(c(radius, fid_tile, plot_id, area)) %>% # remove columns we don't need
  filter(plot_id != 362&plot_id != 386) %>% # remove partially completed plot 362 and 386
  mutate(plot_id = paste(plot_id, 'canv', sep = "_")) %>% # add site suffix to plot_id
  full_join(., trees.swa.OR) # join w or data
  
  
# local threshold
trees.lt <- read.csv("Data/Tree_Crown_Detection/detected_trees_plot_level/local_thresh/CANV/CANVplots2019_no_buffer.csv") %>% 
  select(c(area, fid_tile, plot_id)) %>% # remove columns we don't need
  filter(plot_id != 362&plot_id != 386) %>% # remove partially completed plot 362 and 386
  mutate(plot_id = paste(plot_id, 'canv', sep = "_")) %>% # add site suffix to plot_id
  full_join(., trees.lt.OR) # join w or data

# hand-delineated
trees.hand <- read.csv("Data/Tree_Crown_Detection/detected_trees_plot_level/hand_delineated/CANV/CANVplots2019_no_buffer.csv") %>% 
  select(c(area, plot_id)) %>% # remove columns we don't need
  filter(plot_id != 362&plot_id != 386) %>% # remove partially completed plot 362 and 386
  mutate(plot_id = paste(plot_id, 'canv', sep = "_")) %>% # add site suffix to plot_id
  full_join(., trees.hand.OR) # join w or data

## load plot cover data (field)
cover <- read.csv("Data/Tree_Crown_Detection/plot_level_covariates/canv_plot_level_w_calculated_field_cover.csv") %>%
  filter(plot_id != 362&plot_id != 386) %>% # remove partially completed plot 362 and 386
  add_row(PERCENTAGE = 0, plot_id = 109) %>% # add plot_id==109, cover=0
  mutate(plot_id = paste(plot_id, 'canv', sep = "_")) %>% # add site suffix to plot_id
  full_join(., cover.OR) %>% # join w or data
  mutate(cover = scale(PERCENTAGE)) %>% # standardize cover
  select(c(cover, plot_id))

# ------ ADD COLUMNS ----------

# Calculate area of an ellipse for field trees
# Add area.sqrt for all 3 datasets

trees.field <- trees.field %>% 
  mutate(area = pi*axis.a*axis.b) %>%
  mutate(sqrt.area = sqrt(area))

trees.swa <- trees.swa %>% 
  mutate(sqrt.area = sqrt(area))

trees.lt <- trees.lt %>% 
  mutate(sqrt.area = sqrt(area))

trees.hand <- trees.hand %>% 
  mutate(sqrt.area = sqrt(area))


# -------- CREATE SIZE CLASS - SQRT CROWN AREA -------
## use size classes create by detection algorithm
# square root of area should be our size variable
# finally, re-assign any tree in a size class greater than 5, to size class 5

(class_breaks = seq(0,22,2))
(class_labels = as.character(seq(1,length(class_breaks)-1,1)))

# SWA trees
trees.swa$size_class =
  as.integer(cut(trees.swa$sqrt.area, breaks=class_breaks,labels=class_labels))

trees.swa[which(trees.swa[,'size_class'] > 5),'size_class']<-5

# Local Threshold trees
trees.lt$size_class =
  as.integer(cut(trees.lt$sqrt.area, breaks=class_breaks,labels=class_labels))

trees.lt[which(trees.lt[,'size_class'] > 5),'size_class']<-5

# field trees
trees.field$size_class =
  as.integer(cut(trees.field$sqrt.area, breaks=class_breaks,labels=class_labels))

trees.field[which(trees.field[,'size_class'] > 5),'size_class']<-5

# hand trees
trees.hand$size_class =
  as.integer(cut(trees.hand$sqrt.area, breaks=class_breaks,labels=class_labels))

trees.hand[which(trees.hand[,'size_class'] > 5),'size_class']<-5

# ------- CREATE SIZE CLASS COUNTS DATAFRAME ------

# SWA RS trees
plot.swa <- trees.swa %>% group_by(plot_id) %>% count(size_class, name = "swa_count")

# LT RS trees
plot.lt <- trees.lt %>% group_by(plot_id) %>% count(size_class, name = "lt_count")

# field trees
plot.field <- trees.field %>% group_by(plot_id) %>% count(size_class, name = "field_count")

# hand trees
plot.hand <- trees.hand %>% group_by(plot_id) %>% count(size_class, name = "hand_count")


# dataframe with all size classes for every plot_id

# first column is plot id repeated n times depending on n size classes
plot.class <- data.frame(plot_id = rep(unique(c(unique(plot.field$plot_id),unique(plot.swa$plot_id),unique(plot.lt$plot_id),unique(plot.hand$plot_id))), 
                                       rep = 5, each = 5))

# size class
plot.class$size_class = rep(1:5, length(unique(c(unique(plot.field$plot_id),unique(plot.swa$plot_id),unique(plot.lt$plot_id),unique(plot.hand$plot_id)))))

# join
plot.dat <- plot.class %>% 
  full_join(., plot.field, by = c("plot_id", "size_class")) %>% 
  full_join(., plot.swa, by = c("plot_id", "size_class")) %>%
  full_join(., plot.lt, by = c("plot_id", "size_class")) %>%
  full_join(., plot.hand, by = c("plot_id", "size_class")) %>%
  full_join(., cover, by = "plot_id") %>%
  mutate(size_class = as.factor(size_class))
  
# convert NAs into zeros
# no missing plot data for 2019 images. So, no crowns = a zero.
plot.dat[is.na(plot.dat)] <- 0

#
# ------ FIG. 1 = SIZE CLASS DISTRIBUTIONS -------

colstype1 <- c("field_count" = "purple", "swa_count" = "dodgerblue", "lt_count" = "#c93867", "hand_count" = "coral")

plot.dat %>%
  mutate(size_class = fct_relevel(size_class, as.character(seq(1:5)))) %>%
  pivot_longer(c(field_count, hand_count, swa_count, lt_count), names_to = 'obs_data', values_to = 'count') %>%
  group_by(obs_data, size_class) %>% summarize(count = sum(count)) %>%
  # add column for true vs. observed
  mutate("truth" = if_else(obs_data=='field_count','true','observed')) %>%
  ggplot(aes(x = size_class, y = count)) + 
  geom_line(aes(group = obs_data, col = obs_data, linetype = truth), lwd = 1.25, alpha = 0.9, lineend = 'round') +
  geom_point(aes(group = obs_data, col = obs_data), shape = 19, size = 2, stroke = 1, alpha = 0.7) +
  scale_fill_manual(values = colstype1, name = "", labels = c('True', 'Manual', 'Auto: local thresh.', 'Auto: SWA')) +
  scale_color_manual(values = colstype1, name = "", labels = c('True', 'Manual', 'Auto: local thresh.', 'Auto: SWA')) +
  scale_linetype_manual(values = c(1,2), name = "", guide = "none") +
  xlab("Crown size class") +
  ylab("Total count") +
  # ylim(0,750) +
  theme_classic() +
  theme(text = element_text(size = 25),
        legend.justification = c("right", "top"),
        legend.position = c(1, 1),
        legend.key.size = unit(0.8, 'cm'),
        legend.text=element_text(size=20))

# -------- TEST STAN MODEL ------------
# y1 = swa observed
# y2 = lt observed
# y3 = hand observed
# x = field/truth
# c = plot-level covariate (tree cover)

# rearrange data into matrices
y1 <- plot.dat %>% 
  dplyr::select(c(swa_count, size_class, plot_id)) %>% 
  pivot_wider(names_from = plot_id, values_from = swa_count, names_prefix = "p_") %>%
  dplyr::select(-size_class) %>% 
  as.matrix()

y2 <- plot.dat %>%
  dplyr::select(c(lt_count, size_class, plot_id)) %>%
  pivot_wider(names_from = plot_id, values_from = lt_count, names_prefix = "p_") %>%
  dplyr::select(-size_class) %>%
  as.matrix()

y3 <- plot.dat %>%
  dplyr::select(c(hand_count, size_class, plot_id)) %>%
  pivot_wider(names_from = plot_id, values_from = hand_count, names_prefix = "p_") %>%
  dplyr::select(-size_class) %>%
  as.matrix()

x <- plot.dat %>% 
  dplyr::select(c(field_count, size_class, plot_id)) %>% 
  pivot_wider(names_from = plot_id, values_from = field_count, names_prefix = "p_") %>%
  dplyr::select(-size_class) %>% 
  as.matrix()

c <- plot.dat %>%
  select(c(plot_id, cover, size_class)) %>%
  pivot_wider(names_from = plot_id, values_from = cover, names_prefix = "p_") %>%
  dplyr::select(-size_class) %>% 
  as.matrix()

c <- c[1,] # cover as a vector

# site index
site <- data.frame(plot_id = colnames(y1)) %>% mutate(site=if_else(str_detect(plot_id,'canv'),1,2),p=row_number()) %>%
  select(-plot_id) %>%
  as.matrix()

## specify model data

# dimensions
p = dim(y1)[2]
s = dim(y1)[1]

# specify data
modeldata <- list(p = p, s = s, y1 = y1, y2 = y2, y3 = y3, x = x, c = c, site=site)

## fit model
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
options(mc.cores = parallel::detectCores())
fit <- stan(file='field_based_detection_error_mod.stan', data=modeldata, chains=3, iter=6000, warmup=4000, refresh=10)

fit # inspect output
launch_shinystan(fit)

# -------- Save posterior estimates all in one dataframe ------
alpha1<-extract(fit, 'alpha1')
alpha2<-extract(fit, 'alpha2')
alpha3<-extract(fit, 'alpha3')

gamma1 <- extract(fit, 'gamma1')
gamma2 <- extract(fit, 'gamma2')
gamma3 <- extract(fit, 'gamma3')

epsilon1 <- extract(fit, 'epsilon1')
epsilon2 <- extract(fit, 'epsilon2')
epsilon3 <- extract(fit, 'epsilon3')

## put parameter estimates in a dataframe

# swa
alpha1.dat <-  as.data.frame(alpha1[[1]]) %>% 
  mutate(iter = seq(1,dim(alpha1[[1]])[1], by = 1)) %>% # add a column for iteration
  pivot_longer(starts_with("V"), values_to = "alpha.est", names_to = "size_class")  %>%
  mutate('obs_data' = 'swa') %>%
  mutate(size_class = str_remove_all(size_class, "V")) %>%
  mutate('alpha_names' = case_when(size_class == "1" ~ "alpha1[1]",
                                    size_class == "2" ~ "alpha1[2]",
                                    size_class == "3" ~ "alpha1[3]",
                                    size_class == "4" ~ "alpha1[4]",
                                    size_class == "5" ~ "alpha1[5]"))

# gamma1.dat <- as.data.frame(gamma1) %>% 
#   rename(gamma = gamma1) %>%
#   mutate(iter = seq(1,dim(alpha1[[1]])[1], by = 1)) # add a column for iteration
gamma1.dat <- as.data.frame(gamma1[[1]]) %>% 
  mutate(iter = seq(1,dim(alpha1[[1]])[1], by = 1)) %>% # add a column for iteration
  pivot_longer(starts_with("V"), values_to = "gamma.est", names_to = "size_class")  %>%
  mutate('obs_data' = 'swa') %>%
  mutate(size_class = str_remove_all(size_class, "V")) %>%
  mutate('gamma_names' = case_when(size_class == "1" ~ "gamma1[1]",
                                   size_class == "2" ~ "gamma1[2]",
                                   size_class == "3" ~ "gamma1[3]",
                                   size_class == "4" ~ "gamma1[4]",
                                   size_class == "5" ~ "gamma1[5]"))

eps1.dat <- as.data.frame(epsilon1[[1]]) %>% # makes more sense to keep epsilon outside of the 
  mutate(iter = seq(1,dim(alpha1[[1]])[1], by = 1)) %>% # add a column for iteration
  mutate(eps1 = V1, eps2 = V2, 'obs_data' = 'swa', .keep = "unused")

swa.params <- alpha1.dat %>% 
  left_join(., gamma1.dat) %>%
  left_join(., eps1.dat)

# lt
alpha2.dat <-  as.data.frame(alpha2[[1]]) %>% 
  mutate(iter = seq(1,dim(alpha2[[1]])[1], by = 1)) %>% # add a column for iteration
  pivot_longer(starts_with("V"), values_to = "alpha.est", names_to = "size_class")  %>%
  mutate('obs_data' = 'local_thresh') %>%
  mutate(size_class = str_remove_all(size_class, "V")) %>%
  mutate('alpha_names' = case_when(size_class == "1" ~ "alpha2[1]",
                                   size_class == "2" ~ "alpha2[2]",
                                   size_class == "3" ~ "alpha2[3]",
                                   size_class == "4" ~ "alpha2[4]",
                                   size_class == "5" ~ "alpha2[5]"))

gamma2.dat <- as.data.frame(gamma2[[1]]) %>% 
  mutate(iter = seq(1,dim(alpha1[[1]])[1], by = 1)) %>% # add a column for iteration
  pivot_longer(starts_with("V"), values_to = "gamma.est", names_to = "size_class")  %>%
  mutate('obs_data' = 'local_thresh') %>%
  mutate(size_class = str_remove_all(size_class, "V")) %>%
  mutate('gamma_names' = case_when(size_class == "1" ~ "gamma2[1]",
                                   size_class == "2" ~ "gamma2[2]",
                                   size_class == "3" ~ "gamma2[3]",
                                   size_class == "4" ~ "gamma2[4]",
                                   size_class == "5" ~ "gamma2[5]"))

eps2.dat <- as.data.frame(epsilon2[[1]]) %>% # makes more sense to keep epsilon outside of the 
  mutate(iter = seq(1,dim(alpha1[[1]])[1], by = 1)) %>% # add a column for iteration
  mutate(eps1 = V1, eps2 = V2, 'obs_data' = 'local_thresh', .keep = "unused")

lt.params <- alpha2.dat %>% 
  left_join(., gamma2.dat) %>%
  left_join(., eps2.dat)

# hand
alpha3.dat <-  as.data.frame(alpha3[[1]]) %>% 
  mutate(iter = seq(1,dim(alpha3[[1]])[1], by = 1)) %>% # add a column for iteration
  pivot_longer(starts_with("V"), values_to = "alpha.est", names_to = "size_class") %>%
  mutate('obs_data' = 'hand') %>%
  mutate(size_class = str_remove_all(size_class, "V")) %>%
  mutate('alpha_names' = case_when(size_class == "1" ~ "alpha3[1]",
                                   size_class == "2" ~ "alpha3[2]",
                                   size_class == "3" ~ "alpha3[3]",
                                   size_class == "4" ~ "alpha3[4]",
                                   size_class == "5" ~ "alpha3[5]"))

gamma3.dat <- as.data.frame(gamma3[[1]]) %>% 
  mutate(iter = seq(1,dim(alpha1[[1]])[1], by = 1)) %>% # add a column for iteration
  pivot_longer(starts_with("V"), values_to = "gamma.est", names_to = "size_class")  %>%
  mutate('obs_data' = 'hand') %>%
  mutate(size_class = str_remove_all(size_class, "V")) %>%
  mutate('gamma_names' = case_when(size_class == "1" ~ "gamma3[1]",
                                   size_class == "2" ~ "gamma3[2]",
                                   size_class == "3" ~ "gamma3[3]",
                                   size_class == "4" ~ "gamma3[4]",
                                   size_class == "5" ~ "gamma3[5]"))

eps3.dat <- as.data.frame(epsilon3[[1]]) %>% # makes more sense to keep epsilon outside of the 
  mutate(iter = seq(1,dim(alpha1[[1]])[1], by = 1)) %>% # add a column for iteration
  mutate(eps1 = V1, eps2 = V2, 'obs_data' = 'hand', .keep = "unused")

hand.params <- alpha3.dat %>% 
  left_join(., gamma3.dat) %>%
  left_join(., eps3.dat)

# merge the three datasets
params.dat.canv <- swa.params %>%
  full_join(lt.params) %>%
  full_join(., hand.params) %>%
  mutate(low = exp(alpha.est + gamma.est*quantile(c, .1)+eps1)) %>% # eps1 vs. eps2 is canv vs or
  mutate(med = exp(alpha.est+eps1)) %>%
  mutate(high = exp(alpha.est + gamma.est*quantile(c, .9)+eps1)) # eps1 vs. eps2 is canv vs or

params.dat.or <- swa.params %>%
  full_join(lt.params) %>%
  full_join(., hand.params) %>%
  mutate(low = exp(alpha.est + gamma.est*quantile(c, .1)+eps2)) %>% # eps1 vs. eps2 is canv vs or
  mutate(med = exp(alpha.est+eps2)) %>%
  mutate(high = exp(alpha.est + gamma.est*quantile(c, .9)+eps2)) # eps1 vs. eps2 is canv vs or

#
# --------- filter estimates to the 90% CI (of full error term) ----------

# assign which study area here
params.dat <- params.dat.canv

# do this for each size class dataset and tree cover level separately

# low cover
alpha.names <- unique(params.dat$alpha_names)

low.ci <- params.dat %>% filter(alpha_names==alpha.names[1]) %>% pull(low) %>% quantile(., 0.05)
up.ci <- params.dat %>% filter(alpha_names==alpha.names[1]) %>% pull(low) %>% quantile(., 0.95)

lowcover.90.ci <- params.dat[which(params.dat[,"alpha_names"]==alpha.names[1]
                                   & params.dat[,"low"] < up.ci & 
                                     params.dat[,"low"] > low.ci),]

# loop over the other alphas 

for(i in 2:length(alpha.names)) {
  
  low.ci <- params.dat %>% filter(alpha_names==alpha.names[i]) %>% pull(low) %>% quantile(., 0.05)
  up.ci <- params.dat %>% filter(alpha_names==alpha.names[i]) %>% pull(low) %>% quantile(., 0.95)
  
  
  lowcover.90.ci <- rbind(lowcover.90.ci, params.dat[which(params.dat[,"alpha_names"]==alpha.names[i]
                                                           & params.dat[,"low"] < up.ci & 
                                                             params.dat[,"low"] > low.ci),])
  
}

lowcover.90.ci <- lowcover.90.ci %>% select(-c(med, high))

# medium cover
alpha.names <- unique(params.dat$alpha_names)

low.ci <- params.dat %>% filter(alpha_names==alpha.names[1]) %>% pull(med) %>% quantile(., 0.05)
up.ci <- params.dat %>% filter(alpha_names==alpha.names[1]) %>% pull(med) %>% quantile(., 0.95)

medcover.90.ci <- params.dat[which(params.dat[,"alpha_names"]==alpha.names[1]
                                   & params.dat[,"med"] < up.ci & 
                                     params.dat[,"med"] > low.ci),]

# loop over the other alphas 

for(i in 2:length(alpha.names)) {
  
  low.ci <- params.dat %>% filter(alpha_names==alpha.names[i]) %>% pull(med) %>% quantile(., 0.05)
  up.ci <- params.dat %>% filter(alpha_names==alpha.names[i]) %>% pull(med) %>% quantile(., 0.95)
  
  
  medcover.90.ci <- rbind(medcover.90.ci, params.dat[which(params.dat[,"alpha_names"]==alpha.names[i]
                                                           & params.dat[,"med"] < up.ci & 
                                                             params.dat[,"med"] > low.ci),])
  
}

medcover.90.ci <- medcover.90.ci %>% select(-c(low, high))

# high cover
alpha.names <- unique(params.dat$alpha_names)

low.ci <- params.dat %>% filter(alpha_names==alpha.names[1]) %>% pull(high) %>% quantile(., 0.05)
up.ci <- params.dat %>% filter(alpha_names==alpha.names[1]) %>% pull(high) %>% quantile(., 0.95)

highcover.90.ci <- params.dat[which(params.dat[,"alpha_names"]==alpha.names[1]
                                    & params.dat[,"high"] < up.ci & 
                                      params.dat[,"high"] > low.ci),]

# loop over the other alphas 

for(i in 2:length(alpha.names)) {
  
  low.ci <- params.dat %>% filter(alpha_names==alpha.names[i]) %>% pull(high) %>% quantile(., 0.05)
  up.ci <- params.dat %>% filter(alpha_names==alpha.names[i]) %>% pull(high) %>% quantile(., 0.95)
  
  
  highcover.90.ci <- rbind(highcover.90.ci, params.dat[which(params.dat[,"alpha_names"]==alpha.names[i]
                                                             & params.dat[,"high"] < up.ci & 
                                                               params.dat[,"high"] > low.ci),])
  
}

highcover.90.ci <- highcover.90.ci %>% select(-c(low, med))

## ------ FIG. 2; Plot 90% credible intervals ----------------

## plot 90% posterior credible intervals
colstype2 <- c("swa" = "dodgerblue", "local_thresh" = "#c93867", "hand" = "coral")

plot_grid(
# low cover 
  lowcover.90.ci %>%  # 90% credible interval
  # filter(alpha_names != "alpha3[5]") %>% # remove the size classes 5 for hand delineated
  ggplot(aes(x = low)) + 
  geom_density(alpha = 0.6, aes(fill = obs_data, col = obs_data)) + 
  geom_vline(xintercept = 1, lty = 2, lwd = .8) + 
  facet_wrap(vars(size_class), scales = "free_y", nrow = 15, labeller = as_labeller(
    c("1" = "0-2", "2" = "2-4", "3" = "4-6", "4" = "6-8", "5" = "8+")), strip.position = "left") +
  scale_fill_manual(labels = c("Manual", "Auto: local threshold", "Auto: SWA"), name = '', values = colstype2) +
  scale_color_manual(labels = c("Manual", "Auto: local threshold", "Auto: SWA"), name = '', values = colstype2) +
  scale_x_log10(limits = c(0.01,30), labels = scales::number_format(accuracy = 0.01)) +
  labs(y = expression(paste("Size range  ", (sqrt("crown area")))), x = "") + 
  theme(legend.position="none",
        text = element_text(size = 13),
        axis.text.y=element_blank(),
        axis.ticks.y=element_blank(),
        strip.background = element_blank(), strip.placement = "outside",
        panel.background = element_rect(linetype = "solid",fill = NA),
        panel.border = element_rect(linetype = "solid", fill = NA),
        panel.grid.major = element_line(colour = NA)),

# med cover 
  medcover.90.ci %>%  # 90% credible interval
    # filter(alpha_names != "alpha3[5]") %>% # remove the size classes 5 for hand delineated
    ggplot(aes(x = med)) + 
    geom_density(alpha = 0.6, aes(fill = obs_data, col = obs_data)) + 
    geom_vline(xintercept = 1, lty = 2, lwd = .8) + 
    facet_wrap(vars(size_class), scales = "free_y", nrow = 15, strip.position = "left") +
    scale_fill_manual(labels = c("Manual", "Auto: local threshold", "Auto: SWA"), name = '', values = colstype2) +
    scale_color_manual(labels = c("Manual", "Auto: local threshold", "Auto: SWA"), name = '', values = colstype2) +
    scale_x_log10(limits = c(0.01,30), labels = scales::number_format(accuracy = 0.01)) +
    #labs(x = expression(paste("estimated error parameter ", (lambda))), y = "") +
    labs(x = "", y = "") +
    theme(legend.position="none",
          text = element_text(size = 13),
          strip.text = element_blank(),
          axis.text.y=element_blank(),
          axis.ticks.y=element_blank(),
          panel.background = element_rect(linetype = "solid",fill = NA),
          panel.border = element_rect(linetype = "solid", fill = NA),
          panel.grid.major = element_line(colour = NA)),

# high cover 
  highcover.90.ci %>%  # 90% credible interval
    # filter(alpha_names != "alpha3[5]") %>% # remove the size classes 5 for hand delineated
    ggplot(aes(x = high)) + 
    geom_density(alpha = 0.6, aes(fill = obs_data, col = obs_data)) + 
    geom_vline(xintercept = 1, lty = 2, lwd = .8) + 
    facet_wrap(vars(size_class), scales = "free_y", nrow = 15, strip.position = "left") +
    scale_fill_manual(labels = c("Manual", "Auto: local threshold", "Auto: SWA"), name = '', values = colstype2) +
    scale_color_manual(labels = c("Manual", "Auto: local threshold", "Auto: SWA"), name = '', values = colstype2) +
    scale_x_log10(limits = c(0.01,30), labels = scales::number_format(accuracy = 0.01)) +
    labs(x = "", y = "") + 
    theme(text = element_text(size = 13),
          strip.text = element_blank(),
          axis.text.y=element_blank(),
          axis.ticks.y=element_blank(),
          panel.background = element_rect(linetype = "solid",fill = NA),
          panel.border = element_rect(linetype = "solid", fill = NA),
          panel.grid.major = element_line(colour = NA)),

  rel_widths = c(1.15,1,1.8), 
  ncol = 3
)

# ------------------- FIGURE (supplement) --------------------

tp <- c('p_64_canv','p_100_canv','p_387_canv')# 'p_64_canv' = under still; 'p_100_canv = improvement';'p_387_canv' = way over

testplots <- data.frame('true_count' = x[,tp[1]], 'swa' = y1[,tp[1]], 'local_thresh' = y2[,tp[1]], 'hand'  = y3[,tp[1]], 'size_class' = as.character(c(1:5)), 'plotcover'= c[which(names(c)==tp[1])],'plotname'=tp[1])

for(i in 2:length(tp)) {
  
  testplot <- data.frame('true_count' = x[,tp[i]], 'swa' = y1[,tp[i]], 'local_thresh' = y2[,tp[i]], 'hand'  = y3[,tp[i]], 'size_class' = as.character(c(1:5)), 'plotcover'= c[which(names(c)==tp[i])],'plotname'=tp[i]) 
  
  testplots <- rbind(testplots,testplot)
  
}

samplefigdat <- testplots %>%
  pivot_longer(c(swa,local_thresh,hand), names_to = 'obs_data', values_to = 'obs_count') %>%
  right_join(., params.dat, by = c('obs_data','size_class')) %>%
  mutate(cover = 0) %>%
  mutate(mean_est = (obs_count+0.01)*(exp(alpha.est+gamma.est*plotcover+eps1))^-1) %>%
  rowwise() %>%
  mutate(err_est = rpois(1,(obs_count+0.01)*(exp(alpha.est+gamma.est*plotcover+eps1))^-1))

colstype <- c("true" = "purple", "observed swa" = "dodgerblue", "observed lt" = "#c93867", "hand" = "coral")

fieldhist <- trees.field %>% 
  filter(plot_id=='64_canv'|plot_id=='100_canv'|plot_id=='387_canv') %>%
  mutate(size_class = as.numeric(size_class)) %>%
  ggplot(aes(x = size_class)) +
  facet_wrap(vars(plot_id)) +
  geom_histogram(aes(fill = "true"), col = "white", binwidth = 1, alpha = 0.7) + 
  scale_fill_manual(name = '', values = colstype) +
  ylim(0,40) +
  xlab('Size class') +
  theme_classic() +
  theme(legend.position="none")

fullerr <- samplefigdat %>% 
  ggplot(aes(x = err_est-true_count)) + 
  geom_histogram(alpha = 0.5, aes(fill = obs_data), , col = 'white', binwidth = 2, position='identity') +
  # geom_density(alpha = 0.6, aes(fill = obs_data, col = obs_data)) +
  geom_vline(aes(xintercept=obs_count-true_count, col = obs_data), lwd = 1, alpha = 0.8) +
  geom_vline(xintercept = 0, lwd = .8, lty =2, col = 'black') +
  facet_wrap(vars(size_class,plotname), scales = "free_y", nrow = 5, 
              labeller = labeller(size_class = ~ c(rep("0-2",3), rep("2-4",3), rep("4-6",3), rep("6-8",3), rep("8+",3)),
              plotname = ~ '',
              .multi_line = FALSE), strip.position = "left") +
  xlim(c(-38,80)) +
  scale_fill_manual(labels = c("Manual post. est.", "Auto: LT post. est.", "Auto: SWA post. est."), name = '', values = colstype2) +
  scale_color_manual(labels = c("Manual  raw", "Auto: LT  raw", "Auto: SWA  raw"), name = '', values = colstype2) +
  labs(y = expression(paste("Size range  ", (sqrt("crown area")))), x = "bias (crown counts)") + 
  theme(text = element_text(size = 13),
        axis.text.y=element_blank(),
        axis.ticks.y=element_blank(),
        strip.background = element_blank(), strip.placement = "outside",
        panel.background = element_rect(linetype = "solid",fill = NA),
        panel.border = element_rect(linetype = "solid", fill = NA),
        panel.grid.major = element_line(colour = NA))

leg <- get_legend(fullerr)

plot_grid(plot_grid(fieldhist,fullerr+theme(legend.position = "none"),rel_heights = c(1,3), nrow = 2),leg, rel_widths = c(5,1))

# print model bias'
samplefigdat %>% group_by(obs_data,size_class,plotname) %>% summarize('low_ci' = quantile(err_est-true_count,.025),'mean'= mean(err_est-true_count), 'high_ci' = quantile(err_est-true_count,.975)) %>% filter(size_class==1)

#
# ---------- POSTERIOR PREDICTIVE CHECK ------------

## deviance
dev_ppc <- function(x,y,gamma,alpha,epsilon,niter) {
  
  # x=x # debugging
  # y=y3
  # gamma=gamma3
  # alpha=alpha3
  # niter=length(unique((params.dat$iter)))
  
  # s = # of size classes
  yhat <- array(NA,c(dim(x)[2],s,niter))
  prob <- array(NA,c(dim(x)[2],s,niter))
  
  for (k in 1:niter) {
    
    for(i in 1:s) {
      
      yhat[,i,k] <- rpois(dim(x)[2], ((x[i,]+0.01)*exp(alpha[[1]][k,i] + gamma[[1]][k,i]*c+epsilon[[1]][k,site[,1]]))) 
      
      prob[,i,k] <- (x[i,]+0.01)*exp(alpha[[1]][k,i] + gamma[[1]][k,i]*c+epsilon[[1]][k,site[,1]])
      
    }
    
  }
  
  # Calculate bayesian p value using deviance
  devsim <- matrix(NA,s,niter)
  devobs <- matrix(NA,s,niter)
  
  pvals <- data.frame('size_class'=c(1:5),'pval'=NA)
  
  for(i in 1:s) {
    
    for(k in 1:niter) {
      
      devobs[i,k] <- -2*sum(dpois(y[i,], prob[,i,k], log = T), na.rm = T)
      devsim[i,k] <- -2*sum(dpois(yhat[,i,k], prob[,i,k], log = T), na.rm = T)
      
    }
    
    pval = 0
    
    for(k in 1:niter) {
      
      if(devsim[i,k]>devobs[i,k]) {pval=pval+1}
      
    }
    # between 0.1 and 0.9 indicates our model does a good job of capturing the distribution of the observed data in our model
    hist(devobs[i,], col=rgb(0,0,1,1/4), xlim=c(0,max(devobs[i,])), main = print(i))  
    hist(devsim[i,], col=rgb(1,0,0,1/4), add=T)  
    
    pvals[i,2] <- pval/niter
  }

  return(pvals)
}

# swa
dev_ppc(x=x,y=y1,gamma=gamma1,alpha=alpha1,epsilon=epsilon1,niter=length(unique((params.dat$iter))))
# lt
dev_ppc(x=x,y=y2,gamma=gamma2,alpha=alpha2,epsilon=epsilon2,niter=length(unique((params.dat$iter))))
# hand
dev_ppc(x=x,y=y3,gamma=gamma3,alpha=alpha3,epsilon=epsilon3,niter=length(unique((params.dat$iter))))

## --- mean
# low growth
mean_ppc <- function(x,y,gamma,alpha,epsilon,niter) {
  
  x=x # debugging
  y=y1
  gamma=gamma1
  alpha=alpha1
  niter=length(unique((params.dat$iter)))
  
  yhat <- array(NA,c(dim(x)[2],s,niter))

  for (k in 1:niter) {
    
    for(i in 1:s) {
      
      yhat[,i,k] <- rpois(dim(x)[2], ((x[i,]+0.01)*exp(alpha[[1]][k,i] + gamma[[1]][k,i]*c+epsilon[[1]][k,site[,1]]))) 
      
    }
    
  }
    
    musim <- apply(yhat, MARGIN = c(2,3), FUN = mean)
    
    muobs <- rowMeans(y)
    
  # bayes p val for each size class
  for(i in 1:s) {
    print(i)
    
    pval = 0
    
    for(k in 1:niter) {
      
      if(musim[i,k]>muobs[i]) {pval=pval+1}
    }
    
    print(pval/niter)
   
    hist(musim[i,], col=rgb(1,0,0,1/4), main=print(i))
    abline(v = quantile(musim[i,], probs = c(0.05, 0.95)),
           col = "red", lwd = 2)
    abline(v = muobs[i], col='blue', lwd = 2)  # blue
    
  }
  
}

# swa
mean_ppc(x=x,y=y1,gamma=gamma1,alpha=alpha1,epsilon=epsilon1,niter=length(unique((params.dat$iter))))
# lt
mean_ppc(x=x,y=y2,gamma=gamma2,alpha=alpha2,epsilon=epsilon2,niter=length(unique((params.dat$iter))))
# hand
mean_ppc(x=x,y=y3,gamma=gamma3,alpha=alpha3,epsilon=epsilon3,niter=length(unique((params.dat$iter))))

# ---------- Save posterior *point* estimates to file ------------

# canv
save.params.canv <- params.dat.canv %>% 
  pivot_longer(cols = c(low,med,high), values_to = 'lambda_calc', names_to = 'tree_density') %>%
  group_by(size_class,obs_data,tree_density) %>%
  summarise(lambda_calc_mean = mean(lambda_calc, na.rm = T),
            lambda_calc_sd = sd(lambda_calc, na.rm = T),
            lambda_calc_lower_ci = quantile(lambda_calc, na.rm = T, 0.05),
            lambda_calc_upper_ci = quantile(lambda_calc, na.rm = T, 0.95)) %>%
  mutate(study_area = 'CANV')

# or
save.params.or <- params.dat.or %>% 
  pivot_longer(cols = c(low,med,high), values_to = 'lambda_calc', names_to = 'tree_density') %>%
  group_by(size_class,obs_data,tree_density) %>%
  summarise(lambda_calc_mean = mean(lambda_calc, na.rm = T),
            lambda_calc_sd = sd(lambda_calc, na.rm = T),
            lambda_calc_lower_ci = quantile(lambda_calc, na.rm = T, 0.05),
            lambda_calc_upper_ci = quantile(lambda_calc, na.rm = T, 0.95)) %>%
  mutate(study_area = 'OR')

# combine
save.params <- save.params.canv %>% 
  full_join(., save.params.or) %>%
  mutate(obs_model = 'field_based')

## save correct study areas to file
write.csv(save.params,row.names = F,"class_based_obs_mod_par_ests_fieldbased_lambda_BthSites.csv")

#
# -------- Save posterior distribution ----------
swa.params %>% mutate(site = 'both') %>% write.csv(.,row.names = F,"class_based_field_bothsites_inv_pois_postdist_swa.csv")

lt.params %>% mutate(site = 'both') %>% write.csv(.,row.names = F,"class_based_field_bothsites_inv_pois_postdist_lt.csv")

hand.params %>% mutate(site = 'both') %>% write.csv(.,row.names = F,"class_based_field_bothsites_inv_pois_postdist_manual.csv")

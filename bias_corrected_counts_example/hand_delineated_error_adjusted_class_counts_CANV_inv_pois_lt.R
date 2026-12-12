# test out loading chapter 2 detection error correction terms and see how it adjusts counts per size class

# load packages
library(tidyverse)
library(cowplot)

# set working directory to PJ_Photo
# * set working directory to data folder

## load landscape size structure data

# landscape 1
sizedat1 <- read.csv("Landscape_size_structure/summarized_size_structure/CANV_lt/size_structure_landscape1.csv") %>%
  select(-X)

# # landscape 2
# sizedat2 <- read.csv("Landscape_size_structure/summarized_size_structure/CANV_lt/size_structure_landscape2.csv") %>%
#   select(-X)

## load error posterior distributions 
param.dists <- read.csv("Tree_Crown_Detection/observation_error_param_ests/class_based_allyrs_canv_inv_post_dist_v3_lt.csv") %>%
  select(c(iter, size_class, year, alpha.est))

## load field param.dists
param.field <- read.csv("Tree_Crown_Detection/observation_error_param_ests/class_based_field_bothsites_inv_pois_postdist_manual.csv") %>%
  select(c(iter, size_class, alpha.est,eps1)) %>%
  rename(alpha.field = alpha.est)

# thin iterations
thin.iter <- sample(1:max(param.dists$iter), 350) # randomly sample iterations

dist.thin <- param.dists %>% filter(iter%in%thin.iter) %>%
  rowwise() %>%
  mutate(index=which(thin.iter==iter)) %>%
  select(!iter)


## field
thin.iter.f <- sample(1:max(param.field$iter), 350) # randomly sample iterations

dist.thin.f <- param.field %>% filter(iter%in%thin.iter.f) %>%
  rowwise() %>%
  mutate(index=which(thin.iter.f==iter)) %>%
  select(!iter)

# ----- calculate corrected counts per size class ---

# landscape 1
comb.dat1 <- sizedat1 %>%
  left_join(., dist.thin, by = c('year', 'size_class')) %>%
  left_join(., dist.thin.f, by = c('size_class', 'index')) %>%
  mutate(cor_mean = (count+0.01)*(alpha.est^-1)*(exp(alpha.field+eps1)^-1)) %>%
  rowwise() %>%
  mutate(cor_count = rpois(1,cor_mean))


# landscape 2
# comb.dat2 <- sizedat2 %>%
#   left_join(., dist.thin, by = c('year', 'size_class')) %>%
#   mutate(cor_mean = (count+0.01)*alpha.est^-1) %>%
#   rowwise() %>%
#   mutate(cor_count = rnbinom(1, mu=cor_mean,size=phi.est))

cols = c('#91c4f2', '#8ca0d7', '#9d79bc', '#a14da0', '#7e1f86')

# ---- corrected vs uncorrected counts one or two plots -----
# landsacpe 1

comb.dat1 %>%
  filter(x_rel==10&y_rel==11) %>% # filter to specific grid cell, 3,6 is a good pop, higher density. 4,7 is a low density pop
  group_by(size_class,year) %>% 
  summarize(count = mean(count), mean_cor_count = mean(cor_count), low = quantile(cor_count, .05), up = quantile(cor_count, .95)) %>%
  mutate(size_class = as.integer(size_class)) %>%
  filter(size_class<3) %>%
  mutate(size_class = as.factor(size_class)) %>%
  ggplot(aes(x=year,y=count)) +
  geom_ribbon(aes(ymin = low, ymax = up, fill = size_class), alpha=0.2) +
  geom_point(aes(col = size_class), size = 2) +
  geom_line(aes(col = size_class), lty = 2, lwd = .8) +
  geom_line(aes(x = year, y = mean_cor_count, col = size_class), lwd = 1) +
  scale_color_manual(name = 'Size class', values=cols) +
  scale_fill_manual(name = 'Size class', values=cols) +
  labs(x = 'Year', y = 'Count (tree crowns)') +
  ylim(0,250) +
  theme_bw() +
  theme(text = element_text(size = 13))

dev.off()

# # landscape 2
# comb.dat2 %>%
#   filter(x_rel==10&y_rel==5) %>% # filter to specific grid cell
#   group_by(size_class,year) %>% 
#   summarize(count = mean(count), mean_cor_count = mean(cor_count), low = quantile(cor_count, .05), up = quantile(cor_count, .95)) %>%
#   mutate(size_class = as.integer(size_class)) %>%
#   filter(size_class<3) %>%
#   mutate(size_class = as.factor(size_class)) %>%
#   ggplot(aes(x=year,y=count)) +
#   geom_point(aes(col = size_class), size = 2) +
#   geom_line(aes(col = size_class), lty = 2, lwd = .8) +
#   geom_line(aes(x = year, y = mean_cor_count, col = size_class), lwd = 1) +
#   geom_ribbon(aes(ymin = low, ymax = up, fill = size_class), alpha=0.4) + 
#   scale_color_manual(values=cols) +
#   scale_fill_manual(values=cols) +
#   theme_bw()


## Header ##
## 
## Script Name: Plot IGR mboth
##
## Purpose: Plot the invasion growth rates and intrinsic growth rates of both 
## species, comparing the live vs. sterilised soil and different water
## treatments. Also plot posterior distributions of all intra and interspecific
## interactions.
##
## This script creates data figure 1 of the paper 
## 
## Author: Carmen Watkins

# Set up ####
library(tidyverse)
library(ggpubr)
library(cowplot)
library(patchwork)

theme_set(theme_classic())

## posteriors
acam = read.csv("../outputs/posteriors/acam_stat_posts_B_20260108.csv")
brho = read.csv("../outputs/posteriors/brho_stat_posts_B_20260107.csv")

## invasion growth rates
igr_microbe = read.csv("../outputs/analysis_outputs/igr_mboth_20260109.csv") 

## prep igr df
gr_df = igr_microbe %>%
  ## put lambda on log scale to match that of IGR
  mutate(log_lambda = log(lambda)) %>%
  select(focal, water, microbe, igr, log_lambda) %>%
  pivot_longer(cols = c("igr", "log_lambda"), names_to = "type", 
               values_to = "growth_rate") %>%
  mutate(type = ifelse(type == "igr", "Invasion", "Intrinsic"),
         soil = ifelse(microbe == 0, "Sterilized", "Live"),
         water.text = ifelse(water == 1, "High", 
                             ifelse(water == 0.75, "Intermediate", "Low")),
         water.text = fct_relevel(water.text, "Low", "Intermediate", "High"))

# Data Fig 1 ####
## Growth rates ####
### acam ####
mAGR = gr_df %>%
  filter(focal == "ACAM") %>%
  group_by(water.text, soil, type) %>%
  summarise(mean_gr = mean(growth_rate)) %>%
  mutate(type2 = ifelse(type == "Intrinsic", "Intrinsic (λ)", "Invasion (r)"))

aigr = gr_df %>%
  filter(focal == "ACAM") %>%
  mutate(type2 = ifelse(type == "Intrinsic", "Intrinsic (λ)", "Invasion (r)")) %>%
  mutate(int = interaction(soil, type2)) %>%
  ggplot(aes(x=water.text, y=growth_rate, group = interaction(soil, type2), 
             shape = type2, linetype = type2, color = soil)) +
  geom_point(alpha = 0.15) +
  geom_line(data = mAGR, aes(x=water.text, y=mean_gr)) +
  scale_color_manual(values = c("#020202", "#969696")) +
  scale_fill_manual(values = c("#020202", "#dbdbdb")) +
  stat_summary(
    fun = "mean",        
    geom = "point",
    col = "black",
    size = 4,
    aes(fill = soil, shape = type2)) +
  scale_shape_manual(values = c(21, 22)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  
  labs(fill = "Soil", color = "Soil", shape = "Growth Rate", 
       linetype = "Growth Rate") +
  ylab(expression("Growth rate " * ln(N[t+1]/N[t]))) +
  xlab(NULL) +
  guides(fill = guide_legend("Soil", override.aes = list(shape = 21))) +
  guides(shape = guide_legend("Growth Rate", override.aes = list(size = 4))) +
  theme(text = element_text(size=13.5)) +
  scale_linetype_manual(values = c("dotted", "solid")) +
  ggtitle("A. americanus") +
  theme(plot.title = element_text(face = "italic")) +
  theme(legend.position = "none")

### brho ####
mBGR = gr_df %>%
  filter(focal == "BRHO") %>%
  group_by(water.text, soil, type) %>%
  summarise(mean_gr = mean(growth_rate)) %>%
  mutate(type2 = ifelse(type == "Intrinsic", "Intrinsic (λ)", "Invasion (r)"))
  
bigr = gr_df %>%
  filter(focal == "BRHO") %>%
  mutate(type2 = ifelse(type == "Intrinsic", "Intrinsic (λ)", "Invasion (r)")) %>%
  mutate(int = interaction(soil, type2)) %>%
  ggplot(aes(x=water.text, y=growth_rate, group = interaction(soil, type2), 
             shape = type2, linetype = type2, color = soil)) +
  geom_point(alpha = 0.15) +
  geom_line(data = mBGR, aes(x=water.text, y=mean_gr)) +
  scale_color_manual(values = c("#020202", "#969696")) +
  scale_fill_manual(values = c("#020202", "#dbdbdb")) +
  stat_summary(
    fun = "mean",        
    geom = "point",
    col = "black",
    size = 4,
    aes(fill = soil, shape = type2)) +
  scale_shape_manual(values = c(21, 22)) +
  labs(fill = " ", color = " ", shape = "Growth Rate", 
       linetype = "Growth Rate") +
  ylab(" ") +
  xlab(NULL) +
  guides(fill = guide_legend(" ", override.aes = list(shape = 21))) +
  theme(text = element_text(size=13.5)) +
  guides(shape = "none") +
  scale_linetype_manual(values = c("dotted", "solid")) +
  ggtitle("B. hordeaceus") +
  theme(plot.title = element_text(face = "italic")) +
  theme(legend.position = "none")

### put together ####
grs = ggarrange(aigr, bigr, ncol = 2, nrow = 1, legend = "right", align = "h", 
          labels = "auto", common.legend = T)


## Alphas ####
### acam intra ####
## calculate mean acam INTRAspecific interaction value
mAA = acam %>% 
  select(water, alpha_acam, alpha_acam_m0) %>%
  pivot_longer(cols = c("alpha_acam", "alpha_acam_m0"), names_to = "soil", 
               values_to = "alpha") %>%
  mutate(soil = ifelse(soil == "alpha_acam", "Live", "Sterilized")) %>%
  group_by(water, soil) %>%
  summarise(mean_alpha = mean(alpha)) %>%
  mutate(water.text = ifelse(water == 1, "High", 
                             ifelse(water == 0.75, "Int", "Low")))

## plot
aa = acam %>%
  select(water, alpha_acam, alpha_acam_m0) %>%
  pivot_longer(cols = c("alpha_acam", "alpha_acam_m0"), names_to = "soil", 
               values_to = "alpha") %>%
  mutate(soil = ifelse(soil == "alpha_acam", "Live", "Sterilized")) %>%
  
  mutate(water.text = ifelse(water == 1, "High", 
                             ifelse(water == 0.75, "Int", "Low")),
         water.text = fct_relevel(water.text, "Low", "Int", "High")) %>%
  
  ggplot(aes(x = water.text, y=alpha, group = soil, color = soil)) +
  scale_color_manual(values = c("#020202", "#969696")) +
  scale_fill_manual(values = c("#020202", "#dbdbdb")) +
  geom_point(alpha = 0.15) +
  geom_line(data = mAA, aes(x=water.text, y=mean_alpha, color = soil)) +
  stat_summary(
    fun = "mean",        
    geom = "point",
    col = "black",
    size = 2.5,
    shape = 21, aes(fill = soil)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  ylab(expression(alpha[aa])) +
  xlab(NULL)  +
  labs(fill = "Soil", color = "Soil") +
  theme(text = element_text(size=13.5)) +
  coord_cartesian(ylim = c(-0.085, 0.021)) +
  theme(legend.position = "none")


### brho inter ####
## calculate mean brho INTERspecific interaction value
mBA = brho %>% 
  select(water, alpha_acam, alpha_acam_m0) %>%
  pivot_longer(cols = c("alpha_acam", "alpha_acam_m0"), names_to = "soil", 
               values_to = "alpha") %>%
  mutate(soil = ifelse(soil == "alpha_acam", "Live", "Sterilized")) %>%
  group_by(water, soil) %>%
  summarise(mean_alpha = mean(alpha)) %>%
  mutate(water.text = ifelse(water == 1, "High", 
                             ifelse(water == 0.75, "Int", "Low")))

## plot
ba = brho %>%
  select(water, alpha_acam, alpha_acam_m0) %>%
  pivot_longer(cols = c("alpha_acam", "alpha_acam_m0"), names_to = "soil", 
               values_to = "alpha") %>%
  mutate(soil = ifelse(soil == "alpha_acam", "Live", "Sterilized")) %>%
  mutate(water.text = ifelse(water == 1, "High", 
                             ifelse(water == 0.75, "Int", "Low")),
         water.text = fct_relevel(water.text, "Low", "Int", "High")) %>%
  
  ggplot(aes(x = water.text, y=alpha, group = soil, color = soil)) +
  scale_color_manual(values = c("#020202", "#969696")) +
  scale_fill_manual(values = c("#020202", "#dbdbdb")) +
  geom_point(alpha = 0.15) +
  geom_line(data = mBA, aes(x=water.text, y=mean_alpha, color = soil)) +
  stat_summary(
    fun = "mean",        
    geom = "point",
    col = "black",
    size = 2.5,
    shape = 21, aes(fill = soil)) +
  #ylab("α_ji") +
  ylab(expression(alpha[ba])) +
  xlab(NULL)  +
  labs(fill = "Soil", color = "Soil") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  theme(text = element_text(size=13.5)) +
      #  axis.text.x=element_blank()) +
  coord_cartesian(ylim = c(-0.085, 0.021)) +
  theme(legend.position = "none")

### acam inter ####
## calculate mean acam INTERspecific interaction value
mAB = acam %>% 
  select(water, alpha_brho) %>%
  group_by(water) %>%
  summarise(mean_alpha = mean(alpha_brho)) %>%
  mutate(water.text = ifelse(water == 1, "High", 
                             ifelse(water == 0.75, "Int", "Low")))

## plot
ab = acam %>%
  mutate(water.text = ifelse(water == 1, "High", 
                             ifelse(water == 0.75, "Int", "Low")),
         water.text = fct_relevel(water.text, "Low", "Int", "High")) %>%
  
  ggplot(aes(x = water.text, y=alpha_brho )) +
  geom_point(alpha = 0.15, color = "#020202") +
  geom_line(data = mAB, aes(x=water.text, y=mean_alpha, group = 1)) +
  stat_summary(
    fun = "mean",        
    geom = "point",
    col = "black",
    size = 2.5,
    shape = 21, fill = "black") +
  #ylab("α_ij") +
  ylab(expression(alpha[ab])) +
  xlab(NULL)  +
  geom_hline(yintercept = 0, linetype = "dashed") +
  theme(text = element_text(size=13.5)) +
  #      axis.text.x=element_blank()) +
  coord_cartesian(ylim = c(-0.085, 0.021)) 

### brho intra ####
## calculate mean brho INTRAspecific interaction value
mBB = brho %>% 
  select(water, alpha_brho) %>%
  group_by(water) %>%
  summarise(mean_alpha = mean(alpha_brho)) %>%
  mutate(water.text = ifelse(water == 1, "High", 
                             ifelse(water == 0.75, "Int", "Low")))

## plot
bb = brho %>%
  mutate(water.text = ifelse(water == 1, "High", 
                             ifelse(water == 0.75, "Int", "Low")),
         water.text = fct_relevel(water.text, "Low", "Int", "High")) %>%
  
  ggplot(aes(x = water.text, y=alpha_brho )) +
  geom_point(alpha = 0.15, color = "#020202") +
  geom_line(data = mBB, aes(x=water.text, y=mean_alpha, group = 1)) +
  stat_summary(
    fun = "mean",        
    geom = "point",
    col = "black",
    size = 2.5,
    shape = 21, fill = "black") +
  #ylab("α_jj") +
  ylab(expression(alpha[bb])) +
  xlab(NULL)  +
  geom_hline(yintercept = 0, linetype = "dashed") +
  theme(text = element_text(size=13.5)) +
  coord_cartesian(ylim = c(-0.085, 0.021))

### put together ####

# 1. Extract both legends from aigr
legend = cowplot::get_legend(
  aigr + theme(legend.position = "right")
)

# 2. Remove legends from ALL panels
aigr2 = aigr + theme(legend.position = "none")
bigr2 = bigr + theme(legend.position = "none")

aa2 = aa + theme(legend.position = "none")
ab2 = ab + theme(legend.position = "none")
bb2 = bb + theme(legend.position = "none")
ba2 = ba + theme(legend.position = "none")

# 3. Arrange panels using your existing design
design = "
AABB
AABB
CDEF
"
# Function to add panel labels
add_tag = function(p, label) {
  p +
    labs(tag = label) +
    theme(
      plot.tag = element_text(size = 14, face = "bold"),
      plot.tag.position = c(0.05, 1)
    )
}

# Arrange panels
panels = wrap_plots(
  A = add_tag(aigr2, "a"),
  B = add_tag(bigr2, "b"),
  C = add_tag(aa2, "c"),
  D = add_tag(ab2, "d"),
  E = add_tag(bb2, "e"),
  F = add_tag(ba2, "f"),
  design = design
)

# Add legend
fig1 = panels | patchwork::wrap_elements(full = legend)

fig1 = fig1 +
  plot_layout(widths = c(5, 1))

fig1

# Add shared x-axis label
fig1 = ggdraw() +
  draw_plot(fig1, x = 0, y = 0.06, width = 1, height = 0.94) +
  draw_label("Water treatment", x = 0.5, y = 0.025, size = 13.5)


ggsave(
  "../outputs/figures/Dec2026_final/Fig2_static_microbe_MCT_and_params.png",
  plot = fig1,
  width = 10, 
  height = 6, 
  bg = "white"
)


# Talk Figs ####
## plot
brho %>%
  select(water, alpha_acam, alpha_acam_m0) %>%
  pivot_longer(cols = c("alpha_acam", "alpha_acam_m0"), names_to = "soil", 
               values_to = "alpha") %>%
  mutate(soil = ifelse(soil == "alpha_acam", "Live", "Sterilized")) %>%
  mutate(water.text = ifelse(water == 1, "High", 
                             ifelse(water == 0.75, "Int", "Low")),
         water.text = fct_relevel(water.text, "Low", "Int", "High")) %>%
  
  ggplot(aes(x = water.text, y=alpha, group = soil, color = soil)) +
  scale_color_manual(values = c("#020202", "#969696")) +
  scale_fill_manual(values = c("#020202", "#dbdbdb")) +
  geom_point(alpha = 0.15) +
  geom_line(data = mBA, aes(x=water.text, y=mean_alpha, color = soil)) +
  stat_summary(
    fun = "mean",        
    geom = "point",
    col = "black",
    size = 2.5,
    shape = 21, aes(fill = soil)) +
  ylab("Interaction") +
  xlab(NULL)  +
  labs(fill = "Soil", color = "Soil") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  theme(text = element_text(size=13.5)) 

ggsave("../outputs/binter.png", width = 5, height = 3)

acam %>%
  mutate(water.text = ifelse(water == 1, "High", 
                             ifelse(water == 0.75, "Int", "Low")),
         water.text = fct_relevel(water.text, "Low", "Int", "High")) %>%
  
  ggplot(aes(x = water.text, y=alpha_brho )) +
  geom_point(alpha = 0.15, color = "#565656") +
  geom_line(data = mAB, aes(x=water.text, y=mean_alpha, group = 1)) +
  stat_summary(
    fun = "mean",        
    geom = "point",
    col = "black",
    size = 2.5,
    shape = 21, fill = "white") +
  ylab("Interaction") +
  xlab(NULL)  +
  geom_hline(yintercept = 0, linetype = "dashed") +
  theme(text = element_text(size=13.5)) +
  #      axis.text.x=element_blank()) +
  coord_cartesian(ylim = c(-0.085, 0.021)) 

ggsave("../outputs/ainter.png", width = 4, height = 3)

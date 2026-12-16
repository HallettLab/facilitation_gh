
source("3_data_analysis/analyse_leaf_nutrients.R")

# plot -----------------------
##' figures to plot: 
##' density overall (all data) 
##' interactions predicted by delta13C (high; low only)
##' interactions predicted by WtN (high; low only)
##' WtN predicted by water (high; low only)
##' WtN predicted by microbe (high; low only)
##' delta13C predicted by density (intermediate only)
##' WtN predicted by density (intermediate only)

##' figures to plot: 
## dens overall -------------
a = CN_AII %>%
  filter(ACAM != 0) %>%
  ggplot(aes(x=ACAM, y=NIntA)) +
  geom_point(aes(color = water)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  stat_smooth(
    method = "lm", 
    color = "black", 
    alpha = 0.25, 
    linewidth = 0.5
  ) +
  scale_color_manual(values = c("#70a494",  "#f3d0ae", "#de8a5a")) +
  labs(
    x = expression(paste(italic("A. americanus"), " density")),
    y = "AII",
    color = "Water Treatment") +
  labs() +
  theme(text = element_text(size=12))

## int by nutr --------------
##' interactions predicted by delta13C (high; low only)
b = ggplot(nut_int, aes(x=delta13C, y=NIntA)) +
  geom_point(aes(color = water)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  stat_smooth(method = "lm", color = "black", linewidth = 0.5) +
  scale_color_manual(values = c("#70a494",  "#de8a5a")) +
  labs(x = expression(paste(δ^13, "C")),
       y = "AII",
       color = "Water") +
  theme(text = element_text(size=12),
        legend.position = "none")

##' interactions predicted by WtN (high; low only)
c = ggplot(nut_int, aes(x=CN, y=NIntA)) +
  geom_point(aes(color = water)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  #stat_smooth(method = "lm", color = "black") +
  scale_color_manual(values = c("#70a494", "#de8a5a")) +
  ylab("AII") +
  xlab("C:N Ratio") +
  labs(color = "Water") +
  theme(text = element_text(size=12),
        legend.position = "none")

## nutr by trt ---------------
##' CN predicted by water (high; low only)
d = nut_trt %>%
  mutate(water = as.factor(water),
         water = fct_relevel(water, "Low", "High")) %>%
  ggplot(aes(x=water, y=CN, color = water)) +
  geom_boxplot() +
  geom_jitter(aes(color = water), alpha = 0.5) +
  scale_color_manual(values = c("#de8a5a", "#70a494")) +
  ylab("C:N Ratio") +
  xlab("Water Treatment") +
  labs(color = "Water") +
  theme(text = element_text(size=12),
        legend.position = "none")

##' CN predicted by microbe (high; low only)
e = nut_trt %>%
  mutate(water = as.factor(water),
         water = fct_relevel(water, "Low", "High")) %>%
  ggplot(aes(x=microbe, y=CN)) +
  geom_boxplot() +
  geom_jitter(aes(color = water), alpha = 0.5) + # 
  scale_color_manual(values = c("#de8a5a", "#70a494")) +
  ylab("C:N Ratio") +
  xlab("Soil Treatment") +
  labs(color = "Water") +
  theme(text = element_text(size=12),
        legend.position = "none")

## nutr by dens ----------------
##' delta13C predicted by density (intermediate only)
f = ggplot(dens_int, aes(x=ACAM, y=delta13C)) +
  geom_point(color = "#f3d0ae") +
  geom_smooth(
    method = "lm", 
    color = "black", 
    alpha = 0.25, 
    linewidth = 0.5
  ) +
  labs(y = expression(paste(δ^13, "C")),
       x = expression(paste(italic("A. americanus"), " density"))) +
  theme(text = element_text(size=12),
        legend.position = "none")

##' CN predicted by density (intermediate only)
g = ggplot(dens_int, aes(x=ACAM, y=CN)) +
  geom_point(color = "#f3d0ae") +
  labs(y = "C:N Ratio",
       x = expression(paste(italic("A. americanus"), " density"))) +
  theme(text = element_text(size=12),
        legend.position = "none")

p1 = ggarrange(
  a, 
  common.legend = TRUE, 
  labels = "auto", 
  legend = "top"
)

## join -----------------------
p2 = plot_grid(b,c,d,e,f,g, 
               ncol = 2, 
               align = 'hv', 
               labels = c("b", "c", "d", "e", "f", "g"))

plot_grid(p1, p2, ncol = 1, 
          rel_heights = c(1, 2.2),
          align = "v")

ggsave(
  "../outputs/figures/Autumn_2026/Fig6_int_mechanisms.png", 
  width = 5, 
  height = 7.5,
  bg = "white")

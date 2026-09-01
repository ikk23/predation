Fitness cost calculations
================
2026-09-01

- [Load in packages](#load-in-packages)
- [Load in data](#load-in-data)
- [Mosquitofish-specific fitness
  cost](#mosquitofish-specific-fitness-cost)
- [Damselfly-specific fitness costs](#damselfly-specific-fitness-costs)
- [Jumping spider-specific fitness
  costs](#jumping-spider-specific-fitness-costs)
- [Overall fitness cost](#overall-fitness-cost)
  - [Functions for fitness
    calculations](#functions-for-fitness-calculations)
  - [Finding the fitness cost over varying
    $\alpha_i$](#finding-the-fitness-cost-over-varying-alpha_i)
  - [Figure](#figure)
    - [Function for lineplot with fixed
      $\alpha_3$](#function-for-lineplot-with-fixed-alpha_3)
  - [2 x 3 figure (rows for $s$ or $hs$, columns for
    $\alpha_3$)](#2-x-3-figure-rows-for-s-or-hs-columns-for-alpha_3)

## Load in packages

``` r
# clear environment
rm(list = ls())

# install pkgs if necessary
packages = c("tidyverse", "here", "openxlsx", "latex2exp", "cowplot") 
installed = packages %in% installed.packages()[, "Package"]
if (any(!installed)) {
  install.packages(packages[!installed])
}
lapply(packages, library, character.only = TRUE)
```

    ## [[1]]
    ##  [1] "lubridate" "forcats"   "stringr"   "dplyr"     "purrr"     "readr"    
    ##  [7] "tidyr"     "tibble"    "ggplot2"   "tidyverse" "stats"     "graphics" 
    ## [13] "grDevices" "utils"     "datasets"  "methods"   "base"     
    ## 
    ## [[2]]
    ##  [1] "here"      "lubridate" "forcats"   "stringr"   "dplyr"     "purrr"    
    ##  [7] "readr"     "tidyr"     "tibble"    "ggplot2"   "tidyverse" "stats"    
    ## [13] "graphics"  "grDevices" "utils"     "datasets"  "methods"   "base"     
    ## 
    ## [[3]]
    ##  [1] "openxlsx"  "here"      "lubridate" "forcats"   "stringr"   "dplyr"    
    ##  [7] "purrr"     "readr"     "tidyr"     "tibble"    "ggplot2"   "tidyverse"
    ## [13] "stats"     "graphics"  "grDevices" "utils"     "datasets"  "methods"  
    ## [19] "base"     
    ## 
    ## [[4]]
    ##  [1] "latex2exp" "openxlsx"  "here"      "lubridate" "forcats"   "stringr"  
    ##  [7] "dplyr"     "purrr"     "readr"     "tidyr"     "tibble"    "ggplot2"  
    ## [13] "tidyverse" "stats"     "graphics"  "grDevices" "utils"     "datasets" 
    ## [19] "methods"   "base"     
    ## 
    ## [[5]]
    ##  [1] "cowplot"   "latex2exp" "openxlsx"  "here"      "lubridate" "forcats"  
    ##  [7] "stringr"   "dplyr"     "purrr"     "readr"     "tidyr"     "tibble"   
    ## [13] "ggplot2"   "tidyverse" "stats"     "graphics"  "grDevices" "utils"    
    ## [19] "datasets"  "methods"   "base"

## Load in data

``` r
all.data = read.xlsx(here("data/dataset_allpred.xlsx")) %>% as_tibble()

# Separate by predator
fish = all.data %>% filter(predator == "fish")
nymph = all.data %>% filter(predator == "damselfly")
spider = all.data %>% filter(predator == "spider")
```

## Mosquitofish-specific fitness cost

``` r
# Calculate s1
# Since time*genotype was significant in the GLMM, only average survival counts across fish ID (not also across week)
agg.fish.week.avgs = fish %>% filter(predator_code != "control", `week/day` != 3, survived != "natural_death") %>%
  mutate(week = `week/day`) %>%
  group_by(colony, predator_code, week) %>%
  summarise(alive = sum(survived == "alive"),
            dead = sum(survived == "dead"),
            .groups = "drop") %>%
  mutate(total = dead + alive) %>%
  group_by(week, colony) %>%
  summarize(alive_per_week = sum(alive),
            total_per_week = sum(total),
            .groups = "drop") %>%
  mutate(weekly_psurvival = alive_per_week/total_per_week) 

# Select first timepoint
agg.fish.week1 = agg.fish.week.avgs %>%
  filter(week==1) %>%
  dplyr::select(colony, weekly_psurvival) %>%
  pivot_wider(
    names_from = colony,
    values_from = weekly_psurvival
  ) 

# round to nearest thousandths place
s1 = round(1 - agg.fish.week1$GM/agg.fish.week1$WT, 3)

print(paste0("For the mosquitofish at the first timepoint, v.WW = ", agg.fish.week1$WT*100,"% and v.DD = ", 
             agg.fish.week1$GM*100,"% -> s1 = ", s1))
```

    ## [1] "For the mosquitofish at the first timepoint, v.WW = 20.8% and v.DD = 36% -> s1 = -0.731"

## Damselfly-specific fitness costs

``` r
nymph.pred = nymph %>% mutate(day = `week/day`) %>%
  filter(predator_code != "control", is.na(predator_status) | !(predator_status %in% c("Predator dead", "dead")), survived != "natural_death") %>%
  group_by(colony, predator_code, day, zyg) %>%
  summarise(alive = sum(survived == "alive"),
            dead = sum(survived == "dead"),
            .groups = "drop") %>%
  mutate(total = dead + alive)

# Calculate s2
# Average survival counts across nymph ID and day
nymph.dd = nymph.pred %>%
  filter(zyg == "homo") %>%
  group_by(colony) %>%
  summarize(alive = sum(alive),
            tot = sum(total),
            .groups = "drop") %>%
  mutate(psurvival = alive/tot) %>%
  dplyr::select(colony, psurvival) %>%
  pivot_wider(
    names_from = colony,
    values_from = psurvival
  ) 

# round to nearest thousands place
s2 = round(1 - nymph.dd$GM/nymph.dd$WT, 3)

print(paste0("For the damselfly nymph drive homozygote experiment, v.WW = ", nymph.dd$WT*100,"% and v.DD = ", 
             nymph.dd$GM*100,"% -> s2 = ", s2))
```

    ## [1] "For the damselfly nymph drive homozygote experiment, v.WW = 64.0769230769231% and v.DD = 30.3543913713405% -> s2 = 0.526"

``` r
# Calculate (hs)_2
nymph.dw = nymph.pred %>%
  filter(zyg == "hemi") %>%
  group_by(colony) %>%
  summarize(alive = sum(alive),
            tot = sum(total),
            .groups = "drop") %>%
  mutate(psurvival = alive/tot) %>%
  dplyr::select(colony, psurvival) %>%
  pivot_wider(
    names_from = colony,
    values_from = psurvival
  ) 

# round to nearest thousandths place
hs2 = round(1 - nymph.dw$GM/nymph.dw$WT, 3)

print(paste0("For the damselfly nymph drive heterozygote experiment, v.WW = ", nymph.dw$WT*100,"% and v.DW = ", 
             nymph.dw$GM*100,"% -> (hs)_2 = ", hs2))
```

    ## [1] "For the damselfly nymph drive heterozygote experiment, v.WW = 57.2666025024062% and v.DW = 46.9111969111969% -> (hs)_2 = 0.181"

## Jumping spider-specific fitness costs

``` r
spider.pred = spider %>% mutate(week = `week/day`) %>% 
  filter(predator_code != "CONTROL",
         is.na(predator_status) | !(predator_status %in% c("hole in cage", "moult", "Predator dead", "dead")),
         !is.na(colony), survived != "natural_death",
         !(rep == "R1" & week == 3 & zyg == "hetero")) %>%
  group_by(colony, predator_code, week, zyg, rep) %>%
  summarise(alive = sum(survived == "alive"),
            dead = sum(survived == "dead"),
            .groups = "drop") %>%
  mutate(total = dead + alive) 

# Calculate s3
# Average survival counts across spider ID and week
spider.dd = spider.pred %>%
  filter(zyg == "homo") %>%
  group_by(colony) %>%
  summarize(alive = sum(alive),
            total = sum(total),
            .groups = "drop") %>%
  mutate(psurvival = alive/total) %>%
  select(-alive, -total) %>%
  pivot_wider(
    names_from = colony,
    values_from = psurvival) 

# round to nearest thousandths place
s3 = round(1 - spider.dd$GM/spider.dd$WT,3)
print(paste0("For the jumping spider drive homozygote experiment, v.WW = ", spider.dd$WT*100,"% and v.DD = ", 
             spider.dd$GM*100,"% -> s3 = ", s3))
```

    ## [1] "For the jumping spider drive homozygote experiment, v.WW = 53.6423841059603% and v.DD = 7.66666666666667% -> s3 = 0.857"

``` r
# Calculate (hs)_3
# Average survival counts across spider ID and week
spider.dw = spider.pred %>%
  filter(zyg == "hetero") %>%
  group_by(colony) %>%
  summarize(alive = sum(alive),
            total = sum(total),
            .groups = "drop") %>%
  mutate(psurvival = alive/total) %>%
  select(-alive, -total) %>%
  pivot_wider(
    names_from = colony,
    values_from = psurvival) 

# round to nearest thousandths place
hs3 = round(1 - spider.dw$GM/spider.dw$WT,3)
print(paste0("For the jumping spider drive heterozygote experiment, v.WW = ", spider.dw$WT*100,"% and v.DW = ", 
             spider.dw$GM*100,"% -> (hs)_3 = ", hs3))
```

    ## [1] "For the jumping spider drive heterozygote experiment, v.WW = 61.0169491525424% and v.DW = 66.7903525046382% -> (hs)_3 = -0.095"

## Overall fitness cost

### Functions for fitness calculations

``` r
cumulative.s = function(s1, s2, s3, alpha1, alpha2, alpha3){
  # Arguments:
  #   s1: D/D fitness cost when facing mosquitofish
  #   s2: D/D fitness cost when facing damselfly
  #   s3: D/D fitness cost when facing jumping spider
  #   alpha1: mosquitofish predator importance (b/n 0 and 1)
  #   alpha2: damselfly predator importance (b/n 0 and 1)
  #   alpha3: jumping spider predator importance (b/n 0 and 1)
  #
  # Returns:
  #   s

  f_dd = (1-s1)^alpha1 * (1-s2)^alpha2 * (1 - s3)^alpha3
  s = 1 - f_dd
  return(s)
}

cumulative.hs = function(hs2, hs3, alpha2, alpha3, s = NULL){
  # Arguments:
  #   hs2: D/W fitness cost when facing damselfly
  #   hs3: D/W fitness cost when facing jumping spider
  #   alpha2: damselfly predator importance (b/n 0 and 1)
  #   alpha3: jumping spider predator importance (b/n 0 and 1)
  #   s: if not NULL, then divide out cumulative s to also return estimate of cumulative h
  #
  # Returns: 
  #   hs or list with hs and h (if s is not NULL)
  
 f_dw = (1-hs2)^alpha2 * (1 - hs3)^alpha3

  hs = 1 - f_dw
  if (is.null(s)){
    return(hs)
  } else {
    
    if (s != 0){
      h = hs/s  
    } else {
      h = NA # doesn't matter since s = 0
    }
    
    return(list(hs = hs, h = h))
  }
}
```

### Finding the fitness cost over varying $\alpha_i$

``` r
alphas = c(0, 0.5, 1)

alpha_grid = expand.grid(
  alpha1 = alphas,
  alpha2 = alphas,
  alpha3 = alphas) %>%
  add_column(s1 = s1, s2 = s2, s3 = s3, hs2 = hs2, hs3 = hs3) %>% # add defaults
  dplyr::select(s1, s2, s3, hs2, hs3, alpha1, alpha2, alpha3) %>% # reorder cols
  arrange(alpha1, alpha2, alpha3) %>%
  add_column(cumulative_s = -1, cumulative_hs = -1, cumulative_h = -1)  # placeholders

# Add estimates of cumulative s, hs, h
n = nrow(alpha_grid)
for (i in 1:n){
  alpha1 = alpha_grid$alpha1[i]
  alpha2 = alpha_grid$alpha2[i]
  alpha3 = alpha_grid$alpha3[i]
  s1 = alpha_grid$s1[i]
  s2 = alpha_grid$s2[i]
  s3 = alpha_grid$s3[i]
  hs2 = alpha_grid$hs2[i]
  hs3 = alpha_grid$hs3[i]
  
  total.s = cumulative.s(s1, s2, s3, alpha1, alpha2, alpha3)
  alpha_grid$cumulative_s[i] = total.s
  
  hs.res = cumulative.hs(hs2, hs3, alpha2, alpha3, s = total.s)
  alpha_grid$cumulative_hs[i] = hs.res$hs
  alpha_grid$cumulative_h[i] = hs.res$h
}
```

### Figure

#### Function for lineplot with fixed $\alpha_3$

``` r
lineplot.alpha = function(alpha_grid, this.alpha3, 
                          add_title = T,
                          font.size = 20, point_size = 3, linewidth = 0.8, remove_legend = F,
                          remove_y = F, remove_x = F, remove_gridlines = T){
  
  # Arguments:
  #   alpha_grid: tibble with columns for alpha1, alpha2, alpha3, cumulative_s, cumulative_hs, cumulative_h
  #   this.alpha3: which alpha3 value to use for plotting
  #   add_title: whether to add a title with alpha3 = this.alpha3
  #   font.size: font size used in ggplot theme
  #   point_size: point size for geom_point
  #   linewidth: linewidth for geom_line
  #   remove_legend: whether to not add color legend
  #   remove_y: whether to remove the y-axis label
  #   remove_x: whether to remove the x-axis label
  #   remove_gridlines: whether to remove the background grid
  #
  # Returns:
  #   list of 3 plots: s, hs, h
  
  data = alpha_grid %>% filter(alpha3 == this.alpha3)
  data$alpha1 = factor(data$alpha1, levels = c(0, 0.5, 1))
  
  s.plot = data %>% 
    ggplot(aes(x= alpha2, y = cumulative_s, color = alpha1)) +
    geom_hline(yintercept = 0, linewidth = linewidth, color = "darkgrey") +
    geom_point(size = point_size) + geom_line(linewidth = linewidth) +
    ylim(-1, 1) + scale_x_continuous(breaks = c(0.0, 0.5, 1.0)) +
    theme_minimal(base_size = font.size) +
    labs(color = TeX(r"(Mosquitofish importance ($\alpha_1$))"), x = TeX(r"(Damselfly importance ($\alpha_2$))"),
         y = TeX(r"(Drive homozygote fitness cost ($s$))"))  +
    theme(panel.border = element_rect(color = "black", 
                                      fill = NA, linewidth = 1))
  
  h.plot = data %>% 
    ggplot(aes(x= alpha2, y = cumulative_h, color = alpha1)) +
    geom_hline(yintercept = 0, linewidth = linewidth, color = "darkgrey") +
    geom_point(size = point_size) + geom_line(linewidth = linewidth) +
    ylim(-0.5, 1.01) + scale_x_continuous(breaks = c(0.0, 0.5, 1.0)) +
    theme_minimal(base_size = font.size) +
    labs(color = TeX(r"(Mosquitofish importance ($\alpha_1$))"), x = TeX(r"(Damselfly importance ($\alpha_2$))"),
         y = TeX(r"(Dominance ($h$))")) +
    theme(panel.border = element_rect(color = "black", 
                                      fill = NA, linewidth = 1))
  
  hs.plot = data %>% 
    ggplot(aes(x= alpha2, y = cumulative_hs, color = alpha1)) +
    geom_hline(yintercept = 0, linewidth = linewidth, color = "darkgrey") +
    geom_point(size = point_size) + geom_line(linewidth = linewidth) +
    scale_x_continuous(breaks = c(0.0, 0.5, 1.0)) +
    theme_minimal(base_size = font.size) +
    labs(color = TeX(r"(Mosquitofish importance ($\alpha_1$))"), x = TeX(r"(Damselfly importance ($\alpha_2$))"),
         y = TeX(r"(Drive heterozygote fitness cost ($hs$))"))  +
    theme(panel.border = element_rect(color = "black", 
                                      fill = NA, linewidth = 1))+ ylim(-1,1)
  
  
  if (add_title){
    s.plot = s.plot +  ggtitle(TeX(paste0(r"($\alpha_3 = )", this.alpha3, r"($)"))) +
      theme(plot.title = element_text(hjust = 0.5))
    
    h.plot = h.plot +  ggtitle(TeX(paste0(r"($\alpha_3 = )", this.alpha3, r"($)"))) +
      theme(plot.title = element_text(hjust = 0.5))
    
    hs.plot = hs.plot + ggtitle(TeX(paste0(r"($\alpha_3 = )", this.alpha3, r"($)"))) +
      theme(plot.title = element_text(hjust = 0.5))
  }
  
  if (remove_legend){
    s.plot = s.plot + theme(legend.position = "none")
    h.plot = h.plot + theme(legend.position = "none")
    hs.plot = hs.plot + theme(legend.position = "none")
  }
  
  if (remove_y){
    s.plot = s.plot + theme(axis.title.y = element_blank())
    h.plot = h.plot + theme(axis.title.y = element_blank())
    hs.plot = hs.plot + theme(axis.title.y = element_blank())
  }
  
  if (remove_x){
    s.plot = s.plot + theme(axis.title.x = element_blank())
    h.plot = h.plot + theme(axis.title.x = element_blank())
    hs.plot = hs.plot + theme(axis.title.x = element_blank())
  }
  
  if (remove_gridlines){
    s.plot = s.plot + theme(panel.grid = element_blank())
    h.plot = h.plot + theme(panel.grid = element_blank())
    hs.plot = hs.plot + theme(panel.grid = element_blank())
  }
  
  # ensure plots are square
  s.plot = s.plot + coord_fixed()+ theme(aspect.ratio = 1)
  h.plot = h.plot + coord_fixed()+ theme(aspect.ratio = 1)
  hs.plot = hs.plot + coord_fixed()+ theme(aspect.ratio = 1)
  
  return(list(s.plot = s.plot, h.plot = h.plot, hs.plot = hs.plot))
}
```

### 2 x 3 figure (rows for $s$ or $hs$, columns for $\alpha_3$)

``` r
f.size = 25

alpha3.0.plots = lineplot.alpha(alpha_grid, this.alpha3 = 0, remove_legend = T, linewidth = 0.7*(25/20), 
                                font.size = f.size, remove_gridlines = T, point_size = 3*25/20)

alpha3.0.5.plots = lineplot.alpha(alpha_grid, this.alpha3 = 0.5,remove_legend = T, remove_y = T, linewidth = 0.7*(25/20), 
                                  font.size = f.size, remove_gridlines = T, point_size = 3*25/20) 

alpha3.1.plots = lineplot.alpha(alpha_grid, this.alpha3 = 1, remove_legend = F, remove_y = T, linewidth = 0.7*(25/20),
                                font.size = f.size, remove_gridlines = T, point_size = 3*25/20)

# Extract legend from a plot
legend = get_legend(
  alpha3.1.plots$s.plot +
    theme(legend.position = "right")
)

# Move up
legend.up <- ggdraw() +
  draw_grob(legend, x = 0, y = 0.5, width = 1, height = 0.45)

# Draw title
title = ggdraw() +
  draw_label(
    TeX(r"(Jumping spider importance ($\alpha_3$))"),
    size = f.size*1.1, vjust = 0
  ) +
  theme(plot.margin = margin(0, 0, 0, 0))


# Remove axes or titles from certain plots 

# top row doesn't need x-axis titles
p1.row1 = alpha3.0.plots$s.plot +
  coord_fixed() +
  theme(
    legend.position = "none",
    plot.margin = margin(0, 0, 0, 0)
  ) + 
  theme(axis.title.x = element_blank())

# 2nd and 3rd columns don't need y-axis titles
p2.row1 = alpha3.0.5.plots$s.plot +
  coord_fixed() +
  theme(
    legend.position = "none",
    plot.margin = margin(0, 0, 0, 0)
  ) + 
  theme(axis.title.x = element_blank())

p3.row1 = alpha3.1.plots$s.plot +
  coord_fixed() +
  theme(
    legend.position = "none",
    plot.margin = margin(0, 0, 0, 0)
  ) + 
  theme(axis.title.x = element_blank())

# bottom row doesn't need alpha_3 titles
p4.row2 = alpha3.0.plots$hs.plot +
  coord_fixed() +
  theme(
    legend.position = "none",
    plot.margin = margin(0, 0, 0, 0)
  ) + 
  theme(plot.title = element_blank())


p5.row2 = alpha3.0.5.plots$hs.plot +
  coord_fixed() +
  theme(
    legend.position = "none",
    plot.margin = margin(0, 0, 0, 0)
  ) + 
  theme(plot.title = element_blank())


p6.row2 = alpha3.1.plots$hs.plot +
  coord_fixed() +
  theme(
    legend.position = "none",
    plot.margin = margin(0, 0, 0, 0)
  ) + 
  theme(plot.title = element_blank())

# make the 2 x 3 grid of lineplots
plots6 = plot_grid(
  p1.row1, p2.row1, p3.row1,
  p4.row2, p5.row2, p6.row2,
  nrow = 2, ncol = 3,
  align = "hv",
  axis = "tblr",
  labels = c("A", "B", "C", "D", "E", "F"),
  label_size = f.size*1.25,
  label_x = 0.12,
  label_y = 0.98,
  hjust = 0,
  vjust = 1
)

# Add title and legend
full.combined6 = plot_grid(
  plot_grid(
    title,
    plots6,
    ncol = 1,
    rel_heights = c(0.11, 1)
  ),
  legend.up,
  ncol = 2,
  rel_widths = c(1, 0.25)
)

# Save as PDF and SVG
ggsave(plot = full.combined6, filename = here("figures/cmb_s_hs_plot_v2.pdf"), width = 25, height = 15)
ggsave(plot = full.combined6, filename = here("figures/cmb_s_hs_plot_v2.svg"), width = 25, height = 15)
```

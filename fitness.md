Fitness cost calculations
================
2026-12-01

- [Load in packages](#load-in-packages)
- [Load in data](#load-in-data)
- [Functions for relative survival](#functions-for-relative-survival)
- [Mosquitofish-specific fitness
  cost](#mosquitofish-specific-fitness-cost)
- [Damselfly-specific fitness costs](#damselfly-specific-fitness-costs)
- [Jumping spider-specific fitness
  costs](#jumping-spider-specific-fitness-costs)
- [Pooled fitness costs](#pooled-fitness-costs)
- [Overall fitness cost](#overall-fitness-cost)
  - [Functions for fitness
    calculations](#functions-for-fitness-calculations)
  - [Finding the fitness cost over varying
    $\alpha_i$](#finding-the-fitness-cost-over-varying-alpha_i)
  - [Scenarios quoted in the text](#scenarios-quoted-in-the-text)
  - [Figure](#figure)
    - [Function for lineplot with fixed
      $\alpha_3$](#function-for-lineplot-with-fixed-alpha_3)
  - [2 x 3 figure (rows for $s$ or $hs$, columns for
    $\alpha_3$)](#2-x-3-figure-rows-for-s-or-hs-columns-for-alpha_3)
- [Cluster bootstrap for damselflies and
  spiders](#cluster-bootstrap-for-damselflies-and-spiders)
- [Supplementary tables](#supplementary-tables)

## Load in packages

``` r
rm(list = ls())

packages = c("tidyverse", "here", "openxlsx", "latex2exp", "cowplot", "clubSandwich")
installed = packages %in% installed.packages()[, "Package"]
if (any(!installed)) {
  install.packages(packages[!installed])
}
invisible(lapply(packages, library, character.only = T))

dir.create(here("figures"), showWarnings = F)
dir.create(here("output"), showWarnings = F)
```

## Load in data

``` r
all.data = read.xlsx(here("data/dataset_allpred.xlsx")) %>% as_tibble() %>%
  mutate(time = `week/day`,
         experiment = ifelse(zyg == "homo", "DD_vs_WT", "DW_vs_WT"),
         is_control = tolower(predator_code) == "control",
         status = ifelse(is.na(predator_status), "", tolower(predator_status)),
         # predator codes are reused across experiments and replicates
         predator_uid = paste(predator, experiment, rep, predator_code, sep = "_"))
```

## Functions for relative survival

``` r
# trial.counts(), select.window() and fit.rel.surv()
source(here("R/relative_survival_functions.R"))

get.estimates = function(counts, window){
  # one row per predator (i = 1 fish, 2 damselfly, 3 spider) and drive genotype,
  # for the "first" or "pooled" window

  sets = tribble(
    ~predator,   ~experiment, ~i, ~genotype,
    "fish",      "DD_vs_WT",  1,  "DD",
    "damselfly", "DD_vs_WT",  2,  "DD",
    "spider",    "DD_vs_WT",  3,  "DD",
    "damselfly", "DW_vs_WT",  2,  "DW",
    "spider",    "DW_vs_WT",  3,  "DW"
  )

  pmap_dfr(sets, function(predator, experiment, i, genotype){
    this.predator = predator
    this.experiment = experiment
    # v_GM and v_WT are taken over the same trials as the fit
    dat = select.window(counts %>% filter(predator == this.predator, experiment == this.experiment), window) %>%
      filter(survivors > 0)
    fit.rel.surv(dat) %>%
      mutate(predator = this.predator, i = i, genotype = genotype, window = window, .before = 1) %>%
      mutate(v_GM = sum(dat$GM_alive)/sum(dat$GM_total),
             v_WT = sum(dat$WT_alive)/sum(dat$WT_total))
  })
}

counts = trial.counts(all.data)
estimates.first = get.estimates(counts, "first")
estimates.pooled = get.estimates(counts, "pooled")

report = function(label, cost.name, est){
  print(paste0(label, ": v.WW = ", round(100*est$v_WT, 1), "% and v.", est$genotype, " = ", round(100*est$v_GM, 1),
               "% -> ", cost.name, " = ", round(est$s, 3), " (95% CI ", round(est$s_lower, 3), " - ", round(est$s_upper, 3),
               "), p = ", signif(est$p, 2), ", ", est$n_predators, " predators"))
}
```

## Mosquitofish-specific fitness cost

``` r
# s1 from week 1
fish.est = estimates.first %>% filter(i == 1, genotype == "DD")
report("For the mosquitofish at the first timepoint", "s1", fish.est)
```

    ## [1] "For the mosquitofish at the first timepoint: v.WW = 20.8% and v.DD = 36% -> s1 = -0.731 (95% CI -6.107 - 0.579), p = 0.26, 5 predators"

## Damselfly-specific fitness costs

``` r
# s2 and (hs)2 from day 1
nymph.dd = estimates.first %>% filter(i == 2, genotype == "DD")
report("For the damselfly nymph drive homozygote experiment", "s2", nymph.dd)
```

    ## [1] "For the damselfly nymph drive homozygote experiment: v.WW = 79.8% and v.DD = 38.9% -> s2 = 0.513 (95% CI 0.395 - 0.608), p = 1e-06, 22 predators"

``` r
nymph.dw = estimates.first %>% filter(i == 2, genotype == "DW")
report("For the damselfly nymph drive heterozygote experiment", "(hs)_2", nymph.dw)
```

    ## [1] "For the damselfly nymph drive heterozygote experiment: v.WW = 68.1% and v.DW = 55.2% -> (hs)_2 = 0.19 (95% CI 0.039 - 0.317), p = 0.019, 20 predators"

## Jumping spider-specific fitness costs

``` r
# s3 and (hs)3 from week 1, both replicates
spider.dd = estimates.first %>% filter(i == 3, genotype == "DD")
report("For the jumping spider drive homozygote experiment", "s3", spider.dd)
```

    ## [1] "For the jumping spider drive homozygote experiment: v.WW = 67.1% and v.DD = 7.8% -> s3 = 0.884 (95% CI 0.808 - 0.93), p = 3e-07, 17 predators"

``` r
spider.dw = estimates.first %>% filter(i == 3, genotype == "DW")
report("For the jumping spider drive heterozygote experiment", "(hs)_3", spider.dw)
```

    ## [1] "For the jumping spider drive heterozygote experiment: v.WW = 65.8% and v.DW = 67.6% -> (hs)_3 = -0.027 (95% CI -0.154 - 0.086), p = 0.63, 15 predators"

## Pooled fitness costs

``` r
estimates.pooled %>% select(predator, genotype, R, R_lower, R_upper, s, s_lower, s_upper, n_predators, n_trials)
```

    ## # A tibble: 5 × 10
    ##   predator  genotype     R R_lower R_upper       s s_lower s_upper n_predators
    ##   <chr>     <chr>    <dbl>   <dbl>   <dbl>   <dbl>   <dbl>   <dbl>       <int>
    ## 1 fish      DD       1.31   0.735    2.33  -0.309  -1.33    0.265            5
    ## 2 damselfly DD       0.474  0.402    0.560  0.526   0.440   0.598           22
    ## 3 spider    DD       0.143  0.0980   0.210  0.857   0.790   0.902           17
    ## 4 damselfly DW       0.819  0.714    0.939  0.181   0.0609  0.286           20
    ## 5 spider    DW       1.09   0.979    1.22  -0.0924 -0.219   0.0209          16
    ## # ℹ 1 more variable: n_trials <int>

## Overall fitness cost

### Functions for fitness calculations

``` r
cumulative.s = function(s1, s2, s3, alpha1, alpha2, alpha3){
  # overall D/D cost from the predator-specific costs s1 (mosquitofish), s2 (damselfly)
  # and s3 (jumping spider), with predator importances alpha1-3 between 0 and 1
  f_dd = (1-s1)^alpha1 * (1-s2)^alpha2 * (1 - s3)^alpha3
  s = 1 - f_dd
  return(s)
}

cumulative.hs = function(hs2, hs3, alpha2, alpha3){
  # overall D/W cost; heterozygotes were not tested with mosquitofish
  f_dw = (1-hs2)^alpha2 * (1 - hs3)^alpha3
  hs = 1 - f_dw
  return(hs)
}

cumulative.ci = function(logR, SE, df, alpha){
  # 95% limits of the cumulative cost from the per-predator logR, SE and df of fit.rel.surv(),
  # weighted by alpha, with Welch-Satterthwaite d.f.

  est = sum(alpha*logR)
  var.terms = alpha^2 * SE^2
  total.var = sum(var.terms)

  # no exposure to any tested predator: cost and limits are 0
  if (total.var == 0){
    return(c(lower = 1 - exp(est), upper = 1 - exp(est)))
  }

  nu = total.var^2 / sum(var.terms^2 / df)
  half.width = qt(0.975, df = nu) * sqrt(total.var)

  # cost = 1 - R, so the limits swap
  return(c(lower = 1 - exp(est + half.width), upper = 1 - exp(est - half.width)))
}
```

### Finding the fitness cost over varying $\alpha_i$

``` r
make.alpha.grid = function(estimates, alphas, alpha2s = alphas){
  # cumulative s and hs with 95% CIs for every combination of alpha1 and alpha3 in alphas
  # and alpha2 in alpha2s

  dd = estimates %>% filter(genotype == "DD") %>% arrange(i)
  dw = estimates %>% filter(genotype == "DW") %>% arrange(i)

  alpha_grid = expand.grid(
    alpha1 = alphas,
    alpha2 = alpha2s,
    alpha3 = alphas) %>%
    as_tibble() %>%
    arrange(alpha1, alpha2, alpha3) %>%
    add_column(cumulative_s = -1, s_lower = -1, s_upper = -1,
               cumulative_hs = -1, hs_lower = -1, hs_upper = -1)  # placeholders

  n = nrow(alpha_grid)
  for (k in 1:n){
    alpha1 = alpha_grid$alpha1[k]
    alpha2 = alpha_grid$alpha2[k]
    alpha3 = alpha_grid$alpha3[k]

    alpha_grid$cumulative_s[k] = cumulative.s(dd$s[1], dd$s[2], dd$s[3], alpha1, alpha2, alpha3)
    s.ci = cumulative.ci(dd$logR, dd$SE, dd$df, c(alpha1, alpha2, alpha3))
    alpha_grid$s_lower[k] = s.ci["lower"]
    alpha_grid$s_upper[k] = s.ci["upper"]

    alpha_grid$cumulative_hs[k] = cumulative.hs(dw$s[1], dw$s[2], alpha2, alpha3)
    hs.ci = cumulative.ci(dw$logR, dw$SE, dw$df, c(alpha2, alpha3))
    alpha_grid$hs_lower[k] = hs.ci["lower"]
    alpha_grid$hs_upper[k] = hs.ci["upper"]
  }

  return(alpha_grid)
}

alphas = c(0, 0.5, 1)
alpha_grid = make.alpha.grid(estimates.first, alphas)

# finer alpha2 grid for the lines
alpha_grid_fine = make.alpha.grid(estimates.first, alphas, alpha2s = seq(0, 1, by = 0.02))

alpha_grid %>% mutate(across(where(is.double), ~ round(.x, 3))) %>% print(n = Inf)
```

    ## # A tibble: 27 × 9
    ##    alpha1 alpha2 alpha3 cumulative_s s_lower s_upper cumulative_hs hs_lower
    ##     <dbl>  <dbl>  <dbl>        <dbl>   <dbl>   <dbl>         <dbl>    <dbl>
    ##  1    0      0      0          0       0       0             0        0    
    ##  2    0      0      0.5        0.66    0.562   0.736        -0.013   -0.074
    ##  3    0      0      1          0.884   0.808   0.93         -0.027   -0.154
    ##  4    0      0.5    0          0.302   0.222   0.374         0.1      0.02 
    ##  5    0      0.5    0.5        0.763   0.689   0.819         0.088   -0.008
    ##  6    0      0.5    1          0.919   0.865   0.952         0.076   -0.062
    ##  7    0      1      0          0.513   0.395   0.608         0.19     0.039
    ##  8    0      1      0.5        0.834   0.772   0.88          0.179    0.019
    ##  9    0      1      1          0.944   0.903   0.967         0.168   -0.015
    ## 10    0.5    0      0         -0.316  -1.67    0.351         0        0    
    ## 11    0.5    0      0.5        0.553   0.204   0.749        -0.013   -0.074
    ## 12    0.5    0      1          0.848   0.708   0.921        -0.027   -0.154
    ## 13    0.5    0.5    0          0.082  -0.763   0.522         0.1      0.02 
    ## 14    0.5    0.5    0.5        0.688   0.447   0.824         0.088   -0.008
    ## 15    0.5    0.5    1          0.894   0.795   0.945         0.076   -0.062
    ## 16    0.5    1      0          0.359  -0.149   0.643         0.19     0.039
    ## 17    0.5    1      0.5        0.782   0.614   0.877         0.179    0.019
    ## 18    0.5    1      1          0.926   0.854   0.962         0.168   -0.015
    ## 19    1      0      0         -0.731  -6.11    0.579         0        0    
    ## 20    1      0      0.5        0.411  -1.12    0.836        -0.013   -0.074
    ## 21    1      0      1          0.8     0.366   0.937        -0.027   -0.154
    ## 22    1      0.5    0         -0.208  -3.80    0.696         0.1      0.02 
    ## 23    1      0.5    0.5        0.589  -0.452   0.884         0.088   -0.008
    ## 24    1      0.5    1          0.86    0.559   0.956         0.076   -0.062
    ## 25    1      1      0          0.157  -2.11    0.771         0.19     0.039
    ## 26    1      1      0.5        0.713   0.028   0.915         0.179    0.019
    ## 27    1      1      1          0.902   0.694   0.969         0.168   -0.015
    ## # ℹ 1 more variable: hs_upper <dbl>

### Scenarios quoted in the text

``` r
scenarios = tribble(
  ~alpha1, ~alpha2, ~alpha3,
  1,       1,       1,
  0.5,     0.5,     0.5,
  0,       1,       1,
  1,       0,       0,
  0,       1,       0,
  0,       0,       1,
  0.5,     0.5,     0,
  0,       0.5,     0
)

scenarios %>%
  left_join(alpha_grid, by = c("alpha1", "alpha2", "alpha3")) %>%
  mutate(across(where(is.double), ~ round(.x, 3))) %>%
  print(width = Inf)
```

    ## # A tibble: 8 × 9
    ##   alpha1 alpha2 alpha3 cumulative_s s_lower s_upper cumulative_hs hs_lower
    ##    <dbl>  <dbl>  <dbl>        <dbl>   <dbl>   <dbl>         <dbl>    <dbl>
    ## 1    1      1      1          0.902   0.694   0.969         0.168   -0.015
    ## 2    0.5    0.5    0.5        0.688   0.447   0.824         0.088   -0.008
    ## 3    0      1      1          0.944   0.903   0.967         0.168   -0.015
    ## 4    1      0      0         -0.731  -6.11    0.579         0        0    
    ## 5    0      1      0          0.513   0.395   0.608         0.19     0.039
    ## 6    0      0      1          0.884   0.808   0.93         -0.027   -0.154
    ## 7    0.5    0.5    0          0.082  -0.763   0.522         0.1      0.02 
    ## 8    0      0.5    0          0.302   0.222   0.374         0.1      0.02 
    ##   hs_upper
    ##      <dbl>
    ## 1    0.318
    ## 2    0.174
    ## 3    0.318
    ## 4    0    
    ## 5    0.317
    ## 6    0.086
    ## 7    0.173
    ## 8    0.173

### Figure

#### Function for lineplot with fixed $\alpha_3$

``` r
lineplot.alpha = function(alpha_grid, alpha_grid_fine, this.alpha3,
                          add_title = T,
                          font.size = 20, point_size = 3, linewidth = 0.8, remove_legend = F,
                          remove_y = F, remove_x = F, remove_gridlines = T, ribbon_alpha = 0.15){
  # Arguments:
  #   alpha_grid: output of make.alpha.grid() at alpha = 0, 0.5, 1 (points)
  #   alpha_grid_fine: the same on a fine alpha2 grid (lines and bands)
  #   this.alpha3: alpha3 value to plot
  #   other arguments set the styling
  #
  # Returns:
  #   list of 2 plots: s, hs

  data = alpha_grid %>% filter(alpha3 == this.alpha3)
  data$alpha1 = factor(data$alpha1, levels = c(0, 0.5, 1))

  data.fine = alpha_grid_fine %>% filter(alpha3 == this.alpha3)
  data.fine$alpha1 = factor(data.fine$alpha1, levels = c(0, 0.5, 1))

  s.plot = data %>%
    ggplot(aes(x= alpha2, y = cumulative_s, color = alpha1)) +
    geom_hline(yintercept = 0, linewidth = linewidth, color = "darkgrey") +
    geom_ribbon(data = data.fine, aes(ymin = s_lower, ymax = s_upper, fill = alpha1),
                color = NA, alpha = ribbon_alpha, show.legend = F) +
    geom_line(data = data.fine, linewidth = linewidth) +
    geom_point(size = point_size) +
    coord_cartesian(ylim = c(-1, 1)) + scale_x_continuous(breaks = c(0.0, 0.5, 1.0)) +
    theme_minimal(base_size = font.size) +
    labs(color = TeX(r"(Mosquitofish importance ($\alpha_1$))"), x = TeX(r"(Damselfly importance ($\alpha_2$))"),
         y = TeX(r"(Drive homozygote fitness cost ($s$))"))  +
    theme(panel.border = element_rect(color = "black",
                                      fill = NA, linewidth = 1))

  # hs does not depend on alpha1
  hs.plot = data %>% filter(alpha1 == 0) %>%
    ggplot(aes(x= alpha2, y = cumulative_hs)) +
    geom_hline(yintercept = 0, linewidth = linewidth, color = "darkgrey") +
    geom_ribbon(data = data.fine %>% filter(alpha1 == 0), aes(ymin = hs_lower, ymax = hs_upper),
                fill = "black", color = NA, alpha = ribbon_alpha) +
    geom_line(data = data.fine %>% filter(alpha1 == 0), linewidth = linewidth, color = "black") +
    geom_point(size = point_size, color = "black") +
    coord_cartesian(ylim = c(-1, 1)) + scale_x_continuous(breaks = c(0.0, 0.5, 1.0)) +
    theme_minimal(base_size = font.size) +
    labs(x = TeX(r"(Damselfly importance ($\alpha_2$))"),
         y = TeX(r"(Drive heterozygote fitness cost ($hs$))"))  +
    theme(panel.border = element_rect(color = "black",
                                      fill = NA, linewidth = 1))


  if (add_title){
    s.plot = s.plot +  ggtitle(TeX(paste0(r"($\alpha_3$ = )", this.alpha3))) +
      theme(plot.title = element_text(hjust = 0.5))

    hs.plot = hs.plot + ggtitle(TeX(paste0(r"($\alpha_3$ = )", this.alpha3))) +
      theme(plot.title = element_text(hjust = 0.5))
  }

  if (remove_legend){
    s.plot = s.plot + theme(legend.position = "none")
    hs.plot = hs.plot + theme(legend.position = "none")
  }

  if (remove_y){
    s.plot = s.plot + theme(axis.title.y = element_blank())
    hs.plot = hs.plot + theme(axis.title.y = element_blank())
  }

  if (remove_x){
    s.plot = s.plot + theme(axis.title.x = element_blank())
    hs.plot = hs.plot + theme(axis.title.x = element_blank())
  }

  if (remove_gridlines){
    s.plot = s.plot + theme(panel.grid = element_blank())
    hs.plot = hs.plot + theme(panel.grid = element_blank())
  }

  s.plot = s.plot + theme(aspect.ratio = 1)
  hs.plot = hs.plot + theme(aspect.ratio = 1)

  return(list(s.plot = s.plot, hs.plot = hs.plot))
}
```

### 2 x 3 figure (rows for $s$ or $hs$, columns for $\alpha_3$)

``` r
build.figure = function(alpha_grid, alpha_grid_fine){
  # s on the top row, hs on the bottom row, alpha3 = 0, 0.5, 1 across columns

  f.size = 25

  alpha3.plots = list(
    lineplot.alpha(alpha_grid, alpha_grid_fine, this.alpha3 = 0, remove_legend = T, linewidth = 0.7*(25/20),
                   font.size = f.size, remove_gridlines = T, point_size = 3*25/20),
    lineplot.alpha(alpha_grid, alpha_grid_fine, this.alpha3 = 0.5, remove_legend = T, remove_y = T, linewidth = 0.7*(25/20),
                   font.size = f.size, remove_gridlines = T, point_size = 3*25/20),
    lineplot.alpha(alpha_grid, alpha_grid_fine, this.alpha3 = 1, remove_legend = F, remove_y = T, linewidth = 0.7*(25/20),
                   font.size = f.size, remove_gridlines = T, point_size = 3*25/20)
  )

  # alpha1 legend, placed in the upper half of the right margin
  legend = get_legend(
    alpha3.plots[[3]]$s.plot +
      theme(legend.position = "right")
  )
  legend.up = ggdraw() +
    draw_grob(legend, x = 0, y = 0.5, width = 1, height = 0.45)

  title = ggdraw() +
    draw_label(
      TeX(r"(Jumping spider importance ($\alpha_3$))"),
      size = f.size*1.1, vjust = 0
    ) +
    theme(plot.margin = margin(0, 0, 0, 0))

  # x-axis titles only on the bottom row, alpha3 titles only on the top row
  top.row = map(alpha3.plots, ~ .x$s.plot +
                  theme(legend.position = "none", plot.margin = margin(0, 0, 0, 0), axis.title.x = element_blank()))
  bottom.row = map(alpha3.plots, ~ .x$hs.plot +
                     theme(legend.position = "none", plot.margin = margin(0, 0, 0, 0), plot.title = element_blank()))

  plots6 = plot_grid(
    plotlist = c(top.row, bottom.row),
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

  return(full.combined6)
}

# Figure 4: first-encounter estimates
full.combined6 = build.figure(alpha_grid, alpha_grid_fine)

ggsave(plot = full.combined6, filename = here("figures/Fig4_cmb_s_hs_plot.pdf"), width = 25, height = 15)
ggsave(plot = full.combined6, filename = here("figures/Fig4_cmb_s_hs_plot.svg"), width = 25, height = 15)

# Supplementary Figure S2: pooled estimates
alpha_grid_pooled = make.alpha.grid(estimates.pooled, alphas)
alpha_grid_pooled_fine = make.alpha.grid(estimates.pooled, alphas, alpha2s = seq(0, 1, by = 0.02))
full.combined6.pooled = build.figure(alpha_grid_pooled, alpha_grid_pooled_fine)

ggsave(plot = full.combined6.pooled, filename = here("figures/FigS2_cmb_s_hs_plot_pooled.pdf"), width = 25, height = 15)
ggsave(plot = full.combined6.pooled, filename = here("figures/FigS2_cmb_s_hs_plot_pooled.svg"), width = 25, height = 15)
```

## Cluster bootstrap for damselflies and spiders

``` r
boot.logR = function(counts){
  # log R from one resample of predators (within each replicate for spiders),
  # or NA if a genotype has no survivors

  groups = if (all(is.na(counts$rep))) list(counts) else split(counts, counts$rep)

  resampled = map_dfr(groups, function(x){
    ids = unique(x$predator_uid)
    by.predator = split(x, x$predator_uid)
    pick = sample(ids, length(ids), replace = T)
    bind_rows(by.predator[pick])
  }) %>%
    filter(survivors > 0)

  if (sum(resampled$GM_alive) == 0 | sum(resampled$WT_alive) == 0){
    return(NA)
  }

  fit = glm(cbind(GM_alive, WT_alive) ~ 1,
            offset = log(GM_total/WT_total),
            family = binomial,
            data = resampled)
  return(coef(fit)[[1]])
}

set.seed(20260915)
B = 2000

boot.arms = tribble(
  ~predator,   ~experiment, ~i, ~genotype,
  "damselfly", "DD_vs_WT",  2,  "DD",
  "spider",    "DD_vs_WT",  3,  "DD",
  "damselfly", "DW_vs_WT",  2,  "DW",
  "spider",    "DW_vs_WT",  3,  "DW"
)

boot.draws = sapply(1:nrow(boot.arms), function(k){
  dat = select.window(counts %>% filter(predator == boot.arms$predator[k],
                                        experiment == boot.arms$experiment[k]), "first")
  replicate(B, boot.logR(dat))
})
colnames(boot.draws) = paste(boot.arms$predator, boot.arms$genotype, sep = "_")

# Relative survival
boot.arm.table = boot.arms %>%
  mutate(boot_lower = exp(apply(boot.draws, 2, quantile, 0.025, na.rm = T)),
         boot_upper = exp(apply(boot.draws, 2, quantile, 0.975, na.rm = T)),
         n_failed = colSums(is.na(boot.draws))) %>%
  left_join(estimates.first %>% select(i, genotype, R, R_lower, R_upper),
            by = c("i", "genotype"))
boot.arm.table
```

    ## # A tibble: 4 × 10
    ##   predator  experiment     i genotype boot_lower boot_upper n_failed     R
    ##   <chr>     <chr>      <dbl> <chr>         <dbl>      <dbl>    <dbl> <dbl>
    ## 1 damselfly DD_vs_WT       2 DD           0.392       0.585        0 0.487
    ## 2 spider    DD_vs_WT       3 DD           0.0615      0.168        0 0.116
    ## 3 damselfly DW_vs_WT       2 DW           0.687       0.944        0 0.810
    ## 4 spider    DW_vs_WT       3 DW           0.931       1.14         0 1.03 
    ## # ℹ 2 more variables: R_lower <dbl>, R_upper <dbl>

``` r
# Cumulative costs (alpha1 = 0)
boot.scen = expand.grid(alpha2 = alphas, alpha3 = alphas) %>% filter(alpha2 + alpha3 > 0) %>% arrange(alpha3, alpha2)
analytic.grid = alpha_grid %>% filter(alpha1 == 0)

boot.scen.table = pmap_dfr(boot.scen, function(alpha2, alpha3){
  this.alpha2 = alpha2
  this.alpha3 = alpha3
  s.boot = 1 - exp(alpha2*boot.draws[, "damselfly_DD"] + alpha3*boot.draws[, "spider_DD"])
  hs.boot = 1 - exp(alpha2*boot.draws[, "damselfly_DW"] + alpha3*boot.draws[, "spider_DW"])
  a = analytic.grid %>% filter(alpha2 == this.alpha2, alpha3 == this.alpha3)
  tibble(alpha2 = alpha2, alpha3 = alpha3,
         s = a$cumulative_s, s_lower = a$s_lower, s_upper = a$s_upper,
         s_boot_lower = quantile(s.boot, 0.025, na.rm = T), s_boot_upper = quantile(s.boot, 0.975, na.rm = T),
         hs = a$cumulative_hs, hs_lower = a$hs_lower, hs_upper = a$hs_upper,
         hs_boot_lower = quantile(hs.boot, 0.025, na.rm = T), hs_boot_upper = quantile(hs.boot, 0.975, na.rm = T))
})
boot.scen.table %>% mutate(across(where(is.double), ~ round(.x, 3)))
```

    ## # A tibble: 8 × 12
    ##   alpha2 alpha3     s s_lower s_upper s_boot_lower s_boot_upper     hs hs_lower
    ##    <dbl>  <dbl> <dbl>   <dbl>   <dbl>        <dbl>        <dbl>  <dbl>    <dbl>
    ## 1    0.5    0   0.302   0.222   0.374        0.235        0.374  0.1      0.02 
    ## 2    1      0   0.513   0.395   0.608        0.415        0.608  0.19     0.039
    ## 3    0      0.5 0.66    0.562   0.736        0.59         0.752 -0.013   -0.074
    ## 4    0.5    0.5 0.763   0.689   0.819        0.708        0.832  0.088   -0.008
    ## 5    1      0.5 0.834   0.772   0.88         0.784        0.887  0.179    0.019
    ## 6    0      1   0.884   0.808   0.93         0.832        0.938 -0.027   -0.154
    ## 7    0.5    1   0.919   0.865   0.952        0.882        0.958  0.076   -0.062
    ## 8    1      1   0.944   0.903   0.967        0.915        0.972  0.168   -0.015
    ## # ℹ 3 more variables: hs_upper <dbl>, hs_boot_lower <dbl>, hs_boot_upper <dbl>

## Supplementary tables

``` r
# Supplementary Table S3
fmt = function(x, digits){
  formatC(round(x, digits), format = "f", digits = digits)
}

fmt.ci = function(lower, upper, digits){
  paste0(fmt(lower, digits), " to ", fmt(upper, digits))
}

table.s3a = boot.arm.table %>%
  transmute(Experiment = paste0(ifelse(predator == "damselfly", "Damselfly", "Jumping spider"), ", ",
                                ifelse(genotype == "DD", "D/D", "D/W")),
            `Relative survival` = fmt(R, 2),
            `Analytic 95% CI` = fmt.ci(R_lower, R_upper, 2),
            `Bootstrap 95% CI` = fmt.ci(boot_lower, boot_upper, 2))
table.s3a
```

    ## # A tibble: 4 × 4
    ##   Experiment          `Relative survival` `Analytic 95% CI` `Bootstrap 95% CI`
    ##   <chr>               <chr>               <chr>             <chr>             
    ## 1 Damselfly, D/D      0.49                0.39 to 0.60      0.39 to 0.59      
    ## 2 Jumping spider, D/D 0.12                0.07 to 0.19      0.06 to 0.17      
    ## 3 Damselfly, D/W      0.81                0.68 to 0.96      0.69 to 0.94      
    ## 4 Jumping spider, D/W 1.03                0.91 to 1.15      0.93 to 1.14

``` r
write_excel_csv(table.s3a, here("output/Table_S3a.csv"))

table.s3b = boot.scen.table %>%
  transmute(`alpha2, alpha3` = paste0(alpha2, ", ", alpha3),
            s = fmt(s, 3),
            `s analytic` = fmt.ci(s_lower, s_upper, 3),
            `s bootstrap` = fmt.ci(s_boot_lower, s_boot_upper, 3),
            hs = fmt(hs, 3),
            `hs analytic` = fmt.ci(hs_lower, hs_upper, 3),
            `hs bootstrap` = fmt.ci(hs_boot_lower, hs_boot_upper, 3))
table.s3b
```

    ## # A tibble: 8 × 7
    ##   `alpha2, alpha3` s     `s analytic`   `s bootstrap`  hs     `hs analytic`  
    ##   <chr>            <chr> <chr>          <chr>          <chr>  <chr>          
    ## 1 0.5, 0           0.302 0.222 to 0.374 0.235 to 0.374 0.100  0.020 to 0.173 
    ## 2 1, 0             0.513 0.395 to 0.608 0.415 to 0.608 0.190  0.039 to 0.317 
    ## 3 0, 0.5           0.660 0.562 to 0.736 0.590 to 0.752 -0.013 -0.074 to 0.044
    ## 4 0.5, 0.5         0.763 0.689 to 0.819 0.708 to 0.832 0.088  -0.008 to 0.174
    ## 5 1, 0.5           0.834 0.772 to 0.880 0.784 to 0.887 0.179  0.019 to 0.312 
    ## 6 0, 1             0.884 0.808 to 0.930 0.832 to 0.938 -0.027 -0.154 to 0.086
    ## 7 0.5, 1           0.919 0.865 to 0.952 0.882 to 0.958 0.076  -0.062 to 0.195
    ## 8 1, 1             0.944 0.903 to 0.967 0.915 to 0.972 0.168  -0.015 to 0.318
    ## # ℹ 1 more variable: `hs bootstrap` <chr>

``` r
write_excel_csv(table.s3b, here("output/Table_S3b.csv"))
```

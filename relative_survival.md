Relative survival models & survival stats
================
2026-12-01

- [Load in packages](#load-in-packages)
- [Load in data](#load-in-data)
- [Functions for relative survival](#functions-for-relative-survival)
- [Functions for boxplots](#functions-for-boxplots)
- [Mosquitofish](#mosquitofish)
  - [Check survivorship in the control
    group](#check-survivorship-in-the-control-group)
  - [Check survivorship outside of
    control](#check-survivorship-outside-of-control)
  - [Fit relative survival model](#fit-relative-survival-model)
  - [Boxplot](#boxplot)
- [Damselfly nymph](#damselfly-nymph)
  - [Check survivorship in the control
    group](#check-survivorship-in-the-control-group-1)
  - [Check survivorship outside of control
    group](#check-survivorship-outside-of-control-group)
  - [Check nymphs that died or were not tested on every
    day](#check-nymphs-that-died-or-were-not-tested-on-every-day)
  - [Fit relative survival model](#fit-relative-survival-model-1)
  - [Boxplot](#boxplot-1)
- [Jumping spider](#jumping-spider)
  - [Check survivorship in the control
    group](#check-survivorship-in-the-control-group-2)
    - [Look into deaths in rep1 of the D/W
      experiment](#look-into-deaths-in-rep1-of-the-dw-experiment)
  - [Check survivorship outside of control
    group](#check-survivorship-outside-of-control-group-1)
  - [Check ungenotyped mosquitoes and shared spider
    identifiers](#check-ungenotyped-mosquitoes-and-shared-spider-identifiers)
  - [Fit relative survival model](#fit-relative-survival-model-2)
  - [Boxplot](#boxplot-2)
- [Supplementary figure](#supplementary-figure)
  - [Figure S1: relative survival by time
    point](#figure-s1-relative-survival-by-time-point)
- [Supplementary tables](#supplementary-tables)
  - [Table S1: trials recorded, excluded and
    analyzed](#table-s1-trials-recorded-excluded-and-analyzed)
  - [Table S2: survival in control
    arenas](#table-s2-survival-in-control-arenas)

## Load in packages

``` r
rm(list = ls())

packages = c("tidyverse", "clubSandwich", "here", "openxlsx", "patchwork")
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

fish = all.data %>% filter(predator == "fish")
nymph = all.data %>% filter(predator == "damselfly")
spider = all.data %>% filter(predator == "spider")
```

## Functions for relative survival

``` r
# trial.counts(), select.window() and fit.rel.surv()
source(here("R/relative_survival_functions.R"))

test.rel.surv = function(counts, group){
  # Wald test (HTZ) of equal R across levels of group ("time" or "rep"),
  # using the same model and CR2 variance as fit.rel.surv()

  counts = counts %>% filter(survivors > 0)
  counts$group = factor(counts[[group]])
  k = nlevels(counts$group)

  fit = glm(cbind(GM_alive, WT_alive) ~ 0 + group,
            offset = log(GM_total/WT_total),
            family = binomial,
            data = counts)
  V = vcovCR(fit, cluster = counts$predator_uid, type = "CR2")
  wald = Wald_test(fit, constraints = constrain_equal(1:k), vcov = V, test = "HTZ")

  return(tibble(factor = group, F = wald$Fstat, df_num = wald$df_num,
                df_denom = wald$df_denom, p = wald$p_val))
}

report.rel.surv = function(label, res){
  print(paste0(label, ": R = ", round(res$R, 2), " (95% CI ", round(res$R_lower, 2), " - ", round(res$R_upper, 2),
               "), p = ", signif(res$p, 2), ", d.f. = ", round(res$df, 1), ", ", res$n_predators, " predators, ",
               res$n_trials, " trials"))
}

pct.alive = function(dat){
  100*sum(dat$survived == "alive")/nrow(dat)
}
```

## Functions for boxplots

``` r
cage.summary = function(dat, ...){
  # proportion alive per predator, time point and genotype; ... adds grouping columns.
  # colony stays a factor: with ggplot2 3.4, position_jitterdodge() sets the jitter width from its levels
  dat %>%
    mutate(week.day = time, colony = as.factor(colony)) %>%
    group_by(predator_code, week.day, colony, ...) %>%
    summarise(alive = sum(survived == "alive"),
              dead = sum(survived == "dead"),
              .groups = "drop") %>%
    mutate(total = dead + alive,
           proportion_alive = alive/total)
}

survival.boxplot = function(agg, fill.values, fill.labels, x.title, y.title = "Proportion survived",
                            key.size = 1.4, text.size = 18, title.size = 21){
  ggplot(agg, aes(x = factor(week.day), y = proportion_alive, fill = colony)) +
    geom_boxplot(lwd = 1.5, outlier.shape = NA) +
    scale_fill_manual(values = fill.values, name = "Genotype:", labels = fill.labels) +
    coord_cartesian(ylim = c(0, 1)) +
    theme_classic() +
    theme(axis.title.y = element_text(vjust = +2), axis.text = element_text(size = 30, colour = "black"),
          axis.title = element_text(size = 35), legend.position = "top",
          legend.key.size = unit(key.size, "cm"),
          legend.text = element_text(size = text.size),
          legend.title = element_text(size = title.size, face = "bold"),
          plot.margin = unit(c(8, 1, 1, 2), "lines")) +
    geom_jitter(aes(group = colony), size = 5,
                position = position_jitterdodge(jitter.width = 0.3, dodge.width = 0.75, seed = 1)) +
    labs(y = y.title, x = x.title)
}

panel.pair = function(left, right){
  (left + labs(tag = "A")) + (right + labs(tag = "B")) &
    theme(plot.tag = element_text(size = 60), plot.tag.position = c(0.035, 1.13))
}

dd.colors = c("#DE8787", "#008080")
dd.labels = c("Drive homozygote", "Wild-type")
dw.colors = c("#FFA500", "#008080")
dw.labels = c("Drive heterozygote", "Wild-type")
```

## Mosquitofish

### Check survivorship in the control group

``` r
fish.controls = fish %>% filter(is_control)

print(paste0("Percent of larvae who survived in the control arena: ", pct.alive(fish.controls), "%"))
```

    ## [1] "Percent of larvae who survived in the control arena: 97.6%"

``` r
print(paste0("Percent of GM larvae who survived in the control arena: ", pct.alive(fish.controls %>% filter(colony == "GM")), "%"))
```

    ## [1] "Percent of GM larvae who survived in the control arena: 97.6%"

``` r
print(paste0("Percent of WT larvae who survived in the control arena: ", pct.alive(fish.controls %>% filter(colony == "WT")), "%"))
```

    ## [1] "Percent of WT larvae who survived in the control arena: 97.6%"

### Check survivorship outside of control

``` r
fish.pred = fish %>% filter(!is_control, survived != "natural_death")

print(paste0("Percent of larvae that survived when facing mosquitofish (with refugia): ", pct.alive(fish.pred %>% filter(time != 3)), "%"))
```

    ## [1] "Percent of larvae that survived when facing mosquitofish (with refugia): 27.7%"

``` r
# week 3 had no refugia and is excluded from the analyses
fish.no.refuge = fish.pred %>% filter(time == 3)

print(paste0("Percent of larvae that survived when facing mosquitofish (without refugia): ", pct.alive(fish.no.refuge), "%"))
```

    ## [1] "Percent of larvae that survived when facing mosquitofish (without refugia): 4%"

``` r
print(paste0("Without refugia: ", sum(fish.no.refuge$colony == "GM" & fish.no.refuge$survived == "alive"), " GM and ",
             sum(fish.no.refuge$colony == "WT" & fish.no.refuge$survived == "alive"), " WT survived, from ",
             n_distinct(fish.no.refuge$predator_code[fish.no.refuge$survived == "alive"]), " fish"))
```

    ## [1] "Without refugia: 4 GM and 6 WT survived, from 1 fish"

### Fit relative survival model

``` r
fish.counts = trial.counts(fish)

# Relative survival by week (weeks with refugia)
fish.by.week = fit.rel.surv(fish.counts %>% filter(time != 3), rhs = "0 + factor(time)") %>%
  mutate(time = as.numeric(str_extract(term, "[0-9]+$")))
fish.by.week
```

    ## # A tibble: 4 × 14
    ##   term              logR    SE    df     p     R R_lower R_upper       s s_lower
    ##   <chr>            <dbl> <dbl> <dbl> <dbl> <dbl>   <dbl>   <dbl>   <dbl>   <dbl>
    ## 1 factor(time…  5.49e- 1 0.360  2.22 0.255 1.73    0.421    7.11 -0.731    -6.11
    ## 2 factor(time…  4.65e- 2 0.239  2.57 0.860 1.05    0.453    2.42 -0.0476   -1.42
    ## 3 factor(time… -1.54e- 1 0.558  2.64 0.803 0.857   0.126    5.85  0.143    -4.85
    ## 4 factor(time…  9.59e-17 0.259  2.23 1     1       0.365    2.74  0        -1.74
    ## # ℹ 4 more variables: s_upper <dbl>, n_predators <int>, n_trials <int>,
    ## #   time <dbl>

``` r
# First encounter (week 1) and weeks 1-2
fish.first = fit.rel.surv(select.window(fish.counts, "first"))
fish.pooled = fit.rel.surv(select.window(fish.counts, "pooled"))

report.rel.surv("Mosquitofish, first encounter (week 1)", fish.first)
```

    ## [1] "Mosquitofish, first encounter (week 1): R = 1.73 (95% CI 0.42 - 7.11), p = 0.26, d.f. = 2.2, 5 predators, 5 trials"

``` r
report.rel.surv("Mosquitofish, weeks 1-2", fish.pooled)
```

    ## [1] "Mosquitofish, weeks 1-2: R = 1.31 (95% CI 0.73 - 2.33), p = 0.23, d.f. = 2.9, 5 predators, 9 trials"

``` r
# Test of equal R in weeks 1 and 2
fish.het = test.rel.surv(select.window(fish.counts, "pooled"), "time")
fish.het
```

    ## # A tibble: 1 × 5
    ##   factor     F df_num df_denom     p
    ##   <chr>  <dbl>  <int>    <dbl> <dbl>
    ## 1 time   0.938      1     2.79 0.409

### Boxplot

``` r
# Figure 1
fish.agg = cage.summary(fish.pred %>% filter(time != 3))

HoGM.fish = survival.boxplot(fish.agg, dd.colors, dd.labels, x.title = "Week",
                             key.size = 1.5, text.size = 20, title.size = 22)

ggsave(file = here("figures/Fig1_fishplot.pdf"), plot = HoGM.fish, width = 10, height = 10, family = "Helvetica")
ggsave(file = here("figures/Fig1_fishplot.svg"), plot = HoGM.fish, width = 10, height = 10)
```

## Damselfly nymph

### Check survivorship in the control group

``` r
# 100% overall implies 100% of each genotype
for (this.exp in c("DD_vs_WT", "DW_vs_WT")){
  print(paste0("Percent of larvae who survived in the control arena (", this.exp, "): ",
               pct.alive(nymph %>% filter(is_control, experiment == this.exp)), "%"))
}
```

    ## [1] "Percent of larvae who survived in the control arena (DD_vs_WT): 100%"
    ## [1] "Percent of larvae who survived in the control arena (DW_vs_WT): 100%"

### Check survivorship outside of control group

``` r
nymph.pred = nymph %>% filter(!is_control, status != "dead", survived != "natural_death")

for (this.exp in c("DD_vs_WT", "DW_vs_WT")){
  print(paste0("Percent of larvae that survived when facing damselfly nymph (", this.exp, "): ",
               pct.alive(nymph.pred %>% filter(experiment == this.exp)), "%"))
}
```

    ## [1] "Percent of larvae that survived when facing damselfly nymph (DD_vs_WT): 47.2286374133949%"
    ## [1] "Percent of larvae that survived when facing damselfly nymph (DW_vs_WT): 52.0963855421687%"

### Check nymphs that died or were not tested on every day

``` r
# only trials coded dead are excluded; nymphs with missing days have no status code
nymph %>% filter(!is_control) %>%
  group_by(experiment, predator_code) %>%
  summarize(days = paste(sort(unique(time)), collapse = ", "),
            found_dead = paste(unique(time[status == "dead"]), collapse = ", "),
            .groups = "drop") %>%
  filter(days != "1, 3, 5" | found_dead != "")
```

    ## # A tibble: 7 × 4
    ##   experiment predator_code days    found_dead
    ##   <chr>      <chr>         <chr>   <chr>     
    ## 1 DD_vs_WT   D8            1, 3, 5 "5"       
    ## 2 DW_vs_WT   E14           1       ""        
    ## 3 DW_vs_WT   E2            1, 3    ""        
    ## 4 DW_vs_WT   E22           1, 3    ""        
    ## 5 DW_vs_WT   E23           1       "1"       
    ## 6 DW_vs_WT   E7            1, 3, 5 "5"       
    ## 7 DW_vs_WT   E9            1       ""

### Fit relative survival model

``` r
nymph.counts = trial.counts(nymph)

# each experiment separately
nymph.results = map(c("DD_vs_WT", "DW_vs_WT"), function(this.exp){
  dat = nymph.counts %>% filter(experiment == this.exp)
  list(
    experiment = this.exp,
    by.time = fit.rel.surv(dat, rhs = "0 + factor(time)") %>%
      mutate(time = as.numeric(str_extract(term, "[0-9]+$"))),
    first = fit.rel.surv(select.window(dat, "first")),
    pooled = fit.rel.surv(select.window(dat, "pooled")),
    het = test.rel.surv(dat, "time")
  )
})
names(nymph.results) = c("DD_vs_WT", "DW_vs_WT")

for (res in nymph.results){
  report.rel.surv(paste0("Damselfly ", res$experiment, ", first encounter (day 1)"), res$first)
  report.rel.surv(paste0("Damselfly ", res$experiment, ", days 1, 3, 5"), res$pooled)
  print(paste0("Test of equal R across days: F = ", round(res$het$F, 2), " on ", res$het$df_num, " and ",
               round(res$het$df_denom, 1), " d.f., p = ", signif(res$het$p, 3)))
}
```

    ## [1] "Damselfly DD_vs_WT, first encounter (day 1): R = 0.49 (95% CI 0.39 - 0.6), p = 1e-06, d.f. = 19.9, 22 predators, 22 trials"
    ## [1] "Damselfly DD_vs_WT, days 1, 3, 5: R = 0.47 (95% CI 0.4 - 0.56), p = 1.2e-08, d.f. = 19.2, 22 predators, 65 trials"
    ## [1] "Test of equal R across days: F = 0.15 on 2 and 17.6 d.f., p = 0.861"
    ## [1] "Damselfly DW_vs_WT, first encounter (day 1): R = 0.81 (95% CI 0.68 - 0.96), p = 0.019, d.f. = 18, 20 predators, 20 trials"
    ## [1] "Damselfly DW_vs_WT, days 1, 3, 5: R = 0.82 (95% CI 0.71 - 0.94), p = 0.0067, d.f. = 17.8, 20 predators, 53 trials"
    ## [1] "Test of equal R across days: F = 0.15 on 2 and 15 d.f., p = 0.86"

### Boxplot

``` r
# Figure 2
nymph.agg = cage.summary(nymph.pred, zyg)

nymph.HoGM = survival.boxplot(nymph.agg %>% filter(zyg == "homo"), dd.colors, dd.labels, x.title = "Day")
nymph.HeGM = survival.boxplot(nymph.agg %>% filter(zyg == "hemi"), dw.colors, dw.labels, x.title = "Day", y.title = "")

both_dam = panel.pair(nymph.HoGM, nymph.HeGM)

ggsave(file = here("figures/Fig2_both_dam.pdf"), plot = both_dam, width = 20, height = 10, device = cairo_pdf, family = "Helvetica")
ggsave(file = here("figures/Fig2_both_dam.svg"), plot = both_dam, width = 20, height = 10)
```

## Jumping spider

### Check survivorship in the control group

``` r
spider.controls = spider %>% filter(is_control, status != "hole in cage")

# 100% overall implies 100% of each genotype
for (this.exp in c("DD_vs_WT", "DW_vs_WT")){
  for (this.rep in c("R1", "R2")){
    print(paste0("Percent of mosquitoes that survived in the control arena (", this.exp, ", ", this.rep, "): ",
                 pct.alive(spider.controls %>% filter(experiment == this.exp, rep == this.rep)), "%"))
  }
}
```

    ## [1] "Percent of mosquitoes that survived in the control arena (DD_vs_WT, R1): 100%"
    ## [1] "Percent of mosquitoes that survived in the control arena (DD_vs_WT, R2): 100%"
    ## [1] "Percent of mosquitoes that survived in the control arena (DW_vs_WT, R1): 89.010989010989%"
    ## [1] "Percent of mosquitoes that survived in the control arena (DW_vs_WT, R2): 100%"

#### Look into deaths in rep1 of the D/W experiment

``` r
# week 3 of D/W replicate one is excluded
dw.rep1.controls = spider.controls %>% filter(experiment == "DW_vs_WT", rep == "R1")
dw.rep1.deaths = dw.rep1.controls %>% filter(survived == "natural_death")

print(paste0("Deaths in control of DW experiment, replicate 1, in week 3: ",
             sum(dw.rep1.deaths$time == 3), "/", nrow(dw.rep1.deaths)))
```

    ## [1] "Deaths in control of DW experiment, replicate 1, in week 3: 8/10"

``` r
week3 = dw.rep1.controls %>% filter(time == 3)
print(paste0("Mortality rate in DW experiment, replicate 1 week 3 = ", 100*sum(week3$survived != "alive")/nrow(week3), "%"))
```

    ## [1] "Mortality rate in DW experiment, replicate 1 week 3 = 26.6666666666667%"

``` r
# remaining deaths: test for a 50/50 split
deaths.no.wk3 = dw.rep1.deaths %>% filter(time != 3)
num.wt = sum(deaths.no.wk3$colony == "WT")
num.total = nrow(deaths.no.wk3)
results.no3 = binom.test(num.wt, num.total)
print(paste0("Deaths in control of DW experiment, replicate 1 that were WT when week 3 is excluded: ",
             num.wt, "/", num.total, ", p-value = ", results.no3$p.value))
```

    ## [1] "Deaths in control of DW experiment, replicate 1 that were WT when week 3 is excluded: 2/2, p-value = 0.5"

``` r
# week 3 natural deaths by genotype, for the Table S2 footnote
spider %>% filter(experiment == "DW_vs_WT", rep == "R1", time == 3, survived == "natural_death") %>%
  mutate(arena = ifelse(is_control, "control", "predator"),
         colony = ifelse(is.na(colony), "not genotyped", colony)) %>%
  count(arena, status, colony)
```

    ## # A tibble: 7 × 4
    ##   arena    status colony            n
    ##   <chr>    <chr>  <chr>         <int>
    ## 1 control  ""     GM                1
    ## 2 control  ""     WT                6
    ## 3 control  ""     not genotyped     1
    ## 4 predator ""     GM                1
    ## 5 predator ""     WT               13
    ## 6 predator ""     not genotyped     1
    ## 7 predator "dead" not genotyped     2

### Check survivorship outside of control group

``` r
spider.pred = spider %>%
  filter(!is_control, !(status %in% c("hole in cage", "moult", "dead")), !is.na(colony),
         survived != "natural_death", !(experiment == "DW_vs_WT" & rep == "R1" & time == 3))

for (this.exp in c("DD_vs_WT", "DW_vs_WT")){
  for (this.rep in c("R1", "R2")){
    print(paste0("Percent of mosquitoes that survived when facing jumping spider (", this.exp, ", ", this.rep, "): ",
                 pct.alive(spider.pred %>% filter(experiment == this.exp, rep == this.rep)), "%"))
  }
}
```

    ## [1] "Percent of mosquitoes that survived when facing jumping spider (DD_vs_WT, R1): 32.25%"
    ## [1] "Percent of mosquitoes that survived when facing jumping spider (DD_vs_WT, R2): 29.9751243781095%"
    ## [1] "Percent of mosquitoes that survived when facing jumping spider (DW_vs_WT, R1): 85.609756097561%"
    ## [1] "Percent of mosquitoes that survived when facing jumping spider (DW_vs_WT, R2): 50.4545454545455%"

### Check ungenotyped mosquitoes and shared spider identifiers

``` r
# Supplementary Methods S1: survivors of unknown genotype, each paired with one consumed mosquito
spider %>% filter(!is_control) %>%
  group_by(predator_uid, time) %>%
  filter(any(!is.na(colony))) %>%
  summarize(survivors = sum(is.na(colony) & survived == "alive", na.rm = T),
            consumed = sum(is.na(colony) & survived == "dead", na.rm = T),
            .groups = "drop") %>%
  filter(survivors > 0) %>%
  summarize(survivors = sum(survivors), consumed = sum(consumed))
```

    ## # A tibble: 1 × 2
    ##   survivors consumed
    ##       <int>    <int>
    ## 1         9        9

``` r
# Supplementary Methods S1: spider codes shared by D/D replicate two and D/W replicate one
intersect(spider %>% filter(!is_control, experiment == "DD_vs_WT", rep == "R2") %>% pull(predator_code),
          spider %>% filter(!is_control, experiment == "DW_vs_WT", rep == "R1") %>% pull(predator_code))
```

    ## [1] "S1.2"  "S1.1"  "S1.4"  "S1.6"  "S1.7"  "S1.8"  "S1.12"

### Fit relative survival model

``` r
spider.counts = trial.counts(spider)

# each experiment separately
spider.results = map(c("DD_vs_WT", "DW_vs_WT"), function(this.exp){
  dat = select.window(spider.counts %>% filter(experiment == this.exp), "pooled")
  list(
    experiment = this.exp,
    by.time = fit.rel.surv(dat, rhs = "0 + factor(time)") %>%
      mutate(time = as.numeric(str_extract(term, "[0-9]+$"))),
    first = fit.rel.surv(select.window(dat, "first")),
    pooled = fit.rel.surv(dat),
    het = bind_rows(test.rel.surv(dat, "time"), test.rel.surv(dat, "rep"))
  )
})
names(spider.results) = c("DD_vs_WT", "DW_vs_WT")

for (res in spider.results){
  report.rel.surv(paste0("Spider ", res$experiment, ", first encounter (week 1)"), res$first)
  report.rel.surv(paste0("Spider ", res$experiment, ", all weeks"), res$pooled)
  print(res$het)
}
```

    ## [1] "Spider DD_vs_WT, first encounter (week 1): R = 0.12 (95% CI 0.07 - 0.19), p = 3e-07, d.f. = 14, 17 predators, 17 trials"
    ## [1] "Spider DD_vs_WT, all weeks: R = 0.14 (95% CI 0.1 - 0.21), p = 6.6e-08, d.f. = 12.7, 17 predators, 45 trials"
    ## # A tibble: 2 × 5
    ##   factor     F df_num df_denom     p
    ##   <chr>  <dbl>  <int>    <dbl> <dbl>
    ## 1 time   0.659      2    10.8  0.537
    ## 2 rep    0.780      1     9.92 0.398
    ## [1] "Spider DW_vs_WT, first encounter (week 1): R = 1.03 (95% CI 0.91 - 1.15), p = 0.63, d.f. = 12.2, 15 predators, 15 trials"
    ## [1] "Spider DW_vs_WT, all weeks: R = 1.09 (95% CI 0.98 - 1.22), p = 0.1, d.f. = 12.8, 16 predators, 36 trials"
    ## # A tibble: 2 × 5
    ##   factor     F df_num df_denom     p
    ##   <chr>  <dbl>  <int>    <dbl> <dbl>
    ## 1 time   0.888      2     9.75 0.442
    ## 2 rep    2.27       1    11.9  0.158

### Boxplot

``` r
# Figure 3
spider.agg = cage.summary(spider.pred, zyg, rep)

spider_HoGM = survival.boxplot(spider.agg %>% filter(zyg == "homo"), dd.colors, dd.labels, x.title = "Week")
spider_HeGM = survival.boxplot(spider.agg %>% filter(zyg == "hetero"), dw.colors, dw.labels, x.title = "Week", y.title = "")

both_spider = panel.pair(spider_HoGM, spider_HeGM)

ggsave(file = here("figures/Fig3_JS_bothplot.pdf"), plot = both_spider, width = 20, height = 10, device = cairo_pdf, family = "Helvetica")
ggsave(file = here("figures/Fig3_JS_bothplot.svg"), plot = both_spider, width = 20, height = 10)
```

## Supplementary figure

### Figure S1: relative survival by time point

``` r
# time = 99 places the pooled estimate below the time points
forest.data = bind_rows(
  fish.by.week %>% mutate(predator = "Mosquitofish", experiment = "DD_vs_WT", label = paste("Week", time)),
  fish.pooled %>% mutate(predator = "Mosquitofish", experiment = "DD_vs_WT", label = "Weeks 1-2", time = 99),
  map_dfr(nymph.results, function(res){
    bind_rows(res$by.time %>% mutate(label = paste("Day", time)),
              res$pooled %>% mutate(label = "Pooled", time = 99)) %>%
      mutate(predator = "Damselfly nymph", experiment = res$experiment)
  }),
  map_dfr(spider.results, function(res){
    bind_rows(res$by.time %>% mutate(label = paste("Week", time)),
              res$pooled %>% mutate(label = "Pooled", time = 99)) %>%
      mutate(predator = "Jumping spider", experiment = res$experiment)
  })
) %>%
  mutate(genotype = factor(ifelse(experiment == "DD_vs_WT", "Drive homozygote", "Drive heterozygote"),
                           levels = c("Drive homozygote", "Drive heterozygote")),
         is_pooled = time == 99)

forest.plot = function(data, this.predator, y.title = ""){
  # one panel of Figure S1
  data %>% filter(predator == this.predator) %>%
    mutate(label = reorder(label, -time)) %>%
    ggplot(aes(x = R, y = label, color = genotype)) +
    geom_vline(xintercept = 1, linewidth = 1.5, color = "darkgrey") +
    geom_errorbar(aes(xmin = R_lower, xmax = R_upper), width = 0.3, linewidth = 1.5,
                  orientation = "y", position = position_dodge(width = 0.6)) +
    geom_point(data = ~ filter(.x, !is_pooled), size = 7, position = position_dodge(width = 0.6)) +
    geom_point(data = ~ filter(.x, is_pooled), aes(fill = genotype), shape = 23, size = 10, stroke = 1.5,
               color = "black", position = position_dodge(width = 0.6), show.legend = F) +
    scale_color_manual(values = c("Drive homozygote" = "#DE8787", "Drive heterozygote" = "#FFA500"),
                       name = "Genotype:", drop = F) +
    scale_fill_manual(values = c("Drive homozygote" = "#DE8787", "Drive heterozygote" = "#FFA500"), drop = F) +
    scale_x_log10() +
    theme_classic() +
    theme(axis.text = element_text(size = 30, colour = "black"), axis.title = element_text(size = 35),
          plot.title = element_text(size = 35, hjust = 0.5),
          legend.position = "top", legend.key.size = unit(1.4, "cm"),
          legend.text = element_text(size = 18),
          legend.title = element_text(size = 21, face = "bold")) +
    labs(x = "Relative survival", y = y.title, title = this.predator)
}

forest.all = forest.plot(forest.data, "Mosquitofish") +
  forest.plot(forest.data, "Damselfly nymph") +
  forest.plot(forest.data, "Jumping spider") +
  plot_layout(guides = "collect") & theme(legend.position = "top")

ggsave(file = here("figures/FigS1_relative_survival_by_time.pdf"), plot = forest.all, width = 30, height = 11, device = cairo_pdf, family = "Helvetica")
ggsave(file = here("figures/FigS1_relative_survival_by_time.svg"), plot = forest.all, width = 30, height = 11)
```

## Supplementary tables

### Table S1: trials recorded, excluded and analyzed

``` r
trial.status = all.data %>%
  filter(!is_control) %>%
  group_by(predator, experiment, rep, predator_uid, time) %>%
  summarize(status = first(status),
            natural_deaths = sum(survived == "natural_death", na.rm = T),
            ungenotyped_survivors = sum(is.na(colony) & survived == "alive", na.rm = T),
            .groups = "drop") %>%
  mutate(excluded_week = (predator == "fish" & time == 3) |
           (predator == "spider" & experiment == "DW_vs_WT" & rep == "R1" & time == 3))

# trials with survivors, per window
analyzed = function(window){
  select.window(trial.counts(all.data), window) %>%
    filter(survivors > 0) %>%
    count(predator, experiment, rep, name = window)
}

table.s1 = trial.status %>%
  group_by(predator, experiment, rep) %>%
  summarize(Predators = n_distinct(predator_uid),
            Trials = n(),
            Died = sum(status == "dead"),
            Molted = sum(status == "moult"),
            Cage = sum(status == "hole in cage"),
            `Week 3` = sum(excluded_week & status == ""),
            `Natural deaths` = sum(natural_deaths[status == "" & !excluded_week]),
            Ungenotyped = sum(ungenotyped_survivors[status == "" & !excluded_week]),
            .groups = "drop") %>%
  left_join(analyzed("first"), by = c("predator", "experiment", "rep")) %>%
  left_join(analyzed("pooled"), by = c("predator", "experiment", "rep")) %>%
  arrange(factor(predator, levels = c("fish", "damselfly", "spider")), experiment, rep) %>%
  mutate(Experiment = paste0(recode(predator, fish = "Mosquitofish", damselfly = "Damselfly", spider = "Jumping spider"),
                             ", ", ifelse(experiment == "DD_vs_WT", "D/D", "D/W"),
                             ifelse(is.na(rep), "", ifelse(rep == "R1", ", replicate one", ", replicate two"))),
         Analyzed = paste0(first, "; ", pooled)) %>%
  select(Experiment, Predators, Trials, Died, Molted, Cage, `Week 3`, `Natural deaths`, Ungenotyped, Analyzed)
table.s1
```

    ## # A tibble: 7 × 10
    ##   Experiment       Predators Trials  Died Molted  Cage `Week 3` `Natural deaths`
    ##   <chr>                <int>  <int> <int>  <int> <int>    <int>            <int>
    ## 1 Mosquitofish, D…         5     25     0      0     0        5                0
    ## 2 Damselfly, D/D          22     66     1      0     0        0                2
    ## 3 Damselfly, D/W          21     55     2      0     0        0               45
    ## 4 Jumping spider,…         7     21     1      0     0        0                0
    ## 5 Jumping spider,…        10     30     0      3     0        0                0
    ## 6 Jumping spider,…         7     21     2      0     0        5                0
    ## 7 Jumping spider,…        10     26     2      1     1        0                0
    ## # ℹ 2 more variables: Ungenotyped <int>, Analyzed <chr>

``` r
write_excel_csv(table.s1, here("output/Table_S1.csv"))
```

### Table S2: survival in control arenas

``` r
control.rows = all.data %>% filter(is_control)

table.s2 = bind_rows(
  control.rows %>% mutate(Weeks = "All"),
  control.rows %>% filter(predator == "spider", experiment == "DW_vs_WT", rep == "R1") %>%
    mutate(Weeks = ifelse(time == 3, "Week 3", "Weeks 1 and 2"))
) %>%
  group_by(predator, experiment, rep, Weeks) %>%
  summarize(`Arenas damaged` = n_distinct(time[status == "hole in cage"]),
            Mosquitoes = sum(status != "hole in cage"),
            Survived = sum(survived[status != "hole in cage"] == "alive", na.rm = T),
            .groups = "drop") %>%
  mutate(`Survival (%)` = sprintf("%.1f", 100*Survived/Mosquitoes),
         Experiment = paste0(recode(predator, fish = "Mosquitofish", damselfly = "Damselfly", spider = "Jumping spider"),
                             ", ", ifelse(experiment == "DD_vs_WT", "D/D", "D/W"),
                             ifelse(is.na(rep), "", ifelse(rep == "R1", ", replicate one", ", replicate two")))) %>%
  arrange(factor(predator, levels = c("fish", "damselfly", "spider")), experiment, rep,
          factor(Weeks, levels = c("All", "Week 3", "Weeks 1 and 2"))) %>%
  select(Experiment, Weeks, `Arenas damaged`, Mosquitoes, Survived, `Survival (%)`)
table.s2
```

    ## # A tibble: 9 × 6
    ##   Experiment           Weeks `Arenas damaged` Mosquitoes Survived `Survival (%)`
    ##   <chr>                <chr>            <int>      <int>    <int> <chr>         
    ## 1 Mosquitofish, D/D    All                  0        250      244 97.6          
    ## 2 Damselfly, D/D       All                  0        120      120 100.0         
    ## 3 Damselfly, D/W       All                  0        120      120 100.0         
    ## 4 Jumping spider, D/D… All                  1         40       40 100.0         
    ## 5 Jumping spider, D/D… All                  0         90       90 100.0         
    ## 6 Jumping spider, D/W… All                  0         91       81 89.0          
    ## 7 Jumping spider, D/W… Week…                0         30       22 73.3          
    ## 8 Jumping spider, D/W… Week…                0         61       59 96.7          
    ## 9 Jumping spider, D/W… All                  0         91       91 100.0

``` r
write_excel_csv(table.s2, here("output/Table_S2.csv"))

# damaged control arena, not in the totals
control.rows %>% filter(status == "hole in cage") %>%
  count(predator, experiment, rep, time, survived)
```

    ## # A tibble: 2 × 6
    ##   predator experiment rep    time survived     n
    ##   <chr>    <chr>      <chr> <dbl> <chr>    <int>
    ## 1 spider   DD_vs_WT   R1        1 alive       17
    ## 2 spider   DD_vs_WT   R1        1 <NA>         3

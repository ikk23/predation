GLMM fitting & survival stats
================
2026-08-31

- [Load in packages](#load-in-packages)
- [Load in data](#load-in-data)
- [Mosquitofish](#mosquitofish)
  - [Check survivorship in the control
    group](#check-survivorship-in-the-control-group)
  - [Check survivorship outside of
    control](#check-survivorship-outside-of-control)
    - [With refugia](#with-refugia)
    - [Without refugia](#without-refugia)
  - [Fit GLMM](#fit-glmm)
  - [Boxplot](#boxplot)
- [Damselfly nymph](#damselfly-nymph)
  - [Check survivorship in the control
    group](#check-survivorship-in-the-control-group-1)
  - [Check survivorship outside of control
    group](#check-survivorship-outside-of-control-group)
  - [Fit GLMM](#fit-glmm-1)
  - [Boxplot](#boxplot-1)
- [Jumping spider](#jumping-spider)
  - [Check survivorship in the control
    group](#check-survivorship-in-the-control-group-2)
    - [Look into deaths in rep1 of the D/W
      experiment](#look-into-deaths-in-rep1-of-the-dw-experiment)
  - [Check survivorship outside of control
    group](#check-survivorship-outside-of-control-group-1)
  - [Fit GLMM](#fit-glmm-2)
  - [Boxplot](#boxplot-2)

## Load in packages

``` r
# clear environment
rm(list = ls())

# install pkgs if necessary
packages = c("tidyverse", "lme4","buildmer","here", "openxlsx", "emmeans", "patchwork") 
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
    ##  [1] "lme4"      "Matrix"    "lubridate" "forcats"   "stringr"   "dplyr"    
    ##  [7] "purrr"     "readr"     "tidyr"     "tibble"    "ggplot2"   "tidyverse"
    ## [13] "stats"     "graphics"  "grDevices" "utils"     "datasets"  "methods"  
    ## [19] "base"     
    ## 
    ## [[3]]
    ##  [1] "buildmer"  "lme4"      "Matrix"    "lubridate" "forcats"   "stringr"  
    ##  [7] "dplyr"     "purrr"     "readr"     "tidyr"     "tibble"    "ggplot2"  
    ## [13] "tidyverse" "stats"     "graphics"  "grDevices" "utils"     "datasets" 
    ## [19] "methods"   "base"     
    ## 
    ## [[4]]
    ##  [1] "here"      "buildmer"  "lme4"      "Matrix"    "lubridate" "forcats"  
    ##  [7] "stringr"   "dplyr"     "purrr"     "readr"     "tidyr"     "tibble"   
    ## [13] "ggplot2"   "tidyverse" "stats"     "graphics"  "grDevices" "utils"    
    ## [19] "datasets"  "methods"   "base"     
    ## 
    ## [[5]]
    ##  [1] "openxlsx"  "here"      "buildmer"  "lme4"      "Matrix"    "lubridate"
    ##  [7] "forcats"   "stringr"   "dplyr"     "purrr"     "readr"     "tidyr"    
    ## [13] "tibble"    "ggplot2"   "tidyverse" "stats"     "graphics"  "grDevices"
    ## [19] "utils"     "datasets"  "methods"   "base"     
    ## 
    ## [[6]]
    ##  [1] "emmeans"   "openxlsx"  "here"      "buildmer"  "lme4"      "Matrix"   
    ##  [7] "lubridate" "forcats"   "stringr"   "dplyr"     "purrr"     "readr"    
    ## [13] "tidyr"     "tibble"    "ggplot2"   "tidyverse" "stats"     "graphics" 
    ## [19] "grDevices" "utils"     "datasets"  "methods"   "base"     
    ## 
    ## [[7]]
    ##  [1] "patchwork" "emmeans"   "openxlsx"  "here"      "buildmer"  "lme4"     
    ##  [7] "Matrix"    "lubridate" "forcats"   "stringr"   "dplyr"     "purrr"    
    ## [13] "readr"     "tidyr"     "tibble"    "ggplot2"   "tidyverse" "stats"    
    ## [19] "graphics"  "grDevices" "utils"     "datasets"  "methods"   "base"

## Load in data

``` r
all.data = read.xlsx(here("data/dataset_allpred.xlsx")) %>% as_tibble()

# Separate by predator
fish = all.data %>% filter(predator == "fish")
nymph = all.data %>% filter(predator == "damselfly")
spider = all.data %>% filter(predator == "spider")
```

## Mosquitofish

### Check survivorship in the control group

``` r
fish.controls = fish %>% filter(predator_code == "control") %>%
  group_by(colony) %>%
  summarize(num_survive = sum(survived == "alive"),
            num_dead = sum(survived != "alive"))  %>%
  pivot_wider(
    names_from = colony,
    values_from = c(num_survive, num_dead),
    names_glue = "{colony}_{.value}"
  ) %>%
  mutate(
    GM_total = GM_num_survive + GM_num_dead,
    WT_total = WT_num_survive + WT_num_dead,
    total_alive = GM_num_survive + WT_num_survive,
    total_dead = GM_num_dead + WT_num_dead,
    total_mosq = total_alive + total_dead
  )

print(paste0("Percent of larvae who survived in the control arena: ", fish.controls$total_alive*100/fish.controls$total_mosq,"%"))
```

    ## [1] "Percent of larvae who survived in the control arena: 97.6%"

``` r
print(paste0("Percent of GM larvae who survived in the control arena: ", fish.controls$GM_num_survive*100/fish.controls$GM_total,"%"))
```

    ## [1] "Percent of GM larvae who survived in the control arena: 97.6%"

``` r
print(paste0("Percent of WT larvae who survived in the control arena: ", fish.controls$WT_num_survive*100/fish.controls$WT_total,"%"))
```

    ## [1] "Percent of WT larvae who survived in the control arena: 97.6%"

### Check survivorship outside of control

#### With refugia

``` r
fish.pred = fish %>% filter(predator_code != "control", `week/day` != 3, survived != "natural_death") %>%
  group_by(colony) %>%
  summarize(num_survive = sum(survived == "alive"),
            num_dead = sum(survived != "alive"))  %>%
  pivot_wider(
    names_from = colony,
    values_from = c(num_survive, num_dead),
    names_glue = "{colony}_{.value}"
  ) %>%
  mutate(
    GM_total = GM_num_survive + GM_num_dead,
    WT_total = WT_num_survive + WT_num_dead,
    total_alive = GM_num_survive + WT_num_survive,
    total_dead = GM_num_dead + WT_num_dead,
    total_mosq = total_alive + total_dead
  )

print(paste0("Percent of larvae that survived when facing mosquitofish (with refugia): ", fish.pred$total_alive*100/fish.pred$total_mosq, "%"))
```

    ## [1] "Percent of larvae that survived when facing mosquitofish (with refugia): 27.7%"

#### Without refugia

``` r
fish.pred.no.refuge = fish %>% filter(predator_code != "control", `week/day` == 3, survived != "natural_death") %>%
  group_by(colony) %>%
  summarize(num_survive = sum(survived == "alive"),
            num_dead = sum(survived != "alive"))  %>%
  pivot_wider(
    names_from = colony,
    values_from = c(num_survive, num_dead),
    names_glue = "{colony}_{.value}"
  ) %>%
  mutate(
    GM_total = GM_num_survive + GM_num_dead,
    WT_total = WT_num_survive + WT_num_dead,
    total_alive = GM_num_survive + WT_num_survive,
    total_dead = GM_num_dead + WT_num_dead,
    total_mosq = total_alive + total_dead
  )

print(paste0("Percent of larvae that survived when facing mosquitofish (without refugia): ", fish.pred.no.refuge$total_alive/fish.pred.no.refuge$total_mosq))
```

    ## [1] "Percent of larvae that survived when facing mosquitofish (without refugia): 0.04"

### Fit GLMM

``` r
fish.pred = fish %>% filter(predator_code != "control", `week/day` != 3, survived != "natural_death") %>%
  group_by(colony, predator_code, `week/day`) %>%
  summarise(alive = sum(survived == "alive"),
            dead = sum(survived == "dead"),
            .groups = "drop") %>%
  mutate(total = dead + alive)

# Make wild-type the baseline colony
fish.pred$colony = factor(fish.pred$colony, levels = c("WT", "GM"))

# Center at week 0
fish.pred$week = fish.pred$`week/day` - 1


# Start with all fixed effects & their pairwise interactions and the random effect
best_GLMM.fish = buildmer(
  formula = cbind(alive, dead) ~ colony + week + week*colony + (1|predator_code) ,
  data = fish.pred, 
  family = binomial,
  buildmer = buildmerControl(
    crit = "BIC",            
    direction = "backward", quiet = T 
  )
)

# View the optimal selected model 
summary(best_GLMM.fish)
```

    ## Generalized linear mixed model fit by maximum likelihood (Laplace
    ##   Approximation) (p-values based on Wald z-scores) [glmerMod]
    ##  Family: binomial  ( logit )
    ## Formula: 
    ## cbind(alive, dead) ~ colony + week + week * colony + (1 | predator_code)
    ##    Data: fish.pred
    ## 
    ##       AIC       BIC    logLik -2*log(L)  df.resid 
    ##     278.5     286.9    -134.2     268.5        35 
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -3.8056 -1.1033  0.0819  1.1141  3.9353 
    ## 
    ## Random effects:
    ##  Groups        Name        Variance Std.Dev.
    ##  predator_code (Intercept) 0.8961   0.9466  
    ## Number of obs: 40, groups:  predator_code, 5
    ## 
    ## Fixed effects:
    ##                Estimate Std. Error   z value Pr(>|z|) Pr(>|t|)   
    ## (Intercept)   -1.270373   0.460561 -2.758320    0.006  0.00581 **
    ## colonyGM       0.587262   0.242874  2.417965    0.016  0.01561 * 
    ## week           0.009645   0.069308  0.139159    0.889  0.88932   
    ## colonyGM:week -0.201219   0.097204 -2.070061    0.038  0.03845 * 
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) clnyGM week  
    ## colonyGM    -0.285              
    ## week        -0.302  0.573       
    ## colonyGM:wk  0.219 -0.776 -0.713

``` r
# CIs
fish.CI = as.data.frame(summary(best_GLMM.fish)$coefficients) %>%
  tibble::rownames_to_column("term") %>%
  dplyr::rename(
    beta = Estimate,
    SE = `Std. Error`,
    z = `z value`,
    p = `Pr(>|z|)`
  ) %>% dplyr::select(term, beta, SE, z, p) %>%
  dplyr::mutate(
    exp_beta = exp(beta),
    CI_lower = exp(beta - 1.96 * SE),
    CI_upper = exp(beta + 1.96 * SE)
  )

fish.CI
```

    ##            term         beta         SE          z           p  exp_beta
    ## 1   (Intercept) -1.270373434 0.46056065 -2.7583195 0.005809937 0.2807268
    ## 2      colonyGM  0.587261907 0.24287445  2.4179649 0.015607580 1.7990557
    ## 3          week  0.009644866 0.06930807  0.1391593 0.889324232 1.0096915
    ## 4 colonyGM:week -0.201218522 0.09720414 -2.0700612 0.038446611 0.8177337
    ##    CI_lower  CI_upper
    ## 1 0.1138274 0.6923425
    ## 2 1.1176497 2.8958997
    ## 3 0.8814395 1.1566046
    ## 4 0.6758807 0.9893586

### Boxplot

``` r
fish2 = fish

fish2$predator <- as.factor(fish2$predator)
fish2$predator_code <- as.factor(fish2$predator_code)
fish2$week.day <- as.factor(fish2$`week/day`)
fish2$colony <- as.factor(fish2$colony)
fish2$zyg <- as.factor(fish2$zyg)
fish2$survived <- as.factor(fish2$survived)
fish2$mosquito_ID <- as.factor(fish2$mosquito_ID)
fish2$rep <- as.factor(fish2$rep)
fish2$predator_status <- as.factor(fish2$predator_status)
fish2$notes <- as.factor(fish2$notes)

#filter
fish.fin <- fish2 %>%
  filter(
    predator_code != "control",
    is.na(notes) | notes != "No plants or gravel",
    is.na(survived) | survived != "natural_death"
  )

# Make a summary per cage
fish.agg_data <- fish.fin %>%
  group_by(predator_code, week.day, colony) %>%
  summarise(alive = sum(survived == "alive"),
            dead = sum(survived == "dead"),
            .groups = "drop") %>%
  mutate(total = dead + alive)  %>%
  mutate(proportion_alive = alive/total)


HoGM.fish <- ggplot(fish.agg_data, aes(x =  factor(week.day), y = proportion_alive, fill = colony)) + 
  geom_boxplot(lwd = 1.5, outlier.shape = NA) +
  scale_fill_manual(values=c("#DE8787", "#008080"), name = "Genotype:",
                    labels = c("Drive homozygote", "Wild-type")) +
  coord_cartesian(ylim=c(0,1)) +
  theme_classic() +
  theme(axis.title.y = element_text(vjust = +2), axis.text = element_text(size = 30), 
        axis.title = element_text(size = 35), legend.position = "top",
        legend.key.size = unit(1.5, "cm"),
        legend.text = element_text(size = 20),
        legend.title = element_text(size = 22, face = "bold"),
        plot.margin = unit(c(8, 1, 1, 2), "lines")) +
  geom_jitter(
    aes(group = colony),      # key for dodging by colony
    size = 5, 
    position = position_jitterdodge(jitter.width = 0.3, dodge.width = 0.75)) +
  labs(
    y = "Proportion survived",
    x = "Week")

# Save as PDF and SVG
ggsave(file=here("figures/fishplot.pdf"), plot=HoGM.fish, width=10, height=10)
ggsave(file=here("figures/fishplot.svg"), plot=HoGM.fish, width=10, height=10)
```

## Damselfly nymph

### Check survivorship in the control group

``` r
# D/D experiment
dd.nymph.controls = nymph %>% filter(predator_code == "control", zyg == "homo") %>%
  group_by(colony) %>%
  summarize(num_survive = sum(survived == "alive"),
            num_dead = sum(survived != "alive"))  %>%
  pivot_wider(
    names_from = colony,
    values_from = c(num_survive, num_dead),
    names_glue = "{colony}_{.value}"
  ) %>%
  mutate(
    GM_total = GM_num_survive + GM_num_dead,
    WT_total = WT_num_survive + WT_num_dead,
    total_alive = GM_num_survive + WT_num_survive,
    total_dead = GM_num_dead + WT_num_dead,
    total_mosq = total_alive + total_dead
  )

# If 100% survived, it follows that 100% of D/D and 100% of W/W survived
print(paste0("Percent of larvae who survived in the control arena (DD experiment): ", dd.nymph.controls$total_alive*100/dd.nymph.controls$total_mosq,"%"))

# D/W experiment
dw.nymph.controls = nymph %>% filter(predator_code == "control", zyg == "hemi") %>%
  group_by(colony) %>%
  summarize(num_survive = sum(survived == "alive"),
            num_dead = sum(survived != "alive"))  %>%
  pivot_wider(
    names_from = colony,
    values_from = c(num_survive, num_dead),
    names_glue = "{colony}_{.value}"
  ) %>%
  mutate(
    GM_total = GM_num_survive + GM_num_dead,
    WT_total = WT_num_survive + WT_num_dead,
    total_alive = GM_num_survive + WT_num_survive,
    total_dead = GM_num_dead + WT_num_dead,
    total_mosq = total_alive + total_dead
  )

# If 100% survived, it follows that 100% of D/D and 100% of W/W survived
print(paste0("Percent of larvae who survived in the control arena (DW experiment): ", dw.nymph.controls$total_alive*100/dw.nymph.controls$total_mosq,"%"))
```

### Check survivorship outside of control group

``` r
## D/D & WT experiment
dd.nymph.pred = nymph %>% filter(predator_code != "control", zyg == "homo", is.na(predator_status) | !(predator_status %in% c("Predator dead", "dead")), 
                                 survived != "natural_death") %>%
  group_by(colony) %>%
  summarize(num_survive = sum(survived == "alive"),
            num_dead = sum(survived != "alive"))  %>%
  pivot_wider(
    names_from = colony,
    values_from = c(num_survive, num_dead),
    names_glue = "{colony}_{.value}"
  ) %>%
  mutate(
    GM_total = GM_num_survive + GM_num_dead,
    WT_total = WT_num_survive + WT_num_dead,
    total_alive = GM_num_survive + WT_num_survive,
    total_dead = GM_num_dead + WT_num_dead,
    total_mosq = total_alive + total_dead
  )

print(paste0("Percent of larvae that survived in DD experiment when facing damselfly nymph: ", dd.nymph.pred$total_alive*100/dd.nymph.pred$total_mosq, "%"))
```

    ## [1] "Percent of larvae that survived in DD experiment when facing damselfly nymph: 47.2286374133949%"

``` r
# D/W & WT experiment
dw.nymph.pred = nymph %>% filter(predator_code != "control", zyg == "hemi", is.na(predator_status) | !(predator_status %in% c("Predator dead", "dead")), 
                                 survived != "natural_death") %>%
  group_by(colony) %>%
  summarize(num_survive = sum(survived == "alive"),
            num_dead = sum(survived != "alive"))  %>%
  pivot_wider(
    names_from = colony,
    values_from = c(num_survive, num_dead),
    names_glue = "{colony}_{.value}"
  ) %>%
  mutate(
    GM_total = GM_num_survive + GM_num_dead,
    WT_total = WT_num_survive + WT_num_dead,
    total_alive = GM_num_survive + WT_num_survive,
    total_dead = GM_num_dead + WT_num_dead,
    total_mosq = total_alive + total_dead
  )

print(paste0("Percent of larvae that survived in DW experiment when facing damselfly nymph: ", dw.nymph.pred$total_alive*100/dw.nymph.pred$total_mosq, "%"))
```

    ## [1] "Percent of larvae that survived in DW experiment when facing damselfly nymph: 52.0963855421687%"

### Fit GLMM

``` r
nymph.pred = nymph %>% 
  filter(predator_code != "control", is.na(predator_status) | !(predator_status %in% c("Predator dead", "dead")), survived != "natural_death") %>%
  group_by(colony, predator_code, `week/day`, zyg) %>%
  summarise(alive = sum(survived == "alive"),
            dead = sum(survived == "dead"),
            .groups = "drop") %>%
  mutate(total = dead + alive) %>%
  mutate(experiment = ifelse(zyg == "homo", "DD_vs_WT", "DW_vs_WT"))

# Add genotype
nymph.pred$genotype = "WT"
nymph.pred$genotype[nymph.pred$colony == "GM" & nymph.pred$zyg == "homo"] = "DD"
nymph.pred$genotype[nymph.pred$colony == "GM" & nymph.pred$zyg == "hemi"] = "DW"

# Make wild-type the baseline
nymph.pred$genotype = factor(nymph.pred$genotype, levels = c("WT", "DW", "DD"))

# Make D/D vs W/W the baseline experiment
nymph.pred$experiment = factor(nymph.pred$experiment, levels = c("DD_vs_WT", "DW_vs_WT"))

# Center at day 0
nymph.pred$day = nymph.pred$`week/day` - 1

# Start with all fixed effects & their pairwise interactions and the random effect
best_GLMM.nymph = buildmer(
  formula =  cbind(alive, dead) ~ genotype*day*experiment + (1|predator_code),
  data = nymph.pred,
  family = binomial,
  buildmerControl = buildmerControl(
    crit = "BIC",          
    direction = "backward", quiet = T   
  )
)

summary(best_GLMM.nymph)
```

    ## Generalized linear mixed model fit by maximum likelihood (Laplace
    ##   Approximation) (p-values based on Wald z-scores) [glmerMod]
    ##  Family: binomial  ( logit )
    ## Formula: 
    ## cbind(alive, dead) ~ 1 + genotype + day + experiment + day:experiment +  
    ##     (1 | predator_code)
    ##    Data: nymph.pred
    ## 
    ##       AIC       BIC    logLik -2*log(L)  df.resid 
    ##    1555.0    1579.2    -770.5    1541.0       229 
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -4.3044 -1.1334 -0.1034  1.0837  4.6942 
    ## 
    ## Random effects:
    ##  Groups        Name        Variance Std.Dev.
    ##  predator_code (Intercept) 0.493    0.7021  
    ## Number of obs: 236, groups:  predator_code, 42
    ## 
    ## Fixed effects:
    ##                         Estimate Std. Error   z value Pr(>|z|) Pr(>|t|)    
    ## (Intercept)              1.32020    0.17407   7.58430    0.000 3.34e-14 ***
    ## genotypeDW              -0.45063    0.09196  -4.90014    0.000 9.58e-07 ***
    ## genotypeDD              -1.64615    0.09324 -17.65509    0.000  < 2e-16 ***
    ## day                     -0.31902    0.02854 -11.17665    0.000  < 2e-16 ***
    ## experimentDW_vs_WT      -0.84122    0.24938  -3.37323    0.001 0.000743 ***
    ## day:experimentDW_vs_WT   0.30085    0.04105   7.32913    0.000 2.32e-13 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) gntyDW gntyDD day    eDW__W
    ## genotypeDW  -0.001                            
    ## genotypeDD  -0.311  0.001                     
    ## day         -0.359  0.001  0.171              
    ## exprmDW__WT -0.697 -0.188  0.216  0.250       
    ## dy:xpDW__WT  0.251  0.001 -0.123 -0.697 -0.317

``` r
# CIs
nymph.CI = as.data.frame(summary(best_GLMM.nymph)$coefficients) %>%
  tibble::rownames_to_column("term") %>%
  dplyr::rename(
    beta = Estimate,
    SE = `Std. Error`,
    z = `z value`,
    p = `Pr(>|z|)`
  ) %>% dplyr::select(term, beta, SE, z, p) %>%
  dplyr::mutate(
    exp_beta = exp(beta),
    CI_lower = exp(beta - 1.96 * SE),
    CI_upper = exp(beta + 1.96 * SE)
  )

nymph.CI
```

    ##                     term       beta         SE          z            p
    ## 1            (Intercept)  1.3201994 0.17407002   7.584300 3.342857e-14
    ## 2             genotypeDW -0.4506266 0.09196197  -4.900140 9.576824e-07
    ## 3             genotypeDD -1.6461463 0.09323917 -17.655095 9.297778e-70
    ## 4                    day -0.3190216 0.02854359 -11.176645 5.305803e-29
    ## 5     experimentDW_vs_WT -0.8412191 0.24938078  -3.373232 7.429143e-04
    ## 6 day:experimentDW_vs_WT  0.3008466 0.04104804   7.329135 2.316434e-13
    ##    exp_beta  CI_lower  CI_upper
    ## 1 3.7441677 2.6618520 5.2665558
    ## 2 0.6372288 0.5321276 0.7630886
    ## 3 0.1927914 0.1605909 0.2314486
    ## 4 0.7268599 0.6873119 0.7686834
    ## 5 0.4311845 0.2644758 0.7029758
    ## 6 1.3510021 1.2465659 1.4641879

### Boxplot

``` r
nymph2 = nymph
nymph2$predator <- as.factor(nymph2$predator)
nymph2$predator_code <- as.factor(nymph2$predator_code)
nymph2$week.day <- as.factor(nymph2$`week/day`)
nymph2$colony <- as.factor(nymph2$colony)
nymph2$zyg <- as.factor(nymph2$zyg)
nymph2$survived <- as.factor(nymph2$survived)
nymph2$mosquito_ID <- as.factor(nymph2$mosquito_ID)
nymph2$rep <- as.factor(nymph2$rep)
nymph2$predator_status <- as.factor(nymph2$predator_status)
nymph2$notes <- as.factor(nymph2$notes)

#filter
nymph_fin <- nymph2 %>%
  filter(predator_code != "control", #remove control groups
         predator_status != "dead" | is.na(predator_status), #remove groups where predator died
         survived != "natural_death") #remove where mosquitoes died naturally

#convert data to short form 

# Make a summary per cage
nymph.agg_data <- nymph_fin %>%
  group_by(predator_code, week.day, colony, zyg) %>%
  summarise(alive = sum(survived == "alive"),
            dead = sum(survived == "dead"),
            .groups = "drop") %>%
  mutate(total = dead + alive)  %>%
  mutate(proportion_alive = alive/total)

nymph.data_homo <- nymph.agg_data %>% 
  filter(zyg == "homo") 

nymph.data_hetero <- nymph.agg_data %>% 
  filter(zyg == "hemi") 

nymph.HoGM <- ggplot(nymph.data_homo, aes(x =  factor(week.day), y = proportion_alive, fill = colony)) + 
  geom_boxplot(lwd = 1.5, outlier.shape = NA) +
  scale_fill_manual(values=c("#DE8787", "#008080"), name = "Genotype:",
                    labels = c("Drive homozygote", "Wild-type")) +
  coord_cartesian(ylim=c(0,1)) +
  theme_classic() +
  theme(axis.title.y = element_text(vjust = +2), axis.text = element_text(size = 30), 
        axis.title = element_text(size = 35), legend.position = "top",
        legend.key.size = unit(1.4, "cm"),
        legend.text = element_text(size = 18),
        legend.title = element_text(size = 21, face = "bold"),
        plot.margin = unit(c(8, 1, 1, 2), "lines")) +
  geom_jitter(
    aes(group = colony),      # key for dodging by colony
    size = 5, 
    position = position_jitterdodge(jitter.width = 0.3, dodge.width = 0.75)) +
  labs(
    y = "Proportion survived",
    x = "Day")

nymph.HeGM <- ggplot(nymph.data_hetero, aes(x =  factor(week.day), y = proportion_alive, fill = colony)) + 
  geom_boxplot(lwd = 1.5, outlier.shape = NA) +
  scale_fill_manual(values=c("#FFA500", "#008080"), name = "Genotype:",
                    labels = c("Drive heterozygote", "Wild-type")) +
  coord_cartesian(ylim=c(0,1)) +
  theme_classic() +
  theme(axis.title.y = element_text(vjust = +2), axis.text = element_text(size = 30), 
        axis.title = element_text(size = 35), legend.position = "top",
        legend.key.size = unit(1.4, "cm"),
        legend.text = element_text(size = 18),
        legend.title = element_text(size = 21, face = "bold"),
        plot.margin = unit(c(8, 1, 1, 2), "lines")) +
  geom_jitter(
    aes(group = colony),      # key for dodging by colony
    size = 5, 
    position = position_jitterdodge(jitter.width = 0.3, dodge.width = 0.75)) +
  labs(
    y = "",
    x = "Day")

# combine
both_dam <- nymph.HoGM + nymph.HeGM

# Save as PDF and SVG
ggsave(file=here("figures/both_dam.svg"), plot=both_dam, width=20, height=10)
ggsave(file=here("figures/both_dam.pdf"), plot=both_dam, width=20, height=10)
```

## Jumping spider

### Check survivorship in the control group

``` r
# D/D and WT experiment
dd.spider.controls = spider %>% filter(predator_code == "CONTROL", 
                                       is.na(predator_status) | predator_status != "Hole in cage",
                                       zyg == "homo") %>%
  group_by(rep) %>%
  summarize(num_survive = sum(survived == "alive"),
            num_dead = sum(survived != "alive"))  %>%
  mutate(
    total_mosq = num_survive + num_dead
  )

# If 100% mosquitoes survived in the control, it follows that 100% GM and 100% WT survived.
print(paste0("Percent of mosquitoes who survived in the control arena (DD experiment, rep1): ", dd.spider.controls$num_survive[1]*100/dd.spider.controls$total_mosq[1],"%"))
```

    ## [1] "Percent of mosquitoes who survived in the control arena (DD experiment, rep1): NA%"

``` r
print(paste0("Percent of mosquitoes who survived in the control arena (DD experiment, rep2): ", dd.spider.controls$num_survive[2]*100/dd.spider.controls$total_mosq[2],"%"))
```

    ## [1] "Percent of mosquitoes who survived in the control arena (DD experiment, rep2): 100%"

``` r
# D/W and WT experiment
dw.spider.controls = spider %>% mutate(week = `week/day`) %>% filter(predator_code == "CONTROL", 
                                       is.na(predator_status) | predator_status != "Hole in cage",
                                       zyg == "hetero") %>%
  group_by(rep) %>%
  summarize(num_survive = sum(survived == "alive"),
            num_dead = sum(survived != "alive"))  %>%
  mutate(
    total_mosq = num_survive + num_dead
  )

print(paste0("Percent of mosquitoes that survived in the control arena (DW experiment, rep1): ", dw.spider.controls$num_survive[1]*100/dw.spider.controls$total_mosq[1],"%"))
```

    ## [1] "Percent of mosquitoes that survived in the control arena (DW experiment, rep1): 89.010989010989%"

``` r
print(paste0("Percent of mosquitoes that survived in the control arena (DW experiment, rep2): ", dw.spider.controls$num_survive[2]*100/dw.spider.controls$total_mosq[2],"%"))
```

    ## [1] "Percent of mosquitoes that survived in the control arena (DW experiment, rep2): 100%"

#### Look into deaths in rep1 of the D/W experiment

``` r
dw.spider.rep1.control.deaths = spider %>% mutate(week = `week/day`) %>% filter(predator_code == "CONTROL", 
                                       is.na(predator_status) | predator_status != "Hole in cage",
                                       zyg == "hetero", rep == "R1", survived == "natural_death") 
dw.spider.rep1.controls.deaths.sequenced = dw.spider.rep1.control.deaths %>%
  filter(!is.na(colony)) 

print(paste0("Number of deaths in rep1 of D/W experiment: ", nrow(dw.spider.rep1.control.deaths),". ",
             nrow(dw.spider.rep1.controls.deaths.sequenced), " could be sequenced"))
```

    ## [1] "Number of deaths in rep1 of D/W experiment: 10. 9 could be sequenced"

``` r
dw.spider.controls.rep1.byweek = dw.spider.rep1.control.deaths %>% 
  group_by(week) %>%
  summarize(num_survive = sum(survived == "alive"),
            num_dead = sum(survived != "alive"))  %>%
  mutate(
    total_mosq = num_survive + num_dead
  )

print(paste0("Percent of deaths in control of DW experiment, replicate 1 that were attributable to week 3: ", 
             dw.spider.controls.rep1.byweek$num_dead[dw.spider.controls.rep1.byweek$week == 3]*100/sum(dw.spider.controls.rep1.byweek$num_dead), "%"))
```

    ## [1] "Percent of deaths in control of DW experiment, replicate 1 that were attributable to week 3: 80%"

``` r
# Week 3 survivorship
dw.spider.control.week3.rep1 = spider %>% mutate(week = `week/day`) %>% filter(predator_code == "CONTROL", 
                                       is.na(predator_status) | predator_status != "Hole in cage",
                                       zyg == "hetero", rep == "R1", week == 3) %>%
  summarize(num_survive = sum(survived == "alive"),
            num_dead = sum(survived != "alive"))  %>%
  mutate(
    total_mosq = num_survive + num_dead
  )

print(paste0("Mortality rate in DW experiment, replicate 1 week 3 = ", dw.spider.control.week3.rep1$num_dead*100/dw.spider.control.week3.rep1$total_mosq,"%"))
```

    ## [1] "Mortality rate in DW experiment, replicate 1 week 3 = 26.6666666666667%"

``` r
# Exclude week 3 and check for 50/50 split
dw.spider.rep1.control.deaths.no.wk3 = spider %>% mutate(week = `week/day`) %>% filter(predator_code == "CONTROL", 
                                       is.na(predator_status) | predator_status != "Hole in cage",
                                       zyg == "hetero", rep == "R1", survived == "natural_death", week!=3) 

num.wt = sum(dw.spider.rep1.control.deaths.no.wk3$colony == "WT")
num.total = nrow(dw.spider.rep1.control.deaths.no.wk3)
results.no3 = binom.test(num.wt, num.total) 
print(paste0("Percent of deaths in control of DW experiment, replicate 1 that were WT when week 3 is excluded: ", 
             num.wt*100/num.total, "%, equals 0.5? -> estimate = ", num.wt,"/",num.total," (", 
             results.no3$estimate*100,"), p-value = ", results.no3$p.value,", 95% CI: [", results.no3$conf.int[1],", ",
             results.no3$conf.int[2],"]"))
```

    ## [1] "Percent of deaths in control of DW experiment, replicate 1 that were WT when week 3 is excluded: 100%, equals 0.5? -> estimate = 2/2 (100), p-value = 0.5, 95% CI: [0.158113883008419, 1]"

``` r
# Survivorship in rep1 when week3 is excluded
dw.spider.controls.r1.wk3.gone = spider %>% mutate(week = `week/day`) %>% filter(predator_code == "CONTROL", 
                                       is.na(predator_status) | predator_status != "Hole in cage",
                                       zyg == "hetero", rep == "R1", week!=3) %>%
  summarize(num_survive = sum(survived == "alive"),
            num_dead = sum(survived != "alive"))  %>%
  mutate(
    total_mosq = num_survive + num_dead
  )

print(paste0("Percent of mosquitoes that survived in the control arena (DW experiment, rep1, week 3 excluded): ", dw.spider.controls.r1.wk3.gone$num_survive*100/dw.spider.controls.r1.wk3.gone$total_mosq,"%"))
```

    ## [1] "Percent of mosquitoes that survived in the control arena (DW experiment, rep1, week 3 excluded): 96.7213114754098%"

### Check survivorship outside of control group

``` r
dd.spider.pred = spider %>% filter(predator_code != "CONTROL", 
                                       is.na(predator_status) | !(predator_status %in% c("hole in cage", "moult", "Predator dead", "dead")),
                                       zyg == "homo", !is.na(colony), survived != "natural_death") %>%
  group_by(rep) %>%
  summarize(num_survive = sum(survived == "alive"),
            num_dead = sum(survived != "alive"))  %>%
  mutate(
    total_mosq = num_survive + num_dead
  )

print(paste0("Percent of mosquitoes that survived in DD experiment when facing jumping spider (rep1): ", dd.spider.pred$num_survive[1]*100/dd.spider.pred$total_mosq[1], "%"))
```

    ## [1] "Percent of mosquitoes that survived in DD experiment when facing jumping spider (rep1): 32.25%"

``` r
print(paste0("Percent of mosquitoes that survived in DD experiment when facing jumping spider (rep2): ", dd.spider.pred$num_survive[2]*100/dd.spider.pred$total_mosq[2], "%"))
```

    ## [1] "Percent of mosquitoes that survived in DD experiment when facing jumping spider (rep2): 29.9751243781095%"

``` r
dw.spider.pred = spider %>% mutate(week = `week/day`) %>%
  filter(predator_code != "CONTROL", 
                                       is.na(predator_status) | !(predator_status %in% c("hole in cage", "moult", "Predator dead", "dead")),
                                       zyg == "hetero", !is.na(colony), survived != "natural_death",
                                   !(rep == "R1" & week == 3)) %>%
  group_by(rep) %>%
  summarize(num_survive = sum(survived == "alive"),
            num_dead = sum(survived != "alive"))  %>%
  mutate(
    total_mosq = num_survive + num_dead
  )

print(paste0("Percent of mosquitoes that survived in DW experiment when facing jumping spider (rep1): ", dw.spider.pred$num_survive[1]*100/dw.spider.pred$total_mosq[1], "%"))
```

    ## [1] "Percent of mosquitoes that survived in DW experiment when facing jumping spider (rep1): 85.609756097561%"

``` r
print(paste0("Percent of mosquitoes that survived in DW experiment when facing jumping spider (rep2): ", dw.spider.pred$num_survive[2]*100/dw.spider.pred$total_mosq[2], "%"))
```

    ## [1] "Percent of mosquitoes that survived in DW experiment when facing jumping spider (rep2): 50.4545454545455%"

### Fit GLMM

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
  mutate(total = dead + alive) %>%
  mutate(experiment = ifelse(zyg == "homo", "DD_vs_WT", "DW_vs_WT"))


# Make D/D vs W/W the baseline experiment
spider.pred$experiment = factor(spider.pred$experiment, levels = c("DD_vs_WT", "DW_vs_WT"))

# define genotypes, with WT baseline
spider.pred$genotype = "WT"
spider.pred$genotype[spider.pred$colony == "GM" & spider.pred$zyg == "homo"] = "DD"
spider.pred$genotype[spider.pred$colony == "GM" & spider.pred$zyg == "hetero"] = "DW"
spider.pred$genotype = factor(spider.pred$genotype, levels = c("WT", "DW", "DD"))

# Center week at 0
spider.pred$week = spider.pred$week - 1

# Make R1 the baseline replicate
spider.pred$rep = factor(spider.pred$rep, levels = c("R1", "R2"))

# Start with all fixed effects & their pairwise interactions and the random effect
best_GLMM.spider = buildmer(
  formula =  cbind(alive, dead) ~ genotype*day*experiment*rep + (1|predator_code),
  data = spider.pred,
  family = binomial,
  buildmerControl = buildmerControl(
    crit = "BIC",           
    direction = "backward", quiet = T    
  )
)

summary(best_GLMM.spider)
```

    ## 
    ## Call:
    ## stats::glm(formula = cbind(alive, dead) ~ 1 + genotype, family = binomial, 
    ##     data = spider.pred)
    ## 
    ## Coefficients:
    ##             Estimate Std. Error z value Pr(>|z|)    
    ## (Intercept)  0.28563    0.05997   4.763 1.91e-06 ***
    ## genotypeDW   0.41309    0.10937   3.777 0.000159 ***
    ## genotypeDD  -2.77415    0.16474 -16.839  < 2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## (Dispersion parameter for binomial family taken to be 1)
    ## 
    ##     Null deviance: 1317.13  on 165  degrees of freedom
    ## Residual deviance:  737.25  on 163  degrees of freedom
    ## AIC: 1085.9
    ## 
    ## Number of Fisher Scoring iterations: 5

``` r
# CIs
spider.CI = as.data.frame(summary(best_GLMM.spider)$coefficients) %>%
  tibble::rownames_to_column("term") %>%
  dplyr::rename(
    beta = Estimate,
    SE = `Std. Error`,
    z = `z value`,
    p = `Pr(>|z|)`
  ) %>% dplyr::select(term, beta, SE, z, p) %>%
  dplyr::mutate(
    exp_beta = exp(beta),
    CI_lower = exp(beta - 1.96 * SE),
    CI_upper = exp(beta + 1.96 * SE)
  )

spider.CI
```

    ##          term       beta         SE          z            p  exp_beta
    ## 1 (Intercept)  0.2856266 0.05997164   4.762694 1.910256e-06 1.3305955
    ## 2  genotypeDW  0.4130917 0.10936621   3.777142 1.586386e-04 1.5114836
    ## 3  genotypeDD -2.7741499 0.16474458 -16.839097 1.261476e-63 0.0624025
    ##     CI_lower   CI_upper
    ## 1 1.18303380 1.49656277
    ## 2 1.21985729 1.87282769
    ## 3 0.04518233 0.08618574

### Boxplot

``` r
spider2 = spider
spider2$predator <- as.factor(spider2$predator)
spider2$predator_code <- as.factor(spider2$predator_code)
spider2$week.day <- as.factor(spider2$`week/day`)
spider2$colony <- as.factor(spider2$colony)
spider2$zyg <- as.factor(spider2$zyg)
spider2$survived <- as.factor(spider2$survived)
spider2$mosquito_ID <- as.factor(spider2$mosquito_ID)
spider2$rep <- as.factor(spider2$rep)
spider2$predator_status <- as.factor(spider2$predator_status)
spider2$notes <- as.factor(spider2$notes)

#filter
spider_fin <- spider2 %>%
  filter(
    predator_code != "control", #remove control groups
    colony != "NA", #remove groups where PCR failed (spiders only)
    is.na(predator_status) | !predator_status %in% c("dead", "moult"), #remove groups where predator died or moulted
    survived != "natural_death", #remove where mosquitoes died naturally
    !(week.day == "3" & zyg == "hetero" & rep == "R1") #remove week 3, rep 1 as too many mosquitoes died in control
  )

# Make a summary per cage
spider_agg_data <- spider_fin %>%
  group_by(predator_code, week.day, colony, zyg, rep) %>%
  summarise(alive = sum(survived == "alive"),
            dead = sum(survived == "dead"),
            .groups = "drop") %>%
  mutate(total = dead + alive)  %>%
  mutate(proportion_alive = alive/total)

#outcome is binomial (dead or alive)
spider_agg_homo <- spider_agg_data %>%
  filter(zyg == "homo")

spider_agg_hetero <- spider_agg_data %>%
  filter(zyg == "hetero")

#heterozygous
spider_HeGM <- ggplot(spider_agg_hetero, aes(x =  factor(week.day), y = proportion_alive, fill = colony)) + 
  geom_boxplot(lwd = 1.5, outlier.shape = NA) +
  scale_fill_manual(values=c("#FFA500", "#008080"), name = "Genotype:",
                    labels = c("Drive heterozygote", "Wild-type")) +
  coord_cartesian(ylim=c(0,1)) +
  theme_classic() +
  theme(axis.title.y = element_text(vjust = +2), axis.text = element_text(size = 30), 
        axis.title = element_text(size = 35), legend.position = "top",
        legend.key.size = unit(1.4, "cm"),
        legend.text = element_text(size = 18),
        legend.title = element_text(size = 21, face = "bold"),
        plot.margin = unit(c(8, 1, 1, 2), "lines")) +
  geom_jitter(
    aes(group = colony),      # key for dodging by colony
    size = 5, 
    position = position_jitterdodge(jitter.width = 0.3, dodge.width = 0.75)) +
  labs(
    y = "",
    x = "Week")

#homozygous GM

spider_HoGM <- ggplot(spider_agg_homo, aes(x =  factor(week.day), y = proportion_alive, fill = colony)) + 
  geom_boxplot(lwd = 1.5, outlier.shape = NA) +
  scale_fill_manual(values=c("#DE8787", "#008080"), name = "Genotype:",
                    labels = c("Drive homozygote", "Wild-type")) +
  coord_cartesian(ylim=c(0,1)) +
  theme_classic() +
  theme(axis.title.y = element_text(vjust = +2), axis.text = element_text(size = 30), 
        axis.title = element_text(size = 35), legend.position = "top",
        legend.key.size = unit(1.4, "cm"),
        legend.text = element_text(size = 18),
        legend.title = element_text(size = 21, face = "bold"),
        plot.margin = unit(c(8, 1, 1, 2), "lines")) +
  geom_jitter(
    aes(group = colony),      # key for dodging by colony
    size = 5, 
    position = position_jitterdodge(jitter.width = 0.3, dodge.width = 0.75)) +
  labs(
    y = "Proportion survived",
    x = "Week")

both_spider <- spider_HoGM + spider_HeGM

# Save as PDF and SVG
ggsave(file=here("figures/JS_bothplot.pdf"), plot=both_spider, width=20, height=10)
ggsave(file=here("figures/JS_bothplot.svg"), plot=both_spider, width=20, height=10)
```

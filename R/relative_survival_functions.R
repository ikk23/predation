# Relative survival functions used in relative_survival.Rmd and fitness.Rmd

trial.counts = function(dat){
  # Arguments:
  #   dat: rows of all.data
  #
  # Returns:
  #   one row per trial with GM and WT alive and total counts

  counts = dat %>%
    filter(!is_control,
           !(status %in% c("dead", "moult", "hole in cage")),
           !is.na(colony),
           survived %in% c("alive", "dead")) %>%
    group_by(predator, experiment, rep, predator_uid, predator_code, time, colony) %>%
    summarise(alive = sum(survived == "alive"),
              total = n(),
              .groups = "drop") %>%
    pivot_wider(
      names_from = colony,
      values_from = c(alive, total),
      names_glue = "{colony}_{.value}",
      values_fill = 0
    ) %>%
    mutate(survivors = GM_alive + WT_alive)

  return(counts)
}

select.window = function(counts, window){
  # Arguments:
  #   counts: output of trial.counts()
  #   window: "first" (week 1 or day 1) or "pooled" (all retained time points,
  #           weeks 1 and 2 only for fish)

  # fish week 3 had no refugia; D/W spider replicate 1 week 3 had high control mortality
  counts = counts %>%
    filter(!(predator == "fish" & time == 3),
           !(predator == "spider" & experiment == "DW_vs_WT" & rep == "R1" & time == 3))

  if (window == "first"){
    counts = counts %>% filter(time == 1)
  } else if (window == "pooled"){
    counts = counts %>% filter(!(predator == "fish" & time %in% c(4, 5)))
  }

  return(counts)
}

fit.rel.surv = function(counts, rhs = "1"){
  # Arguments:
  #   counts: output of trial.counts() for one predator and one experiment
  #   rhs: right-hand side of the model, e.g. "1" or "0 + factor(time)"
  #
  # Returns:
  #   tibble with log R, R and s with 95% CIs

  counts = counts %>% filter(survivors > 0)

  fit = glm(as.formula(paste("cbind(GM_alive, WT_alive) ~", rhs)),
            offset = log(GM_total/WT_total),
            family = binomial,
            data = counts)

  V = vcovCR(fit, cluster = counts$predator_uid, type = "CR2")
  tests = coef_test(fit, vcov = V, test = "Satterthwaite")
  cis = conf_int(fit, vcov = V, test = "Satterthwaite")

  res = tibble(
    term = tests$Coef,
    logR = tests$beta,
    SE = tests$SE,
    df = tests$df_Satt,
    p = tests$p_Satt,
    R = exp(tests$beta),
    R_lower = exp(cis$CI_L),
    R_upper = exp(cis$CI_U),
    s = 1 - R,
    s_lower = 1 - R_upper,
    s_upper = 1 - R_lower,
    n_predators = n_distinct(counts$predator_uid),
    n_trials = nrow(counts)
  )

  return(res)
}

# packages ####
library(dplyr)
library(tidyr)
library(purrr)
library(lavaan)
library(writexl)

# model CFA ####
mod.bl <- "backlash_t1 =~ backlash_1_t1 + backlash_2_t1 + backlash_3_t1"

# CFA dla country ####
cfa.country <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.bl, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA dla gender ####
cfa.gender <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.bl, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA dla group ####
cfa.group <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.bl, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# połączona tabela CFA ####
cfa.backlash <- bind_rows(cfa.country, cfa.gender, cfa.group)

# MGCFA – group ####
mg.conf <- cfa(model = mod.bl, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.bl, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.bl, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.bl, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.bl, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.bl, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.bl, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.bl, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.bl, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.gender <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])
  )
  
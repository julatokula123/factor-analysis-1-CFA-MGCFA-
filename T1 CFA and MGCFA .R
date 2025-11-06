
#there are problems in generating results in scales- GENDER-RELATED COLLECTIVE NARCISSISM, OPPOSITE-GENDER COLLECTIVE ACTION INTENTIONS, self respect
#if you have any questions feel free to contact me via email j.bilicka.527@studms.ug.edu.pl

# packages ####
library(dplyr)
library(tidyr)
library(purrr)
library(lavaan)
library(writexl)

#filter by men and women t1 only for this analysis
db1 <- db %>% filter(gender_t1 %in% c("man", "woman"))
#i was just checking if my database is ok- it is 
db %>%
  filter(gender_t1 %in% c("man", "woman")) %>%
  count(gender_t1)

# model CFA #### backlash
mod.bl <- "backlash_t1 =~ backlash_1_t1 + backlash_2_t1 + backlash_3_t1"

# CFA dla country ####
cfa.country.backlash <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.bl, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA dla gender ####
cfa.gender.backlash <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.bl, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA dla group ####
cfa.group.backlash <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.bl, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# połączona tabela CFA ####
cfa.backlash <- bind_rows(cfa.country.backlash, cfa.gender.backlash, cfa.group.backlash)

# MGCFA – group ####
mg.conf <- cfa(model = mod.bl, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.bl, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.bl, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.backlash <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.bl, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.bl, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.bl, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.backlash <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.bl, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.bl, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.bl, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.gender.backlash <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])))
)



# model CFA #### ambivalent sexism
mod.sex <- "ambsex_bs_t1  =~ ambsex1_t1+ambsex3_t1+ambsex6_t1+ambsex7_t1
            ambsex_hs_t1  =~ ambsex2_t1+ambsex4_t1+ambsex5_t1+ambsex8_t1"

# CFA dla country ####
cfa.country.sex <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.sex, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA dla gender ####
cfa.gender.sex <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.sex, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA dla group ####
cfa.group.sex <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.sex, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# połączona tabela CFA ####
cfa.backlash.sex <- bind_rows(cfa.country.sex, cfa.gender.sex, cfa.group.sex)

# MGCFA – group ####
mg.conf <- cfa(model = mod.sex, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.sex, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.sex, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.sex <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.sex, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.sex, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.sex, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.sex <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.sex, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.sex, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.sex, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")

mgcfa.gender.sex <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)


# model CFA #### GENDER ROLE CONFLICT
mod.grconf <- "grconf_pwr_t1  =~ grconf1_t1+grconf2_t1+grconf3_t1+grconf4_t1
               grconf_re_t1  =~ grconf5_t1+grconf6_t1+grconf7_t1+grconf8_t1
               grconf_ra_t1  =~ grconf9_t1+grconf10_t1+grconf11_t1+grconf12_t1"
# CFA dla country ####
cfa.country.grconf <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.grconf, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA dla gender ####
cfa.gender.grconf <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.grconf, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA dla group ####
cfa.group.grconf <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.grconf, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# połączona tabela CFA ####
cfa.grconf <- bind_rows(cfa.country.grconf, cfa.gender.grconf, cfa.group.grconf)

# MGCFA – group ####
mg.conf <- cfa(model = mod.grconf, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.grconf, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.grconf, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.grconf <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.grconf, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.grconf, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.grconf, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.grconf <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.grconf, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.grconf, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.grconf, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")

mgcfa.gender.grconf <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# model CFA #### IMPORTANCE OF GENDER ID 
mod.impgend <- "imp_gend_t1 =~ imp_gend1_t1+imp_gend2_t1+imp_gend3_t1"

# CFA dla country ####
cfa.country.impgend <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.impgend, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA dla gender ####
cfa.gender.impgend <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.impgend, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA dla group ####
cfa.group.impgend <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.impgend, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# połączona tabela CFA ####
cfa.impgend <- bind_rows(cfa.country.impgend, cfa.gender.impgend, cfa.group.impgend)

# MGCFA – group ####
mg.conf <- cfa(model = mod.impgend, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.impgend, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.impgend, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.impgend <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.impgend, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.impgend, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.impgend, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.impgend <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.impgend, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.impgend, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.impgend, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.gender.impgend <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# model CFA #### INGROUP SATISFACTION  
mod.ingrsat <- "ingr_sat_t1 =~ ingr_sat_1_t1+ingr_sat_2_t1+ingr_sat_3_t1+ingr_sat_4_t1"

# CFA dla country ####
cfa.country.ingrsat <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.ingrsat, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA dla gender ####
cfa.gender.ingrsat <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.ingrsat, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA dla group ####
cfa.group.ingrsat <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.ingrsat, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# połączona tabela CFA ####
cfa.ingrsat <- bind_rows(cfa.country.ingrsat, cfa.gender.ingrsat, cfa.group.ingrsat)

# MGCFA – group ####
mg.conf <- cfa(model = mod.ingrsat, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.ingrsat, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.ingrsat, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.ingrsat <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.ingrsat, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.ingrsat, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.ingrsat, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.ingrsat <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.ingrsat, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.ingrsat, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.ingrsat, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.gender.ingrsat <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# model CFA #### GENDER ID  
mod.gendid <- "gend_id_t1 =~ gender_id_1_t1+gender_id_2_t1+gender_id_3_t1"

# CFA for country ####
cfa.country.gendid <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.gendid, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA for gender ####
cfa.gender.gendid <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.gendid, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA for group ####
cfa.group.gendid <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.gendid, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# binded table for CFA ####
cfa.gendid <- bind_rows(cfa.country.gendid, cfa.gender.gendid, cfa.group.gendid)

# MGCFA – group ####
mg.conf <- cfa(model = mod.gendid, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.gendid, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.gendid, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.gendid <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.gendid, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.gendid, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.gendid, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.gendid <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.gendid, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.gendid, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.gendid, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.gender.gendid <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# model CFA #### GENDER-RELATED COLLECTIVE NARCISSISM  
mod.cnarc <- "cnarc_t1 =~ cnarc1_t1+cnarc2_t1+cnarc3_t1+cnarc4_t1+cnarc5_t1"

# CFA for country ####
cfa.country.cnarc <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.cnarc, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA for gender ####
cfa.gender.cnarc <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.cnarc, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA for group ####
cfa.group.cnarc <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.cnarc, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# binded table for CFA ####
cfa.cnarc <- bind_rows(cfa.country.cnarc, cfa.gender.cnarc, cfa.group.cnarc)

# MGCFA – group ####
mg.conf <- cfa(model = mod.cnarc, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.cnarc, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.cnarc, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.cnarc <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.cnarc, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.cnarc, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.cnarc, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.cnarc <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.cnarc, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.cnarc, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.cnarc, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.gender.cnarc <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# model CFA #### PRECARIOUS MANHOOD BELIEFS  
mod.pmb <- "pmb_t1 =~ pmb1_t1+pmb2_t1+pmb3_t1+pmb4_t1+pmb5_t1+pmb6_t1+pmb7_t1"

# CFA for country ####
cfa.country.pmb <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.pmb, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA for gender ####
cfa.gender.pmb <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.pmb, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA for group ####
cfa.group.pmb <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.pmb, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# binded table for CFA ####
cfa.pmb <- bind_rows(cfa.country.pmb, cfa.gender.pmb, cfa.group.pmb)

# MGCFA – group ####
mg.conf <- cfa(model = mod.pmb, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.pmb, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.pmb, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.pmb <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.pmb, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.pmb, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.pmb, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.pmb <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.pmb, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.pmb, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.pmb, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.gender.pmb <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# model CFA #### WELL-BEING  
mod.wb <- "wb_t1 =~ wb1_t1+wb2_t1+wb3_t1+wb4_t1+wb5_t1"

# CFA for country ####
cfa.country.wb <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.wb, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA for gender ####
cfa.gender.wb <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.wb, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA for group ####
cfa.group.wb <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.wb, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# binded table for CFA ####
cfa.wb <- bind_rows(cfa.country.wb, cfa.gender.wb, cfa.group.wb)

# MGCFA – group ####
mg.conf <- cfa(model = mod.wb, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.wb, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.wb, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.wb <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.wb, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.wb, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.wb, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.wb <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.wb, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.wb, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.wb, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.gender.wb <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# model CFA #### BETT - Basic Emotion Trait Test3 subscales
mod.bett <- "bett_pos_t1  =~ bett1_t1+bett2_t1+bett3_t1
             bett_neg_t1  =~ bett4_t1+bett5_t1+bett6_t1
             bett_flow_t1  =~ bett7_t1+bett8_t1+bett9_t1"

# CFA for country ####
cfa.country.bett <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.bett, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA for gender ####
cfa.gender.bett <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.bett, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA for group ####
cfa.group.bett <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.bett, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# binded table for CFA ####
cfa.bett <- bind_rows(cfa.country.bett, cfa.gender.bett, cfa.group.bett)

# MGCFA – group ####
mg.conf <- cfa(model = mod.bett, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.bett, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.bett, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.bett <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.bett, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.bett, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.bett, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.bett <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.bett, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.bett, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.bett, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.gender.bett <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# model CFA #### DIGNITY vs HONOR   
mod.dvh <- "dvh_t1 =~ dvh1_t1+dvh2_t1+dvh3_t1+dvh4_t1"

# CFA for country ####
cfa.country.dvh <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.dvh, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA for gender ####
cfa.gender.dvh <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.dvh, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA for group ####
cfa.group.dvh <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.dvh, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# binded table for CFA ####
cfa.dvh <- bind_rows(cfa.country.dvh, cfa.gender.dvh, cfa.group.dvh)

# MGCFA – group ####
mg.conf <- cfa(model = mod.dvh, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.dvh, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.dvh, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.dvh <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.dvh, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.dvh, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.dvh, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.dvh <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.dvh, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.dvh, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.dvh, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.gender.dvh <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# model CFA #### SELF-CONSTRUALS agency, communion, weakness, and dominance
mod.scon <- "scon_a_t1  =~ scon_a1_t1+scon_a2_t1+scon_a3_t1
             scon_c_t1  =~ scon_c1_t1+scon_c2_t1+scon_c3_t1
             scon_w_t1  =~ scon_w1_t1+scon_w2_t1+scon_w3_t1
             scon_d_t1  =~ scon_d1_t1+scon_d2_t1+scon_d3_t1"

# CFA for country ####
cfa.country.scon <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.scon, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA for gender ####
cfa.gender.scon <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.scon, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA for group ####
cfa.group.scon <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.scon, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# binded table for CFA ####
cfa.scon <- bind_rows(cfa.country.scon, cfa.gender.scon, cfa.group.scon)

# MGCFA – group ####
mg.conf <- cfa(model = mod.scon, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.scon, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.scon, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.scon <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.scon, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.scon, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.scon, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.scon <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.scon, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.scon, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.scon, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.gender.scon <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# model CFA #### PRESCRIPTIONS FOR MEN agency, communion, weakness, and dominance
mod.presm <- "pres_m_a_t1  =~ pres_m_a1_t1+pres_m_a2_t1+pres_m_a3_t1
             pres_m_c_t1  =~ pres_m_c1_t1+pres_m_c2_t1+pres_m_c3_t1
             pres_m_w_t1  =~ pres_m_w1_t1+pres_m_w2_t1+pres_m_w3_t1
             pres_m_d_t1  =~ pres_m_d1_t1+pres_m_d2_t1+pres_m_d3_t1"

# CFA for country ####
cfa.country.presm <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.presm, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA for gender ####
cfa.gender.presm <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.presm, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA for group ####
cfa.group.presm <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.presm, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# binded table for CFA ####
cfa.presm <- bind_rows(cfa.country.presm, cfa.gender.presm, cfa.group.presm)

# MGCFA – group ####
mg.conf <- cfa(model = mod.presm, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.presm, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.presm, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.presm <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.presm, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.presm, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.presm, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.presm <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.presm, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.presm, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.presm, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.gender.presm <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# model CFA #### PRESCRIPTIONS FOR WOMEN agency, communion, weakness, and dominance
mod.presw <- "pres_w_a_t1  =~ pres_w_a1_t1+pres_w_a2_t1+pres_w_a3_t1
             pres_w_c_t1  =~ pres_w_c1_t1+pres_w_c2_t1+pres_w_c3_t1
             pres_w_w_t1  =~ pres_w_w1_t1+pres_w_w2_t1+pres_w_w3_t1
             pres_w_d_t1  =~ pres_w_d1_t1+pres_w_d2_t1+pres_w_d3_t1"

# CFA for country ####
cfa.country.presw <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.presw, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA for gender ####
cfa.gender.presw <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.presw, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA for group ####
cfa.group.presw <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.presw, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# binded table for CFA ####
cfa.presw <- bind_rows(cfa.country.presw, cfa.gender.presw, cfa.group.presw)

# MGCFA – group ####
mg.conf <- cfa(model = mod.presw, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.presw, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.presw, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.presw <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.presw, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.presw, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.presw, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.presw <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.presw, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.presw, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.presw, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.gender.presw <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# model CFA #### ZERO-SUM perspective    
mod.zerosum <- "zero_t1 =~ zero1_t1+zero2_t1+zero3_t1+zero4_t1"

# CFA for country ####
cfa.country.zerosum <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.zerosum, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA for gender ####
cfa.gender.zerosum <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.zerosum, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA for group ####
cfa.group.zerosum <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.zerosum, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# binded table for CFA ####
cfa.zerosum <- bind_rows(cfa.country.zerosum, cfa.gender.zerosum, cfa.group.zerosum)

# MGCFA – group ####
mg.conf <- cfa(model = mod.zerosum, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.zerosum, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.zerosum, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.zerosum <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.zerosum, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.zerosum, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.zerosum, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.zerosum <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.zerosum, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.zerosum, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.zerosum, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.gender.zerosum <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# model CFA #### COLLECTIVE ACTION INTENTIONS     
mod.cai <- "cai_t1 =~ cai1_t1+cai2_t1+cai3_t1+cai4_t1"

# CFA for country ####
cfa.country.cai <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.cai, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA for gender ####
cfa.gender.cai <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.cai, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA for group ####
cfa.group.cai <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.cai, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# binded table for CFA ####
cfa.cai <- bind_rows(cfa.country.cai, cfa.gender.cai, cfa.group.cai)

# MGCFA – group ####
mg.conf <- cfa(model = mod.cai, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.cai, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.cai, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.cai <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.cai, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.cai, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.cai, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.cai <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.cai, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.cai, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.cai, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.gender.cai <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# model CFA #### OPPOSITE-GENDER COLLECTIVE ACTION INTENTIONS      
mod.caiopp <- "cai_opp_t1 =~ cai_opp1_t1+cai_opp2_t1+cai_opp3_t1"

# CFA for country ####
cfa.country.caiopp <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.caiopp, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA for gender ####
cfa.gender.caiopp <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.caiopp, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA for group ####
cfa.group.caiopp <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.caiopp, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# binded table for CFA ####
cfa.caiopp <- bind_rows(cfa.country.caiopp, cfa.gender.caiopp, cfa.group.caiopp)

# MGCFA – group ####
mg.conf <- cfa(model = mod.caiopp, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.caiopp, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.caiopp, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.caiopp <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.caiopp, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.caiopp, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.caiopp, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.caiopp <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.caiopp, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.caiopp, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.caiopp, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.gender.caiopp <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# model CFA #### GENDER ESSENTIALISM      
mod.gess <- "gess_t1 =~ gess1_t1+gess2_t1+gess3_t1+gess4_t1"

# CFA for country ####
cfa.country.gess <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.gess, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA for gender ####
cfa.gender.gess <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.gess, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA for group ####
cfa.group.gess <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.gess, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# binded table for CFA ####
cfa.gess <- bind_rows(cfa.country.gess, cfa.gender.gess, cfa.group.gess)

# MGCFA – group ####
mg.conf <- cfa(model = mod.gess, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.gess, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.gess, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.gess <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.gess, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.gess, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.gess, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.gess <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.gess, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.gess, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.gess, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.gender.gess <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# model CFA #### MNRI DOMINANCE TOUGHNESS AVOIDANCE OF FEMININITY  RESTRICTIVE EMOTIONALITY 
mod.mnri <- " mnri_dom_t1  =~ mnri1_t1+mnri2_t1+mnri3_t1
              mnri_tough_t1  =~ mnri4_t1+mnri5_t1+mnri6_t1
              mnri_avoidfem_t1  =~ mnri7_t1+mnri8_t1+mnri9_t1
              mnri_restr_emot_t1  =~ mnri10_t1+mnri11_t1+mnri12_t1"

# CFA for country ####
cfa.country.mnri <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.mnri, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA for gender ####
cfa.gender.mnri <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.mnri, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA for group ####
cfa.group.mnri <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.mnri, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# binded table for CFA ####
cfa.mnri <- bind_rows(cfa.country.mnri, cfa.gender.mnri, cfa.group.mnri)

# MGCFA – group ####
mg.conf <- cfa(model = mod.mnri, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.mnri, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.mnri, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.mnri <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.mnri, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.mnri, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.mnri, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.mnri <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.mnri, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.mnri, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.mnri, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.gender.mnri <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# model CFA #### SELF-RESPECT       
mod.selfres <- "selfres_t1 =~ selfres1_t1+selfres2_t1+selfres3_t1+selfres4_t1"

# CFA for country ####
cfa.country.selfres <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.selfres, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA for gender ####
cfa.gender.selfres <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.selfres, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA for group ####
cfa.group.selfres <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.selfres, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# binded table for CFA ####
cfa.selfres <- bind_rows(cfa.country.selfres, cfa.gender.selfres, cfa.group.selfres)

# MGCFA – group ####
mg.conf <- cfa(model = mod.selfres, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.selfres, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.selfres, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.selfres <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.selfres, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.selfres, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.selfres, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.selfres <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.selfres, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.selfres, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.selfres, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.gender.selfres <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# model CFA #### OCCUPATIONAL VALUES      
mod.occval <- "occval_t1 =~ occval1_t1+occval2_t1+occval3_t1+occval4_t1+occval5_t1+occval6_t1+occval7_t1+occval8_t1+occval9_t1"

# CFA for country ####
cfa.country.occval <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.occval, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA for gender ####
cfa.gender.occval <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.occval, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA for group ####
cfa.group.occval <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.occval, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# binded table for CFA ####
cfa.occval <- bind_rows(cfa.country.occval, cfa.gender.occval, cfa.group.occval)

# MGCFA – group ####
mg.conf <- cfa(model = mod.occval, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.occval, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.occval, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.occval <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.occval, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.occval, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.occval, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.occval <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.occval, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.occval, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.occval, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.gender.occval <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# model CFA #### COLLECTIVE ANGST      
mod.angst <- "angst_t1 =~ angst1_t1+angst2_t1+angst3_t1"

# CFA for country ####
cfa.country.angst <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.angst, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA for gender ####
cfa.gender.angst <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.angst, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA for group ####
cfa.group.angst <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.angst, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# binded table for CFA ####
cfa.angst <- bind_rows(cfa.country.angst, cfa.gender.angst, cfa.group.angst)

# MGCFA – group ####
mg.conf <- cfa(model = mod.angst, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.angst, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.angst, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.angst <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.angst, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.angst, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.angst, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.angst <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.angst, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.angst, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.angst, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.gender.angst <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# model CFA #### SELF-REPORT DEPRESSION      
mod.dep <- "dep_t1 =~ lonely_t1+helpless_t1+depressed_t1"

# CFA for country ####
cfa.country.dep <- db1 %>% group_by(country) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.dep, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(country) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = country)

# CFA for gender ####
cfa.gender.dep <- db1 %>% group_by(gender) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.dep, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(gender) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = gender)

# CFA for group ####
cfa.group.dep <- db1 %>% group_by(group) %>% nest() %>% 
  mutate(cfa_fit = map(data, ~ cfa(model = mod.dep, data = .x, estimator = "MLR", missing = "ML"))) %>% 
  transmute(fit_meas = map(cfa_fit, ~ fitMeasures(.x)[c("chisq.scaled","df.scaled","cfi.scaled","rmsea.scaled","rmsea.ci.lower.scaled","rmsea.ci.upper.scaled","srmr")])) %>% 
  unnest(cols = c(fit_meas)) %>% 
  group_by(group) %>% mutate(names = c("chisq","df","cfi","rmsea","rmsea.ci.low","rmsea.ci.up","srmr")) %>% ungroup() %>% 
  pivot_wider(names_from = names, values_from = fit_meas) %>% rename(grouping = group)

# binded table for CFA ####
cfa.dep <- bind_rows(cfa.country.dep, cfa.gender.dep, cfa.group.dep)

# MGCFA – group ####
mg.conf <- cfa(model = mod.dep, data = db1, group = "group", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.dep, data = db1, group = "group", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.dep, data = db1, group = "group", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.group.dep <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – country ####
mg.conf <- cfa(model = mod.dep, data = db1, group = "country", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.dep, data = db1, group = "country", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.dep, data = db1, group = "country", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.country.dep <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)

# MGCFA – gender ####
mg.conf <- cfa(model = mod.dep, data = db1, group = "gender", estimator = "MLR", missing = "ML")
mg.metr <- cfa(model = mod.dep, data = db1, group = "gender", group.equal = "loadings", estimator = "MLR", missing = "ML")
mg.scal <- cfa(model = mod.dep, data = db1, group = "gender", group.equal = c("loadings","intercepts"), estimator = "MLR", missing = "ML")
mgcfa.gender.dep <- bind_rows(
  data.frame(Level="configural", t(fitMeasures(mg.conf)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="metric", t(fitMeasures(mg.metr)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")])),
  data.frame(Level="scalar", t(fitMeasures(mg.scal)[c("df.scaled","chisq.scaled","cfi.scaled","rmsea.scaled","srmr")]))
)
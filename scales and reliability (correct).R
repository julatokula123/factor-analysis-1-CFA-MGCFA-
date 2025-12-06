# codes for the grandmother v4 data, created at 2.10.2025

# This file consists of codes for
# 1. average scores
# 2. reliability coefficients (Cronbach alphas) in line with such approach
#
# Doing studies using this database you probably work on some filtered subsamples, so
# recalculate reliabilities for each of them in your study

# Codes for factor analyses for multi-item instruments are stored in a separate file

# in all of those I assume the database object is called db

# MISSING: fantastic lifestyle, items 5 and 6 in CAI, Russetid (maybe more, I'm not sure)

library(dplyr)
library(psych)

#############################################################################
# BACKLASH (3 items)
#############################################################################

#average
db <- db %>%rowwise() %>%mutate(
    backlash_t1 = mean(c(backlash_1_t1, backlash_2_t1, backlash_3_t1), na.rm = TRUE),
    backlash_t2 = mean(c(backlash_1_t2, backlash_2_t2, backlash_3_t2), na.rm = TRUE),
    backlash_t3 = mean(c(backlash_1_t3, backlash_2_t3, backlash_3_t3), na.rm = TRUE))

# reliability
db %>% select(backlash_1_t1, backlash_2_t1, backlash_3_t1) %>% psych::alpha()
db %>% select(backlash_1_t2, backlash_2_t2, backlash_3_t2) %>% psych::alpha()
db %>% select(backlash_1_t3, backlash_2_t3, backlash_3_t3) %>% psych::alpha()

#############################################################################
# FEMINIST IDENTITY (2 items) T2 and T3 in Poland, only in T2 in Norway
#############################################################################
db <- db %>%  rowwise() %>%  mutate(
    fem_ident_t2 = mean(c(fem_id_1_t2, fem_id_2_t2), na.rm = TRUE),
    fem_ident_t3 = mean(c(fem_id_1_t3, fem_id_2_t3), na.rm = TRUE)) 

# Cronbach's alpha for fem_ident
db %>% select(fem_id_1_t2, fem_id_2_t2) %>% psych::alpha()
db %>% select(fem_id_1_t3, fem_id_2_t3) %>% psych::alpha()

##############################################################################
# AMBIVALENT SEXISM (Benevolent subscale): items 1,3,6,7
##############################################################################
# Rowwise average scores
db <- db %>%  rowwise() %>%  mutate(
    ambsex_bs_t1 = mean(c(ambsex1_t1, ambsex3_t1, ambsex6_t1, ambsex7_t1), na.rm = TRUE),
    ambsex_bs_t2 = mean(c(ambsex1_t2, ambsex3_t2, ambsex6_t2, ambsex7_t2), na.rm = TRUE),
    ambsex_bs_t3 = mean(c(ambsex1_t3, ambsex3_t3, ambsex6_t3, ambsex7_t3), na.rm = TRUE))

# Cronbach's alpha
db %>% select(ambsex1_t1, ambsex3_t1, ambsex6_t1, ambsex7_t1) %>% psych::alpha()
db %>% select(ambsex1_t2, ambsex3_t2, ambsex6_t2, ambsex7_t2) %>% psych::alpha()
db %>% select(ambsex1_t3, ambsex3_t3, ambsex6_t3, ambsex7_t3) %>% psych::alpha()

##############################################################################
# AMBIVALENT SEXISM (Hostile subscale): items 2,4,5,8
##############################################################################
# Rowwise average scores
db <- db %>%  rowwise() %>%  mutate(
    ambsex_hs_t1 = mean(c(ambsex2_t1, ambsex4_t1, ambsex5_t1, ambsex8_t1), na.rm = TRUE),
    ambsex_hs_t2 = mean(c(ambsex2_t2, ambsex4_t2, ambsex5_t2, ambsex8_t2), na.rm = TRUE),
    ambsex_hs_t3 = mean(c(ambsex2_t3, ambsex4_t3, ambsex5_t3, ambsex8_t3), na.rm = TRUE))

# Cronbach's alpha
db %>% select(ambsex2_t1, ambsex4_t1, ambsex5_t1, ambsex8_t1) %>% psych::alpha()
db %>% select(ambsex2_t2, ambsex4_t2, ambsex5_t2, ambsex8_t2) %>% psych::alpha()
db %>% select(ambsex2_t3, ambsex4_t3, ambsex5_t3, ambsex8_t3) %>% psych::alpha()

##############################################################################
# (A) GENDER ROLE CONFLICT: POWER / SUCCESS / COMPETITION (items 1..4)
##############################################################################
# Rowwise average scores
db <- db %>%
    rowwise() %>%
    mutate(
        grconf_pwr_t1 = mean(c(grconf1_t1, grconf2_t1, grconf3_t1, grconf4_t1), na.rm = TRUE),
        grconf_pwr_t2 = mean(c(grconf1_t2, grconf2_t2, grconf3_t2, grconf4_t2), na.rm = TRUE),
        grconf_pwr_t3 = mean(c(grconf1_t3, grconf2_t3, grconf3_t3, grconf4_t3), na.rm = TRUE)
    )

# Cronbach's alpha
db %>% select(grconf1_t1, grconf2_t1, grconf3_t1, grconf4_t1) %>% psych::alpha()
db %>% select(grconf1_t2, grconf2_t2, grconf3_t2, grconf4_t2) %>% psych::alpha()
db %>% select(grconf1_t3, grconf2_t3, grconf3_t3, grconf4_t3) %>% psych::alpha()


##############################################################################
# (B) GENDER ROLE CONFLICT: RESTRICTIVE EMOTIONALITY (items 5..8)
##############################################################################
# Rowwise average scores
db <- db %>%  rowwise() %>%  mutate(
    grconf_re_t1 = mean(c(grconf5_t1, grconf6_t1, grconf7_t1, grconf8_t1), na.rm = TRUE),
    grconf_re_t2 = mean(c(grconf5_t2, grconf6_t2, grconf7_t2, grconf8_t2), na.rm = TRUE),
    grconf_re_t3 = mean(c(grconf5_t3, grconf6_t3, grconf7_t3, grconf8_t3), na.rm = TRUE))

# Cronbach's alpha
db %>% select(grconf5_t1, grconf6_t1, grconf7_t1, grconf8_t1) %>% psych::alpha()
db %>% select(grconf5_t2, grconf6_t2, grconf7_t2, grconf8_t2) %>% psych::alpha()
db %>% select(grconf5_t3, grconf6_t3, grconf7_t3, grconf8_t3) %>% psych::alpha()


##############################################################################
# (C) GENDER ROLE CONFLICT: RESTRICTIVE AFFECTIONATE BEHAVIOR (items 9..12)
##############################################################################
# Rowwise average scores
db <- db %>%  rowwise() %>%  mutate(
    grconf_ra_t1 = mean(c(grconf9_t1, grconf10_t1, grconf11_t1, grconf12_t1), na.rm = TRUE),
    grconf_ra_t2 = mean(c(grconf9_t2, grconf10_t2, grconf11_t2, grconf12_t2), na.rm = TRUE),
    grconf_ra_t3 = mean(c(grconf9_t3, grconf10_t3, grconf11_t3, grconf12_t3), na.rm = TRUE)  )

# Cronbach's alpha
db %>% select(grconf9_t1, grconf10_t1, grconf11_t1, grconf12_t1) %>% psych::alpha()
db %>% select(grconf9_t2, grconf10_t2, grconf11_t2, grconf12_t2) %>% psych::alpha()
db %>% select(grconf9_t3, grconf10_t3, grconf11_t3, grconf12_t3) %>% psych::alpha()


#############################################################################
# IMPORTANCE OF GENDER ID (3 items: imp_gend1..3)
#############################################################################
db <- db %>%  rowwise() %>%  mutate(
    imp_gend_t1 = mean(c(imp_gend1_t1, imp_gend2_t1, imp_gend3_t1), na.rm = TRUE),
    imp_gend_t2 = mean(c(imp_gend1_t2, imp_gend2_t2, imp_gend3_t2), na.rm = TRUE),
    imp_gend_t3 = mean(c(imp_gend1_t3, imp_gend2_t3, imp_gend3_t3), na.rm = TRUE) )

db %>% select(imp_gend1_t1, imp_gend2_t1, imp_gend3_t1) %>% psych::alpha()
db %>% select(imp_gend1_t2, imp_gend2_t2, imp_gend3_t2) %>% psych::alpha()
db %>% select(imp_gend1_t3, imp_gend2_t3, imp_gend3_t3) %>% psych::alpha()


#############################################################################
# INGROUP SATISFACTION (4 items: ingr_sat_1..4)
#############################################################################
db <- db %>%  rowwise() %>%  mutate(
    ingr_sat_t1 = mean(c(ingr_sat_1_t1, ingr_sat_2_t1, ingr_sat_3_t1, ingr_sat_4_t1), na.rm = TRUE),
    ingr_sat_t2 = mean(c(ingr_sat_1_t2, ingr_sat_2_t2, ingr_sat_3_t2, ingr_sat_4_t2), na.rm = TRUE),
    ingr_sat_t3 = mean(c(ingr_sat_1_t3, ingr_sat_2_t3, ingr_sat_3_t3, ingr_sat_4_t3), na.rm = TRUE) )

db %>% select(ingr_sat_1_t1, ingr_sat_2_t1, ingr_sat_3_t1, ingr_sat_4_t1) %>% psych::alpha()
db %>% select(ingr_sat_1_t2, ingr_sat_2_t2, ingr_sat_3_t2, ingr_sat_4_t2) %>% psych::alpha()
db %>% select(ingr_sat_1_t3, ingr_sat_2_t3, ingr_sat_3_t3, ingr_sat_4_t3) %>% psych::alpha()


#############################################################################
# GENDER ID (3 items: gend_id_1..3)
#############################################################################
db <- db %>%  rowwise() %>%  mutate(
    gend_id_t1 = mean(c(gender_id_1_t1, gender_id_2_t1, gender_id_3_t1), na.rm = TRUE),
    gend_id_t2 = mean(c(gender_id_1_t2, gender_id_2_t2, gender_id_3_t2), na.rm = TRUE),
    gend_id_t3 = mean(c(gender_id_1_t3, gender_id_2_t3, gender_id_3_t3), na.rm = TRUE))

db %>% select(gender_id_1_t1, gender_id_2_t1, gender_id_3_t1) %>% psych::alpha()
db %>% select(gender_id_1_t2, gender_id_2_t2, gender_id_3_t2) %>% psych::alpha()
db %>% select(gender_id_1_t3, gender_id_2_t3, gender_id_3_t3) %>% psych::alpha()


#############################################################################
# GENDER-RELATED COLLECTIVE NARCISSISM (5 items: cnarc1..5) Poland

#############################################################################
db <- db %>%  rowwise() %>%  mutate(
    cnarc_t1 = mean(c(cnarc1_t1, cnarc2_t1, cnarc3_t1, cnarc4_t1, cnarc5_t1), na.rm = TRUE),
    cnarc_t2 = mean(c(cnarc1_t2, cnarc2_t2, cnarc3_t2, cnarc4_t2, cnarc5_t2), na.rm = TRUE),
    cnarc_t3 = mean(c(cnarc1_t3, cnarc2_t3, cnarc3_t3, cnarc4_t3, cnarc5_t3), na.rm = TRUE) )

db %>% select(cnarc1_t1, cnarc2_t1, cnarc3_t1, cnarc4_t1, cnarc5_t1) %>% psych::alpha()
db %>% select(cnarc1_t2, cnarc2_t2, cnarc3_t2, cnarc4_t2, cnarc5_t2) %>% psych::alpha()
db %>% select(cnarc1_t3, cnarc2_t3, cnarc3_t3, cnarc4_t3, cnarc5_t3) %>% psych::alpha()


#############################################################################
# PRECARIOUS MANHOOD BELIEFS (7 items: pmb1..7)
# T1: pmb1..pmb7
# T2 & T3: codebook suggests only pmb1..pmb4  
#############################################################################
db <- db %>%  rowwise() %>%  mutate(
    pmb_t1 = mean(c(pmb1_t1, pmb2_t1, pmb3_t1, pmb4_t1, pmb5_t1, pmb6_t1, pmb7_t1), na.rm = TRUE),
    pmb_t2 = mean(c(pmb1_t2, pmb2_t2, pmb3_t2, pmb4_t2), na.rm = TRUE),
    pmb_t3 = mean(c(pmb1_t3, pmb2_t3, pmb3_t3, pmb4_t3), na.rm = TRUE))

db %>% select(pmb1_t1, pmb2_t1, pmb3_t1, pmb4_t1, pmb5_t1, pmb6_t1, pmb7_t1) %>% psych::alpha()
db %>% select(pmb1_t2, pmb2_t2, pmb3_t2, pmb4_t2) %>% psych::alpha()
db %>% select(pmb1_t3, pmb2_t3, pmb3_t3, pmb4_t3) %>% psych::alpha()


#############################################################################
# PERSONAL PRECARIOUS MANHOOD BELIEFS (4 items: pers_pmb1..4)
# T2, T3 only
#############################################################################
db <- db %>%  rowwise() %>%  mutate(
    pers_pmb_t2 = mean(c(pers_pmb1_t2, pers_pmb2_t2, pers_pmb3_t2, pers_pmb4_t2), na.rm = TRUE),
    pers_pmb_t3 = mean(c(pers_pmb1_t3, pers_pmb2_t3, pers_pmb3_t3, pers_pmb4_t3), na.rm = TRUE) )

db %>% select(pers_pmb1_t2, pers_pmb2_t2, pers_pmb3_t2, pers_pmb4_t2) %>% psych::alpha()
db %>% select(pers_pmb1_t3, pers_pmb2_t3, pers_pmb3_t3, pers_pmb4_t3) %>% psych::alpha()


#############################################################################
# WELL-BEING (5 items: wb1..5) T1; T2; T3
#############################################################################
db <- db %>%  rowwise() %>%  mutate(
    wb_t1 = mean(c(wb1_t1, wb2_t1, wb3_t1, wb4_t1, wb5_t1), na.rm = TRUE),
    wb_t2 = mean(c(wb1_t2, wb2_t2, wb3_t2, wb4_t2, wb5_t2), na.rm = TRUE),
    wb_t3 = mean(c(wb1_t3, wb2_t3, wb3_t3, wb4_t3, wb5_t3), na.rm = TRUE))

db %>% select(wb1_t1, wb2_t1, wb3_t1, wb4_t1, wb5_t1) %>% psych::alpha()
db %>% select(wb1_t2, wb2_t2, wb3_t2, wb4_t2, wb5_t2) %>% psych::alpha()
db %>% select(wb1_t3, wb2_t3, wb3_t3, wb4_t3, wb5_t3) %>% psych::alpha()


##############################################################################
# BETT - Basic Emotion Trait Test (3 subscales)
##############################################################################

# (A) POSITIVE (items 1..3), only T1
db <- db %>%  rowwise() %>%  mutate(
    bett_pos_t1 = mean(c(bett1_t1, bett2_t1, bett3_t1), na.rm = TRUE))

db %>% select(bett1_t1, bett2_t1, bett3_t1) %>% psych::alpha()

# (B) NEGATIVE (items 4..6), T1, T2, T3
db <- db %>%  rowwise() %>%  mutate(
    bett_neg_t1 = mean(c(bett4_t1, bett5_t1, bett6_t1), na.rm = TRUE),
    bett_neg_t2 = mean(c(bett4_t2, bett5_t2, bett6_t2), na.rm = TRUE),
    bett_neg_t3 = mean(c(bett4_t3, bett5_t3, bett6_t3), na.rm = TRUE) )

db %>% select(bett4_t1, bett5_t1, bett6_t1) %>% psych::alpha()
db %>% select(bett4_t2, bett5_t2, bett6_t2) %>% psych::alpha()
db %>% select(bett4_t3, bett5_t3, bett6_t3) %>% psych::alpha()


# (C) FLOW (items 7..9), only T1
db <- db %>%  rowwise() %>%  mutate(
    bett_flow_t1 = mean(c(bett7_t1, bett8_t1, bett9_t1), na.rm = TRUE))

db %>% select(bett7_t1, bett8_t1, bett9_t1) %>% psych::alpha()


#############################################################################
# DIGNITY vs HONOR (4 items: dvh1..4)
#############################################################################
# Rowwise average scores
db <- db %>%  rowwise() %>%  mutate(
    dvh_t1 = mean(c(dvh1_t1, dvh2_t1, dvh3_t1, dvh4_t1), na.rm = TRUE),
    dvh_t2 = mean(c(dvh1_t2, dvh2_t2, dvh3_t2, dvh4_t2), na.rm = TRUE),
    dvh_t3 = mean(c(dvh1_t3, dvh2_t3, dvh3_t3, dvh4_t3), na.rm = TRUE))

# Cronbach's alpha
db %>% select(dvh1_t1, dvh2_t1, dvh3_t1, dvh4_t1) %>% psych::alpha()
db %>% select(dvh1_t2, dvh2_t2, dvh3_t2, dvh4_t2) %>% psych::alpha()
db %>% select(dvh1_t3, dvh2_t3, dvh3_t3, dvh4_t3) %>% psych::alpha()

##############################################################################
# SELF-CONSTRUALS agency, communion, weakness, and dominance
##############################################################################

db <- db %>%  rowwise() %>%  mutate(
    scon_a_t1 = mean(c(scon_a1_t1, scon_a2_t1, scon_a3_t1), na.rm = TRUE),
    scon_a_t2 = mean(c(scon_a1_t2, scon_a2_t2, scon_a3_t2), na.rm = TRUE),
    scon_a_t3 = mean(c(scon_a1_t3, scon_a2_t3, scon_a3_t3), na.rm = TRUE),
    
    scon_c_t1 = mean(c(scon_c1_t1, scon_c2_t1, scon_c3_t1), na.rm = TRUE),
    scon_c_t2 = mean(c(scon_c1_t2, scon_c2_t2, scon_c3_t2), na.rm = TRUE),
    scon_c_t3 = mean(c(scon_c1_t3, scon_c2_t3, scon_c3_t3), na.rm = TRUE),
    
    scon_w_t1 = mean(c(scon_w1_t1, scon_w2_t1, scon_w3_t1), na.rm = TRUE),
    scon_w_t2 = mean(c(scon_w1_t2, scon_w2_t2, scon_w3_t2), na.rm = TRUE),
    scon_w_t3 = mean(c(scon_w1_t3, scon_w2_t3, scon_w3_t3), na.rm = TRUE),
    
    scon_d_t1 = mean(c(scon_d1_t1, scon_d2_t1, scon_d3_t1), na.rm = TRUE),
    scon_d_t2 = mean(c(scon_d1_t2, scon_d2_t2, scon_d3_t2), na.rm = TRUE),
    scon_d_t3 = mean(c(scon_d1_t3, scon_d2_t3, scon_d3_t3), na.rm = TRUE))

# Reliability (Cronbach's α)
db %>% select(scon_a1_t1, scon_a2_t1, scon_a3_t1) %>% psych::alpha()
db %>% select(scon_a1_t2, scon_a2_t2, scon_a3_t2) %>% psych::alpha()
db %>% select(scon_a1_t3, scon_a2_t3, scon_a3_t3) %>% psych::alpha()

db %>% select(scon_c1_t1, scon_c2_t1, scon_c3_t1) %>% psych::alpha()
db %>% select(scon_c1_t2, scon_c2_t2, scon_c3_t2) %>% psych::alpha()
db %>% select(scon_c1_t3, scon_c2_t3, scon_c3_t3) %>% psych::alpha()

db %>% select(scon_w1_t1, scon_w2_t1, scon_w3_t1) %>% psych::alpha()
db %>% select(scon_w1_t2, scon_w2_t2, scon_w3_t2) %>% psych::alpha()
db %>% select(scon_w1_t3, scon_w2_t3, scon_w3_t3) %>% psych::alpha()

db %>% select(scon_d1_t1, scon_d2_t1, scon_d3_t1) %>% psych::alpha()
db %>% select(scon_d1_t2, scon_d2_t2, scon_d3_t2) %>% psych::alpha()
db %>% select(scon_d1_t3, scon_d2_t3, scon_d3_t3) %>% psych::alpha()


##############################################################################
# PRESCRIPTIONS FOR MEN agency, communion, weakness, and dominance
##############################################################################

db <- db %>%rowwise() %>% mutate(
    pres_m_a_t1 = mean(c(pres_m_a1_t1, pres_m_a2_t1, pres_m_a3_t1), na.rm = TRUE),
    pres_m_a_t2 = mean(c(pres_m_a1_t2, pres_m_a2_t2, pres_m_a3_t2), na.rm = TRUE),
    pres_m_a_t3 = mean(c(pres_m_a1_t3, pres_m_a2_t3, pres_m_a3_t3), na.rm = TRUE),
    
    pres_m_c_t1 = mean(c(pres_m_c1_t1, pres_m_c2_t1, pres_m_c3_t1), na.rm = TRUE),
    pres_m_c_t2 = mean(c(pres_m_c1_t2, pres_m_c2_t2, pres_m_c3_t2), na.rm = TRUE),
    pres_m_c_t3 = mean(c(pres_m_c1_t3, pres_m_c2_t3, pres_m_c3_t3), na.rm = TRUE),
    
    pres_m_w_t1 = mean(c(pres_m_w1_t1, pres_m_w2_t1, pres_m_w3_t1), na.rm = TRUE),
    pres_m_w_t2 = mean(c(pres_m_w1_t2, pres_m_w2_t2, pres_m_w3_t2), na.rm = TRUE),
    pres_m_w_t3 = mean(c(pres_m_w1_t3, pres_m_w2_t3, pres_m_w3_t3), na.rm = TRUE),
    
    pres_m_d_t1 = mean(c(pres_m_d1_t1, pres_m_d2_t1, pres_m_d3_t1), na.rm = TRUE),
    pres_m_d_t2 = mean(c(pres_m_d1_t2, pres_m_d2_t2, pres_m_d3_t2), na.rm = TRUE),
    pres_m_d_t3 = mean(c(pres_m_d1_t3, pres_m_d2_t3, pres_m_d3_t3), na.rm = TRUE))

# Reliability (Cronbach's α)
db %>% select(pres_m_a1_t1, pres_m_a2_t1, pres_m_a3_t1) %>% psych::alpha()
db %>% select(pres_m_a1_t2, pres_m_a2_t2, pres_m_a3_t2) %>% psych::alpha()
db %>% select(pres_m_a1_t3, pres_m_a2_t3, pres_m_a3_t3) %>% psych::alpha()

db %>% select(pres_m_c1_t1, pres_m_c2_t1, pres_m_c3_t1) %>% psych::alpha()
db %>% select(pres_m_c1_t2, pres_m_c2_t2, pres_m_c3_t2) %>% psych::alpha()
db %>% select(pres_m_c1_t3, pres_m_c2_t3, pres_m_c3_t3) %>% psych::alpha()

db %>% select(pres_m_w1_t1, pres_m_w2_t1, pres_m_w3_t1) %>% psych::alpha()
db %>% select(pres_m_w1_t2, pres_m_w2_t2, pres_m_w3_t2) %>% psych::alpha()
db %>% select(pres_m_w1_t3, pres_m_w2_t3, pres_m_w3_t3) %>% psych::alpha()

db %>% select(pres_m_d1_t1, pres_m_d2_t1, pres_m_d3_t1) %>% psych::alpha()
db %>% select(pres_m_d1_t2, pres_m_d2_t2, pres_m_d3_t2) %>% psych::alpha()
db %>% select(pres_m_d1_t3, pres_m_d2_t3, pres_m_d3_t3) %>% psych::alpha()


##############################################################################
# PRESCRIPTIONS for WOMEN, agency, communion, weakness, and dominance
##############################################################################
# pres_w
db <- db %>%  rowwise() %>%  mutate(
    pres_w_a_t1 = mean(c(pres_w_a1_t1, pres_w_a2_t1, pres_w_a3_t1), na.rm = TRUE),
    pres_w_a_t2 = mean(c(pres_w_a1_t2, pres_w_a2_t2, pres_w_a3_t2), na.rm = TRUE),
    pres_w_a_t3 = mean(c(pres_w_a1_t3, pres_w_a2_t3, pres_w_a3_t3), na.rm = TRUE),
    
    pres_w_c_t1 = mean(c(pres_w_c1_t1, pres_w_c2_t1, pres_w_c3_t1), na.rm = TRUE),
    pres_w_c_t2 = mean(c(pres_w_c1_t2, pres_w_c2_t2, pres_w_c3_t2), na.rm = TRUE),
    pres_w_c_t3 = mean(c(pres_w_c1_t3, pres_w_c2_t3, pres_w_c3_t3), na.rm = TRUE),
    
    pres_w_w_t1 = mean(c(pres_w_w1_t1, pres_w_w2_t1, pres_w_w3_t1), na.rm = TRUE),
    pres_w_w_t2 = mean(c(pres_w_w1_t2, pres_w_w2_t2, pres_w_w3_t2), na.rm = TRUE),
    pres_w_w_t3 = mean(c(pres_w_w1_t3, pres_w_w2_t3, pres_w_w3_t3), na.rm = TRUE),
    
    pres_w_d_t1 = mean(c(pres_w_d1_t1, pres_w_d2_t1, pres_w_d3_t1), na.rm = TRUE),
    pres_w_d_t2 = mean(c(pres_w_d1_t2, pres_w_d2_t2, pres_w_d3_t2), na.rm = TRUE),
    pres_w_d_t3 = mean(c(pres_w_d1_t3, pres_w_d2_t3, pres_w_d3_t3), na.rm = TRUE) )

# Reliability (Cronbach's α)
db %>% select(pres_w_a1_t1, pres_w_a2_t1, pres_w_a3_t1) %>% psych::alpha()
db %>% select(pres_w_a1_t2, pres_w_a2_t2, pres_w_a3_t2) %>% psych::alpha()
db %>% select(pres_w_a1_t3, pres_w_a2_t3, pres_w_a3_t3) %>% psych::alpha()

db %>% select(pres_w_c1_t1, pres_w_c2_t1, pres_w_c3_t1) %>% psych::alpha()
db %>% select(pres_w_c1_t2, pres_w_c2_t2, pres_w_c3_t2) %>% psych::alpha()
db %>% select(pres_w_c1_t3, pres_w_c2_t3, pres_w_c3_t3) %>% psych::alpha()

db %>% select(pres_w_w1_t1, pres_w_w2_t1, pres_w_w3_t1) %>% psych::alpha()
db %>% select(pres_w_w1_t2, pres_w_w2_t2, pres_w_w3_t2) %>% psych::alpha()
db %>% select(pres_w_w1_t3, pres_w_w2_t3, pres_w_w3_t3) %>% psych::alpha()

db %>% select(pres_w_d1_t1, pres_w_d2_t1, pres_w_d3_t1) %>% psych::alpha()
db %>% select(pres_w_d1_t2, pres_w_d2_t2, pres_w_d3_t2) %>% psych::alpha()
db %>% select(pres_w_d1_t3, pres_w_d2_t3, pres_w_d3_t3) %>% psych::alpha()


#############################################################################
# ZERO-SUM perspective (4 items: zero1..4)
############################################################################
db <- db %>%  rowwise() %>%  mutate(
    zero_t1 = mean(c(zero1_t1, zero2_t1, zero3_t1, zero4_t1), na.rm = TRUE),
    zero_t2 = mean(c(zero1_t2, zero2_t2, zero3_t2, zero4_t2), na.rm = TRUE),
    zero_t3 = mean(c(zero1_t3, zero2_t3, zero3_t3, zero4_t3), na.rm = TRUE) )

db %>% select(zero1_t1, zero2_t1, zero3_t1, zero4_t1) %>% psych::alpha()
db %>% select(zero1_t2, zero2_t2, zero3_t2, zero4_t2) %>% psych::alpha()
db %>% select(zero1_t3, zero2_t3, zero3_t3, zero4_t3) %>% psych::alpha()

#############################################################################
# COLLECTIVE ACTION INTENTIONS (4 items: cai1..4)
#############################################################################
db <- db %>%  rowwise() %>% mutate(
    cai_t1 = mean(c(cai1_t1, cai2_t1, cai3_t1, cai4_t1), na.rm = TRUE),
    cai_t2 = mean(c(cai1_t2, cai2_t2, cai3_t2, cai4_t2), na.rm = TRUE),
    cai_t3 = mean(c(cai1_t3, cai2_t3, cai3_t3, cai4_t3), na.rm = TRUE))

db %>% select(cai1_t1, cai2_t1, cai3_t1, cai4_t1) %>% psych::alpha()
db %>% select(cai1_t2, cai2_t2, cai3_t2, cai4_t2) %>% psych::alpha()
db %>% select(cai1_t3, cai2_t3, cai3_t3, cai4_t3) %>% psych::alpha()


#############################################################################
# INDIVIDUAL ACTION INTENTIONS (3 items:only in T3)
#############################################################################
db <- db %>%  rowwise() %>%  mutate(
    i_cai_t3 = mean(c(iai1_t3, iai2_t3, iai3_t3), na.rm = TRUE)  )

db %>% select(iai1_t3, iai2_t3, iai3_t3) %>% psych::alpha()
#############################################################################
# OPPOSITE-GENDER COLLECTIVE ACTION INTENTIONS (3 items: cai_opp1..3)
# Poland T1..T3
#############################################################################
db <- db %>%  rowwise() %>%  mutate(
    cai_opp_t1 = mean(c(cai_opp1_t1, cai_opp2_t1, cai_opp3_t1), na.rm = TRUE),
    cai_opp_t2 = mean(c(cai_opp1_t2, cai_opp2_t2, cai_opp3_t2), na.rm = TRUE),
    cai_opp_t3 = mean(c(cai_opp1_t3, cai_opp2_t3, cai_opp3_t3), na.rm = TRUE))

db %>% select(cai_opp1_t1, cai_opp2_t1, cai_opp3_t1) %>% psych::alpha()
db %>% select(cai_opp1_t2, cai_opp2_t2, cai_opp3_t2) %>% psych::alpha()
db %>% select(cai_opp1_t3, cai_opp2_t3, cai_opp3_t3) %>% psych::alpha()

#############################################################################
# BENEFICIARIES of Gender Equality (3 items: benef1..3) 
# T2, T3 only
#############################################################################
db <- db %>%  rowwise() %>%  mutate(
    benef_t2 = mean(c(benef1_t2, benef2_t2, benef3_t2), na.rm = TRUE),
    benef_t3 = mean(c(benef1_t3, benef2_t3, benef3_t3), na.rm = TRUE))

db %>% select(benef1_t2, benef2_t2, benef3_t2) %>% psych::alpha()
db %>% select(benef1_t3, benef2_t3, benef3_t3) %>% psych::alpha()

#############################################################################
# GENDER ESSENTIALISM (4 items)
#############################################################################
db <- db %>%  rowwise() %>%  mutate(
    gess_t1 = mean(c(gess1_t1, gess2_t1, gess3_t1, gess4_t1), na.rm = TRUE),
    gess_t2 = mean(c(gess1_t2, gess2_t2, gess3_t2, gess4_t2), na.rm = TRUE),
    gess_t3 = mean(c(gess1_t3, gess2_t3, gess3_t3, gess4_t3), na.rm = TRUE))

db %>% select(gess1_t1, gess2_t1, gess3_t1, gess4_t1) %>% psych::alpha()
db %>% select(gess1_t2, gess2_t2, gess3_t2, gess4_t2) %>% psych::alpha()
db %>% select(gess1_t3, gess2_t3, gess3_t3, gess4_t3) %>% psych::alpha()


##############################################################################
# (A) MNRI: DOMINANCE (items 1..3)
##############################################################################
db <- db %>%  rowwise() %>%  mutate(
    mnri_dom_t1 = mean(c(mnri1_t1, mnri2_t1, mnri3_t1), na.rm = TRUE),
    mnri_dom_t2 = mean(c(mnri1_t2, mnri2_t2, mnri3_t2), na.rm = TRUE),
    mnri_dom_t3 = mean(c(mnri1_t3, mnri2_t3, mnri3_t3), na.rm = TRUE)  )

db %>% select(mnri1_t1, mnri2_t1, mnri3_t1) %>% psych::alpha()
db %>% select(mnri1_t2, mnri2_t2, mnri3_t2) %>% psych::alpha()
db %>% select(mnri1_t3, mnri2_t3, mnri3_t3) %>% psych::alpha()


##############################################################################
# (B) MNRI: TOUGHNESS (items 4..6)
##############################################################################
db <- db %>%  rowwise() %>%  mutate(
    mnri_tough_t1 = mean(c(mnri4_t1, mnri5_t1, mnri6_t1), na.rm = TRUE),
    mnri_tough_t2 = mean(c(mnri4_t2, mnri5_t2, mnri6_t2), na.rm = TRUE),
    mnri_tough_t3 = mean(c(mnri4_t3, mnri5_t3, mnri6_t3), na.rm = TRUE)  )

db %>% select(mnri4_t1, mnri5_t1, mnri6_t1) %>% psych::alpha()
db %>% select(mnri4_t2, mnri5_t2, mnri6_t2) %>% psych::alpha()
db %>% select(mnri4_t3, mnri5_t3, mnri6_t3) %>% psych::alpha()


##############################################################################
# (C) MNRI: AVOIDANCE OF FEMININITY (items 7..9)
##############################################################################
db <- db %>%  rowwise() %>%  mutate(
    mnri_avoidfem_t1 = mean(c(mnri7_t1, mnri8_t1, mnri9_t1), na.rm = TRUE),
    mnri_avoidfem_t2 = mean(c(mnri7_t2, mnri8_t2, mnri9_t2), na.rm = TRUE),
    mnri_avoidfem_t3 = mean(c(mnri7_t3, mnri8_t3, mnri9_t3), na.rm = TRUE))

db %>% select(mnri7_t1, mnri8_t1, mnri9_t1) %>% psych::alpha()
db %>% select(mnri7_t2, mnri8_t2, mnri9_t2) %>% psych::alpha()
db %>% select(mnri7_t3, mnri8_t3, mnri9_t3) %>% psych::alpha()


##############################################################################
# (D) MNRI: RESTRICTIVE EMOTIONALITY (items 10..12)
##############################################################################
db <- db %>%  rowwise() %>%  mutate(
    mnri_restr_emot_t1 = mean(c(mnri10_t1, mnri11_t1, mnri12_t1), na.rm = TRUE),
    mnri_restr_emot_t2 = mean(c(mnri10_t2, mnri11_t2, mnri12_t2), na.rm = TRUE),
    mnri_restr_emot_t3 = mean(c(mnri10_t3, mnri11_t3, mnri12_t3), na.rm = TRUE)  )

db %>% select(mnri10_t1, mnri11_t1, mnri12_t1) %>% psych::alpha()
db %>% select(mnri10_t2, mnri11_t2, mnri12_t2) %>% psych::alpha()
db %>% select(mnri10_t3, mnri11_t3, mnri12_t3) %>% psych::alpha()


#############################################################################
# SELF-RESPECT (4 items: selfres1..4) 
#############################################################################
db <- db %>%
    rowwise() %>%
    mutate(
        selfres_t1 = mean(c(selfres1_t1, selfres2_t1, selfres3_t1, selfres4_t1), na.rm = TRUE),
        selfres_t2 = mean(c(selfres1_t2, selfres2_t2, selfres3_t2, selfres4_t2), na.rm = TRUE),
        selfres_t3 = mean(c(selfres1_t3, selfres2_t3, selfres3_t3, selfres4_t3), na.rm = TRUE)
    )

db %>% select(selfres1_t1, selfres2_t1, selfres3_t1, selfres4_t1) %>% psych::alpha()
db %>% select(selfres1_t2, selfres2_t2, selfres3_t2, selfres4_t2) %>% psych::alpha()
db %>% select(selfres1_t3, selfres2_t3, selfres3_t3, selfres4_t3) %>% psych::alpha()


#############################################################################
# OCCUPATIONAL VALUES (9 items)
#############################################################################
db <- db %>%
    rowwise() %>%
    mutate(
        occval_t1 = mean(c(occval1_t1, occval2_t1, occval3_t1, occval4_t1, occval5_t1,
                           occval6_t1, occval7_t1, occval8_t1, occval9_t1), na.rm = TRUE),
        occval_t2 = mean(c(occval1_t2, occval2_t2, occval3_t2, occval4_t2, occval5_t2,
                           occval6_t2, occval7_t2, occval8_t2, occval9_t2), na.rm = TRUE),
        occval_t3 = mean(c(occval1_t3, occval2_t3, occval3_t3, occval4_t3, occval5_t3,
                           occval6_t3, occval7_t3, occval8_t3, occval9_t3), na.rm = TRUE)
    )

db %>% select(occval1_t1:occval9_t1) %>% psych::alpha()
db %>% select(occval1_t2:occval9_t2) %>% psych::alpha()
db %>% select(occval1_t3:occval9_t3) %>% psych::alpha()


#############################################################################
# COLLECTIVE ANGST (3 items)
#############################################################################
db <- db %>%  rowwise() %>%  mutate(
    angst_t1 = mean(c(angst1_t1, angst2_t1, angst3_t1), na.rm = TRUE),
    angst_t2 = mean(c(angst1_t2, angst2_t2, angst3_t2), na.rm = TRUE),
    angst_t3 = mean(c(angst1_t3, angst2_t3, angst3_t3), na.rm = TRUE)  )

db %>% select(angst1_t1, angst2_t1, angst3_t1) %>% psych::alpha()
db %>% select(angst1_t2, angst2_t2, angst3_t2) %>% psych::alpha()
db %>% select(angst1_t3, angst2_t3, angst3_t3) %>% psych::alpha()


#############################################################################
# SELF-REPORT DEPRESSION (3 items: lonely, helpless, depressed)
#############################################################################
db <- db %>%  rowwise() %>%  mutate(
    dep_t1 = mean(c(lonely_t1, helpless_t1, depressed_t1), na.rm = TRUE),
    dep_t2 = mean(c(lonely_t2, helpless_t2, depressed_t2), na.rm = TRUE),
    dep_t3 = mean(c(lonely_t3, helpless_t3, depressed_t3), na.rm = TRUE)  )

db %>% select(lonely_t1, helpless_t1, depressed_t1) %>% psych::alpha()
db %>% select(lonely_t2, helpless_t2, depressed_t2) %>% psych::alpha()
db %>% select(lonely_t3, helpless_t3, depressed_t3) %>% psych::alpha()

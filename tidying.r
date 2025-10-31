#package------------------------
library(haven)
library(mice)
library(itsadug)
library(sjlabelled)
library(parallel)
library(doParallel)
library(lubridate)
library(boot)
library(relaimpo)
library(dominanceanalysis)
library(micemd)
library(ggsci)
library(grid)
library(gridExtra)
library(lemon)
library(striprtf)
library(xgboost)
library(sda)
library(caret)
library(pROC)
library(naivebayes)
library(nnet)
library(reticulate)
library(shapr)
library(ggridges)
library(DataDescription)
library(magrittr)
library(tidyverse)
library(anthroplus)

#import the data----------------
hbsc_2018 <- read_dta("E:/Data_backup/HBSC/HBSC_all/HBSC2018OAed1.dta")

#function-----------
#handle_tagged_na----------
handle_tagged_na <- function(x, var_name = NULL) {
  
  # Test if variable has tagged NAs
  if (any(is_tagged_na(x), na.rm = TRUE)) {
    # Print variable name if provided
    if (!is.null(var_name)) {
      cat("Variable with tagged NA found:", var_name, "\n")
    }
    
    # Handle based on variable type
    if (is.numeric(x)) {
      x[is_tagged_na(x)] <- 0
      if (!is.null(var_name)) {
        cat("  -> Replaced tagged NAs with 0 (numeric)\n")
      }
    } else if (is.logical(x)) {
      x[is_tagged_na(x)] <- FALSE
      if (!is.null(var_name)) {
        cat("  -> Replaced tagged NAs with FALSE (logical)\n")
      }
    } else if (is.factor(x)) {
      # Add "Not applicable" as a level if it doesn't exist
      if (!"Not applicable" %in% levels(x)) {
        levels(x) <- c(levels(x), "Not applicable")
      }
      x[is_tagged_na(x)] <- "Not applicable"
      if (!is.null(var_name)) {
        cat("  -> Replaced tagged NAs with 'Not applicable' (factor)\n")
      }
    } else if (is.character(x)) {
      x[is_tagged_na(x)] <- "Not applicable"
      if (!is.null(var_name)) {
        cat("  -> Replaced tagged NAs with 'Not applicable' (character)\n")
      }
    }
  }
  
  return(x)
}
#2018-----------------------
#handle_tagged_na----------
hbsc_2018 <- hbsc_2018 %>%
  mutate(across(everything(), handle_tagged_na))
#survey----
hbsc_2018 <- hbsc_2018 %>% mutate(
  survey_round = HBSC, 
  survey_year = year,
  survey_month = month,
  survey_country = countryno,
  survey_region = region,
  survey_weight = weight,
  unique_id = seqno_int,
  city_id = id1,
  school_id = id2,
  class_id = id3,
  pupil_id = id4,
)
#demographic------
hbsc_2018 <- hbsc_2018 %>% mutate(
  age_f = age,
  gender_girl = sex == 2, #1 boy 2 girl
  grade_cat = factor(grade, levels = c(1:3), 
                     labels = c("11 year old", "13 year old", "15 year old")),
  birth_year = yearbirth,
  birth_month = monthbirth,
  #birth_local = m133 == 1,
  #eat_with_parents_breadfast = factor(m11, levels = 1:6),
  #eat_with_parents_evening = factor(m12, levels = 1:6),
)  
#BMI-------
hbsc_2018 <- hbsc_2018 %>% mutate(
  weight = bodyweight,
  height = bodyheight,
  bmi = MBMI, 
  body_shape = factor(thinkbody, levels = 1:5, labels = c("Much too thin", "A bit too thin", "About right", "A bit too fat", "Much too fat")),
) 
#health behaviour--------
hbsc_2018 <- hbsc_2018 %>% mutate(
  #smoke-------
  smoke_day_lifetime = smokltm, #<<<<<<<<<<<<<<<<<<<
  smoke_past30 = smok30d_2,
  
  #alcohol---------
  alcohol_day_lifetime = alcltm, #<<<<<<<<<<<<<<<<<<<
  alcohol_past30 = alc30d_2,
  
  #Cannabis----------
  cann_lifetime = cannabisltm_2,
  cann_past30 = cannabis30d_2,
  
  #physical activity--------
  phy_activity = physact60,
  phy_activity_outshc_vigorous = timeexe,

)
#bully and fight----------------
hbsc_2018 <- hbsc_2018 %>% mutate(
  #physical_fight = fight12m,
  bully = factor(beenbullied, levels = c(1:5), 
                 labels = c("Haven't", "Once or twice", "2-3 times per month", "Once/week", "Several times/week")),
  bully_cyber = factor(cbeenbullied, levels = c(1:5), 
                       labels = c("Haven't", "Once or twice", "2-3 times per month", "Once/week", "Several times/week")),

  physical_fight = factor(fight12m, levels = c(1:5), 
                          labels = c("None", "1 time", "2 times", "3 times", "4 times or more")),
  injured = factor(injured12m, levels = c(1:5), 
                   labels = c("None", "1 time", "2 times", "3 times", "4 times or more")),
)
#friendship-----------
# https://bmchealthservres.biomedcentral.com/articles/10.1186/s12913-019-4162-6/tables/1
hbsc_2018 <- hbsc_2018 %>% mutate(
  friend_support_1 = friendhelp,
  friend_support_2 = friendcounton,
  friend_support_3 = friendshare,
  friend_support_4 = friendtalk,
)
#family support----------
#https://bmchealthservres.biomedcentral.com/articles/10.1186/s12913-019-4162-6/tables/1
#https://www.tandfonline.com/doi/10.1080/00224499.2024.2319245?url_ver=Z39.88-2003&rfr_id=ori:rid:crossref.org&rfr_dat=cr_pub%20%200pubmed
hbsc_2018 <- hbsc_2018 %>% mutate(
  family_support_1 = famhelp,
  family_support_2 = famsup,
  family_support_3 = famtalk,
  family_support_4 = famdec,
)

#living with, and communicate with parents------------------
hbsc_2018 <- hbsc_2018 %>% mutate(
  live_with_mother = motherhome1 == 1,
  live_with_father = fatherhome1 == 1,
  live_in_childhome = fosterhome1 == 1,
  
  comm_father = factor(talkfather, levels = c(1:5), 
                       labels = c("Very easy", "Easy", "Difficult", "Very difficult", "Don`t have or see")),
  comm_stepfather = factor(talkstepfa, levels = c(1:5), 
                           labels = c("Very easy", "Easy", "Difficult", "Very difficult", "Don`t have or see")),
  comm_mother = factor(talkmother, levels = c(1:5), 
                       labels = c("Very easy", "Easy", "Difficult", "Very difficult", "Don`t have or see")),
  comm_stepmother = factor(talkstepmo, levels = c(1:5), 
                           labels = c("Very easy", "Easy", "Difficult", "Very difficult", "Don`t have or see")),
)
#online communication----------
#https://www.tandfonline.com/doi/10.1080/00224499.2024.2319245?url_ver=Z39.88-2003&rfr_id=ori:rid:crossref.org&rfr_dat=cr_pub%20%200pubmed
hbsc_2018 <- hbsc_2018 %>% mutate(
  online_communicaiton_1 = emconlpref1,
  online_communicaiton_2 = emconlpref2,
  online_communicaiton_3 = emconlpref3,
  
)

#life satisfy (the higher the better), health status------
hbsc_2018 <- hbsc_2018 %>% mutate(
  life_satisfy = lifesat, 
  health_status = factor(health, levels = c(4, 3, 2, 1), labels = c("Poor", "Fair", "Good", "Excellent")),
  
#Family Affluence Scale-----------------
  fas_3_1 = fasfamcar - 1, 
  fas_3_2 = fasbathroom - 1,
  fas_3_3 = fascomputers - 1,
  fas_3_4 = fasbedroom - 1,
  fas_3_5 = fasdishwash - 1,
  fas_3_6 = fasholidays - 1,

)
#Intense social media use----------
#https://www.sciencedirect.com/science/article/pii/S1054139X20301075#sec1
hbsc_2018 <- hbsc_2018 %>% mutate(
  ismu_1 = emconlfreq1,
  ismu_2 = emconlfreq2,
  ismu_3 = emconlfreq3,
  ismu_4 = emconlfreq4,
)

#Problematic social media----------------------
#https://onlinelibrary.wiley.com/doi/10.1111/add.15709
# https://www.sciencedirect.com/science/article/pii/S1054139X20301075#sec1
hbsc_2018 <- hbsc_2018 %>% mutate(
  psmu_1 = emcsocmed1 == 2, #<<<<<<<<<<<<<<<<<<<<<
  psmu_2 = emcsocmed2 == 2,
  psmu_3 = emcsocmed3 == 2,
  psmu_4 = emcsocmed4 == 2,
  psmu_5 = emcsocmed5 == 2,
  psmu_6 = emcsocmed6 == 2,
  psmu_7 = emcsocmed7 == 2,
  psmu_8 = emcsocmed8 == 2,
  psmu_9 = emcsocmed9 == 2,
)

#psychosomatic health complaints, the higher the less--------------
hbsc_2018 <- hbsc_2018 %>% mutate(
  psy_com_1 = abs(feellow - 5),
  psy_com_2 = abs(irritable - 5),
  psy_com_3 = abs(nervous - 5),
  psy_com_4 = abs(sleepdificulty - 5),
  psy_com_5 = abs(dizzy - 5),
  psy_com_6 = abs(headache - 5),
  psy_com_7 = abs(stomachache - 5),
  psy_com_8 = abs(backache - 5),
)
#school environmental--------------
#https://www.com.cuhk.edu.hk/publication/annisa-journal-2024-social.pdf
#https://www.tandfonline.com/doi/10.1080/00224499.2024.2319245?url_ver=Z39.88-2003&rfr_id=ori:rid:crossref.org&rfr_dat=cr_pub%20%200pubmed
hbsc_2018 <- hbsc_2018 %>% mutate(
  liking_school = factor(likeschool, levels = c(1:4),
                         labels = c("Like a lot", "Like a bit", "Not very much", "Not at all")),
  presure_from_schoolwork = factor(schoolpressure, levels = c(1:4),
                                   labels = c("Not at all", "A little", "Some", "A lot")),
  student_enjoy_together = factor(studtogether, levels = c(1:5),
                                  labels = c("Strongly agree", "Agree", "Neither/nor", "Disagree", "Strongly disagree")),
  student_helpful = factor(studhelpful, levels = c(1:5),
                           labels = c("Strongly agree", "Agree", "Neither/nor", "Disagree", "Strongly disagree")),
  student_accept_me = factor(studaccept, levels = c(1:5),
                             labels = c("Strongly agree", "Agree", "Neither/nor", "Disagree", "Strongly disagree")),
  teacher_accept_me = factor(teacheraccept, levels = c(1:5),
                             labels = c("Strongly agree", "Agree", "Neither/nor", "Disagree", "Strongly disagree")),
  teacher_care_me = factor(teachercare, levels = c(1:5),
                           labels = c("Strongly agree", "Agree", "Neither/nor", "Disagree", "Strongly disagree")),
  teacher_trust = factor(teachertrust, levels = c(1:5),
                         labels = c("Strongly agree", "Agree", "Neither/nor", "Disagree", "Strongly disagree")),
)

#Parental socioeconomic status (SES) was assessed using the Family Affluence Scale (FAS) III.
#DOI: 10.1186/s12889-021-11968-2

  
#dat_hbsc------------------
dat_hbsc <- hbsc_2018 %>% select(age_f:teacher_trust, weight) 

#missing perc by row-----
dat_hbsc <- dat_hbsc %>% mutate(miss_perc = rowSums(is.na(.))/ ncol(.) * 100)
dat_hbsc <- dat_hbsc %>% mutate(keep = miss_perc <= 30) %>% 
  filter(keep == TRUE)

#impute the data-------
dat_hbsc <- remove_all_labels(dat_hbsc)
set.seed(1234)
imputed_Data <- mice(dat_hbsc,
                     #nnodes = 10, 
                     m = 1, maxit = 1, seed = 500)
dat_hbsc <- complete(imputed_Data)
# dat_hbsc <- bind_cols(complete(imputed_Data), 
#                       dat_hbsc %>% select(survey_country, school_id, class_id))
#dat_backup <- dat_hbsc, is the imputed data


#calculate the index------------------------------
dat_hbsc <- dat_hbsc %>% mutate(
  fas_f = fas_3_1 + fas_3_2 + fas_3_3 + fas_3_4 + fas_3_5 + fas_3_6,
  psy_com_f = psy_com_1 + psy_com_2 + psy_com_3 + psy_com_4 + psy_com_5 + psy_com_6 + psy_com_7 + psy_com_8,
  multi_psy_num = pmap_dbl(list(psy_com_1 >= 4,
                                psy_com_2 >= 4,
                                psy_com_3 >= 4,
                                psy_com_4 >= 4,
                                psy_com_5 >= 4,
                                psy_com_6 >= 4,
                                psy_com_7 >= 4,
                                psy_com_8 >= 4),
                           sum, na.rm = TRUE),
  multi_psy = multi_psy_num >= 2,
  friend_support = friend_support_1 + friend_support_2 + friend_support_3 + friend_support_4,
  family_support = family_support_1 + family_support_2 + family_support_3 + family_support_4,
  online_communicaiton = online_communicaiton_1 + online_communicaiton_2 + online_communicaiton_3,
  ismu_f = ismu_1 + ismu_2 + ismu_3 + ismu_4,
  psmu_f = psmu_1 + psmu_2 + psmu_3 + psmu_4 + psmu_5 + psmu_6 + psmu_7 + psmu_8 + psmu_9,
  student_support_1 = 6 - as.numeric(student_enjoy_together),
  student_support_2 = 6 - as.numeric(student_helpful),
  student_support_3 = 6 - as.numeric(student_accept_me),
  student_support = student_support_1 + student_support_2 + student_support_3,
  
  teacher_support_1 = 6 - as.numeric(teacher_accept_me),
  teacher_support_2 = 6 - as.numeric(teacher_care_me),
  teacher_support_3 = 6 - as.numeric(teacher_trust),
  teacher_support = teacher_support_1 + teacher_support_2 + teacher_support_3,
  
)

dat_hbsc <- dat_hbsc %>% mutate(
  grade_cat = factor(grade_cat, labels = c("Grade 5 (with age around 11)", 
                                           "Grade 7 (with age around 13)", 
                                           "Grade 9 (with age around 15)"))
)

#add zbmi-----------------
dat_hbsc <- dat_hbsc %>% mutate(
  sex = ifelse(gender_girl == TRUE, "f", "m"),
)

mdat <- dat_hbsc %$% anthroplus_zscores(
  sex = sex,
  age_in_months = age_f * 12,
  height_in_cm = height,
  weight_in_kg = weight,
)

dat_hbsc$zbmi <- mdat$zbfa

dat_hbsc <- dat_hbsc %>% mutate(
  zbmi_cat = case_when(
    round(zbmi, 2) <= -2 ~ "Thinness",
    #between(round(zbmi, 2), -2.99, -2) ~ "Thinness",
    between(round(zbmi, 2), -1.99, -1) ~ "Underweight",
    between(round(zbmi, 2), -0.99, 0.99) ~ "Normal weight",
    between(round(zbmi, 2), 1, 1.99) ~ "Overweight",
    #between(round(zbmi, 2), 2, 2.99) ~ "Obese",
    round(zbmi, 2) >= 2 ~ "Obese"
  )) %>% 
  ungroup()

dat_hbsc <- dat_hbsc %>% mutate(
  zbmi_cat2 = factor(zbmi_cat, 
                     levels = c("Thinness", "Underweight", "Normal weight", "Overweight", "Obese")),
)



#dat_miss---------
dat_miss <- dat_hbsc %>% select(str_variables, outc = multi_psy)
variables_to_exclude <- c("zbmi_cat2", "cann_past30", "comm_stepfather", "comm_stepmother", "online_communicaiton", "fas_f")
str_variables_filtered <- setdiff(str_variables, variables_to_exclude)

dat_miss <- dat_miss %>% mutate(
  miss = pmap_lgl(select(., all_of(c(str_variables_filtered, "outc"))), ~any(is.na(c(...))))
)

#dat_use------------------------
dat_use <- dat_hbsc %>% select(
  age_f, gender_girl, grade_cat, body_shape, zbmi_cat2,  fas_f, 
  smoke_past30, alcohol_past30, cann_past30, phy_activity, phy_activity_outshc_vigorous,
  ismu_f, psmu_f, 
  bully, bully_cyber, physical_fight, injured, 
  friend_support, family_support, student_support, teacher_support,
  live_with_mother, live_with_father, live_in_childhome,
  comm_father, comm_stepfather, comm_mother, comm_stepmother, online_communicaiton,
  liking_school, presure_from_schoolwork, 
  outc = multi_psy
)

dat_use <- dat_use %>% mutate(outc = factor(outc, levels = c(FALSE, TRUE), labels = c("No", "Yes")))
dat_use <- dat_use %>% mutate(
  smoke_past30 = factor(smoke_past30, levels = 1:7, 
                        labels = c("Never", "1-2 days", "3-5 days", "6-9 days", "10-19 days",
                                   "20-29 days", "30-31 days")),
  alcohol_past30 = factor(alcohol_past30, levels = 1:7, 
                          labels = c("Never", "1-2 days", "3-5 days", "6-9 days", "10-19 days",
                                     "20-29 days", "30-31 days")),
  cann_past30 = factor(cann_past30, levels = 1:7, 
                       labels = c("Never", "1-2 days", "3-5 days", "6-9 days", "10-19 days",
                                  "20-29 days", "30-31 days")),
)



dat_use2 <- dat_use %>% mutate(
  body_shape = as.numeric(body_shape),
  zbmi_cat2  = as.numeric(zbmi_cat2),
  bully = as.numeric(bully),
  cann_past30 = as.numeric(cann_past30),
  smoke_past30 = as.numeric(smoke_past30),
  alcohol_past30 = as.numeric(alcohol_past30),
  bully_cyber = as.numeric(bully_cyber),
  physical_fight = as.numeric(physical_fight),
  injured = as.numeric(injured),
  comm_father = as.numeric(comm_father),
  comm_stepfather = as.numeric(comm_stepfather),
  comm_mother = as.numeric(comm_mother),
  comm_stepmother = as.numeric(comm_stepmother),
  liking_school = as.numeric(liking_school),
  presure_from_schoolwork = as.numeric(presure_from_schoolwork)
)



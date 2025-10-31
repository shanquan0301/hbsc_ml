#str_formula, and full variables, str_variables (all)----------
str_formula <- "outc ~ body_shape + zbmi_cat2 + fas_f + 
  smoke_past30 + alcohol_past30 + cann_past30 + phy_activity + phy_activity_outshc_vigorous + 
  ismu_f + psmu_f + 
  bully + bully_cyber + physical_fight + injured + 
  friend_support + family_support + student_support + teacher_support + 
  live_with_mother + live_with_father + live_in_childhome + 
  comm_father + comm_stepfather + comm_mother + comm_stepmother + online_communicaiton + 
  liking_school + presure_from_schoolwork"

str_variables <- all.vars(as.formula(str_formula)[[3]])

#res_final-------
res_final <- list()

#girl,grade 9--------------
gender <- "TRUE"
grade <- "Grade 9 (with age around 15)"
source("./ml.r")

#girl,grade 7--------------
gender <- "TRUE"
grade <- "Grade 7 (with age around 13)"
source("./ml.r")

#girl,grade 5--------------
gender <- "TRUE"
grade <- "Grade 5 (with age around 11)"
source("./ml.r")

#boy,grade 9--------------
gender <- "FALSE"
grade <- "Grade 9 (with age around 15)"
source("./ml.r")

#boy,grade 7--------------
gender <- "FALSE"
grade <- "Grade 7 (with age around 13)"
source("./ml.r")

#boy,grade 5--------------
gender <- "FALSE"
grade <- "Grade 5 (with age around 11)"
source("./ml.r")


names(res_final) <- c("girl", "boy")
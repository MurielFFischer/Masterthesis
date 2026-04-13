
#this code needs to be run, after 01a

# load packages 
library(stringr)
library(readxl)
library(purrr)
library(writexl)
library(lme4)
library(tidyverse)
library(psych)
library(tidyr)
library(report)
library(car)
library(dplyr)

#sessionInfo() 
#packageVersion() #Info for the results section
#citation()

#set working directory
setwd("path")

#read in data
dat_raw <- read.csv("Group data 161023.csv")
dat_trait <- read.csv("Data_Trait questionnaire.csv")
dat_slf <- read.csv("Data_other rating 161023.csv")
dat_otr <- read.csv("Data_self rating 161023.csv")

dat_sp <- dat_raw %>% mutate(ID = mergeID) %>% group_by(ID) %>% ungroup() %>% select(ID, session, session_time, gender,age, groupID, S8I_dut_s_slf:S8I_soc_s_slf)

#save raw data
writexl::write_xlsx(dat_sp, "states_sipe_raw.xlsx") #raw = before data exclusion + all participants

#data set for data preparation states
dat_states_raw <- dat_sp %>% select(-gender,-age, session, session_time, groupID) #de-select irrelevant info

dat_info <- dat_raw %>% select(gender,age, mergeID, groupID, session, session_time) %>% mutate(ID = mergeID)

####################################################### 
############## Data Preparation States ################
####################################################### 

##### delete participants that does not fulfill the preregistered criteria of data quality ####
# 2: no variance of the entire experience sampling survey 
# 3: no variance of the individual assessment of the personality state items on one measurement occasion
# 4: less than 12 measurement occasions 
# 5: more than 25 % missing responses 

#### 2: no variance of the entire experience sampling survey 

psych::describe(dat_states_raw) #all items have variance 

#### 3: no variance at the within-person level across all questionnaires per measurement occasion
no_var_states <- dat_states_raw %>%
  group_by(ID, session, session_time, groupID) %>%
  summarize(var_items = var(unlist(across(starts_with("S8I_")), use.names = FALSE), na.rm = TRUE)) %>% 
  filter(var_items <= 0)

unique_ids_no_var <- no_var_states %>%
  summarize(n_distinct(ID)) #14 individual participants and a total of 31 assessment points/reports are excluded

dat_states_raw <- anti_join(dat_states_raw, no_var_states, by = c("ID", "session", "session_time", "groupID")) #Exclude participants and assessment points with no var

#### 4: less than 12 measurement occasions 

dat_states_less_12 <- dat_states_raw %>%
  group_by(ID) %>%
  filter(n() < 12) # Exclude participants who participated in fewer than four group meetings

unique_ids <- dat_states_less_12 %>%
  summarize(n_distinct(ID)) # 27 participants are excluded based on this criteria 

dat_states_raw <- anti_join(dat_states_raw, dat_states_less_12, by = c("ID", "session", "session_time", "groupID")) #exclude IDs with less than 12 measurement occasions 
#### 5: more than 25 % missing responses 

# calculate percentage of missing values for each participant
missing_perc <- dat_states_raw %>% 
  group_by(ID, session, session_time, groupID) %>% 
  summarize(missings = sum(is.na(across(starts_with("S8I_"))))) %>% 
  summarize(missing_perc = sum(missings) /(8 * 100)) %>% 
  filter(missing_perc > 25) %>%
  ungroup() #none

#dat_states_raw <- anti_join(dat_states_raw, missing_perc, by = c("ID", "session", "session_time", "groupID")) #unnecessary as there is none

####################################################### 
#After the exclusion criteria has been applied the state data set has a total of 3130 observations

number_of_participants_2 <- dat_states_raw %>%
  summarize(n_distinct(ID)) #The final data set has a total number of 186 participants

#Conclusion: After all exclusion criteria has been applied (except the #1), 28 participants were excluded
####################################################### 
#################### missing data  ####################
####################################################### 

# 1: 20% of missing values are permitted per state scale and measurement occurrence, otherwise set to NA

#doing the same as before, just in the dataset, where we already excluded some participants
missings <-  dat_states_raw %>% 
  group_by(ID, session, session_time, groupID) %>% 
  summarize(missings = sum(is.na(across(starts_with("S8I_"))))) %>% 
  summarize(missing_sp = sum(missings) /(8 * 100)) %>% 
  filter(missing_sp > 20)

# Set the values to NA in the original data based on the filtered IDs
#dat_states_raw <- dat_states_raw %>% mutate(across(starts_with("S8I"), ~ ifelse(ID %in% missings$ID & session %in% missings$session & session_time %in% missings$session_time, NA, .)))

####################################################### 
#### filter from the other datasets and save###########
####################################################### 

# I needed to take out happiness again
dat_hap <- dat_raw %>% mutate(ID = mergeID) %>% select(ID, session, session_time, groupID, EP_hap_1_s_slf)

dat_emotions <- dat_raw %>% mutate(ID = mergeID) %>% select(ID, session, session_time, groupID, EP_hap_1_s_slf)


#read in final narc states
narc_states <- read_excel("states_narc_all.xlsx") #read in the states (as you need to filter, the participants here)
inner_join_result1 <- inner_join(narc_states, dat_states_raw, by = c("ID", "session", "session_time", "groupID"))
number_of_participants_final <- inner_join_result1 %>%
  summarize(n_distinct(ID)) #183 pariticipants in the final dataset

inner_join_result1 <- inner_join(inner_join_result1, dat_hap, by = c("ID", "session", "session_time", "groupID")) #include happiness

writexl::write_xlsx(inner_join_result1, "states_cleaned.xlsx")

inner_join_result_info <- inner_join(inner_join_result1, dat_info, by = c("ID", "session", "session_time", "groupID"))
#inner_join_result_info <- inner_join(inner_join_result1, dat_hap, by = c("ID", "session", "session_time", "groupID")) #include happiness

writexl::write_xlsx(inner_join_result_info, "states_cleaned_info.xlsx")

## can potentially be deleted or put in the demos (all below)
names(inner_join_result1)
dat_emotions <- dat_raw %>% mutate(ID = mergeID) %>% select(ID, session, session_time, groupID, contains("EP_"))
dat_emotions1 <- inner_join_result1 %>% select(-EP_hap_1_s_slf)

data_emotions <- inner_join(dat_emotions1, dat_emotions, by = c("ID", "session", "session_time", "groupID")) #include happiness
names(data_emotions)

data_emotions_means <- data_emotions %>% group_by(ID) %>%
  summarise(mean_happy = mean(EP_hap_1_s_slf, na.rm = T),
            mean_sad = mean(EP_sad_2_s_slf, na.rm = T),
            mean_anger = mean(EP_ang_3_s_slf, na.rm = T),
            mean_disgust = mean(EP_dis_4_s_slf, na.rm = T),
            mean_surprise = mean(EP_sur_5_s_slf, na.rm = T),
            mean_fear = mean(EP_fea_6_s_slf, na.rm = T),
            mean_dut = mean(S8I_dut_s_slf, na.rm = T),
            mean_int = mean(S8I_int_s_slf, na.rm = T),
            mean_adv = mean(S8I_adv_s_slf, na.rm = T),
            mean_mat = mean(S8I_mat_s_slf, na.rm = T),
            mean_pos = mean(S8I_pos_s_slf, na.rm = T),
            mean_neg = mean(S8I_neg_s_slf, na.rm = T),
            mean_dec = mean(S8I_dec_s_slf, na.rm = T),
            mean_soc = mean(S8I_soc_s_slf, na.rm = T)) %>%
  ungroup()

pairs.panels(data_emotions_means[, -1])


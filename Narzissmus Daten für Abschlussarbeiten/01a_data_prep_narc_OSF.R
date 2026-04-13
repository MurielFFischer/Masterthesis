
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

#select relevant info
dat_trait_raw <- dat_trait %>% select(., ID, FFNI_ext_exh_1_t:NARQ_S_riv_6_t)
info_trait <- dat_trait %>% select(ID, gender, age)
dat_states_raw <- dat_raw %>% mutate(ID = mergeID) %>% select(ID, gender,age, groupID, session, session_time, NGS_1_s_slf:NARQ_S_riv_6_s_slf, FFNISF_ant_exp_12_s_slf:FFNISF_neu_dis_60_s_slf, PNI_vul_gf_1_s_slf:PNI_gra_exp_54_s_slf)
dat_sp <- dat_raw %>% mutate(ID = mergeID) %>% select(ID, gender,age, groupID, session, session_time, S8I_dut_s_slf:S8I_soc_s_slf)

#add assessment time per person in states
dat_states_info <- dat_raw %>% mutate(ID = mergeID) %>% group_by(ID) %>% ungroup() %>% select(ID, session, session_time, everything(), -mergeID) #a total of 3337 observations in the initial state dataset

#save raw data
writexl::write_xlsx(dat_states_raw, "states_narc_raw.xlsx")
writexl::write_xlsx(dat_trait_raw, "traits_narc_raw.xlsx") #raw = before data exclusion + all participants

#data set for data preparation states (HERE!!!!!)
dat_states_raw <- dat_states_info %>% select(-gender,-age, groupID, session, session_time, -zoom_proxy_id, -att_fq, -sessiondate) %>% select(., -contains("_aggr_")) #de-select irrelevant info

#Number of participants 
trait_number_of_participants <- dat_trait_raw %>%
  summarize(n_distinct(ID)) %>% pull() #a total of 384 participants in the initial trait dataset
state_number_of_participants <- dat_states_raw %>%
  summarize(n_distinct(ID)) %>% pull() #a total of 216 participants in the initial state dataset

####################################################### 
############## Data Preparation Traits ################
####################################################### 

##### delete participants that does not fulfill the preregistered criteria of data quality ####

# 1: no completion of the pre-evaluation
# ??? dat_trait_all <- dat_trait_raw[!is.na(as.Date(dat_trait_raw$ended)),] -- This would just select those, who have finished the trait assessment - as the data is cleaned already, all have
common_ids <- intersect(dat_trait_raw$ID, dat_states_raw$ID)
common_ids #216 common IDs
ids_not_in_both <- setdiff(union(dat_states_raw$ID, dat_trait_raw$ID), intersect(dat_states_raw$ID, dat_trait_raw$ID))
ids_not_in_both 

# subset dat_trait and dat_state based on common IDs
dat_trait <- dat_trait_raw[dat_trait_raw$ID %in% common_ids, ] #This data set will be used for the state-trait correlations)
dat_trait_info <- inner_join(dat_trait,info_trait, by = "ID")
writexl::write_xlsx(dat_trait_info, "traits_narc_raw_common.xlsx")

dat_states_common <- dat_states_raw[dat_states_raw$ID %in% common_ids, ]
dat_trait_not_in_state <- dat_trait_raw[dat_trait_raw$ID %in% ids_not_in_both, ] # 165 participants completed the pre-evaluation, but did not participate in state ratings

####################################################### 
############## Data Preparation States ################
####################################################### 

##### delete participants that does not fulfill the preregistered criteria of data quality ####
# 1: no completion of  pre-evaluation (Traits data) --> cant be present in the states data 
# 2: no variance of the entire experience sampling survey 
# 3: no variance of the individual assessment of the personality state items on one measurement occasion
# 4: less than 12 measurement occasions 
# 5: more than 25 % missing responses 

#### 1: no completion of pre-evalution
dat_states_not_in_trait <- dat_states_raw[dat_states_raw$ID %in% ids_not_in_both, ] #0 people

#### 2: no variance of the entire experience sampling survey 

psych::describe(dat_states_raw) #all items have variance 

#### 3: no variance at the within-person level across all questionnaires per measurement occasion
## Note - we don't check the variance for each questionnaire separately, as some questionnaires only assess one narcissism facet, however we are interested wheater a person has no variance across all narcissism states (thus across all narcissism measures)

questionnaire_prefixes <- c("FFNISF_", "PNI_", "NARQ_", "NVS_", "NGS_") #questionnaire prefixes

no_var_states <- dat_states_raw %>%
  select(ID, starts_with(questionnaire_prefixes), session, session_time, groupID) %>%
  group_by(ID, session, session_time, groupID) %>%
  summarize(var_items = var(unlist(across(starts_with(questionnaire_prefixes)), use.names = FALSE), na.rm = TRUE)) %>% 
  filter(var_items <= 0)

unique_ids_no_var <- no_var_states %>%
  summarize(n_distinct(ID)) #14 individual participants and a total of 31 assessment points/reports are excluded

dat_states_raw <- anti_join(dat_states_raw, no_var_states, by = c("ID", "session", "session_time", "groupID")) #Exclude participants and assessment points with no var

#### 4: less than 12 measurement occasions 

dat_states_less_12 <- dat_states_raw %>%
  group_by(ID) %>%
  filter(n() < 12) #%>% filter(ID != "R49Y04H")# Exclude participants who participated in fewer than four group meetings

unique_ids <- dat_states_less_12 %>%
  summarize(n_distinct(ID)) # 27 participants are excluded based on this criteria 

dat_states_raw <- anti_join(dat_states_raw, dat_states_less_12, by = c("ID", "session", "session_time", "groupID")) #Exclude participants with less than 12 measurement points


#### 5: more than 25 % missing responses -- This is now difficult as in the PNI and FFNISF, they only had a 6 fixed and three random items
# planned missingness design: only 9 out of 62 items for FFNISF; and 9 out of 54 items of the PNI

ffnisf_missings <- dat_states_raw %>% select( ID, session, session_time, groupID, starts_with("FFNISF_")) %>% 
  group_by(ID, session, session_time, groupID) %>% 
  summarize(ffnisf_missing_items = sum(is.na(across(starts_with("FFNISF_"))))-51) #I subtract the random NA that they are supposed to have
pni_missings <- dat_states_raw %>% select( ID, session, session_time,groupID, starts_with("PNI_")) %>%
  group_by(ID, session, session_time, groupID) %>% 
  summarize(pni_missing_items = sum(is.na(across(starts_with("PNI_"))))-45) #I subtract the random NA that they are supposed to have
nvs_missings <- dat_states_raw %>% select( ID, session, session_time,groupID, starts_with("NVS_")) %>% 
  group_by(ID, session, session_time, groupID) %>% 
  summarize(nvs_missing_items = sum(is.na(across(starts_with("NVS_")))))
ngs_missings <- dat_states_raw %>% select( ID, session, session_time,groupID, starts_with("NGS_")) %>% 
  group_by(ID, session, session_time, groupID) %>% 
  summarize(ngs_missing_items = sum(is.na(across(starts_with("NGS_")))))
narq_missings <- dat_states_raw %>% select( ID, session, session_time,groupID, starts_with("NARQ_")) %>% 
  group_by(ID, session, session_time, groupID) %>% 
  summarize(narq_missing_items = sum(is.na(across(starts_with("NARQ_"))))) # calculate number of missing values for each questionnaire separately


# join the missings data frames
missings <- full_join(ffnisf_missings, pni_missings, by = c("ID", "session", "session_time", "groupID")) %>% 
  full_join(nvs_missings, by = c("ID", "session", "session_time", "groupID")) %>% 
  full_join(ngs_missings, by = c("ID", "session", "session_time", "groupID")) %>% 
  full_join(narq_missings, by = c("ID", "session", "session_time", "groupID")) %>% 
  group_by(ID, session, session_time, groupID) %>% 
  mutate(total_missings = narq_missing_items + ngs_missing_items + nvs_missing_items + pni_missing_items + ffnisf_missing_items) %>%
  ungroup()

# calculate percentage of missing values for each participant
missing_perc <- missings %>% 
  group_by(ID, session, session_time, groupID) %>% 
  summarize(missing_perc = sum(total_missings) /(51 * 100)) %>% #51 is the total of state items (9+9+11+16+6)
  filter(missing_perc > 25) 

dat_states_raw <- anti_join(dat_states_raw, missing_perc, by = c("ID", "session", "session_time", "groupID"))
####################################################### 
#After the exclusion criteria has been applied the state data set has a total of 3130 observations

number_of_participants_2 <- dat_states_raw %>%
  summarize(n_distinct(ID)) #The final data set has a total number of 189 participants

#Conclusion: After all exclusion criteria has been applied (except the #1), 28 participants were excluded
####################################################### 
#################### missing data  ####################
####################################################### 

# 1: 20% of missing values are permitted per state scale and measurement occurrence, otherwise set to NA

#doing the same as before, just in the dataset, where we already excluded some participants
ffnisf_missings <- dat_states_raw %>% select( ID, session, session_time,groupID, starts_with("FFNISF_")) %>% 
  group_by(ID, session, session_time, groupID) %>% 
  summarize(ffnisf_missing_items = sum(is.na(across(starts_with("FFNISF_"))))-51) #I subtract the random NA that they are supposed to have
pni_missings <- dat_states_raw %>% select( ID, session, session_time,groupID, starts_with("PNI_")) %>%
  group_by(ID, session, session_time, groupID) %>% 
  summarize(pni_missing_items = sum(is.na(across(starts_with("PNI_"))))-45) #I subtract the random NA that they are supposed to have
nvs_missings <- dat_states_raw %>% select( ID, session, session_time,groupID, starts_with("NVS_")) %>% 
  group_by(ID, session, session_time, groupID) %>% 
  summarize(nvs_missing_items = sum(is.na(across(starts_with("NVS_")))))
ngs_missings <- dat_states_raw %>% select( ID, session, session_time,groupID, starts_with("NGS_")) %>% 
  group_by(ID, session, session_time, groupID) %>% 
  summarize(ngs_missing_items = sum(is.na(across(starts_with("NGS_")))))
narq_missings <- dat_states_raw %>% select( ID, session, session_time,groupID, starts_with("NARQ_")) %>% 
  group_by(ID, session, session_time, groupID) %>% 
  summarize(narq_missing_items = sum(is.na(across(starts_with("NARQ_"))))) 

missings <- full_join(ffnisf_missings, pni_missings, by = c("ID", "session", "session_time", "groupID")) %>% 
  full_join(nvs_missings, by = c("ID", "session", "session_time", "groupID")) %>% 
  full_join(ngs_missings, by = c("ID", "session", "session_time", "groupID")) %>% 
  full_join(narq_missings, by = c("ID", "session", "session_time", "groupID")) %>% 
  group_by(ID, session, session_time, groupID) %>% 
  mutate(total_missings = narq_missing_items + ngs_missing_items + nvs_missing_items + pni_missing_items + ffnisf_missing_items) %>%
  ungroup()

missing_perc_20 <- missings %>% 
  group_by(ID, session, session_time, groupID) %>% 
  summarize(missing_FFNI = sum(ffnisf_missing_items) /(9 * 100), 
            missing_PNI = sum(pni_missing_items) /(9 * 100), 
            missing_NVS = sum(nvs_missing_items) /(11 * 100), 
            missing_NGS = sum(ngs_missing_items) /(16 * 100), 
            missing_NARQ = sum(narq_missing_items) /(6 * 100))

# I filter out the IDs and sessions and times based on our criteria
filtered_FFNI <- missing_perc_20 %>% filter(missing_FFNI > 20)
filtered_PNI <- missing_perc_20 %>% filter(missing_PNI > 20)
filtered_NGS <- missing_perc_20 %>% filter(missing_NGS > 20)
filtered_NARQ <- missing_perc_20 %>% filter(missing_NARQ > 20)
filtered_NVS <- missing_perc_20 %>% filter(missing_NVS > 20)

# Set the values to NA in the original data based on the filtered IDs - but there is none, so you can skip this step
dat_states_raw <- dat_states_raw %>%
  mutate(
    across(starts_with("FFNISF"), ~ ifelse(ID %in% filtered_FFNI$ID & session %in% filtered_FFNI$session & session_time %in% filtered_FFNI$session_time, NA, .)),
    across(starts_with("PNI"), ~ ifelse(ID %in% filtered_PNI$ID & session %in% filtered_PNI$session  & session_time %in% filtered_PNI$session_time, NA, .)),
    across(starts_with("NGS"), ~ ifelse(ID %in% filtered_NGS$ID & session %in% filtered_NGS$session  & session_time %in% filtered_NGS$session_time, NA, .)),
    across(starts_with("NARQ"), ~ ifelse(ID %in% filtered_NARQ$ID & session %in% filtered_NARQ$session  & session_time %in% filtered_NARQ$session_time, NA, .)),
    across(starts_with("NVS"), ~ ifelse(ID %in% filtered_NVS$ID & session %in% filtered_NVS$session  & session_time %in% filtered_NVS$session_time, NA, .))
  )

####################################################### 
############## merge & save dataset  ##################
####################################################### 

#Final Join for traits 
common_ids_2 <- intersect(dat_trait_info$ID, dat_states_raw$ID)
dat_trait_info <- dat_trait_info %>% filter(ID %in% common_ids_2)

#Add groupID
match_indices <- match(common_ids_2, dat_states_raw$ID)
dat_trait_info$groupID <- dat_states_raw$groupID[match_indices]
dat_trait_info <- dat_trait_info %>% select(groupID, ID, age, gender, everything())
############## compute mean scores for traits ##################

#I select the means per person

#FFNISF
dat_trait_info <- dat_trait_info %>%
  mutate(across(3:124, as.numeric))
dat_trait_info <- dat_trait_info %>%
  mutate(FFNI_antag_mean_t = rowMeans(select(., contains("_ant_")), na.rm = TRUE))
dat_trait_info <- dat_trait_info %>%
  mutate(FFNI_extra_mean_t = rowMeans(select(., contains("_ext_")), na.rm = TRUE))
dat_trait_info<- dat_trait_info %>%
  mutate(FFNI_neuro_mean_t = rowMeans(select(., contains("_neu_")), na.rm = TRUE))
#NARQ
dat_trait_info <- dat_trait_info %>%
  mutate(NARQ_admiration_mean_t = rowMeans(select(., contains("_adm_")), na.rm = TRUE))
dat_trait_info <- dat_trait_info %>%
  mutate(NARQ_rivalry_mean_t = rowMeans(select(., contains("_riv_")), na.rm = TRUE))
#PNI
dat_trait_info <- dat_trait_info%>%
  mutate(PNI_vulnerable_mean_t = rowMeans(select(., contains("_vul_"), -contains("vul_ssse_")), na.rm = TRUE))
dat_trait_info <- dat_trait_info %>%
  mutate(PNI_grandiose_mean_t = rowMeans(select(., contains("_gra_"), contains("vul_ssse_")), na.rm = TRUE))

writexl::write_xlsx(dat_trait_info, "traits_narc.xlsx") #after data exclusion, the common ones

####################################################### 
###### merge random items + compute state means #######
####################################################### 

dat1 <- dat_states_raw
dat <- dat_states_raw
dat <- dat %>% select(-contains("mean"))
#FFNISF - The data contains 2 fixed items and 1 random item per facet; I will collapse the random item per facet into one; however some participnats appear to have more than one random item, so I needed to split them again
#Agentic Extraversion

#create one item for the random items
FFNI_extra3 <- dat %>% 
  select(ID, session, session_time, groupID, contains("_ext_"), -contains("random_"), -contains("PP"), -contains("PS")) %>% 
  select(-FFNISF_ext_asg_20_s_slf, -FFNISF_ext_man_28_s_slf) %>% #de-select fixed items
  unite(col = FFNI_extra_3, 5:22, sep = "", remove = TRUE) %>%
  mutate(FFNI_extra_3 = gsub("NA", "", FFNI_extra_3))
# split numbers greater than 10 into two columns
split_nums_FFNIex <- strsplit(FFNI_extra3$FFNI_extra_3, "(?<=\\d)(?=[^\\d ])|(?<=[^\\d ])(?=\\d)", perl=TRUE)
FFNI_extra3$FFNI_extra_3 <- sapply(split_nums_FFNIex, function(x) ifelse(any(as.numeric(x) > 10), floor(as.numeric(x)/10), min(as.numeric(x))))
FFNI_extra3$FFNI_extra_4 <- sapply(split_nums_FFNIex, function(x) ifelse(any(as.numeric(x) > 10), as.numeric(x) %% 10, NA)) 
#select the fixed items 
FFNI_extra12 <- dat %>% select (ID,session, session_time,groupID, FFNISF_ext_asg_20_s_slf, FFNISF_ext_man_28_s_slf) %>% 
  mutate(FFNI_extra_1 = FFNISF_ext_asg_20_s_slf, FFNI_extra_2 = FFNISF_ext_man_28_s_slf) %>%       select(-FFNISF_ext_asg_20_s_slf, -FFNISF_ext_man_28_s_slf) 
#Join the datasets for agentic extraverison
FFNI_extra_all <- FFNI_extra3 %>% mutate(FFNI_extra_3 = as.numeric(FFNI_extra_3)) %>% inner_join(FFNI_extra12, by = c("ID", "session", "session_time", "groupID"))

#Self-centered antagonism
#create one item for the random items
FFNI_antag3 <- dat %>% select(ID, session, session_time,groupID, contains("_ant_"), -contains("random_")) %>% 
  select(-FFNISF_ant_exp_12_s_slf, -FFNISF_ant_exp_33_s_slf) %>% #de-select fixed items
  unite(col = FFNI_antag_3, 5:22, sep = "", remove = TRUE) %>% #there is a typo in "antagonism"
  mutate(FFNI_antag_3 = gsub("NA","",FFNI_antag_3))
# split numbers greater than 10 into two columns
split_nums_FFNIan <- strsplit(FFNI_antag3$FFNI_antag_3, "(?<=\\d)(?=[^\\d ])|(?<=[^\\d ])(?=\\d)", perl=TRUE)
# create new columns with the split numbers
FFNI_antag3$FFNI_antag_3 <- sapply(split_nums_FFNIan, function(x) ifelse(any(as.numeric(x) > 10), floor(as.numeric(x)/10), as.numeric(x)))
FFNI_antag3$FFNI_antag_4 <- sapply(split_nums_FFNIan, function(x) ifelse(any(as.numeric(x) > 10), as.numeric(x) %% 10, NA))
#select the fixed items 
FFNI_antag12 <- dat %>% select(ID,session, session_time,groupID, FFNISF_ant_exp_12_s_slf, FFNISF_ant_exp_33_s_slf) %>% 
  mutate(FFNI_antag_1 = FFNISF_ant_exp_12_s_slf, FFNI_antag_2 = FFNISF_ant_exp_33_s_slf) %>%       select(-FFNISF_ant_exp_12_s_slf, -FFNISF_ant_exp_33_s_slf) 
FFNI_antag_all <- FFNI_antag3 %>% mutate(FFNI_antag_3 = as.numeric(FFNI_antag_3)) %>% inner_join(FFNI_antag12, by = c("ID", "session", "session_time", "groupID")) #join

#Neurotic Narcissism
#create one item for the random items
FFNI_neuro3 <- dat %>% select(ID, session, session_time, groupID, contains("_neu_"), -contains("random_"), -contains("PS")) %>% 
  select(-FFNISF_neu_nfa_55_s_slf, -FFNISF_neu_nfa_59_s_slf) %>% #de-select fixed items
  unite(col = FFNI_neuro_3, 5:22, sep = "", remove = TRUE) %>% #there is a typo in "antagonism"
  mutate(FFNI_neuro_3 = gsub("NA","",FFNI_neuro_3))
# split numbers greater than 10 into two columns
split_nums_FFNIne <- strsplit(FFNI_neuro3$FFNI_neuro_3, "(?<=\\d)(?=[^\\d ])|(?<=[^\\d ])(?=\\d)", perl=TRUE)
FFNI_neuro3$FFNI_neuro_3 <- sapply(split_nums_FFNIne, function(x) ifelse(any(as.numeric(x) > 10), floor(as.numeric(x)/10), min(as.numeric(x))))
FFNI_neuro3$FFNI_neuro_4 <- sapply(split_nums_FFNIne, function(x) ifelse(any(as.numeric(x) > 10), as.numeric(x) %% 10, NA))
FFNI_neuro3$FFNI_neuro_3[!is.finite(FFNI_neuro3$FFNI_neuro_3)] <- NA
FFNI_neuro3$FFNI_neuro_4[!is.finite(FFNI_neuro3$FFNI_neuro_4)] <- NA
#select the fixed items 
FFNI_neuro12 <- dat %>% select(ID,session, session_time, groupID, FFNISF_neu_nfa_55_s_slf, FFNISF_neu_nfa_59_s_slf) %>% 
  mutate(FFNI_neuro_1 = FFNISF_neu_nfa_55_s_slf, FFNI_neuro_2 = FFNISF_neu_nfa_59_s_slf) %>%            select(-FFNISF_neu_nfa_55_s_slf, -FFNISF_neu_nfa_59_s_slf) 
FFNI_neuro_all <- FFNI_neuro3 %>% mutate(FFNI_neuro_3 = as.numeric(FFNI_neuro_3)) %>% inner_join(FFNI_neuro12, by = c("ID", "session", "session_time", "groupID")) #join
#Join all FFNISF 
FFNISF_items <- inner_join(FFNI_extra_all, FFNI_antag_all, by = c("ID", "session", "session_time", "groupID")) %>% inner_join(FFNI_neuro_all, by = c("ID", "session", "session_time", "groupID"))


#PNI questionnaire 
#grandiosity
PNI_grandiosity3 <- dat %>% select(ID, session, session_time,groupID, contains("_gra_"), contains("vul_ssse"), -contains("FFNISF")) %>% 
  select(-PNI_gra_exp_4_s_slf, -PNI_gra_exp_10_s_slf) %>% #de-select fixed items
  unite(col = PNI_grandiose_3, 5:15, sep = "", remove = TRUE) %>% 
  mutate(PNI_grandiose_3 = gsub("NA","",PNI_grandiose_3))

# split numbers greater than 10 into two columns
split_nums_PNIgr <- strsplit(PNI_grandiosity3$PNI_grandiose_3, "(?<=\\d)(?=[^\\d ])|(?<=[^\\d ])(?=\\d)", perl=TRUE)

PNI_grandiosity3$PNI_grandiose_3 <- sapply(split_nums_PNIgr, function(x) {
  ifelse(any(as.numeric(x) > 10), floor(as.numeric(x)/10), ifelse(length(x) > 1, as.numeric(x[1]), as.numeric(x)))
})
PNI_grandiosity3$PNI_grandiose_4 <- sapply(split_nums_PNIgr, function(x) {
  ifelse(any(as.numeric(x) > 10), as.numeric(x) %% 10, ifelse(length(x) > 1, as.numeric(x[2]), NA))
}) #This has many NA's as in the initial codebook, the items were assessed to different facets, hence the random items were assigned differently

# again a new column bcs I re-assigned the ssse subscale 
PNI_grandiosity3 <- PNI_grandiosity3 %>%
  mutate(PNI_grandiose_5 = ifelse(PNI_grandiose_3 > 10, PNI_grandiose_3 %% 10, NA),
         PNI_grandiose_3 = ifelse(PNI_grandiose_3 > 10, floor(PNI_grandiose_3 / 10), PNI_grandiose_3))

PNI_grandiosity12 <- dat %>% select (ID,session, session_time,groupID, PNI_gra_exp_4_s_slf, PNI_gra_exp_10_s_slf) %>% 
  mutate(PNI_grandiose_1 = PNI_gra_exp_4_s_slf, PNI_grandiose_2 = PNI_gra_exp_10_s_slf) %>%       
  select(-PNI_gra_exp_4_s_slf, -PNI_gra_exp_10_s_slf) 
PNI_grandiose_all <- PNI_grandiosity3 %>% mutate(PNI_grandiose_3 = as.numeric(PNI_grandiose_3)) %>% 
  inner_join(PNI_grandiosity12, by = c("ID", "session", "session_time", "groupID")) #Join 

# vulnerability
PNI_vulnerability3 <- dat %>% select(ID, session, session_time,groupID, contains("_vul_"), -contains("vul_ssse")) %>% 
  select(-PNI_vul_dev_17_s_slf,-PNI_vul_er_18_s_slf, -PNI_vul_cse_19_s_slf, -PNI_vul_cse_30_s_slf) %>% #de-select fixed items
  unite(col = PNI_vulnerable_5, 5:41, sep = "", remove = TRUE) %>%
  mutate(PNI_vulnerable_5 = gsub("NA","", PNI_vulnerable_5))

# split the strings into individual digits and store in a list
split_nums_PNIv <- strsplit(PNI_vulnerability3$PNI_vulnerable_5, "")

# extract the individual digits and store in separate columns
PNI_vulnerability3$PNI_vulnerable_5 <- sapply(split_nums_PNIv, function(x) ifelse(length(x) >= 1, as.numeric(x[1]), NA))
PNI_vulnerability3$PNI_vulnerable_6 <- sapply(split_nums_PNIv, function(x) ifelse(length(x) >= 2, as.numeric(x[2]), NA))
PNI_vulnerability3$PNI_vulnerable_7 <- sapply(split_nums_PNIv, function(x) ifelse(length(x) >= 3, as.numeric(x[3]), NA))

PNI_vulnerability12 <- dat %>% select (ID,session, session_time,groupID, PNI_vul_dev_17_s_slf,PNI_vul_er_18_s_slf, PNI_vul_cse_19_s_slf, PNI_vul_cse_30_s_slf) %>% 
  mutate(PNI_vulnerable_1 = PNI_vul_cse_30_s_slf, PNI_vulnerable_2 = PNI_vul_cse_19_s_slf, PNI_vulnerable_3 = PNI_vul_er_18_s_slf, PNI_vulnerable_4 = PNI_vul_dev_17_s_slf) %>%       
  select(-PNI_vul_dev_17_s_slf,-PNI_vul_er_18_s_slf, -PNI_vul_cse_19_s_slf, -PNI_vul_cse_30_s_slf) 

PNI_vulnerable_all <- PNI_vulnerability3 %>% mutate(PNI_vulnerable_5 = as.numeric(PNI_vulnerable_5)) %>% inner_join(PNI_vulnerability12, by = c("ID", "session", "session_time", "groupID"))

#join
PNI_items <- inner_join(PNI_grandiose_all,PNI_vulnerable_all,by = c("ID", "session", "session_time", "groupID"))
rest <- dat %>% select(ID, session, session_time,groupID, contains("NARQ"), contains("NVS"), contains("NGS"))
dat_new <- inner_join(FFNISF_items, rest, by = c("ID", "session", "session_time", "groupID")) %>% inner_join(PNI_items, by = c("ID", "session", "session_time", "groupID"))
dat_new$FFNI_extra_3 <- as.numeric(dat_new$FFNI_extra_3)

#due to technical issues with random item, we will compute a mean for all random items per facet
#As we only want the random item to weight 1/3 in the total mean of the domain, we first compute one mean for the random items and then a total mean for the domain

dat_new <- dat_new %>%
  mutate(FFNI_antag_random = rowMeans(select(.,FFNI_antag_3, FFNI_antag_4), na.rm = TRUE)) %>% 
  select(-FFNI_antag_3, -FFNI_antag_4) %>%
  mutate(FFNI_antag_random = ifelse(is.nan(FFNI_antag_random), NA, FFNI_antag_random))
dat_new <- dat_new %>%
  mutate(FFNI_extra_random = rowMeans(select(.,FFNI_extra_3, FFNI_extra_4), na.rm = TRUE)) %>% 
  select(-FFNI_extra_3, -FFNI_extra_4) %>%
  mutate(FFNI_extra_random = ifelse(is.nan(FFNI_extra_random), NA, FFNI_extra_random)) %>% 
  mutate(FFNI_extra_random = ifelse(FFNI_extra_random == Inf, NA, FFNI_extra_random))
dat_new <- dat_new %>%
  mutate(FFNI_neuro_random = rowMeans(select(.,FFNI_neuro_3, FFNI_neuro_4), na.rm = TRUE)) %>% 
  select(-FFNI_neuro_3, -FFNI_neuro_4) %>%
  mutate(FFNI_neuro_random = ifelse(is.nan(FFNI_neuro_random), NA, FFNI_neuro_random))
dat_new <- dat_new %>%
  mutate(PNI_grandiose_random = rowMeans(select(.,PNI_grandiose_3,PNI_grandiose_4, PNI_grandiose_5), na.rm = TRUE)) %>% 
  select(-PNI_grandiose_3, -PNI_grandiose_4, -PNI_grandiose_5) %>%
  mutate(PNI_grandiose_random = ifelse(is.nan(PNI_grandiose_random), NA, PNI_grandiose_random))
dat_new <- dat_new %>%
  mutate(PNI_vulnerable_random = rowMeans(select(.,PNI_vulnerable_5, PNI_vulnerable_6, PNI_vulnerable_7), na.rm = TRUE)) %>% 
  select(-PNI_vulnerable_5, -PNI_vulnerable_6, -PNI_vulnerable_7) %>%
  mutate(PNI_vulnerable_random = ifelse(is.nan(PNI_vulnerable_random), NA, PNI_vulnerable_random))

#within person means 
names(dat_new)
#FFNISF
dat_new <- dat_new %>%
  mutate(FFNI_antag_mean = rowMeans(select(., contains("antag")), na.rm = TRUE))
dat_new <- dat_new %>%
  mutate(FFNI_extra_mean = rowMeans(select(., contains("extra")), na.rm = TRUE))
dat_new <- dat_new %>%
  mutate(FFNI_neuro_mean = rowMeans(select(., contains("neuro")), na.rm = TRUE))
#NGS
dat_new <- dat_new %>%
  mutate(NGS_grandiose_mean = rowMeans(select(., contains("NGS")), na.rm = TRUE))
#NVS
dat_new <- dat_new %>%
  mutate(NVS_vulnerable_mean = rowMeans(select(., contains("NVS")), na.rm = TRUE))
#NARQ
dat_new <- dat_new %>%
  mutate(NARQ_admiration_mean = rowMeans(select(., starts_with("NARQ_S_adm")), na.rm = TRUE))
dat_new <- dat_new %>%
  mutate(NARQ_rivalry_mean = rowMeans(select(., starts_with("NARQ_S_riv")), na.rm = TRUE))
#PNI
dat_new <- dat_new %>%
  mutate(PNI_vulnerable_mean = rowMeans(select(., contains("vulnerable"),), na.rm = TRUE))
dat_new <- dat_new %>%
  mutate(PNI_grandiose_mean = rowMeans(select(., contains("grandiose")), na.rm = TRUE))

#I rename the variables - as the rest of my code uses other names 
names(dat_new)

dat_new <- dat_new %>%
  rename(NARQ_S_rivalry_1_s = NARQ_S_riv_1_s_slf, NARQ_S_admiration_2_s = NARQ_S_adm_2_s_slf, NARQ_S_rivalry_3_s = NARQ_S_riv_3_s_slf , 
         NARQ_S_rivalry_6_s = NARQ_S_riv_6_s_slf , NARQ_S_admiration_4_s = NARQ_S_adm_4_s_slf, NARQ_S_admiration_5_s = NARQ_S_adm_5_s_slf,
         NVS_1_s = NVS_1_s_slf, NVS_2_s = NVS_2_s_slf, NVS_3_s = NVS_3_s_slf, NVS_4_s = NVS_4_s_slf,NVS_5_s = NVS_5_s_slf,NVS_6_s = NVS_6_s_slf,
         NVS_7_s = NVS_7_s_slf, NVS_8_s = NVS_8_s_slf, NVS_9_s = NVS_9_s_slf, NVS_10_s = NVS_10_s_slf, NVS_11_s = NVS_11_s_slf,
         NGS_1_s = NGS_1_s_slf, NGS_2_s = NGS_2_s_slf, NGS_antagonism_3_s = NGS_3_s_slf, NGS_neuroticism_4_s = NGS_4_s_slf, 
         NGS_neuroticism_5_s = NGS_5_s_slf,  NGS_antagonism_6_s = NGS_6_s_slf,  NGS_7_s = NGS_7_s_slf, NGS_8_s = NGS_8_s_slf,
         NGS_9_s = NGS_9_s_slf,  NGS_10_s = NGS_10_s_slf,  NGS_extraversion_11_s = NGS_11_s_slf,  NGS_12_s = NGS_12_s_slf,
         NGS_13_s = NGS_13_s_slf, NGS_14_s = NGS_14_s_slf, NGS_15_s = NGS_15_s_slf, NGS_extraversion_16_s = NGS_16_s_slf)


#Now we have a dataset where the random items per narcissism facet and questionnaire are joined. 
writexl::write_xlsx(dat_new, "states_narc.xlsx")
describe(dat_new)

data_states_info_2 <- dat_states_info %>% select(ID, session, session_time, gender, age, groupID, session, session_time) %>%
  inner_join(dat_new, by = c("ID", "session", "session_time", "groupID")) #This is the final dataset which includes demographics
writexl::write_xlsx(data_states_info_2, "states_narc_info.xlsx")

dat1 <- dat1 %>% dplyr::select(ID, session, session_time,groupID, contains("FFNISF"), contains("PNI"))
dat_all <- inner_join(dat1, dat_new, by = c("ID", "session", "session_time", "groupID"))
writexl::write_xlsx(dat_new, "states_narc_all.xlsx")

names(dat_all)



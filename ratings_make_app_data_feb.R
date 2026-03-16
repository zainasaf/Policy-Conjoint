library(rio)
library(tidyverse)
library(sandwich)
library(lmtest)
library(broom)

pref <- import("conjoint_ratings.csv")

## standardize variable nammes
## make in to factors
names(pref)[3:11] <- gsub("_text", "", names(pref)[3:11])
pref <- pref %>% 
  mutate(across(3:11, as.factor))


# Assigning observation IDs to preferences within respondent groups

dat <- import("conjoint_data_raw_scores.csv")
dat <- dat %>% 
  mutate(obs = row_number())

# group data by respondent identifier


pref <- pref %>% 
  group_by(CID) %>% 
  mutate(obs = cur_group_id())


## join profile and preference data

pref <- pref %>% 
  left_join(dat%>% rename(edu_level = education))



## set baseline category for each factor variable 

pref <- pref %>% 
  ungroup %>% 
  mutate(
    health = relevel(health, "Establish walk-in mental health hubs for young and vulnerable people"), 
    immigration = relevel(immigration, "Raise the minimum salary required for migrants coming to work in the UK"), 
    work = relevel(work, "Ban zero-hours contracts"),
    energy = relevel(energy, "Introduce more low emission zones in cities"),
    housing = relevel(housing, "Introduce rent controls"),
    crime = relevel(crime,  "Give repeat offenders longer prison sentences"),
    education = relevel(education, "Ban mobile phones in schools"),
    defence = relevel(defence, "Pursue a closer relationship with America"),
    transport = relevel(transport, "Freeze fuel duty" ), 
    degree = factor(degree, levels=c("No degree", "Degree")), 
    age_grouped = as.factor(age_grouped), 
    gender = factor(gender, levels=c("Male", "Female")),
    ge2024_5 = case_when(
      grepl("Another party/An independent candidate|Scottish|Plaid|Another", ge2024) ~ "Other",
      ge2024 == "I was too young to vote" ~ NA_character_,
      TRUE ~ as.character(ge2024)), 
    ge2024_5 = factor(ge2024_5, levels = c("Labour", "Liberal Democrat", "Conservative", "Reform UK", "Other", "I did not vote")),
    ownhome = case_when(
      ownrent %in% c("Own outright", "Own with a mortgage or loan") ~ "Owns home", 
      ownrent %in% c("Privately Rent", "Rent free", "Rent from the council", "Rent from the housing association") ~ "Does not own home", 
      TRUE ~ NA_character_), 
    ownhome = factor(ownhome, levels=c("Does not own home", "Owns home")), 
    urbanrural = factor(urbanrural, 
                        levels=c("Rural Area/village", "Small Town", 
                                 "Large Town", "Suburbs", 
                                 "Urban/City Centre")), 
    finances = factor(finances,
                      levels = c("I cannot afford my costs and often have to go without essentials like food and heating",
                                 "I can only just afford my costs and often struggle to make ends meet",                  
                                 "I do not have money for luxuries but can normally comfortably cover the essentials",    
                                 "I am relatively comfortable financially",                                               
                                 "I am very comfortable financially"), 
                      labels = c("Struggling", "Just getting by", 
                                 "Getting by w/o luxuries", 
                                 "Relatively comfortable", 
                                 "Very comfortable")), 
    mii = factor(biggestissues_cj_top, 
                 levels=c("Crime and policing", "Education", "Environment/energy", "Foreign affairs and defence",
                          "Health and social care", "Housing", "Immigration and asylum", "Transport", "Work and benefits"), 
                 labels=c("Crime", "Education", "Energy", "Defence", "Health", "Housing", "Immigration", "Transport", "Work")), 
    issue_health = biggestissues_cj_1, 
    issue_immigration = biggestissues_cj_2, 
    issue_work = biggestissues_cj_3,
    issue_energy = biggestissues_cj_4,
    issue_housing = biggestissues_cj_5,
    issue_crime = biggestissues_cj_6,
    issue_education = biggestissues_cj_7,
    issue_defence = biggestissues_cj_8,
    issue_transport = biggestissues_cj_9,
    across(issue_health:issue_transport, as.factor), 
    conjoint_rating = (conjoint_rating - 1)*10
  )

levs <- lapply(c("health", "immigration", "work", "energy", "housing", "crime", "education", "defence", "transport"), \(x) levels(pref[[x]]))
names(levs) <- c("health", "immigration", "work", "energy", "housing", "crime", "education", "defence", "transport")
## create mathcin ID across data sets and join demogrphaic data to both conjoint datasett 



# set up survey weights and run logit model predicting selections and caulate AMCE - showing how 
## much each policy level increase probability of selection 

library(survey)
pref <- pref %>% filter(UKNatRepWeight != 0)
pref_des <- svydesign(id=~CID, weights=~UKNatRepWeight, data=pref)

## fit models and store regression, coefficients, variance covariance matrix and model formula

## main effect model

m <- svyglm(conjoint_rating ~ health + immigration + work + energy + housing + crime + education + defence + transport, 
            design=pref_des)
res <- list()
res$full <- list(b = coef(m), v = vcov(m), form = formula(m))

## interaction models - estimate a model with all policy attributes interacted with the demographic

## gender

m_gen <- svyglm(conjoint_rating ~ health*gender + immigration*gender + work*gender + energy*gender + housing*gender + crime*gender + education*gender + defence*gender + transport*gender, 
                design=pref_des)

res$gender <- list(b = coef(m_gen), v = vcov(m_gen), form = formula(m_gen))



## education 

m_degree <- svyglm(conjoint_rating ~ health*degree + immigration*degree + work*degree + energy*degree + housing*degree + crime*degree + education*degree + defence*degree + transport*degree, 
                   design=pref_des)

res$degree <- list(b = coef(m_degree), v = vcov(m_degree), form = formula(m_degree))

pref_des_ge2024 <- pref_des %>% 
  subset(!is.na(ge2024_5))



## 2024 vote 

m_vote <- svyglm(conjoint_rating ~ health*ge2024_5 + immigration*ge2024_5 + work*ge2024_5 + energy*ge2024_5 + housing*ge2024_5 + crime*ge2024_5 + education*ge2024_5 + defence*ge2024_5 + transport*ge2024_5, 
                 design=pref_des_ge2024)

res$ge2024_5 <- list(b = coef(m_vote), v = vcov(m_vote), form = formula(m_vote))


## age ##

m_age <- svyglm(conjoint_rating ~ health*age_grouped + immigration*age_grouped + work*age_grouped + energy*age_grouped + housing*age_grouped + crime*age_grouped + education*age_grouped + defence*age_grouped + transport*age_grouped, 
                design=pref_des)

res$age_grouped <- list(b = coef(m_age), v = vcov(m_age), form = formula(m_age))

## home ownership

m_own <- svyglm(conjoint_rating ~ health*ownhome + immigration*ownhome + work*ownhome + energy*ownhome + housing*ownhome + crime*ownhome + education*ownhome + defence*ownhome + transport*ownhome, 
                design=pref_des)

res$ownhome <- list(b = coef(m_own), v = vcov(m_own), form = formula(m_own))


## urban- rural

m_urbrur <- svyglm(conjoint_rating ~ health*urbanrural + immigration*urbanrural + 
                     work*urbanrural + energy*urbanrural + housing*urbanrural + 
                     crime*urbanrural + education*urbanrural + 
                     defence*urbanrural + transport*urbanrural, 
                   design=pref_des)

res$urbanrural <- list(b = coef(m_urbrur), v = vcov(m_urbrur), form = formula(m_urbrur))

## finances 

m_finances <- svyglm(conjoint_rating ~ health*finances + immigration*finances + 
                       work*finances + energy*finances + housing*finances + 
                       crime*finances + education*finances + 
                       defence*finances + transport*finances, 
                     design=pref_des)

res$finances <- list(b = coef(m_finances), v = vcov(m_finances), form = formula(m_finances))


## Issue salience models - interacting policy attribute with most important issue to see if the effect of a policy is weaker/strong for 
## for people who identity that issue is important

m_issue_health <- svyglm(conjoint_rating ~ health*issue_health + immigration*issue_health + 
                       work*issue_health + energy*issue_health + housing*issue_health + 
                       crime*issue_health + education*issue_health + 
                       defence*issue_health + transport*issue_health, 
                     design=pref_des)

res$issue_health <- list(b = coef(m_issue_health), v = vcov(m_issue_health), form = formula(m_issue_health))


## immigration most important

m_issue_immigration <- svyglm(conjoint_rating ~ health*issue_immigration + immigration*issue_immigration + 
                           work*issue_immigration + energy*issue_immigration + housing*issue_immigration + 
                           crime*issue_immigration + education*issue_immigration + 
                           defence*issue_immigration + transport*issue_immigration, 
                         design=pref_des)

res$issue_immigration <- list(b = coef(m_issue_immigration), v = vcov(m_issue_immigration), form = formula(m_issue_immigration))


## work most important

m_issue_work <- svyglm(conjoint_rating ~ health*issue_work + immigration*issue_work + 
                           work*issue_work + energy*issue_work + housing*issue_work + 
                           crime*issue_work + education*issue_work + 
                           defence*issue_work + transport*issue_work, 
                         design=pref_des)

res$issue_work <- list(b = coef(m_issue_work), v = vcov(m_issue_work), form = formula(m_issue_work))


## energy most important

m_issue_energy <- svyglm(conjoint_rating ~ health*issue_energy + immigration*issue_energy + 
                           work*issue_energy + energy*issue_energy + housing*issue_energy + 
                           crime*issue_energy + education*issue_energy + 
                           defence*issue_energy + transport*issue_energy, 
                         design=pref_des)

res$issue_energy <- list(b = coef(m_issue_energy), v = vcov(m_issue_energy), form = formula(m_issue_energy))

## housing most important

m_issue_housing <- svyglm(conjoint_rating ~ health*issue_housing + immigration*issue_housing + 
                           work*issue_housing + energy*issue_housing + housing*issue_housing + 
                           crime*issue_housing + education*issue_housing + 
                           defence*issue_housing + transport*issue_housing, 
                         design=pref_des)

res$issue_housing <- list(b = coef(m_issue_housing), v = vcov(m_issue_housing), form = formula(m_issue_housing))


## crime most important

m_issue_crime <- svyglm(conjoint_rating ~ health*issue_crime + immigration*issue_crime + 
                           work*issue_crime + energy*issue_crime + housing*issue_crime + 
                           crime*issue_crime + education*issue_crime + 
                           defence*issue_crime + transport*issue_crime, 
                         design=pref_des)

res$issue_crime <- list(b = coef(m_issue_crime), v = vcov(m_issue_crime), form = formula(m_issue_crime))

## education most important

m_issue_education <- svyglm(conjoint_rating ~ health*issue_education + immigration*issue_education + 
                           work*issue_education + energy*issue_education + housing*issue_education + 
                           crime*issue_education + education*issue_education + 
                           defence*issue_education + transport*issue_education, 
                         design=pref_des)

res$issue_education <- list(b = coef(m_issue_education), v = vcov(m_issue_education), form = formula(m_issue_education))


## defence most important 

m_issue_defence <- svyglm(conjoint_rating ~ health*issue_defence + immigration*issue_defence + 
                           work*issue_defence + energy*issue_defence + housing*issue_defence + 
                           crime*issue_defence + education*issue_defence + 
                           defence*issue_defence + transport*issue_defence, 
                         design=pref_des)

res$issue_defence <- list(b = coef(m_issue_defence), v = vcov(m_issue_defence), form = formula(m_issue_defence))


## transport most important

m_issue_transport <- svyglm(conjoint_rating ~ health*issue_transport + immigration*issue_transport + 
                           work*issue_transport + energy*issue_transport + housing*issue_transport + 
                           crime*issue_transport + education*issue_transport + 
                           defence*issue_transport + transport*issue_transport, 
                         design=pref_des)

res$issue_transport <- list(b = coef(m_issue_transport), v = vcov(m_issue_transport), form = formula(m_issue_transport))


save(levs, file='app3/levs.rda')



## store  factors levels into list 

sg_levs <- lapply(c("gender", "degree", "age_grouped", "ge2024_5", "urbanrural", "ownhome", "finances", 
                    "issue_health", "issue_immigration", "issue_work", "issue_energy", "issue_housing", 
                    "issue_crime", "issue_education", "issue_defence", "issue_transport"), \(x)levels(pref[[x]]))
names(sg_levs) <- c("gender", "degree", "age_grouped", "ge2024_5", "urbanrural", "ownhome", "finances", 
                    "issue_health", "issue_immigration", "issue_work", "issue_energy", "issue_housing", 
                    "issue_crime", "issue_education", "issue_defence", "issue_transport")

sg_levs2 <- sg_levs
sg_levs2$full <- "full"



### create data frame for estimation  - crosses each policy attribute with all possible levels and every subgroup variable and all values of that subgroup
## so have every possible combination of policy, policy, level, sub-group, subgroup level combination


policy_dats <- lapply(names(levs), \(x){
  expand_grid(
    chosen_policy = x, 
    lvl = list(levs[[x]]), 
    subgrp = names(sg_levs2)) %>% 
    unnest(lvl) %>% 
    rowwise() %>% 
    mutate(grp = list(sg_levs2[[subgrp]])) %>% 
    unnest(grp)
    
})


## combine all the lists in to single data frame
## prediction function for marginal - for a given policy domain, a specific level, a subgroup and subgroup level - filters data to relevant subgorup 
## extracts fitted model for that subgroup and compute predicted - support for policy bundle policy levels. among the specified groups

  
policy_dats <- bind_rows(policy_dats)
pfun <- function(chosen_policy, lvl, subgrp, grp){
  
  
  ## filter data to full data or  relevant subgroup and policy
  ### get the formula, coeffcients and covarince matrix for the subgroup
  
  z <- pref
  z[[chosen_policy]] <- factor(lvl, levels=levs[[chosen_policy]])
  if(subgrp != "full"){
    z[[subgrp]] <- factor(grp, levels = sg_levs[[subgrp]])
  }
  z$conjoint_rating <- 5
  f <- res[[subgrp]]$form
  b <- res[[subgrp]]$b
  X <- model.matrix(f, z)
  
  ## computes the prediction for each profile in the data - filtered by policy and subgroup and  takes the mean across all profiles
  

  mean(c(X %*% b), na.rm=TRUE)
  }
  


## compute predicted marginal means to every row of policy data frame
## output in policy_data now has one row per unique combination of policy area, policy level, subgroup, and group value, with a predicted value for support or mean rating.


policy_preds <- pmap_dbl(policy_dats, pfun, .progress=TRUE)
policy_dats$preds <- policy_preds

sg_levs_map <- c("Gender" = "gender", 
                 "University Degree" = "degree", 
                 "Age Group" = "age_grouped", 
                 "2024 General Election Vote" = "ge2024_5", 
                 "Urban/Rural Residence" = "urbanrural", 
                 "Home Ownership" = "ownhome", 
                 "Financial Security" = "finances", 
                 "Biggest Issue: Health" = "issue_health", 
                 "Biggest Issue: Immigration" = "issue_immigration", 
                 "Biggest Issue: Work" = "issue_work", 
                 "Biggest Issue: Energy" = "issue_energy", 
                 "Biggest Issue: Housing" = "issue_housing", 
                 "Biggest Issue: Crime" = "issue_crime", 
                 "Biggest Issue: Education" = "issue_education", 
                 "Biggest Issue: Defence" = "issue_defence", 
                 "Biggest Issue: Transportation" = "issue_transport"
)
save(policy_dats, res, levs, sg_levs, sg_levs_map, file="app3/app_data.rda")

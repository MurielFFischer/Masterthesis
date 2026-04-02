


### Functions

get_fixed_effects_basic_wo_dia <- function(pers_state, pers_trait, dat, ci=TRUE){
  my_model <- lmerTest::lmer(pers_state ~ 1 + 
                               pers_trait + 
                               # diam_state + 
                               # diam_trait +  
                               (1  |groupID / ID) , dat, REML = F, control=lmerControl(optimizer="bobyqa")) #/session
  my_coef  <- data.frame(summary(my_model)[["coefficients"]])
  if(ci==FALSE){
    return(list(my_coef, my_model)) # returns coefficients but no CIs, and the model 
  } else {
    # gets also the CIs 
    my_ci    <- data.frame(confint(my_model, method = "boot", level = .9))
    coefs    <- cbind(my_coef, my_ci[rownames(my_coef),]) # only selects the fixed effects
    return(list(coefs, my_model)) 
  }
}

# basic model with fixed DIAM 
get_fixed_effects_basic_w_dia_f <- function(pers_state, pers_trait, diam_state, diam_trait, dat, ci=TRUE){
  my_model <- lmerTest::lmer(pers_state ~ 1 + 
                               pers_trait + 
                               diam_state + 
                               diam_trait +  
                               (1  |groupID / ID), dat, REML = F, control=lmerControl(optimizer="bobyqa")) #/session
  my_coef  <- data.frame(summary(my_model)[["coefficients"]])
  if(ci==FALSE){
    return(list(my_coef, my_model)) # returns coefficients but no CIs, and the model 
  } else {
    # gets also the CIs 
    my_ci    <- data.frame(confint(my_model, method = "boot", level = .9))
    coefs    <- cbind(my_coef, my_ci[rownames(my_coef),]) # only selects the fixed effects
    return(list(coefs, my_model)) 
  }
}

# random model 
get_fixed_effects_basic_w_dia_f_r <- function(pers_state, pers_trait, diam_state, diam_trait, dat, ci=TRUE){
  my_model <- lmerTest::lmer(pers_state ~ 1 + 
                               pers_trait + 
                               diam_state + 
                               diam_trait +  
                               (1 + diam_state |groupID / ID) , dat, REML = F, control=lmerControl(optimizer="bobyqa")) #/ session
  my_coef  <- data.frame(summary(my_model)[["coefficients"]])
  if(ci==FALSE){
    return(list(my_coef, my_model)) # returns coefficients but no CIs, and the model 
  } else {
    # gets also the CIs 
    my_ci    <- data.frame(confint(my_model, method = "boot", level = .9))
    coefs    <- cbind(my_coef, my_ci[rownames(my_coef),]) # only selects the fixed effects
    return(list(coefs, my_model)) 
  }
  
}



### Apply functions

make_coef_table <- function(list_fixed_coefs){
  names_per_dia <- rownames(list_fixed_coefs[[1]])
  basic_coefs_table <- plyr::ldply(list_fixed_coefs, data.frame) # change list of dfs into one df
  rownames(basic_coefs_table) <- paste(rep(names_per_dia, length(list_fixed_coefs)), basic_coefs_table$.id, sep = "_" )
  basic_coefs_table[,-1] <- round(basic_coefs_table[,-1],3)
  basic_coefs_table
}

call_models_pers <- function(pers_state, pers_trait, get_ci){
  # empty model
  # without diamonds (i.e, only with personality trait)
  models_pers_trait <- (purrr::map2(my_diamonds_WPC, my_diamonds_wmp_GMC,
                                    ~get_fixed_effects_basic_wo_dia(
                                      pers_state, 
                                      pers_trait, 
                                      dat, ci = get_ci))) 
  
  
  # with fixed diamonds, no random 
  models_basic_dia_fix <- (purrr::map2(my_diamonds_WPC, my_diamonds_wmp_GMC,
                                       ~get_fixed_effects_basic_w_dia_f(
                                         pers_state, 
                                         pers_trait, 
                                         .x, 
                                         .y, 
                                         dat, ci = get_ci))) 
  
  # with fixed diamonds and random 
  models_random <- (purrr::map2(my_diamonds_WPC, my_diamonds_wmp_GMC,
                                ~get_fixed_effects_basic_w_dia_f_r(
                                  pers_state, 
                                  pers_trait, 
                                  .x, 
                                  .y, 
                                  dat, ci = get_ci))) 
  
  # extract the models  
  mods_pers_trait      <- sapply(models_pers_trait, "[[", 2)
  mods_basic_dia_fix  <- sapply(models_basic_dia_fix, "[[", 2)
  mods_random         <- sapply(models_random, "[[", 2)
  
  # get the fixed coefficients 
  coefs_random     <-   sapply(models_random, "[", 1)
  table_coef_random    <- (make_coef_table(coefs_random)) # gets the results
  coefs_basic_dia_fix     <-   sapply(models_basic_dia_fix, "[", 1)
  table_coef_basic_dia_fix    <- (make_coef_table(coefs_basic_dia_fix)) # gets the results
  
  # get information criteria of the three models 
  info_t <- purrr::map(mods_pers_trait,    ~summary(.)$AICtab)
  info_f <- purrr::map(mods_basic_dia_fix,~summary(.)$AICtab)
  info_r <- purrr::map(mods_random,        ~summary(.)$AICtab)
  info_all <- rbind( data.frame(info_t), data.frame(info_r), data.frame(info_r))
  rowlabels <- rep(c( "pers_trait_", "dia_fix_", "dia_random_"), each= 4)
  rownames(info_all) <- paste0(rowlabels, rownames(info_all))
  
  return(list("coefs_random"         = table_coef_random, 
              "coefs_basic_dia_fix"  = table_coef_basic_dia_fix, 
              "mods_pers_trait"      = mods_pers_trait,
              "mods_pers_fix"        = mods_basic_dia_fix,
              "mods_random"          = mods_random,
              "info_t"               = info_t,
              "info_f"               = info_f,
              "info_r"               = info_r,
              "fit_info"             = info_all))
}


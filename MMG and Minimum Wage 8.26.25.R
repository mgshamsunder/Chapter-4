# IMPORT DATA -------------------------------------------------------------

library(haven)
library(labelled)
library(readxl)
library(tidyverse)
library(stringr)
library(nleqslv)
library(openxlsx)
library(ggh4x)
`%nin%` <- Negate(`%in%`)

path <- "/Users/meghanashamsunder/Dropbox/INDEPENDENT STUDY/Medicaid Policy Effects/Minimum wage/Food Insecurity/MMG_SSH_Data/"
path2 <- "/Users/meghanashamsunder/Dropbox/INDEPENDENT STUDY/Medicaid Policy Effects/Minimum wage/Food Insecurity/"

#******************************************
#Read in MEPS dataset: 62780 obs, 1543 vars
#minimum wage variable:
#******************************************

ses <- read_dta("/Users/meghanashamsunder/Dropbox/INDEPENDENT STUDY/Medicaid Policy Effects/master_area_dataset_4MEPS.dta")
sesdic <- labelled::generate_dictionary(ses)

#******************************************
#Distinct number of states
#******************************************

ses_sub_st <- ses %>% select(stname, stabb, 
                  year, fed_mw_fred, st_mw_fred, st_mw_bls, 
                  st_mw_whichsuper, st_mw_super) %>% distinct()



# FOOD INSECURITY (FI_RATE) -------------------------------

{
# STATE LEVEL ------------------------------------------------------------


#******************************************
#Read in MMG datasets 
#food insecurity state level
#******************************************

mmg09 <- read_xlsx(path = "/Users/meghanashamsunder/Dropbox/INDEPENDENT STUDY/Medicaid Policy Effects/Minimum wage/Food Insecurity/MMG_SSH_Data/MMG2011_2009Data_ToShare.xlsx", sheet = 2)
  mmg09$year <- 2009
  names(mmg09)
  
  #select column names and rename 
  #"State Name"  -> stabb                                            
  # "FIPS"  -> stcofips_num                                                     
  # "Food Insecurity Rate (aggregate of counties)" 
  # year
  mmg09_sub_st <- mmg09 %>% select(`State Name`, year, 
                                `Food Insecurity Rate (aggregate of counties)`, 
                                `Child Food Insecurity Rate (aggregate of counties)`) %>% 
    rename(stabb = `State Name`,
           FI_Rate = `Food Insecurity Rate (aggregate of counties)`,
           FI_Rate_c = `Child Food Insecurity Rate (aggregate of counties)`)


mmg10 <- read_xlsx(path = "/Users/meghanashamsunder/Dropbox/INDEPENDENT STUDY/Medicaid Policy Effects/Minimum wage/Food Insecurity/MMG_SSH_Data/MMG2012_2010Data_ToShare.xlsx", sheet = 4)
mmg10$year <- 2010
names(mmg10)
  #select column names and rename 
  #"State"  -> stabb                                            
  # "FIPS"  -> stcofips_num                                                     
  # "2010 Food Insecurity Rate" 
  # year
  mmg10_sub_st <- mmg10 %>% select(State, year, 
                                `2010 Food Insecurity Rate`, 
                                `2010 Child Food Insecurity Rate`) %>% 
    rename(stabb = State,
           FI_Rate = `2010 Food Insecurity Rate`,
           FI_Rate_c = `2010 Child Food Insecurity Rate`)



mmg11 <- read_xlsx(path = "/Users/meghanashamsunder/Dropbox/INDEPENDENT STUDY/Medicaid Policy Effects/Minimum wage/Food Insecurity/MMG_SSH_Data/MMG2013_2011Data_ToShare.xlsx", sheet = 1)
mmg11$year <- 2011
names(mmg11)
  mmg11_sub_st <- mmg11 %>% select(`County, State`, year, 
                                `2011 Food Insecurity Rate`, 
                                `2011 Child Food Insecurity Rate`) %>% 
    rename(stabb = `County, State`,
           FI_Rate = `2011 Food Insecurity Rate`,
           FI_Rate_c = `2011 Child Food Insecurity Rate`)

mmg12 <- read_xlsx(path = "/Users/meghanashamsunder/Dropbox/INDEPENDENT STUDY/Medicaid Policy Effects/Minimum wage/Food Insecurity/MMG_SSH_Data/MMG2014_2012Data_ToShare.xlsx", sheet = 1)
mmg12$year <- 2012
names(mmg12)
  mmg12_sub_st <- mmg12 %>% select(State, year, 
                                `2012 Food Insecurity Rate`, 
                                `2012 Child Food Insecurity Rate`) %>% 
    rename(stabb = State,
           FI_Rate = `2012 Food Insecurity Rate`,
           FI_Rate_c = `2012 Child Food Insecurity Rate`)


mmg13 <- read_xlsx(path = "/Users/meghanashamsunder/Dropbox/INDEPENDENT STUDY/Medicaid Policy Effects/Minimum wage/Food Insecurity/MMG_SSH_Data/MMG2015_2013Data_ToShare.xlsx", sheet = 1)
mmg13$year <- 2013
names(mmg13)
  mmg13_sub_st <- mmg13 %>% select(State, year, 
                                `2013 Food Insecurity Rate`, 
                                `2013 Child Food Insecurity Rate`) %>% 
    rename(stabb = State,
           FI_Rate = `2013 Food Insecurity Rate`,
           FI_Rate_c = `2013 Child Food Insecurity Rate`)


mmg14 <- read_xlsx(path = "/Users/meghanashamsunder/Dropbox/INDEPENDENT STUDY/Medicaid Policy Effects/Minimum wage/Food Insecurity/MMG_SSH_Data/MMG2016_2014Data_ToShare.xlsx", sheet = 3)
mmg14$year <- 2014
names(mmg14)
  mmg14_sub_st <- mmg14 %>% select(State, year, 
                                `2014 Food Insecurity Rate`, 
                                `2014 Child Food Insecurity Rate`) %>% 
    rename(stabb = State,
           FI_Rate = `2014 Food Insecurity Rate`,
           FI_Rate_c = `2014 Child Food Insecurity Rate`)


mmg15 <- read_xlsx(path = "/Users/meghanashamsunder/Dropbox/INDEPENDENT STUDY/Medicaid Policy Effects/Minimum wage/Food Insecurity/MMG_SSH_Data/MMG2017_2015Data_ToShare.xlsx", sheet = 3)
mmg15$year <- 2015
names(mmg15)
  mmg15_sub_st <- mmg15 %>% select(State, year, 
                                `2015 Food Insecurity Rate`, 
                                `2015 Child Food Insecurity Rate`) %>% 
    rename(stabb = State,
           FI_Rate = `2015 Food Insecurity Rate`,
           FI_Rate_c = `2015 Child Food Insecurity Rate`)


  
mmg16 <- read_xlsx(path = "/Users/meghanashamsunder/Dropbox/INDEPENDENT STUDY/Medicaid Policy Effects/Minimum wage/Food Insecurity/MMG_SSH_Data/MMG2018_2016Data_ToShare.xlsx", sheet = 3)
mmg16$year <- 2016
names(mmg16)
  mmg16_sub_st <- mmg16 %>% select(State, year, 
                                `2016 Food Insecurity Rate`, 
                                `2016 Child Food Insecurity Rate`) %>% 
    rename(stabb = State,
           FI_Rate = `2016 Food Insecurity Rate`,
           FI_Rate_c = `2016 Child Food Insecurity Rate`)

mmg17 <- read_xlsx(path = "/Users/meghanashamsunder/Dropbox/INDEPENDENT STUDY/Medicaid Policy Effects/Minimum wage/Food Insecurity/MMG_SSH_Data/MMG2019_2017Data_ToShare.xlsx", sheet = 3)
mmg17$year <- 2017
names(mmg17)
  mmg17_sub_st <- mmg17 %>% select(State, year, 
                                `2017 Food Insecurity Rate`, 
                                `2017 Child Food Insecurity Rate`) %>% 
    rename(stabb = State,
           FI_Rate = `2017 Food Insecurity Rate`,
           FI_Rate_c = `2017 Child Food Insecurity Rate`)

mmg18 <- read_xlsx(path = "/Users/meghanashamsunder/Dropbox/INDEPENDENT STUDY/Medicaid Policy Effects/Minimum wage/Food Insecurity/MMG_SSH_Data/MMG2020_2018Data_ToShare.xlsx", sheet = 3, skip = 1)
mmg18$year <- 2018
names(mmg18)
  mmg18_sub_st <- mmg18 %>% select(State, year, 
                                `2018 Food Insecurity Rate`, 
                                `2018 Child Food Insecurity Rate`) %>% 
    rename(stabb = State,
           FI_Rate = `2018 Food Insecurity Rate`,
           FI_Rate_c = `2018 Child Food Insecurity Rate`)

mmg19 <- read_xlsx(path = "/Users/meghanashamsunder/Dropbox/INDEPENDENT STUDY/Medicaid Policy Effects/Minimum wage/Food Insecurity/MMG_SSH_Data/MMG2023_2019-2021_Data_ToShare.xlsx", sheet = 4)
names(mmg19)
  mmg19_sub_st <- mmg19 %>% select(State, Year, 
                                `Overall Food Insecurity Rate`, `Child Food Insecurity Rate`) %>% 
    rename(stabb = State,
           year = Year,
           FI_Rate = `Overall Food Insecurity Rate`,
           FI_Rate_c = `Child Food Insecurity Rate`)

#******************************************
#Read in MMG datasets 
#pull relevant columns and bind mmg data
#******************************************

allmmg_st <- rbind(mmg09_sub_st, mmg10_sub_st, mmg11_sub_st, mmg12_sub_st,
                  mmg13_sub_st, mmg14_sub_st, mmg15_sub_st,
                  mmg16_sub_st, mmg17_sub_st, mmg18_sub_st, mmg19_sub_st)
  
#******************************************
#Merge with ses_sub
#Years from 2009 to 2019
#******************************************

ses_mmg_st <- merge(ses_sub_st  %>% filter(year > 2009 & year < 2020), 
                    allmmg_st, all.x = T, by = c("stabb", "year"))


#******************************************
#Identify mw variable
#st_mw_bls has the least missing - missing values in 2019, exclude 2019
#DC missing st_mw_bls but not missing st_mw_fred (what to do for DC?)
#******************************************

ses_mmg_st %>% group_by(year) %>% 
  summarise(n_st_mw_bls = sum(is.na(st_mw_bls)),
            n_st_mw_fred = sum(is.na(st_mw_fred)),
            n_fed_mw_fred = sum(is.na(fed_mw_fred)))

ses_mmg_st_final <- ses_mmg_st %>% filter(year != 2019)
ses_mmg_st_final %>% group_by(year) %>% summarise(n = length(unique(stabb)))
ses_mmg_st_final <- ses_mmg_st_final %>% mutate(FI_Rate = 100*FI_Rate)

# DATA PREP STATE ------------------------------------------------------------

ses_mmg_st_final <- ses_mmg_st_final %>% 
  mutate(st_mw = ifelse(is.na(st_mw_super), st_mw_bls, st_mw_super))

#******************#
#LAG EXPOSURE AND OUTCOME
#******************#
ses_mmg_st_final_list <- split(ses_mmg_st_final, ses_mmg_st_final$stabb)
ses_mmg_st_final_list2 <- lapply(ses_mmg_st_final_list, function(x){
  x <- x %>% arrange(year) %>% 
    mutate(Lag_st_mw = lag(st_mw),
           Lag_FI_Rate = lag(FI_Rate),
           Lag2_FI_Rate = lag(FI_Rate, 2))
  return(x)
})
ses_mmg_st_finaldf <- bind_rows(ses_mmg_st_final_list2)

ses_mmg_st_finaldf <- ses_mmg_st_finaldf %>% 
  select(stabb, year, st_mw, FI_Rate,
         FI_Rate_c, Lag_st_mw, Lag_FI_Rate, 
         Lag2_FI_Rate)

#******************#
#Year centered at 2010 = baseline year
#******************#
ses_mmg_st_finaldf$year_cen <- ses_mmg_st_finaldf$year - 2010
unique(ses_mmg_st_finaldf$year_cen)
ses_mmg_st_finaldf$ID <- paste0(ses_mmg_st_finaldf$year_cen, "_", 
                             ses_mmg_st_finaldf$stabb)

#******************#
#Data Wide
#******************#

ntimes <- length(unique(ses_mmg_st_finaldf$year_cen))

#change in exposure
ses_mmg_st_finaldf <- ses_mmg_st_finaldf %>% 
  mutate(st_mw_change = st_mw - Lag_st_mw)

#Baseline exposure
#******************#
    
  baseline_st_mw <- ses_mmg_st_finaldf %>% filter(year_cen == 0) %>% 
                        select(stabb, st_mw) %>% 
                        rename(Baseline_st_mw = st_mw) %>% distinct()
  
  ses_mmg_st_finaldf2 <- merge(ses_mmg_st_finaldf, 
                            baseline_st_mw, by = c("stabb"), all.x = T) 
  
#Baseline outcome
#******************#
    
  baseline_firate <- ses_mmg_st_finaldf2 %>% filter(year_cen == 0) %>% 
                      select(stabb, FI_Rate) %>% 
                      rename(Baseline_FI_Rate = FI_Rate)
  ses_mmg_st_finaldf3 <- merge(ses_mmg_st_finaldf2, baseline_firate, 
                    by = c("stabb"), all.x = T) 

#A wide -> change in exposure
#******************#

  A_wide <- ses_mmg_st_finaldf3 %>% select(year_cen, stabb, st_mw_change) %>% 
                        pivot_wider(., 
                                    names_from="year_cen", values_from = "st_mw_change")
  
  colnames(A_wide) <- c("stabb", paste0("A_", 0:(ntimes-1)))

#L1 wide -> baseline exposure
#******************#

  L_wide1 <- ses_mmg_st_finaldf3 %>% select(year_cen, stabb, Baseline_st_mw) %>% 
                        pivot_wider(.,
                                    names_from="year_cen", values_from = "Baseline_st_mw")
  
  colnames(L_wide1) <- c("stabb", paste0("LB_st_mw_", 0:(ntimes-1)))

#L2 wide -> baseline outcome 
#******************#

  L_wide2 <- ses_mmg_st_finaldf3 %>% select(year_cen, stabb, Baseline_FI_Rate) %>% 
                        pivot_wider(., 
                                    names_from="year_cen", values_from = "Baseline_FI_Rate")
  
  colnames(L_wide2) <- c("stabb", paste0("LB_FI_Rate_", 0:(ntimes-1)))


#Y1 wide -> FI_Rate
#******************#

  Y_wide <- ses_mmg_st_finaldf3 %>% select(year_cen, stabb, FI_Rate) %>% 
                        pivot_wider(., names_from="year_cen", 
                                    values_from = "FI_Rate")
  
  colnames(Y_wide) <- c("stabb", paste0("Y_FI_Rate_", 0:(ntimes-1)))


#lag exposure
#******************#

  lagA_wide <- ses_mmg_st_finaldf3 %>% select(year_cen, stabb, Lag_st_mw) %>% 
                        pivot_wider(., names_from="year_cen", 
                                    values_from = "Lag_st_mw")
  
  colnames(lagA_wide) <- c("stabb", paste0("lagA_", 0:(ntimes-1)))

#lag 2 Y wide -> 2yr lag of Y1
#******************#

  lag2Y_wide <- ses_mmg_st_finaldf3 %>% select(year_cen, stabb, Lag2_FI_Rate) %>% 
                        pivot_wider(., names_from="year_cen", 
                                    values_from = "Lag2_FI_Rate")
  colnames(lag2Y_wide) <- c("stabb", paste0("lag2_FI_Rate_", 0:(ntimes-1)))

#************************************************#
#merge A, L, Y wide with ses_mmg_finaldf3
#************************************************#

  wides <- merge(A_wide, L_wide1, by = "stabb", all.x = T)
  wides <- merge(wides, L_wide2, by = "stabb", all.x = T)
  wides <- merge(wides, Y_wide, by = "stabb", all.x = T)
  wides <-  merge(wides, lagA_wide, by = "stabb", all.x = T)
  wides <-  merge(wides, lag2Y_wide, by = "stabb", all.x = T)
  ses_mmg_st_finaldf4 <- merge(ses_mmg_st_finaldf3, wides, by = "stabb", all.x = T)
  
  
  ses_mmg_st_finaldf4$A <- ses_mmg_st_finaldf4$st_mw_change
  ses_mmg_st_finaldf4$L_A <- ses_mmg_st_finaldf4$Baseline_st_mw
  ses_mmg_st_finaldf4$lag_A <- ses_mmg_st_finaldf4$Lag_st_mw
  ses_mmg_st_finaldf4$L_Y <- ses_mmg_st_finaldf4$Baseline_FI_Rate
  ses_mmg_st_finaldf4$lag2_Y <- ses_mmg_st_finaldf4$Lag2_FI_Rate

# HMK ---------------------------------------------------------------------
    ids_upd <- unique(ses_mmg_st_finaldf4$stabb)
    
    #******************#
    #M AND K
    #M is 1:9 -> 2011:2018
    #******************#
    
    mk_mat_upd <- expand_grid(m = 1:(ntimes-1), k = 0:(ntimes-1))
    
    #select k's that are >= m-1
    #N = ids = 50 states
    #******************#

    mk_mat_upd <- mk_mat_upd %>% filter(k >= (m-1)) %>% arrange(m)

    hmk_upd <- cbind(id = rep(ids_upd, each = nrow(mk_mat_upd)), 
                        m = rep(mk_mat_upd$m,length(ids_upd)), 
                        k = rep(mk_mat_upd$k,length(ids_upd)))
            
    hmk_upd <- as.data.frame(hmk_upd)
    hmk_upd$m <- as.numeric(hmk_upd$m)
    hmk_upd$k <- as.numeric(hmk_upd$k)
    
    
    #******************#
    #Merge hmk with wides data on state
    #******************#
    
    hmk_upd2 <- merge(hmk_upd %>% rename(stabb = id), wides, by = "stabb", all.x = T)
    
    #******************#
    #Add Y value corresponding to each k
    #******************#
    
    ky <- ses_mmg_st_finaldf4 %>% select(stabb, year_cen, FI_Rate) %>% 
      rename(k = year_cen, Y = FI_Rate)
    
    hmk_upd3 <- merge(hmk_upd2, ky, by = c("stabb", "k"), all.x = T)
    
    #******************#
    #Add A value corresponding to each m
    #******************#
    
    ma <- ses_mmg_st_finaldf4 %>% select(stabb, year_cen, st_mw_change) %>% 
      rename(m = year_cen, A = st_mw_change)
    
    hmk_upd3 <- merge(hmk_upd3, ma, by = c("stabb", "m"), all.x = T)
    
    #******************#
    #Add L_stmw = Baseline value corresponding to each m
    #******************#
    
    ml <- ses_mmg_st_finaldf4 %>% select(stabb, year_cen, Baseline_st_mw) %>% 
      rename(m = year_cen, L_stmw = Baseline_st_mw)
    
    hmk_upd3 <- merge(hmk_upd3, ml, by = c("stabb", "m"), all.x = T)
    
    #******************#
    #Add L_Y = Baseline FI Rate corresponding to each m
    #******************#
    
    ml2 <- ses_mmg_st_finaldf4 %>% select(stabb, year_cen, Baseline_FI_Rate) %>% 
      rename(m = year_cen, L_Y = Baseline_FI_Rate)
    hmk_upd3 <- merge(hmk_upd3, ml2, by = c("stabb", "m"), all.x = T)

    #******************#
    #Add Lag_stmw value corresponding to each m
    #******************#
    
    mlag <- ses_mmg_st_finaldf4 %>% select(stabb, year_cen, Lag_st_mw) %>% 
      rename(m = year_cen, lag_stmw = Lag_st_mw)
    
    hmk_upd3 <- merge(hmk_upd3, mlag, by = c("stabb", "m"), all.x = T)


    hmk_upd3 <- hmk_upd3 %>% select(stabb, m, k, A, Y, L_stmw, L_Y, lag_stmw, everything()) %>% 
    arrange(stabb, m, k)

    #******************#
    #Rename lag_A columns to lag_stmw
    #******************#

    hmk_upd4 <- hmk_upd3 %>% rename_with(., ~gsub("lagA", "lag_stmw", .x), starts_with("lagA"))

# FI_RATE. Exposure model: L_stmw* lag_stmw + Year_cen + L_Y ----------------------

    ses_mmg_st_finalupd <- ses_mmg_st_finaldf4 %>% 
                          rename(L_stmw = L_A, lag_stmw = lag_A) %>%  
                          rename_with(., ~gsub("lagA", "lag_stmw", .x), starts_with("lagA"))
  
  

      A_mod_upd <- lm(A ~ L_stmw*lag_stmw + year_cen ,
                  data = ses_mmg_st_finalupd %>% filter(year_cen > 0))
      
      ses_mmg_st_finalupd$A_hat <- NA
      ses_mmg_st_finalupd$A_hat[ses_mmg_st_finalupd$year_cen > 0] <- 
        predict(A_mod_upd, ses_mmg_st_finalupd %>% filter(year_cen > 0))
      


# FI_RATE. Blip = A + A*lag_stmw +  A*(k-m) -------------------------------------------
      
      #******************#
      # blip = A + A*lag_stmw +  A*(k-m)
      #******************#
    
          preds_upd <- ses_mmg_st_finalupd %>% select(year_cen, stabb, A_hat) %>% 
                    rename(m = year_cen)
      
          hmk_upd5 <- merge(hmk_upd4, preds_upd, by = c("stabb", "m"), all.x = T)
          
          
          hmk_upd6 <- hmk_upd5 %>% select(stabb, m, k, everything()) %>% 
            arrange(stabb, m, k) %>% filter(!is.na(Y) & !is.na(L_stmw) &
                                                        !is.na(lag_stmw) &
                                                        !is.na(L_Y) )
          
          hmk_upd6$sq_lag_stmw <- (hmk_upd6$lag_stmw)^2
          #******************#
          #add "filler variables" to the estimating equation
          ##******************#
          
          hmk_upd6$S1 <- hmk_upd6$A
          hmk_upd6$S2 <- hmk_upd6$A*hmk_upd6$lag_stmw
          hmk_upd6$S3 <- hmk_upd6$A*(hmk_upd6$k - hmk_upd6$m)

          years <- min(hmk_upd6$m):max(hmk_upd6$m)



# FI_RATE. EE --------
    

              compute_est_eq_psi_upd <- function(psi,Hmk=hmk_upd6){
                #develop a matrix to hold each psi parameter for each row 
                #(psi_mat has column dimensions the same as number of psi parameters in blip model
                psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                
                #develop a matrix to hold each gamma value per year (6 years)
                gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                
                #change column names
                colnames(gammas) <- paste0('gamma_', years, '_k')
                
                #for each year where k>= year of interest or m is less than or equal to
                # year of interest,
                #gamma_year = psi*(sum of parameters of blip model)
                #for gamma_year of interest (year of outcome), 
                #if k is >= year of interest or m is less than or equal to
                # year of interest, then gamma_year of interest = 
                # psi*(sum of parameters of blip model for that year of interest)
                for(j in 1:length(years)){
                  gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                    (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                      rowSums(cbind(
                              Hmk[ , paste0("A_", years[j])],
                              Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                              Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                }
                
                #add across years
                gamma <- rowSums(gammas)
                
                #calculate untreated counterfactual outcome H
                Hmk$H <- Hmk$Y - gamma
                
                Hmk <- Hmk %>%
                  group_by(stabb,m) %>%
                  dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) 
                
                Hmk$H_diffs <- Hmk$H - Hmk$H_lag
                
                est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                H_mod <- lm(H_diffs ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                              L_stmw*sq_lag_stmw, data = est_mat)
                
                est_mat$V <- predict(H_mod, newdata = est_mat)
                
                temp <- (est_mat$H_diffs - est_mat$V)*(est_mat[, c('S1','S2','S3')]-cbind(
                  est_mat$A_hat,
                  est_mat$A_hat*(est_mat$lag_stmw),
                  est_mat$A_hat*(est_mat$k-est_mat$m)))
                
                colSums(temp)
              }
              
              #******************#
              #Solver
              ##******************#
              
              ss_upd <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_upd)
              psi_hat_fi <- ss_upd$x
              psi_hat_fi
              
# [A] -0.044375925 
# [A*lag_A]  0.012842639
# [A*(k-m)] -0.003809603





# FI_RATE. Bootstrapped SEs --------------------------------------------

nboot <- 500
psi_hat_fi_boots <- vector(mode ='list', length = nboot)
ses_mmg_st_finaldf4 <- ses_mmg_st_finaldf4 %>% arrange(stabb, year)

#*********************************#
#rep for 2010 - 2018
#*********************************#
sts <- unique(ses_mmg_st_finaldf4$stabb)

data_inds <- lapply(1:length(sts), function(i)((i-1)*9+1):(i*9))

for(b in 1:nboot){
  set.seed(b)
  
  samp_sts <- sample(1:length(sts),length(sts), replace=T)
  mod_inds <- unlist(data_inds[samp_sts])
  
  #Get states from sampling
  #*********************************#
  data_boot <- ses_mmg_st_finaldf4[mod_inds, ]
  
  #Create new ID (don't use stabb
  #*********************************#
  data_boot$id <- rep(1:length(samp_sts), each=9)
  data_boot <- data_boot %>% select(id, everything())
                       
# HMK ---------------------------------------------------------------------
    ids_upd_boot <- unique(data_boot$id)
    ntimes <- 9
    wides_boot <- wides %>% filter(stabb %in% unique(data_boot$stabb))
    
    #******************#
    #M AND K
    #M is 1:9 -> 2011:2018
    #******************#
    
    mk_mat_upd_boot <- expand_grid(m = 1:(ntimes-1), k = 0:(ntimes-1))
    
    #select k's that are >= m-1
    #N = ids = 50 states
    #******************#

    mk_mat_upd_boot <- mk_mat_upd_boot %>% filter(k >= (m-1)) %>% arrange(m)

    hmk_upd_boot <- cbind(id = rep(ids_upd_boot, each = nrow(mk_mat_upd_boot)), 
                        m = rep(mk_mat_upd_boot$m, length(ids_upd_boot)), 
                        k = rep(mk_mat_upd_boot$k, length(ids_upd_boot)))
            
    hmk_upd_boot <- as.data.frame(hmk_upd_boot)
    hmk_upd_boot$m <- as.numeric(hmk_upd_boot$m)
    hmk_upd_boot$k <- as.numeric(hmk_upd_boot$k)
    
    
    #******************#
    #Merge hmk with wides data on state
    #******************#
    hmk_upd_boot2 <- merge(hmk_upd_boot, data_boot %>% select(id, stabb), 
                           by = "id", all.x = T) %>% distinct()
    hmk_upd_boot3 <- merge(hmk_upd_boot2, wides_boot, by = "stabb", all.x = T)
    
    hmk_upd_boot3 <- hmk_upd_boot3 %>% select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
    
    #******************#
    #Add Y value corresponding to each k
    #******************#
    
    ky <- data_boot %>% select(id, year_cen, FI_Rate) %>% 
      rename(k = year_cen, Y = FI_Rate)
    
    hmk_upd_boot4 <- merge(hmk_upd_boot3, ky, by = c("id", "k"), all.x = T) %>% 
      select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
    
    #******************#
    #Add A value corresponding to each m
    #******************#
    
    ma <- data_boot %>% select(id, year_cen, st_mw_change) %>% 
      rename(m = year_cen, A = st_mw_change)
    
    hmk_upd_boot5 <- merge(hmk_upd_boot4, ma, by = c("id", "m"), all.x = T) %>% 
      select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
    
    #******************#
    #Add L_stmw = Baseline value corresponding to each m
    #******************#
    
    ml <- data_boot %>% select(id, year_cen, Baseline_st_mw) %>% 
      rename(m = year_cen, L_stmw = Baseline_st_mw)
    
    hmk_upd_boot6 <- merge(hmk_upd_boot5, ml, by = c("id", "m"), all.x = T) %>% 
      select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
    
    #******************#
    #Add L_Y = Baseline FI Rate corresponding to each m
    #******************#
    
    ml2 <- data_boot %>% select(id, year_cen, Baseline_FI_Rate) %>% 
      rename(m = year_cen, L_Y = Baseline_FI_Rate)
    
    hmk_upd_boot7 <- merge(hmk_upd_boot6, ml2, by = c("id", "m"), all.x = T) %>% 
      select(id, m, k, stabb, everything()) %>% arrange(id, m, k)

    #******************#
    #Add Lag_stmw value corresponding to each m
    #******************#
    
    mlag <- data_boot %>% select(id, year_cen, Lag_st_mw) %>% 
      rename(m = year_cen, lag_stmw = Lag_st_mw)
    
    hmk_upd_boot8 <- merge(hmk_upd_boot7, mlag, by = c("id", "m"), all.x = T) %>% 
      select(id, m, k, stabb, everything()) %>% arrange(id, m, k)

    hmk_upd_boot8 <- hmk_upd_boot8 %>% 
      select(id, m, k, stabb, A, Y, L_stmw, L_Y, lag_stmw, everything()) %>%
      arrange(id, m, k)

    #******************#
    #Rename lag_A columns to lag_stmw
    #******************#

    hmk_upd_boot8 <- hmk_upd_boot8 %>% rename_with(., ~gsub("lagA", "lag_stmw", .x), starts_with("lagA"))

  
# FI_RATE. EXPOSURE MODEL: L_stmw* lag_stmw + Year_cen + L_Y ----------------------

    data_boot2 <- data_boot %>% 
                          rename(L_stmw = L_A, lag_stmw = lag_A) %>%  
                          rename_with(., ~gsub("lagA", "lag_stmw", .x), starts_with("lagA"))
  
  

      A_mod_upd_boot <- lm(A ~ L_stmw*lag_stmw + year_cen ,
                  data = data_boot2 %>% filter(year_cen > 0))
      
      data_boot2$A_hat <- NA
      data_boot2$A_hat[data_boot2$year_cen > 0] <- 
        predict(A_mod_upd_boot, data_boot2 %>% filter(year_cen > 0))
      



# FI_RATE. Blip = A + A*lag_stmw +  A*(k-m) -------------------------------------------
      
      #******************#
      # blip = A + A*lag_stmw +  A*(k-m)
      #******************#
    
          preds_upd_boot <- data_boot2 %>% select(id, year_cen, A_hat) %>% 
                    rename(m = year_cen)
      
          hmk_upd_boot9 <- merge(hmk_upd_boot8, 
                                 preds_upd_boot, by = c("id", "m"), all.x = T)
          
          
          hmk_upd_boot10 <- hmk_upd_boot9 %>% select(id, m, k, everything()) %>% 
            arrange(id, m, k) %>% filter(!is.na(Y) & !is.na(L_stmw) &
                                                        !is.na(lag_stmw) &
                                                        !is.na(L_Y) )
          
          hmk_upd_boot10$sq_lag_stmw <- (hmk_upd_boot10$lag_stmw)^2
          
          #******************#
          #add "filler variables" to the estimating equation
          ##******************#
          
          hmk_upd_boot10$S1 <- hmk_upd_boot10$A
          hmk_upd_boot10$S2 <- hmk_upd_boot10$A*hmk_upd_boot10$lag_stmw
          hmk_upd_boot10$S3 <- hmk_upd_boot10$A*(hmk_upd_boot10$k - hmk_upd_boot10$m)

          years <- min(hmk_upd_boot10$m):max(hmk_upd_boot10$m)


# FI_RATE. EE --------
    

              compute_est_eq_psi_upd_boot <- function(psi, Hmk=hmk_upd_boot10){
                #develop a matrix to hold each psi parameter for each row 
                #(psi_mat has column dimensions the same as number of psi parameters in blip model
                psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                
                #develop a matrix to hold each gamma value per year (6 years)
                gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                
                #change column names
                colnames(gammas) <- paste0('gamma_', years, '_k')
                
                #for each year where k>= year of interest or m is less than or equal to
                # year of interest,
                #gamma_year = psi*(sum of parameters of blip model)
                #for gamma_year of interest (year of outcome), 
                #if k is >= year of interest or m is less than or equal to
                # year of interest, then gamma_year of interest = 
                # psi*(sum of parameters of blip model for that year of interest)
                for(j in 1:length(years)){
                  gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                    (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                      rowSums(cbind(
                              Hmk[ , paste0("A_", years[j])],
                              Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                              Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                }
                
                #add across years
                gamma <- rowSums(gammas)
                
                #calculate untreated counterfactual outcome H
                Hmk$H <- Hmk$Y - gamma
                
                Hmk <- Hmk %>%
                  group_by(stabb,m) %>%
                  dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) 
                
                Hmk$H_diffs <- Hmk$H - Hmk$H_lag
                
                est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                H_mod <- lm(H_diffs ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                              L_stmw*sq_lag_stmw, data = est_mat)
                
                est_mat$V <- predict(H_mod, newdata = est_mat)
                
                temp <- (est_mat$H_diffs - est_mat$V)*(est_mat[, c('S1','S2','S3')]-cbind(
                  est_mat$A_hat,
                  est_mat$A_hat*(est_mat$lag_stmw),
                  est_mat$A_hat*(est_mat$k-est_mat$m)))
                
                colSums(temp)
              }
              
              #******************#
              #Solver
              ##******************#
              
              ss_upd_boot <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_upd_boot)
              psi_hat_fi_boots[[b]] <- ss_upd_boot$x


  }


              
# RESULTS 4.5.25 --------------------------------------------------------

    psi_hat_fi_bootsdf <- data.frame(psi_hat_fi_boots)

      #parameter estimates
      #******************************************
      {

        paste0(
        round(psi_hat_fi[1], 3), " (", 
        round((psi_hat_fi[1] - 1.96*sd(psi_hat_fi_bootsdf[1,])), 4), ", ",
        round((psi_hat_fi[1] + 1.96*sd(psi_hat_fi_bootsdf[1,])), 4), ")"
        )

         paste0(
        round(psi_hat_fi[2], 3), " (", 
        round((psi_hat_fi[2] - 1.96*sd(psi_hat_fi_bootsdf[2,])), 4), ", ",
        round((psi_hat_fi[2] + 1.96*sd(psi_hat_fi_bootsdf[2,])), 4), ")"
        )
       
        paste0(
        round(psi_hat_fi[3], 3), " (", 
        round((psi_hat_fi[3] - 1.96*sd(psi_hat_fi_bootsdf[3,])), 4), ", ",
        round((psi_hat_fi[3] + 1.96*sd(psi_hat_fi_bootsdf[3,])), 4), ")"
        )

      }

      #stratified lag A
      #******************************************
      {


    strata_lte_fi <- NULL
    
    for(i in seq(7.25, 12.5,0.25)){
      A <- 1
      lag_stmw <- i
      
      res <- NULL
      for(j in 0:3){
      a <- (psi_hat_fi[1]*A + 
                         psi_hat_fi[2]*A*lag_stmw + 
                         psi_hat_fi[3]*A*j)
                      
      b <- t(unlist(psi_hat_fi_bootsdf[1,]*A) + 
                          unlist(psi_hat_fi_bootsdf[2,]*A*lag_stmw) +
                          unlist(psi_hat_fi_bootsdf[3,]*A*j))
      
      lower <- a - 1.96*sd(b)
      upper <- a + 1.96*sd(b)
      all <- data.frame(est = a, 
                        lower_ci = lower, 
                        upper_ci = upper,
                        Aval = A,
                        lag_stmw_val = lag_stmw,
                        year = j)
                        
      res <- rbind(res, all)

      }
      
      strata_lte_fi <- rbind(strata_lte_fi, res)
      
    }

        strata_lte_fi <- strata_lte_fi %>% 
          mutate(Estimate = paste0(round(est, 3), " (", round(lower_ci,3), ", ", round(upper_ci,3), ")"))
        
   strata_lte_fi_wider <- strata_lte_fi %>% 
     select(lag_stmw_val, year, Estimate) %>% 
     pivot_wider(., id_cols = lag_stmw_val, names_from = year, values_from = Estimate)  


}


# SENSITIVITY ANALYSES TESTING ----------------------------------------------------
#3/31/25: neg c -> neg estimate, pos c -> pos estimate, works

compute_est_eq_psi_fi_c_pos <- function(psi, Hmk=hmk_upd6, c = 0.73952514){
                 #develop a matrix to hold each psi parameter for each row 
                 #(psi_mat has column dimensions the same as number of psi parameters in blip model
                 psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                 
                 #develop a matrix to hold each gamma value per year (6 years)
                 gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                 
                 #change column names
                 colnames(gammas) <- paste0('gamma_', years, '_k')
                 
                 #for each year where k>= year of interest or m is less than or equal to
                 # year of interest,
                 #gamma_year = psi*(sum of parameters of blip model)+                 #for gamma_year of interest (year of outcome), 
                 #if k is >= year of interest or m is less than or equal to
                 # year of interest, then gamma_year of interest = 
                 # psi*(sum of parameters of blip model for that year of interest)
                 for(j in 1:length(years)){
                   gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                     (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                       rowSums(cbind(
                               Hmk[ , paste0("A_", years[j])],
                               Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                               Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                 }
                 
                 #add across years
                 gamma <- rowSums(gammas)
                 
                #calculate untreated counterfactual outcome H
                Hmk$H <- Hmk$Y - gamma
                
                #Bias adjusted H
                #adding "c" based on how I calculated c above
                Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c, 0))

                Hmk$H_c <- Hmk$H + Hmk$c
                
                Hmk <- Hmk %>%
                  group_by(stabb,m) %>%
                  dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) 
                
                Hmk$H_diffs <- Hmk$H - Hmk$H_lag

                Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                
                est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                
                H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                              L_stmw*sq_lag_stmw, data = est_mat)

                est_mat$V_c <- predict(H_mod_c, newdata = est_mat)

                temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                  est_mat$A_hat,
                  est_mat$A_hat*(est_mat$lag_stmw),
                  est_mat$A_hat*(est_mat$k-est_mat$m)))
                
                # colSums(temp)
                colSums(temp_c)
              }
compute_est_eq_psi_fi_c_neg <- function(psi, Hmk=hmk_upd6, c = -0.73952514){
                 #develop a matrix to hold each psi parameter for each row 
                 #(psi_mat has column dimensions the same as number of psi parameters in blip model
                 psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                 
                 #develop a matrix to hold each gamma value per year (6 years)
                 gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                 
                 #change column names
                 colnames(gammas) <- paste0('gamma_', years, '_k')
                 
                 #for each year where k>= year of interest or m is less than or equal to
                 # year of interest,
                 #gamma_year = psi*(sum of parameters of blip model)+                 #for gamma_year of interest (year of outcome), 
                 #if k is >= year of interest or m is less than or equal to
                 # year of interest, then gamma_year of interest = 
                 # psi*(sum of parameters of blip model for that year of interest)
                 for(j in 1:length(years)){
                   gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                     (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                       rowSums(cbind(
                               Hmk[ , paste0("A_", years[j])],
                               Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                               Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                 }
                 
                 #add across years
                 gamma <- rowSums(gammas)
                 
                #calculate untreated counterfactual outcome H
                Hmk$H <- Hmk$Y - gamma
                
                #Bias adjusted H
                #adding "c" based on how I calculated c above
                Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c, 0))

                Hmk$H_c <- Hmk$H + Hmk$c
                
                Hmk <- Hmk %>%
                  group_by(stabb,m) %>%
                  dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) 
                
                Hmk$H_diffs <- Hmk$H - Hmk$H_lag

                Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                
                est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                
                H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                              L_stmw*sq_lag_stmw, data = est_mat)

                est_mat$V_c <- predict(H_mod_c, newdata = est_mat)

                temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                  est_mat$A_hat,
                  est_mat$A_hat*(est_mat$lag_stmw),
                  est_mat$A_hat*(est_mat$k-est_mat$m)))
                
                # colSums(temp)
                colSums(temp_c)
              }
compute_est_eq_psi_fi_c0 <- function(psi, Hmk=hmk_upd6, c = 0){
                 #develop a matrix to hold each psi parameter for each row 
                 #(psi_mat has column dimensions the same as number of psi parameters in blip model
                 psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                 
                 #develop a matrix to hold each gamma value per year (6 years)
                 gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                 
                 #change column names
                 colnames(gammas) <- paste0('gamma_', years, '_k')
                 
                 #for each year where k>= year of interest or m is less than or equal to
                 # year of interest,
                 #gamma_year = psi*(sum of parameters of blip model)+                 #for gamma_year of interest (year of outcome), 
                 #if k is >= year of interest or m is less than or equal to
                 # year of interest, then gamma_year of interest = 
                 # psi*(sum of parameters of blip model for that year of interest)
                 for(j in 1:length(years)){
                   gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                     (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                       rowSums(cbind(
                               Hmk[ , paste0("A_", years[j])],
                               Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                               Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                 }
                 
                 #add across years
                 gamma <- rowSums(gammas)
                 
                #calculate untreated counterfactual outcome H
                Hmk$H <- Hmk$Y - gamma
                
                #Bias adjusted H
                #adding "c" based on how I calculated c above
                Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c, 0))

                Hmk$H_c <- Hmk$H + Hmk$c
                
                Hmk <- Hmk %>%
                  group_by(stabb,m) %>%
                  dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) 
                
                Hmk$H_diffs <- Hmk$H - Hmk$H_lag

                Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                
                est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                
                H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                              L_stmw*sq_lag_stmw, data = est_mat)

                est_mat$V_c <- predict(H_mod_c, newdata = est_mat)

                temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                  est_mat$A_hat,
                  est_mat$A_hat*(est_mat$lag_stmw),
                  est_mat$A_hat*(est_mat$k-est_mat$m)))
                
                # colSums(temp)
                colSums(temp_c)
              }

              
              #******************#
              #Solver
              ##******************#
              
              ss_upd_fi_c_pos <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_fi_c_pos)
              psi_hat_upd_fi_c_pos <- ss_upd_fi_c_pos$x
              psi_hat_upd_fi_c_pos

              ss_upd_fi_c_neg <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_fi_c_neg)
              psi_hat_upd_fi_c_neg <- ss_upd_fi_c_neg$x
              psi_hat_upd_fi_c_neg

              ss_upd_fi_c0<- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_fi_c0)
              psi_hat_upd_fi_c0 <- ss_upd_fi_c0$x
              psi_hat_upd_fi_c0

              
                   (psi_hat_upd_fi_c_neg[1]*1 + 
                         psi_hat_upd_fi_c_neg[2]*1*9.5 + 
                         psi_hat_upd_fi_c_neg[3]*1*0)
                      
                   (psi_hat_upd_fi_c_pos[1]*1 + 
                         psi_hat_upd_fi_c_pos[2]*1*7 + 
                         psi_hat_upd_fi_c_pos[3]*1*1)


                   (psi_hat_upd_fi_c0[1]*1 + 
                         psi_hat_upd_fi_c0[2]*1*7 + 
                         psi_hat_upd_fi_c0[3]*1*1)
              
                   (psi_hat_upd[1]*1 + 
                         psi_hat_upd[2]*1*9.5 + 
                         psi_hat_upd[3]*1*0)




# FI_RATE with Cs BOOTSTRAP --------------------------------------------
  
  #*********************************#
  #BOOTSTRAP 5 C values
  #*********************************#

  {
  nboot <- 500
  psi_hat_fi_boots_cneg1 <- vector(mode ='list', length = nboot)
  psi_hat_fi_boots_cneg.5 <- vector(mode ='list', length = nboot)
  psi_hat_fi_boots_c0 <- vector(mode ='list', length = nboot)
  psi_hat_fi_boots_cpos.5 <- vector(mode ='list', length = nboot)
  psi_hat_fi_boots_cpos1 <- vector(mode ='list', length = nboot)
  
  ses_mmg_st_finaldf4 <- ses_mmg_st_finaldf4 %>% arrange(stabb, year)
  
  #*********************************#
  #rep for 2010 - 2018
  #*********************************#
  sts <- unique(ses_mmg_st_finaldf4$stabb)
  
  data_inds_neg <- lapply(1:length(sts), function(i)((i-1)*9+1):(i*9))
  
  for(b in 1:nboot){
    set.seed(b)
    
    samp_sts <- sample(1:length(sts),length(sts), replace=T)
    mod_inds <- unlist(data_inds_neg[samp_sts])
    
    #Get states from sampling
    #*********************************#
    data_boot <- ses_mmg_st_finaldf4[mod_inds, ]
    
    #Create new ID (don't use stabb
    #*********************************#
    data_boot$id <- rep(1:length(samp_sts), each=9)
    data_boot <- data_boot %>% select(id, everything())
                         
  # HMK ---------------------------------------------------------------------
      ids_upd_boot <- unique(data_boot$id)
      ntimes <- 9
      wides_boot <- wides %>% filter(stabb %in% unique(data_boot$stabb))
      
      #******************#
      #M AND K
      #M is 1:9 -> 2011:2018
      #******************#
      
      mk_mat_upd_boot <- expand_grid(m = 1:(ntimes-1), k = 0:(ntimes-1))
      
      #select k's that are >= m-1
      #N = ids = 50 states
      #******************#
  
      mk_mat_upd_boot <- mk_mat_upd_boot %>% filter(k >= (m-1)) %>% arrange(m)
  
      hmk_upd_boot <- cbind(id = rep(ids_upd_boot, each = nrow(mk_mat_upd_boot)), 
                          m = rep(mk_mat_upd_boot$m, length(ids_upd_boot)), 
                          k = rep(mk_mat_upd_boot$k, length(ids_upd_boot)))
              
      hmk_upd_boot <- as.data.frame(hmk_upd_boot)
      hmk_upd_boot$m <- as.numeric(hmk_upd_boot$m)
      hmk_upd_boot$k <- as.numeric(hmk_upd_boot$k)
      
      
      #******************#
      #Merge hmk with wides data on state
      #******************#
      hmk_upd_boot2 <- merge(hmk_upd_boot, data_boot %>% select(id, stabb), 
                             by = "id", all.x = T) %>% distinct()
      hmk_upd_boot3 <- merge(hmk_upd_boot2, wides_boot, by = "stabb", all.x = T)
      
      hmk_upd_boot3 <- hmk_upd_boot3 %>% select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add Y value corresponding to each k
      #******************#
      
      ky <- data_boot %>% select(id, year_cen, FI_Rate) %>% 
        rename(k = year_cen, Y = FI_Rate)
      
      hmk_upd_boot4 <- merge(hmk_upd_boot3, ky, by = c("id", "k"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add A value corresponding to each m
      #******************#
      
      ma <- data_boot %>% select(id, year_cen, st_mw_change) %>% 
        rename(m = year_cen, A = st_mw_change)
      
      hmk_upd_boot5 <- merge(hmk_upd_boot4, ma, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add L_stmw = Baseline value corresponding to each m
      #******************#
      
      ml <- data_boot %>% select(id, year_cen, Baseline_st_mw) %>% 
        rename(m = year_cen, L_stmw = Baseline_st_mw)
      
      hmk_upd_boot6 <- merge(hmk_upd_boot5, ml, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add L_Y = Baseline FI Rate corresponding to each m
      #******************#
      
      ml2 <- data_boot %>% select(id, year_cen, Baseline_FI_Rate) %>% 
        rename(m = year_cen, L_Y = Baseline_FI_Rate)
      
      hmk_upd_boot7 <- merge(hmk_upd_boot6, ml2, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
  
      #******************#
      #Add Lag_stmw value corresponding to each m
      #******************#
      
      mlag <- data_boot %>% select(id, year_cen, Lag_st_mw) %>% 
        rename(m = year_cen, lag_stmw = Lag_st_mw)
      
      hmk_upd_boot8 <- merge(hmk_upd_boot7, mlag, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
  
      hmk_upd_boot8 <- hmk_upd_boot8 %>% 
        select(id, m, k, stabb, A, Y, L_stmw, L_Y, lag_stmw, everything()) %>%
        arrange(id, m, k)
  
      #******************#
      #Rename lag_A columns to lag_stmw
      #******************#
  
      hmk_upd_boot8 <- hmk_upd_boot8 %>% rename_with(., ~gsub("lagA", "lag_stmw", .x), starts_with("lagA"))
  
    
  # FI_RATE. EXPOSURE MODEL: L_stmw* lag_stmw + Year_cen + L_Y ----------------------
  
      data_boot2 <- data_boot %>% 
                            rename(L_stmw = L_A, lag_stmw = lag_A) %>%  
                            rename_with(., ~gsub("lagA", "lag_stmw", .x), starts_with("lagA"))
    
    
  
        A_mod_upd_boot <- lm(A ~ L_stmw*lag_stmw + year_cen ,
                    data = data_boot2 %>% filter(year_cen > 0))
        
        data_boot2$A_hat <- NA
        data_boot2$A_hat[data_boot2$year_cen > 0] <- 
          predict(A_mod_upd_boot, data_boot2 %>% filter(year_cen > 0))
        
  
  
  
  # FI_RATE. Blip = A + A*lag_stmw +  A*(k-m) -------------------------------------------
        
        #******************#
        # blip = A + A*lag_stmw +  A*(k-m)
        #******************#
      
            preds_upd_boot <- data_boot2 %>% select(id, year_cen, A_hat) %>% 
                      rename(m = year_cen)
        
            hmk_upd_boot9 <- merge(hmk_upd_boot8, 
                                   preds_upd_boot, by = c("id", "m"), all.x = T)
            
            
            hmk_upd_boot10 <- hmk_upd_boot9 %>% select(id, m, k, everything()) %>% 
              arrange(id, m, k) %>% filter(!is.na(Y) & !is.na(L_stmw) &
                                                          !is.na(lag_stmw) &
                                                          !is.na(L_Y) )
            
            hmk_upd_boot10$sq_lag_stmw <- (hmk_upd_boot10$lag_stmw)^2
            
            #******************#
            #add "filler variables" to the estimating equation
            ##******************#
            
            hmk_upd_boot10$S1 <- hmk_upd_boot10$A
            hmk_upd_boot10$S2 <- hmk_upd_boot10$A*hmk_upd_boot10$lag_stmw
            hmk_upd_boot10$S3 <- hmk_upd_boot10$A*(hmk_upd_boot10$k - hmk_upd_boot10$m)
  
            years <- min(hmk_upd_boot10$m):max(hmk_upd_boot10$m)
  
  
  # FI_RATE. EE Cneg1 --------
      
  
  compute_est_eq_psi_boot_cneg1 <- function(psi, Hmk=hmk_upd_boot10, c = -0.73952514){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cneg1 <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cneg1)
                psi_hat_fi_boots_cneg1[[b]] <- ss_upd_boot_cneg1$x

  # FI_RATE. EE Cneg.5 --------
      
  
  compute_est_eq_psi_boot_cneg.5 <- function(psi, Hmk=hmk_upd_boot10, c = -0.3697626){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cneg.5 <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cneg.5)
                psi_hat_fi_boots_cneg.5[[b]] <- ss_upd_boot_cneg.5$x
                
  # FI_RATE. EE C0 --------
      
  
  compute_est_eq_psi_boot_c0 <- function(psi, Hmk=hmk_upd_boot10, c = 0){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_c0 <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_c0)
                psi_hat_fi_boots_c0[[b]] <- ss_upd_boot_c0$x
  
  # FI_RATE. EE Cpos.5 --------
      
  
  compute_est_eq_psi_boot_cpos.5 <- function(psi, Hmk=hmk_upd_boot10, c = 0.3697626){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cpos.5 <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cpos.5)
                psi_hat_fi_boots_cpos.5[[b]] <- ss_upd_boot_cpos.5$x
                

  # FI_RATE. EE Cpos1 --------
      
  
  compute_est_eq_psi_boot_cpos1 <- function(psi, Hmk=hmk_upd_boot10, c = 0.73952514){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cpos1 <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cpos1)
                psi_hat_fi_boots_cpos1[[b]] <- ss_upd_boot_cpos1$x


    }
  }

  #*********************************#
  #Year 0
  #*********************************#


  # [row = iteration, col = lag stmw] 
  year0_neg1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cneg1, 
                      function(iter) iter %*% mat)
        
        year0_neg1 <- cbind(year0_neg1, res)
  
        }
  
  year0_neg.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cneg.5, 
                      function(iter) iter %*% mat)
        
        year0_neg.5 <- cbind(year0_neg.5, res)
  
        }
  
  year0_0 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_c0, 
                      function(iter) iter %*% mat)
        
        year0_0 <- cbind(year0_0, res)
  
        }
  
  year0_pos.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cpos.5, 
                      function(iter) iter %*% mat)
        
        year0_pos.5 <- cbind(year0_pos.5, res)
  
        }
  
  year0_pos1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cpos1, 
                      function(iter) iter %*% mat)
        
        year0_pos1 <- cbind(year0_pos1, res)
  
        }
  
  min_maxvals0 <- NULL
  for(i in 1:dim(year0_neg1)[2]){

    d <- data.frame(
      cneg1 = year0_neg1[ , i],
      cneg0.5 = year0_neg.5[ , i],
      c0 = year0_0[ , i],
      cpos.5 = year0_pos.5[ , i],
      cpos1 = year0_pos1[ , i]
      )
    
    vals <- d %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val <- quantile(vals$min, probs = 0.025)
    max_val <- quantile(vals$max, probs = 0.975)
    
    res <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val,
                      P75 = max_val)
    
    min_maxvals0 <- rbind(min_maxvals0,res)
  }
  
  min_maxvals0 <- min_maxvals0 %>% mutate(year = 0) %>% 
                  select(year, everything())
  
  #*********************************#
  #Year 1
  #*********************************#


  # [row = iteration, col = lag stmw] 
  year1_neg1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cneg1, 
                      function(iter) iter %*% mat)
        
        year1_neg1 <- cbind(year1_neg1, res)
  
        }
  
  year1_neg.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cneg.5, 
                      function(iter) iter %*% mat)
        
        year1_neg.5 <- cbind(year1_neg.5, res)
  
        }
  
  year1_0 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_c0, 
                      function(iter) iter %*% mat)
        
        year1_0 <- cbind(year1_0, res)
  
        }
  
  year1_pos.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cpos.5, 
                      function(iter) iter %*% mat)
        
        year1_pos.5 <- cbind(year1_pos.5, res)
  
        }
  
  year1_pos1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cpos1, 
                      function(iter) iter %*% mat)
        
        year1_pos1 <- cbind(year1_pos1, res)
  
        }
  
  min_maxvals1 <- NULL
  for(i in 1:dim(year1_neg1)[2]){

    d <- data.frame(
      cneg1 = year1_neg1[ , i],
      cneg0.5 = year1_neg.5[ , i],
      c0 = year1_0[ , i],
      cpos.5 = year1_pos.5[ , i],
      cpos1 = year1_pos1[ , i]
      )
    
    vals <- d %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val <- quantile(vals$min, probs = 0.025)
    max_val <- quantile(vals$max, probs = 0.975)
    
    res <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val,
                      P75 = max_val)
    
    min_maxvals1 <- rbind(min_maxvals1,res)
  }
  
  min_maxvals1 <- min_maxvals1 %>% mutate(year = 1) %>% 
                  select(year, everything())
  
  #*********************************#
  #Year 2
  #*********************************#


  # [row = iteration, col = lag stmw] 
  year2_neg1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cneg1, 
                      function(iter) iter %*% mat)
        
        year2_neg1 <- cbind(year2_neg1, res)
  
        }
  
  year2_neg.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cneg.5, 
                      function(iter) iter %*% mat)
        
        year2_neg.5 <- cbind(year2_neg.5, res)
  
        }
  
  year2_0 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_c0, 
                      function(iter) iter %*% mat)
        
        year2_0 <- cbind(year2_0, res)
  
        }
  
  year2_pos.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cpos.5, 
                      function(iter) iter %*% mat)
        
        year2_pos.5 <- cbind(year2_pos.5, res)
  
        }
  
  year2_pos1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cpos1, 
                      function(iter) iter %*% mat)
        
        year2_pos1 <- cbind(year2_pos1, res)
  
        }
  
  min_maxvals2 <- NULL
  for(i in 1:dim(year2_neg1)[2]){

    d <- data.frame(
      cneg1 = year2_neg1[ , i],
      cneg0.5 = year2_neg.5[ , i],
      c0 = year2_0[ , i],
      cpos.5 = year2_pos.5[ , i],
      cpos1 = year2_pos1[ , i]
      )
    
    vals <- d %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val <- quantile(vals$min, probs = 0.025)
    max_val <- quantile(vals$max, probs = 0.975)
    
    res <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val,
                      P75 = max_val)
    
    min_maxvals2 <- rbind(min_maxvals2,res)
  }
  
  min_maxvals2 <- min_maxvals2 %>% mutate(year = 2) %>% 
                  select(year, everything())
  
  #*********************************#
  #Year 3
  #*********************************#


  # [row = iteration, col = lag stmw] 
  year3_neg1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cneg1, 
                      function(iter) iter %*% mat)
        
        year3_neg1 <- cbind(year3_neg1, res)
  
        }
  
  year3_neg.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cneg.5, 
                      function(iter) iter %*% mat)
        
        year3_neg.5 <- cbind(year3_neg.5, res)
  
        }
  
  year3_0 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_c0, 
                      function(iter) iter %*% mat)
        
        year3_0 <- cbind(year3_0, res)
  
        }
  
  year3_pos.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cpos.5, 
                      function(iter) iter %*% mat)
        
        year3_pos.5 <- cbind(year3_pos.5, res)
  
        }
  
  year3_pos1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cpos1, 
                      function(iter) iter %*% mat)
        
        year3_pos1 <- cbind(year3_pos1, res)
  
        }
  
  min_maxvals3 <- NULL
  for(i in 1:dim(year3_neg1)[2]){

    d <- data.frame(
      cneg1 = year3_neg1[ , i],
      cneg0.5 = year3_neg.5[ , i],
      c0 = year3_0[ , i],
      cpos.5 = year3_pos.5[ , i],
      cpos1 = year3_pos1[ , i]
      )
    
    vals <- d %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val <- quantile(vals$min, probs = 0.025)
    max_val <- quantile(vals$max, probs = 0.975)
    
    res <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val,
                      P75 = max_val)
    
    min_maxvals3 <- rbind(min_maxvals3,res)
  }
  
  min_maxvals3 <- min_maxvals3 %>% mutate(year = 3) %>% 
                  select(year, everything())
  
est0 <- strata_lte_fi %>% filter(year==0) %>% select(est)
est1 <- strata_lte_fi %>% filter(year==1) %>% select(est)
est2 <- strata_lte_fi %>% filter(year==2) %>% select(est)
est3 <- strata_lte_fi %>% filter(year==3) %>% select(est)

min_maxvals0 <- min_maxvals0 %>% mutate(est = est0) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

min_maxvals1 <- min_maxvals1 %>% mutate(est = est1) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

min_maxvals2 <- min_maxvals2 %>% mutate(est = est2) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

min_maxvals3 <- min_maxvals3 %>% mutate(est = est3) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

fi_res_final <- data.frame(
  lag_A = seq(7.25, 12.5,0.25),
  year_0 = min_maxvals0$res,
  year_1 = min_maxvals1$res,
  year_2 = min_maxvals2$res,
  year_3 = min_maxvals3$res
)
  
    psi_hat_fi_boots_cneg1_df <- data.frame(psi_hat_fi_boots_cneg1)
    psi_hat_fi_boots_cneg.5_df <- data.frame(psi_hat_fi_boots_cneg.5)
    psi_hat_fi_boots_c0_df <- data.frame(psi_hat_fi_boots_c0)
    psi_hat_fi_boots_cpos.5_df <- data.frame(psi_hat_fi_boots_cpos.5)
    psi_hat_fi_boots_cpos1_df <- data.frame(psi_hat_fi_boots_cpos1)

      #parameter estimates
      #******************************************
      {

        #Cneg1
        paste0(
        round(psi_hat_fi[1], 3), " (", 
        round((psi_hat_fi[1] - 1.96*sd(psi_hat_fi_boots_cneg1_df[1,])), 4), ", ",
        round((psi_hat_fi[1] + 1.96*sd(psi_hat_fi_boots_cneg1_df[1,])), 4), ")"
        )

        
        #Cneg.5
        paste0(
        round(psi_hat_fi[1], 3), " (", 
        round((psi_hat_fi[1] - 1.96*sd(psi_hat_fi_boots_cneg.5_df[1,])), 4), ", ",
        round((psi_hat_fi[1] + 1.96*sd(psi_hat_fi_boots_cneg.5_df[1,])), 4), ")"
        )

        #C0
        paste0(
        round(psi_hat_fi[1], 3), " (", 
        round((psi_hat_fi[1] - 1.96*sd(psi_hat_fi_boots_c0_df[1,])), 4), ", ",
        round((psi_hat_fi[1] + 1.96*sd(psi_hat_fi_boots_c0_df[1,])), 4), ")"
        )
        
        #Cpos.5
        paste0(
        round(psi_hat_fi[1], 3), " (", 
        round((psi_hat_fi[1] - 1.96*sd(psi_hat_fi_boots_cpos.5_df[1,])), 4), ", ",
        round((psi_hat_fi[1] + 1.96*sd(psi_hat_fi_boots_cpos.5_df[1,])), 4), ")"
        )

        #Cpos1
        paste0(
        round(psi_hat_fi[1], 3), " (", 
        round((psi_hat_fi[1] - 1.96*sd(psi_hat_fi_boots_cpos1_df[1,])), 4), ", ",
        round((psi_hat_fi[1] + 1.96*sd(psi_hat_fi_boots_cpos1_df[1,])), 4), ")"
        )


        #parameter 2
        #Cneg1
        paste0(
        round(psi_hat_fi[2], 3), " (", 
        round((psi_hat_fi[2] - 1.96*sd(psi_hat_fi_boots_cneg1_df[2,])), 4), ", ",
        round((psi_hat_fi[2] + 1.96*sd(psi_hat_fi_boots_cneg1_df[2,])), 4), ")"
        )

        #Cneg.5
        paste0(
        round(psi_hat_fi[2], 3), " (", 
        round((psi_hat_fi[2] - 1.96*sd(psi_hat_fi_boots_cneg.5_df[2,])), 4), ", ",
        round((psi_hat_fi[2] + 1.96*sd(psi_hat_fi_boots_cneg.5_df[2,])), 4), ")"
        )

        #C0
        paste0(
        round(psi_hat_fi[2], 3), " (", 
        round((psi_hat_fi[2] - 1.96*sd(psi_hat_fi_boots_c0_df[2,])), 4), ", ",
        round((psi_hat_fi[2] + 1.96*sd(psi_hat_fi_boots_c0_df[2,])), 4), ")"
        )
       
        #Cpos.5
        paste0(
        round(psi_hat_fi[2], 3), " (", 
        round((psi_hat_fi[2] - 1.96*sd(psi_hat_fi_boots_cpos.5_df[2,])), 4), ", ",
        round((psi_hat_fi[2] + 1.96*sd(psi_hat_fi_boots_cpos.5_df[2,])), 4), ")"
        )

        #Cpos1
        paste0(
        round(psi_hat_fi[2], 3), " (", 
        round((psi_hat_fi[2] - 1.96*sd(psi_hat_fi_boots_cpos1_df[2,])), 4), ", ",
        round((psi_hat_fi[2] + 1.96*sd(psi_hat_fi_boots_cpos1_df[2,])), 4), ")"
        )

        #parameter 3
        #Cneg1
        paste0(
        round(psi_hat_fi[3], 3), " (", 
        round((psi_hat_fi[3] - 1.96*sd(psi_hat_fi_boots_cneg1_df[3,])), 4), ", ",
        round((psi_hat_fi[3] + 1.96*sd(psi_hat_fi_boots_cneg1_df[3,])), 4), ")"
        )

        #Cneg.5
        paste0(
        round(psi_hat_fi[3], 3), " (", 
        round((psi_hat_fi[3] - 1.96*sd(psi_hat_fi_boots_cneg.5_df[3,])), 4), ", ",
        round((psi_hat_fi[3] + 1.96*sd(psi_hat_fi_boots_cneg.5_df[3,])), 4), ")"
        )

        #C0
        paste0(
        round(psi_hat_fi[3], 3), " (", 
        round((psi_hat_fi[3] - 1.96*sd(psi_hat_fi_boots_c0_df[3,])), 4), ", ",
        round((psi_hat_fi[3] + 1.96*sd(psi_hat_fi_boots_c0_df[3,])), 4), ")"
        )
        
        #Cpos.5
        paste0(
        round(psi_hat_fi[3], 3), " (", 
        round((psi_hat_fi[3] - 1.96*sd(psi_hat_fi_boots_cpos.5_df[3,])), 4), ", ",
        round((psi_hat_fi[3] + 1.96*sd(psi_hat_fi_boots_cpos.5_df[3,])), 4), ")"
        )

        #Cpos1
        paste0(
        round(psi_hat_fi[3], 3), " (", 
        round((psi_hat_fi[3] - 1.96*sd(psi_hat_fi_boots_cpos1_df[3,])), 4), ", ",
        round((psi_hat_fi[3] + 1.96*sd(psi_hat_fi_boots_cpos1_df[3,])), 4), ")"
        )

      }


# FI_RATE with Cs PROPORTIONAL to A BOOTSTRAP -----------------------------

  #*********************************#
  #BOOTSTRAP 5 C values
  #*********************************#

  {
  nboot <- 500
  psi_hat_fi_boots_cneg1_a <- vector(mode ='list', length = nboot)
  psi_hat_fi_boots_cneg.5_a <- vector(mode ='list', length = nboot)
  psi_hat_fi_boots_c0_a <- vector(mode ='list', length = nboot)
  psi_hat_fi_boots_cpos.5_a <- vector(mode ='list', length = nboot)
  psi_hat_fi_boots_cpos1_a <- vector(mode ='list', length = nboot)
  
  ses_mmg_st_finaldf4 <- ses_mmg_st_finaldf4 %>% arrange(stabb, year)
  
  #*********************************#
  #rep for 2010 - 2018
  #*********************************#
  sts <- unique(ses_mmg_st_finaldf4$stabb)
  
  data_inds_neg <- lapply(1:length(sts), function(i)((i-1)*9+1):(i*9))
  
  for(b in 1:nboot){
    set.seed(b)
    
    samp_sts <- sample(1:length(sts),length(sts), replace=T)
    mod_inds <- unlist(data_inds_neg[samp_sts])
    
    #Get states from sampling
    #*********************************#
    data_boot <- ses_mmg_st_finaldf4[mod_inds, ]
    
    #Create new ID (don't use stabb
    #*********************************#
    data_boot$id <- rep(1:length(samp_sts), each=9)
    data_boot <- data_boot %>% select(id, everything())
                         
  # HMK ---------------------------------------------------------------------
      ids_upd_boot <- unique(data_boot$id)
      ntimes <- 9
      wides_boot <- wides %>% filter(stabb %in% unique(data_boot$stabb))
      
      #******************#
      #M AND K
      #M is 1:9 -> 2011:2018
      #******************#
      
      mk_mat_upd_boot <- expand_grid(m = 1:(ntimes-1), k = 0:(ntimes-1))
      
      #select k's that are >= m-1
      #N = ids = 50 states
      #******************#
  
      mk_mat_upd_boot <- mk_mat_upd_boot %>% filter(k >= (m-1)) %>% arrange(m)
  
      hmk_upd_boot <- cbind(id = rep(ids_upd_boot, each = nrow(mk_mat_upd_boot)), 
                          m = rep(mk_mat_upd_boot$m, length(ids_upd_boot)), 
                          k = rep(mk_mat_upd_boot$k, length(ids_upd_boot)))
              
      hmk_upd_boot <- as.data.frame(hmk_upd_boot)
      hmk_upd_boot$m <- as.numeric(hmk_upd_boot$m)
      hmk_upd_boot$k <- as.numeric(hmk_upd_boot$k)
      
      
      #******************#
      #Merge hmk with wides data on state
      #******************#
      hmk_upd_boot2 <- merge(hmk_upd_boot, data_boot %>% select(id, stabb), 
                             by = "id", all.x = T) %>% distinct()
      hmk_upd_boot3 <- merge(hmk_upd_boot2, wides_boot, by = "stabb", all.x = T)
      
      hmk_upd_boot3 <- hmk_upd_boot3 %>% select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add Y value corresponding to each k
      #******************#
      
      ky <- data_boot %>% select(id, year_cen, FI_Rate) %>% 
        rename(k = year_cen, Y = FI_Rate)
      
      hmk_upd_boot4 <- merge(hmk_upd_boot3, ky, by = c("id", "k"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add A value corresponding to each m
      #******************#
      
      ma <- data_boot %>% select(id, year_cen, st_mw_change) %>% 
        rename(m = year_cen, A = st_mw_change)
      
      hmk_upd_boot5 <- merge(hmk_upd_boot4, ma, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add L_stmw = Baseline value corresponding to each m
      #******************#
      
      ml <- data_boot %>% select(id, year_cen, Baseline_st_mw) %>% 
        rename(m = year_cen, L_stmw = Baseline_st_mw)
      
      hmk_upd_boot6 <- merge(hmk_upd_boot5, ml, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add L_Y = Baseline FI Rate corresponding to each m
      #******************#
      
      ml2 <- data_boot %>% select(id, year_cen, Baseline_FI_Rate) %>% 
        rename(m = year_cen, L_Y = Baseline_FI_Rate)
      
      hmk_upd_boot7 <- merge(hmk_upd_boot6, ml2, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
  
      #******************#
      #Add Lag_stmw value corresponding to each m
      #******************#
      
      mlag <- data_boot %>% select(id, year_cen, Lag_st_mw) %>% 
        rename(m = year_cen, lag_stmw = Lag_st_mw)
      
      hmk_upd_boot8 <- merge(hmk_upd_boot7, mlag, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
  
      hmk_upd_boot8 <- hmk_upd_boot8 %>% 
        select(id, m, k, stabb, A, Y, L_stmw, L_Y, lag_stmw, everything()) %>%
        arrange(id, m, k)
  
      #******************#
      #Rename lag_A columns to lag_stmw
      #******************#
  
      hmk_upd_boot8 <- hmk_upd_boot8 %>% rename_with(., ~gsub("lagA", "lag_stmw", .x), starts_with("lagA"))
  
    
  # FI_RATE. EXPOSURE MODEL: L_stmw* lag_stmw + Year_cen + L_Y ----------------------
  
      data_boot2 <- data_boot %>% 
                            rename(L_stmw = L_A, lag_stmw = lag_A) %>%  
                            rename_with(., ~gsub("lagA", "lag_stmw", .x), starts_with("lagA"))
    
    
  
        A_mod_upd_boot <- lm(A ~ L_stmw*lag_stmw + year_cen ,
                    data = data_boot2 %>% filter(year_cen > 0))
        
        data_boot2$A_hat <- NA
        data_boot2$A_hat[data_boot2$year_cen > 0] <- 
          predict(A_mod_upd_boot, data_boot2 %>% filter(year_cen > 0))
        
  
  
  
  # FI_RATE. Blip = A + A*lag_stmw +  A*(k-m) -------------------------------------------
        
        #******************#
        # blip = A + A*lag_stmw +  A*(k-m)
        #******************#
      
            preds_upd_boot <- data_boot2 %>% select(id, year_cen, A_hat) %>% 
                      rename(m = year_cen)
        
            hmk_upd_boot9 <- merge(hmk_upd_boot8, 
                                   preds_upd_boot, by = c("id", "m"), all.x = T)
            
            
            hmk_upd_boot10 <- hmk_upd_boot9 %>% select(id, m, k, everything()) %>% 
              arrange(id, m, k) %>% filter(!is.na(Y) & !is.na(L_stmw) &
                                                          !is.na(lag_stmw) &
                                                          !is.na(L_Y) )
            
            hmk_upd_boot10$sq_lag_stmw <- (hmk_upd_boot10$lag_stmw)^2
            
            #******************#
            #add "filler variables" to the estimating equation
            ##******************#
            
            hmk_upd_boot10$S1 <- hmk_upd_boot10$A
            hmk_upd_boot10$S2 <- hmk_upd_boot10$A*hmk_upd_boot10$lag_stmw
            hmk_upd_boot10$S3 <- hmk_upd_boot10$A*(hmk_upd_boot10$k - hmk_upd_boot10$m)
  
            years <- min(hmk_upd_boot10$m):max(hmk_upd_boot10$m)
  
  
  # FI_RATE. EE Cneg1 --------
      
  
  compute_est_eq_psi_boot_cneg1_a <- function(psi, Hmk=hmk_upd_boot10, c = -0.73952514){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c*A, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cneg1_a <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cneg1_a)
                psi_hat_fi_boots_cneg1_a[[b]] <- ss_upd_boot_cneg1_a$x

  # FI_RATE. EE Cneg.5 --------
      
  
  compute_est_eq_psi_boot_cneg.5_a <- function(psi, Hmk=hmk_upd_boot10, c = -0.3697626){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c*A, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cneg.5_a <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cneg.5_a)
                psi_hat_fi_boots_cneg.5_a[[b]] <- ss_upd_boot_cneg.5_a$x
                
  # FI_RATE. EE C0 --------
      
  
  compute_est_eq_psi_boot_c0_a <- function(psi, Hmk=hmk_upd_boot10, c = 0){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c*A, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_c0_a <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_c0_a)
                psi_hat_fi_boots_c0_a[[b]] <- ss_upd_boot_c0_a$x
  
  # FI_RATE. EE Cpos.5 --------
      
  
  compute_est_eq_psi_boot_cpos.5_a <- function(psi, Hmk=hmk_upd_boot10, c = 0.3697626){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c*A, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cpos.5_a <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cpos.5_a)
                psi_hat_fi_boots_cpos.5_a[[b]] <- ss_upd_boot_cpos.5_a$x
                

  # FI_RATE. EE Cpos1 --------
      
  
  compute_est_eq_psi_boot_cpos1_a <- function(psi, Hmk=hmk_upd_boot10, c = 0.73952514){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c*A, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cpos1_a <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cpos1_a)
                psi_hat_fi_boots_cpos1_a[[b]] <- ss_upd_boot_cpos1_a$x


    }
  }

  #*********************************#
  #Year 0
  #*********************************#


  # [row = iteration, col = lag stmw] 
  year0_neg1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cneg1_a, 
                      function(iter) iter %*% mat)
        
        year0_neg1_a <- cbind(year0_neg1_a, res)
  
        }
  
  year0_neg.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cneg.5_a, 
                      function(iter) iter %*% mat)
        
        year0_neg.5_a <- cbind(year0_neg.5_a, res)
  
        }
  
  year0_0_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_c0_a, 
                      function(iter) iter %*% mat)
        
        year0_0_a <- cbind(year0_0_a, res)
  
        }
  
  year0_pos.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cpos.5_a, 
                      function(iter) iter %*% mat)
        
        year0_pos.5_a <- cbind(year0_pos.5_a, res)
  
        }
  
  year0_pos1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cpos1_a, 
                      function(iter) iter %*% mat)
        
        year0_pos1_a <- cbind(year0_pos1_a, res)
  
        }
  
  min_maxvals0_a <- NULL
  for(i in 1:dim(year0_neg1)[2]){

    d_a <- data.frame(
      cneg1 = year0_neg1_a[ , i],
      cneg0.5 = year0_neg.5_a[ , i],
      c0 = year0_0_a[ , i],
      cpos.5 = year0_pos.5_a[ , i],
      cpos1 = year0_pos1_a[ , i]
      )
    
    vals_a <- d_a %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val_a <- quantile(vals_a$min, probs = 0.025)
    max_val_a <- quantile(vals_a$max, probs = 0.975)
    
    res_a <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val_a,
                      P75 = max_val_a)
    
    min_maxvals0_a <- rbind(min_maxvals0_a,res_a)
  }
  
  min_maxvals0_a <- min_maxvals0_a %>% mutate(year = 0) %>% 
                  select(year, everything())
  
  #*********************************#
  #Year 1
  #*********************************#


  # [row = iteration, col = lag stmw] 
  year1_neg1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cneg1_a, 
                      function(iter) iter %*% mat)
        
        year1_neg1_a <- cbind(year1_neg1_a, res)
  
        }
  
  year1_neg.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cneg.5_a, 
                      function(iter) iter %*% mat)
        
        year1_neg.5_a <- cbind(year1_neg.5_a, res)
  
        }
  
  year1_0_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_c0_a, 
                      function(iter) iter %*% mat)
        
        year1_0_a <- cbind(year1_0_a, res)
  
        }
  
  year1_pos.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cpos.5_a, 
                      function(iter) iter %*% mat)
        
        year1_pos.5_a <- cbind(year1_pos.5_a, res)
  
        }
  
  year1_pos1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cpos1_a, 
                      function(iter) iter %*% mat)
        
        year1_pos1_a <- cbind(year1_pos1_a, res)
  
        }
  
  min_maxvals1_a <- NULL
  for(i in 1:dim(year1_neg1_a)[2]){

    d_a <- data.frame(
      cneg1 = year1_neg1_a[ , i],
      cneg0.5 = year1_neg.5_a[ , i],
      c0 = year1_0_a[ , i],
      cpos.5 = year1_pos.5_a[ , i],
      cpos1 = year1_pos1_a[ , i]
      )
    
    vals_a <- d_a %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val_a <- quantile(vals_a$min, probs = 0.025)
    max_val_a <- quantile(vals_a$max, probs = 0.975)
    
    res_a <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val_a,
                      P75 = max_val_a)
    
    min_maxvals1_a <- rbind(min_maxvals1_a,res_a)
  }
  
  min_maxvals1_a <- min_maxvals1_a %>% mutate(year = 1) %>% 
                  select(year, everything())
  
  #*********************************#
  #Year 2
  #*********************************#


  # [row = iteration, col = lag stmw] 
  year2_neg1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cneg1_a, 
                      function(iter) iter %*% mat)
        
        year2_neg1_a <- cbind(year2_neg1_a, res)
  
        }
  
  year2_neg.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cneg.5_a, 
                      function(iter) iter %*% mat)
        
        year2_neg.5_a <- cbind(year2_neg.5_a, res)
  
        }
  
  year2_0_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_c0_a, 
                      function(iter) iter %*% mat)
        
        year2_0_a <- cbind(year2_0_a, res)
  
        }
  
  year2_pos.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cpos.5_a, 
                      function(iter) iter %*% mat)
        
        year2_pos.5_a <- cbind(year2_pos.5_a, res)
  
        }
  
  year2_pos1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cpos1_a, 
                      function(iter) iter %*% mat)
        
        year2_pos1_a <- cbind(year2_pos1_a, res)
  
        }
  
  min_maxvals2_a <- NULL
  for(i in 1:dim(year2_neg1_a)[2]){

    d_a <- data.frame(
      cneg1 = year2_neg1_a[ , i],
      cneg0.5 = year2_neg.5_a[ , i],
      c0 = year2_0_a[ , i],
      cpos.5 = year2_pos.5_a[ , i],
      cpos1 = year2_pos1_a[ , i]
      )
    
    vals_a <- d_a %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val_a <- quantile(vals_a$min, probs = 0.025)
    max_val_a <- quantile(vals_a$max, probs = 0.975)
    
    res_a <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val_a,
                      P75 = max_val_a)
    
    min_maxvals2_a <- rbind(min_maxvals2_a,res_a)
  }
  
  min_maxvals2_a <- min_maxvals2_a %>% mutate(year = 2) %>% 
                  select(year, everything())
  
  #*********************************#
  #Year 3
  #*********************************#


  # [row = iteration, col = lag stmw] 
  year3_neg1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cneg1_a, 
                      function(iter) iter %*% mat)
        
        year3_neg1_a <- cbind(year3_neg1_a, res)
  
        }
  
  year3_neg.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cneg.5_a, 
                      function(iter) iter %*% mat)
        
        year3_neg.5_a <- cbind(year3_neg.5_a, res)
  
        }
  
  year3_0_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_c0_a, 
                      function(iter) iter %*% mat)
        
        year3_0_a <- cbind(year3_0_a, res)
  
        }
  
  year3_pos.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cpos.5_a, 
                      function(iter) iter %*% mat)
        
        year3_pos.5_a <- cbind(year3_pos.5_a, res)
  
        }
  
  year3_pos1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_fi_boots_cpos1_a, 
                      function(iter) iter %*% mat)
        
        year3_pos1_a <- cbind(year3_pos1_a, res)
  
        }
  
  min_maxvals3_a <- NULL
  for(i in 1:dim(year3_neg1_a)[2]){

    d_a <- data.frame(
      cneg1 = year3_neg1_a[ , i],
      cneg0.5 = year3_neg.5_a[ , i],
      c0 = year3_0_a[ , i],
      cpos.5 = year3_pos.5_a[ , i],
      cpos1 = year3_pos1_a[ , i]
      )
    
    vals_a <- d_a %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val_a <- quantile(vals_a$min, probs = 0.025)
    max_val_a <- quantile(vals_a$max, probs = 0.975)
    
    res_a <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val_a,
                      P75 = max_val_a)
    
    min_maxvals3_a <- rbind(min_maxvals3_a,res_a)
  }
  
  min_maxvals3_a <- min_maxvals3_a %>% mutate(year = 3) %>% 
                  select(year, everything())
  
est0 <- strata_lte_fi %>% filter(year==0) %>% select(est)
est1 <- strata_lte_fi %>% filter(year==1) %>% select(est)
est2 <- strata_lte_fi %>% filter(year==2) %>% select(est)
est3 <- strata_lte_fi %>% filter(year==3) %>% select(est)

min_maxvals0_a <- min_maxvals0_a %>% mutate(est = est0) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

min_maxvals1_a <- min_maxvals1_a %>% mutate(est = est1) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

min_maxvals2_a <- min_maxvals2_a %>% mutate(est = est2) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

min_maxvals3_a <- min_maxvals3_a %>% mutate(est = est3) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

fi_res_a_final <- data.frame(
  lag_A = seq(7.25, 12.5,0.25),
  year_0 = min_maxvals0_a$res,
  year_1 = min_maxvals1_a$res,
  year_2 = min_maxvals2_a$res,
  year_3 = min_maxvals3_a$res
)

    psi_hat_fi_boots_cneg1_a_df <- data.frame(psi_hat_fi_boots_cneg1_a)
    psi_hat_fi_boots_cneg.5_a_df <- data.frame(psi_hat_fi_boots_cneg.5_a)
    psi_hat_fi_boots_c0_a_df <- data.frame(psi_hat_fi_boots_c0_a)
    psi_hat_fi_boots_cpos.5_a_df <- data.frame(psi_hat_fi_boots_cpos.5_a)
    psi_hat_fi_boots_cpos1_a_df <- data.frame(psi_hat_fi_boots_cpos1_a)

      #parameter estimates
      #******************************************
      {

        #Cneg1
        paste0(
        round(psi_hat_fi[1], 3), " (", 
        round((psi_hat_fi[1] - 1.96*sd(psi_hat_fi_boots_cneg1_a_df[1,])), 4), ", ",
        round((psi_hat_fi[1] + 1.96*sd(psi_hat_fi_boots_cneg1_a_df[1,])), 4), ")"
        )

        
        #Cneg.5
        paste0(
        round(psi_hat_fi[1], 3), " (", 
        round((psi_hat_fi[1] - 1.96*sd(psi_hat_fi_boots_cneg.5_a_df[1,])), 4), ", ",
        round((psi_hat_fi[1] + 1.96*sd(psi_hat_fi_boots_cneg.5_a_df[1,])), 4), ")"
        )

        #C0
        paste0(
        round(psi_hat_fi[1], 3), " (", 
        round((psi_hat_fi[1] - 1.96*sd(psi_hat_fi_boots_c0_a_df[1,])), 4), ", ",
        round((psi_hat_fi[1] + 1.96*sd(psi_hat_fi_boots_c0_a_df[1,])), 4), ")"
        )
        
        #Cpos.5
        paste0(
        round(psi_hat_fi[1], 3), " (", 
        round((psi_hat_fi[1] - 1.96*sd(psi_hat_fi_boots_cpos.5_a_df[1,])), 4), ", ",
        round((psi_hat_fi[1] + 1.96*sd(psi_hat_fi_boots_cpos.5_a_df[1,])), 4), ")"
        )

        #Cpos1
        paste0(
        round(psi_hat_fi[1], 3), " (", 
        round((psi_hat_fi[1] - 1.96*sd(psi_hat_fi_boots_cpos1_a_df[1,])), 4), ", ",
        round((psi_hat_fi[1] + 1.96*sd(psi_hat_fi_boots_cpos1_a_df[1,])), 4), ")"
        )


        #parameter 2
        #Cneg1
        paste0(
        round(psi_hat_fi[2], 3), " (", 
        round((psi_hat_fi[2] - 1.96*sd(psi_hat_fi_boots_cneg1_a_df[2,])), 4), ", ",
        round((psi_hat_fi[2] + 1.96*sd(psi_hat_fi_boots_cneg1_a_df[2,])), 4), ")"
        )

        #Cneg.5
        paste0(
        round(psi_hat_fi[2], 3), " (", 
        round((psi_hat_fi[2] - 1.96*sd(psi_hat_fi_boots_cneg.5_a_df[2,])), 4), ", ",
        round((psi_hat_fi[2] + 1.96*sd(psi_hat_fi_boots_cneg.5_a_df[2,])), 4), ")"
        )

        #C0
        paste0(
        round(psi_hat_fi[2], 3), " (", 
        round((psi_hat_fi[2] - 1.96*sd(psi_hat_fi_boots_c0_a_df[2,])), 4), ", ",
        round((psi_hat_fi[2] + 1.96*sd(psi_hat_fi_boots_c0_a_df[2,])), 4), ")"
        )
       
        #Cpos.5
        paste0(
        round(psi_hat_fi[2], 3), " (", 
        round((psi_hat_fi[2] - 1.96*sd(psi_hat_fi_boots_cpos.5_a_df[2,])), 4), ", ",
        round((psi_hat_fi[2] + 1.96*sd(psi_hat_fi_boots_cpos.5_a_df[2,])), 4), ")"
        )

        #Cpos1
        paste0(
        round(psi_hat_fi[2], 3), " (", 
        round((psi_hat_fi[2] - 1.96*sd(psi_hat_fi_boots_cpos1_a_df[2,])), 4), ", ",
        round((psi_hat_fi[2] + 1.96*sd(psi_hat_fi_boots_cpos1_a_df[2,])), 4), ")"
        )

        #parameter 3
        #Cneg1
        paste0(
        round(psi_hat_fi[3], 3), " (", 
        round((psi_hat_fi[3] - 1.96*sd(psi_hat_fi_boots_cneg1_a_df[3,])), 4), ", ",
        round((psi_hat_fi[3] + 1.96*sd(psi_hat_fi_boots_cneg1_a_df[3,])), 4), ")"
        )

        #Cneg.5
        paste0(
        round(psi_hat_fi[3], 3), " (", 
        round((psi_hat_fi[3] - 1.96*sd(psi_hat_fi_boots_cneg.5_a_df[3,])), 4), ", ",
        round((psi_hat_fi[3] + 1.96*sd(psi_hat_fi_boots_cneg.5_a_df[3,])), 4), ")"
        )

        #C0
        paste0(
        round(psi_hat_fi[3], 3), " (", 
        round((psi_hat_fi[3] - 1.96*sd(psi_hat_fi_boots_c0_a_df[3,])), 4), ", ",
        round((psi_hat_fi[3] + 1.96*sd(psi_hat_fi_boots_c0_a_df[3,])), 4), ")"
        )
        
        #Cpos.5
        paste0(
        round(psi_hat_fi[3], 3), " (", 
        round((psi_hat_fi[3] - 1.96*sd(psi_hat_fi_boots_cpos.5_a_df[3,])), 4), ", ",
        round((psi_hat_fi[3] + 1.96*sd(psi_hat_fi_boots_cpos.5_a_df[3,])), 4), ")"
        )

        #Cpos1 
        paste0(
        round(psi_hat_fi[3], 3), " (", 
        round((psi_hat_fi[3] - 1.96*sd(psi_hat_fi_boots_cpos1_a_df[3,])), 4), ", ",
        round((psi_hat_fi[3] + 1.96*sd(psi_hat_fi_boots_cpos1_a_df[3,])), 4), ")"
        )

      }



}

# POVERTY -----------------------------------------------------------------

{
  
# Poverty st population of 18-64 yr olds--------------------------------------------------------

ses_sub_pov <- ses %>% select(stname, stabb, 
                  year,st_mw_bls, st_mw_super, st_sahie1864_popn_all, st_sahie1864_popn_138fpl) %>% distinct()

ses_sub_pov <- ses_sub_pov %>% mutate(pov = ((st_sahie1864_popn_138fpl/st_sahie1864_popn_all)*100))

# Poverty: DATA PREP STATE ------------------------------------------------------------

ses_sub_pov <- ses_sub_pov %>%
  mutate(st_mw = ifelse(is.na(st_mw_super), st_mw_bls, st_mw_super))
ses_sub_pov <- ses_sub_pov %>% select(stabb, year, st_mw, pov) %>% distinct() %>% 
  filter(year > 2009 & year < 2019) %>% filter(!is.na(pov)) #Alaska duplicated some have pov number some don't

#******************#
#LAG EXPOSURE AND OUTCOME
#******************#
ses_sub_pov_list <- split(ses_sub_pov, ses_sub_pov$stabb) 
ses_sub_pov_list2 <- lapply(ses_sub_pov_list, function(x){
  x <- x %>% arrange(year) %>%
    mutate(Lag_st_mw = lag(st_mw),
           Lag_pov = lag(pov))
  return(x)
})
ses_sub_pov_finaldf <- bind_rows(ses_sub_pov_list2)


#******************#
#Year centered at 2010 = baseline year
#******************#
ses_sub_pov_finaldf$year_cen <- ses_sub_pov_finaldf$year - 2010
unique(ses_sub_pov_finaldf$year_cen)

#******************#
#Data Wide
#******************#

ntimes <- length(unique(ses_sub_pov_finaldf$year_cen))

#change in exposure
ses_sub_pov_finaldf <- ses_sub_pov_finaldf %>%
  mutate(st_mw_change = st_mw - Lag_st_mw)

#Baseline exposure
#******************#

  baseline_st_mw <- ses_sub_pov_finaldf %>% filter(year_cen == 0) %>%
                        select(stabb, st_mw) %>%
                        rename(Baseline_st_mw = st_mw) %>% distinct()

  ses_sub_pov_finaldf2 <- merge(ses_sub_pov_finaldf,
                            baseline_st_mw, by = c("stabb"), all.x = T)

#Baseline outcome
#******************#

  baseline_pov <- ses_sub_pov_finaldf2 %>% filter(year_cen == 0) %>%
                      select(stabb, pov) %>%
                      rename(Baseline_pov = pov)
  ses_sub_pov_finaldf3 <- merge(ses_sub_pov_finaldf2, baseline_pov,
                    by = c("stabb"), all.x = T)

#A wide -> change in exposure
#******************#

A_wide <- ses_sub_pov_finaldf3 %>% select(year_cen, stabb, st_mw_change) %>%
                      pivot_wider(.,
                                  names_from="year_cen", values_from = "st_mw_change")

colnames(A_wide) <- c("stabb", paste0("A_", 0:(ntimes-1)))

#L1 wide -> baseline exposure
#******************#

L_wide1 <- ses_sub_pov_finaldf3 %>% select(year_cen, stabb, Baseline_st_mw) %>%
                      pivot_wider(.,
                                  names_from="year_cen", values_from = "Baseline_st_mw")

colnames(L_wide1) <- c("stabb", paste0("LB_st_mw_", 0:(ntimes-1)))

#L2 wide -> baseline outcome 1
#******************#

L_wide2 <- ses_sub_pov_finaldf3 %>% select(year_cen, stabb, Baseline_pov) %>%
                      pivot_wider(.,
                                  names_from="year_cen", values_from = "Baseline_pov")

colnames(L_wide2) <- c("stabb", paste0("LB_pov_", 0:(ntimes-1)))


#Y1 wide -> FI_Rate
#******************#

Y1_wide <- ses_sub_pov_finaldf3 %>% select(year_cen, stabb, pov) %>%
                      pivot_wider(., names_from="year_cen",
                                  values_from = "pov")

colnames(Y1_wide) <- c("stabb", paste0("Y_pov_", 0:(ntimes-1)))

#lag st min wage
#******************#

lagA_wide <- ses_sub_pov_finaldf3 %>% select(year_cen, stabb, Lag_st_mw) %>%
                      pivot_wider(., names_from="year_cen",
                                  values_from = "Lag_st_mw")

colnames(lagA_wide) <- c("stabb", paste0("lag_stmw_", 0:(ntimes-1)))


#merge A, L, Y wide with ses_mmg_finaldf3
wides_pov <- merge(A_wide, L_wide1, by = "stabb", all.x = T)
wides_pov <- merge(wides_pov, L_wide2, by = "stabb", all.x = T)
wides_pov <- merge(wides_pov, Y1_wide, by = "stabb", all.x = T)
wides_pov <-  merge(wides_pov, lagA_wide, by = "stabb", all.x = T)
ses_sub_pov_finaldf4 <- merge(ses_sub_pov_finaldf3, wides_pov, by = "stabb", all.x = T)


ses_sub_pov_finaldf4$A <- ses_sub_pov_finaldf4$st_mw_change
ses_sub_pov_finaldf4$L_stmw <- ses_sub_pov_finaldf4$Baseline_st_mw
ses_sub_pov_finaldf4$lag_stmw <- ses_sub_pov_finaldf4$Lag_st_mw
ses_sub_pov_finaldf4$L_Y <- ses_sub_pov_finaldf4$Baseline_pov
ses_sub_pov_finaldf4$Y <- ses_sub_pov_finaldf4$pov

# Poverty: HMK -------------------------------------------------------------

    ids_pov <- unique(ses_sub_pov_finaldf4$stabb)
    
    #******************#
    #M AND K
    #M is 1:9 -> 2011:2018
    #******************#
    
    mk_mat_pov <- expand_grid(m = 1:(ntimes-1), k = 0:(ntimes-1))
    
    #select k's that are >= m-1
    mk_mat_pov <- mk_mat_pov %>% filter(k >= (m-1)) %>% arrange(m)
    
    #
    #N = ids = 50 states
    #
    
    hmk_pov <- cbind(id = rep(ids_pov, each = nrow(mk_mat_pov)), 
                        m = rep(mk_mat_pov$m,length(ids_pov)), 
                        k = rep(mk_mat_pov$k,length(ids_pov)))
            
    hmk_pov <- as.data.frame(hmk_pov)
    hmk_pov$m <- as.numeric(hmk_pov$m)
    hmk_pov$k <- as.numeric(hmk_pov$k)
    
    
    #******************#
    #Merge hmk with wides data on state
    #******************#
    
    hmk2_pov <- merge(hmk_pov %>% rename(stabb = id), wides_pov, by = "stabb", all.x = T)
    
    #******************#
    #Add Y value corresponding to each k
    #******************#
    
    ky <- ses_sub_pov_finaldf4 %>% select(stabb, year_cen, pov) %>% 
      rename(k = year_cen, Y = pov)
    
    hmk3_pov <- merge(hmk2_pov, ky, by = c("stabb", "k"), all.x = T)
    
    #******************#
    #Add A value corresponding to each m
    #******************#
    
    ma <- ses_sub_pov_finaldf4 %>% select(stabb, year_cen, st_mw_change) %>% 
      rename(m = year_cen, A = st_mw_change)
    hmk3_pov <- merge(hmk3_pov, ma, by = c("stabb", "m"), all.x = T)
    
    #******************#
    #Add L_stmw = Baseline value corresponding to each m
    #******************#
    
    ml <- ses_sub_pov_finaldf4 %>% select(stabb, year_cen, Baseline_st_mw) %>% 
      rename(m = year_cen, L_stmw = Baseline_st_mw)
    hmk3_pov <- merge(hmk3_pov, ml, by = c("stabb", "m"), all.x = T)
    
    #******************#
    #Add L_Y = Baseline Y corresponding to each m
    #******************#
    
    ml2 <- ses_sub_pov_finaldf4 %>% select(stabb, year_cen, Baseline_pov) %>% 
      rename(m = year_cen, L_Y = Baseline_pov)
    hmk3_pov <- merge(hmk3_pov, ml2, by = c("stabb", "m"), all.x = T)

    #******************#
    #Add Lag_stmw value value corresponding to each m
    #******************#
    mlag <- ses_sub_pov_finaldf4 %>% select(stabb, year_cen, Lag_st_mw) %>% 
      rename(m = year_cen, lag_stmw = Lag_st_mw)
    hmk3_pov <- merge(hmk3_pov, mlag, by = c("stabb", "m"), all.x = T)

    hmk3_pov <- hmk3_pov %>% select(stabb, m, k, A, Y, L_stmw, L_Y, lag_stmw, everything()) %>% 
    arrange(stabb, m, k)


# Poverty: EXPOSURE MODEL: L_A* lag_A + Year_cen + L_Y  ----------------------

      A_mod_pov <- lm(A ~ L_stmw*lag_stmw + year_cen,
                  data = ses_sub_pov_finaldf4 %>% filter(year_cen > 0))
      
      ses_sub_pov_finaldf4$A_hat <- NA
      ses_sub_pov_finaldf4$A_hat[ses_sub_pov_finaldf4$year_cen > 0] <- predict(A_mod_pov, 
                                                                           ses_sub_pov_finaldf4 %>% filter(year_cen > 0))
      
# Poverty: Blip = A + A*lag_stmw +  A*(k-m) -------------------------------------------
      
      #******************#
      # blip = A + A*lag_stmw +  A*(k-m)
      #******************#
    
          preds_pov <- ses_sub_pov_finaldf4 %>% select(year_cen, stabb, A_hat) %>% 
                    rename(m = year_cen)
          hmk4_pov <- merge(hmk3_pov, preds_pov, by = c("stabb", "m"), all.x = T)
          
          
          hmk5_pov <- hmk4_pov %>% select(stabb, m, k, everything()) %>% 
            arrange(stabb, m, k) %>% filter(!is.na(Y) & !is.na(L_stmw) &
                                                        !is.na(lag_stmw) &
                                                        !is.na(L_Y) )
          
          hmk5_pov$sq_lag_stmw <- (hmk5_pov$lag_stmw)^2
          #******************#
          #add "filler variables" to the estimating equation
          ##******************#
          
          hmk5_pov$S1 <- hmk5_pov$A
          hmk5_pov$S2 <- hmk5_pov$A*hmk5_pov$lag_stmw
          hmk5_pov$S3 <- hmk5_pov$A*(hmk5_pov$k - hmk5_pov$m)

          table(hmk5_pov$Y, useNA = 'always')
    
          years <- min(hmk5_pov$m):max(hmk5_pov$m)


# Poverty: EE --------
    

              compute_est_eq_psi_pov <- function(psi,Hmk=hmk5_pov){
                #develop a matrix to hold each psi parameter for each row 
                #(psi_mat has column dimensions the same as number of psi parameters in blip model
                psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                
                #develop a matrix to hold each gamma value per year (6 years)
                gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                
                #change column names
                colnames(gammas) <- paste0('gamma_', years, '_k')
                
                #for each year where k>= year of interest or m is less than or equal to
                # year of interest,
                #gamma_year = psi*(sum of parameters of blip model)
                #for gamma_year of interest (year of outcome), 
                #if k is >= year of interest or m is less than or equal to
                # year of interest, then gamma_year of interest = 
                # psi*(sum of parameters of blip model for that year of interest)
                for(j in 1:length(years)){
                  gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                    (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                      rowSums(cbind(
                              Hmk[ , paste0("A_", years[j])],
                              Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                              Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                }
                
                #add across years
                gamma <- rowSums(gammas)
                
                #calculate untreated counterfactual outcome H
                Hmk$H <- Hmk$Y - gamma
                
                Hmk <- Hmk %>%
                  group_by(stabb,m) %>%
                  dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) 
                
                Hmk$H_diffs <- Hmk$H - Hmk$H_lag
                
                est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                H_mod <- lm(H_diffs ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                              L_stmw*sq_lag_stmw, data = est_mat)
                
                est_mat$V <- predict(H_mod, newdata = est_mat)
                
                temp <- (est_mat$H_diffs - est_mat$V)*(est_mat[, c('S1','S2','S3')]-cbind(
                  est_mat$A_hat,
                  est_mat$A_hat*(est_mat$lag_stmw),
                  est_mat$A_hat*(est_mat$k-est_mat$m)))
                
                colSums(temp)
              }
              
              #******************#
              #Solver
              ##******************#
              
              ss_pov <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_pov)
              psi_hat_pov <- ss_pov$x
              psi_hat_pov
              
# [A] 1.70058777
# [A*lag_A]  -0.19970108
# [A*(k-m)] 0.02999096




          
# Poverty: Bootstrapped SEs --------------------------------------------

nboot <- 500
psi_hat_pov_boots <- vector(mode ='list', length = nboot)
ses_sub_pov_finaldf4 <- ses_sub_pov_finaldf4 %>% arrange(stabb, year)

#*********************************#
#rep for 2010 - 2018
#*********************************#
sts <- unique(ses_sub_pov_finaldf4$stabb)

data_inds <- lapply(1:length(sts), function(i)((i-1)*9+1):(i*9))

for(b in 1:nboot){
  set.seed(b)
  
  samp_sts <- sample(1:length(sts),length(sts), replace=T)
  mod_inds <- unlist(data_inds[samp_sts])
  
  #Get states from sampling
  #*********************************#
  data_boot <- ses_sub_pov_finaldf4[mod_inds, ]
  
  #Create new ID (don't use stabb
  #*********************************#
  data_boot$id <- rep(1:length(samp_sts), each=9)
  data_boot <- data_boot %>% select(id, everything())
                       
# HMK ---------------------------------------------------------------------
    ids_upd_boot <- unique(data_boot$id)
    ntimes <- 9
    wides_boot <- wides_pov %>% filter(stabb %in% unique(data_boot$stabb))
    
    #******************#
    #M AND K
    #M is 1:9 -> 2011:2018
    #******************#
    
    mk_mat_upd_boot <- expand_grid(m = 1:(ntimes-1), k = 0:(ntimes-1))
    
    #select k's that are >= m-1
    #N = ids = 50 states
    #******************#

    mk_mat_upd_boot <- mk_mat_upd_boot %>% filter(k >= (m-1)) %>% arrange(m)

    hmk_upd_boot <- cbind(id = rep(ids_upd_boot, each = nrow(mk_mat_upd_boot)), 
                        m = rep(mk_mat_upd_boot$m, length(ids_upd_boot)), 
                        k = rep(mk_mat_upd_boot$k, length(ids_upd_boot)))
            
    hmk_upd_boot <- as.data.frame(hmk_upd_boot)
    hmk_upd_boot$m <- as.numeric(hmk_upd_boot$m)
    hmk_upd_boot$k <- as.numeric(hmk_upd_boot$k)
    
    
    #******************#
    #Merge hmk with wides data on state
    #******************#
    hmk_upd_boot2 <- merge(hmk_upd_boot, data_boot %>% select(id, stabb), 
                           by = "id", all.x = T) %>% distinct()
    hmk_upd_boot3 <- merge(hmk_upd_boot2, wides_boot, by = "stabb", all.x = T)
    
    hmk_upd_boot3 <- hmk_upd_boot3 %>% select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
    
    #******************#
    #Add Y value corresponding to each k
    #******************#
    
    ky <- data_boot %>% select(id, year_cen, pov) %>% 
      rename(k = year_cen, Y = pov)
    
    hmk_upd_boot4 <- merge(hmk_upd_boot3, ky, by = c("id", "k"), all.x = T) %>% 
      select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
    
    #******************#
    #Add A value corresponding to each m
    #******************#
    
    ma <- data_boot %>% select(id, year_cen, st_mw_change) %>% 
      rename(m = year_cen, A = st_mw_change)
    
    hmk_upd_boot5 <- merge(hmk_upd_boot4, ma, by = c("id", "m"), all.x = T) %>% 
      select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
    
    #******************#
    #Add L_stmw = Baseline value corresponding to each m
    #******************#
    
    ml <- data_boot %>% select(id, year_cen, Baseline_st_mw) %>% 
      rename(m = year_cen, L_stmw = Baseline_st_mw)
    
    hmk_upd_boot6 <- merge(hmk_upd_boot5, ml, by = c("id", "m"), all.x = T) %>% 
      select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
    
    #******************#
    #Add L_Y = Baseline Pov Rate corresponding to each m
    #******************#
    
    ml2 <- data_boot %>% select(id, year_cen, Baseline_pov) %>% 
      rename(m = year_cen, L_Y = Baseline_pov)
    
    hmk_upd_boot7 <- merge(hmk_upd_boot6, ml2, by = c("id", "m"), all.x = T) %>% 
      select(id, m, k, stabb, everything()) %>% arrange(id, m, k)

    #******************#
    #Add Lag_stmw value corresponding to each m
    #******************#
    
    mlag <- data_boot %>% select(id, year_cen, Lag_st_mw) %>% 
      rename(m = year_cen, lag_stmw = Lag_st_mw)
    
    hmk_upd_boot8 <- merge(hmk_upd_boot7, mlag, by = c("id", "m"), all.x = T) %>% 
      select(id, m, k, stabb, everything()) %>% arrange(id, m, k)

    hmk_upd_boot8 <- hmk_upd_boot8 %>% 
      select(id, m, k, stabb, A, Y, L_stmw, L_Y, lag_stmw, everything()) %>%
      arrange(id, m, k)


# POV EXPOSURE MODEL: L_stmw* lag_stmw + Year_cen + L_Y ----------------------


      A_mod_upd_boot <- lm(A ~ L_stmw*lag_stmw + year_cen ,
                  data = data_boot %>% filter(year_cen > 0))
      
      data_boot$A_hat <- NA
      data_boot$A_hat[data_boot$year_cen > 0] <- 
        predict(A_mod_upd_boot, data_boot %>% filter(year_cen > 0))
      



# POV Blip = A + A*lag_stmw +  A*(k-m) -------------------------------------------
      
      #******************#
      # blip = A + A*lag_stmw +  A*(k-m)
      #******************#
    
          preds_upd_boot <- data_boot %>% select(id, year_cen, A_hat) %>% 
                    rename(m = year_cen)
      
          hmk_upd_boot9 <- merge(hmk_upd_boot8, 
                                 preds_upd_boot, by = c("id", "m"), all.x = T)
          
          
          hmk_upd_boot10 <- hmk_upd_boot9 %>% select(id, m, k, everything()) %>% 
            arrange(id, m, k) %>% filter(!is.na(Y) & !is.na(L_stmw) &
                                                        !is.na(lag_stmw) &
                                                        !is.na(L_Y) )
          
          hmk_upd_boot10$sq_lag_stmw <- (hmk_upd_boot10$lag_stmw)^2
          
          #******************#
          #add "filler variables" to the estimating equation
          ##******************#
          
          hmk_upd_boot10$S1 <- hmk_upd_boot10$A
          hmk_upd_boot10$S2 <- hmk_upd_boot10$A*hmk_upd_boot10$lag_stmw
          hmk_upd_boot10$S3 <- hmk_upd_boot10$A*(hmk_upd_boot10$k - hmk_upd_boot10$m)

          years <- min(hmk_upd_boot10$m):max(hmk_upd_boot10$m)


# POV EE --------
    

              compute_est_eq_psi_pov_boot <- function(psi, Hmk=hmk_upd_boot10){
                #develop a matrix to hold each psi parameter for each row 
                #(psi_mat has column dimensions the same as number of psi parameters in blip model
                psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                
                #develop a matrix to hold each gamma value per year (6 years)
                gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                
                #change column names
                colnames(gammas) <- paste0('gamma_', years, '_k')
                
                #for each year where k>= year of interest or m is less than or equal to
                # year of interest,
                #gamma_year = psi*(sum of parameters of blip model)
                #for gamma_year of interest (year of outcome), 
                #if k is >= year of interest or m is less than or equal to
                # year of interest, then gamma_year of interest = 
                # psi*(sum of parameters of blip model for that year of interest)
                for(j in 1:length(years)){
                  gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                    (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                      rowSums(cbind(
                              Hmk[ , paste0("A_", years[j])],
                              Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                              Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                }
                
                #add across years
                gamma <- rowSums(gammas)
                
                #calculate untreated counterfactual outcome H
                Hmk$H <- Hmk$Y - gamma
                
                Hmk <- Hmk %>%
                  group_by(stabb,m) %>%
                  dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) 
                
                Hmk$H_diffs <- Hmk$H - Hmk$H_lag
                
                est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                H_mod <- lm(H_diffs ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                              L_stmw*sq_lag_stmw, data = est_mat)
                
                est_mat$V <- predict(H_mod, newdata = est_mat)
                
                temp <- (est_mat$H_diffs - est_mat$V)*(est_mat[, c('S1','S2','S3')]-cbind(
                  est_mat$A_hat,
                  est_mat$A_hat*(est_mat$lag_stmw),
                  est_mat$A_hat*(est_mat$k-est_mat$m)))
                
                colSums(temp)
              }
              
              #******************#
              #Solver
              ##******************#
              
              ss_upd_boot <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_pov_boot)
              psi_hat_pov_boots[[b]] <- ss_upd_boot$x


  }


              

# RESULTS 4.6.25 --------------------------------------------------------

    psi_hat_pov_bootsdf <- data.frame(psi_hat_pov_boots)

      #parameter estimates
      #******************************************
      {

        paste0(
        round(psi_hat_pov[1], 3), " (", 
        round((psi_hat_pov[1] - 1.96*sd(psi_hat_pov_bootsdf[1,])), 4), ", ",
        round((psi_hat_pov[1] + 1.96*sd(psi_hat_pov_bootsdf[1,])), 4), ")"
        )

         paste0(
        round(psi_hat_pov[2], 3), " (", 
        round((psi_hat_pov[2] - 1.96*sd(psi_hat_pov_bootsdf[2,])), 4), ", ",
        round((psi_hat_pov[2] + 1.96*sd(psi_hat_pov_bootsdf[2,])), 4), ")"
        )
       
        paste0(
        round(psi_hat_pov[3], 3), " (", 
        round((psi_hat_pov[3] - 1.96*sd(psi_hat_pov_bootsdf[3,])), 4), ", ",
        round((psi_hat_pov[3] + 1.96*sd(psi_hat_pov_bootsdf[3,])), 4), ")"
        )

      }

      #stratipoved lag A
      #******************************************
      {


    strata_lte_pov <- NULL
    
    for(i in seq(7.25, 12.5,0.25)){
      A <- 1
      lag_stmw <- i
      
      res <- NULL
      for(j in 0:3){
      a <- (psi_hat_pov[1]*A + 
                         psi_hat_pov[2]*A*lag_stmw + 
                         psi_hat_pov[3]*A*j)
                      
      b <- t(unlist(psi_hat_pov_bootsdf[1,]*A) + 
                          unlist(psi_hat_pov_bootsdf[2,]*A*lag_stmw) +
                          unlist(psi_hat_pov_bootsdf[3,]*A*j))
      
      lower <- a - 1.96*sd(b)
      upper <- a + 1.96*sd(b)
      all <- data.frame(est = a, 
                        lower_ci = lower, 
                        upper_ci = upper,
                        Aval = A,
                        lag_stmw_val = lag_stmw,
                        year = j)
                        
      res <- rbind(res, all)

      }
      
      strata_lte_pov <- rbind(strata_lte_pov, res)
      
    }

        strata_lte_pov <- strata_lte_pov %>% 
          mutate(Estimate = paste0(round(est, 3), " (", round(lower_ci,3), ", ", round(upper_ci,3), ")"))
        
   strata_lte_pov_wider <- strata_lte_pov %>% 
     select(lag_stmw_val, year, Estimate) %>% 
     pivot_wider(., id_cols = lag_stmw_val, names_from = year, values_from = Estimate)  


}



# Poverty with Cs BOOTSTRAP --------------------------------------------
  
  #*********************************#
  #BOOTSTRAP 5 C values
  #*********************************#

  {
  nboot <- 500
  psi_hat_pov_boots_cneg1 <- vector(mode ='list', length = nboot)
  psi_hat_pov_boots_cneg.5 <- vector(mode ='list', length = nboot)
  psi_hat_pov_boots_c0 <- vector(mode ='list', length = nboot)
  psi_hat_pov_boots_cpos.5 <- vector(mode ='list', length = nboot)
  psi_hat_pov_boots_cpos1 <- vector(mode ='list', length = nboot)
  
  ses_sub_pov_finaldf4 <- ses_sub_pov_finaldf4 %>% arrange(stabb, year)
  
  #*********************************#
  #rep for 2010 - 2018
  #*********************************#
  sts <- unique(ses_sub_pov_finaldf4$stabb)
  
  data_inds_neg <- lapply(1:length(sts), function(i)((i-1)*9+1):(i*9))
  
  for(b in 1:nboot){
    set.seed(b)
    
    samp_sts <- sample(1:length(sts),length(sts), replace=T)
    mod_inds <- unlist(data_inds_neg[samp_sts])
    
    #Get states from sampling
    #*********************************#
    data_boot <- ses_sub_pov_finaldf4[mod_inds, ]
    
    #Create new ID (don't use stabb
    #*********************************#
    data_boot$id <- rep(1:length(samp_sts), each=9)
    data_boot <- data_boot %>% select(id, everything())
                         
  # HMK ---------------------------------------------------------------------
      ids_upd_boot <- unique(data_boot$id)
      ntimes <- 9
      wides_boot <- wides_pov %>% filter(stabb %in% unique(data_boot$stabb))
      
      #******************#
      #M AND K
      #M is 1:9 -> 2011:2018
      #******************#
      
      mk_mat_upd_boot <- expand_grid(m = 1:(ntimes-1), k = 0:(ntimes-1))
      
      #select k's that are >= m-1
      #N = ids = 50 states
      #******************#
  
      mk_mat_upd_boot <- mk_mat_upd_boot %>% filter(k >= (m-1)) %>% arrange(m)
  
      hmk_upd_boot <- cbind(id = rep(ids_upd_boot, each = nrow(mk_mat_upd_boot)), 
                          m = rep(mk_mat_upd_boot$m, length(ids_upd_boot)), 
                          k = rep(mk_mat_upd_boot$k, length(ids_upd_boot)))
              
      hmk_upd_boot <- as.data.frame(hmk_upd_boot)
      hmk_upd_boot$m <- as.numeric(hmk_upd_boot$m)
      hmk_upd_boot$k <- as.numeric(hmk_upd_boot$k)
      
      
      #******************#
      #Merge hmk with wides data on state
      #******************#
      hmk_upd_boot2 <- merge(hmk_upd_boot, data_boot %>% select(id, stabb), 
                             by = "id", all.x = T) %>% distinct()
      hmk_upd_boot3 <- merge(hmk_upd_boot2, wides_boot, by = "stabb", all.x = T)
      
      hmk_upd_boot3 <- hmk_upd_boot3 %>% select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add Y value corresponding to each k
      #******************#
      
      ky <- data_boot %>% select(id, year_cen, pov) %>% 
        rename(k = year_cen, Y = pov)
      
      hmk_upd_boot4 <- merge(hmk_upd_boot3, ky, by = c("id", "k"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add A value corresponding to each m
      #******************#
      
      ma <- data_boot %>% select(id, year_cen, st_mw_change) %>% 
        rename(m = year_cen, A = st_mw_change)
      
      hmk_upd_boot5 <- merge(hmk_upd_boot4, ma, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add L_stmw = Baseline value corresponding to each m
      #******************#
      
      ml <- data_boot %>% select(id, year_cen, Baseline_st_mw) %>% 
        rename(m = year_cen, L_stmw = Baseline_st_mw)
      
      hmk_upd_boot6 <- merge(hmk_upd_boot5, ml, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add L_Y = Baseline Pov Rate corresponding to each m
      #******************#
      
      ml2 <- data_boot %>% select(id, year_cen, Baseline_pov) %>% 
        rename(m = year_cen, L_Y = Baseline_pov)
      
      hmk_upd_boot7 <- merge(hmk_upd_boot6, ml2, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
  
      #******************#
      #Add Lag_stmw value corresponding to each m
      #******************#
      
      mlag <- data_boot %>% select(id, year_cen, Lag_st_mw) %>% 
        rename(m = year_cen, lag_stmw = Lag_st_mw)
      
      hmk_upd_boot8 <- merge(hmk_upd_boot7, mlag, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
  
      hmk_upd_boot8 <- hmk_upd_boot8 %>% 
        select(id, m, k, stabb, A, Y, L_stmw, L_Y, lag_stmw, everything()) %>%
        arrange(id, m, k)
  

  # POV EXPOSURE MODEL: L_stmw* lag_stmw + Year_cen + L_Y ----------------------
  

        A_mod_upd_boot <- lm(A ~ L_stmw*lag_stmw + year_cen ,
                    data = data_boot %>% filter(year_cen > 0))
        
        data_boot$A_hat <- NA
        data_boot$A_hat[data_boot$year_cen > 0] <- 
          predict(A_mod_upd_boot, data_boot %>% filter(year_cen > 0))
        
  
  
  
  # POV Blip = A + A*lag_stmw +  A*(k-m) -------------------------------------------
        
        #******************#
        # blip = A + A*lag_stmw +  A*(k-m)
        #******************#
      
            preds_upd_boot <- data_boot %>% select(id, year_cen, A_hat) %>% 
                      rename(m = year_cen)
        
            hmk_upd_boot9 <- merge(hmk_upd_boot8, 
                                   preds_upd_boot, by = c("id", "m"), all.x = T)
            
            
            hmk_upd_boot10 <- hmk_upd_boot9 %>% select(id, m, k, everything()) %>% 
              arrange(id, m, k) %>% filter(!is.na(Y) & !is.na(L_stmw) &
                                                          !is.na(lag_stmw) &
                                                          !is.na(L_Y) )
            
            hmk_upd_boot10$sq_lag_stmw <- (hmk_upd_boot10$lag_stmw)^2
            
            #******************#
            #add "filler variables" to the estimating equation
            ##******************#
            
            hmk_upd_boot10$S1 <- hmk_upd_boot10$A
            hmk_upd_boot10$S2 <- hmk_upd_boot10$A*hmk_upd_boot10$lag_stmw
            hmk_upd_boot10$S3 <- hmk_upd_boot10$A*(hmk_upd_boot10$k - hmk_upd_boot10$m)
  
            years <- min(hmk_upd_boot10$m):max(hmk_upd_boot10$m)
  
  
  # POV EE Cneg1 --------
      
  
  compute_est_eq_psi_boot_cneg1 <- function(psi, Hmk=hmk_upd_boot10, c = -0.8586603){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cneg1 <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cneg1)
                psi_hat_pov_boots_cneg1[[b]] <- ss_upd_boot_cneg1$x

  # POV EE Cneg.5 --------
      
  
  compute_est_eq_psi_boot_cneg.5 <- function(psi, Hmk=hmk_upd_boot10, c = -0.4293302){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cneg.5 <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cneg.5)
                psi_hat_pov_boots_cneg.5[[b]] <- ss_upd_boot_cneg.5$x
                
  # POV EE C0 --------
      
  
  compute_est_eq_psi_boot_c0 <- function(psi, Hmk=hmk_upd_boot10, c = 0){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_c0 <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_c0)
                psi_hat_pov_boots_c0[[b]] <- ss_upd_boot_c0$x
  
  # POV EE Cpos.5 --------
      
  
  compute_est_eq_psi_boot_cpos.5 <- function(psi, Hmk=hmk_upd_boot10, c = 0.4293302){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cpos.5 <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cpos.5)
                psi_hat_pov_boots_cpos.5[[b]] <- ss_upd_boot_cpos.5$x
                

  # POV EE Cpos1 --------
      
  
  compute_est_eq_psi_boot_cpos1 <- function(psi, Hmk=hmk_upd_boot10, c = 0.8586603){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cpos1 <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cpos1)
                psi_hat_pov_boots_cpos1[[b]] <- ss_upd_boot_cpos1$x


    }
  }

  #*********************************#
  #Year 0
  #*********************************#


  # [row = iteration, col = lag stmw] 
  year0_pov_neg1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cneg1, 
                      function(iter) iter %*% mat)
        
        year0_pov_neg1 <- cbind(year0_pov_neg1, res)
  
        }
  
  year0_pov_neg.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cneg.5, 
                      function(iter) iter %*% mat)
        
        year0_pov_neg.5 <- cbind(year0_pov_neg.5, res)
  
        }
  
  year0_pov_0 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_c0, 
                      function(iter) iter %*% mat)
        
        year0_pov_0 <- cbind(year0_pov_0, res)
  
        }
  
  year0_pov_pos.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cpos.5, 
                      function(iter) iter %*% mat)
        
        year0_pov_pos.5 <- cbind(year0_pov_pos.5, res)
  
        }
  
  year0_pov_pos1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cpos1, 
                      function(iter) iter %*% mat)
        
        year0_pov_pos1 <- cbind(year0_pov_pos1, res)
  
        }
  
  min_maxvals0_pov <- NULL
  for(i in 1:dim(year0_pov_neg1)[2]){

    d <- data.frame(
      cneg1 = year0_pov_neg1[ , i],
      cneg0.5 = year0_pov_neg.5[ , i],
      c0 = year0_pov_0[ , i],
      cpos.5 = year0_pov_pos.5[ , i],
      cpos1 = year0_pov_pos1[ , i]
      )
    
    vals <- d %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val <- quantile(vals$min, probs = 0.025)
    max_val <- quantile(vals$max, probs = 0.975)
    
    res <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val,
                      P75 = max_val)
    
    min_maxvals0_pov <- rbind(min_maxvals0_pov,res)
  }
  
  min_maxvals0_pov <- min_maxvals0_pov %>% mutate(year = 0) %>% 
                  select(year, everything())
  
  #*********************************#
  #Year 1
  #*********************************#


  # [row = iteration, col = lag stmw] 
  year1_pov_neg1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cneg1, 
                      function(iter) iter %*% mat)
        
        year1_pov_neg1 <- cbind(year1_pov_neg1, res)
  
        }
  
  year1_pov_neg.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cneg.5, 
                      function(iter) iter %*% mat)
        
        year1_pov_neg.5 <- cbind(year1_pov_neg.5, res)
  
        }
  
  year1_pov_0 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_c0, 
                      function(iter) iter %*% mat)
        
        year1_pov_0 <- cbind(year1_pov_0, res)
  
        }
  
  year1_pov_pos.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cpos.5, 
                      function(iter) iter %*% mat)
        
        year1_pov_pos.5 <- cbind(year1_pov_pos.5, res)
  
        }
  
  year1_pov_pos1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cpos1, 
                      function(iter) iter %*% mat)
        
        year1_pov_pos1 <- cbind(year1_pov_pos1, res)
  
        }
  
  min_maxvals1_pov <- NULL
  for(i in 1:dim(year1_pov_neg1)[2]){

    d <- data.frame(
      cneg1 = year1_neg1[ , i],
      cneg0.5 = year1_neg.5[ , i],
      c0 = year1_0[ , i],
      cpos.5 = year1_pos.5[ , i],
      cpos1 = year1_pos1[ , i]
      )
    
    vals <- d %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val <- quantile(vals$min, probs = 0.025)
    max_val <- quantile(vals$max, probs = 0.975)
    
    res <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val,
                      P75 = max_val)
    
    min_maxvals1_pov <- rbind(min_maxvals1_pov,res)
  }
  
  min_maxvals1_pov <- min_maxvals1_pov %>% mutate(year = 1) %>% 
                  select(year, everything())
  
  #*********************************#
  #Year 2
  #*********************************#


  # [row = iteration, col = lag stmw] 
  year2_pov_neg1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cneg1, 
                      function(iter) iter %*% mat)
        
        year2_pov_neg1 <- cbind(year2_pov_neg1, res)
  
        }
  
  year2_pov_neg.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cneg.5, 
                      function(iter) iter %*% mat)
        
        year2_pov_neg.5 <- cbind(year2_pov_neg.5, res)
  
        }
  
  year2_pov_0 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_c0, 
                      function(iter) iter %*% mat)
        
        year2_pov_0 <- cbind(year2_pov_0, res)
  
        }
  
  year2_pov_pos.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cpos.5, 
                      function(iter) iter %*% mat)
        
        year2_pov_pos.5 <- cbind(year2_pov_pos.5, res)
  
        }
  
  year2_pov_pos1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cpos1, 
                      function(iter) iter %*% mat)
        
        year2_pov_pos1 <- cbind(year2_pov_pos1, res)
  
        }
  
  min_maxvals2_pov <- NULL
  for(i in 1:dim(year2_neg1)[2]){

    d <- data.frame(
      cneg1 = year2_neg1[ , i],
      cneg0.5 = year2_neg.5[ , i],
      c0 = year2_0[ , i],
      cpos.5 = year2_pos.5[ , i],
      cpos1 = year2_pos1[ , i]
      )
    
    vals <- d %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val <- quantile(vals$min, probs = 0.025)
    max_val <- quantile(vals$max, probs = 0.975)
    
    res <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val,
                      P75 = max_val)
    
    min_maxvals2_pov <- rbind(min_maxvals2_pov,res)
  }
  
  min_maxvals2_pov <- min_maxvals2_pov %>% mutate(year = 2) %>% 
                  select(year, everything())
  
  #*********************************#
  #Year 3
  #*********************************#


  # [row = iteration, col = lag stmw] 
  year3_pov_neg1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cneg1, 
                      function(iter) iter %*% mat)
        
        year3_pov_neg1 <- cbind(year3_pov_neg1, res)
  
        }
  
  year3_pov_neg.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cneg.5, 
                      function(iter) iter %*% mat)
        
        year3_pov_neg.5 <- cbind(year3_pov_neg.5, res)
  
        }
  
  year3_pov_0 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_c0, 
                      function(iter) iter %*% mat)
        
        year3_pov_0 <- cbind(year3_pov_0, res)
  
        }
  
  year3_pov_pos.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cpos.5, 
                      function(iter) iter %*% mat)
        
        year3_pov_pos.5 <- cbind(year3_pov_pos.5, res)
  
        }
  
  year3_pov_pos1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cpos1, 
                      function(iter) iter %*% mat)
        
        year3_pov_pos1 <- cbind(year3_pov_pos1, res)
  
        }
  
  min_maxvals3_pov <- NULL
  for(i in 1:dim(year3_neg1)[2]){

    d <- data.frame(
      cneg1 = year3_neg1[ , i],
      cneg0.5 = year3_neg.5[ , i],
      c0 = year3_0[ , i],
      cpos.5 = year3_pos.5[ , i],
      cpos1 = year3_pos1[ , i]
      )
    
    vals <- d %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val <- quantile(vals$min, probs = 0.025)
    max_val <- quantile(vals$max, probs = 0.975)
    
    res <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val,
                      P75 = max_val)
    
    min_maxvals3_pov <- rbind(min_maxvals3_pov,res)
  }
  
  min_maxvals3_pov <- min_maxvals3_pov %>% mutate(year = 3) %>% 
                  select(year, everything())
  
est0_pov <- strata_lte_pov %>% filter(year==0) %>% select(est)
est1_pov <- strata_lte_pov %>% filter(year==1) %>% select(est)
est2_pov <- strata_lte_pov %>% filter(year==2) %>% select(est)
est3_pov <- strata_lte_pov %>% filter(year==3) %>% select(est)

min_maxvals0_pov <- min_maxvals0_pov %>% mutate(est = est0_pov) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

min_maxvals1_pov <- min_maxvals1_pov %>% mutate(est = est1_pov) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

min_maxvals2_pov <- min_maxvals2_pov %>% mutate(est = est2_pov) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

min_maxvals3_pov <- min_maxvals3_pov %>% mutate(est = est3_pov) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

pov_res_final <- data.frame(
  lag_A = seq(7.25, 12.5,0.25),
  year_0 = min_maxvals0_pov$res,
  year_1 = min_maxvals1_pov$res,
  year_2 = min_maxvals2_pov$res,
  year_3 = min_maxvals3_pov$res
)

    psi_hat_pov_boots_cneg1_df <- data.frame(psi_hat_pov_boots_cneg1)
    psi_hat_pov_boots_cneg.5_df <- data.frame(psi_hat_pov_boots_cneg.5)
    psi_hat_pov_boots_c0_df <- data.frame(psi_hat_pov_boots_c0)
    psi_hat_pov_boots_cpos.5_df <- data.frame(psi_hat_pov_boots_cpos.5)
    psi_hat_pov_boots_cpos1_df <- data.frame(psi_hat_pov_boots_cpos1)

      #parameter estimates
      #******************************************
      {

        #Cneg1
        paste0(
        round(psi_hat_pov[1], 3), " (", 
        round((psi_hat_pov[1] - 1.96*sd(psi_hat_pov_boots_cneg1_df[1,])), 4), ", ",
        round((psi_hat_pov[1] + 1.96*sd(psi_hat_pov_boots_cneg1_df[1,])), 4), ")"
        )

        
        #Cneg.5
        paste0(
        round(psi_hat_pov[1], 3), " (", 
        round((psi_hat_pov[1] - 1.96*sd(psi_hat_pov_boots_cneg.5_df[1,])), 4), ", ",
        round((psi_hat_pov[1] + 1.96*sd(psi_hat_pov_boots_cneg.5_df[1,])), 4), ")"
        )

        #C0
        paste0(
        round(psi_hat_pov[1], 3), " (", 
        round((psi_hat_pov[1] - 1.96*sd(psi_hat_pov_boots_c0_df[1,])), 4), ", ",
        round((psi_hat_pov[1] + 1.96*sd(psi_hat_pov_boots_c0_df[1,])), 4), ")"
        )
        
        #Cpos.5
        paste0(
        round(psi_hat_pov[1], 3), " (", 
        round((psi_hat_pov[1] - 1.96*sd(psi_hat_pov_boots_cpos.5_df[1,])), 4), ", ",
        round((psi_hat_pov[1] + 1.96*sd(psi_hat_pov_boots_cpos.5_df[1,])), 4), ")"
        )

        #Cpos1
        paste0(
        round(psi_hat_pov[1], 3), " (", 
        round((psi_hat_pov[1] - 1.96*sd(psi_hat_pov_boots_cpos1_df[1,])), 4), ", ",
        round((psi_hat_pov[1] + 1.96*sd(psi_hat_pov_boots_cpos1_df[1,])), 4), ")"
        )


        #parameter 2
        #Cneg1
        paste0(
        round(psi_hat_pov[2], 3), " (", 
        round((psi_hat_pov[2] - 1.96*sd(psi_hat_pov_boots_cneg1_df[2,])), 4), ", ",
        round((psi_hat_pov[2] + 1.96*sd(psi_hat_pov_boots_cneg1_df[2,])), 4), ")"
        )

        #Cneg.5
        paste0(
        round(psi_hat_pov[2], 3), " (", 
        round((psi_hat_pov[2] - 1.96*sd(psi_hat_pov_boots_cneg.5_df[2,])), 4), ", ",
        round((psi_hat_pov[2] + 1.96*sd(psi_hat_pov_boots_cneg.5_df[2,])), 4), ")"
        )

        #C0
        paste0(
        round(psi_hat_pov[2], 3), " (", 
        round((psi_hat_pov[2] - 1.96*sd(psi_hat_pov_boots_c0_df[2,])), 4), ", ",
        round((psi_hat_pov[2] + 1.96*sd(psi_hat_pov_boots_c0_df[2,])), 4), ")"
        )
       
        #Cpos.5
        paste0(
        round(psi_hat_pov[2], 3), " (", 
        round((psi_hat_pov[2] - 1.96*sd(psi_hat_pov_boots_cpos.5_df[2,])), 4), ", ",
        round((psi_hat_pov[2] + 1.96*sd(psi_hat_pov_boots_cpos.5_df[2,])), 4), ")"
        )

        #Cpos1
        paste0(
        round(psi_hat_pov[2], 3), " (", 
        round((psi_hat_pov[2] - 1.96*sd(psi_hat_pov_boots_cpos1_df[2,])), 4), ", ",
        round((psi_hat_pov[2] + 1.96*sd(psi_hat_pov_boots_cpos1_df[2,])), 4), ")"
        )

        #parameter 3
        #Cneg1
        paste0(
        round(psi_hat_pov[3], 3), " (", 
        round((psi_hat_pov[3] - 1.96*sd(psi_hat_pov_boots_cneg1_df[3,])), 4), ", ",
        round((psi_hat_pov[3] + 1.96*sd(psi_hat_pov_boots_cneg1_df[3,])), 4), ")"
        )

        #Cneg.5
        paste0(
        round(psi_hat_pov[3], 3), " (", 
        round((psi_hat_pov[3] - 1.96*sd(psi_hat_pov_boots_cneg.5_df[3,])), 4), ", ",
        round((psi_hat_pov[3] + 1.96*sd(psi_hat_pov_boots_cneg.5_df[3,])), 4), ")"
        )

        #C0
        paste0(
        round(psi_hat_pov[3], 3), " (", 
        round((psi_hat_pov[3] - 1.96*sd(psi_hat_pov_boots_c0_df[3,])), 4), ", ",
        round((psi_hat_pov[3] + 1.96*sd(psi_hat_pov_boots_c0_df[3,])), 4), ")"
        )
        
        #Cpos.5
        paste0(
        round(psi_hat_pov[3], 3), " (", 
        round((psi_hat_pov[3] - 1.96*sd(psi_hat_pov_boots_cpos.5_df[3,])), 4), ", ",
        round((psi_hat_pov[3] + 1.96*sd(psi_hat_pov_boots_cpos.5_df[3,])), 4), ")"
        )

        #Cpos1
        paste0(
        round(psi_hat_pov[3], 3), " (", 
        round((psi_hat_pov[3] - 1.96*sd(psi_hat_pov_boots_cpos1_df[3,])), 4), ", ",
        round((psi_hat_pov[3] + 1.96*sd(psi_hat_pov_boots_cpos1_df[3,])), 4), ")"
        )

      }
  

# Poverty with Cs Proportional to A BOOTSTRAP --------------------------------------------
  
  #*********************************#
  #BOOTSTRAP 5 C values
  #*********************************#

  {
  nboot <- 500
  psi_hat_pov_boots_cneg1_a <- vector(mode ='list', length = nboot)
  psi_hat_pov_boots_cneg.5_a <- vector(mode ='list', length = nboot)
  psi_hat_pov_boots_c0_a <- vector(mode ='list', length = nboot)
  psi_hat_pov_boots_cpos.5_a <- vector(mode ='list', length = nboot)
  psi_hat_pov_boots_cpos1_a <- vector(mode ='list', length = nboot)
  
  ses_sub_pov_finaldf4 <- ses_sub_pov_finaldf4 %>% arrange(stabb, year)
  
  #*********************************#
  #rep for 2010 - 2018
  #*********************************#
  sts <- unique(ses_sub_pov_finaldf4$stabb)
  
  data_inds_neg <- lapply(1:length(sts), function(i)((i-1)*9+1):(i*9))
  
  for(b in 1:nboot){
    set.seed(b)
    
    samp_sts <- sample(1:length(sts),length(sts), replace=T)
    mod_inds <- unlist(data_inds_neg[samp_sts])
    
    #Get states from sampling
    #*********************************#
    data_boot <- ses_sub_pov_finaldf4[mod_inds, ]
    
    #Create new ID (don't use stabb
    #*********************************#
    data_boot$id <- rep(1:length(samp_sts), each=9)
    data_boot <- data_boot %>% select(id, everything())
                         
  # HMK ---------------------------------------------------------------------
      ids_upd_boot <- unique(data_boot$id)
      ntimes <- 9
      wides_boot <- wides_pov %>% filter(stabb %in% unique(data_boot$stabb))
      
      #******************#
      #M AND K
      #M is 1:9 -> 2011:2018
      #******************#
      
      mk_mat_upd_boot <- expand_grid(m = 1:(ntimes-1), k = 0:(ntimes-1))
      
      #select k's that are >= m-1
      #N = ids = 50 states
      #******************#
  
      mk_mat_upd_boot <- mk_mat_upd_boot %>% filter(k >= (m-1)) %>% arrange(m)
  
      hmk_upd_boot <- cbind(id = rep(ids_upd_boot, each = nrow(mk_mat_upd_boot)), 
                          m = rep(mk_mat_upd_boot$m, length(ids_upd_boot)), 
                          k = rep(mk_mat_upd_boot$k, length(ids_upd_boot)))
              
      hmk_upd_boot <- as.data.frame(hmk_upd_boot)
      hmk_upd_boot$m <- as.numeric(hmk_upd_boot$m)
      hmk_upd_boot$k <- as.numeric(hmk_upd_boot$k)
      
      
      #******************#
      #Merge hmk with wides data on state
      #******************#
      hmk_upd_boot2 <- merge(hmk_upd_boot, data_boot %>% select(id, stabb), 
                             by = "id", all.x = T) %>% distinct()
      hmk_upd_boot3 <- merge(hmk_upd_boot2, wides_boot, by = "stabb", all.x = T)
      
      hmk_upd_boot3 <- hmk_upd_boot3 %>% select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add Y value corresponding to each k
      #******************#
      
      ky <- data_boot %>% select(id, year_cen, pov) %>% 
        rename(k = year_cen, Y = pov)
      
      hmk_upd_boot4 <- merge(hmk_upd_boot3, ky, by = c("id", "k"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add A value corresponding to each m
      #******************#
      
      ma <- data_boot %>% select(id, year_cen, st_mw_change) %>% 
        rename(m = year_cen, A = st_mw_change)
      
      hmk_upd_boot5 <- merge(hmk_upd_boot4, ma, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add L_stmw = Baseline value corresponding to each m
      #******************#
      
      ml <- data_boot %>% select(id, year_cen, Baseline_st_mw) %>% 
        rename(m = year_cen, L_stmw = Baseline_st_mw)
      
      hmk_upd_boot6 <- merge(hmk_upd_boot5, ml, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add L_Y = Baseline Pov Rate corresponding to each m
      #******************#
      
      ml2 <- data_boot %>% select(id, year_cen, Baseline_pov) %>% 
        rename(m = year_cen, L_Y = Baseline_pov)
      
      hmk_upd_boot7 <- merge(hmk_upd_boot6, ml2, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
  
      #******************#
      #Add Lag_stmw value corresponding to each m
      #******************#
      
      mlag <- data_boot %>% select(id, year_cen, Lag_st_mw) %>% 
        rename(m = year_cen, lag_stmw = Lag_st_mw)
      
      hmk_upd_boot8 <- merge(hmk_upd_boot7, mlag, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
  
      hmk_upd_boot8 <- hmk_upd_boot8 %>% 
        select(id, m, k, stabb, A, Y, L_stmw, L_Y, lag_stmw, everything()) %>%
        arrange(id, m, k)
  

  # POV EXPOSURE MODEL: L_stmw* lag_stmw + Year_cen + L_Y ----------------------
  

        A_mod_upd_boot <- lm(A ~ L_stmw*lag_stmw + year_cen ,
                    data = data_boot %>% filter(year_cen > 0))
        
        data_boot$A_hat <- NA
        data_boot$A_hat[data_boot$year_cen > 0] <- 
          predict(A_mod_upd_boot, data_boot %>% filter(year_cen > 0))
        
  
  
  
  # POV Blip = A + A*lag_stmw +  A*(k-m) -------------------------------------------
        
        #******************#
        # blip = A + A*lag_stmw +  A*(k-m)
        #******************#
      
            preds_upd_boot <- data_boot %>% select(id, year_cen, A_hat) %>% 
                      rename(m = year_cen)
        
            hmk_upd_boot9 <- merge(hmk_upd_boot8, 
                                   preds_upd_boot, by = c("id", "m"), all.x = T)
            
            
            hmk_upd_boot10 <- hmk_upd_boot9 %>% select(id, m, k, everything()) %>% 
              arrange(id, m, k) %>% filter(!is.na(Y) & !is.na(L_stmw) &
                                                          !is.na(lag_stmw) &
                                                          !is.na(L_Y) )
            
            hmk_upd_boot10$sq_lag_stmw <- (hmk_upd_boot10$lag_stmw)^2
            
            #******************#
            #add "filler variables" to the estimating equation
            ##******************#
            
            hmk_upd_boot10$S1 <- hmk_upd_boot10$A
            hmk_upd_boot10$S2 <- hmk_upd_boot10$A*hmk_upd_boot10$lag_stmw
            hmk_upd_boot10$S3 <- hmk_upd_boot10$A*(hmk_upd_boot10$k - hmk_upd_boot10$m)
  
            years <- min(hmk_upd_boot10$m):max(hmk_upd_boot10$m)
  
  
  # POV EE Cneg1 --------
      
  
  compute_est_eq_psi_boot_cneg1_a <- function(psi, Hmk=hmk_upd_boot10, c = -0.8586603){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c*A, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cneg1_a <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cneg1_a)
                psi_hat_pov_boots_cneg1_a[[b]] <- ss_upd_boot_cneg1_a$x

  # POV EE Cneg.5 --------
      
  
  compute_est_eq_psi_boot_cneg.5_a <- function(psi, Hmk=hmk_upd_boot10, c = -0.4293302){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c*A, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cneg.5_a <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cneg.5_a)
                psi_hat_pov_boots_cneg.5_a[[b]] <- ss_upd_boot_cneg.5_a$x
                
  # POV EE C0 --------
      
  
  compute_est_eq_psi_boot_c0_a <- function(psi, Hmk=hmk_upd_boot10, c = 0){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c*A, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_c0_a <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_c0_a)
                psi_hat_pov_boots_c0_a[[b]] <- ss_upd_boot_c0_a$x
  
  # POV EE Cpos.5 --------
      
  
  compute_est_eq_psi_boot_cpos.5_a <- function(psi, Hmk=hmk_upd_boot10, c = 0.4293302){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c*A, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cpos.5_a <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cpos.5_a)
                psi_hat_pov_boots_cpos.5_a[[b]] <- ss_upd_boot_cpos.5_a$x
                

  # POV EE Cpos1 --------
      
  
  compute_est_eq_psi_boot_cpos1_a <- function(psi, Hmk=hmk_upd_boot10, c = 0.8586603){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c*A, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cpos1_a <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cpos1_a)
                psi_hat_pov_boots_cpos1_a[[b]] <- ss_upd_boot_cpos1_a$x


    }
  }

  #*********************************#
  #Year 0
  #*********************************#

  # [row = iteration, col = lag stmw] 
  year0_pov_neg1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cneg1_a, 
                      function(iter) iter %*% mat)
        
        year0_pov_neg1_a <- cbind(year0_pov_neg1_a, res)
  
        }
  
  year0_pov_neg.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cneg.5_a, 
                      function(iter) iter %*% mat)
        
        year0_pov_neg.5_a <- cbind(year0_pov_neg.5_a, res)
  
        }
  
  year0_pov_0_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_c0_a, 
                      function(iter) iter %*% mat)
        
        year0_pov_0_a <- cbind(year0_pov_0_a, res)
  
        }
  
  year0_pov_pos.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cpos.5_a, 
                      function(iter) iter %*% mat)
        
        year0_pov_pos.5_a <- cbind(year0_pov_pos.5_a, res)
  
        }
  
  year0_pov_pos1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cpos1_a, 
                      function(iter) iter %*% mat)
        
        year0_pov_pos1_a <- cbind(year0_pov_pos1_a, res)
  
        }
  
  min_maxvals0_pov_a <- NULL
  for(i in 1:dim(year0_pov_neg1)[2]){

    d <- data.frame(
      cneg1 = year0_pov_neg1_a[ , i],
      cneg0.5 = year0_pov_neg.5_a[ , i],
      c0 = year0_pov_0_a[ , i],
      cpos.5 = year0_pov_pos.5_a[ , i],
      cpos1 = year0_pov_pos1_a[ , i]
      )
    
    vals <- d %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val <- quantile(vals$min, probs = 0.025)
    max_val <- quantile(vals$max, probs = 0.975)
    
    res <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val,
                      P75 = max_val)
    
    min_maxvals0_pov_a <- rbind(min_maxvals0_pov_a,res)
  }
  
  min_maxvals0_pov_a <- min_maxvals0_pov_a %>% mutate(year = 0) %>% 
                  select(year, everything())
  
  #*********************************#
  #Year 1
  #*********************************#

  # [row = iteration, col = lag stmw] 
  year1_pov_neg1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cneg1_a, 
                      function(iter) iter %*% mat)
        
        year1_pov_neg1_a <- cbind(year1_pov_neg1_a, res)
  
        }
  
  year1_pov_neg.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cneg.5_a, 
                      function(iter) iter %*% mat)
        
        year1_pov_neg.5_a <- cbind(year1_pov_neg.5_a, res)
  
        }
  
  year1_pov_0_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_c0_a, 
                      function(iter) iter %*% mat)
        
        year1_pov_0_a <- cbind(year1_pov_0_a, res)
  
        }
  
  year1_pov_pos.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cpos.5_a, 
                      function(iter) iter %*% mat)
        
        year1_pov_pos.5_a <- cbind(year1_pov_pos.5_a, res)
  
        }
  
  year1_pov_pos1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cpos1_a, 
                      function(iter) iter %*% mat)
        
        year1_pov_pos1_a <- cbind(year1_pov_pos1_a, res)
  
        }
  
  min_maxvals1_pov_a <- NULL
  for(i in 1:dim(year1_pov_neg1)[2]){

    d <- data.frame(
      cneg1 = year1_neg1_a[ , i],
      cneg0.5 = year1_neg.5_a[ , i],
      c0 = year1_0_a[ , i],
      cpos.5 = year1_pos.5_a[ , i],
      cpos1 = year1_pos1_a[ , i]
      )
    
    vals <- d %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val <- quantile(vals$min, probs = 0.025)
    max_val <- quantile(vals$max, probs = 0.975)
    
    res <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val,
                      P75 = max_val)
    
    min_maxvals1_pov_a <- rbind(min_maxvals1_pov_a,res)
  }
  
  min_maxvals1_pov_a <- min_maxvals1_pov_a %>% mutate(year = 1) %>% 
                  select(year, everything())
  
  #*********************************#
  #Year 2
  #*********************************#


  # [row = iteration, col = lag stmw] 
  year2_pov_neg1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cneg1_a, 
                      function(iter) iter %*% mat)
        
        year2_pov_neg1_a <- cbind(year2_pov_neg1_a, res)
  
        }
  
  year2_pov_neg.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cneg.5_a, 
                      function(iter) iter %*% mat)
        
        year2_pov_neg.5_a <- cbind(year2_pov_neg.5_a, res)
  
        }
  
  year2_pov_0_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_c0_a, 
                      function(iter) iter %*% mat)
        
        year2_pov_0_a <- cbind(year2_pov_0_a, res)
  
        }
  
  year2_pov_pos.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cpos.5_a, 
                      function(iter) iter %*% mat)
        
        year2_pov_pos.5_a <- cbind(year2_pov_pos.5_a, res)
  
        }
  
  year2_pov_pos1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cpos1_a, 
                      function(iter) iter %*% mat)
        
        year2_pov_pos1_a <- cbind(year2_pov_pos1_a, res)
  
        }
  
  min_maxvals2_pov_a <- NULL
  for(i in 1:dim(year2_neg1)[2]){

    d <- data.frame(
      cneg1 = year2_neg1_a[ , i],
      cneg0.5 = year2_neg.5_a[ , i],
      c0 = year2_0_a[ , i],
      cpos.5 = year2_pos.5_a[ , i],
      cpos1 = year2_pos1_a[ , i]
      )
    
    vals <- d %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val <- quantile(vals$min, probs = 0.025)
    max_val <- quantile(vals$max, probs = 0.975)
    
    res <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val,
                      P75 = max_val)
    
    min_maxvals2_pov_a <- rbind(min_maxvals2_pov_a,res)
  }
  
  min_maxvals2_pov_a <- min_maxvals2_pov_a %>% mutate(year = 2) %>% 
                  select(year, everything())
  
  #*********************************#
  #Year 3
  #*********************************#

  # [row = iteration, col = lag stmw] 
  year3_pov_neg1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cneg1_a, 
                      function(iter) iter %*% mat)
        
        year3_pov_neg1_a <- cbind(year3_pov_neg1_a, res)
  
        }
  
  year3_pov_neg.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cneg.5_a, 
                      function(iter) iter %*% mat)
        
        year3_pov_neg.5_a <- cbind(year3_pov_neg.5_a, res)
  
        }
  
  year3_pov_0_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_c0_a, 
                      function(iter) iter %*% mat)
        
        year3_pov_0_a <- cbind(year3_pov_0_a, res)
  
        }
  
  year3_pov_pos.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cpos.5_a, 
                      function(iter) iter %*% mat)
        
        year3_pov_pos.5_a <- cbind(year3_pov_pos.5_a, res)
  
        }
  
  year3_pov_pos1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_pov_boots_cpos1_a, 
                      function(iter) iter %*% mat)
        
        year3_pov_pos1_a <- cbind(year3_pov_pos1_a, res)
  
        }
  
  min_maxvals3_pov_a <- NULL
  for(i in 1:dim(year3_neg1)[2]){

    d <- data.frame(
      cneg1 = year3_neg1_a[ , i],
      cneg0.5 = year3_neg.5_a[ , i],
      c0 = year3_0_a[ , i],
      cpos.5 = year3_pos.5_a[ , i],
      cpos1 = year3_pos1_a[ , i]
      )
    
    vals <- d %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val <- quantile(vals$min, probs = 0.025)
    max_val <- quantile(vals$max, probs = 0.975)
    
    res <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val,
                      P75 = max_val)
    
    min_maxvals3_pov_a <- rbind(min_maxvals3_pov_a,res)
  }
  
  min_maxvals3_pov_a <- min_maxvals3_pov_a %>% mutate(year = 3) %>% 
                  select(year, everything())
  
est0_pov <- strata_lte_pov %>% filter(year==0) %>% select(est)
est1_pov <- strata_lte_pov %>% filter(year==1) %>% select(est)
est2_pov <- strata_lte_pov %>% filter(year==2) %>% select(est)
est3_pov <- strata_lte_pov %>% filter(year==3) %>% select(est)

min_maxvals0_pov_a <- min_maxvals0_pov_a %>% mutate(est = est0_pov) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

min_maxvals1_pov_a <- min_maxvals1_pov_a %>% mutate(est = est1_pov) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

min_maxvals2_pov_a <- min_maxvals2_pov_a %>% mutate(est = est2_pov) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

min_maxvals3_pov_a <- min_maxvals3_pov_a %>% mutate(est = est3_pov) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

pov_res_final_a <- data.frame(
  lag_A = seq(7.25, 12.5,0.25),
  year_0 = min_maxvals0_pov_a$res,
  year_1 = min_maxvals1_pov_a$res,
  year_2 = min_maxvals2_pov_a$res,
  year_3 = min_maxvals3_pov_a$res
)
  
    psi_hat_pov_boots_cneg1_a_df <- data.frame(psi_hat_pov_boots_cneg1_a)
    psi_hat_pov_boots_cneg.5_a_df <- data.frame(psi_hat_pov_boots_cneg.5_a)
    psi_hat_pov_boots_c0_a_df <- data.frame(psi_hat_pov_boots_c0_a)
    psi_hat_pov_boots_cpos.5_a_df <- data.frame(psi_hat_pov_boots_cpos.5_a)
    psi_hat_pov_boots_cpos1_a_df <- data.frame(psi_hat_pov_boots_cpos1_a)

      #parameter estimates
      #******************************************
      {

        #Cneg1
        paste0(
        round(psi_hat_pov[1], 3), " (", 
        round((psi_hat_pov[1] - 1.96*sd(psi_hat_pov_boots_cneg1_a_df[1,])), 4), ", ",
        round((psi_hat_pov[1] + 1.96*sd(psi_hat_pov_boots_cneg1_a_df[1,])), 4), ")"
        )

        
        #Cneg.5
        paste0(
        round(psi_hat_pov[1], 3), " (", 
        round((psi_hat_pov[1] - 1.96*sd(psi_hat_pov_boots_cneg.5_a_df[1,])), 4), ", ",
        round((psi_hat_pov[1] + 1.96*sd(psi_hat_pov_boots_cneg.5_a_df[1,])), 4), ")"
        )

        #C0
        paste0(
        round(psi_hat_pov[1], 3), " (", 
        round((psi_hat_pov[1] - 1.96*sd(psi_hat_pov_boots_c0_a_df[1,])), 4), ", ",
        round((psi_hat_pov[1] + 1.96*sd(psi_hat_pov_boots_c0_a_df[1,])), 4), ")"
        )
        
        #Cpos.5
        paste0(
        round(psi_hat_pov[1], 3), " (", 
        round((psi_hat_pov[1] - 1.96*sd(psi_hat_pov_boots_cpos.5_a_df[1,])), 4), ", ",
        round((psi_hat_pov[1] + 1.96*sd(psi_hat_pov_boots_cpos.5_a_df[1,])), 4), ")"
        )

        #Cpos1
        paste0(
        round(psi_hat_pov[1], 3), " (", 
        round((psi_hat_pov[1] - 1.96*sd(psi_hat_pov_boots_cpos1_a_df[1,])), 4), ", ",
        round((psi_hat_pov[1] + 1.96*sd(psi_hat_pov_boots_cpos1_a_df[1,])), 4), ")"
        )


        #parameter 2
        #Cneg1
        paste0(
        round(psi_hat_pov[2], 3), " (", 
        round((psi_hat_pov[2] - 1.96*sd(psi_hat_pov_boots_cneg1_a_df[2,])), 4), ", ",
        round((psi_hat_pov[2] + 1.96*sd(psi_hat_pov_boots_cneg1_a_df[2,])), 4), ")"
        )

        #Cneg.5
        paste0(
        round(psi_hat_pov[2], 3), " (", 
        round((psi_hat_pov[2] - 1.96*sd(psi_hat_pov_boots_cneg.5_a_df[2,])), 4), ", ",
        round((psi_hat_pov[2] + 1.96*sd(psi_hat_pov_boots_cneg.5_a_df[2,])), 4), ")"
        )

        #C0
        paste0(
        round(psi_hat_pov[2], 3), " (", 
        round((psi_hat_pov[2] - 1.96*sd(psi_hat_pov_boots_c0_a_df[2,])), 4), ", ",
        round((psi_hat_pov[2] + 1.96*sd(psi_hat_pov_boots_c0_a_df[2,])), 4), ")"
        )
       
        #Cpos.5
        paste0(
        round(psi_hat_pov[2], 3), " (", 
        round((psi_hat_pov[2] - 1.96*sd(psi_hat_pov_boots_cpos.5_a_df[2,])), 4), ", ",
        round((psi_hat_pov[2] + 1.96*sd(psi_hat_pov_boots_cpos.5_a_df[2,])), 4), ")"
        )

        #Cpos1
        paste0(
        round(psi_hat_pov[2], 3), " (", 
        round((psi_hat_pov[2] - 1.96*sd(psi_hat_pov_boots_cpos1_a_df[2,])), 4), ", ",
        round((psi_hat_pov[2] + 1.96*sd(psi_hat_pov_boots_cpos1_a_df[2,])), 4), ")"
        )

        #parameter 3
        #Cneg1
        paste0(
        round(psi_hat_pov[3], 3), " (", 
        round((psi_hat_pov[3] - 1.96*sd(psi_hat_pov_boots_cneg1_a_df[3,])), 4), ", ",
        round((psi_hat_pov[3] + 1.96*sd(psi_hat_pov_boots_cneg1_a_df[3,])), 4), ")"
        )

        #Cneg.5
        paste0(
        round(psi_hat_pov[3], 3), " (", 
        round((psi_hat_pov[3] - 1.96*sd(psi_hat_pov_boots_cneg.5_a_df[3,])), 4), ", ",
        round((psi_hat_pov[3] + 1.96*sd(psi_hat_pov_boots_cneg.5_a_df[3,])), 4), ")"
        )

        #C0
        paste0(
        round(psi_hat_pov[3], 3), " (", 
        round((psi_hat_pov[3] - 1.96*sd(psi_hat_pov_boots_c0_a_df[3,])), 4), ", ",
        round((psi_hat_pov[3] + 1.96*sd(psi_hat_pov_boots_c0_a_df[3,])), 4), ")"
        )
        
        #Cpos.5
        paste0(
        round(psi_hat_pov[3], 3), " (", 
        round((psi_hat_pov[3] - 1.96*sd(psi_hat_pov_boots_cpos.5_a_df[3,])), 4), ", ",
        round((psi_hat_pov[3] + 1.96*sd(psi_hat_pov_boots_cpos.5_a_df[3,])), 4), ")"
        )

        #Cpos1
        paste0(
        round(psi_hat_pov[3], 3), " (", 
        round((psi_hat_pov[3] - 1.96*sd(psi_hat_pov_boots_cpos1_a_df[3,])), 4), ", ",
        round((psi_hat_pov[3] + 1.96*sd(psi_hat_pov_boots_cpos1_a_df[3,])), 4), ")"
        )

      }




}
# UNEMPLOYMENT -----------------------------------------------------------------

{
  
# Unemployment Rate--------------------------------------------------------

sub_unemp <- ses %>% select(stcofips_num, stname, stabb, coname,
                  year, fed_mw_fred, st_mw_fred, st_mw_bls, st_mw_whichsuper, 
                  st_mw_super,  co_unemploymentrate, co_unemployed, co_tot_pop)

num_counties_unemp <- sub_unemp %>% group_by(stname, year) %>% 
  summarise(counties = length(unique(stcofips_num)), 
            unemp_n = sum(co_unemployed, na.rm = T),
            sum_unemp = sum(co_unemploymentrate, na.rm = T),
            sum_unemp_n = sum(unemp_n, na.rm = T), 
            sum_tot_pop_n = sum(co_tot_pop, na.rm = T)) %>% 
  mutate(unemp = (unemp_n/sum_tot_pop_n)*100)


ses_sub_unemp <- merge(sub_unemp, 
                        num_counties_unemp, by = c("stname", "year"), all.x = T)

# Unemployment: DATA PREP STATE ------------------------------------------------------------

ses_sub_unemp <- ses_sub_unemp %>%
  mutate(st_mw = ifelse(is.na(st_mw_super), st_mw_bls, st_mw_super))
ses_sub_unemp <- ses_sub_unemp %>% select(stabb, year, st_mw, unemp) %>% distinct() %>% 
  filter(year > 2009 & year < 2019) %>% filter(!is.na(unemp)) #Alaska duplicated some have unemp number some don't

#******************#
#LAG EXPOSURE AND OUTCOME
#******************#
ses_sub_unemp_list <- split(ses_sub_unemp, ses_sub_unemp$stabb) 
ses_sub_unemp_list2 <- lapply(ses_sub_unemp_list, function(x){
  x <- x %>% arrange(year) %>%
    mutate(Lag_st_mw = lag(st_mw),
           Lag_unemp = lag(unemp))
  return(x)
})
ses_sub_unemp_finaldf <- bind_rows(ses_sub_unemp_list2)


#******************#
#Year centered at 2010 = baseline year
#******************#
ses_sub_unemp_finaldf$year_cen <- ses_sub_unemp_finaldf$year - 2010
unique(ses_sub_unemp_finaldf$year_cen)

#******************#
#Data Wide
#******************#

ntimes <- length(unique(ses_sub_unemp_finaldf$year_cen))

#change in exposure
ses_sub_unemp_finaldf <- ses_sub_unemp_finaldf %>%
  mutate(st_mw_change = st_mw - Lag_st_mw)

#Baseline exposure
#******************#

  baseline_st_mw <- ses_sub_unemp_finaldf %>% filter(year_cen == 0) %>%
                        select(stabb, st_mw) %>%
                        rename(Baseline_st_mw = st_mw) %>% distinct()

  ses_sub_unemp_finaldf2 <- merge(ses_sub_unemp_finaldf,
                            baseline_st_mw, by = c("stabb"), all.x = T)

#Baseline outcome
#******************#

  baseline_unemp <- ses_sub_unemp_finaldf2 %>% filter(year_cen == 0) %>%
                      select(stabb, unemp) %>%
                      rename(Baseline_unemp = unemp)
  ses_sub_unemp_finaldf3 <- merge(ses_sub_unemp_finaldf2, baseline_unemp,
                    by = c("stabb"), all.x = T)

#A wide -> change in exposure
#******************#

A_wide <- ses_sub_unemp_finaldf3 %>% select(year_cen, stabb, st_mw_change) %>%
                      pivot_wider(.,
                                  names_from="year_cen", values_from = "st_mw_change")

colnames(A_wide) <- c("stabb", paste0("A_", 0:(ntimes-1)))

#L1 wide -> baseline exposure
#******************#

L_wide1 <- ses_sub_unemp_finaldf3 %>% select(year_cen, stabb, Baseline_st_mw) %>%
                      pivot_wider(.,
                                  names_from="year_cen", values_from = "Baseline_st_mw")

colnames(L_wide1) <- c("stabb", paste0("LB_st_mw_", 0:(ntimes-1)))

#L2 wide -> baseline outcome 1
#******************#

L_wide2 <- ses_sub_unemp_finaldf3 %>% select(year_cen, stabb, Baseline_unemp) %>%
                      pivot_wider(.,
                                  names_from="year_cen", values_from = "Baseline_unemp")

colnames(L_wide2) <- c("stabb", paste0("LB_unemp_", 0:(ntimes-1)))


#Y1 wide -> FI_Rate
#******************#

Y1_wide <- ses_sub_unemp_finaldf3 %>% select(year_cen, stabb, unemp) %>%
                      pivot_wider(., names_from="year_cen",
                                  values_from = "unemp")

colnames(Y1_wide) <- c("stabb", paste0("Y_unemp_", 0:(ntimes-1)))

#lag st min wage
#******************#

lagA_wide <- ses_sub_unemp_finaldf3 %>% select(year_cen, stabb, Lag_st_mw) %>%
                      pivot_wider(., names_from="year_cen",
                                  values_from = "Lag_st_mw")

colnames(lagA_wide) <- c("stabb", paste0("lag_stmw_", 0:(ntimes-1)))


#merge A, L, Y wide with ses_mmg_finaldf3
wides_unemp <- merge(A_wide, L_wide1, by = "stabb", all.x = T)
wides_unemp <- merge(wides_unemp, L_wide2, by = "stabb", all.x = T)
wides_unemp <- merge(wides_unemp, Y1_wide, by = "stabb", all.x = T)
wides_unemp <-  merge(wides_unemp, lagA_wide, by = "stabb", all.x = T)
ses_sub_unemp_finaldf4 <- merge(ses_sub_unemp_finaldf3, wides_unemp, by = "stabb", all.x = T)


ses_sub_unemp_finaldf4$A <- ses_sub_unemp_finaldf4$st_mw_change
ses_sub_unemp_finaldf4$L_stmw <- ses_sub_unemp_finaldf4$Baseline_st_mw
ses_sub_unemp_finaldf4$lag_stmw <- ses_sub_unemp_finaldf4$Lag_st_mw
ses_sub_unemp_finaldf4$L_Y <- ses_sub_unemp_finaldf4$Baseline_unemp
ses_sub_unemp_finaldf4$Y <- ses_sub_unemp_finaldf4$unemp

# Unemployment: HMK -------------------------------------------------------------

    ids_unemp <- unique(ses_sub_unemp_finaldf4$stabb)
    
    #******************#
    #M AND K
    #M is 1:9 -> 2011:2018
    #******************#
    
    mk_mat_unemp <- expand_grid(m = 1:(ntimes-1), k = 0:(ntimes-1))
    
    #select k's that are >= m-1
    mk_mat_unemp <- mk_mat_unemp %>% filter(k >= (m-1)) %>% arrange(m)
    
    #
    #N = ids = 50 states
    #
    
    hmk_unemp <- cbind(id = rep(ids_unemp, each = nrow(mk_mat_unemp)), 
                        m = rep(mk_mat_unemp$m,length(ids_unemp)), 
                        k = rep(mk_mat_unemp$k,length(ids_unemp)))
            
    hmk_unemp <- as.data.frame(hmk_unemp)
    hmk_unemp$m <- as.numeric(hmk_unemp$m)
    hmk_unemp$k <- as.numeric(hmk_unemp$k)
    
    
    #******************#
    #Merge hmk with wides data on state
    #******************#
    
    hmk2_unemp <- merge(hmk_unemp %>% rename(stabb = id), wides_unemp, by = "stabb", all.x = T)
    
    #******************#
    #Add Y value corresponding to each k
    #******************#
    
    ky <- ses_sub_unemp_finaldf4 %>% select(stabb, year_cen, unemp) %>% 
      rename(k = year_cen, Y = unemp)
    
    hmk3_unemp <- merge(hmk2_unemp, ky, by = c("stabb", "k"), all.x = T)
    
    #******************#
    #Add A value corresponding to each m
    #******************#
    
    ma <- ses_sub_unemp_finaldf4 %>% select(stabb, year_cen, st_mw_change) %>% 
      rename(m = year_cen, A = st_mw_change)
    hmk3_unemp <- merge(hmk3_unemp, ma, by = c("stabb", "m"), all.x = T)
    
    #******************#
    #Add L_stmw = Baseline value corresponding to each m
    #******************#
    
    ml <- ses_sub_unemp_finaldf4 %>% select(stabb, year_cen, Baseline_st_mw) %>% 
      rename(m = year_cen, L_stmw = Baseline_st_mw)
    hmk3_unemp <- merge(hmk3_unemp, ml, by = c("stabb", "m"), all.x = T)
    
    #******************#
    #Add L_Y = Baseline Y corresponding to each m
    #******************#
    
    ml2 <- ses_sub_unemp_finaldf4 %>% select(stabb, year_cen, Baseline_unemp) %>% 
      rename(m = year_cen, L_Y = Baseline_unemp)
    hmk3_unemp <- merge(hmk3_unemp, ml2, by = c("stabb", "m"), all.x = T)

    #******************#
    #Add Lag_stmw value value corresponding to each m
    #******************#
    mlag <- ses_sub_unemp_finaldf4 %>% select(stabb, year_cen, Lag_st_mw) %>% 
      rename(m = year_cen, lag_stmw = Lag_st_mw)
    hmk3_unemp <- merge(hmk3_unemp, mlag, by = c("stabb", "m"), all.x = T)

    hmk3_unemp <- hmk3_unemp %>% select(stabb, m, k, A, Y, L_stmw, L_Y, lag_stmw, everything()) %>% 
    arrange(stabb, m, k)


# Unemployment: EXPOSURE MODEL: L_A* lag_A + Year_cen + L_Y  ----------------------

      A_mod_unemp <- lm(A ~ L_stmw*lag_stmw + year_cen,
                  data = ses_sub_unemp_finaldf4 %>% filter(year_cen > 0))
      
      ses_sub_unemp_finaldf4$A_hat <- NA
      ses_sub_unemp_finaldf4$A_hat[ses_sub_unemp_finaldf4$year_cen > 0] <- predict(A_mod_unemp, 
                                                                           ses_sub_unemp_finaldf4 %>% filter(year_cen > 0))
      
# Unemployment: Blip = A + A*lag_stmw +  A*(k-m) -------------------------------------------
      
      #******************#
      # blip = A + A*lag_stmw +  A*(k-m)
      #******************#
    
          preds_unemp <- ses_sub_unemp_finaldf4 %>% select(year_cen, stabb, A_hat) %>% 
                    rename(m = year_cen)
          hmk4_unemp <- merge(hmk3_unemp, preds_unemp, by = c("stabb", "m"), all.x = T)
          
          
          hmk5_unemp <- hmk4_unemp %>% select(stabb, m, k, everything()) %>% 
            arrange(stabb, m, k) %>% filter(!is.na(Y) & !is.na(L_stmw) &
                                                        !is.na(lag_stmw) &
                                                        !is.na(L_Y) )
          
          hmk5_unemp$sq_lag_stmw <- (hmk5_unemp$lag_stmw)^2
          #******************#
          #add "filler variables" to the estimating equation
          ##******************#
          
          hmk5_unemp$S1 <- hmk5_unemp$A
          hmk5_unemp$S2 <- hmk5_unemp$A*hmk5_unemp$lag_stmw
          hmk5_unemp$S3 <- hmk5_unemp$A*(hmk5_unemp$k - hmk5_unemp$m)

          table(hmk5_unemp$Y, useNA = 'always')
    
          years <- min(hmk5_unemp$m):max(hmk5_unemp$m)


# Unemployment: EE --------
    

              compute_est_eq_psi_unemp <- function(psi,Hmk=hmk5_unemp){
                #develop a matrix to hold each psi parameter for each row 
                #(psi_mat has column dimensions the same as number of psi parameters in blip model
                psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                
                #develop a matrix to hold each gamma value per year (6 years)
                gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                
                #change column names
                colnames(gammas) <- paste0('gamma_', years, '_k')
                
                #for each year where k>= year of interest or m is less than or equal to
                # year of interest,
                #gamma_year = psi*(sum of parameters of blip model)
                #for gamma_year of interest (year of outcome), 
                #if k is >= year of interest or m is less than or equal to
                # year of interest, then gamma_year of interest = 
                # psi*(sum of parameters of blip model for that year of interest)
                for(j in 1:length(years)){
                  gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                    (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                      rowSums(cbind(
                              Hmk[ , paste0("A_", years[j])],
                              Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                              Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                }
                
                #add across years
                gamma <- rowSums(gammas)
                
                #calculate untreated counterfactual outcome H
                Hmk$H <- Hmk$Y - gamma
                
                Hmk <- Hmk %>%
                  group_by(stabb,m) %>%
                  dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) 
                
                Hmk$H_diffs <- Hmk$H - Hmk$H_lag
                
                est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                H_mod <- lm(H_diffs ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                              L_stmw*sq_lag_stmw, data = est_mat)
                
                est_mat$V <- predict(H_mod, newdata = est_mat)
                
                temp <- (est_mat$H_diffs - est_mat$V)*(est_mat[, c('S1','S2','S3')]-cbind(
                  est_mat$A_hat,
                  est_mat$A_hat*(est_mat$lag_stmw),
                  est_mat$A_hat*(est_mat$k-est_mat$m)))
                
                colSums(temp)
              }
              
              #******************#
              #Solver
              ##******************#
              
              ss_unemp <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_unemp)
              psi_hat_unemp <- ss_unemp$x
              psi_hat_unemp
              
# [A] -0.50875469
# [A*lag_A]  0.06217384
# [A*(k-m)] -0.00997884



          
# Unemployment: Bootstrapped SEs --------------------------------------------

nboot <- 500
psi_hat_unemp_boots <- vector(mode ='list', length = nboot)
ses_sub_unemp_finaldf4 <- ses_sub_unemp_finaldf4 %>% arrange(stabb, year)

#*********************************#
#rep for 2010 - 2018
#*********************************#
sts <- unique(ses_sub_unemp_finaldf4$stabb)

data_inds <- lapply(1:length(sts), function(i)((i-1)*9+1):(i*9))

for(b in 1:nboot){
  set.seed(b)
  
  samp_sts <- sample(1:length(sts),length(sts), replace=T)
  mod_inds <- unlist(data_inds[samp_sts])
  
  #Get states from sampling
  #*********************************#
  data_boot <- ses_sub_unemp_finaldf4[mod_inds, ]
  
  #Create new ID (don't use stabb
  #*********************************#
  data_boot$id <- rep(1:length(samp_sts), each=9)
  data_boot <- data_boot %>% select(id, everything())
                       
# HMK ---------------------------------------------------------------------
    ids_upd_boot <- unique(data_boot$id)
    ntimes <- 9
    wides_boot <- wides_unemp %>% filter(stabb %in% unique(data_boot$stabb))
    
    #******************#
    #M AND K
    #M is 1:9 -> 2011:2018
    #******************#
    
    mk_mat_upd_boot <- expand_grid(m = 1:(ntimes-1), k = 0:(ntimes-1))
    
    #select k's that are >= m-1
    #N = ids = 50 states
    #******************#

    mk_mat_upd_boot <- mk_mat_upd_boot %>% filter(k >= (m-1)) %>% arrange(m)

    hmk_upd_boot <- cbind(id = rep(ids_upd_boot, each = nrow(mk_mat_upd_boot)), 
                        m = rep(mk_mat_upd_boot$m, length(ids_upd_boot)), 
                        k = rep(mk_mat_upd_boot$k, length(ids_upd_boot)))
            
    hmk_upd_boot <- as.data.frame(hmk_upd_boot)
    hmk_upd_boot$m <- as.numeric(hmk_upd_boot$m)
    hmk_upd_boot$k <- as.numeric(hmk_upd_boot$k)
    
    
    #******************#
    #Merge hmk with wides data on state
    #******************#
    hmk_upd_boot2 <- merge(hmk_upd_boot, data_boot %>% select(id, stabb), 
                           by = "id", all.x = T) %>% distinct()
    hmk_upd_boot3 <- merge(hmk_upd_boot2, wides_boot, by = "stabb", all.x = T)
    
    hmk_upd_boot3 <- hmk_upd_boot3 %>% select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
    
    #******************#
    #Add Y value corresponding to each k
    #******************#
    
    ky <- data_boot %>% select(id, year_cen, unemp) %>% 
      rename(k = year_cen, Y = unemp)
    
    hmk_upd_boot4 <- merge(hmk_upd_boot3, ky, by = c("id", "k"), all.x = T) %>% 
      select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
    
    #******************#
    #Add A value corresponding to each m
    #******************#
    
    ma <- data_boot %>% select(id, year_cen, st_mw_change) %>% 
      rename(m = year_cen, A = st_mw_change)
    
    hmk_upd_boot5 <- merge(hmk_upd_boot4, ma, by = c("id", "m"), all.x = T) %>% 
      select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
    
    #******************#
    #Add L_stmw = Baseline value corresponding to each m
    #******************#
    
    ml <- data_boot %>% select(id, year_cen, Baseline_st_mw) %>% 
      rename(m = year_cen, L_stmw = Baseline_st_mw)
    
    hmk_upd_boot6 <- merge(hmk_upd_boot5, ml, by = c("id", "m"), all.x = T) %>% 
      select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
    
    #******************#
    #Add L_Y = Baseline unemp Rate corresponding to each m
    #******************#
    
    ml2 <- data_boot %>% select(id, year_cen, Baseline_unemp) %>% 
      rename(m = year_cen, L_Y = Baseline_unemp)
    
    hmk_upd_boot7 <- merge(hmk_upd_boot6, ml2, by = c("id", "m"), all.x = T) %>% 
      select(id, m, k, stabb, everything()) %>% arrange(id, m, k)

    #******************#
    #Add Lag_stmw value corresponding to each m
    #******************#
    
    mlag <- data_boot %>% select(id, year_cen, Lag_st_mw) %>% 
      rename(m = year_cen, lag_stmw = Lag_st_mw)
    
    hmk_upd_boot8 <- merge(hmk_upd_boot7, mlag, by = c("id", "m"), all.x = T) %>% 
      select(id, m, k, stabb, everything()) %>% arrange(id, m, k)

    hmk_upd_boot8 <- hmk_upd_boot8 %>% 
      select(id, m, k, stabb, A, Y, L_stmw, L_Y, lag_stmw, everything()) %>%
      arrange(id, m, k)


# Unemployment EXPOSURE MODEL: L_stmw* lag_stmw + Year_cen + L_Y ----------------------


      A_mod_upd_boot <- lm(A ~ L_stmw*lag_stmw + year_cen ,
                  data = data_boot %>% filter(year_cen > 0))
      
      data_boot$A_hat <- NA
      data_boot$A_hat[data_boot$year_cen > 0] <- 
        predict(A_mod_upd_boot, data_boot %>% filter(year_cen > 0))
      



# Unemployment Blip = A + A*lag_stmw +  A*(k-m) -------------------------------------------
      
      #******************#
      # blip = A + A*lag_stmw +  A*(k-m)
      #******************#
    
          preds_upd_boot <- data_boot %>% select(id, year_cen, A_hat) %>% 
                    rename(m = year_cen)
      
          hmk_upd_boot9 <- merge(hmk_upd_boot8, 
                                 preds_upd_boot, by = c("id", "m"), all.x = T)
          
          
          hmk_upd_boot10 <- hmk_upd_boot9 %>% select(id, m, k, everything()) %>% 
            arrange(id, m, k) %>% filter(!is.na(Y) & !is.na(L_stmw) &
                                                        !is.na(lag_stmw) &
                                                        !is.na(L_Y) )
          
          hmk_upd_boot10$sq_lag_stmw <- (hmk_upd_boot10$lag_stmw)^2
          
          #******************#
          #add "filler variables" to the estimating equation
          ##******************#
          
          hmk_upd_boot10$S1 <- hmk_upd_boot10$A
          hmk_upd_boot10$S2 <- hmk_upd_boot10$A*hmk_upd_boot10$lag_stmw
          hmk_upd_boot10$S3 <- hmk_upd_boot10$A*(hmk_upd_boot10$k - hmk_upd_boot10$m)

          years <- min(hmk_upd_boot10$m):max(hmk_upd_boot10$m)


# Unemployment EE --------
    

              compute_est_eq_psi_unemp_boot <- function(psi, Hmk=hmk_upd_boot10){
                #develop a matrix to hold each psi parameter for each row 
                #(psi_mat has column dimensions the same as number of psi parameters in blip model
                psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                
                #develop a matrix to hold each gamma value per year (6 years)
                gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                
                #change column names
                colnames(gammas) <- paste0('gamma_', years, '_k')
                
                #for each year where k>= year of interest or m is less than or equal to
                # year of interest,
                #gamma_year = psi*(sum of parameters of blip model)
                #for gamma_year of interest (year of outcome), 
                #if k is >= year of interest or m is less than or equal to
                # year of interest, then gamma_year of interest = 
                # psi*(sum of parameters of blip model for that year of interest)
                for(j in 1:length(years)){
                  gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                    (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                      rowSums(cbind(
                              Hmk[ , paste0("A_", years[j])],
                              Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                              Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                }
                
                #add across years
                gamma <- rowSums(gammas)
                
                #calculate untreated counterfactual outcome H
                Hmk$H <- Hmk$Y - gamma
                
                Hmk <- Hmk %>%
                  group_by(stabb,m) %>%
                  dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) 
                
                Hmk$H_diffs <- Hmk$H - Hmk$H_lag
                
                est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                H_mod <- lm(H_diffs ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                              L_stmw*sq_lag_stmw, data = est_mat)
                
                est_mat$V <- predict(H_mod, newdata = est_mat)
                
                temp <- (est_mat$H_diffs - est_mat$V)*(est_mat[, c('S1','S2','S3')]-cbind(
                  est_mat$A_hat,
                  est_mat$A_hat*(est_mat$lag_stmw),
                  est_mat$A_hat*(est_mat$k-est_mat$m)))
                
                colSums(temp)
              }
              
              #******************#
              #Solver
              ##******************#
              
              ss_upd_boot <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_unemp_boot)
              psi_hat_unemp_boots[[b]] <- ss_upd_boot$x


  }


              

# RESULTS 4.6.25 --------------------------------------------------------

    psi_hat_unemp_bootsdf <- data.frame(psi_hat_unemp_boots)

      #parameter estimates
      #******************************************
      {

        paste0(
        round(psi_hat_unemp[1], 3), " (", 
        round((psi_hat_unemp[1] - 1.96*sd(psi_hat_unemp_bootsdf[1,])), 4), ", ",
        round((psi_hat_unemp[1] + 1.96*sd(psi_hat_unemp_bootsdf[1,])), 4), ")"
        )

         paste0(
        round(psi_hat_unemp[2], 3), " (", 
        round((psi_hat_unemp[2] - 1.96*sd(psi_hat_unemp_bootsdf[2,])), 4), ", ",
        round((psi_hat_unemp[2] + 1.96*sd(psi_hat_unemp_bootsdf[2,])), 4), ")"
        )
       
        paste0(
        round(psi_hat_unemp[3], 3), " (", 
        round((psi_hat_unemp[3] - 1.96*sd(psi_hat_unemp_bootsdf[3,])), 4), ", ",
        round((psi_hat_unemp[3] + 1.96*sd(psi_hat_unemp_bootsdf[3,])), 4), ")"
        )

      }

      #stratiunemped lag A
      #******************************************
      {


    strata_lte_unemp <- NULL
    
    for(i in seq(7.25, 12.5,0.25)){
      A <- 1
      lag_stmw <- i
      
      res <- NULL
      for(j in 0:3){
      a <- (psi_hat_unemp[1]*A + 
                         psi_hat_unemp[2]*A*lag_stmw + 
                         psi_hat_unemp[3]*A*j)
                      
      b <- t(unlist(psi_hat_unemp_bootsdf[1,]*A) + 
                          unlist(psi_hat_unemp_bootsdf[2,]*A*lag_stmw) +
                          unlist(psi_hat_unemp_bootsdf[3,]*A*j))
      
      lower <- a - 1.96*sd(b)
      upper <- a + 1.96*sd(b)
      all <- data.frame(est = a, 
                        lower_ci = lower, 
                        upper_ci = upper,
                        Aval = A,
                        lag_stmw_val = lag_stmw,
                        year = j)
                        
      res <- rbind(res, all)

      }
      
      strata_lte_unemp <- rbind(strata_lte_unemp, res)
      
    }

        strata_lte_unemp <- strata_lte_unemp %>% 
          mutate(Estimate = paste0(round(est, 3), " (", round(lower_ci,3), ", ", round(upper_ci,3), ")"))
        
   strata_lte_unemp_wider <- strata_lte_unemp %>% 
     select(lag_stmw_val, year, Estimate) %>% 
     pivot_wider(., id_cols = lag_stmw_val, names_from = year, values_from = Estimate)  


}



# Unemployment with Cs BOOTSTRAP --------------------------------------------
  
  #*********************************#
  #BOOTSTRAP 5 C values 
  #*********************************#

  {
  nboot <- 500
  psi_hat_unemp_boots_cneg1 <- vector(mode ='list', length = nboot)
  psi_hat_unemp_boots_cneg.5 <- vector(mode ='list', length = nboot)
  psi_hat_unemp_boots_c0 <- vector(mode ='list', length = nboot)
  psi_hat_unemp_boots_cpos.5 <- vector(mode ='list', length = nboot)
  psi_hat_unemp_boots_cpos1 <- vector(mode ='list', length = nboot)
  
  ses_sub_unemp_finaldf4 <- ses_sub_unemp_finaldf4 %>% arrange(stabb, year)
  
  #*********************************#
  #rep for 2010 - 2018
  #*********************************#
  sts <- unique(ses_sub_unemp_finaldf4$stabb)
  
  data_inds_neg <- lapply(1:length(sts), function(i)((i-1)*9+1):(i*9))
  
  for(b in 1:nboot){
    set.seed(b)
    
    samp_sts <- sample(1:length(sts),length(sts), replace=T)
    mod_inds <- unlist(data_inds_neg[samp_sts])
    
    #Get states from sampling
    #*********************************#
    data_boot <- ses_sub_unemp_finaldf4[mod_inds, ]
    
    #Create new ID (don't use stabb
    #*********************************#
    data_boot$id <- rep(1:length(samp_sts), each=9)
    data_boot <- data_boot %>% select(id, everything())
                         
  # HMK ---------------------------------------------------------------------
      ids_upd_boot <- unique(data_boot$id)
      ntimes <- 9
      wides_boot <- wides_unemp %>% filter(stabb %in% unique(data_boot$stabb))
      
      #******************#
      #M AND K
      #M is 1:9 -> 2011:2018
      #******************#
      
      mk_mat_upd_boot <- expand_grid(m = 1:(ntimes-1), k = 0:(ntimes-1))
      
      #select k's that are >= m-1
      #N = ids = 50 states
      #******************#
  
      mk_mat_upd_boot <- mk_mat_upd_boot %>% filter(k >= (m-1)) %>% arrange(m)
  
      hmk_upd_boot <- cbind(id = rep(ids_upd_boot, each = nrow(mk_mat_upd_boot)), 
                          m = rep(mk_mat_upd_boot$m, length(ids_upd_boot)), 
                          k = rep(mk_mat_upd_boot$k, length(ids_upd_boot)))
              
      hmk_upd_boot <- as.data.frame(hmk_upd_boot)
      hmk_upd_boot$m <- as.numeric(hmk_upd_boot$m)
      hmk_upd_boot$k <- as.numeric(hmk_upd_boot$k)
      
      
      #******************#
      #Merge hmk with wides data on state
      #******************#
      hmk_upd_boot2 <- merge(hmk_upd_boot, data_boot %>% select(id, stabb), 
                             by = "id", all.x = T) %>% distinct()
      hmk_upd_boot3 <- merge(hmk_upd_boot2, wides_boot, by = "stabb", all.x = T)
      
      hmk_upd_boot3 <- hmk_upd_boot3 %>% select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add Y value corresponding to each k
      #******************#
      
      ky <- data_boot %>% select(id, year_cen, unemp) %>% 
        rename(k = year_cen, Y = unemp)
      
      hmk_upd_boot4 <- merge(hmk_upd_boot3, ky, by = c("id", "k"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add A value corresponding to each m
      #******************#
      
      ma <- data_boot %>% select(id, year_cen, st_mw_change) %>% 
        rename(m = year_cen, A = st_mw_change)
      
      hmk_upd_boot5 <- merge(hmk_upd_boot4, ma, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add L_stmw = Baseline value corresponding to each m
      #******************#
      
      ml <- data_boot %>% select(id, year_cen, Baseline_st_mw) %>% 
        rename(m = year_cen, L_stmw = Baseline_st_mw)
      
      hmk_upd_boot6 <- merge(hmk_upd_boot5, ml, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add L_Y = Baseline unemp Rate corresponding to each m
      #******************#
      
      ml2 <- data_boot %>% select(id, year_cen, Baseline_unemp) %>% 
        rename(m = year_cen, L_Y = Baseline_unemp)
      
      hmk_upd_boot7 <- merge(hmk_upd_boot6, ml2, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
  
      #******************#
      #Add Lag_stmw value corresponding to each m
      #******************#
      
      mlag <- data_boot %>% select(id, year_cen, Lag_st_mw) %>% 
        rename(m = year_cen, lag_stmw = Lag_st_mw)
      
      hmk_upd_boot8 <- merge(hmk_upd_boot7, mlag, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
  
      hmk_upd_boot8 <- hmk_upd_boot8 %>% 
        select(id, m, k, stabb, A, Y, L_stmw, L_Y, lag_stmw, everything()) %>%
        arrange(id, m, k)
  

  # Unemp EXPOSURE MODEL: L_stmw* lag_stmw + Year_cen + L_Y ----------------------
  

        A_mod_upd_boot <- lm(A ~ L_stmw*lag_stmw + year_cen ,
                    data = data_boot %>% filter(year_cen > 0))
        
        data_boot$A_hat <- NA
        data_boot$A_hat[data_boot$year_cen > 0] <- 
          predict(A_mod_upd_boot, data_boot %>% filter(year_cen > 0))
        
  
  
  
  # Unemployment Blip = A + A*lag_stmw +  A*(k-m) -------------------------------------------
        
        #******************#
        # blip = A + A*lag_stmw +  A*(k-m)
        #******************#
      
            preds_upd_boot <- data_boot %>% select(id, year_cen, A_hat) %>% 
                      rename(m = year_cen)
        
            hmk_upd_boot9 <- merge(hmk_upd_boot8, 
                                   preds_upd_boot, by = c("id", "m"), all.x = T)
            
            
            hmk_upd_boot10 <- hmk_upd_boot9 %>% select(id, m, k, everything()) %>% 
              arrange(id, m, k) %>% filter(!is.na(Y) & !is.na(L_stmw) &
                                                          !is.na(lag_stmw) &
                                                          !is.na(L_Y) )
            
            hmk_upd_boot10$sq_lag_stmw <- (hmk_upd_boot10$lag_stmw)^2
            
            #******************#
            #add "filler variables" to the estimating equation
            ##******************#
            
            hmk_upd_boot10$S1 <- hmk_upd_boot10$A
            hmk_upd_boot10$S2 <- hmk_upd_boot10$A*hmk_upd_boot10$lag_stmw
            hmk_upd_boot10$S3 <- hmk_upd_boot10$A*(hmk_upd_boot10$k - hmk_upd_boot10$m)
  
            years <- min(hmk_upd_boot10$m):max(hmk_upd_boot10$m)
  
  
  # Unemployment EE Cneg1 --------
      
  
  compute_est_eq_psi_boot_cneg1 <- function(psi, Hmk=hmk_upd_boot10, c = -0.4119548){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cneg1 <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cneg1)
                psi_hat_unemp_boots_cneg1[[b]] <- ss_upd_boot_cneg1$x

  # Unemployment EE Cneg.5 --------
      
  
  compute_est_eq_psi_boot_cneg.5 <- function(psi, Hmk=hmk_upd_boot10, c = -0.2059774){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cneg.5 <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cneg.5)
                psi_hat_unemp_boots_cneg.5[[b]] <- ss_upd_boot_cneg.5$x
                
  # Unemployment EE C0 --------
      
  
  compute_est_eq_psi_boot_c0 <- function(psi, Hmk=hmk_upd_boot10, c = 0){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_c0 <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_c0)
                psi_hat_unemp_boots_c0[[b]] <- ss_upd_boot_c0$x
  
  # Unemployment EE Cpos.5 --------
      
  
  compute_est_eq_psi_boot_cpos.5 <- function(psi, Hmk=hmk_upd_boot10, c = 0.2059774){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cpos.5 <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cpos.5)
                psi_hat_unemp_boots_cpos.5[[b]] <- ss_upd_boot_cpos.5$x
                

  # Unemployment EE Cpos1 --------
      
  
  compute_est_eq_psi_boot_cpos1 <- function(psi, Hmk=hmk_upd_boot10, c = 0.4119548){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cpos1 <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cpos1)
                psi_hat_unemp_boots_cpos1[[b]] <- ss_upd_boot_cpos1$x


    }
  }

  #*********************************#
  #Year 0
  #*********************************#


  # [row = iteration, col = lag stmw] 
  year0_unemp_neg1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cneg1, 
                      function(iter) iter %*% mat)
        
        year0_unemp_neg1 <- cbind(year0_unemp_neg1, res)
  
        }
  
  year0_unemp_neg.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cneg.5, 
                      function(iter) iter %*% mat)
        
        year0_unemp_neg.5 <- cbind(year0_unemp_neg.5, res)
  
        }
  
  year0_unemp_0 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_c0, 
                      function(iter) iter %*% mat)
        
        year0_unemp_0 <- cbind(year0_unemp_0, res)
  
        }
  
  year0_unemp_pos.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cpos.5, 
                      function(iter) iter %*% mat)
        
        year0_unemp_pos.5 <- cbind(year0_unemp_pos.5, res)
  
        }
  
  year0_unemp_pos1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cpos1, 
                      function(iter) iter %*% mat)
        
        year0_unemp_pos1 <- cbind(year0_unemp_pos1, res)
  
        }
  
  min_maxvals0_unemp <- NULL
  for(i in 1:dim(year0_unemp_neg1)[2]){

    d <- data.frame(
      cneg1 = year0_unemp_neg1[ , i],
      cneg0.5 = year0_unemp_neg.5[ , i],
      c0 = year0_unemp_0[ , i],
      cpos.5 = year0_unemp_pos.5[ , i],
      cpos1 = year0_unemp_pos1[ , i]
      )
    
    vals <- d %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val <- quantile(vals$min, probs = 0.025)
    max_val <- quantile(vals$max, probs = 0.975)
    
    res <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val,
                      P75 = max_val)
    
    min_maxvals0_unemp <- rbind(min_maxvals0_unemp,res)
  }
  
  min_maxvals0_unemp <- min_maxvals0_unemp %>% mutate(year = 0) %>% 
                  select(year, everything())
  
  #*********************************#
  #Year 1
  #*********************************#


  # [row = iteration, col = lag stmw] 
  year1_unemp_neg1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cneg1, 
                      function(iter) iter %*% mat)
        
        year1_unemp_neg1 <- cbind(year1_unemp_neg1, res)
  
        }
  
  year1_unemp_neg.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cneg.5, 
                      function(iter) iter %*% mat)
        
        year1_unemp_neg.5 <- cbind(year1_unemp_neg.5, res)
  
        }
  
  year1_unemp_0 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_c0, 
                      function(iter) iter %*% mat)
        
        year1_unemp_0 <- cbind(year1_unemp_0, res)
  
        }
  
  year1_unemp_pos.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cpos.5, 
                      function(iter) iter %*% mat)
        
        year1_unemp_pos.5 <- cbind(year1_unemp_pos.5, res)
  
        }
  
  year1_unemp_pos1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cpos1, 
                      function(iter) iter %*% mat)
        
        year1_unemp_pos1 <- cbind(year1_unemp_pos1, res)
  
        }
  
  min_maxvals1_unemp <- NULL
  for(i in 1:dim(year1_unemp_neg1)[2]){

    d <- data.frame(
      cneg1 = year1_neg1[ , i],
      cneg0.5 = year1_neg.5[ , i],
      c0 = year1_0[ , i],
      cpos.5 = year1_pos.5[ , i],
      cpos1 = year1_pos1[ , i]
      )
    
    vals <- d %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val <- quantile(vals$min, probs = 0.025)
    max_val <- quantile(vals$max, probs = 0.975)
    
    res <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val,
                      P75 = max_val)
    
    min_maxvals1_unemp <- rbind(min_maxvals1_unemp,res)
  }
  
  min_maxvals1_unemp <- min_maxvals1_unemp %>% mutate(year = 1) %>% 
                  select(year, everything())
  
  #*********************************#
  #Year 2
  #*********************************#


  # [row = iteration, col = lag stmw] 
  year2_unemp_neg1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cneg1, 
                      function(iter) iter %*% mat)
        
        year2_unemp_neg1 <- cbind(year2_unemp_neg1, res)
  
        }
  
  year2_unemp_neg.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cneg.5, 
                      function(iter) iter %*% mat)
        
        year2_unemp_neg.5 <- cbind(year2_unemp_neg.5, res)
  
        }
  
  year2_unemp_0 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_c0, 
                      function(iter) iter %*% mat)
        
        year2_unemp_0 <- cbind(year2_unemp_0, res)
  
        }
  
  year2_unemp_pos.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cpos.5, 
                      function(iter) iter %*% mat)
        
        year2_unemp_pos.5 <- cbind(year2_unemp_pos.5, res)
  
        }
  
  year2_unemp_pos1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cpos1, 
                      function(iter) iter %*% mat)
        
        year2_unemp_pos1 <- cbind(year2_unemp_pos1, res)
  
        }
  
  min_maxvals2_unemp <- NULL
  for(i in 1:dim(year2_neg1)[2]){

    d <- data.frame(
      cneg1 = year2_neg1[ , i],
      cneg0.5 = year2_neg.5[ , i],
      c0 = year2_0[ , i],
      cpos.5 = year2_pos.5[ , i],
      cpos1 = year2_pos1[ , i]
      )
    
    vals <- d %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val <- quantile(vals$min, probs = 0.025)
    max_val <- quantile(vals$max, probs = 0.975)
    
    res <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val,
                      P75 = max_val)
    
    min_maxvals2_unemp <- rbind(min_maxvals2_unemp,res)
  }
  
  min_maxvals2_unemp <- min_maxvals2_unemp %>% mutate(year = 2) %>% 
                  select(year, everything())
  
  #*********************************#
  #Year 3
  #*********************************#


  # [row = iteration, col = lag stmw] 
  year3_unemp_neg1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cneg1, 
                      function(iter) iter %*% mat)
        
        year3_unemp_neg1 <- cbind(year3_unemp_neg1, res)
  
        }
  
  year3_unemp_neg.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cneg.5, 
                      function(iter) iter %*% mat)
        
        year3_unemp_neg.5 <- cbind(year3_unemp_neg.5, res)
  
        }
  
  year3_unemp_0 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_c0, 
                      function(iter) iter %*% mat)
        
        year3_unemp_0 <- cbind(year3_unemp_0, res)
  
        }
  
  year3_unemp_pos.5 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cpos.5, 
                      function(iter) iter %*% mat)
        
        year3_unemp_pos.5 <- cbind(year3_unemp_pos.5, res)
  
        }
  
  year3_unemp_pos1 <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cpos1, 
                      function(iter) iter %*% mat)
        
        year3_unemp_pos1 <- cbind(year3_unemp_pos1, res)
  
        }
  
  min_maxvals3_unemp <- NULL
  for(i in 1:dim(year3_neg1)[2]){

    d <- data.frame(
      cneg1 = year3_neg1[ , i],
      cneg0.5 = year3_neg.5[ , i],
      c0 = year3_0[ , i],
      cpos.5 = year3_pos.5[ , i],
      cpos1 = year3_pos1[ , i]
      )
    
    vals <- d %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val <- quantile(vals$min, probs = 0.025)
    max_val <- quantile(vals$max, probs = 0.975)
    
    res <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val,
                      P75 = max_val)
    
    min_maxvals3_unemp <- rbind(min_maxvals3_unemp,res)
  }
  
  min_maxvals3_unemp <- min_maxvals3_unemp %>% mutate(year = 3) %>% 
                  select(year, everything())
  
est0_unemp <- strata_lte_unemp %>% filter(year==0) %>% select(est)
est1_unemp <- strata_lte_unemp %>% filter(year==1) %>% select(est)
est2_unemp <- strata_lte_unemp %>% filter(year==2) %>% select(est)
est3_unemp <- strata_lte_unemp %>% filter(year==3) %>% select(est)

min_maxvals0_unemp <- min_maxvals0_unemp %>% mutate(est = est0_unemp) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

min_maxvals1_unemp <- min_maxvals1_unemp %>% mutate(est = est1_unemp) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

min_maxvals2_unemp <- min_maxvals2_unemp %>% mutate(est = est2_unemp) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

min_maxvals3_unemp <- min_maxvals3_unemp %>% mutate(est = est3_unemp) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

unemp_res_final <- data.frame(
  lag_A = seq(7.25, 12.5,0.25),
  year_0 = min_maxvals0_unemp$res,
  year_1 = min_maxvals1_unemp$res,
  year_2 = min_maxvals2_unemp$res,
  year_3 = min_maxvals3_unemp$res
)

    psi_hat_unemp_boots_cneg1_df <- data.frame(psi_hat_unemp_boots_cneg1)
    psi_hat_unemp_boots_cneg.5_df <- data.frame(psi_hat_unemp_boots_cneg.5)
    psi_hat_unemp_boots_c0_df <- data.frame(psi_hat_unemp_boots_c0)
    psi_hat_unemp_boots_cpos.5_df <- data.frame(psi_hat_unemp_boots_cpos.5)
    psi_hat_unemp_boots_cpos1_df <- data.frame(psi_hat_unemp_boots_cpos1)

      #parameter estimates
      #******************************************
      {

        #Cneg1
        paste0(
        round(psi_hat_unemp[1], 3), " (", 
        round((psi_hat_unemp[1] - 1.96*sd(psi_hat_unemp_boots_cneg1_df[1,])), 4), ", ",
        round((psi_hat_unemp[1] + 1.96*sd(psi_hat_unemp_boots_cneg1_df[1,])), 4), ")"
        )

        
        #Cneg.5
        paste0(
        round(psi_hat_unemp[1], 3), " (", 
        round((psi_hat_unemp[1] - 1.96*sd(psi_hat_unemp_boots_cneg.5_df[1,])), 4), ", ",
        round((psi_hat_unemp[1] + 1.96*sd(psi_hat_unemp_boots_cneg.5_df[1,])), 4), ")"
        )

        #C0
        paste0(
        round(psi_hat_unemp[1], 3), " (", 
        round((psi_hat_unemp[1] - 1.96*sd(psi_hat_unemp_boots_c0_df[1,])), 4), ", ",
        round((psi_hat_unemp[1] + 1.96*sd(psi_hat_unemp_boots_c0_df[1,])), 4), ")"
        )
        
        #Cpos.5
        paste0(
        round(psi_hat_unemp[1], 3), " (", 
        round((psi_hat_unemp[1] - 1.96*sd(psi_hat_unemp_boots_cpos.5_df[1,])), 4), ", ",
        round((psi_hat_unemp[1] + 1.96*sd(psi_hat_unemp_boots_cpos.5_df[1,])), 4), ")"
        )

        #Cpos1
        paste0(
        round(psi_hat_unemp[1], 3), " (", 
        round((psi_hat_unemp[1] - 1.96*sd(psi_hat_unemp_boots_cpos1_df[1,])), 4), ", ",
        round((psi_hat_unemp[1] + 1.96*sd(psi_hat_unemp_boots_cpos1_df[1,])), 4), ")"
        )


        #parameter 2
        #Cneg1
        paste0(
        round(psi_hat_unemp[2], 3), " (", 
        round((psi_hat_unemp[2] - 1.96*sd(psi_hat_unemp_boots_cneg1_df[2,])), 4), ", ",
        round((psi_hat_unemp[2] + 1.96*sd(psi_hat_unemp_boots_cneg1_df[2,])), 4), ")"
        )

        #Cneg.5
        paste0(
        round(psi_hat_unemp[2], 3), " (", 
        round((psi_hat_unemp[2] - 1.96*sd(psi_hat_unemp_boots_cneg.5_df[2,])), 4), ", ",
        round((psi_hat_unemp[2] + 1.96*sd(psi_hat_unemp_boots_cneg.5_df[2,])), 4), ")"
        )

        #C0
        paste0(
        round(psi_hat_unemp[2], 3), " (", 
        round((psi_hat_unemp[2] - 1.96*sd(psi_hat_unemp_boots_c0_df[2,])), 4), ", ",
        round((psi_hat_unemp[2] + 1.96*sd(psi_hat_unemp_boots_c0_df[2,])), 4), ")"
        )
       
        #Cpos.5
        paste0(
        round(psi_hat_unemp[2], 3), " (", 
        round((psi_hat_unemp[2] - 1.96*sd(psi_hat_unemp_boots_cpos.5_df[2,])), 4), ", ",
        round((psi_hat_unemp[2] + 1.96*sd(psi_hat_unemp_boots_cpos.5_df[2,])), 4), ")"
        )

        #Cpos1
        paste0(
        round(psi_hat_unemp[2], 3), " (", 
        round((psi_hat_unemp[2] - 1.96*sd(psi_hat_unemp_boots_cpos1_df[2,])), 4), ", ",
        round((psi_hat_unemp[2] + 1.96*sd(psi_hat_unemp_boots_cpos1_df[2,])), 4), ")"
        )

        #parameter 3
        #Cneg1
        paste0(
        round(psi_hat_unemp[3], 3), " (", 
        round((psi_hat_unemp[3] - 1.96*sd(psi_hat_unemp_boots_cneg1_df[3,])), 4), ", ",
        round((psi_hat_unemp[3] + 1.96*sd(psi_hat_unemp_boots_cneg1_df[3,])), 4), ")"
        )

        #Cneg.5
        paste0(
        round(psi_hat_unemp[3], 3), " (", 
        round((psi_hat_unemp[3] - 1.96*sd(psi_hat_unemp_boots_cneg.5_df[3,])), 4), ", ",
        round((psi_hat_unemp[3] + 1.96*sd(psi_hat_unemp_boots_cneg.5_df[3,])), 4), ")"
        )

        #C0
        paste0(
        round(psi_hat_unemp[3], 3), " (", 
        round((psi_hat_unemp[3] - 1.96*sd(psi_hat_unemp_boots_c0_df[3,])), 4), ", ",
        round((psi_hat_unemp[3] + 1.96*sd(psi_hat_unemp_boots_c0_df[3,])), 4), ")"
        )
        
        #Cpos.5
        paste0(
        round(psi_hat_unemp[3], 3), " (", 
        round((psi_hat_unemp[3] - 1.96*sd(psi_hat_unemp_boots_cpos.5_df[3,])), 4), ", ",
        round((psi_hat_unemp[3] + 1.96*sd(psi_hat_unemp_boots_cpos.5_df[3,])), 4), ")"
        )

        #Cpos1
        paste0(
        round(psi_hat_unemp[3], 3), " (", 
        round((psi_hat_unemp[3] - 1.96*sd(psi_hat_unemp_boots_cpos1_df[3,])), 4), ", ",
        round((psi_hat_unemp[3] + 1.96*sd(psi_hat_unemp_boots_cpos1_df[3,])), 4), ")"
        )

      }
  

# Unemployment with Cs Proportional to A BOOTSTRAP --------------------------------------------
  
  #*********************************#
  #BOOTSTRAP 5 C values
  #*********************************#

  {
  nboot <- 500
  psi_hat_unemp_boots_cneg1_a <- vector(mode ='list', length = nboot)
  psi_hat_unemp_boots_cneg.5_a <- vector(mode ='list', length = nboot)
  psi_hat_unemp_boots_c0_a <- vector(mode ='list', length = nboot)
  psi_hat_unemp_boots_cpos.5_a <- vector(mode ='list', length = nboot)
  psi_hat_unemp_boots_cpos1_a <- vector(mode ='list', length = nboot)
  
  ses_sub_unemp_finaldf4 <- ses_sub_unemp_finaldf4 %>% arrange(stabb, year)
  
  #*********************************#
  #rep for 2010 - 2018
  #*********************************#
  sts <- unique(ses_sub_unemp_finaldf4$stabb)
  
  data_inds_neg <- lapply(1:length(sts), function(i)((i-1)*9+1):(i*9))
  
  for(b in 1:nboot){
    set.seed(b)
    
    samp_sts <- sample(1:length(sts),length(sts), replace=T)
    mod_inds <- unlist(data_inds_neg[samp_sts])
    
    #Get states from sampling
    #*********************************#
    data_boot <- ses_sub_unemp_finaldf4[mod_inds, ]
    
    #Create new ID (don't use stabb
    #*********************************#
    data_boot$id <- rep(1:length(samp_sts), each=9)
    data_boot <- data_boot %>% select(id, everything())
                         
  # HMK ---------------------------------------------------------------------
      ids_upd_boot <- unique(data_boot$id)
      ntimes <- 9
      wides_boot <- wides_unemp %>% filter(stabb %in% unique(data_boot$stabb))
      
      #******************#
      #M AND K
      #M is 1:9 -> 2011:2018
      #******************#
      
      mk_mat_upd_boot <- expand_grid(m = 1:(ntimes-1), k = 0:(ntimes-1))
      
      #select k's that are >= m-1
      #N = ids = 50 states
      #******************#
  
      mk_mat_upd_boot <- mk_mat_upd_boot %>% filter(k >= (m-1)) %>% arrange(m)
  
      hmk_upd_boot <- cbind(id = rep(ids_upd_boot, each = nrow(mk_mat_upd_boot)), 
                          m = rep(mk_mat_upd_boot$m, length(ids_upd_boot)), 
                          k = rep(mk_mat_upd_boot$k, length(ids_upd_boot)))
              
      hmk_upd_boot <- as.data.frame(hmk_upd_boot)
      hmk_upd_boot$m <- as.numeric(hmk_upd_boot$m)
      hmk_upd_boot$k <- as.numeric(hmk_upd_boot$k)
      
      
      #******************#
      #Merge hmk with wides data on state
      #******************#
      hmk_upd_boot2 <- merge(hmk_upd_boot, data_boot %>% select(id, stabb), 
                             by = "id", all.x = T) %>% distinct()
      hmk_upd_boot3 <- merge(hmk_upd_boot2, wides_boot, by = "stabb", all.x = T)
      
      hmk_upd_boot3 <- hmk_upd_boot3 %>% select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add Y value corresponding to each k
      #******************#
      
      ky <- data_boot %>% select(id, year_cen, unemp) %>% 
        rename(k = year_cen, Y = unemp)
      
      hmk_upd_boot4 <- merge(hmk_upd_boot3, ky, by = c("id", "k"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add A value corresponding to each m
      #******************#
      
      ma <- data_boot %>% select(id, year_cen, st_mw_change) %>% 
        rename(m = year_cen, A = st_mw_change)
      
      hmk_upd_boot5 <- merge(hmk_upd_boot4, ma, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add L_stmw = Baseline value corresponding to each m
      #******************#
      
      ml <- data_boot %>% select(id, year_cen, Baseline_st_mw) %>% 
        rename(m = year_cen, L_stmw = Baseline_st_mw)
      
      hmk_upd_boot6 <- merge(hmk_upd_boot5, ml, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
      
      #******************#
      #Add L_Y = Baseline unemp Rate corresponding to each m
      #******************#
      
      ml2 <- data_boot %>% select(id, year_cen, Baseline_unemp) %>% 
        rename(m = year_cen, L_Y = Baseline_unemp)
      
      hmk_upd_boot7 <- merge(hmk_upd_boot6, ml2, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
  
      #******************#
      #Add Lag_stmw value corresponding to each m
      #******************#
      
      mlag <- data_boot %>% select(id, year_cen, Lag_st_mw) %>% 
        rename(m = year_cen, lag_stmw = Lag_st_mw)
      
      hmk_upd_boot8 <- merge(hmk_upd_boot7, mlag, by = c("id", "m"), all.x = T) %>% 
        select(id, m, k, stabb, everything()) %>% arrange(id, m, k)
  
      hmk_upd_boot8 <- hmk_upd_boot8 %>% 
        select(id, m, k, stabb, A, Y, L_stmw, L_Y, lag_stmw, everything()) %>%
        arrange(id, m, k)
  

  # unemp EXPOSURE MODEL: L_stmw* lag_stmw + Year_cen + L_Y ----------------------
  

        A_mod_upd_boot <- lm(A ~ L_stmw*lag_stmw + year_cen ,
                    data = data_boot %>% filter(year_cen > 0))
        
        data_boot$A_hat <- NA
        data_boot$A_hat[data_boot$year_cen > 0] <- 
          predict(A_mod_upd_boot, data_boot %>% filter(year_cen > 0))
        
  
  
  
  # Unemployment Blip = A + A*lag_stmw +  A*(k-m) -------------------------------------------
        
        #******************#
        # blip = A + A*lag_stmw +  A*(k-m)
        #******************#
      
            preds_upd_boot <- data_boot %>% select(id, year_cen, A_hat) %>% 
                      rename(m = year_cen)
        
            hmk_upd_boot9 <- merge(hmk_upd_boot8, 
                                   preds_upd_boot, by = c("id", "m"), all.x = T)
            
            
            hmk_upd_boot10 <- hmk_upd_boot9 %>% select(id, m, k, everything()) %>% 
              arrange(id, m, k) %>% filter(!is.na(Y) & !is.na(L_stmw) &
                                                          !is.na(lag_stmw) &
                                                          !is.na(L_Y) )
            
            hmk_upd_boot10$sq_lag_stmw <- (hmk_upd_boot10$lag_stmw)^2
            
            #******************#
            #add "filler variables" to the estimating equation
            ##******************#
            
            hmk_upd_boot10$S1 <- hmk_upd_boot10$A
            hmk_upd_boot10$S2 <- hmk_upd_boot10$A*hmk_upd_boot10$lag_stmw
            hmk_upd_boot10$S3 <- hmk_upd_boot10$A*(hmk_upd_boot10$k - hmk_upd_boot10$m)
  
            years <- min(hmk_upd_boot10$m):max(hmk_upd_boot10$m)
  
  
  # unemp EE Cneg1 --------
      
  
  compute_est_eq_psi_boot_cneg1_a <- function(psi, Hmk=hmk_upd_boot10, c = -0.4119548){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c*A, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cneg1_a <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cneg1_a)
                psi_hat_unemp_boots_cneg1_a[[b]] <- ss_upd_boot_cneg1_a$x

  # unemp EE Cneg.5 --------
      
  
  compute_est_eq_psi_boot_cneg.5_a <- function(psi, Hmk=hmk_upd_boot10, c = -0.2059774){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c*A, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cneg.5_a <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cneg.5_a)
                psi_hat_unemp_boots_cneg.5_a[[b]] <- ss_upd_boot_cneg.5_a$x
                
  # unemp EE C0 --------
      
  
  compute_est_eq_psi_boot_c0_a <- function(psi, Hmk=hmk_upd_boot10, c = 0){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c*A, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_c0_a <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_c0_a)
                psi_hat_unemp_boots_c0_a[[b]] <- ss_upd_boot_c0_a$x
  
  # unemp EE Cpos.5 --------
      
  
  compute_est_eq_psi_boot_cpos.5_a <- function(psi, Hmk=hmk_upd_boot10, c = 0.2059774){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c*A, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cpos.5_a <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cpos.5_a)
                psi_hat_unemp_boots_cpos.5_a[[b]] <- ss_upd_boot_cpos.5_a$x
                

  # unemp EE Cpos1 --------
      
  
  compute_est_eq_psi_boot_cpos1_a <- function(psi, Hmk=hmk_upd_boot10, c = 0.4119548){
                  #develop a matrix to hold each psi parameter for each row 
                  #(psi_mat has column dimensions the same as number of psi parameters in blip model
                  psi_mat <- matrix(rep(psi, each = nrow(Hmk)), nrow = nrow(Hmk))
                  
                  #develop a matrix to hold each gamma value per year (6 years)
                  gammas <- matrix(NA, ncol = length(years), nrow = nrow(Hmk))
                  
                  #change column names
                  colnames(gammas) <- paste0('gamma_', years, '_k')
                  
                  #for each year where k>= year of interest or m is less than or equal to
                  # year of interest,
                  #gamma_year = psi*(sum of parameters of blip model)
                  #for gamma_year of interest (year of outcome), 
                  #if k is >= year of interest or m is less than or equal to
                  # year of interest, then gamma_year of interest = 
                  # psi*(sum of parameters of blip model for that year of interest)
                  for(j in 1:length(years)){
                    gammas[ , paste0('gamma_', years[j], '_k')] <- ifelse(
                      (Hmk$k < years[j]) | (Hmk$m > years[j]), 0,
                        rowSums(cbind(
                                Hmk[ , paste0("A_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*Hmk[ , paste0("lag_stmw_", years[j])],
                                Hmk[ , paste0("A_", years[j])]*(Hmk[,'k']-j))*psi_mat))
                  }
                  
                  #add across years
                  gamma <- rowSums(gammas)
                  
                  #calculate untreated counterfactual outcome H
                  Hmk$H <- Hmk$Y - gamma
                  
                  #Bias adjusted H
                  #adding "c" based on how I calculated c above
                  Hmk <- Hmk %>% mutate(c = ifelse(A > 0, c*A, 0))
  
                  Hmk <- Hmk %>% rowwise() %>% mutate(H_c = H + c)
                  
                  Hmk <- Hmk %>%
                    group_by(stabb,m) %>%
                    dplyr::mutate(H_lag = lag(H, n = 1, default = NA)) %>% ungroup()
                  
                  Hmk$H_diffs_c <- Hmk$H_c - Hmk$H_lag
                  
                  est_mat <- Hmk[Hmk$k >= Hmk$m & Hmk$m > 0, ]
                  
                  H_mod_c <- lm(H_diffs_c ~ factor(m)*factor(k) + L_stmw*lag_stmw + 
                                L_stmw*sq_lag_stmw, data = est_mat)
  
                  est_mat$V_c <- predict(H_mod_c, newdata = est_mat)
  
                  temp_c <- (est_mat$H_diffs_c - est_mat$V_c)*(est_mat[, c('S1','S2','S3')]-cbind(
                    est_mat$A_hat,
                    est_mat$A_hat*(est_mat$lag_stmw),
                    est_mat$A_hat*(est_mat$k-est_mat$m)))
                  
                  # colSums(temp)
                  colSums(temp_c)              }
                
                #******************#
                #Solver
                ##******************#
                
                ss_upd_boot_cpos1_a <- nleqslv(x=rep(0,3), fn=compute_est_eq_psi_boot_cpos1_a)
                psi_hat_unemp_boots_cpos1_a[[b]] <- ss_upd_boot_cpos1_a$x


    }
  }

  #*********************************#
  #Year 0
  #*********************************#

  # [row = iteration, col = lag stmw] 
  year0_unemp_neg1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cneg1_a, 
                      function(iter) iter %*% mat)
        
        year0_unemp_neg1_a <- cbind(year0_unemp_neg1_a, res)
  
        }
  
  year0_unemp_neg.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cneg.5_a, 
                      function(iter) iter %*% mat)
        
        year0_unemp_neg.5_a <- cbind(year0_unemp_neg.5_a, res)
  
        }
  
  year0_unemp_0_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_c0_a, 
                      function(iter) iter %*% mat)
        
        year0_unemp_0_a <- cbind(year0_unemp_0_a, res)
  
        }
  
  year0_unemp_pos.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cpos.5_a, 
                      function(iter) iter %*% mat)
        
        year0_unemp_pos.5_a <- cbind(year0_unemp_pos.5_a, res)
  
        }
  
  year0_unemp_pos1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 0), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cpos1_a, 
                      function(iter) iter %*% mat)
        
        year0_unemp_pos1_a <- cbind(year0_unemp_pos1_a, res)
  
        }
  
  min_maxvals0_unemp_a <- NULL
  for(i in 1:dim(year0_unemp_neg1)[2]){

    d <- data.frame(
      cneg1 = year0_unemp_neg1_a[ , i],
      cneg0.5 = year0_unemp_neg.5_a[ , i],
      c0 = year0_unemp_0_a[ , i],
      cpos.5 = year0_unemp_pos.5_a[ , i],
      cpos1 = year0_unemp_pos1_a[ , i]
      )
    
    vals <- d %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val <- quantile(vals$min, probs = 0.025)
    max_val <- quantile(vals$max, probs = 0.975)
    
    res <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val,
                      P75 = max_val)
    
    min_maxvals0_unemp_a <- rbind(min_maxvals0_unemp_a,res)
  }
  
  min_maxvals0_unemp_a <- min_maxvals0_unemp_a %>% mutate(year = 0) %>% 
                  select(year, everything())
  
  #*********************************#
  #Year 1
  #*********************************#

  # [row = iteration, col = lag stmw] 
  year1_unemp_neg1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cneg1_a, 
                      function(iter) iter %*% mat)
        
        year1_unemp_neg1_a <- cbind(year1_unemp_neg1_a, res)
  
        }
  
  year1_unemp_neg.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cneg.5_a, 
                      function(iter) iter %*% mat)
        
        year1_unemp_neg.5_a <- cbind(year1_unemp_neg.5_a, res)
  
        }
  
  year1_unemp_0_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_c0_a, 
                      function(iter) iter %*% mat)
        
        year1_unemp_0_a <- cbind(year1_unemp_0_a, res)
  
        }
  
  year1_unemp_pos.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cpos.5_a, 
                      function(iter) iter %*% mat)
        
        year1_unemp_pos.5_a <- cbind(year1_unemp_pos.5_a, res)
  
        }
  
  year1_unemp_pos1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 1), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cpos1_a, 
                      function(iter) iter %*% mat)
        
        year1_unemp_pos1_a <- cbind(year1_unemp_pos1_a, res)
  
        }
  
  min_maxvals1_unemp_a <- NULL
  for(i in 1:dim(year1_unemp_neg1)[2]){

    d <- data.frame(
      cneg1 = year1_neg1_a[ , i],
      cneg0.5 = year1_neg.5_a[ , i],
      c0 = year1_0_a[ , i],
      cpos.5 = year1_pos.5_a[ , i],
      cpos1 = year1_pos1_a[ , i]
      )
    
    vals <- d %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val <- quantile(vals$min, probs = 0.025)
    max_val <- quantile(vals$max, probs = 0.975)
    
    res <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val,
                      P75 = max_val)
    
    min_maxvals1_unemp_a <- rbind(min_maxvals1_unemp_a,res)
  }
  
  min_maxvals1_unemp_a <- min_maxvals1_unemp_a %>% mutate(year = 1) %>% 
                  select(year, everything())
  
  #*********************************#
  #Year 2
  #*********************************#


  # [row = iteration, col = lag stmw] 
  year2_unemp_neg1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cneg1_a, 
                      function(iter) iter %*% mat)
        
        year2_unemp_neg1_a <- cbind(year2_unemp_neg1_a, res)
  
        }
  
  year2_unemp_neg.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cneg.5_a, 
                      function(iter) iter %*% mat)
        
        year2_unemp_neg.5_a <- cbind(year2_unemp_neg.5_a, res)
  
        }
  
  year2_unemp_0_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_c0_a, 
                      function(iter) iter %*% mat)
        
        year2_unemp_0_a <- cbind(year2_unemp_0_a, res)
  
        }
  
  year2_unemp_pos.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cpos.5_a, 
                      function(iter) iter %*% mat)
        
        year2_unemp_pos.5_a <- cbind(year2_unemp_pos.5_a, res)
  
        }
  
  year2_unemp_pos1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 2), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cpos1_a, 
                      function(iter) iter %*% mat)
        
        year2_unemp_pos1_a <- cbind(year2_unemp_pos1_a, res)
  
        }
  
  min_maxvals2_unemp_a <- NULL
  for(i in 1:dim(year2_neg1)[2]){

    d <- data.frame(
      cneg1 = year2_neg1_a[ , i],
      cneg0.5 = year2_neg.5_a[ , i],
      c0 = year2_0_a[ , i],
      cpos.5 = year2_pos.5_a[ , i],
      cpos1 = year2_pos1_a[ , i]
      )
    
    vals <- d %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val <- quantile(vals$min, probs = 0.025)
    max_val <- quantile(vals$max, probs = 0.975)
    
    res <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val,
                      P75 = max_val)
    
    min_maxvals2_unemp_a <- rbind(min_maxvals2_unemp_a,res)
  }
  
  min_maxvals2_unemp_a <- min_maxvals2_unemp_a %>% mutate(year = 2) %>% 
                  select(year, everything())
  
  #*********************************#
  #Year 3
  #*********************************#

  # [row = iteration, col = lag stmw] 
  year3_unemp_neg1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cneg1_a, 
                      function(iter) iter %*% mat)
        
        year3_unemp_neg1_a <- cbind(year3_unemp_neg1_a, res)
  
        }
  
  year3_unemp_neg.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cneg.5_a, 
                      function(iter) iter %*% mat)
        
        year3_unemp_neg.5_a <- cbind(year3_unemp_neg.5_a, res)
  
        }
  
  year3_unemp_0_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_c0_a, 
                      function(iter) iter %*% mat)
        
        year3_unemp_0_a <- cbind(year3_unemp_0_a, res)
  
        }
  
  year3_unemp_pos.5_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cpos.5_a, 
                      function(iter) iter %*% mat)
        
        year3_unemp_pos.5_a <- cbind(year3_unemp_pos.5_a, res)
  
        }
  
  year3_unemp_pos1_a <- NULL
  for(i in seq(7.25, 12.5,0.25)){
        A <- 1
        lag_stmw <- i
        
        mat <- matrix(c(A, i, 3), nrow = 3, ncol = 1)
  
        res <- sapply(psi_hat_unemp_boots_cpos1_a, 
                      function(iter) iter %*% mat)
        
        year3_unemp_pos1_a <- cbind(year3_unemp_pos1_a, res)
  
        }
  
  min_maxvals3_unemp_a <- NULL
  for(i in 1:dim(year3_neg1)[2]){

    d <- data.frame(
      cneg1 = year3_neg1_a[ , i],
      cneg0.5 = year3_neg.5_a[ , i],
      c0 = year3_0_a[ , i],
      cpos.5 = year3_pos.5_a[ , i],
      cpos1 = year3_pos1_a[ , i]
      )
    
    vals <- d %>% rowwise() %>% 
      mutate(min = min(cneg1, cneg0.5, c0, cpos.5, cpos1), 
             max = max(cneg1, cneg0.5, c0, cpos.5, cpos1)) %>% 
      select(min, max)
    
    min_val <- quantile(vals$min, probs = 0.025)
    max_val <- quantile(vals$max, probs = 0.975)
    
    res <- data.frame(lag_A = seq(7.25, 12.5,0.25)[i],
                      P25 = min_val,
                      P75 = max_val)
    
    min_maxvals3_unemp_a <- rbind(min_maxvals3_unemp_a,res)
  }
  
  min_maxvals3_unemp_a <- min_maxvals3_unemp_a %>% mutate(year = 3) %>% 
                  select(year, everything())
  
est0_unemp <- strata_lte_unemp %>% filter(year==0) %>% select(est)
est1_unemp <- strata_lte_unemp %>% filter(year==1) %>% select(est)
est2_unemp <- strata_lte_unemp %>% filter(year==2) %>% select(est)
est3_unemp <- strata_lte_unemp %>% filter(year==3) %>% select(est)

min_maxvals0_unemp_a <- min_maxvals0_unemp_a %>% mutate(est = est0_unemp) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

min_maxvals1_unemp_a <- min_maxvals1_unemp_a %>% mutate(est = est1_unemp) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

min_maxvals2_unemp_a <- min_maxvals2_unemp_a %>% mutate(est = est2_unemp) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

min_maxvals3_unemp_a <- min_maxvals3_unemp_a %>% mutate(est = est3_unemp) %>% rowwise() %>% 
  mutate(res = paste0(round(est, 3)," (", round(P25, 3), ", ", round(P75, 3), ")")) %>% 
  select(year, lag_A, res, everything())

unemp_res_final_a <- data.frame(
  lag_A = seq(7.25, 12.5,0.25),
  year_0 = min_maxvals0_unemp_a$res,
  year_1 = min_maxvals1_unemp_a$res,
  year_2 = min_maxvals2_unemp_a$res,
  year_3 = min_maxvals3_unemp_a$res
)
  

    psi_hat_unemp_boots_cneg1_a_df <- data.frame(psi_hat_unemp_boots_cneg1_a)
    psi_hat_unemp_boots_cneg.5_a_df <- data.frame(psi_hat_unemp_boots_cneg.5_a)
    psi_hat_unemp_boots_c0_a_df <- data.frame(psi_hat_unemp_boots_c0_a)
    psi_hat_unemp_boots_cpos.5_a_df <- data.frame(psi_hat_unemp_boots_cpos.5_a)
    psi_hat_unemp_boots_cpos1_a_df <- data.frame(psi_hat_unemp_boots_cpos1_a)

      #parameter estimates
      #******************************************
      {

        #Cneg1
        paste0(
        round(psi_hat_unemp[1], 3), " (", 
        round((psi_hat_unemp[1] - 1.96*sd(psi_hat_unemp_boots_cneg1_a_df[1,])), 4), ", ",
        round((psi_hat_unemp[1] + 1.96*sd(psi_hat_unemp_boots_cneg1_a_df[1,])), 4), ")"
        )

        
        #Cneg.5
        paste0(
        round(psi_hat_unemp[1], 3), " (", 
        round((psi_hat_unemp[1] - 1.96*sd(psi_hat_unemp_boots_cneg.5_a_df[1,])), 4), ", ",
        round((psi_hat_unemp[1] + 1.96*sd(psi_hat_unemp_boots_cneg.5_a_df[1,])), 4), ")"
        )

        #C0
        paste0(
        round(psi_hat_unemp[1], 3), " (", 
        round((psi_hat_unemp[1] - 1.96*sd(psi_hat_unemp_boots_c0_a_df[1,])), 4), ", ",
        round((psi_hat_unemp[1] + 1.96*sd(psi_hat_unemp_boots_c0_a_df[1,])), 4), ")"
        )
        
        #Cpos.5
        paste0(
        round(psi_hat_unemp[1], 3), " (", 
        round((psi_hat_unemp[1] - 1.96*sd(psi_hat_unemp_boots_cpos.5_a_df[1,])), 4), ", ",
        round((psi_hat_unemp[1] + 1.96*sd(psi_hat_unemp_boots_cpos.5_a_df[1,])), 4), ")"
        )

        #Cpos1
        paste0(
        round(psi_hat_unemp[1], 3), " (", 
        round((psi_hat_unemp[1] - 1.96*sd(psi_hat_unemp_boots_cpos1_a_df[1,])), 4), ", ",
        round((psi_hat_unemp[1] + 1.96*sd(psi_hat_unemp_boots_cpos1_a_df[1,])), 4), ")"
        )


        #parameter 2
        #Cneg1
        paste0(
        round(psi_hat_unemp[2], 3), " (", 
        round((psi_hat_unemp[2] - 1.96*sd(psi_hat_unemp_boots_cneg1_a_df[2,])), 4), ", ",
        round((psi_hat_unemp[2] + 1.96*sd(psi_hat_unemp_boots_cneg1_a_df[2,])), 4), ")"
        )

        #Cneg.5
        paste0(
        round(psi_hat_unemp[2], 3), " (", 
        round((psi_hat_unemp[2] - 1.96*sd(psi_hat_unemp_boots_cneg.5_a_df[2,])), 4), ", ",
        round((psi_hat_unemp[2] + 1.96*sd(psi_hat_unemp_boots_cneg.5_a_df[2,])), 4), ")"
        )

        #C0
        paste0(
        round(psi_hat_unemp[2], 3), " (", 
        round((psi_hat_unemp[2] - 1.96*sd(psi_hat_unemp_boots_c0_a_df[2,])), 4), ", ",
        round((psi_hat_unemp[2] + 1.96*sd(psi_hat_unemp_boots_c0_a_df[2,])), 4), ")"
        )
       
        #Cpos.5
        paste0(
        round(psi_hat_unemp[2], 3), " (", 
        round((psi_hat_unemp[2] - 1.96*sd(psi_hat_unemp_boots_cpos.5_a_df[2,])), 4), ", ",
        round((psi_hat_unemp[2] + 1.96*sd(psi_hat_unemp_boots_cpos.5_a_df[2,])), 4), ")"
        )

        #Cpos1
        paste0(
        round(psi_hat_unemp[2], 3), " (", 
        round((psi_hat_unemp[2] - 1.96*sd(psi_hat_unemp_boots_cpos1_a_df[2,])), 4), ", ",
        round((psi_hat_unemp[2] + 1.96*sd(psi_hat_unemp_boots_cpos1_a_df[2,])), 4), ")"
        )

        #parameter 3
        #Cneg1
        paste0(
        round(psi_hat_unemp[3], 3), " (", 
        round((psi_hat_unemp[3] - 1.96*sd(psi_hat_unemp_boots_cneg1_a_df[3,])), 4), ", ",
        round((psi_hat_unemp[3] + 1.96*sd(psi_hat_unemp_boots_cneg1_a_df[3,])), 4), ")"
        )

        #Cneg.5
        paste0(
        round(psi_hat_unemp[3], 3), " (", 
        round((psi_hat_unemp[3] - 1.96*sd(psi_hat_unemp_boots_cneg.5_a_df[3,])), 4), ", ",
        round((psi_hat_unemp[3] + 1.96*sd(psi_hat_unemp_boots_cneg.5_a_df[3,])), 4), ")"
        )

        #C0
        paste0(
        round(psi_hat_unemp[3], 3), " (", 
        round((psi_hat_unemp[3] - 1.96*sd(psi_hat_unemp_boots_c0_a_df[3,])), 4), ", ",
        round((psi_hat_unemp[3] + 1.96*sd(psi_hat_unemp_boots_c0_a_df[3,])), 4), ")"
        )
        
        #Cpos.5
        paste0(
        round(psi_hat_unemp[3], 3), " (", 
        round((psi_hat_unemp[3] - 1.96*sd(psi_hat_unemp_boots_cpos.5_a_df[3,])), 4), ", ",
        round((psi_hat_unemp[3] + 1.96*sd(psi_hat_unemp_boots_cpos.5_a_df[3,])), 4), ")"
        )

        #Cpos1
        paste0(
        round(psi_hat_unemp[3], 3), " (", 
        round((psi_hat_unemp[3] - 1.96*sd(psi_hat_unemp_boots_cpos1_a_df[3,])), 4), ", ",
        round((psi_hat_unemp[3] + 1.96*sd(psi_hat_unemp_boots_cpos1_a_df[3,])), 4), ")"
        )

      }



}


# FIGURES FOREST PLOT -----------------------------------------------------------------

#FI
strata_lte_fi2 <- strata_lte_fi %>% select(lag_stmw_val, year, 
                                            est, lower_ci, upper_ci) %>% 
  mutate(type = "original", outcome = "Food Insecurity")

fi_ba_c2 <- rbind(min_maxvals0, min_maxvals1, min_maxvals2, min_maxvals3) %>% 
  mutate(type = "Bias-Adjusted", outcome = "Food Insecurity") %>% 
  rename(lag_stmw_val = lag_A, lower_ci = P25, upper_ci = P75) %>% 
  select(lag_stmw_val, year, est, lower_ci, upper_ci, type, outcome)

fi_ba_ca2 <- rbind(min_maxvals0_a, min_maxvals1_a, min_maxvals2_a, min_maxvals3_a) %>% 
  mutate(type = "Bias-Adjusted Proportional to A", outcome = "Food Insecurity") %>% 
  rename(lag_stmw_val = lag_A, lower_ci = P25, upper_ci = P75) %>% 
  select(lag_stmw_val, year, est, lower_ci, upper_ci, type, outcome)

#POV

strata_lte_pov2 <- strata_lte_pov %>% select(lag_stmw_val, year, est, lower_ci, upper_ci) %>%
  mutate(type = "original", outcome = "Poverty")

pov_ba_c2 <- rbind(min_maxvals0_pov, min_maxvals1_pov, min_maxvals2_pov, min_maxvals3_pov)%>% 
  mutate(type = "Bias-Adjusted", outcome = "Poverty") %>% 
  rename(lag_stmw_val = lag_A, lower_ci = P25, upper_ci = P75) %>% 
  select(lag_stmw_val, year, est, lower_ci, upper_ci, type, outcome)

pov_ba_ca2 <- rbind(min_maxvals0_pov_a, min_maxvals1_pov_a, min_maxvals2_pov_a, min_maxvals3_pov_a) %>% 
  mutate(type = "Bias-Adjusted Proportional to A", outcome = "Poverty") %>% 
  rename(lag_stmw_val = lag_A, lower_ci = P25, upper_ci = P75) %>% 
  select(lag_stmw_val, year, est, lower_ci, upper_ci, type, outcome)

#UNEMP
strata_lte_unemp2 <- strata_lte_unemp %>% select(lag_stmw_val, year, est, lower_ci, upper_ci) %>%
  mutate(type = "original", outcome = "Unemployment")

unemp_ba_c2 <- rbind(min_maxvals0_unemp, min_maxvals1_unemp, min_maxvals2_unemp, min_maxvals3_unemp)%>% 
  mutate(type = "Bias-Adjusted", outcome = "Unemployment") %>% 
  rename(lag_stmw_val = lag_A, lower_ci = P25, upper_ci = P75) %>% 
  select(lag_stmw_val, year, est, lower_ci, upper_ci, type, outcome)

unemp_ba_ca2 <- rbind(min_maxvals0_unemp_a, min_maxvals1_unemp_a, min_maxvals2_unemp_a, min_maxvals3_unemp_a) %>% 
  mutate(type = "Bias-Adjusted Proportional to A", outcome = "Unemployment") %>% 
  rename(lag_stmw_val = lag_A, lower_ci = P25, upper_ci = P75) %>% 
  select(lag_stmw_val, year, est, lower_ci, upper_ci, type, outcome)

#PLOT DATA
fplot_data_ests <- rbind(strata_lte_fi2, strata_lte_pov2, strata_lte_unemp2)

fi_ba <- ungroup(bind_rows(fi_ba_c2, fi_ba_ca2))
pov_ba <- ungroup(bind_rows(pov_ba_c2, pov_ba_ca2))
unemp_ba <- ungroup(bind_rows(unemp_ba_c2, unemp_ba_ca2))

fplot_data_cis <- bind_rows(fi_ba, pov_ba, unemp_ba)

fplot_data_cis$est <- fplot_data_cis$est$est
                             
                             
x <- fplot_data_ests %>% 
  ggplot(., aes(x = lag_stmw_val, y = est, group = outcome)) +
geom_linerange(data = fplot_data_cis, 
               aes(ymin = lower_ci, ymax = upper_ci, colour = type, group = outcome),
                                   alpha = 0.3, linewidth = 2.5) +
geom_errorbar(data = fplot_data_cis, 
              aes(ymin = lower_ci, ymax = upper_ci, colour = type, group = outcome), 
                                    width = 0.1, alpha = 0.5)+
          facet_grid(rows = vars(outcome), cols = vars(year))

fplot_final <- x + geom_hline(yintercept = 0, linetype = 1, color = "red", linewidth = 0.7)+
  geom_point(data = fplot_data_ests, 
               aes(x = lag_stmw_val, y = est, group = outcome), 
               size = 1) + 
    geom_errorbar(aes(ymin = lower_ci, ymax = upper_ci), width = 0.09)+
        scale_colour_manual(name = "Confidence Interval Type",
                              values = c("Bias-Adjusted" = "#1745cf", 
                                       "Bias-Adjusted Proportional to A" = "#f8d471")) +
        scale_y_continuous(name = "Effect", breaks = seq(-5.5, 5.5, 1))+
        scale_x_continuous(name = "Prior Minimum Wage") +
        # labs(caption = "Original point estimates and 95% Confidence Intervals in black with bias adjusted confidence intervals in shaded blue and yellow.\nThe top of the plot has years post minimum wage change (0-3 years) and the right of the plot indicates the outcome of interest.") +
        ggtitle("Impact of Minimum Wage Increase on Food Insecurity, Poverty, and Unemployment Rates,\nGiven Prior Year's Minimum Wage with 95% Confidence Intervals With and Without Bias Adjustment") +
                    theme_bw()+
                    theme(strip.background =element_blank(),
                          strip.text = element_text(face = "bold", size = 18),
                          # panel.grid.major = element_blank(),
                          # panel.grid.minor = element_blank(),
                          axis.title = element_text(face = "bold", size = 18),
                        plot.title = element_text(hjust = 0.5, face = "bold", size = 20), 
                          plot.caption = element_text(face = "italic", size = 16),
                        axis.text = element_text(size = 18),
                        legend.text = element_text(size = 16),
                        legend.title = element_text(size = 18))


        ggsave(
          filename = "Forest Plot 8.26.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = fplot_final,
          dpi = 300,
          width = 20,
          height = 15)


# FIGURES PT PLOTS INCREASED --------------------------------------------------------

#FI RATE
{
##year 2 increase Table
#******************************************

data_fi_y2 <- ses_mmg_st_finalupd %>% group_by(stabb) %>% 
  mutate(inc_2 = ifelse(any(A_1 == 0 & A_2 > 0), 1, 
                        ifelse(any(A_1 == 0 & A_2== 0), 0, NA)),
         inc_2_ever = ifelse(any(A_1 == 0 & A_2 > 0), 1, 
                             ifelse(any(A_1 == 0 & A_2 == 0 & A_3 == 0 & 
                                   A_4 == 0 & A_5 == 0 & A_6 == 0 &
                                   A_7 == 0 & A_8 == 0), 0, NA)),
         above_fed = ifelse(any(year_cen ==1 & st_mw > 7.25), "Above 7.25", "7.25")) %>% 
  ungroup() 
        
  #SUMMARY TABLE   
  data_fi_y2 %>% filter(year_cen %in% c(0:1), inc_2 %in% (0:1)) %>% 
  group_by(inc_2, year_cen) %>% summarise(n = length(unique(stabb)),
    m= mean(FI_Rate, na.rm=T)) %>% as.data.frame() %>% View()

  #SUMMARY TABLE 2
  data_fi_y2  %>% 
  filter(year_cen %in% c(0:1), inc_2 %in% (0:1)) %>% 
  group_by(inc_2, above_fed, year_cen) %>% summarise(n = length(unique(stabb)),
    m= mean(FI_Rate, na.rm=T)) %>% as.data.frame() %>% View()


##year 2 not yet increase plot
#******************************************

 fi_pt_1_ny <- data_fi_y2 %>% 
   filter(year_cen %in% c(0:1), inc_2 %in% (0:1)) %>%
   group_by(inc_2, above_fed, year_cen) %>% 
     summarise(m = round(mean(FI_Rate, na.rm = T), 4)) %>%
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(inc_2),
     group = inc_2
   )) + geom_line(linewidth = 1.5) +
   facet_wrap( ~ above_fed) +
   scale_y_continuous(name = "Average Food Insecurity Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1),
                      labels = c(2010, 2011)) +
   scale_color_manual(
     name = "First Increased Minimum Wage in 2012",
     values = c("#ffb345", "#c56df0"),
     labels = c("No", "Yes")
   ) +
   ggtitle(
     "Food Insecurity Parallel Trends Assessment for\nStates that First Increased Minimum Wage in 2012 vs. Had Not Yet Increased by 2012, Stratified by Prior Year's Minimum Wage"
   ) +
   theme_bw() +
   theme(
     strip.background = element_rect(fill = "#c8c8c8"),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text(hjust = 0.5, face = "bold")
   )
 


##year 2 never increased plot
#******************************************

 fi_pt_1_never <- data_fi_y2 %>% 
   filter(year_cen %in% c(0:1), inc_2_ever %in% (0:1)) %>%
   group_by(inc_2_ever, above_fed, year_cen) %>% 
     summarise(m = round(mean(FI_Rate, na.rm = T), 4)) %>%
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(inc_2_ever),
     group = inc_2_ever
   )) + geom_line(linewidth = 1.5) +
   facet_wrap( ~ above_fed) +
   scale_y_continuous(name = "Average Food Insecurity Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1),
                      labels = c(2010, 2011)) +
   scale_color_manual(
     name = "Treatment Status",
     values = c("#ffb345", "#c56df0"),
     labels = c("Never Increased Minimum Wage", "First Increased Minimum Wage in 2012")
   ) +
   ggtitle(
     "Food Insecurity Parallel Trends Assessment for\nStates that First Increased Minimum Wage in 2012 vs. Never Increased, Stratified by Prior Year's Minimum Wage"
   ) +
   theme_bw() +
   theme(
     strip.background = element_rect(fill = "#c8c8c8"),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text(hjust = 0.5, face = "bold")
   )
 
}
{
##year 3 increase Table
#******************************************

data_fi_y3 <- ses_mmg_st_finalupd %>% group_by(stabb) %>% 
  mutate(inc_3 = ifelse(any(A_1 == 0 & A_2 == 0 & A_3 > 0), 1, 
                        ifelse(any(A_1 == 0 & A_2== 0 & A_3 == 0), 0, NA)),
         inc_3_ever = ifelse(any(A_1 == 0 & A_2 == 0 & A_3 > 0), 1, 
                             ifelse(any(A_1 == 0 & A_2 == 0 & A_3 == 0 & 
                                   A_4 == 0 & A_5 == 0 & A_6 == 0 &
                                   A_7 == 0 & A_8 == 0), 0, NA)),
         above_fed = ifelse(any(year_cen ==2 & st_mw > 7.25), "Above 7.25", "7.25")) %>% 
  ungroup() 
        
  #SUMMARY TABLE   
  data_fi_y3 %>% filter(year_cen %in% c(0:2), inc_3 %in% (0:1)) %>% 
  group_by(inc_3, year_cen) %>% summarise(n = length(unique(stabb)),
    m= mean(FI_Rate, na.rm=T)) %>% as.data.frame() %>% View()

  #SUMMARY TABLE 2
  data_fi_y3  %>% 
  filter(year_cen %in% c(0:2), inc_3 %in% (0:1)) %>% 
  group_by(inc_3, above_fed, year_cen) %>% summarise(n = length(unique(stabb)),
    m= mean(FI_Rate, na.rm=T)) %>% as.data.frame() %>% View()


##year 3 not yet increase plot
#******************************************

 fi_pt_2_ny <- data_fi_y3 %>% 
   filter(year_cen %in% c(0:2), inc_3 %in% (0:1)) %>%
   group_by(inc_3, above_fed, year_cen) %>% 
     summarise(m = round(mean(FI_Rate, na.rm = T), 4)) %>%
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(inc_3),
     group = inc_3
   )) + geom_line(linewidth = 1.5) +
   facet_wrap( ~ above_fed) +
   scale_y_continuous(name = "Average Food Insecurity Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1, 2),
                      labels = c(2010, 2011, 2012)) +
   scale_color_manual(
     name = "First Increased Minimum Wage in 2013",
     values = c("#ffb345", "#c56df0"),
     labels = c("No", "Yes")
   ) +
   ggtitle(
     "Food Insecurity Parallel Trends Assessment for\nStates that First Increased Minimum Wage in 2013 vs. Had Not Yet Increased by 2013, Stratified by Prior Year's Minimum Wage"
   ) +
   theme_bw() +
   theme(
     strip.background = element_rect(fill = "#c8c8c8"),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text(hjust = 0.5, face = "bold")
   )
 


##year 3 never increased plot
#******************************************

 fi_pt_2_never <- data_fi_y3 %>% 
   filter(year_cen %in% c(0:2), inc_3_ever %in% (0:1)) %>%
   group_by(inc_3_ever, above_fed, year_cen) %>% 
     summarise(m = round(mean(FI_Rate, na.rm = T), 4)) %>%
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(inc_3_ever),
     group = inc_3_ever
   )) + geom_line(linewidth = 1.5) +
   facet_wrap( ~ above_fed) +
   scale_y_continuous(name = "Average Food Insecurity Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1, 2),
                      labels = c(2010, 2011, 2012)) +
   scale_color_manual(
     name = "Treatment Status",
     values = c("#ffb345", "#c56df0"),
     labels = c("Never Increased Minimum Wage", "First Increased Minimum Wage in 2013")
   ) +
   ggtitle(
     "Food Insecurity Parallel Trends Assessment for\nStates that First Increased Minimum Wage in 2013 vs. Never Increased, Stratified by Prior Year's Minimum Wage"
   ) +
   theme_bw() +
   theme(
     strip.background = element_rect(fill = "#c8c8c8"),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text(hjust = 0.5, face = "bold")
   )
 
}
{
##year 4 increase Table
#******************************************

data_fi_y4 <- ses_mmg_st_finalupd %>% group_by(stabb) %>% 
  mutate(inc_4 = ifelse(any(A_1 == 0 & A_2 == 0 & A_3 == 0 & A_4 > 1), 1, 
                        ifelse(any(A_1 == 0 & A_2== 0 & A_3 == 0 & A_4 == 1), 0, NA)),
         inc_4_ever = ifelse(any(A_1 == 0 & A_2 == 0 & A_3 == 0 & A_4 > 1), 1, 
                             ifelse(any(A_1 == 0 & A_2 == 0 & A_3 == 0 & 
                                   A_4 == 0 & A_5 == 0 & A_6 == 0 &
                                   A_7 == 0 & A_8 == 0), 0, NA)),
         above_fed = ifelse(any(year_cen ==3 & st_mw > 7.25), "Above 7.25", "7.25")) %>% 
  ungroup() 
        
  #SUMMARY TABLE   
  data_fi_y4 %>% filter(year_cen %in% c(0:3), inc_4 %in% (0:1)) %>% 
  group_by(inc_4, year_cen) %>% summarise(n = length(unique(stabb)),
    m= mean(FI_Rate, na.rm=T)) %>% as.data.frame() %>% View()

  #SUMMARY TABLE 2
  data_fi_y4  %>% 
  filter(year_cen %in% c(0:3), inc_4 %in% (0:1)) %>% 
  group_by(inc_4, above_fed, year_cen) %>% summarise(n = length(unique(stabb)),
    m= mean(FI_Rate, na.rm=T)) %>% as.data.frame() %>% View()


##year 4 not yet increase plot
#******************************************

 fi_pt_3_ny <- data_fi_y4 %>% 
   filter(year_cen %in% c(0:3), inc_4 %in% (0:1)) %>%
   group_by(inc_4, above_fed, year_cen) %>% 
     summarise(m = round(mean(FI_Rate, na.rm = T), 4)) %>%
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(inc_4),
     group = inc_4
   )) + geom_line(linewidth = 1.5) +
   facet_wrap( ~ above_fed) +
   scale_y_continuous(name = "Average Food Insecurity Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1, 2, 3),
                      labels = c(2010, 2011, 2012, 2013)) +
   scale_color_manual(
     name = "First Increased Minimum Wage in 2014",
     values = c("#ffb345", "#c56df0"),
     labels = c("No", "Yes")
   ) +
   ggtitle(
     "Food Insecurity Parallel Trends Assessment for\nStates that First Increased Minimum Wage in 2014 vs. Had Not Yet Increased by 2014, Stratified by Prior Year's Minimum Wage"
   ) +
   theme_bw() +
   theme(
     strip.background = element_rect(fill = "#c8c8c8"),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text(hjust = 0.5, face = "bold")
   )
 


##year  4 never increased plot
#******************************************

 fi_pt_3_never <- data_fi_y4 %>% 
   filter(year_cen %in% c(0:3), inc_4_ever %in% (0:1)) %>%
   group_by(inc_4_ever, above_fed, year_cen) %>% 
     summarise(m = round(mean(FI_Rate, na.rm = T), 4)) %>%
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(inc_4_ever),
     group = inc_4_ever
   )) + geom_line(linewidth = 1.5) +
   facet_wrap( ~ above_fed) +
   scale_y_continuous(name = "Average Food Insecurity Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1, 2, 3),
                      labels = c(2010, 2011, 2012, 2013)) +
   scale_color_manual(
     name = "Treatment Status",
     values = c("#ffb345", "#c56df0"),
     labels = c("Never Increased Minimum Wage", "First Increased Minimum Wage in 2014")
   ) +
   ggtitle(
     "Food Insecurity Parallel Trends Assessment for\nStates that First Increased Minimum Wage in 2014 vs. Never Increased, Stratified by Prior Year's Minimum Wage"
   ) +
   theme_bw() +
   theme(
     strip.background = element_rect(fill = "#c8c8c8"),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text(hjust = 0.5, face = "bold")
   )
 
}
{        ggsave(
          filename = "FI Rate Not Yet Treated 1 6.11.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = fi_pt_1_ny,
          dpi = 300,
          width = 15,
          height = 10)

        ggsave(
          filename = "FI Rate Not Yet Treated 2 6.11.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = fi_pt_2_ny,
          dpi = 300,
          width = 15,
          height = 10)

        ggsave(
          filename = "FI Rate Not Yet Treated 3 6.11.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = fi_pt_3_ny,
          dpi = 300,
          width = 15,
          height = 10)

        ggsave(
          filename = "FI Rate Never Treated 1 6.11.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = fi_pt_1_never,
          dpi = 300,
          width = 15,
          height = 10)

        ggsave(
          filename = "FI Rate Never Treated 2 6.11.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = fi_pt_2_never,
          dpi = 300,
          width = 15,
          height = 10)

        ggsave(
          filename = "FI Rate Never Treated 3 6.11.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = fi_pt_3_never,
          dpi = 300,
          width = 15,
          height = 10)
}
#POVERTY
{
##year 2 increase Table
#******************************************

data_pov_y2 <- ses_sub_pov_finaldf4 %>% group_by(stabb) %>% 
  mutate(inc_2 = ifelse(any(A_1 == 0 & A_2 > 0), 1, 
                        ifelse(any(A_1 == 0 & A_2== 0), 0, NA)),
         inc_2_ever = ifelse(any(A_1 == 0 & A_2 > 0), 1, 
                             ifelse(any(A_1 == 0 & A_2 == 0 & A_3 == 0 & 
                                   A_4 == 0 & A_5 == 0 & A_6 == 0 &
                                   A_7 == 0 & A_8 == 0), 0, NA)),
         above_fed = ifelse(any(year_cen ==1 & st_mw > 7.25), "Above 7.25", "7.25")) %>% 
  ungroup() 
        
  #SUMMARY TABLE   
  data_pov_y2 %>% filter(year_cen %in% c(0:1), inc_2 %in% (0:1)) %>% 
  group_by(inc_2, year_cen) %>% summarise(n = length(unique(stabb)),
    m= mean(pov, na.rm=T)) %>% as.data.frame() %>% View()

  #SUMMARY TABLE 2
  data_pov_y2  %>% 
  filter(year_cen %in% c(0:1), inc_2 %in% (0:1)) %>% 
  group_by(inc_2, above_fed, year_cen) %>% summarise(n = length(unique(stabb)),
    m= mean(pov, na.rm=T)) %>% as.data.frame() %>% View()


##year 2 not yet increase plot
#******************************************

 pov_pt_1_ny <- data_pov_y2 %>% 
   filter(year_cen %in% c(0:1), inc_2 %in% (0:1)) %>%
   group_by(inc_2, above_fed, year_cen) %>% 
     summarise(m = round(mean(pov, na.rm = T), 4)) %>%
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(inc_2),
     group = inc_2
   )) + geom_line(linewidth = 1.5) +
   facet_wrap( ~ above_fed) +
   scale_y_continuous(name = "Average Poverty Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1),
                      labels = c(2010, 2011)) +
   scale_color_manual(
     name = "First Increased Minimum Wage in 2012",
     values = c("#ffb345", "#c56df0"),
     labels = c("No", "Yes")
   ) +
   ggtitle(
     "Poverty Parallel Trends Assessment for\nStates that First Increased Minimum Wage in 2012 vs. Had Not Yet Increased by 2012, Stratified by Prior Year's Minimum Wage"
   ) +
   theme_bw() +
   theme(
     strip.background = element_rect(fill = "#c8c8c8"),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text(hjust = 0.5, face = "bold")
   )
 


##year 2 never increased plot
#******************************************

 pov_pt_1_never <- data_pov_y2 %>% 
   filter(year_cen %in% c(0:1), inc_2_ever %in% (0:1)) %>%
   group_by(inc_2_ever, above_fed, year_cen) %>% 
     summarise(m = round(mean(pov, na.rm = T), 4)) %>%
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(inc_2_ever),
     group = inc_2_ever
   )) + geom_line(linewidth = 1.5) +
   facet_wrap( ~ above_fed) +
   scale_y_continuous(name = "Average Poverty Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1),
                      labels = c(2010, 2011)) +
   scale_color_manual(
     name = "Treatment Status",
     values = c("#ffb345", "#c56df0"),
     labels = c("Never Increased Minimum Wage", "First Increased Minimum Wage in 2012")
   ) +
   ggtitle(
     "Poverty Parallel Trends Assessment for\nStates that First Increased Minimum Wage in 2012 vs. Never Increased, Stratified by Prior Year's Minimum Wage"
   ) +
   theme_bw() +
   theme(
     strip.background = element_rect(fill = "#c8c8c8"),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text(hjust = 0.5, face = "bold")
   )
 
}
{
##year 3 increase Table
#******************************************

data_pov_y3 <- ses_sub_pov_finaldf4 %>% group_by(stabb) %>% 
  mutate(inc_3 = ifelse(any(A_1 == 0 & A_2 == 0 & A_3 > 0), 1, 
                        ifelse(any(A_1 == 0 & A_2== 0 & A_3 == 0), 0, NA)),
         inc_3_ever = ifelse(any(A_1 == 0 & A_2 == 0 & A_3 > 0), 1, 
                             ifelse(any(A_1 == 0 & A_2 == 0 & A_3 == 0 & 
                                   A_4 == 0 & A_5 == 0 & A_6 == 0 &
                                   A_7 == 0 & A_8 == 0), 0, NA)),
         above_fed = ifelse(any(year_cen ==2 & st_mw > 7.25), "Above 7.25", "7.25")) %>% 
  ungroup() 
        
  #SUMMARY TABLE   
  data_pov_y3 %>% filter(year_cen %in% c(0:2), inc_3 %in% (0:1)) %>% 
  group_by(inc_3, year_cen) %>% summarise(n = length(unique(stabb)),
    m= mean(pov, na.rm=T)) %>% as.data.frame() %>% View()

  #SUMMARY TABLE 2
  data_pov_y3  %>% 
  filter(year_cen %in% c(0:2), inc_3 %in% (0:1)) %>% 
  group_by(inc_3, above_fed, year_cen) %>% summarise(n = length(unique(stabb)),
    m= mean(pov, na.rm=T)) %>% as.data.frame() %>% View()


##year 3 not yet increase plot
#******************************************

 pov_pt_2_ny <- data_pov_y3 %>% 
   filter(year_cen %in% c(0:2), inc_3 %in% (0:1)) %>%
   group_by(inc_3, above_fed, year_cen) %>% 
     summarise(m = round(mean(pov, na.rm = T), 4)) %>%
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(inc_3),
     group = inc_3
   )) + geom_line(linewidth = 1.5) +
   facet_wrap( ~ above_fed) +
   scale_y_continuous(name = "Average Poverty Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1, 2),
                      labels = c(2010, 2011, 2012)) +
   scale_color_manual(
     name = "First Increased Minimum Wage in 2013",
     values = c("#ffb345", "#c56df0"),
     labels = c("No", "Yes")
   ) +
   ggtitle(
     "Poverty Parallel Trends Assessment for\nStates that First Increased Minimum Wage in 2013 vs. Had Not Yet Increased by 2013, Stratified by Prior Year's Minimum Wage"
   ) +
   theme_bw() +
   theme(
     strip.background = element_rect(fill = "#c8c8c8"),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text(hjust = 0.5, face = "bold")
   )
 


##year 3 never increased plot
#******************************************

 pov_pt_2_never <- data_pov_y3 %>% 
   filter(year_cen %in% c(0:2), inc_3_ever %in% (0:1)) %>%
   group_by(inc_3_ever, above_fed, year_cen) %>% 
     summarise(m = round(mean(pov, na.rm = T), 4)) %>%
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(inc_3_ever),
     group = inc_3_ever
   )) + geom_line(linewidth = 1.5) +
   facet_wrap( ~ above_fed) +
   scale_y_continuous(name = "Average Poverty Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1, 2),
                      labels = c(2010, 2011, 2012)) +
   scale_color_manual(
     name = "Treatment Status",
     values = c("#ffb345", "#c56df0"),
     labels = c("Never Increased Minimum Wage", "First Increased Minimum Wage in 2013")
   ) +
   ggtitle(
     "Poverty Parallel Trends Assessment for\nStates that First Increased Minimum Wage in 2013 vs. Never Increased, Stratified by Prior Year's Minimum Wage"
   ) +
   theme_bw() +
   theme(
     strip.background = element_rect(fill = "#c8c8c8"),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text(hjust = 0.5, face = "bold")
   )
 
}
{
##year 4 increase Table
#******************************************

data_pov_y4 <- ses_sub_pov_finaldf4 %>% group_by(stabb) %>% 
  mutate(inc_4 = ifelse(any(A_1 == 0 & A_2 == 0 & A_3 == 0 & A_4 > 1), 1, 
                        ifelse(any(A_1 == 0 & A_2== 0 & A_3 == 0 & A_4 == 1), 0, NA)),
         inc_4_ever = ifelse(any(A_1 == 0 & A_2 == 0 & A_3 == 0 & A_4 > 1), 1, 
                             ifelse(any(A_1 == 0 & A_2 == 0 & A_3 == 0 & 
                                   A_4 == 0 & A_5 == 0 & A_6 == 0 &
                                   A_7 == 0 & A_8 == 0), 0, NA)),
         above_fed = ifelse(any(year_cen ==3 & st_mw > 7.25), "Above 7.25", "7.25")) %>% 
  ungroup() 
        
  #SUMMARY TABLE   
  data_pov_y4 %>% filter(year_cen %in% c(0:3), inc_4 %in% (0:1)) %>% 
  group_by(inc_4, year_cen) %>% summarise(n = length(unique(stabb)),
    m= mean(pov, na.rm=T)) %>% as.data.frame() %>% View()

  #SUMMARY TABLE 2
  data_pov_y4  %>% 
  filter(year_cen %in% c(0:3), inc_4 %in% (0:1)) %>% 
  group_by(inc_4, above_fed, year_cen) %>% summarise(n = length(unique(stabb)),
    m= mean(pov, na.rm=T)) %>% as.data.frame() %>% View()


##year 4 not yet increase plot
#******************************************

 pov_pt_3_ny <- data_pov_y4 %>% 
   filter(year_cen %in% c(0:3), inc_4 %in% (0:1)) %>%
   group_by(inc_4, above_fed, year_cen) %>% 
     summarise(m = round(mean(pov, na.rm = T), 4)) %>%
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(inc_4),
     group = inc_4
   )) + geom_line(linewidth = 1.5) +
   facet_wrap( ~ above_fed) +
   scale_y_continuous(name = "Average Poverty Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1, 2, 3),
                      labels = c(2010, 2011, 2012, 2013)) +
   scale_color_manual(
     name = "First Increased Minimum Wage in 2014",
     values = c("#ffb345", "#c56df0"),
     labels = c("No", "Yes")
   ) +
   ggtitle(
     "Poverty Parallel Trends Assessment for\nStates that First Increased Minimum Wage in 2014 vs. Had Not Yet Increased by 2014, Stratified by Prior Year's Minimum Wage"
   ) +
   theme_bw() +
   theme(
     strip.background = element_rect(fill = "#c8c8c8"),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text(hjust = 0.5, face = "bold")
   )
 


##year  4 never increased plot
#******************************************

 pov_pt_3_never <- data_pov_y4 %>% 
   filter(year_cen %in% c(0:3), inc_4_ever %in% (0:1)) %>%
   group_by(inc_4_ever, above_fed, year_cen) %>% 
     summarise(m = round(mean(pov, na.rm = T), 4)) %>%
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(inc_4_ever),
     group = inc_4_ever
   )) + geom_line(linewidth = 1.5) +
   facet_wrap( ~ above_fed) +
   scale_y_continuous(name = "Average Poverty Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1, 2, 3),
                      labels = c(2010, 2011, 2012, 2013)) +
   scale_color_manual(
     name = "Treatment Status",
     values = c("#ffb345", "#c56df0"),
     labels = c("Never Increased Minimum Wage", "First Increased Minimum Wage in 2014")
   ) +
   ggtitle(
     "Poverty Parallel Trends Assessment for\nStates that First Increased Minimum Wage in 2014 vs. Never Increased, Stratified by Prior Year's Minimum Wage"
   ) +
   theme_bw() +
   theme(
     strip.background = element_rect(fill = "#c8c8c8"),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text(hjust = 0.5, face = "bold")
   )
 
}

        ggsave(
          filename = "Poverty Rate Not Yet Treated 1 6.11.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = pov_pt_1_ny,
          dpi = 300,
          width = 15,
          height = 10)

        ggsave(
          filename = "Poverty Rate Not Yet Treated 2 6.11.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = pov_pt_2_ny,
          dpi = 300,
          width = 15,
          height = 10)

        ggsave(
          filename = "Poverty Rate Not Yet Treated 3 6.11.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = pov_pt_3_ny,
          dpi = 300,
          width = 15,
          height = 10)

        ggsave(
          filename = "Poverty Rate Never Treated 1 6.11.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = pov_pt_1_never,
          dpi = 300,
          width = 15,
          height = 10)

        ggsave(
          filename = "Poverty Rate Never Treated 2 6.11.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = pov_pt_2_never,
          dpi = 300,
          width = 15,
          height = 10)

        ggsave(
          filename = "Poverty Rate Never Treated 3 6.11.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = pov_pt_3_never,
          dpi = 300,
          width = 15,
          height = 10)

#UNEMPLOYMENT
{
##year 2 increase Table
#******************************************

data_unemp_y2 <- ses_sub_unemp_finaldf4 %>% group_by(stabb) %>% 
  mutate(inc_2 = ifelse(any(A_1 == 0 & A_2 > 0), 1, 
                        ifelse(any(A_1 == 0 & A_2== 0), 0, NA)),
         inc_2_ever = ifelse(any(A_1 == 0 & A_2 > 0), 1, 
                             ifelse(any(A_1 == 0 & A_2 == 0 & A_3 == 0 & 
                                   A_4 == 0 & A_5 == 0 & A_6 == 0 &
                                   A_7 == 0 & A_8 == 0), 0, NA)),
         above_fed = ifelse(any(year_cen ==1 & st_mw > 7.25), "Above 7.25", "7.25")) %>% 
  ungroup() 
        
  #SUMMARY TABLE   
  data_unemp_y2 %>% filter(year_cen %in% c(0:1), inc_2 %in% (0:1)) %>% 
  group_by(inc_2, year_cen) %>% summarise(n = length(unique(stabb)),
    m= mean(unemp, na.rm=T)) %>% as.data.frame() %>% View()

  #SUMMARY TABLE 2
  data_unemp_y2  %>% 
  filter(year_cen %in% c(0:1), inc_2 %in% (0:1)) %>% 
  group_by(inc_2, above_fed, year_cen) %>% summarise(n = length(unique(stabb)),
    m= mean(unemp, na.rm=T)) %>% as.data.frame() %>% View()


##year 2 not yet increase plot
#******************************************

 unemp_pt_1_ny <- data_unemp_y2 %>% 
   filter(year_cen %in% c(0:1), inc_2 %in% (0:1)) %>%
   group_by(inc_2, above_fed, year_cen) %>% 
     summarise(m = round(mean(unemp, na.rm = T), 4)) %>%
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(inc_2),
     group = inc_2
   )) + geom_line(linewidth = 1.5) +
   facet_wrap( ~ above_fed) +
   scale_y_continuous(name = "Average Unemployment Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1),
                      labels = c(2010, 2011)) +
   scale_color_manual(
     name = "First Increased Minimum Wage in 2012",
     values = c("#ffb345", "#c56df0"),
     labels = c("No", "Yes")
   ) +
   ggtitle(
     "Unemployment Parallel Trends Assessment for\nStates that First Increased Minimum Wage in 2012 vs. Had Not Yet Increased by 2012, Stratified by Prior Year's Minimum Wage"
   ) +
   theme_bw() +
   theme(
     strip.background = element_rect(fill = "#c8c8c8"),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text(hjust = 0.5, face = "bold")
   )
 


##year 2 never increased plot
#******************************************

 unemp_pt_1_never <- data_unemp_y2 %>% 
   filter(year_cen %in% c(0:1), inc_2_ever %in% (0:1)) %>%
   group_by(inc_2_ever, above_fed, year_cen) %>% 
     summarise(m = round(mean(unemp, na.rm = T), 4)) %>%
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(inc_2_ever),
     group = inc_2_ever
   )) + geom_line(linewidth = 1.5) +
   facet_wrap( ~ above_fed) +
   scale_y_continuous(name = "Average Unemployment Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1),
                      labels = c(2010, 2011)) +
   scale_color_manual(
     name = "Treatment Status",
     values = c("#ffb345", "#c56df0"),
     labels = c("Never Increased Minimum Wage", "First Increased Minimum Wage in 2012")
   ) +
   ggtitle(
     "Unemployment Parallel Trends Assessment for\nStates that First Increased Minimum Wage in 2012 vs. Never Increased, Stratified by Prior Year's Minimum Wage"
   ) +
   theme_bw() +
   theme(
     strip.background = element_rect(fill = "#c8c8c8"),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text(hjust = 0.5, face = "bold")
   )
 
}
{
##year 3 increase Table
#******************************************

data_unemp_y3 <- ses_sub_unemp_finaldf4 %>% group_by(stabb) %>% 
  mutate(inc_3 = ifelse(any(A_1 == 0 & A_2 == 0 & A_3 > 0), 1, 
                        ifelse(any(A_1 == 0 & A_2== 0 & A_3 == 0), 0, NA)),
         inc_3_ever = ifelse(any(A_1 == 0 & A_2 == 0 & A_3 > 0), 1, 
                             ifelse(any(A_1 == 0 & A_2 == 0 & A_3 == 0 & 
                                   A_4 == 0 & A_5 == 0 & A_6 == 0 &
                                   A_7 == 0 & A_8 == 0), 0, NA)),
         above_fed = ifelse(any(year_cen ==2 & st_mw > 7.25), "Above 7.25", "7.25")) %>% 
  ungroup() 
        
  #SUMMARY TABLE   
  data_unemp_y3 %>% filter(year_cen %in% c(0:2), inc_3 %in% (0:1)) %>% 
  group_by(inc_3, year_cen) %>% summarise(n = length(unique(stabb)),
    m= mean(unemp, na.rm=T)) %>% as.data.frame() %>% View()

  #SUMMARY TABLE 2
  data_unemp_y3  %>% 
  filter(year_cen %in% c(0:2), inc_3 %in% (0:1)) %>% 
  group_by(inc_3, above_fed, year_cen) %>% summarise(n = length(unique(stabb)),
    m= mean(unemp, na.rm=T)) %>% as.data.frame() %>% View()


##year 3 not yet increase plot
#******************************************

 unemp_pt_2_ny <- data_unemp_y3 %>% 
   filter(year_cen %in% c(0:2), inc_3 %in% (0:1)) %>%
   group_by(inc_3, above_fed, year_cen) %>% 
     summarise(m = round(mean(unemp, na.rm = T), 4)) %>%
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(inc_3),
     group = inc_3
   )) + geom_line(linewidth = 1.5) +
   facet_wrap( ~ above_fed) +
   scale_y_continuous(name = "Average Unemployment Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1, 2),
                      labels = c(2010, 2011, 2012)) +
   scale_color_manual(
     name = "First Increased Minimum Wage in 2013",
     values = c("#ffb345", "#c56df0"),
     labels = c("No", "Yes")
   ) +
   ggtitle(
     "Unemployment Parallel Trends Assessment for\nStates that First Increased Minimum Wage in 2013 vs. Had Not Yet Increased by 2013, Stratified by Prior Year's Minimum Wage"
   ) +
   theme_bw() +
   theme(
     strip.background = element_rect(fill = "#c8c8c8"),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text(hjust = 0.5, face = "bold")
   )
 


##year 3 never increased plot
#******************************************

 unemp_pt_2_never <- data_unemp_y3 %>% 
   filter(year_cen %in% c(0:2), inc_3_ever %in% (0:1)) %>%
   group_by(inc_3_ever, above_fed, year_cen) %>% 
     summarise(m = round(mean(unemp, na.rm = T), 4)) %>%
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(inc_3_ever),
     group = inc_3_ever
   )) + geom_line(linewidth = 1.5) +
   facet_wrap( ~ above_fed) +
   scale_y_continuous(name = "Average Unemployment Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1, 2),
                      labels = c(2010, 2011, 2012)) +
   scale_color_manual(
     name = "Treatment Status",
     values = c("#ffb345", "#c56df0"),
     labels = c("Never Increased Minimum Wage", "First Increased Minimum Wage in 2013")
   ) +
   ggtitle(
     "Unemployment Parallel Trends Assessment for\nStates that First Increased Minimum Wage in 2013 vs. Never Increased, Stratified by Prior Year's Minimum Wage"
   ) +
   theme_bw() +
   theme(
     strip.background = element_rect(fill = "#c8c8c8"),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text(hjust = 0.5, face = "bold")
   )
 
}
{
##year 4 increase Table
#******************************************

data_unemp_y4 <- ses_sub_unemp_finaldf4 %>% group_by(stabb) %>% 
  mutate(inc_4 = ifelse(any(A_1 == 0 & A_2 == 0 & A_3 == 0 & A_4 > 1), 1, 
                        ifelse(any(A_1 == 0 & A_2== 0 & A_3 == 0 & A_4 == 1), 0, NA)),
         inc_4_ever = ifelse(any(A_1 == 0 & A_2 == 0 & A_3 == 0 & A_4 > 1), 1, 
                             ifelse(any(A_1 == 0 & A_2 == 0 & A_3 == 0 & 
                                   A_4 == 0 & A_5 == 0 & A_6 == 0 &
                                   A_7 == 0 & A_8 == 0), 0, NA)),
         above_fed = ifelse(any(year_cen ==3 & st_mw > 7.25), "Above 7.25", "7.25")) %>% 
  ungroup() 
        
  #SUMMARY TABLE   
  data_unemp_y4 %>% filter(year_cen %in% c(0:3), inc_4 %in% (0:1)) %>% 
  group_by(inc_4, year_cen) %>% summarise(n = length(unique(stabb)),
    m= mean(unemp, na.rm=T)) %>% as.data.frame() %>% View()

  #SUMMARY TABLE 2
  data_unemp_y4  %>% 
  filter(year_cen %in% c(0:3), inc_4 %in% (0:1)) %>% 
  group_by(inc_4, above_fed, year_cen) %>% summarise(n = length(unique(stabb)),
    m= mean(unemp, na.rm=T)) %>% as.data.frame() %>% View()


##year 4 not yet increase plot
#******************************************

 unemp_pt_3_ny <- data_unemp_y4 %>% 
   filter(year_cen %in% c(0:3), inc_4 %in% (0:1)) %>%
   group_by(inc_4, above_fed, year_cen) %>% 
     summarise(m = round(mean(unemp, na.rm = T), 4)) %>%
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(inc_4),
     group = inc_4
   )) + geom_line(linewidth = 1.5) +
   facet_wrap( ~ above_fed) +
   scale_y_continuous(name = "Average Unemployment Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1, 2, 3),
                      labels = c(2010, 2011, 2012, 2013)) +
   scale_color_manual(
     name = "First Increased Minimum Wage in 2014",
     values = c("#ffb345", "#c56df0"),
     labels = c("No", "Yes")
   ) +
   ggtitle(
     "Unemployment Parallel Trends Assessment for\nStates that First Increased Minimum Wage in 2014 vs. Had Not Yet Increased by 2014, Stratified by Prior Year's Minimum Wage"
   ) +
   theme_bw() +
   theme(
     strip.background = element_rect(fill = "#c8c8c8"),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text(hjust = 0.5, face = "bold")
   )
 


##year  4 never increased plot
#******************************************

 unemp_pt_3_never <- data_unemp_y4 %>% 
   filter(year_cen %in% c(0:3), inc_4_ever %in% (0:1)) %>%
   group_by(inc_4_ever, above_fed, year_cen) %>% 
     summarise(m = round(mean(unemp, na.rm = T), 4)) %>%
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(inc_4_ever),
     group = inc_4_ever
   )) + geom_line(linewidth = 1.5) +
   facet_wrap( ~ above_fed) +
   scale_y_continuous(name = "Average Unemployment Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1, 2, 3),
                      labels = c(2010, 2011, 2012, 2013)) +
   scale_color_manual(
     name = "Treatment Status",
     values = c("#ffb345", "#c56df0"),
     labels = c("Never Increased Minimum Wage", "First Increased Minimum Wage in 2014")
   ) +
   ggtitle(
     "Unemployment Parallel Trends Assessment for\nStates that First Increased Minimum Wage in 2014 vs. Never Increased, Stratified by Prior Year's Minimum Wage"
   ) +
   theme_bw() +
   theme(
     strip.background = element_rect(fill = "#c8c8c8"),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text(hjust = 0.5, face = "bold")
   )
 
}

        ggsave(
          filename = "Unemployment Rate Not Yet Treated 1 6.11.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = unemp_pt_1_ny,
          dpi = 300,
          width = 15,
          height = 10)

        ggsave(
          filename = "Unemployment Rate Not Yet Treated 2 6.11.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = unemp_pt_2_ny,
          dpi = 300,
          width = 15,
          height = 10)

        ggsave(
          filename = "Unemployment Rate Not Yet Treated 3 6.11.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = unemp_pt_3_ny,
          dpi = 300,
          width = 15,
          height = 10)

        ggsave(
          filename = "Unemployment Rate Never Treated 1 6.11.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = unemp_pt_1_never,
          dpi = 300,
          width = 15,
          height = 10)

        ggsave(
          filename = "Unemployment Rate Never Treated 2 6.11.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = unemp_pt_2_never,
          dpi = 300,
          width = 15,
          height = 10)

        ggsave(
          filename = "Unemployment Rate Never Treated 3 6.11.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = unemp_pt_3_never,
          dpi = 300,
          width = 15,
          height = 10)


# FIGURES NOT YET TREATED -------------------------------------------------

year2_fi_nyt_data <- data_fi_y2 %>% 
   filter(year_cen %in% c(0:1), inc_2 %in% (0:1)) %>%
   group_by(inc_2, above_fed, year_cen) %>% 
     summarise(m = round(mean(FI_Rate, na.rm = T), 4)) %>% 
  mutate(year = "Increase\nin 2012") %>% rename(increase = inc_2)

year3_fi_nyt_data <- data_fi_y3 %>% 
   filter(year_cen %in% c(0:2), inc_3 %in% (0:1)) %>%
   group_by(inc_3, above_fed, year_cen) %>% 
     summarise(m = round(mean(FI_Rate, na.rm = T), 4)) %>% 
  mutate(year = "Increase\nin 2013") %>% rename(increase = inc_3)

year4_fi_nyt_data <- data_fi_y4 %>% 
   filter(year_cen %in% c(0:3), inc_4 %in% (0:1)) %>%
   group_by(inc_4, above_fed, year_cen) %>% 
     summarise(m = round(mean(FI_Rate, na.rm = T), 4)) %>% 
  mutate(year = "Increase\nin 2014") %>% rename(increase = inc_4)

fi_nyt_data <- rbind(year2_fi_nyt_data, year3_fi_nyt_data, year4_fi_nyt_data)
fi_nyt_data <- fi_nyt_data %>% mutate(Outcome = "Food Insecurity")

year2_pov_nyt_data <- data_pov_y2 %>% 
   filter(year_cen %in% c(0:1), inc_2 %in% (0:1)) %>%
   group_by(inc_2, above_fed, year_cen) %>% 
     summarise(m = round(mean(pov, na.rm = T), 4)) %>% 
  mutate(year = "Increase\nin 2012") %>% rename(increase = inc_2)

year3_pov_nyt_data <- data_pov_y3 %>% 
   filter(year_cen %in% c(0:2), inc_3 %in% (0:1)) %>%
   group_by(inc_3, above_fed, year_cen) %>% 
     summarise(m = round(mean(pov, na.rm = T), 4)) %>% 
  mutate(year = "Increase\nin 2013") %>% rename(increase = inc_3)

year4_pov_nyt_data <- data_pov_y4 %>% 
   filter(year_cen %in% c(0:3), inc_4 %in% (0:1)) %>%
   group_by(inc_4, above_fed, year_cen) %>% 
     summarise(m = round(mean(pov, na.rm = T), 4)) %>% 
  mutate(year = "Increase\nin 2014") %>% rename(increase = inc_4)

pov_nyt_data <- rbind(year2_pov_nyt_data, year3_pov_nyt_data, year4_pov_nyt_data)
pov_nyt_data <- pov_nyt_data %>% mutate(Outcome = "Poverty")

year2_unemp_nyt_data <- data_unemp_y2 %>% 
   filter(year_cen %in% c(0:1), inc_2 %in% (0:1)) %>%
   group_by(inc_2, above_fed, year_cen) %>% 
     summarise(m = round(mean(unemp, na.rm = T), 4)) %>% 
  mutate(year = "Increase\nin 2012") %>% rename(increase = inc_2)

year3_unemp_nyt_data <- data_unemp_y3 %>% 
   filter(year_cen %in% c(0:2), inc_3 %in% (0:1)) %>%
   group_by(inc_3, above_fed, year_cen) %>% 
     summarise(m = round(mean(unemp, na.rm = T), 4)) %>% 
  mutate(year = "Increase\nin 2013") %>% rename(increase = inc_3)

year4_unemp_nyt_data <- data_unemp_y4 %>% 
   filter(year_cen %in% c(0:3), inc_4 %in% (0:1)) %>%
   group_by(inc_4, above_fed, year_cen) %>% 
     summarise(m = round(mean(unemp, na.rm = T), 4)) %>% 
  mutate(year = "Increase\nin 2014") %>% rename(increase = inc_4)

unemp_nyt_data <- rbind(year2_unemp_nyt_data, year3_unemp_nyt_data, year4_unemp_nyt_data)
unemp_nyt_data <- unemp_nyt_data %>% mutate(Outcome = "Unemployment")

nyt_all_data <- rbind(fi_nyt_data, pov_nyt_data, unemp_nyt_data)

pt_nyt_fi <- nyt_all_data %>% filter(Outcome == "Food Insecurity") %>% 
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(increase),
     group = increase
   )) + 
  geom_line(linewidth = 1) +
   facet_grid(year~above_fed) +
   scale_y_continuous(name = "Average Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1, 2, 3),
                      labels = c(2010, 2011, 2012, 2013)) +
   scale_color_manual(
     name = "First Increased Minimum Wage",
     values = c("#ffb345", "#c56df0"),
     labels = c("No", "Yes")
   ) +
   theme_bw() +
   theme(
     strip.background = element_blank(),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text(face = "bold")
   ) + ggtitle("A. Food Insecurity")

pt_nyt_pov <- nyt_all_data %>% filter(Outcome == "Poverty") %>% 
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(increase),
     group = increase
   )) + 
  geom_line(linewidth = 1) +
   facet_grid(year~above_fed) +
   scale_y_continuous(name = "Average Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1, 2, 3),
                      labels = c(2010, 2011, 2012, 2013)) +
   scale_color_manual(
     name = "First Increased Minimum Wage",
     values = c("#ffb345", "#c56df0"),
     labels = c("No", "Yes")
   ) +
   theme_bw() +
   theme(
     strip.background = element_blank(),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text(face = "bold")
   ) + ggtitle("B. Poverty")
 
 pt_nyt_unemp <- nyt_all_data %>% filter(Outcome == "Unemployment") %>% 
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(increase),
     group = increase
   )) + 
  geom_line(linewidth = 1) +
   facet_grid(year~above_fed) +
   scale_y_continuous(name = "Average Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1, 2, 3),
                      labels = c(2010, 2011, 2012, 2013)) +
   scale_color_manual(
     name = "First Increased Minimum Wage",
     values = c("#ffb345", "#c56df0"),
     labels = c("No", "Yes")
   ) +
   theme_bw() +
   theme(
     strip.background =element_blank(),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text( face = "bold")
   )+ggtitle("C. Unemployment")



# With shared legend
library(ggpubr)
combined_plot_nyt <- ggarrange(pt_nyt_fi, pt_nyt_pov, pt_nyt_unemp, 
                          ncol = 3, nrow = 1,
                          common.legend = TRUE, 
                          # labels = c("A. Food Insecurity", "B. Poverty", "C. Unemployment"),
                          # hjust = -0.1,  # Center the labels
                          # vjust = -0.05,  # Position above plots
                          # font.label = list(size = 12, face = "bold"),
                          legend = "bottom")
 

        ggsave(
          filename = "Combined Plot Not Yet Treated 8.27.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = combined_plot_nyt,
          dpi = 300,
          width = 20,
          height = 10)

        
# FIGURES NEVER TREATED -------------------------------------------------

year2_fi_never_data <- data_fi_y2 %>% 
   filter(year_cen %in% c(0:1), inc_2_ever %in% (0:1)) %>%
   group_by(inc_2_ever, above_fed, year_cen) %>% 
     summarise(m = round(mean(FI_Rate, na.rm = T), 4)) %>% 
  mutate(year = "Increase\nin 2012") %>% rename(increase = inc_2_ever)

year3_fi_never_data <- data_fi_y3 %>% 
   filter(year_cen %in% c(0:2), inc_3_ever %in% (0:1)) %>%
   group_by(inc_3_ever, above_fed, year_cen) %>% 
     summarise(m = round(mean(FI_Rate, na.rm = T), 4)) %>% 
  mutate(year = "Increase\nin 2013") %>% rename(increase = inc_3_ever)

year4_fi_never_data <- data_fi_y4 %>% 
   filter(year_cen %in% c(0:3), inc_4_ever %in% (0:1)) %>%
   group_by(inc_4_ever, above_fed, year_cen) %>% 
     summarise(m = round(mean(FI_Rate, na.rm = T), 4)) %>% 
  mutate(year = "Increase\nin 2014") %>% rename(increase = inc_4_ever)

fi_never_data <- rbind(year2_fi_never_data, year3_fi_never_data, year4_fi_never_data)
fi_never_data <- fi_never_data %>% mutate(Outcome = "Food Insecurity")

year2_pov_never_data <- data_pov_y2 %>% 
   filter(year_cen %in% c(0:1), inc_2_ever %in% (0:1)) %>%
   group_by(inc_2_ever, above_fed, year_cen) %>% 
     summarise(m = round(mean(pov, na.rm = T), 4)) %>% 
  mutate(year = "Increase\nin 2012") %>% rename(increase = inc_2_ever)

year3_pov_never_data <- data_pov_y3 %>% 
   filter(year_cen %in% c(0:2), inc_3_ever %in% (0:1)) %>%
   group_by(inc_3_ever, above_fed, year_cen) %>% 
     summarise(m = round(mean(pov, na.rm = T), 4)) %>% 
  mutate(year = "Increase\nin 2013") %>% rename(increase = inc_3_ever)

year4_pov_never_data <- data_pov_y4 %>% 
   filter(year_cen %in% c(0:3), inc_4_ever %in% (0:1)) %>%
   group_by(inc_4_ever, above_fed, year_cen) %>% 
     summarise(m = round(mean(pov, na.rm = T), 4)) %>% 
  mutate(year = "Increase\nin 2014") %>% rename(increase = inc_4_ever)

pov_never_data <- rbind(year2_pov_never_data, year3_pov_never_data, year4_pov_never_data)
pov_never_data <- pov_never_data %>% mutate(Outcome = "Poverty")

year2_unemp_never_data <- data_unemp_y2 %>% 
   filter(year_cen %in% c(0:1), inc_2_ever %in% (0:1)) %>%
   group_by(inc_2_ever, above_fed, year_cen) %>% 
     summarise(m = round(mean(unemp, na.rm = T), 4)) %>% 
  mutate(year = "Increase\nin 2012") %>% rename(increase = inc_2_ever)

year3_unemp_never_data <- data_unemp_y3 %>% 
   filter(year_cen %in% c(0:2), inc_3_ever %in% (0:1)) %>%
   group_by(inc_3_ever, above_fed, year_cen) %>% 
     summarise(m = round(mean(unemp, na.rm = T), 4)) %>% 
  mutate(year = "Increase\nin 2013") %>% rename(increase = inc_3_ever)

year4_unemp_never_data <- data_unemp_y4 %>% 
   filter(year_cen %in% c(0:3), inc_4_ever %in% (0:1)) %>%
   group_by(inc_4_ever, above_fed, year_cen) %>% 
     summarise(m = round(mean(unemp, na.rm = T), 4)) %>% 
  mutate(year = "Increase\nin 2014") %>% rename(increase = inc_4_ever)

unemp_never_data <- rbind(year2_unemp_never_data, year3_unemp_never_data, year4_unemp_never_data)
unemp_never_data <- unemp_never_data %>% mutate(Outcome = "Unemployment")

nyt_all_data <- rbind(fi_never_data, pov_never_data, unemp_never_data)

pt_never_fi <- nyt_all_data %>% filter(Outcome == "Food Insecurity") %>% 
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(increase),
     group = increase
   )) + 
  geom_line(linewidth = 1) +
   facet_grid(year~above_fed) +
   scale_y_continuous(name = "Average Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1, 2, 3),
                      labels = c(2010, 2011, 2012, 2013)) +
   scale_color_manual(
     name = "First Increased Minimum Wage",
     values = c("#ffb345", "#c56df0"),
     labels = c("No", "Yes")
   ) +
   theme_bw() +
   theme(
     strip.background = element_rect(fill = "#c8c8c8"),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text(face = "bold")
   ) + ggtitle("A. Food Insecurity")

pt_never_pov <- nyt_all_data %>% filter(Outcome == "Poverty") %>% 
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(increase),
     group = increase
   )) + 
  geom_line(linewidth = 1) +
   facet_grid(year~above_fed) +
   scale_y_continuous(name = "Average Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1, 2, 3),
                      labels = c(2010, 2011, 2012, 2013)) +
   scale_color_manual(
     name = "First Increased Minimum Wage",
     values = c("#ffb345", "#c56df0"),
     labels = c("No", "Yes")
   ) +
   theme_bw() +
   theme(
     strip.background = element_rect(fill = "#c8c8c8"),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text(face = "bold")
   ) + ggtitle("B. Poverty")
 
 pt_never_unemp <- nyt_all_data %>% filter(Outcome == "Unemployment") %>% 
   ggplot(., aes(
     x = year_cen,
     y = m,
     color = factor(increase),
     group = increase
   )) + 
  geom_line(linewidth = 1) +
   facet_grid(year~above_fed) +
   scale_y_continuous(name = "Average Rate (%)") +
   scale_x_continuous(name = "Year",
                      breaks = c(0, 1, 2, 3),
                      labels = c(2010, 2011, 2012, 2013)) +
   scale_color_manual(
     name = "First Increased Minimum Wage",
     values = c("#ffb345", "#c56df0"),
     labels = c("No", "Yes")
   ) +
   theme_bw() +
   theme(
     strip.background = element_rect(fill = "#c8c8c8"),
     strip.text = element_text(face = "bold"),
     axis.title = element_text(face = "bold"),
     plot.title = element_text( face = "bold")
   )+ggtitle("C. Unemployment")


# With shared legend
library(ggpubr)
combined_plot_never <- ggarrange(pt_never_fi, pt_never_pov, pt_never_unemp, 
                          ncol = 3, nrow = 1,
                          common.legend = TRUE, 
                          # labels = c("A. Food Insecurity", "B. Poverty", "C. Unemployment"),
                          # hjust = -0.1,  # Center the labels
                          # vjust = -0.05,  # Position above plots
                          # font.label = list(size = 12, face = "bold"),
                          legend = "bottom")
 

        ggsave(
          filename = "Combined Plot Never Treated 6.11.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = combined_plot_never,
          dpi = 300,
          width = 20,
          height = 10)

        

# FIGURES 3YR ESTIMATES ---------------------------------------------------

#FI
#strata_lte_fi

fi_ltestrata_plot <- strata_lte_fi %>% 
  ggplot(., aes(x = lag_stmw_val, y = est, group = year)) +
  geom_point(aes(y = est, x = lag_stmw_val), size = 1) +
  geom_errorbar(aes(ymin = lower_ci, ymax = upper_ci, group = year),
                                   width = 0.1, alpha = 0.5) +
  facet_grid(cols = vars(year))+
  ggtitle("Impact of $1.00 Minimum Wage Increase on Food Insecurity Rates by Prior Year's Minimum Wage,\nEstimates and 95% CIs Stratified by Years Post Increase") +
  scale_x_continuous("Prior Minimum Wage") + 
  scale_y_continuous ("Effect") +
  geom_hline(yintercept = 0, linetype = 2, color = "red", linewidth = 0.5) +
                    theme_bw()+
                    theme(strip.background =element_blank(),
                          strip.text = element_text(face = "bold"),
                          # panel.grid.major = element_blank(),
                          # panel.grid.minor = element_blank(),
                          axis.title = element_text(face = "bold"),
                          plot.title = element_text(hjust = 0.5, face = "bold")) 

        
#Poverty
#strata_lte_pov

pov_ltestrata_plot <- strata_lte_pov %>% 
  ggplot(., aes(x = lag_stmw_val, y = est, group = year)) +
  geom_point(aes(y = est, x = lag_stmw_val), size = 1) +
  geom_errorbar(aes(ymin = lower_ci, ymax = upper_ci, group = year),
                                   width = 0.1, alpha = 0.5) +
  facet_grid(cols = vars(year))+
  ggtitle("Impact of $1.00 Minimum Wage Increase on Poverty Rates by Prior Year's Minimum Wage,\nEstimates and 95% CIs Stratified by Years Post Increase") +
  scale_x_continuous("Prior Minimum Wage") + 
  scale_y_continuous ("Effect") +
  geom_hline(yintercept = 0, linetype = 2, color = "red", linewidth = 0.5) +
                    theme_bw()+
                    theme(strip.background =element_blank(),
                          strip.text = element_text(face = "bold"),
                          # panel.grid.major = element_blank(),
                          # panel.grid.minor = element_blank(),
                          axis.title = element_text(face = "bold"),
                          plot.title = element_text(hjust = 0.5, face = "bold")) 

        
#Unemployment
#strata_lte_unemp

unemp_ltestrata_plot <- strata_lte_unemp %>% 
  ggplot(., aes(x = lag_stmw_val, y = est, group = year)) +
  geom_point(aes(y = est, x = lag_stmw_val), size = 1) +
  geom_errorbar(aes(ymin = lower_ci, ymax = upper_ci, group = year),
                                   width = 0.1, alpha = 0.5) +
  facet_grid(cols = vars(year))+
  ggtitle("Impact of $1.00 Minimum Wage Increase on Unemployment Rates by Prior Year's Minimum Wage,\nEstimates and 95% CIs Stratified by Years Post Increase") +
  scale_x_continuous("Prior Minimum Wage") + 
  scale_y_continuous ("Effect") +
  geom_hline(yintercept = 0, linetype = 2, color = "red", linewidth = 0.5) +
                    theme_bw()+
                    theme(strip.background =element_blank(),
                          strip.text = element_text(face = "bold"),
                          # panel.grid.major = element_blank(),
                          # panel.grid.minor = element_blank(),
                          axis.title = element_text(face = "bold"),
                          plot.title = element_text(hjust = 0.5, face = "bold")) 

        
#Combined
strata_lte_fi <- strata_lte_fi %>% mutate(Outcome = "Food Insecurity")
strata_lte_pov <- strata_lte_pov %>% mutate(Outcome = "Poverty")
strata_lte_unemp <- strata_lte_unemp %>% mutate(Outcome = "Unemployment")

strata_lte_all <- rbind(strata_lte_fi, strata_lte_pov, strata_lte_unemp)

all_ltestrata_plot <- strata_lte_all %>% 
  ggplot(., aes(x = lag_stmw_val, y = est, group = year)) +
  geom_point(aes(y = est, x = lag_stmw_val), size = 1) +
  geom_errorbar(aes(ymin = lower_ci, ymax = upper_ci, group = year),
                                   width = 0.1, alpha = 0.5) +
  facet_grid(cols = vars(year), rows = vars(Outcome))+
  ggtitle("Impact of $1.00 Minimum Wage Increase on Outcome Rates by Prior Year's Minimum Wage,\nEstimates and 95% CIs Stratified by Years Post Increase") +
  scale_x_continuous("Prior Minimum Wage") + 
  scale_y_continuous ("Effect") +
  geom_hline(yintercept = 0, linetype = 2, color = "red", linewidth = 0.5) +
                    theme_bw()+
                    theme(strip.background =element_blank(),
                          strip.text = element_text(face = "bold", size = 18),
                          # panel.grid.major = element_blank(),
                          # panel.grid.minor = element_blank(),
                        axis.title = element_text(face = "bold", size = 18),
                        axis.text = element_text(size = 18),
                        plot.title = element_text(hjust = 0.5, face = "bold", size = 20)) 

        ggsave(
          filename = "Strata LTE All Plot 8.26.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = all_ltestrata_plot,
          dpi = 300,
          width = 20,
          height = 15)


# CHARACTERIZATION OF DATA ------------------------------------------------
ses_sub_pov_finaldf4 %>% filter(year == 2010) %>% group_by(st_mw) %>% summarise(n = length(unique(stabb))) %>% colSums()

increases_py <- ses_sub_pov_finaldf4 %>% 
  mutate(inc = ifelse(st_mw_change > 0, "Yes", "No"),
         inc = factor(inc, levels = c("No", "Yes"))) %>%
  group_by(year, inc) %>% summarise(n = length(unique(stabb))) 


increases_py %>% filter(year>2010 & inc == "Yes") %>% pull(n) %>% summary()
increases_py %>% filter(year>2010 & inc == "Yes") %>% pull(n) %>% sd()

increases_py2 <- ses_sub_pov_finaldf4 %>% 
  mutate(inc = ifelse(st_mw_change > 0, "Yes", "No")) %>% 
           filter(year>2010 & inc == "Yes") %>% 
           select(stabb, year, st_mw_change) %>% distinct() 

increases_py2 %>% pull(st_mw_change) %>% summary()
increases_py2 %>% pull(st_mw_change) %>% sd()

characterization <- increases_py %>% filter(year > 2010) %>% 
ggplot(., aes(x = year, y = n, group = inc, fill = inc)) +
geom_bar(stat = "identity")+
   scale_fill_manual(
     name = "Increased the\nMinimum Wage",
     values = c("#ffb345", "#c56df0"),
     labels = c("No", "Yes")
   ) +
   scale_y_continuous(name = "Number of States (Including DC)") +
   scale_x_continuous(name = "Year",
                      breaks = seq(2011,2018,1)) +
   theme_bw() +
  ggtitle("Number of Minimum Wage Increases Among 50 States including DC")+
   theme(
     axis.title = element_text(face = "bold", size = 18),
     plot.title = element_text(face = "bold", size = 20, hjust = 0.5),
                             axis.text = element_text(size = 18),
                        legend.text = element_text(size = 16),
                        legend.title = element_text(size = 18))

        ggsave(
          filename = "Characterizing Data 8.27.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = characterization,
          dpi = 300,
          width = 20,
          height = 10)

#multiple increases
multi_increase_plot <- ses_sub_pov_finaldf4 %>% 
  select(stabb, year, st_mw_change) %>% filter(year>2010) %>% 
  mutate(inc = ifelse(st_mw_change > 0, 1, 0)) %>%
  pivot_wider(., id_cols = "stabb", 
              names_from="year", values_from = "inc") %>% 
   mutate(total_incs = rowSums(across(where(is.numeric)))) %>% 
  group_by(total_incs) %>% summarise(n = n()) %>% 
  
  ggplot(., aes(x = total_incs, y = n)) +
geom_bar(stat = "identity", fill = "#FF6445")+
   scale_y_continuous(name = "Number of States (including D.C)") +
   scale_x_continuous(name = "Number of Minimum Wage Increases During the Study Period",breaks = seq(0,8,1)) +
   theme_bw() +
  ggtitle("Number of States Including D.C. with a\nGiven Number of Minimum Wage Increases During the Study Period")+
   theme(
     axis.title = element_text(face = "bold", size = 18),
     plot.title = element_text(face = "bold", size = 20, hjust = 0.5),
                             axis.text = element_text(size = 18),
                        legend.text = element_text(size = 16),
                        legend.title = element_text(size = 18))

        ggsave(
          filename = "Characterizing Data Multi Increase Plot 9.9.25.png",
          path = "/Users/meghanashamsunder/Library/CloudStorage/Dropbox/Mac (2)/RESEARCH/TIME VARYING METHODS/Minimum Wage",
          plot = multi_increase_plot,
          dpi = 300,
          width = 20,
          height = 10)



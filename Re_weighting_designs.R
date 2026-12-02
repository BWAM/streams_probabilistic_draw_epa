#this is code that re-weighted the 24-25 stream probabilistic draw - there are notes about 
#how to change it for the 26-27 draw since that one has no strata
library(arrow)
library(dplyr)

plan <- readxl::read_excel("C:/Users/kareynol/OneDrive - New York State Office of Information Technology Services/MAS - Probability Surveys/2024-2025/2024/prob_draw_24_25.xlsx")
#plan<-readxl::read_excel("C:/Users/kareynol/OneDrive - New York State Office of Information Technology Services/MAS - Probability Surveys/2026-2027/prob_draw_26_27_final_no_strata_KAR_notes_selection.xlsx")


plan_short<-plan |> 
  select(siteID,SITE_CODE = site_id,siteuse,final_lat,final_long,PERM_ID,stratum,caty,wgt,FCODE,site_name,EvalStatus,eval_notes) |> 
  filter(!EvalStatus %in% "NN") #don't need the "not needed" sites from teh evaluation, these were not evaluated for the pull

#bring in the site info from teh parquet file

# Directories
obt_result_dir <- file.path(
  "L:",
  "DOW",
  "BWAM Share",
  "data",
  "parquet",
  "analytical_table_store",
  "obt_result.parquet"
)
#merge with existing site information
sites <- open_dataset(obt_result_dir) |> 
  filter(WATERBODY_TYPE %in% "river_stream", # 2.1
         between(EVENT_DATETIME, # 2.2
                 left = lubridate::ymd("2024-01-01"),
                 right = lubridate::ymd("2025-12-31"))) |> #just 24 and 25 sites
  select(SITE_CODE,
         EVENT_ID,
         EVENT_DATETIME,
         WATERBODY_NAME) |> 
  distinct() |> 
  collect()

merged_sites<-left_join(plan_short,
                        sites,
                        by = "SITE_CODE")

merged_sites<-merged_sites |> 
  select(SITE_CODE,site_name,EVENT_ID,everything())

missing<-merged_sites |> 
  select(SITE_CODE,EVENT_ID,final_lat,final_long, siteuse,EvalStatus,eval_notes) |> 
  filter(EvalStatus %in% "TS",
         is.na(EVENT_ID)) |> 
  mutate(long_lat = paste(final_long,", ",final_lat,sep = ""))

#site_corrections

merged_sites_corrected<-merged_sites |> 
  mutate(SITE_CODE = case_match(SITE_CODE,
                                "11-GORD-T01_1.8"~"11-GORN_T01-1.8",
                                "08-EDIC_T01-1.0" ~ "08-EDIC_T01-1.3",
                                "12-SAGE_T03-1.0" ~ "12-SAGE_T03-0.9",
                                "05-GOOD_T01-0.1"~"05-GOOD-2.3",
                                "05-BEEC-0.6"~"05-BEEM-0.6",
                                "13-GRAC-3.9"~"13-GRAC-3.1",
                                "10-SAMN-21.1"~"10-SAMN-17.1",
                                "11-BIRB-2.3"~"11-BIRB-0.1",
                                "03-SAGE-1.2" ~ "0.3-SAGE-1.8",
                                "10-CLEB-1.6" ~ "10-CLEB-1.4",
                                "01-CHAU-3.9" ~ "01-CHAU-3.8",
                                "03-SALM-3.9" ~ "03-SALM-5.2",
                                "01-ELLI_T11-0.9"~ "01-ELLI-31.3",
                                "10-SARA_T20-0.1" ~ "	10-SARA_T20-0.6",
                                .default = SITE_CODE)) |> 
  mutate(EvalStatus = case_match(SITE_CODE,
                                 #dry, check that these are TS or not
                                 "03-ONTL_T145-5.0" ~ "DS",#dry site
                                 "10-REAB_T14-0.4" ~ "DS",
                                 "03-CART_T10-0.5"~ "DS",
                                 "01-BUFC_T47-0.9"~ "DS",
                                 "03-BARA_T02-0.1"~ "DS",
                                 "12-OTSN-7.5"~ "DS",
                                 "10-HALB_T04-0.2"~ "DS",
                                 "07-REDC_T03-4.3"~ "DS",
                                 "03-BEFC-1.8"~ "DS",
                                 "07-MUDC_T12-0.1"~ "DS",
                                 "07-SCON-6.7" ~ "PB",#on tribal land
                                 "03-HOPK_T01-1.0"~ "DS",
                                 "03-NIMI_T09-2.8"~ "DS",
                                 "02-CHAL_T29-0.1"~ "DS",
                                 .default = EvalStatus))
#waiting on 2025 data for the rest of the eventIDs - 
#but i used the SEI surveys to correct the sites based on Charlie's notes as of 3/9/2026

#reweigh the sites actually used in the survey

#create a use vector for if it was used or not
used_site<-function(df){   
  df<-df %>% 
    mutate(use=case_when(EvalStatus %in% c("TS") ~TRUE, #this is a notation for "target sample"
                         TRUE~FALSE))
} #if it was dry note that and do not use the TS - ONLY use TS if we sampled it

#create the true/false column needed to adjust the weights
prob_1<-used_site(merged_sites_corrected)

#create function to adjust the weights
adjust_weight<-function(df,stratum_number){
  n = stratum_number #this is to make the list for each stratum - can be changed if you dont like using lists
  #for the 26-27 one you dont need to do this part, just do datalist = 1
  datalist = list()
  # or pre-allocate for slightly more efficiency
  datalist = vector("list", length = n) #for the next time it will be n of the categories
  
  framesize_x<-df %>% 
    group_by(stratum) %>%
    #group_by(caty) |> #for the next cycle - we'll summarize just by category - this was a change to the 2026-2027 pull.
    dplyr::summarise(n=sum(wgt)) #this should be the sum of each category - this is a sum to teh statewide frame - not by strata
  #need to filter by stratum and then adjust by stratum
  #for (i in framesize_x$stratum)
    for (i in framesize_x$caty){#for 26-27{
    print(i)
    df2<-df |> 
      #filter(caty %in% i)#for 26-27
      filter(stratum %in% i)
    
    
    wgt<-df2$wgt
    wgtcat<-df2$caty
    
    sites<-df2$use
    
    framesize_y<-framesize_x |> 
      #filter(caty %in% i) #for 26-27
      filter(stratum %in% i) #change this for the next cycle - if you're stratified use that, if not use the caty #
    
    x1<-framesize_y$stratum #we'll change this to caty for 26-27
    #x1<-framesize_y$caty #for 26-27
    
    x2<-framesize_y$n
    framesize<-setNames(x2,x1)
    
    x<-spsurvey::adjwgt(wgt,wgtcat = NULL,framesize,sites) #wgtcat = NULL for this one since we didnt do categories but we DID do stratum
    
    df_adj<-cbind(df2,x) 
    df_adj<-df_adj |> select(wgt, final_weight = x, PERM_ID,caty,stratum,everything())
    datalist[[i]] <- df_adj # add it to your list
  }
  
  big_data = do.call(rbind, datalist)
}

prob_1_adjusted<-adjust_weight(prob_1,4) #this is the adjusted weights based on if the site was used - this does not look at parameter by parameter
#prob_1_adjusted<-adjust_weight(prob_1,1) #for 26-27


final_site_list<-prob_1_adjusted |> 
  filter(EvalStatus %in% "TS") |> 
  distinct()


write.csv(final_site_list,"outputs/c24_25_sites_weights.csv")
#write.csv(final_site_list,"outputs/c26_27_sites_weights.csv")


# re-weight by parameter --------------------------------------------------


#merge with existing site information
prob_data <- open_dataset(obt_result_dir) |> 
  filter(SITE_CODE %in% final_site_list$SITE_CODE, # 2.1
         between(EVENT_DATETIME, # 2.2
                 left = lubridate::ymd("2024-01-01"),
                 right = lubridate::ymd("2025-12-31"))) |> #just 24 and 25 sites
  select(SITE_CODE,
         EVENT_ID,
         EVENT_DATETIME,
         WATERBODY_NAME,
         PARAMETER_NAME,
         FRACTION,
         UNIT,
         RESULT_VALUE,
         RESULT_QUALIFIER) |> 
  distinct() |> 
  collect()

range(prob_data$EVENT_DATETIME)

#create parameter_unit combo column

prob_data<-prob_data |> 
  mutate(parameter_full = paste(PARAMETER_NAME,"_", UNIT,sep = "")) #consider maybe putting this into the function? 


adjust_weight_by_parameter<-function(df, parameter,original_plan_df){
  
  df<-df |> 
    dplyr::filter(parameter_full %in% parameter) #this needs to be in the plan df 
  #filter the dataframe with chemical data to the parameter of interest,
  
  #adjust the TS's for what we have based on the original design - so we're marking what was used/existing in the new dataframe filtered to parameter based on the original design weights (already adjusted for dry sites)
  
  df_sites<-df |> 
    select(SITE_CODE) |> 
    distinct() |> 
    mutate(exist_for_parameter = TRUE)
  
  original_plan_df<-original_plan_df |> 
    dplyr::rename(old_weights = final_weight) # change the existing weight to the "old" weights, so we can still see them
  
  difference <- left_join(original_plan_df,
                          df_sites,
                          by = "SITE_CODE")
  
  difference<-difference |> 
    mutate(use = case_when(
      is.na(exist_for_parameter) ~ FALSE,
      TRUE~exist_for_parameter))
  
  final<-adjust_weight(difference,4)
  
}



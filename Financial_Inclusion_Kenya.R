library(dplyr)
library(haven)

#Step 1: Calculate the Average Population of RIFT Valley Counties
Only_RIFT_Valley_Raw_Population <- X2019_Kenya_population_and_Housing_Census_Population_households_density_by_county %>%
  filter(`RIFT Valley`== 1) %>% 
summarise(
  Average_Population_County_RFV = mean(Total)
)
#Step 2: Calculate Average Population of 3 counties
Population_3_Counties <- Only_RIFT_Valley_Raw_Population %>% 
  summarise(
    Probable_Pop_3_counties = Average_Population_County_RFV*3
  )
#Step 3: Proportion of Rural Population in RIFT Valley
Prop_Rural_Pop <- Incl_Rural_Pop %>%
filter(`RIFT Valley` == 1) %>% 
mutate(Proportion = `Rural Population`/ Total) %>%
  summarise(
    Avg_Prop_Rural_Pop = mean(Proportion)
  )
  
  str(Incl_Rural_Pop)
#Step 4: Deriving eligible Rural Population
  Eligible_Rural_Pop <- Population_3_Counties %>% 
  mutate(Avg_Rural_Pop = Probable_Pop_3_counties*0.796807) 

#Step 5: Mobile Phone using Rural Population
  Filter_2 <- Eligible_Rural_Pop %>% 
    mutate(Mobile_Pop = Avg_Rural_Pop*0.405)
  
#Step 6: Using national average of Non-Mobile Money users with phones (potential eligible population)
  Eligible_Pop <- Filter_2 %>%
    mutate(Mobile_money_Pop = Mobile_Pop*0.23)
  
#Step 7: Out of the eligible Rural Population (Step 4) how many are marginalised? 
Marginal_Rural_Pop <- Eligible_Pop %>%
  mutate(Overall_poor_marginal_HHS = Avg_Rural_Pop*0.429)

#Step 8: Out of the final eligible population (Stepn 6), how many could be marginalised? 
Marginal_Eligible_Pop <- Marginal_Rural_Pop %>%
  mutate(Probable_Marginal_Pop = Mobile_money_Pop*0.429)

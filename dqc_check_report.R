library(dplyr)
library(kableExtra)
library(stringr)
library(urltools)
#MUST BE DONE IN 4.1.3... WHY?
##Read dataset
#export the data quality checks from the resolve issues page, no filters
export <- read.csv("exports/PreFITIndexAndContactCRFs_DataResolutionDashboard_2025-09-08_0906.csv")

#all empty queries are the ones with changes, we can consider them solved at the moment.
export <- export %>% 
  mutate(Current.Query.Status = case_when(
    Current.Query.Status == '' ~ "CLOSED",
    TRUE ~ Current.Query.Status
  ))

#total queries closed
export_closed <- export %>% 
  filter(Current.Query.Status == "CLOSED" | Current.Query.Status == 'VERIFIED')
#by site
export_closed_moz <- export_closed %>% 
  filter(Data.Access.Group == "Mozambique")
export_closed_sa <- export_closed %>% 
  filter(Data.Access.Group == "South Africa")
export_closed_ug <- export_closed %>% 
  filter(Data.Access.Group == "Uganda")


#total queries open:
export_open <- export %>% 
  filter(Current.Query.Status == "OPEN")
#by site:
export_open_moz <- export_open %>% 
  filter(Data.Access.Group == "Mozambique")
export_open_sa <- export_open %>% 
  filter(Data.Access.Group == "South Africa")
export_open_ug <- export_open %>% 
  filter(Data.Access.Group == "Uganda")

#sum of closed and open:

export_total <- export
export_total_moz <- export_total %>% 
  filter(Data.Access.Group == "Mozambique")
export_total_sa <- export_total %>% 
  filter(Data.Access.Group == "South Africa")
export_total_ug <- export_total %>% 
  filter(Data.Access.Group == "Uganda")

#at the moment this is enough..

#dqc table
dqc_table <- data.frame("Site" = character(0), "Pending" = numeric(0), "Closed" = numeric(0), "Completion Rate" = character(0))

#total
dqc_table[nrow(dqc_table)+1,] <- c('Total',
                                   nrow(export_open),
                                   nrow(export_closed),
                                   paste0(round(nrow(export_closed)/nrow(export_total) * 100,1), " %")
)

#moz
dqc_table[nrow(dqc_table)+1,] <- c('Mozambique',
                                   nrow(export_open_moz),
                                   nrow(export_closed_moz),
                                   paste0(round(nrow(export_closed_moz)/nrow(export_total_moz) * 100,1), " %")
)

#South Africa
dqc_table[nrow(dqc_table)+1,] <- c('South Africa',
                                   nrow(export_open_sa),
                                   nrow(export_closed_sa),
                                   paste0(round(nrow(export_closed_sa)/nrow(export_total_sa) * 100,1), " %")
)

#Uganda
dqc_table[nrow(dqc_table)+1,] <- c('Uganda',
                                   nrow(export_open_ug),
                                   nrow(export_closed_ug),
                                   paste0(round(nrow(export_closed_ug)/nrow(export_total_ug) * 100,1), " %")
)


#do a list of queries here for them to check:
#filter the export_open and reorganize columns to clean:
export_open_clean <- export_open %>% 
  select(Record..Sorted.by.DAG.,Data.Access.Group,Event,Data.Quality.Rule,Field,User.Assigned,Days.Open) %>% 
  rename(Participant_ID = Record..Sorted.by.DAG.,
         Site = Data.Access.Group,
         Data_Quality_Rule= Data.Quality.Rule)

#redcap link:

redcap_cism_link <- 'https://redcap.manhica.net/redcap_v14.5.30/DataEntry/record_home.php?pid=344&arm='

gotoredcapurl <- function(x,y){
  url <-param_set(urls=y, key = "id", value = x)
  paste0(url)
}

## Add links ##
#First remove the #3 or derivatives from the ID:
export_open_clean$Participant_ID <-sub(" .*", "",export_open_clean$Participant_ID)

# export_open_clean <- export_open_clean %>%
#   rowwise() %>% 
#   mutate(
#     Participant_ID = case_when(
#       str_detect(Event,"INDEX") ~ paste0("[",Participant_ID,"]","(",gotoredcapurl(Participant_ID, paste0(redcap_cism_link,"1")),")"),
#       str_detect(Event,"CONTACTS")~ paste0("[",Participant_ID,"]","(",gotoredcapurl(Participant_ID, paste0(redcap_cism_link,"2")),")"),
#       TRUE ~ "https://example.com/default"
#     )
#   )


# export_open_clean <- export_open_clean %>%
#   rowwise() %>% 
#   mutate(
#     Participant_ID = case_when(
#       str_detect(Event,"INDEX") ~ paste0('<a href="',gotoredcapurl(Participant_ID, paste0(redcap_cism_link,"1")),'">',Participant_ID),
#       str_detect(Event,"CONTACTS")~ paste0('<a href="',gotoredcapurl(Participant_ID, paste0(redcap_cism_link,"2")),'">',Participant_ID),
#       TRUE ~ "https://example.com/default"
#     )
#   )

#ok, now separate by site and remove the site column;
export_open_clean_moz <- export_open_clean %>% 
  filter(Site=='Mozambique') %>% 
  select(-Site)

export_open_clean_ug <- export_open_clean %>% 
  filter(Site=='Uganda') %>% 
  select(-Site)

export_open_clean_su <- export_open_clean %>% 
  filter(Site=='South Africa') %>% 
  select(-Site)

#want to know the different rules that are pending: table
export_open_table <- as.data.frame(export_open$Data.Quality.Rule)

export_open_table<- export_open %>%
  count(Data.Quality.Rule) %>%
  arrange(desc(n))
#add "customized query" to the ones are missing:
export_open_table <- export_open_table %>% 
  mutate(Data.Quality.Rule=case_when(
    Data.Quality.Rule=='' ~ "Customized queries",
    TRUE ~ Data.Quality.Rule
  ))

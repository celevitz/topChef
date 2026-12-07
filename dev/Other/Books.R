## Carly Levitz
## Written: March 31, 2024
## Updated: December 6, 2026
## Combine info about books with the chefs' first season
## Note: you'll need to download the book data as CSV, not Excel

library(tidyverse)

rm(list=ls())
directory <- "/Users/carlylevitz/Documents/Data/topChef/"

# Air date
epi <- read.csv(paste0(directory,"Top Chef - Episode information.csv"))
epi <- epi %>%
  group_by(series,season,seasonNumber) %>%
  filter(episode == min(episode,na.rm=T)) %>%
  mutate(yearofairdate=as.numeric(substr(airDate,1,4))) %>%
  select(series,season,seasonNumber,yearofairdate)

chefs <- read.csv(paste0(directory,"Top Chef - Chef details.csv"))
  # First time they were on
    chefs <- chefs %>%
      group_by(name,series) %>%
      summarise(seasonNumber=min(seasonNumber,na.rm=T)) %>%
      # Drop Bryan V from US Masters; he was on US first
      filter(!(name == "Bryan Voltaggio" & series == "US Masters")) %>%
      # Claudette changed her name, so need to update this to reflect that
      mutate(name = ifelse(name %in% "Claudette Zepeda Wilkins"
                           ,"Claudette Zepeda",name)) %>%
      # bring on year of their season
      full_join(epi)

# Book data
bookdata <- read.csv(paste0(directory,"Top Chef - Books.csv"))

  books <- bookdata %>%
    left_join(chefs %>%
                rename(Chef=name)) %>%
    # was it before or after TC
    mutate(timing=ifelse(yearofairdate<=Year
                         ,"After Top Chef","Before Top Chef")
           ,series = ifelse(is.na(series),"-",series)
           ,seasonNumber = ifelse(is.na(seasonNumber),"-",seasonNumber)
           ,season = ifelse(is.na(season),"-",season)
           ,yearofairdate = ifelse(is.na(yearofairdate),"-",yearofairdate)
           ,timing = ifelse(is.na(timing),"-",timing))

  write.csv(books %>%
              select(!c(series,yearofairdate))
            ,paste0(directory,"Top Chef - Books with season data.csv")
            ,row.names=FALSE)

##############################################################################
## Book Analysis
##############################################################################
usbooks <- books %>%
    filter(Series == "US") %>%
    # for now, considering Kristen as a contestant
    mutate(Role = ifelse(Chef %in% c("Padma Lakshmi","Gail Simmons","Katie Lee"
                                     ,"Tom Colicchio"),"Judge","Contestant"))



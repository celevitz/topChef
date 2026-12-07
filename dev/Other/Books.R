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
library(ggplot2)
  usbooks <- books %>%
    filter(Series == "US") %>%
    # for now, considering Kristen as a contestant
    mutate(Role = ifelse(Chef %in% c("Padma Lakshmi","Gail Simmons","Katie Lee"
                                     ,"Tom Colicchio"),"Judge","Contestant"))

## How many books per year?
  usbooksbyyear <- usbooks %>%
    group_by(Role,Year) %>%
    summarise(`Number of books`=n()) %>%
    # for the purpose of labels, need to create different y values
    ungroup() %>% group_by(Year) %>%
    mutate(N=sum(`Number of books`)
           ,label.y = ifelse(Role == "Judge",`Number of books`-.5
                            ,N-.5)) %>%
    ungroup()

  ggplot(data=usbooksbyyear,aes(x=Year,y=`Number of books`,fill=Role)) +
    geom_bar(stat="identity",color="white") +
    geom_text(aes(y=label.y,label=`Number of books`),check_overlap = F) +
    scale_y_continuous(breaks = seq(0, 11, by = 1)) +
    scale_x_continuous(breaks = seq(1998, 2026,by=2)) + xlab("") +
    scale_fill_manual("Role", values = c("Contestant" = "orange"
                                           , "Judge" = "gray"))+
    labs(title="Number of cookbooks and memoirs by Top Chef contestants and Judges"
         ,caption = "Kristen Kish is counted as a contestant. Data collected by Carly Levitz.\nFind full list of books at Top Chef Reference: https://public.tableau.com/app/profile/carly.levitz/viz/TopChefReference/Tableofcontents") +
    theme(plot.caption = element_text(face = "italic",hjust=0)
          ,plot.caption.position = "plot"
          ,plot.title = element_text(size=16,hjust=.5)
          ,plot.title.position = "plot"
          ,axis.line = element_line(color="black")
          ,axis.ticks = element_line(color="black")
          ,axis.text=element_text(color="black",size=12)
          ,plot.background = element_blank()
          ,panel.background = element_blank())

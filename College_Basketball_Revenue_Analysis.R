#Loading in Packages.

library(readr)
library(dplyr)
library(ggplot2)
library(stringr)
library(kableExtra)

#Loading in the data set.

tuesdata <- tidytuesdayR::tt_load(2022, week = 13)

sports <- tuesdata$sports

conferences <- read_csv("cbb18.csv")

#Standardizing data to merge into one data set.

conferences <- mutate(conferences, institution_name = TEAM)

sports <- sports |> 
  mutate(institution_name = institution_name |> 
           str_replace("University", "") |> 
           str_replace("State", "St.") |> 
           str_replace("The", " ") |> 
           str_replace("of", " ") |> 
           str_replace("-Main Campus", " "))

Basketball <- filter(sports, sports == "Basketball",
              classification_code == 1 | classification_code == 2 | classification_code == 3,
              year == 2018)

Basketball <- Basketball |> mutate(institution_name = str_trim(str_to_lower(institution_name)))

conferences <- conferences |> mutate(institution_name = str_trim(str_to_lower(institution_name)))

#Merging data into one object.

sports2 <- left_join(Basketball, conferences, by = "institution_name")

sports3 <- mutate(sports2, PC = CONF)

sports3 <- sports3 |> 
  filter(!is.na(CONF)) |>
  mutate(PC = str_replace(PC, "B10|BE|B12|SEC|ACC|P12", "PC")) |>
  mutate(PC = ifelse(PC == "PC", PC, "MM")) |>
  select(institution_name, classification_name, rev_men, sports, CONF, G, W, PC)

#Figure 1. highlighting revenue disparity across mens college basketball 
#conference types in 2018.

ggplot(sports3) +
  geom_boxplot(aes(x = rev_men, y = PC,
                   fill = PC)) +
  scale_x_continuous(labels = scales::label_dollar()) +
  labs(title = "Box Plots Showing Revenue Disparity Between Power Conferences and Mid-Majors", 
       x = "Total Revenue From Mens D1 Basketball",
       y = "Conference Type",
       fill = "Conference Type") +
  theme_classic() +
  scale_fill_hue(labels = c("Mid-Majors", "Power Conferences")) 

#Figure 2. highlighting total wins in 2018 compared to revenue by 
#mens college basketball conference type.

ggplot(sports3, aes(x = rev_men, 
                     y = W,
                    color = PC)) +
  geom_point() +
  scale_x_continuous(labels = scales::label_dollar()) +
  labs(title = "Scatterplot Showing D1 Basketball teams Total Revenue Compared to Total Wins in 2018", 
       x = "Total Revenue From Mens D1 Basketball",
       y = "Amount of Wins in 2018", 
       color = "Conference Type") +
  theme_bw() +
  scale_color_hue(labels = c("Mid-Majors", "Power Conferences")) 

#Revenue summary by mens college basketball conference type in 2018.

bball_sum <- reframe(sports3,
                       "Average Revenue" = mean(rev_men),
                       "Minimum Revenue" = min(rev_men),
                       "Maximum Revenue" = max(rev_men),
                     "Average Wins in 2018" = mean(W),
                       .by = PC) |>
  mutate(PC = recode(PC, "PC" = "Power Conferences", "MM" = "Mid-Majors")) |>
  rename("Conference Type" = PC)

kbl(bball_sum) |>
  kable_classic()  
  
  
  
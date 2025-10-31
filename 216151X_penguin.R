library(palmerpenguins)
library(ggplot2)
library(dplyr)
library(writexl)
library(knitr)
library(psych)

head(penguins,5)    #give head of 5
tail(penguins,5)    #give tail of 5
summary(penguins)   #give summary
describe(penguins)  #give description

write_xlsx(penguins,"olddata.xlsx")#original data set will be saved in your computer as a excel file 

di_species <- penguins %>%
  distinct(species)
cat("Distinct species:\n")
print(di_species)#print categories of species

di_islands <- penguins %>%
  distinct(island)
cat("Distinct islands:\n")
print(di_islands)#print categories of islands

di_sex <- penguins %>%
  distinct(sex)
cat("Distinct gender:\n")
print(di_sex)#print categories of sex

di_time <- penguins %>%
  distinct(year)
cat("Distinct years:\n")
print(di_time)#print time of analysis


selected_data1<-select(filter(penguins,sex=="male"),species,bill_length_mm,bill_depth_mm,flipper_length_mm,body_mass_g)
title <- "Penguin Data for Male Penguins"
cat(paste("---------", title,"--------","\n\n"))
kable(selected_data1, format = "markdown")#print selected male penguin data

selected_data2<-select(filter(penguins,sex=="female"),species,bill_length_mm,bill_depth_mm,flipper_length_mm,body_mass_g)
title <- "Penguin Data for Female Penguins"
cat(paste("---------", title,"--------","\n\n"))
kable(selected_data2, format = "markdown")#print selected female penguin data

newpenguin <- penguins %>%
  mutate(
    bill_length_cm = bill_length_mm / 10,
    bill_depth_cm = bill_depth_mm / 10,
    flipper_length_cm = flipper_length_mm / 10,
    body_mass_kg = body_mass_g / 1000
  ) %>%
  rename(gender = sex) %>%
  select(-bill_length_mm, -bill_depth_mm, -flipper_length_mm, -body_mass_g)#remove old columns

newpenguin<-newpenguin%>%
  arrange(desc(year))%>%#arrange desc order of the year
  mutate(bill_length_to_depth = (bill_length_cm / bill_depth_cm))%>% #calculate the ratio of bill length and bill depth
  mutate(weigth_condition = ifelse(body_mass_kg %in% c(4, 6), "over weigth", "normal weight"))#create new column as weight_contrition

newpenguin

write_xlsx(newpenguin,"newdata.xlsx")
#The transformed data set will be saved in your computer as a excel file
summary(newpenguin)

summary_stats <- newpenguin %>%
  summarize(
    mean_bill_length_to_depth = mean(bill_length_to_depth, na.rm = TRUE),
    median_bill_length_to_depth = median(bill_length_to_depth, na.rm = TRUE),
    min_bill_length_to_depth = min(bill_length_to_depth, na.rm = TRUE),
    max_bill_length_to_depth = max(bill_length_to_depth, na.rm = TRUE)
  )
#missing values have been removed
print(summary_stats)

grouped_penguins <- newpenguin %>%
  group_by(island)
mean_bill_length_by_island <- grouped_penguins %>%
  summarize(mean_bill_length = mean(bill_length_cm, na.rm = TRUE))
print("Mean bill length by island")
print(mean_bill_length_by_island)#county wise comparison of bill length

grouped_penguins <- newpenguin %>%
  group_by(species)
mean_bill_length_by_species <- grouped_penguins %>%
  summarize(mean_bill_length = mean(bill_length_cm, na.rm = TRUE))
print("Mean bill length by species")
print(mean_bill_length_by_species)#specie wise comparison of bill length

grouped_penguins <- newpenguin %>%
  group_by(gender)
mean_bill_length_by_gender <- grouped_penguins %>%
  summarize(mean_bill_length = mean(bill_length_cm, na.rm = TRUE))
print("Mean bill length by gender\n")
print(mean_bill_length_by_gender)#gender wise comparison of bill length

#summary of penguins
penguin_summary <- newpenguin %>%
  summarise(
    N = n(),
    no_of_females = sum(gender == "female", na.rm = TRUE),
    no_of_males = sum(gender == "male", na.rm = TRUE),
    no_of_Adelie = sum(species == "Adelie", na.rm = TRUE),
    no_of_Gentoo = sum(species == "Gentoo", na.rm = TRUE),
    no_of_Chinstrap = sum(species == "Chinstrap", na.rm = TRUE),
    no_of_Torgersen = sum(island == "Torgersen", na.rm = TRUE),
    no_of_Biscoe = sum(island == "Biscoe", na.rm = TRUE),
    no_of_Dream = sum(island == "Dream", na.rm = TRUE)
  )
print(penguin_summary)

#visual Representations
count(newpenguin, species, island) %>%
  ggplot(aes(x = island, y = n, fill = species)) +
  geom_bar(stat = "identity", position = "dodge") +
  ggtitle("Dodge Bar chart of species by their country")

count(newpenguin, species, gender) %>%
  ggplot(aes(x =species , y = n, fill = gender)) +
  geom_bar(stat = "identity", position = "dodge") +
  ggtitle("Dodge Bar chart of species by their gender")

my_palette <- c("Male" = "blue", "Female" = "pink")
ggplot(data=newpenguin,mapping=aes(x=newpenguin$body_mass_kg,
                                    y=newpenguin$flipper_length_cm,
                                    color=gender))+
  geom_point()+
  guides(color=guide_legend(override.aes = list(size=4)))










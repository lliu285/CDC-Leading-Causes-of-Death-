# Name: Lucia Liu
# Grade: Freshman
# Major: Computational Biology

library(dplyr)
library(ggplot2)

deaths <- read.csv("/Users/lucialiu/Downloads/leading_causes_of_death.csv")

# After loading the dataset, make sure to remove ALL CAUSES and UNITED STATES from the rows
deaths_filtered <- deaths %>% filter(State != "United States", Cause.Name != "All causes")
deaths_filtered <- deaths_filtered %>% mutate(Deaths = as.numeric(gsub(",", "", Deaths))) # convert deaths to numbers and remove commas
View(deaths_filtered)

# Question 1a: In 2011, what was the total number of deaths in California?
CA_2011_deaths <- deaths_filtered %>% 
  filter(Year == 2011, State == 'California') %>% 
  summarize(total_deaths = sum(Deaths)) %>% 
  pull(total_deaths)
print(CA_2011_deaths)

# Question 1b: In addition, which cause of death had the highest number of deaths?
deaths_by_cause <- deaths_filtered %>% 
  group_by(Cause.Name) %>%
  summarize(total_deaths = sum(Deaths)) 
max_deaths_cause <- deaths_by_cause %>% slice_max(total_deaths) %>% pull(Cause.Name)
print(max_deaths_cause)

# Question 2a: Create a plot of your choice that can best describe the changes in number of deaths across the years caused by CANCER in TEXAS.
TX_cancer_deaths <- deaths_filtered %>% filter(State == 'Texas', Cause.Name == 'Cancer')
ggplot(data = TX_cancer_deaths, aes(x=Year, y=Deaths)) + 
  geom_point() + 
  geom_smooth(method='lm', se = FALSE, color='red') +
  ggtitle("Cancer Deaths in Texas Over Time") +
  scale_x_continuous(breaks = TX_cancer_deaths$Year) +
  theme(plot.title = element_text(hjust = 0.5),
        axis.text.x = element_text(angle = 45, hjust = 1))

# Question 3: Which state has the highest number of death across all years?
deaths_by_state <- deaths_filtered %>%
  group_by(State) %>%
  summarize(total_deaths = sum(Deaths))
max_deaths_state <- deaths_by_state %>% slice_max(total_deaths) %>% pull(State)
print(max_deaths_state)


#GAPMINDER MANIPULATION USING R
#AUTHOR NEWTON KIPLAGAT

# 1.loading required dependancies

library(gapminder)   # Dataset
library(dplyr)       # Data manipulation
library(ggplot2)     # Visualization
#view summary
glimpse(gapminder) 
summary(gapminder)
data(gapminder)

# View structure and basic information
str(gapminder)
summary(gapminder)
head(gapminder)








# 3. Dataset dimensions
dim(gapminder)
n_distinct(gapminder$country)
n_distinct(gapminder$continent)
range(gapminder$year)


# 4. Basic data manipulation
# Average life expectancy by continent
avg_lifeExp_continent <- gapminder %>%
  group_by(continent) %>%
  summarise(
    mean_lifeExp = mean(lifeExp),
    median_lifeExp = median(lifeExp)
  )

avg_lifeExp_continent



#filtering only africa or by continent
africa_data <- gapminder %>%
  filter(continent == "Africa") %>%
  filter( year == 2007) %>%
  arrange(desc(lifeExp)) %>%
  slice_head(n = 15) %>%
  view()
top_lifeExp_2007 <- gapminder %>%
  filter( year == 2007) %>%
  arrange(desc(lifeExp)) %>%
  slice_head(n = 15) %>%
  view()

#view life expectancy araanged in descending order
gapminder %>%
  filter(year == 1997) %>%
  arrange(desc(lifeExp)) %>%
  select(country, lifeExp)%>%
  slice_head(n = 15) %>%
  view()




africa_lifeExp_summary <- gapminder %>%
  filter(continent == "Africa", year == 2007) %>%
  summarise(
    avg_lifeExp = mean(lifeExp),
    min_lifeExp = min(lifeExp),
    max_lifeExp = max(lifeExp)
  )%>%
  view()

europe_lifeExp_summary <- gapminder %>%
  filter(continent == "Europe", year == 2007) %>%
  summarise(
    avg_lifeExp = mean(lifeExp),
    min_lifeExp = min(lifeExp),
    max_lifeExp = max(lifeExp)
  )%>%
  view()

gapminder %>%
  filter(year %in% c(1997, 2007)) %>%
  group_by(country) %>%
  summarise(life_gain = diff(lifeExp)) %>%
  arrange(desc(life_gain)) %>%
  view()

# analysis of Africa (2007)


africa_2007 <- gapminder %>%
  filter(continent == "Africa", year == 2007) %>%
  arrange(desc(lifeExp))

head(africa_2007, 10)


# 6. Population-weighted life expectancy


weighted_lifeExp <- gapminder %>%
  group_by(year) %>%
  summarise(
    weighted_lifeExp = weighted.mean(lifeExp, pop)
  )

head(weighted_lifeExp)


# 7. Data visualization


# Life expectancy over time by continent
p_lifeExp <- ggplot(gapminder, aes(x = year, y = lifeExp, color = continent)) +
  geom_line(aes(group = country), alpha = 0.2) +
  stat_summary(fun = mean, geom = "line", size = 1.5) +
  labs(
    title = "Life Expectancy Trends by Continents",
    x = "Year",
    y = "Life Expectancy (years)"
  ) +
  theme_minimal()
ggsave(
  filename = "outputs/life_expectancy_by_continent.png",
  plot = p_lifeExp,
  width = 8,
  height = 6,
  dpi = 300
)
getwd()

setwd("C:/Users/Newy Kiplagat/OneDrive/Documents/Gapminder-r")


# 8. GDP vs Life Expectancy (2007)


gapminder_2007 <- gapminder %>%
  filter(year == 2007)

p_gdppercapita <- ggplot(gapminder_2007,
       aes(x = gdpPercap, y = lifeExp, size = pop, color = continent)) +
  geom_point(alpha = 0.7) +
  scale_x_log10() +
  labs(
    title = "GDP per Capita vs Life Expectancy (2007)",
    x = "GDP per Capita (log scale)",
    y = "Life Expectancy"
  ) +
  theme_minimal()
ggsave(
  filename = "outputs/GDP per Capita vs Life Expectancy .png",
  plot = p_gdppercapita,
  width = 8,
  height = 6,
  dpi = 300
)


# summary


#  Life expectancy increases over time across all continents
# Africa consistently shows lower life expectancy compared to others
# Higher GDP per capita is associated with longer life expectancy
# Population-weighted life expectancy gives a more global perspective




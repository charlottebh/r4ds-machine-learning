#Chapter 6.2 comprehension check

library(tidyverse)
library(lubridate)
library(dslabs)
data("movielens")

head(movielens)
str(movielens)

#Q1
num_rating <- movielens %>% 
  group_by(movieId) %>%
  summarize(n = n())

num_rating

movielens %>%
  left_join(num_rating, by = "movieId") %>%
  distinct(movieId, year, n) %>% # one row per movie, avoids weighting by number of ratings
  group_by(year)%>%
  ggplot(aes(x=factor(year), y = n)) +
  geom_boxplot() +
  scale_y_sqrt()+
  labs(x = "Year", y = "Number of ratings per movie") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

#recommended code:
movielens %>% group_by(movieId) %>%
  summarize(n = n(), year = as.character(first(year))) %>%
  qplot(year, n, data = ., geom = "boxplot") +
  coord_trans(y = "sqrt") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

#Q2
yearly_n <- movielens %>%
  filter(year %in% 1993:2018)%>%
  mutate(year = as.character(year))%>%
  group_by(movieId, year)%>%
  summarize(n = n())
  
mean_yearly <- movielens %>%
  filter(year %in% c(1993:2018))%>%
  mutate(year = as.character(year))%>%
  left_join(yearly_n, by = c("movieId", "year"))%>%
  group_by(movieId) %>%
  summarize(mean = mean(n))

movielens %>%
  filter(year %in% c(1993:2018))%>%
  left_join(mean_yearly, by = 'movieId')%>%
  group_by(movieId)%>%
  filter(str_detect(title, regex("forrest gump", ignore_case = TRUE)))
  
#recommended code for Q2
movielens %>% 
  filter(year >= 1993) %>%
  group_by(movieId) %>%
  summarize(n = n(), years = 2018 - first(year),
            title = title[1],
            rating = mean(rating)) %>%
  mutate(rate = n/years) %>%
  top_n(25, rate) %>%
  arrange(desc(rate))

#Q3
dat <- movielens %>% 
  filter(year >= 1993) %>%
  group_by(movieId) %>%
  summarize(n = n(), years = 2018 - first(year),
            title = title[1],
            rating = mean(rating)) %>%
  mutate(rate = n/years)

dat %>% 
  mutate(rate_grp = round(rate, 0) )%>%
  group_by(rate_grp)%>%
  ggplot(aes(factor(rate_grp), rating))+
  geom_boxplot()

#recommended code for Q3:
movielens %>% 
  filter(year >= 1993) %>%
  group_by(movieId) %>%
  summarize(n = n(), years = 2018 - first(year),
            title = title[1],
            rating = mean(rating)) %>%
  mutate(rate = n/years) %>%
  ggplot(aes(rate, rating)) +
  geom_point() +
  geom_smooth()

#Q5 - incorrect
movielens <- mutate(movielens, date = as_datetime(timestamp))
?round_date
movielens %>%
  filter(year >= 1993) %>%
  mutate(date = round_date(date, unit="day"),
         week = week(date))%>%
  group_by(week)%>%
  mutate(avg_rating = mean(rating))%>%
  ggplot(aes(date, avg_rating))+
  geom_point()+
  geom_smooth()

#corrected code:
movielens %>% mutate(date = round_date(date, unit = "week")) %>%
  group_by(date) %>%
  summarize(rating = mean(rating)) %>%
  ggplot(aes(date, rating)) +
  geom_point() +
  geom_smooth()



#Q8
library(glue)
dat2 <- movielens %>%  
  filter(year >= 1993) %>%
  group_by(movieId)%>%
  mutate(
         title = title[1],
         n = n(),
         genres_r = glue_collapse(unique(as.character(genres)), sep="_"))%>%
  select(movieId, title, year, genres_r, rating, n )%>%
  group_by(genres_r) %>%
  summarize(avg_rating = mean(rating), se = sd(rating)/sqrt(n()), 
         n_rating = sum(n))%>%
  filter(n_rating > 1000)
dat2

dat2 %>%
  arrange(avg_rating) %>% select(genres_r)

dat2 %>%
  ggplot(aes(genres_r, avg_rating))+
  geom_point()+
  geom_errorbar(aes(ymin = avg_rating - se,
                    ymax = avg_rating + se),
                width = 0.3)+
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

#corrected code:
movielens %>% group_by(genres) %>%
  summarize(n = n(), avg = mean(rating), se = sd(rating)/sqrt(n())) %>%
  filter(n >= 1000) %>% 
  mutate(genres = reorder(genres, avg)) %>%
  ggplot(aes(x = genres, y = avg, ymin = avg - 2*se, ymax = avg + 2*se)) + 
  geom_point() +
  geom_errorbar() + 
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

  
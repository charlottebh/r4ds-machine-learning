library(tidyverse)
set.seed(1)
n <- 100
x <- seq(-pi*4, pi*4, len = n)

tmp <- data.frame(x=x, f=sin(x) + x/8, e = rnorm(n, 0, 0.5))
p1 <- qplot(x, f, main = "smooth trend", ylim = range(tmp$f+tmp$e), 
            data = tmp, geom = "line")
p2 <- qplot(x, e, main = "noise", ylim=range(tmp$f+tmp$e), 
            data = tmp, geom = "line" )
p3 <- qplot(x, f+e, main = "data = smooth trend + noise",
            ylim = range(tmp$f+tmp$e), data=tmp, geom="line")
gridExtra::grid.arrange(p1, p2, p3)

# estimate the time trend in the 2008 US popular vote poll margin
library(tidyverse)
library(dslabs)
data("polls_2008")
qplot(day, margin, data = polls_2008)

str(polls_2008)
lm(margin~day, data = polls_2008)$resid 
#$resid extracts the residuals from the linear regression model

#use regression to estimate
resid <- ifelse(lm(margin~day, data = polls_2008)$resid > 0, "+", "-")
polls_2008 %>% 
  mutate(resid = resid) %>% 
  ggplot(aes(day, margin)) + 
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  geom_point(aes(color = resid), size = 3)  
  
#Bin Smoothing
#bin smoothers
span <- 3.5
tmp <- polls_2008 %>%
  crossing(center = polls_2008$day) %>%
  mutate(dist = abs(day-center)) %>%
  filter(dist <= span)

#tidyr::crossing() pairs every row of polls_2008 with every value of center, a new column holding the days from polls_2008$day. Two things to know:
  
#  crossing() removes duplicate values and sorts them, so center takes each unique day once.
#The result has (number of polls) × (number of unique days) rows. Each poll is repeated once for each possible center day.

tmp %>% filter(center %in% c(-125, -55))%>%
  ggplot(aes(day, margin))+
  geom_point(data = polls_2008, size = 3,
             alpha=0.5,color="grey")+
  geom_point(size=2)+
  geom_smooth(aes(group=center),
              method = "lm", formula=y~1, #assume within the window, y is a constant, only has intercept
              se = FALSE)+
  facet_wrap(~center)

#formula = y~1 fits an intercept-only model, 
#i.e. a constant (the mean of y). The result is a horizontal 
#line at the average margin of the points in that group. 
#This illustrates the idea of the "bin smoother", 
#where you estimate the trend at a point as the average of 
#nearby observations.

#larger span
span <-7
fit <- with(polls_2008, 
            ksmooth(day, margin, kernel = "box", 
                    bandwidth=span))
fit
polls_2008 %>% mutate(smooth = fit$y)%>%
  ggplot(aes(day, margin))+
  geom_point(size = 3, alpha = .5, color = "grey")+
  geom_line(aes(day, smooth), color="red")

#kernel
span <- 7
fit <- with(polls_2008, 
            ksmooth(day, margin, kernel = "normal", bandwidth = span))

polls_2008 %>% mutate(smooth = fit$y) %>%
  ggplot(aes(day, margin)) +
  geom_point(size = 3, alpha = .5, color = "grey") + 
  geom_line(aes(day, smooth), color="red")

#1.kernel = "box"
#Every point within the window gets equal weight, and every point outside gets zero.
#The window is a flat rectangle centered on the point being estimated, so the smoothed value is just a moving average of the nearby y's.
#Points abruptly enter and leave the window as it slides along, so the resulting curve tends to look jagged or step-like.
#2.kernel = "normal"
#Weights follow a Gaussian bell curve: points close to the center get the most weight, and weight decays smoothly with distance.
#Technically every point gets some weight, but far-away points get a negligible amount.
#The resulting curve is smooth, since no single point suddenly switches on or off.  
#3.ksmooth() scales both kernels so that the quartiles are at ±0.25 × bandwidth. That makes the bandwidth roughly comparable between the two:
  
#Box: the window is a hard cutoff, with total width = bandwidth × 0.5.
#Normal: the standard deviation is 0.3706506 × bandwidth. 




#loess - Local weighted regression
#resulting in a smoother fit than bin smoothing
#because we use larger sample sizes to estimate our
#local parameters.

span <- 21
tmp <- polls_2008 %>%
  crossing(center = polls_2008$day) %>%
  mutate(dist = abs(day-center)) %>%
  filter(dist <= span)
tmp %>% filter(center %in% c(-125, -55))%>%
  ggplot(aes(day, margin))+
  geom_point(data = polls_2008, size = 3,
             alpha=0.5,color="grey")+
  geom_point(size=2)+
  geom_smooth(aes(group=center),
              method = "lm", formula=y~x, #assume within the window, the relationship is linear
              se = FALSE)+
  facet_wrap(~center)

#
polls_2008 %>%
  ggplot(aes(day, margin))+
  geom_point()+
  geom_smooth(color="red",span=0.15, 
              method="loess",
              method.args = list(degree=1))


#
total_days <- diff(range(polls_2008$day))
span <- 21/total_days
span

fit <- loess(margin ~ day, degree=1, span = span, data=polls_2008)
fit$fitted
str(fit)
polls_2008 %>% mutate(smooth=fit$fitted)%>%
  ggplot(aes(day, margin))+
  geom_point(size = 3, alpha = .5, color = "grey") +
  geom_line(aes(day, smooth), color = "purple")



#Default Smoothing Parameters
#Taylor's theorem also states that
#you don't need to look as closely
#when approximating with parabolas
#as you do when approximating with
#lines.
# -- we can make our window even larger
# and fit parabolas instead of lines, 
#which is the default procedure
#of the function loess.
# !!!but default parameters are rarely optimal.

total_days <- diff(range(polls_2008$day))
span <- 28/total_days # the span for loess is a proportion of total data points
                      # here we're using 28 days as the window,
                      # so the span is the 28/totaldays
fit_1 <- loess(margin ~day, degree=1,
               span=span,
               data=polls_2008)
fit_2 <- loess(margin ~day, span=span, #default degree=2, which is the parabola
               data=polls_2008)

polls_2008 %>% mutate(
        smooth_1 = fit_1$fitted, 
        smooth_2 = fit_2$fitted
)%>%
  ggplot(aes(day, margin))+
  geom_point(size = 3, alpha=.5, color="grey")+
  geom_line(aes(day, smooth_1), color="red", lty=2)+
  geom_line(aes(day, smooth_2), color="black", lty=1)

polls_2008%>%
  ggplot(aes(day, margin))+
  geom_point()+
  geom_smooth() #geom_smooth uses loess, but the default parameters are not optimal.

polls_2008 |> ggplot(aes(day, margin)) +
  geom_point() + 
  geom_smooth(method = loess, method.args = list(span = 0.15, degree = 1))

#loess has the option of fitting the local model robustly. 
#An iterative algorithm is implemented in which, after fitting a model in one 
#iteration, outliers are detected and down-weighted for the next iteration. 
#To use this option, we use the argument family="symmetric".

polls_2008 |> ggplot(aes(day, margin)) +
  geom_point() + 
  geom_smooth(method = loess, method.args = list(span = 0.15, degree = 1, family="symmetric"))


###################################
#Chapter3.2 comprehensive check

#q1
library(tidyverse)
library(lubridate)
library(purrr)
library(pdftools)

fn <- system.file("extdata", "RD-Mortality-Report_2015-18-180531.pdf", package="dslabs")
dat <- map_df(str_split(pdf_text(fn), "\n"), function(s){
  s <- str_trim(s)
  header_index <- str_which(s, "2015")[1]
  tmp <- str_split(s[header_index], "\\s+", simplify = TRUE)
  month <- tmp[1]
  header <- tmp[-1]
  tail_index  <- str_which(s, "Total")
  n <- str_count(s, "\\d+")
  out <- c(1:header_index, which(n==1), which(n>=28), tail_index:length(s))
  s[-out] %>%
    str_remove_all("[^\\d\\s]") %>%
    str_trim() %>%
    str_split_fixed("\\s+", n = 6) %>%
    .[,1:5] %>%
    as_tibble() %>% 
    setNames(c("day", header)) %>%
    mutate(month = month,
           day = as.numeric(day)) %>%
    gather(year, deaths, -c(day, month)) %>%
    mutate(deaths = as.numeric(deaths))
}) %>%
  mutate(month = recode(month, "JAN" = 1, "FEB" = 2, "MAR" = 3, "APR" = 4, "MAY" = 5, "JUN" = 6, 
                        "JUL" = 7, "AGO" = 8, "SEP" = 9, "OCT" = 10, "NOV" = 11, "DEC" = 12)) %>%
  mutate(date = make_date(year, month, day)) %>%
  dplyr::filter(date <= "2018-05-01")

##########
str(dat)
date_range <- max(dat$date)-min(dat$date)
span <- 60/as.numeric(date_range)

dat |> ggplot(aes(date, deaths)) +
  geom_point() + 
  geom_smooth(method = loess, method.args = list(span = span, degree = 1))

#alternative
class(dat$date)
dat_clean <- dat |>
  filter(!is.na(deaths), !is.na(date)) |>
  mutate(day_num = as.numeric(date))
span <- 60 / diff(range(dat_clean$day_num))   # about 0.049
fit <- loess(deaths ~ day_num, degree = 1, span = span, data = dat_clean)
dat_clean |>
  mutate(smooth = fit$fitted) |>
  ggplot(aes(date, deaths)) +
  geom_point(size = 3, alpha = .5, color = "grey") +
  geom_line(aes(date, smooth), color = "purple")

#q3
library(broom)
library(dslabs)
mnist_27$train %>% 
  glm(y ~ x_2, family = "binomial", data = .) %>%
  tidy()
qplot(x_2, y, data = mnist_27$train) # no use, since y is binary

mnist_27$test |> ggplot(aes(y, x_2)) +
  geom_point() + 
  geom_smooth(method = loess, method.args = list(degree = 1))

dat2 <- mnist_27$train %>%
    mutate(y = ifelse(y == 7, 1, 0))
length(dat2$y)
fit <- loess(y ~x_2, degree=1, 
             dat2)
y_hat <- predict(fit, newdata=mnist_27$test) 
y_hat <- factor(ifelse(y_hat >=0.5, 1, 0))
class(y_hat)
length(y_hat)
test <- factor(ifelse(mnist_27$test$y == 7, 1, 0))
length(test)
test

accuracy <- mean(y_hat== test, na.rm = TRUE)
accuracy
#note: Handling NA values: Added na.rm = TRUE to mean(). 
#Because loess() cannot extrapolate outside the range of x_2 in the training set, 
#predict() will produce NA for any extreme values in mnist_27$test, 
#which would otherwise cause mean() to return NA.





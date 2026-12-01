library(dslabs)
library(tidyverse)
data(heights)
heights

str(heights)

heights[777,]
heights[777,1]

max(heights$height)

which(heights$height==min(heights$height))
which.min(heights$height)
heights$height[1045]
heights %>% filter(height <=50)

heights %>% summarize(median(height))
mean(heights$sex == "Male")
length(heights$height[heights$height > 78])
length(heights$height[heights$height > 78 & heights$sex == "Female"])

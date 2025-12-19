install.packages("dplyr")
library(dplyr)
install.packages("stringr")
library(stringr)

data <- read_csv("Desktop/Sem Project/Bitcoin_tweets.csv")
View(data)

datadf <- as.data.frame(data)
str(datadf)

datadf[c('Date', 'Time')] <- str_split_fixed(datadf$date, ' ', 2)

?str_split_fixed

datadf %>%
  filter(!is.na(Date)) %>%
  count(Date)

datadf %>%
  filter(is.na(Date))

eth_data <- read_csv("Desktop/Sem Project/Ethereum_tweets.csv")
View(eth_data)

ethdf <- as.data.frame(eth_data)

ethdf[c('Date', 'Time')] <- str_split_fixed(ethdf$date, ' ', 2)

ethdf %>%
  filter(!is.na(Date)) %>%
  count(Date)

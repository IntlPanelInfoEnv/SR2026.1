library(ggplot2)
library(rlang)
library(readxl)
library(ggraph)
library(readr)
library(igraph)
library(stringi)
library(tidyr)
library(data.table)
library(stringr)
library(tidyverse)
library(formattable)
library(psych)
library(esc)
library(meta)
library(metafor)
library(revtools)
library(reshape2)
library(bibliometrix)
library(sysfonts)
library(plotly)
library(viridis)
library(quanteda)
library(quanteda.textstats)
library(showtext)
library(snakecase)
library(dplyr)
library(writexl)
library(scales)
library(ggrepel)
library(PerformanceAnalytics)
library(dmetar)
#library(hrbrthemes)

#font arrangements
theme_set(theme(text=element_text(size=18, family = "Source Sans Pro", color = 'black'))) # guidlines say '9' but this means '18' in ggplot
par(family = "Source Sans Pro")
font_add_google("Source Sans Pro")
theme(text = element_text(family = "Source Sans Pro"))
showtext_auto()


#############Identification: Working with databases######################

checkW25 <- convert2df(c("WoS25-1.txt","WoS25-2.txt","WoS25-3.txt","WoS25-4.txt"), 
                       dbsource = "wos",format = "plaintext")
#scopus
checkS25 <- convert2df(("scopus25.csv"), dbsource = "scopus", format = "csv")

check25 <- mergeDbSources(checkW25, checkS25, remove.duplicated=TRUE) 

resultsB <- biblioAnalysis(check25)
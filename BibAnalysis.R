# SIP BIBLIOMETRIC ANALYSIS #
# Keywords: livestock, methane, carbon, mitigation, agriculture
# 177 documents

# LIBRARIES #
library(bibliometrix)
library(ggplot2)


# Load Data #
scopus <- read.csv("~/Desktop/GNCE/SIP/scopus.csv")
View(scopus)

#############################################################

# BIBLIOMETRIX #
# Importing Data #

file <- ("~/Desktop/GNCE/SIP/scopus.csv")

M <- convert2df(file, dbsource = "scopus", format = "csv")

head(M["TC"])

#############################################################

## BIBLIOANALYSIS ##

results <- biblioAnalysis(M, sep = ";")

results

options(width=100)
S <- summary(object = results, k = 10, pause = FALSE)

dominance <- dominance(results, k = 10)

dominance

#############################################################

## TREND TOPICS (ID = SCOPUS Keywords) from 2020-2025
fieldByYear(
  M,
  field = "ID",
  timespan = c(2020, 2025),
  min.freq = 2,
  n.items = 5,
  labelsize = NULL,
  remove.terms = NULL,
  synonyms = NULL,
  dynamic.plot = FALSE,
  graph = TRUE
)

# TREND TOPICS (DE = Author Keywords) from 2020-2025
fieldByYear(
  M,
  field = "DE",
  timespan = c(2020, 2025),
  min.freq = 2,
  n.items = 5,
  labelsize = NULL,
  remove.terms = NULL,
  synonyms = NULL,
  dynamic.plot = FALSE,
  graph = TRUE
)

# Not bibliometrix #

# Publication Rate #
publication_rate <- scopus %>%
  group_by(Year) %>%
  summarize(Count = n())

ggplot(publication_rate, aes(x=Year, y=Count)) +
  geom_line() +
  ggtitle('Publication Rate by Year')

# Citation Rate #
citation_rate <- aggregate(scopus$Cited.by, list(scopus$Year), FUN=sum) 

ggplot(citation_rate, aes(x=Group.1, y=x)) +
  geom_line() +
  xlab('Year') + ylab('Number of Citations') +
  ggtitle('Citation Rate by Year')

# 2008 has 2263 citations... why?
year2008 <- filter(scopus, Year == 2008)
View(year2008)
# Article Title: Greenhouse gas mitigation in agriculture 
# Author: Smith P
# has 1903 cited

# More analysis
NetMatrix1 <- biblioNetwork(M, analysis = "co-occurrences", network = "keywords", sep = ";")
net=networkPlot(NetMatrix1, normalize="association", n = 10, Title = "Keyword Co-occurrences", type = "fruchterman", size.cex=TRUE, size=20, remove.multiple=F, edgesize = 10, labelsize=5,label.cex=TRUE,label.n=30,edges.min=2)

suppressWarnings(
  CS <- conceptualStructure(M, method="MCA", field="ID", minDegree=5, clust=4, stemming=FALSE, labelsize=15,documents=10)
)


# Author Co-Occurrence # 
NetMatrix2 <- biblioNetwork(M, 
                           analysis = "collaboration", 
                           network = "authors", 
                           sep = ";")
networkPlot(NetMatrix2, 
            normalize = "association", 
            weighted = TRUE,
            n = 10,
            Title = "Author Collaboration Network", 
            type = "fruchterman",
            size = TRUE, 
            remove.multiple = FALSE,
            labelsize = 0.7)


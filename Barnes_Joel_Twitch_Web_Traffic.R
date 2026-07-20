#Author: Joel Barnes
#Purpose: Finding Dataset for Final Project


#Twitch data that details the top performing streamers on the platform. The data list off the name of the streamer and their stats (follower count, average viewer, stream time, ext.)

twitch =  read.csv("C:/Users/Joel Barnes/Downloads/twitchdata.csv")

#Looking into the data
head(twitch)
str(twitch)

#Taking out any outlier in viewer count 
#Channel dota2ti have an average of 147643 which skeews the max

twitch[which.max(twitch$Average.viewers),]
talpha = twitch[twitch$Average.viewers <= 60000,]
#Fillter out streamer that skew the average; collect average viewers <= 10000
t1 = twitch[twitch$Average.viewers <= 10000,]
#Fillter out streamers that skew average by having skew peak views  
t2 = t1[t1$Peak.viewers <= 50000,]

#Counting each streamer 
t2$Channel.Count = 1
(ncol(t2)*4) * (nrow(t2)/100)


plot((t1$Average.viewers))
plot(t1$Peak.viewers)

#Plot 1: Plots of Peak View
plot(t2$Average.viewers)
plot(t2$Peak.viewers)

#Plot 1: Histogram of the Peak Viewers
hist(t1$Peak.viewers)
hist(t2$Peak.viewers)

plot(t1$Average.viewers,t1$Peak.viewers)

#Plot 2: Peak to Average Scatterplot (Main Plot)
plot(t2$Average.viewers,t2$Peak.viewers)


unique(twitch$Partnered)

twitchP = t1[t1$Partnered == "True",]
twitchA = t1[t1$Partnered == "False",]

library(dplyr)
library(ggplot2)
library(ggthemes)
library(treemapify)
library(wordcloud)
lan = t2 %>% group_by(Language) %>% summarise(aveview = mean(Average.viewers), strcount = sum(Channel.Count))
barplot(lan$aveview, names.arg = lan$Language, horiz = TRUE, las = 1)

#Returns the mean of average view of each language
#Plot 3: Language Average View 
ggplot(data = lan, aes(x = reorder(Language, aveview), y=aveview)) + geom_bar(stat = "sum", fill = "purple") + 
   labs(xlab = "Average Viewers", ylab = "Languages", title ="Average Views Grouped by Languages") + coord_flip() + theme_clean()

#Plot X: Language Treemap 
#ggplot(data = lan, aes(area = aveview, label = Language)) + geom_treemap(fill = "purple") +
  #geom_treemap_text(colour = "white", place = "center", grow = TRUE) + labs(title ="Average Views of Each Language") + theme_clean()

#Arabic has the biggest average, however has on 5 streamers  

#Plot 4: Language Pie Percentage (CANNED)
#pie(x = lan$strcount,
    #main = "Streamers per Language",
    #col = c("lightgray","purple"),
    #labels = lan$Language)
#Plot 4: Language Wordcloud 
wordcloud(lan$Language, freq = lan$strcount)

twitchLan = t1[t1$Language == "English",] 

#Grouping of Mature and Non-Mature Streamer 

man = t2 %>% group_by(Mature) %>% summarise(totfoll = sum(Followers), aveview = mean(Average.viewers))

#Plot 5: Mature vs Non-Mature Followers 
ggplot(data = man, aes(x = Mature, y = totfoll)) + geom_bar(stat = "sum") + labs(xlab = "Mature Status", ylab = "Total Followers", title = "Mature vs Non-Mature Stremers Follower Count") + theme_clean()
ggplot(data = man, aes(x = Mature, y = aveview)) + geom_bar(stat = "sum") + labs(xlab = "Mature Status", ylab = "Average Viewers", title = "Average Viewers of Mature Streamers") + theme_clean()


#Plot 6: Stream Time vs Average Views
plot((t2$Stream.time.minutes./60),(t2$Average.viewers), main = "Average Views vs Stream Time (in hours)")


library(tidyverse)
USds <- read_csv("US_DS_Jobs.csv")
summary(USds)


## THE FOLLOWING CODE CREATES A HISTOGRAM FOR THE AVG_SALARY VARIABLE
USds %>% ggplot(aes(x=avg_salary))+
        geom_histogram(fill = "darkslategray4")+
        labs(x = "Average Salary",y= "Number of Jobs")+
        labs(,x='Average Salary (in Thousands)')+
        theme_minimal()+
        theme(legend.position = 'none')
        
  
## TO HELP WITH THE 5 POINT SUMMARY FOR AVG_SALARY
summary(USds$avg_salary)
sd(USds$avg_salary)

## TO CREATE THE BOXPLOT FOR THE AVG_SALARY
boxplot(USds$avg_salary,
        col = 'light blue',
        ylab = 'Average Salary')

##CATEGORICAL VARIABLE SECTOR 
freq_table <- table(USds$Sector)
freq_table %>% prop.table()

##CREATES BAR PLOT FOR SECTOR VARIABLE
USds %>% ggplot(aes(x = Sector))+
  geom_bar(fill = 'darkslategray4',width = 0.5)+
  coord_flip()+
  scale_y_continuous(breaks = seq(0,200, by = 50),expand = expansion(mult = c(0,0.15)))+
  theme(panel.background = element_rect(fill = "white"),
        panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(color = "lightgray"),
        plot.title = element_text(hjust = 0.2)
      )+
  labs(title = element_blank(),
       x = NULL,y = NULL
      )



#NUMERICAL VARIABLE COMPANY AGE

hist(USds$company_age,
              main='',
   xlab='Company Age',
   col = 'darkslategray4')


#BOX PLOT FOR COMPANY AGE

Age_box_plot<-boxplot(USds$company_age,
                      col = 'lightblue',
                      ylab = 'Age')



Age_Summary<-summary(USds$company_age)
Age_Summary

#CATEGORICAL VARIABLE SAME STATE

ggplot(USds) +
  geom_bar(mapping = aes(x = same_state, fill = as.factor(same_state))) +
  scale_fill_manual(values = c("lightblue", "lightgray"),labels = c("No","Yes")) +
  theme_minimal() +
  labs(x = "Same State", y = "Count",fill = NULL)+
  theme(axis.text.x = element_blank())


#FREQUENCY TABLE FOR SAME STATE
freq_table<-table(USds$same_state)
prop.table(freq_table)


##5-POINT SUMMARY FOR RATING
mean(USds$Rating, na.rm = TRUE)
sd(USds$Rating, na.rm = TRUE)
summary(USds$Rating, na.rm = TRUE)

##BOXPLOT FOR RATING
boxplot(USds$Rating, 
        main = element_blank(), 
        ylab = "Rating", 
        col = "lightblue")

##HISTOGRAM FOR RATING

hist(USds$Rating,
     col ='darkslategray4',
          ylab = 'Frequency',
          xlab = 'Rating',
          main = element_blank())


  

  

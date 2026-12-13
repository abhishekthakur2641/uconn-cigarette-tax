#Load CSV file 
data = read.csv("The_Tax_Burden_on_Tobacco__1970-2019.csv")
View(data)
plot(as.factor(data$Year),data$Data_Value)
table(data$SubMeasureDesc)

####################################################################
#Data Cleaning Set
library(dplyr)
library(tidyverse)
df <-data %>% arrange(Year)
df_new <- df %>% arrange(LocationAbbr)
data_consumption = df_new %>% subset(SubMeasureDesc==
                                       "Cigarette Consumption (Pack Sales Per Capita)")
Y=data_consumption$Data_Value
data_state_tax = df_new %>% subset(SubMeasureDesc=="State Tax per pack")
X1 = data_state_tax$Data_Value
data_fed_and_state_tax = df_new %>% subset(SubMeasureDesc==
                                             "Federal and State Tax per pack")
X2=data_fed_and_state_tax$Data_Value
data_avg = df_new %>% subset(SubMeasureDesc=="Average Cost per pack")
X3 = data_avg$Data_Value
data_gross = df_new %>% subset(SubMeasureDesc == "Gross Cigarette Tax Revenue")
X4 = data_gross$Data_Value
names_states = names((table(data$LocationAbbr)))
state= rep(names_states,50)
state = sort(state)
Year = rep(seq(1970,2019,1),51)
data_cleaned = data.frame(Y,X1,X2,X3,X4,state,Year)
View(data_cleaned)
# Save to CSV
write_csv(data_cleaned, "Cigarette Consumption.csv")

###################################################################
data_cleaned$'State Tax as percentage of Retail Price' = 
  (data_cleaned$X1/data_cleaned$X3)*100
data_cleaned$'Federal Tax as percentage of Retail Price' = 
  ((data_cleaned$X2-data_cleaned$X1)/data_cleaned$X3)*100
data_cleaned$'Avg Cost Per Pack' = data_cleaned$X3
data_cleaned$'Gross Cigarette Tax Revenue' = data_cleaned$X4
data_cleaned_new = data_cleaned[,-c(2,3,4,5)]
View(data_cleaned_new)

####################################################################
#Regression Analysis
l1 = lm(Y~.,data=data_cleaned_new)
#BoxCox Transformation
library(MASS)
b = boxcox(l1)
lambda <- b$x[which.max(b$y)]
lambda
data_cleaned_new$Y_new = ((data_cleaned_new$Y^lambda)-1)/lambda
l2 = lm(Y_new~.,data=data_cleaned_new)

#####################################################################
#Grouping of States
data_med <- data_cleaned_new %>% group_by(state) %>% summarise(median(
  `State Tax as percentage of Retail Price`+
    `Federal Tax as percentage of Retail Price`))
data_med<-data_med %>% arrange(
  `median(\`State Tax as percentage of Retail Price\` + \`Federal Tax as percentage of Retail Price\`)`)
data_cleaned_new <- data_cleaned_new %>% mutate(
  new_var = case_when(
    state %in% data_med$state[1:10]~1,
    state %in% data_med$state[11:20]~2,
    state %in% data_med$state[21:30]~3,
    state %in% data_med$state[31:40]~4,
    state %in% data_med$state[41:51]~5
  )
)
data_cleaned_new_2 <- data_cleaned_new[,-c(2,8)]
cor(data_cleaned_new_2[,-c(7)])
pairs(data_cleaned_new_2[,-c(7)])
data_cleaned_new_2 <- data_cleaned_new[,-c(2,8)]
data_cleaned_new_2$new_var=as.factor(data_cleaned_new_2$new_var)
l2 = lm(Y~.,data=data_cleaned_new_2)

###############################################################
#General Hypothesis Testing
pairs(data_cleaned_new_2[,-c(5,7)])
library(car)
linearHypothesis(l2,"`State Tax as percentage of Retail Price`-
                 `Federal Tax as percentage of Retail Price`=0") #reject null
linearHypothesis(l2, "new_var2-new_var3=0")
#reject null
linearHypothesis(l2, "new_var3-new_var4=0")
#reject null
linearHypothesis(l2, "new_var4-new_var5=0")
#group 4 and 5 are same, we merge both group as one
linearHypothesis(l2,"`Federal Tax as percentage of Retail Price`=0")
#Federal tax is not significant
linearHypothesis(l2,"`State Tax as percentage of Retail Price`=0")
#reject null
linearHypothesis(l2,"`Avg Cost Per Pack`-Year=0")
#Avg Cost per pack = Year
linearHypothesis(l2,"`Avg Cost Per Pack`=0")
#Avg Cost per pack = Year

###############################################################
#Multicollinearity Check
vif(l2) #The vif for Avg Cost per pack is very high, hence remove it
l3=lm(Y~.,data=data_cleaned_new_2[,-5])
vif(l3)
#Final Model
l4=lm(Y~.,data=data_cleaned_new_2[,-c(5,6)])
summary(l4)

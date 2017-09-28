Welcome to the Listendata wiki!

mydata <- read.csv("https://stats.idre.ucla.edu/stat/data/binary.csv")
View(mydata)
#summary
summary(mydata)

#cross tab
xtabs(~admit+rank,data = mydata)

# data preparation

mydata$rank <- factor(mydata$rank)

class(mydata$rank)
# Split data into training (70%) and validation (30%)
dt <- sort(sample(nrow(mydata),nrow(mydata)*0.7))
View(dt)

train <- mydata[dt,]
val <- mydata[-dt,]

# check the number of rows in train and validate datasets

nrow(train)
nrow(val)
dim(train)


# run logistic regression

mylogistic <- glm(admit~.,data = train, family = "binomial")
summary(mylogistic)$coefficient

#stepwise logistic regression

mylogit = step(mylogistic)
summary(mylogit)


# logistic Regression coefficients

summary.coeff0 = summary(mylogit)$coefficient
View(summary.coeff0)
row.names(summary.coeff0)
#calculating Odd ratios

Oddratio = exp(coef(mylogit))
summary.coeff = cbind(Variable = row.names(summary.coeff0),Oddratio,summary.coeff0)
rownames(summary.coeff) = NULL
summary.coeff


# standarzing coefficients
scale(summary(mylogit)$coefficients)
summary(mylogit)$coefficients
summary(mylogit)$coeff[-1,1]

stdz.coff <- function(regmodel)
{
  b <- summary(regmodel)$coeff[-1,1]
  sx <- sapply(regmodel$mode[-1],sd)
  beta <- (3^(1/2))/pi*sx*b
  return(beta)
}

std.Coeff = data.frame(Standardized.Coeff = stdz.coff(mylogit))
std.Coeff = cbind(Variable = row.names(std.Coeff),std.Coeff)  
row.names(std.Coeff) = NULL

final = merge(summary.coeff,std.Coeff,BY = "variable", all.x = TRUE)
#final



pred = predict(mylogit,val,type = "response")
finaldata = cbind(val,pred)
finaldata


library(ROCR)
installed.packages("ROCR")

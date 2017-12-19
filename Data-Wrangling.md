https://www.analyticsvidhya.com/blog/2016/01/guide-data-exploration/
https://www.analyticsvidhya.com/blog/2015/11/8-ways-deal-continuous-variables-predictive-modeling/

Using Boruta & Recursive Feauture Elimination Usinh RF

https://www.analyticsvidhya.com/blog/2016/03/select-important-variables-boruta-package/

> install.packages("Boruta")
> library(Boruta)

> str(traindata)
> names(traindata) <- gsub("_", "", names(traindata))

> summary(traindata)

> traindata[traindata == ""] <- NA
\> traindata <- traindata[complete.cases(traindata),]


> convert <- c(2:6, 11:13)
> traindata[,convert] <- data.frame(apply(traindata[convert], 2, as.factor))

> set.seed(123)
> boruta.train <- Boruta(LoanStatus~.-LoanID, data = traindata, doTrace = 2)
> print(boruta.train)

> plot(boruta.train, xlab = "", xaxt = "n")
> lz<-lapply(1:ncol(boruta.train$ImpHistory),function(i)
boruta.train$ImpHistory[is.finite(boruta.train$ImpHistory[,i]),i])
> names(lz) <- colnames(boruta.train$ImpHistory)
> Labels <- sort(sapply(lz,median))
> axis(side = 1,las=2,labels = names(Labels),
at = 1:ncol(boruta.train$ImpHistory), cex.axis = 0.7)

> final.boruta <- TentativeRoughFix(boruta.train)
> print(final.boruta)



> getSelectedAttributes(final.boruta, withTentative = F)

> boruta.df <- attStats(final.boruta)
> class(boruta.df)
[1] "data.frame"
> print(boruta.df)



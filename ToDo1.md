what is diff btw uit,sit,d92t

user acceptance testing ?? 
winp fresh record every day in ??
db2 acces sthoiyugh d92t using credi-> ucr00 schema, ur00 reporting 

1. Aop wip update very frequently, is it production ?

3. 38+15 tables in Hadoop/Hive talk to Sai on this ?
4. Connect R to Hive?
5. write email/discuss  with sai to tables in Hive



https://cran.rstudio.com/web/packages/randomForestExplainer/vignettes/randomForestExplainer.html

https://datascience.stackexchange.com/questions/15301/boruta-feature-selection-in-r-with-custom-importance-xgboost-feature-importance
https://discuss.analyticsvidhya.com/t/how-to-do-feature-selection-in-r-using-random-forest-for-classification-and-regression/8420/7

https://github.com/LangilleLab/microbiome_helper/wiki/Random-Forest-Feature-Selection-Caution




Reducing Categorical Dimension
------------------------------

1. Combine levels having frequency/Response Rate less than 5% of total observation
2. Dummy Coding
3. Anova 
4. wrapper methods are forward feature selection, backward feature elimination, recursive feature elimination, etc
5. Filter methods
6. Step-wise Regression
7. Random Forest

Reducing Numeric Dimension
--------------------------
1. Pearson's Correlation
2. Step-wise Regression
3. wrapper methods are forward feature selection, backward feature elimination, recursive feature elimination, etc
4. Filter methods




http://r-statistics.co/Variable-Selection-and-Importance-With-R.html
https://www.analyticsvidhya.com/blog/2016/12/introduction-to-feature-selection-methods-with-an-example-or-how-to-select-the-right-variables/


https://www.packtpub.com/mapt/book/big_data_and_business_intelligence/9781783989065/1/ch01lvl1sec21/creating-dummies-for-categorical-variables
https://machinelearningmastery.com/feature-selection-with-the-caret-r-package/
https://stats.stackexchange.com/questions/108007/correlations-with-categorical-variables

https://stats.stackexchange.com/questions/95212/improve-classification-with-many-categorical-variables
https://stats.idre.ucla.edu/other/mult-pkg/whatstat/
https://stats.idre.ucla.edu/spss/whatstat/what-statistical-analysis-should-i-usestatistical-analyses-using-spss/



boruta algorithm for dimension reduction using rit
http://r-statistics.co/Variable-Selection-and-Importance-With-R.html
https://www.analyticsvidhya.com/blog/2016/12/introduction-to-feature-selection-methods-with-an-example-or-how-to-select-the-right-variables/
http://www.listendata.com/2015/06/simplest-dimensionality-reduction-with-r.html

#################################################################################

#### Fill with zeros
#### Multicollinearity
#http://www.listendata.com/2017/05/feature-selection-boruta-package.html
#http://r-statistics.co/Variable-Selection-and-Importance-With-R.html
#http://www.listendata.com/2015/06/simplest-dimensionality-reduction-with-r.html



#### Table with Integer and Num
inputData <- read.csv("http://rstatistics.net/wp-content/uploads/2015/09/ozone1.csv", stringsAsFactors=F)

#Random Forest
install.packages("party")
library(party)


cf1 <- cforest(ozone_reading ~ . , data= inputData, control=cforest_unbiased(mtry=2,ntree=50))
varimp(cf1)# get variable importance, based on mean decrease in accuracy
varimp(cf1, conditional=TRUE)# conditional=True, adjusts for correlations between predictors
varimpAUC(cf1)# more robust towards class imbalance.


#Linear Model
install.packages("relaimpo")
library(relaimpo)
lmMod <- lm(ozone_reading ~ . , data = inputData)  # fit lm() model
relImportance <- calc.relimp(lmMod, type = "lmg", rela = TRUE)  # calculate relative importance scaled to 100
sort(relImportance$lmg, decreasing=TRUE)  # relative importance


#The earth package implements variable importance based on Generalized cross validation (GCV), number of subset models the variable occurs (nsubsets) and residual sum of squares (RSS).
install.packages("earth")
library(earth)

marsModel <- earth(ozone_reading ~ ., data=inputData) # build model
ev <- evimp (marsModel) # estimate variable importance
ev
plot(ev)


#Step-wise Regression (Impute both Num/Cat)
base.mod <- lm(ozone_reading ~ 1 , data= inputData)  # base intercept only model
all.mod <- lm(ozone_reading ~ . , data= inputData) # full model with all predictors
stepMod <- step(base.mod, scope = list(lower = base.mod, upper = all.mod), direction = "both", trace = 0, steps = 1000)  # perform step-wise algorithm


shortlistedVars <- names(unlist(stepMod[[1]])) # get the shortlisted variable.
shortlistedVars <- shortlistedVars[!shortlistedVars %in% "(Intercept)"]  # remove intercept 

print(shortlistedVars)

#Boruta
install.packages("boruta")
library(Boruta)
# Decide if a variable is important or not using Boruta
boruta_output <- Boruta(ozone_reading ~ ., data=na.omit(inputData), doTrace=2)  # perform Boruta search
# Confirmed 10 attributes: Humidity, Inversion_base_height, Inversion_temperature, Month, Pressure_gradient and 5 more.
# Rejected 3 attributes: Day_of_month, Day_of_week, Wind_speed.
boruta_signif <- names(boruta_output$finalDecision[boruta_output$finalDecision %in% c("Confirmed", "Tentative")])  # collect Confirmed and Tentative variables
print(boruta_signif)  # significant variables


#See list of finalvars
plot(boruta_output)
attStats(boruta_output)
finalvars = getSelectedAttributes(boruta_output, withTentative = F)
Tentative.boruta <- TentativeRoughFix(boruta_output)


# recursive feature elimination (RFE)
install.packages("caret")
install.packages("randomForest")

library(caret)
library(randomForest)
set.seed(456)
control <- rfeControl(functions=rfFuncs, method="cv", number=10)
rfe <- rfe(df.new[,2:7], df.new[,1], rfeControl=control)
print(rfe, top=10)
plot(rfe, type=c("g", "o"), cex = 1.0)
predictors(rfe)


# Correlation analysis
install.packages("corrplot")
install.packages("plyr")
library(corrplot)
library(plyr)
library(caret)
set.seed(227)

dat <- inputData

# Remove variables having high missing percentage (50%)
dat1 <- dat[, colMeans(is.na(dat)) <= .5]
dim(dat1)

# Remove Zero and Near Zero-Variance Predictors
#nzv <- nearZeroVar(dat1)
#dat2 <- dat1[, -nzv]
#dim(dat2)

#https://www.r-bloggers.com/near-zero-variance-predictors-should-we-remove-them/
#https://www.rdocumentation.org/packages/mixOmics/versions/6.3.1/topics/nearZeroVar
#https://www.rdocumentation.org/packages/caret/versions/6.0-78/topics/nearZeroVar

dat2 <- dat1

# Identifying numeric variables
numericData <- dat2[sapply(dat2, is.numeric)]

# Calculate correlation matrix
descrCor <- cor(numericData)

# Print correlation matrix and look at max correlation
print(descrCor)
summary(descrCor[upper.tri(descrCor)])

# Check Correlation Plot
corrplot(descrCor, order = "FPC", method = "color", type = "lower", tl.cex = 0.7, tl.col = rgb(0, 0, 0))

# find attributes that are highly corrected
highlyCorrelated <- findCorrelation(descrCor, cutoff=0.7)

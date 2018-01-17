Top var where the variuance coming top 5-10
run the model with top 10 and see R2
tenure var what is the relationship
Invest _Obj_desc
Include MarktValkye also

Explanation:--------How to say
Tuesday :ONLY Narrative


Opportunity for standalone

Missing Valu treatmet plot


Missing Value Treatment
----------------------

dat$Income.imp.mean <- ifelse(is.na(dat$Income), mean(dat$Income, na.rm=TRUE), dat$Income)

https://datascienceplus.com/imputing-missing-data-with-r-mice-package/

https://www.r-bloggers.com/imputing-missing-data-with-r-mice-package/

https://www.analyticsvidhya.com/blog/2016/01/guide-data-exploration/

Regression Model
----------------
http://r-statistics.co/Linear-Regression.html
http://tutorials.iq.harvard.edu/R/Rstatistics/Rstatistics.html

https://www.statmethods.net/stats/regression.html


CART 
-----
https://www.statmethods.net/advstats/cart.html

https://rpubs.com/minma/cart_with_rpart
https://www.packtpub.com/books/content/classification-and-regression-trees-0



#################################Iterations
messier data and messier relationship
LR is linear whereas RF is sum of piecewise function
LR needs regularization to avoid overfitting, but RF has regularization inbuil

Outliers influence, negative values

*** Drop Mrkt Value where value <0 
*** Do mutliple iterations with 100$,500$,1000$ (different samples size) and see model results on complete data
*** Description of each significant variables from each model and get stats around it - Archana
*** Depth of the tree max /Node size
*** Display of Random Forest Tree /Cart output stats
*** Deeper in to model which we have, e.g. where residual is more (e.g. top 10 accountsa dn respecgtive values), Correlation with Nonlinear dpnt,
Variables with average fee value, what is the importance of proportion variable (probably exclude)
*** Plot for Predited /Actual - residual : High residual , Worst once with top 5 rows
*** Keep and Eye on IRA where C>S (Same for Opportunity)
*** Drop S<C In intial trial for Opportunity;Model for dont do log, log (std-current), log(std)-log(current)
*** To simply give a reson for why each variable important is ?
***Illustrauin how much i get it in current fee prediction for top 3 or 4 variables along with Graph/Tree  and Accuracy



https://stackoverflow.com/questions/25940143/replace-na-with-mode-from-categorical-dataset-r


https://www.kaggle.com/shaoyingzhang/prediction-of-housing-price-using-r


# Draw a higtogram to figure out the distribution of SalePrice
options(scipen=10000)
ggplot(select_train, aes(x = SalePrice, fill = ..count..)) +
  geom_histogram(binwidth = 5000) +
  ggtitle("Figure 1 Histogram of SalePrice") +
  ylab("Count of houses") +
  xlab("Housing rice") + 
  theme(plot.title = element_text(hjust = 0.5))

#log term of SalePrice
select_train$lSalePrice <- log(select_train$SalePrice)

# Draw a higtogram to figure out the distribution of log SalePrice

ggplot(select_train, aes(x = lSalePrice, fill = ..count..)) +
  geom_histogram(binwidth = 0.05) +
  ggtitle("Figure 2 Histogram of log SalePrice") +
  ylab("Count of houses") +
  xlab("Housing Price") + 
  theme(plot.title = element_text(hjust = 0.5))

# count house by MSZoning
options(repr.plot.width=5, repr.plot.height=4)
ggplot(select_train, aes(x = MSZoning, fill = MSZoning )) + 
geom_bar()+ 
scale_fill_hue(c = 80)+
ggtitle("Figure 3 Distribution of MSZoning")+
theme(plot.title = element_text(hjust = 0.5),legend.position="right", legend.background = element_rect(fill="grey90",
                                                                                                           size=0.5, linetype="solid", 
                                                                                                           colour ="black"))+
geom_text(stat='count',aes(label=..count..),vjust=-0.25)

# Distribution of MSZoning
table(select_train$MSZoning)

# Change plot size to 9 x 6
options(repr.plot.width=9, repr.plot.height=6)
#boxplot of SalePrice by MSZoning
#add average value of SalePrice as red point
ggplot(select_train, aes(x=MSZoning, y=SalePrice, fill=MSZoning)) + 
  geom_boxplot(alpha=0.3) +
  stat_summary(fun.y=mean, geom="point", shape=20, size=4, color="red", fill="red")+
  theme(legend.position="none")+
  ggtitle("Figure 4 Boxplot of SalePrice by MSZoning")+
  theme(plot.title = element_text(hjust = 0.5))

# Display the average hosue size in each area
library(plyr)

ddply(train, .(MSZoning), summarize,  size=mean(GrLivArea))



# convert factor to numeric
select_train$ExterQual2 <- as.numeric(factor(select_train$ExterQual, 
                                  levels = c("Ex", "Fa","Gd", "TA"),
                                  labels = c(5,2,4,3) ,ordered = TRUE))

select_train$ExterCond2 <- as.numeric(factor(select_train$ExterCond, 
                                  levels = c("Ex", "Fa","Gd", "TA","Po"),
                                  labels = c(5,2,4,3,1) ,ordered = TRUE))

select_train$BsmtQual2 <- as.numeric(factor(select_train$BsmtQual, 
                                  levels = c("Ex", "Fa","Gd", "TA"),
                                  labels = c(5,2,4,3) ,ordered = TRUE))

select_train$BsmtCond2 <- as.numeric(factor(select_train$BsmtCond, 
                                 levels = c("Fa", "Gd","Po", "TA"),
                                 labels = c(2,4,1,3) ,ordered = TRUE))

select_train$HeatingQC2 <- as.numeric(factor(select_train$HeatingQC, 
                                  levels = c("Ex", "Fa","Gd", "TA","Po"),
                                  labels = c(5,2,4,3,1) ,ordered = TRUE))
select_train$CentralAir2 <- as.numeric(factor(select_train$CentralAir, 
                                  levels = c("N", "Y"),
                                  labels = c(0,1) ,ordered = TRUE))



#select variables that be used for model buidling and heat map
model_var <- c('SalePrice', 
                'OverallQual','OverallCond','YearBuilt', 'ExterQual2','ExterCond2',
                'TotalBsmtSF','HeatingQC2', 
                'CentralAir2','GrLivArea','BedroomAbvGr','KitchenAbvGr',
                'TotRmsAbvGrd','Fireplaces',
                'GarageArea','OpenPorchSF','PoolArea',
                 'YrSold')
heat <- select_train[,model_var]


options(repr.plot.width=8, repr.plot.height=6)
library(ggplot2)
library(reshape2)
qplot(x=Var1, y=Var2, data=melt(cor(heat, use="p")), fill=value, geom="tile") +
   scale_fill_gradient2(low = "green", high = "red", mid = "white", 
   midpoint = 0, limit = c(-1,1), space = "Lab", 
   name="Correlation") +
   theme_minimal()+ 
   theme(axis.text.x = element_text(angle = 45, vjust = 1, size = 8, hjust = 1))+
   coord_fixed()+
   ggtitle("Figure 7 Correlation Heatmap") +
   theme(plot.title = element_text(hjust = 0.4))


#prediction of lm
#build model dataset for linear regression 
model_lin <- select_train[, model_var]
model_lin$lSalePrice <- log(model_lin$SalePrice)

#partition data
set.seed(10000)
train.index <- sample(c(1:dim(model_lin)[1]), dim(model_lin)[1]*0.8)
model_lin_train = model_lin[train.index,]
model_lin_valid <- model_lin[-train.index,]

#use lm() to run linear regression of SalePrice on all variables in model dataset
linreg <- lm(lSalePrice~.-SalePrice, data = model_lin_train)
summary(linreg)

library(forecast)
#use predict() to make prediction on a new set
pred1 <- predict(linreg,model_lin_valid,type = "response")
residuals <- model_lin_valid$lSalePrice - pred1
linreg_pred <- data.frame("Predicted" = pred1, "Actual" = model_lin_valid$lSalePrice, "Residual" = residuals)
accuracy(pred1, model_lin_valid$lSalePrice)



#################
# classification tree
library(rpart)
library(rpart.plot)

class.tree <- rpart(lSalePrice~.-SalePrice,
                    data = model_lin_train,control = rpart.control(cp = 0.01))

plotcp(class.tree)
printcp(class.tree)

rpart.plot(class.tree, 
           box.palette="GnBu",
           branch.lty=3, shadow.col="gray", nn=TRUE)
############
#Random Forest
library(randomForest)
RF <- randomForest(lSalePrice ~.-SalePrice, data = model_lin_train, 
                   importance =TRUE,ntree=500,nodesize=7, na.action=na.roughfix)

# variable importance
options(repr.plot.width=9, repr.plot.height=6)
varImpPlot(RF, type=1)#prediction

rf.pred <- predict(RF, newdata=model_lin_valid )
accuracy(rf.pred, model_lin_valid$lSalePrice)

plot(rf.pred, model_lin_valid$lSalePrice, main = "Figure 9 Predicted vs. Actual log SalePrice") 
abline(0,1)

###########Extract Trees

> library(tree)
> tr <- tree(Species ~ ., data=iris)
> tr


> library(randomForest)
> rf <- randomForest(Species ~ ., data=iris)
> getTree(rf, 1, labelVar=TRUE)

----------------------
options(repos='http://cran.rstudio.org')
have.packages <- installed.packages()
cran.packages <- c('devtools','plotrix','randomForest','tree')
to.install <- setdiff(cran.packages, have.packages[,1])
if(length(to.install)>0) install.packages(to.install)
-------------------
library(devtools)
if(!('reprtree' %in% installed.packages())){
  install_github('araastat/reprtree')
}
for(p in c(cran.packages, 'reprtree')) eval(substitute(library(pkg), list(pkg=p)))

library(randomForest)
library(reprtree)

model <- randomForest(Species ~ ., data=iris, importance=TRUE, ntree=500, mtry = 2, do.trace=100)

reprtree:::plot.getTree(model)
----------------------

https://sites.google.com/site/houtaodeng/intrees






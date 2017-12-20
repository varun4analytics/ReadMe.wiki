> RandomForestPrediction=function(alpha){
+   d = sort(sample(nrow(MPS), nrow(MPS)*alpha))
+   train<-MPS[d,]
+   test<-MPS[-d,]
+   myNtree=1000
+   myMtry=5
+   myImportance=TRUE
+   mod2 = randomForest(factor(m.Decision)~.,data=train,tree=myNtree,mtry=myMtry,importance=myImportance)
+   fitted=predict(mod2,test,type="response")
+   return(table(fitted,test$m.Decision))
+ }
> RandomForestPrediction(0.7)


###################################
str(Data) to check which variable causes the problem

###################################
Dummy codingmore catefories
dummy.data.frame(df, sep="_")

https://stackoverflow.com/questions/16200241/recode-categorical-factor-with-n-categories-into-n-binary-columns
###################################
Deciling
http://dni-institute.in/blogs/model-validation-using-r-german-credit-data/



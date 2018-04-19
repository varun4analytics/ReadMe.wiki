for (i in 1:5) { 
    print(ggplot(df,aes(x,y))+geom_point()) 
}
########################################################################
plotHistFunc <- function(x, na.rm = TRUE, ...) {
  nm <- names(x)
  for (i in seq_along(nm)) {
print(ggplot(x,aes_string(x = nm[i])) + geom_histogram(alpha = .5,fill = "mediumseagreen")) }
}

########################################################################
#https://stats.stackexchange.com/questions/177129/ggplot-and-loops

set.seed(154)
D <- data.frame(
    x1 = runif(100),
    x2 = rnorm(100)
)

library(ggplot2)
plots <- list()
for(nm in names(D)) {
    plots[[nm]] <- ggplot(data=D) + geom_density(aes_string(x=nm))
}

print(plots[["x1"]])
print(plots[["x2"]])

########################################################################
pp=ggplot(data, aes(x=(1:10), y=data[,1])) 
for(i in 1:3){ 
pp=pp+geom_line(aes(x, y), data = data.frame(x=1:10,y = data[,i]),lty=2) 
} 
print(pp) 

#################################################
http://dwoll.de/rexrepos/posts/diagCategorical.html

http://rtutorialseries.blogspot.in/2010/02/r-tutorial-series-regression-with.html

http://rstatistics.net/variable-importance-of-predictors-that-contribute-most-significantly-to-a-response-variable-in-r/

http://homepages.gac.edu/~anienow2/MCS_142/R/R-boxplot2.html

ggplot(aes(y = boxthis, x = f2, fill = f1), data = df) + geom_boxplot()

https://stackoverflow.com/questions/14604439/plot-multiple-boxplot-in-one-graph


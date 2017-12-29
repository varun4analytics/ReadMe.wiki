#########################################
final_missing_graph <- as.data.frame(final)
drop_names <-c("hours_category",
               "lang",
               "Overall.program.name.if.relevant_graph",
               "Training.Category_graph",
               "Training.Type_graph",
               "Category...as.per.GLMS._graph",
               "training_title_translate",
               "language_status",
               "status",
               "FileName",
               "FileType")

final_missing_graph <- final_missing_graph[,!names(final_missing_graph) %in% drop_names, drop=F]
missing_values <- final_missing_graph %>% summarize_each(funs(sum(is.na(.))/n()))

missing_values <- gather(missing_values, key="feature", value="missing_pct")
missing_values %>% 
  ggplot(aes(x=reorder(feature,missing_pct),y=missing_pct, fill=-missing_pct)) +
  geom_bar(stat="identity", show.legend = FALSE)+
  theme(axis.text.y=element_text(angle=0,hjust=2,vjust=0.5, size=3))+
  geom_text(aes(x=feature,y=missing_pct,label=scales::percent(missing_pct)),vjust=0, size=3, nudge_x = 0, nudge_y = 0.025)+
  ggtitle("Missing Values Proportion across Variables")+
  theme(plot.title = element_text(hjust = 0.5))+
  xlab("Variables")+
  ylab("Missing Proportion")+
  scale_y_continuous(labels=scales::percent)+
  coord_flip()+theme_bw()

###########################################
#var_select = c("Segment", "Country")
#count_freq = count(data, var_select)

#https://stackoverflow.com/questions/10590904/extracting-outputs-from-lapply-to-a-dataframe
#how to convert lapply to data frame


results <- lapply(data1, function(x) {
  
  if (is.numeric(x)) return(summary(x))
  
  #if (is.character(x)) return(table(x))
  
})

t <- as.data.frame(do.call(rbind, results))


#for categories
x<-data1%>% count(Category)


Important Websites
-------------------
https://www.r-bloggers.com/useful-dplyr-functions-wexamples/

http://dplyr.tidyverse.org/news/index.html

http://dni-institute.in/blogs/missing-values-in-r/




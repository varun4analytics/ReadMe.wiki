Fill Rate Code
--------------
1. Data quality check All the tables that are Important
2. Make sure # are correct from all tables (all final variables)
3. Excel with Data dictionary, Imp variable (e..g fill rate, zero rate)
4.Ind age is there, 

5. Question about variables, next time,mean,min,std for each variable
6. Short list fields from each tables; Fil rate
7. fill rate, null rate,zero rate for each original tables####

Basic tables folder,
fact tables
merge logic, r code, 

R scripts from scratch --- for aggregation of fees analytics

problem with age as 0,make a comment####


Action Items
------------
1. Transform Fee Account Master at "Current Level" .a)Subset b)Renamec)Merge (This is the Base)
2. Import all 15 tables; Fill rate for each a)Total Count b)# of records c)Null rate = a-b d) Zero rate
3. Sample of Accounts; a) Get Info from each table b) See duplicates c) Merge Logic d)Check current master has any issues
4. Merge all tables using base as step1
5. Fill rate for all variables; a)Numeric - Count/Missing/Measure of central tendency b) Categorical - Count/Missing by level
6. Drop fill rate less than 75%
7. Folder for all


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




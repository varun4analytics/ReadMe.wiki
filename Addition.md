http://people.stat.sc.edu/Hitchcock/chapter6_R_examples.txt
https://rstudio-pubs-static.s3.amazonaws.com/98628_5a4df9cc9bb74f118702683c64890e33.html
http://astrostatistics.psu.edu/su07/R/html/cluster/html/pam.html
http://www.sthda.com/english/articles/27-partitioning-clustering-essentials/88-k-medoids-essentials/
http://mazamascience.com/WorkingWithData/?p=1694
-------------------------------------------------------------------------------------------------
#### Defining libraries ----
library(stringr)
library(tm)
library(RWeka)

ID <- c(1,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15)
Comment <- c("NIGO Desc: AOP Misc #Critical:Y#Comment: Please update role","NIGO Desc: Key details tab #Critical:Y#Comment: document is missing",
"NIGO Desc: Key details tab #Critical:Y#Comment: document update role","NIGO Desc: AOP Misc #Critical:Y#Comment: Please update role","NIGO Desc: AOP Misc #Critical:Y#Comment: Please update role","NIGO Desc: AOP Misc #Critical:Y#Comment: Please update role","NIGO Desc: Key details tab #Critical:Y#Comment: Missing doc","NIGO Desc: AOP Misc #Critical:Y#Comment: Please update role","NIGO Desc: AOP Misc #Critical:Y#Comment: Please update role","NIGO Desc: Key details tab #Critical:Y#Comment: Missing documents","NIGO Desc: AOP Misc #Critical:Y#Comment: Please update role","NIGO Desc: W9 #Critical:Y#Comment: Please update tax","NIGO Desc: W9 #Critical:Y#Comment: tax needs to be updated","NIGO Desc: W9 #Critical:Y#Comment: update tax ","NIGO Desc: W9 #Critical:Y#Comment:  tax incomplete","NIGO Desc: W9 #Critical:Y# NIGO Desc: KYC #Critical:N #Comment:  tax incomplete")

Txt_Sample <- as.data.frame(cbind(ID,Comment))
Txt_Sample$ID <- as.integer(Txt_Sample$ID)
Txt_Sample$Comment <- as.character(Txt_Sample$Comment)
str(Txt_Sample)


#### Data Preparation ----
#Dimension
dim(Txt_Sample)

#Flag for NIGO's
Txt_Sample$Aop_Misc_Flag <- ifelse(grepl("AOP MISC",Txt_Sample$Comment,ignore.case = T),1,0)

#Count of NIGO
Txt_Sample$NIGO_Count <- str_count(Txt_Sample$Comment,"NIGO")

#Split NIGO Category & Comment Seperate
temp <- gsub("#Comment:",",",Txt_Sample$Comment,ignore.case=T) #Replacing with common delimiter

tempsplt <- strsplit(temp,",")
tempsplt <- as.data.frame(matrix(unlist(tempsplt),ncol=2,byrow=T))
tempsplt$V1 <- NULL
tempsplt$V2 <- as.character(tempsplt$V2)

#Bind with Original dataset
df   <- cbind(Txt_Sample, tempsplt)

#Rename variable
colnames(df)
names(df)[5] <- "Text"

#Remove intermediate tables
rm(list=c("ID","temp","Comment","tempsplt","Txt_Sample"))
#### Text processing ----

NIGO_Resolution_Comment <- df$Text
str(NIGO_Resolution_Comment)


NIGO_Resolution_Comment_source <- VectorSource(NIGO_Resolution_Comment)
#NIGO_Resolution_Comment_source <- DataframeSource(df)
NIGO_corpus <- VCorpus(NIGO_Resolution_Comment_source)
NIGO_corpus[[13]] # Print data on the 15th tweet in tweets_corpus
NIGO_corpus[[13]][1] # Print the content of the 15th tweet in tweets_corpus
str(NIGO_corpus[[13]])

#corpus.copy <- c("documents","missing","update","needed","please","incomplete")
#corpus.copystem <- stemDocument(corpus.copy)

#new_stops <- c("NIGO", stopwords("en"))
clean_corpus <- function(corpus){
  corpus <- tm_map(corpus, stripWhitespace) #Remove excess whitespace
  corpus <- tm_map(corpus, removePunctuation) #Remove all punctuation marks
  #corpus <- tm_map(corpus,replace_abbreviation) #Replace abbreviations
  #corpus <- tm_map(corpus,replace_contraction) #Convert contractions back to their base words
  #corpus <- tm_map(corpus,replace_number)#Replace numbers with their word equivalents
  #corpus <- tm_map(corpus,removeNumbers)#Remove numbers
  corpus <- tm_map(corpus, content_transformer(tolower)) #Make all characters lowercase
  corpus <- tm_map(corpus, removeWords, stopwords("en")) #Remove stopwords
  #corpus <- tm_map(corpus, stemDocument, language = "english") #Stem words in the corpus
  #corpus <- tm_map(corpus, stemCompletion(corpus.copystem, dictionary=corpus.copy)) #Stem words in the corpus
  return(corpus)
}

clean_NIGO_corpus <- clean_corpus(NIGO_corpus)
clean_NIGO_corpus[[13]][1]
df$Text[13]

#### NGram ----
BigramTokenizer <- function(x) NGramTokenizer(x, Weka_control(min = 2, max = 2))#BiGram
NIGO_dtm <- TermDocumentMatrix(clean_NIGO_corpus, control=list(#removeSparseTerms = TRUE,
tokenize = BigramTokenizer))
#NIGO_dtm <- DocumentTermMatrix(clean_NIGO_corpus) # Document Term Matrix
NIGO_dtm
NIGO_dtm_Matrix <- as.matrix(NIGO_dtm)#Convert dtm into Matrix form

NIGO_dtm_Matrix_rmsparse <- removeSparseTerms(NIGO_dtm, 0.98)
NIGO_dtm_Matrix <- as.matrix(NIGO_dtm_Matrix_rmsparse)#Convert dtm into Matrix form

frequent_terms <- freq_terms(NIGO_dtm_Matrix,2)
plot(frequent_terms)

#### Top Frequenct Terms ----
#ListAssoc <- lapply(NIGO_dtm$dimnames$Terms, function(x) findAssocs(NIGO_dtm, x, 0.8))
terms = findFreqTerms(NIGO_dtm, lowfreq = 1)
FreqMat <- data.frame(ST = rownames(NIGO_dtm_Matrix), 
                      Freq = rowSums(NIGO_dtm_Matrix), 
                      row.names = NULL)
#### Stemming Same Terms ----

----------------------------------------------------------------------------------------------

##library(RTextTools)
library(RWeka)
library(tm)
#library(klaR)
library(ggplot2)
#library(plyr)
#library(stringr)
library(e1071) 

###Importing the development dataset-contains 259+123=382 manually taaged rows from 2014 (Oct-Nov_Dec) data-After removing duplicates.
###Validation data contains 277 rows-(2015-Jan-Feb Data)-After removing duplicates

#data1<-read.csv("D:/Sridevi/NM/2014-final.csv")
data1<-read.csv("D:/NM/Consolidated_client's_Feedback.csv")

str(data1)

nd=ncol(data1)
str(data1)

new<- gsub(" /", "", data1$Feedback)
new<- gsub("/ ", "",data1$Feedback)
new<- gsub("/", "",data1$Feedback)
new


data2<-cbind(data1,new)
str(data2)
data2$Feedback<-NULL
str(data2)
df <- Corpus(VectorSource(data2$new))
df1 <- tm_map(df, stripWhitespace)
df1 <- tm_map(df1, tolower)
df1 <- tm_map(df1, removePunctuation)
#df1 <- tm_map(df1, removeNumbers)
df1 <- tm_map(df1, removeWords, stopwords("english"))
df1 <- tm_map(df1, PlainTextDocument)
inspect(df1[1:40])

BigramTokenizer <- function(x) NGramTokenizer(x, Weka_control(min = 1, max = 4))
tdm <- TermDocumentMatrix(df1, control = list(tokenize = BigramTokenizer
                                              , removePunctuation=TRUE
                                              , stopwords=TRUE
                                              , removeNumbers=FALSE
                                              , tolower=TRUE))

tdm_frame<-as.matrix(tdm)
#tdm_frame<-write.csv(tdm_frame,file="D:/NM/tdm_frame.csv")

#NOTE: I hit java errors with this. Because I have 64 bit Windows, R when loading rJava got thrown off
#b/c my machine only had Java 32bit installed. RWeka and rJava loaded correctly after I installed
#Java 64bit and restarted my machine. 

#just FYI - inspect
#inspect(tdm[1250:1350,1:10])

#just FYI - get n-grams that appear at least 30 times
findFreqTerms(tdm, lowfreq=30)

#create theme keyword/n-gram lists
#topic_acctagg <- c("link account","bank account","bank accounts","refresh account", "refresh accounts", 
#                   "credit cards", "financial tools", "outside account", "outside accounts","outside account",
#                   "view all accounts", "view accounts", "upload account", "accounts added","account added",
#                   "freeze", "frozen", "freezing", "freezes", "view account", "upload document", 
#                   "link accounts", "account number","us bank","manually refresh the accounts",
#                   "manually refresh accounts","Manual refresh accounts","Manual refresh account",
#                   "refresh numbers","set up accounts","set accounts","add sub categories",
#                   "add categories","add more categories", "add account", "add accounts","categorize",
#                   "categorizing", "add asset","add assets", "outside nm accounts","outside nm account","manually add",
#                   "new financial institution","accounts aggregated","accounts available","accounts available link",
#                   "addition k","credit union","credit","union","add alliance credit union","edvest account","portfolio allocation",
#                   "asset allocation", "assets allocation", "outside asset","outside assets")

topic_oa_aa <- c("add account","add accounts","adding account","adding accounts","added account",
                 "added accounts","searching","financial institution","financial institutions","credit unions",
                 "credit union","credit card","credit cards","mortgage","mortgages","auto","car","cars",
                 "zillow","aggregate","aggregation errors","aggregation error","old credentials","old credential",
                 "problem institution","problem institutions","account groups","account group","personal accounts",
                 "personal account","outside account","outside accounts","link outside accounts","link outside account",
                 "delete account","delete accounts","edit credentials","Edit Credential","accounts available link","account available link",
                 "account frozen","accounts frozen","accounts added","account added","brokerage account","brokerage accounts",
                 "edvest account","edvest accounts","link edvest account","information aggregation","informations aggregation",
                 "outside assets","outside asset","update accounts","update account","updated account","updated accounts",
                 "updating account","updating accounts","unable update account","unable update accounts"," accounts updating",
                 "account updating","deleting account","deleting accounts","delete account","delete accounts","deleted account",
                 "deleted accounts","not updating","not updated","reaggregate","add additional accounts", "freeze", "freezes",
                 "link account", "us bank","account number", "nonnorthwestern mutual accounts", "nonnorthwestern mutual account",
                 "nonnm accounts", "nonnm account", "non nm accounts", "non nm account", "add asset", "add assets", "link accounts",
                 "link online account", "link online accounts", "linked online account", "linked online accounts","link another account",
                 "linked account", "linked accounts", "account name","accounts aggregated","accounts linked",
                 "manual refresh", "manually refresh", "refresh numbers","nwm accounts", "nwm account","linked several accounts",
                 "linking accounts", "linking account","employers k","property values","nonnorthwestern","northwestern mutual","manually add assets",
                 "manually add asset","link accounts state","link account state","investment account","investment accounts",
                 "employee card","employee cards","accessable account","accessable accounts")
#colnames(topic_oa_aa)<-"topic_oa_aa"

topic_aa_aa <- c("category","categories","categorize","categorized","sub category",
                 "spending","cash flow","calendar","expense analysis","expense categories","add catagoris","add categories",
                 "view accounts","view account","transactional data","unable transactional data","transactions",
                 "expense catagories","expense catagory","add catagories","add catagory","add categoris","added sub accounts",
                 "added sub account","add sub accounts","add sub account","adding sub accounts","adding sub account",
                 "auto categorizing transactions","methods auto categorizing", "auto categorizing","auto categorize")

topic_prodinfo <- c("account balance","loan balance","policies","policy information","account balances","401k balance","k balances",
                    "loan repayments","policy loans", "financial information","investment divisions",
                    "invested assets","account balance","past months", "past information", 
                    "past month balance", "past month balances","current status",
                    "last year", "last year data", "last year information",
                    "account information", "previous statements","value product","values product","value products","values product",
                    "holdings","change information", "financial assets","loan information","loan informations",
                    "portfolio", "regarding policies","regarding policies",
                    "previous versions", "previous version","cancel policy", "pie",
                    "access policy", "access policy", "insurance information",
                    "total net value", "amount available", "summary","summaries","download statements",
                    "net cash value","cash available withdrawal","information available","available information","income",
                    "unclassified assets","funds","statement quarter","policies trust",
                    "consolidated account access","annual cash value","total assets","total contract Value",
                    "single page", "view accounts", "view policy", "view policies", "snapshot",
                    "types investment", "types investments", "transaction detail" , "transaction details","transactions detail",
                    "account type" , "account types", "type account", "type accounts","compare","beneficiary",
                    "beneficiaries", "cash value", "total value", "beneficaries","separate sites","cash values", "total values","cancle policy",
                    "cancle policies","add feature","add features","adding feature","adding features",
                    "added feature"," added features","Cash Surrender value","missing information","missing informations","adjustable compLife","expiration date",
                    "expiry date","view products","view product","northwestern products","northwestern product",
                    "nm product","nm products","products location","product location","northwestern mutual products",
                    "Northwestern Mutual product","products consolidated","actual information","actual informations",
                    "view information","view informations", "account illustration","not listed","transaction history",
                    "loan repayment history", "repayment history","account transactions", "401k balance","401k balance",
                    "annuity assets","annuity asset","brokerage asset","brokerage assets","403b distribution forms")

topic_instperf <- c("performance of account","performance loan","historic view","year year",
                    "historic analysis", "short long term","loss gain" , "gain loss","lossgain" , "gainloss"
                    "historically","gainslosses","lossesgains",
                    "performance investment",  "historical performance", "market status","performance investments",
                    "historical actions", "performance history investment","performance history investment",
                    "investment performance" ,"rate return", "rates return", "performance portfolio",
                    "percentage", "increase decrease", "increase/decrease", "performance annuity investment",
                    "performance annuity", "performance account","performance annuity",
                    "performance account" ,"investments performing", "investments perform", "period time",
                    "month month", "investment performing","investments performing", "ytd performnace", "roi", "how those investment","how those investments",
                    "fund growth","performing","year to date", "portfolio performance", "last month","last year","performance over",
                    "fund performance","daily values","change funds","add history", "duration","durations", "months",
                    "performance data","overall performance","ytd", "gainloss", "accounts performance", "account performance",
                    "month month", "track performance", "trending", "performance information", "investments performing",
                    "performance glance", "valuations portfolios", "valuation portfolio", "cytd gain", "historical information",
                    "history account", "history accounts", "account history", "accounts history", "last year",
                    "last years", "last month", "last week", "benchmark","market indicators", "dow", "indicators","indicator",
                    "access previous statements", "access previous statement","account type", "add features", "add more features",
                    "view accounts", "view account","history account","gains losses", "benchmarks", "investment portfolio",
                    "monthbymonth", "performance holdings", "basic information", "growth decline", "increasedecrease", "historical trending data"
)

topic_infoshar <- c("wife","wifes","son","sons","children", "childrens", "my wife","my wifes",
                    " household financial information", "our family", "our families", "husband",
                    "husbands","household balance","spouse","spouses","householded accounts",
                    "family accounts","family account","joint account","joint accounts", "information sharing")
topic_epay<- c("epay","pay bill","pay","bill","pay premium","pay premiums","pay online","payment","online banking",
               "payment process","how pay my bill","pay line","pay premiums online","pay premiums line",
               "pay premium online","pay premium line","paying loan","sent payment","billing online","online billing",
               "Send bill","manage bank account","billing accounts","billing account","change payment","billpay system",
               "online premium payments","online premium payment")
topic_selfserv<- c("change online","service forms", "self service", "Update policy information online",
                   "Update account information online","online change","make changes online",
                   "options available","phone","change phone","change contact","billing Address",
                   "address","name","contact info","change address", "change phone no",
                   "change contact no","change billing address","change house address","change address house","new user",
                   "electronic signature","signature","click pay","clicking pay","update asset allocations",
                   "update asset allocation","perform basic functions","perform basic function","changing beneficiaries",
                   "changing beneficiary","change beneficiaries","change beneficiary","complete change",
                   "button click","ability to transfer existing balance","change future allocation","change future allocations",
                   "ability transfer","beneficiary changes","beneficiary change","able request","able change",
                   "transfer money","able make changes","able make change","able amounts available","able amount available")

topic_loginreg<-c("signin","login","registration","sign up","logging in","log in","signing up","logged in","signed up","register","registered","registering",
                  "password","username","security question","security questions","logged off","password manager","logging off","logon","access nm connect",
                  "set account","set accounts","contact nwml","sign procedure","logging")     





#just FYI - see subsets of the document term matrix for the themes
#inspect(tdm[row.names(tdm) %in% topic_acctagg,])
#inspect(tdm[row.names(tdm) %in% topic_prodinfo,])
#inspect(tdm[row.names(tdm) %in% topic_instperf,])



#score documents on the themes
#this is just counting 1 for every occurance of a keyword/phrase

#acct_agg <- as.data.frame(colSums(inspect(tdm[row.names(tdm) %in% topic_acctagg,])))
#colnames(acct_agg) <- "topic_acctagg"

prod_info <- as.data.frame(colSums(inspect(tdm[row.names(tdm) %in% topic_prodinfo,])))
colnames(prod_info) <- "topic_prodinfo"

inst_perf <- as.data.frame(colSums(inspect(tdm[row.names(tdm) %in% topic_instperf,])))
colnames(inst_perf) <- "topic_instperf"

infoshar <- as.data.frame(colSums(inspect(tdm[row.names(tdm) %in% topic_infoshar,])))
colnames(infoshar) <- "topic_infoshar"

#compliment <- as.data.frame(colSums(inspect(tdm[row.names(tdm) %in% topic_compliment,])))
#colnames(compliment) <- "topic_compliment"

#edelivery<-as.data.frame(colSums(inspect(tdm[row.names(tdm) %in% topic_edelivery,])))
#colnames(edelivery)<-"topic_edelivery"

epay<-as.data.frame(colSums(inspect(tdm[row.names(tdm) %in% topic_epay,])))
colnames(epay)<-"topic_epay" 

#eviewing<-as.data.frame(colSums(inspect(tdm[row.names(tdm) %in% topic_eviewing,])))
#colnames(eviewing)<-"topic_eviewing"

#data<-as.data.frame(colSums(inspect(tdm[row.names(tdm) %in% topic_data,])))
#colnames(data)<-"topic_data"

selfserv<-as.data.frame(colSums(inspect(tdm[row.names(tdm) %in% topic_selfserv,])))
colnames(selfserv)<-"topic_selfserv"

loginreg<-as.data.frame(colSums(inspect(tdm[row.names(tdm) %in% topic_loginreg,])))
colnames(loginreg)<-"topic_login"


OA_AA<-as.data.frame(colSums(inspect(tdm[row.names(tdm) %in% topic_oa_aa,])))
colnames(OA_AA)<-"topic_OA_AA"

AA_AA<-as.data.frame(colSums(inspect(tdm[row.names(tdm) %in% topic_aa_aa,])))
colnames(AA_AA)<-"topic_AA_AA"


feature<-NULL
feature<-cbind(data2,prod_info,inst_perf,infoshar,epay,selfserv,loginreg,OA_AA,AA_AA)

head(feature)
str(feature)
nf=ncol(feature)

k=nf-nd

nd
nf

###Creating primary and secondary feature tags
class(feature)

#feature$primary_score<-apply(feature[,4:13],1,max)
feature$Primary_Feature<-colnames(feature[,(nd+1):nf])[apply(feature[,(nd+1):nf],1,which.max)]
sec.large <- (as.vector(apply(feature[,(nd+1):nf], 1, order, decreasing=T)[2,]))
feature$Secondary_Feature<-colnames(feature[,(nd+1):nf])[sec.large]

feature$colSum<-apply(feature[,(nd+1):nf],1,sum)
feature$second_Lagst<-apply(feature[,(nd+1):nf],1,order, decreasing=T)[2,]

for (i in 1:nrow(feature))
  (feature$second_Lagst_no[i]<-feature[i,feature$second_Lagst[i]+nd])
class(feature)

for (i in 1:nrow(feature))
  ( if (feature$colSum[i]==0)
  {feature$Primary_Feature[i]=NA
   
  }
  
  )

for (i in 1:nrow(feature))
  (
    if (feature$second_Lagst_no[i]==0)
      feature$Secondary_Feature[i]=NA
  )



str(feature)

#see the resulting data frame
#View(acct_agg)
#str(feature)

# sort data frame
feature = within(feature,
                           
                           feature <- factor(Primary_Feature, levels=names(sort(table(Primary_Feature), decreasing=TRUE))))

# plot distribution of features
ggplot(feature, aes(x=feature)) +
  
  geom_bar(aes(y=..count.., fill=feature)) +
  
  
  
  labs(x="Feature", y="No of Comments") 

#+ opts(title = "Feature Tagging for feedback given by clients about NM Connect\n(classification by Feature)",)
       
 #      plot.title = theme_text(size=12))


write.csv(feature, "D:/NM/Feature_Tagging/with_phrases/feature_Dev_10.csv")

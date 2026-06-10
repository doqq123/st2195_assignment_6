library(dplyr)

# load in the data
fx <- read.csv("C:/Users/Danew/Desktop/Programming_Tasks_ST2195/st2195_assignment_6/ECB Data Portal_20260602131059.csv")

fx <- fx %>%
  select(
    date = DATE,
    exchange_rate = US.dollar.Euro.ECB.reference.exchange.rate..EXR.M.USD.EUR.SP00.A.
  )

fx$date <- as.Date(fx$date)
fx$exchange_rate <- as.numeric(fx$exchange_rate)


colnames(fx) <- c("date", "exchange_rate")

speeches <- read.csv(
  "C:/Users/Danew/Desktop/Programming_Tasks_ST2195/st2195_assignment_6/all_ECB_speeches.csv",
  sep = "|",
  quote = "",
  fill = TRUE,
  header = TRUE,
  encoding = "UTF-8",
  stringsAsFactors = FALSE
)

speeches$date <- as.Date(speeches$date)

speeches <- speeches %>% 
  group_by(date) %>%
  summarise(contents = paste(contents, collapse = " "))





nrow(speeches)



length(unique(speeches$date))


speeches <- speeches %>% 
  group_by(date) %>%
  summarise(contents = paste(contents, collapse = " "))

nrow(speeches)


# merge data
df <- fx %>% left_join(speeches)

# change data type
df$exchange_rate <- as.numeric(df$exchange_rate)
df$date <- as.Date(df$date)


## Remove entries with obvious outliers or mistakes

plot(df$date, df$exchange_rate, type = 'l', xlab = "date", 
     ylab = "EUR/USD reference exchange rate")

## 3.	Handle missing observations

library(zoo)
# Note fromLast should set to TRUE as date is in descending order
df$exchange_rate <- na.locf(df$exchange_rate, fromLast = TRUE)
summary(df)

## 4. Exchange rate return

df$return <- c(diff(df$exchange_rate)/df$exchange_rate[-length(df$exchange_rate)], NA)


df$good_news <- as.numeric(df$return > 0.5/100)
df$bad_news <- as.numeric(df$return < -0.5/100)




## 5. Associate words with `good_news`, `bad_news`

library(tidyr)
# remove rows with NA 
df <- df %>% drop_na(contents)

# get the contents related to "good_news" and "bad_news"
good_news_contents <- df$contents[df$good_news==1]


bad_news_contents <- df$contents[df$bad_news==1]

#To improve the quality of the text analysis, a list of English stop words was defined. Stop words are common words such as "the", "and", and "is" that occur frequently in text but generally do not carry important information about the content. Removing these words helps focus the analysis on terms that are more relevant to the underlying topics and sentiment of the speeches.

stop_words <- c(
  "a","about","above","after","again","against","all","am","an","and",
  "any","are","aren't","as","at","be","because","been","before","being",
  "below","between","both","but","by","can","can't","cannot","could",
  "couldn't","did","didn't","do","does","doesn't","doing","don't","down",
  "during","each","few","for","from","further","had","hadn't","has",
  "hasn't","have","haven't","having","he","he'd","he'll","he's","her",
  "here","here's","hers","herself","him","himself","his","how","how's",
  "i","i'd","i'll","i'm","i've","if","in","into","is","isn't","it",
  "it's","its","itself","just","let's","me","more","most","mustn't","my",
  "myself","no","nor","not","of","off","on","once","only","or","other",
  "ought","our","ours","ourselves","out","over","own","same","she",
  "she'd","she'll","she's","should","shouldn't","so","some","such","than",
  "that","that's","the","their","theirs","them","themselves","then",
  "there","there's","these","they","they'd","they'll","they're","they've",
  "this","those","through","to","too","under","until","up","very","was",
  "wasn't","we","we'd","we'll","we're","we've","were","weren't","what",
  "what's","when","when's","where","where's","which","while","who",
  "who's","whom","why","why's","with","won't","would","wouldn't","you",
  "you'd","you'll","you're","you've","your","yours","yourself",
  "yourselves", "de", "also", "will"
)

# We use writeLines() to save the stop-word list as a text file (stop_words.txt)
# Save it in your assignment 6 folder
writeLines(
  stop_words,
  "C:/Users/Danew/Desktop/Programming_Tasks_ST2195/st2195_assignment_6/stop_words.txt"
)

# Load the stopwords back in
stopwords <- read.csv(
  "C:/Users/Danew/Desktop/Programming_Tasks_ST2195/st2195_assignment_6/stop_words.txt",
  header = FALSE
)[,1]


library(text2vec)

get_word_freq <- function(contents, stopwords, num_words) {
  # turn a paragraph to a vector of words
  words <- unlist(lapply(contents, word_tokenizer))  
  # turn all words to lowercase
  words <- tolower(words)
  # find out the number of appearance of each word
  freq <- table(words)
  # remove the stop words
  freq <- freq[!(names(freq) %in% stopwords)]
  # sort the words from appearing most to least
  names(freq[order(-freq)])[1:num_words]
}



good_indicators <- get_word_freq(good_news_contents, stopwords, num_words = 20)
good_indicators

bad_indicators <- get_word_freq(bad_news_contents, stopwords, num_words = 20)
bad_indicators


import pandas as pd
import re

def word_tokenize(text):
    return re.findall(r"\b\w+\b", text.lower())



fx = pd.read_csv("ECB Data Portal_20260602131059.csv")
print(fx.columns.tolist())

fx = fx.rename(columns={
    "DATE": "date",
    "US dollar/Euro ECB reference exchange rate (EXR.M.USD.EUR.SP00.A)": "exchange_rate"
})


fx["date"] = pd.to_datetime(fx["date"])
fx["exchange_rate"] = pd.to_numeric(fx["exchange_rate"])

speeches = pd.read_csv(
    "all_ECB_speeches.csv",
    sep="|",
    encoding="utf-8",
    dtype=str
)


speeches["date"] = pd.to_datetime(speeches["date"])
speeches["contents"] = speeches["contents"].fillna("").astype(str)
speeches = speeches.groupby("date")["contents"].apply(" ".join).reset_index()



df = fx.merge(speeches, on="date", how="left")

# HANDLE MISSING EXCHANGE RATES

df["exchange_rate"] = df["exchange_rate"].bfill()



# COMPUTE RETURNS

df["return"] = df["exchange_rate"].pct_change()

df["good_news"] = (df["return"] > 0.005).astype(int)
df["bad_news"] = (df["return"] < -0.005).astype(int)


# DROP ROWS WITH NO SPEECH CONTENT


df = df.dropna(subset=["contents"])

with open("stop_words.txt", "r") as f:
    stopwords = set([w.strip() for w in f.readlines()])

def get_word_freq(text_list, stopwords, num_words=20):
    words = []
    for text in text_list:
        tokens = word_tokenize(text.lower())
        words.extend(tokens)

    # Count frequencies
    freq = pd.Series(words).value_counts()

    # Remove stopwords
    freq = freq[~freq.index.isin(stopwords)]

    return freq.head(num_words).index.tolist()

good_news_contents = df.loc[df["good_news"] == 1, "contents"]
bad_news_contents = df.loc[df["bad_news"] == 1, "contents"]

good_indicators = get_word_freq(good_news_contents, stopwords)
bad_indicators = get_word_freq(bad_news_contents, stopwords)

print("GOOD NEWS WORDS:", good_indicators)
print("BAD NEWS WORDS:", bad_indicators)

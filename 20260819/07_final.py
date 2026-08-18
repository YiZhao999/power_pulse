import pandas as pd

# ---- Load data ----
df = pd.read_csv('080704_vdem_merged.csv')   # output from the iso3 patch step

df = df.rename(columns={
    'ChinaAgree': 'vote_chn',
    'USAgree': 'vote_us',
    'Category': 'category',
    'Region': 'region'
})

df.to_csv('0818_merged.csv', index=False)

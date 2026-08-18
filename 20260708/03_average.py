import pandas as pd

# Read the merged dataset
df = pd.read_csv('merged_all.csv')

# Select relevant columns
cols = [
    'iso3c', 'country', 'year',
    'net_positive_adj', 'annual_commitment_usd', 'cumulative_stock_usd',
    'USAgree', 'ChinaAgree'
]
df_selected = df[cols]

# Group by iso3, country, year and average numeric columns
df_avg = df_selected.groupby(['iso3c', 'country', 'year'], as_index=False).mean(numeric_only=True)

# Save to a new CSV
df_avg.to_csv('merged_all_avg.csv', index=False)
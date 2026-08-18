import pandas as pd

# ---- Load data ----
df = pd.read_csv('080704_usaid_merged.csv')

# Large file: only read the columns you actually need to save memory
aiddata = pd.read_csv(
    'aiddata.csv',
    usecols=['Country_of_Activity_ISO3', 'Commitment_Year', 'Amount_Constant_USD_2023']
)

# ---- Aggregate to country-year (in case multiple project rows per country-year) ----
aiddata_agg = aiddata.groupby(
    ['Country_of_Activity_ISO3', 'Commitment_Year'], as_index=False
)['Amount_Constant_USD_2023'].sum()

aiddata_agg = aiddata_agg.rename(columns={
    'Country_of_Activity_ISO3': 'iso3',
    'Commitment_Year': 'year',
    'Amount_Constant_USD_2023': 'aid_chn_aiddata'
})
aiddata_agg['year'] = aiddata_agg['year'].astype(int)

# ---- Merge onto main dataset using iso3 + year as the merge key ----
df = df.merge(
    aiddata_agg[['iso3', 'year', 'aid_chn_aiddata']],
    on=['iso3', 'year'],
    how='left'
)

df.to_csv('080704_aiddata_merged.csv', index=False)
print(df[['countryname', 'year', 'aid_chn_godad', 'aid_chn_aiddata']].head(20))
print('Missing aid_chn_aiddata:', df['aid_chn_aiddata'].isna().sum())
import pandas as pd

# ---- Load data ----
df = pd.read_csv('080704_gallup_merged.csv')
usaid = pd.read_csv('usaid.csv')

# ---- Step 1: rename existing aid/country columns ----
df = df.rename(columns={
    'CHN_comm': 'aid_chn_godad',
    'USA_comm': 'aid_us_godad',
    'Countryname': 'countryname'
})

# ---- Step 2: build aid_us_usaid from the USAID dataset ----
# Filter to Obligations only
usaid_obl = usaid[usaid['Transaction Type Name'] == 'Obligations'].copy()
usaid_obl = usaid_obl[usaid_obl['Fiscal Year'] != '1976tq']
usaid_obl = usaid_obl[usaid_obl['Fiscal Year'].str.lower() != '1976tq']
# Aggregate in case of duplicate rows per country-year (e.g. aggregate "World" rows)
usaid_obl = usaid_obl.groupby(
    ['Country Code', 'Country Name', 'Fiscal Year'], as_index=False
)['constant_amount'].sum()

usaid_obl = usaid_obl.rename(columns={
    'Country Code': 'iso3',
    'Fiscal Year': 'year',
    'constant_amount': 'aid_us_usaid'
})
usaid_obl['year'] = usaid_obl['year'].astype(int)

# Merge onto main dataset using iso3 + year as the merge key
df = df.merge(
    usaid_obl[['iso3', 'year', 'aid_us_usaid']],
    on=['iso3', 'year'],
    how='left'
)

df.to_csv('080704_usaid_merged.csv', index=False)
print(df[['countryname', 'year', 'aid_us_godad', 'aid_us_usaid']].head(20))
print('Missing aid_us_usaid:', df['aid_us_usaid'].isna().sum())
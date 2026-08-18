import pandas as pd

# ---- Load data ----
df = pd.read_csv('080704_wb_merged.csv')

# Large file: only read the columns you actually need to save memory
vdem = pd.read_csv(
    'vdem.csv',
    usecols=['country_text_id', 'country_name', 'year', 'v2x_pubcorr', 'v2clrspct']
)

# ---- Rename to match main dataset naming ----
vdem = vdem.rename(columns={
    'country_text_id': 'iso3',
    'v2x_pubcorr': 'corrupt_vd',
    'v2clrspct': 'admin_vd'
})

# In case of any duplicate iso3-year rows, keep one (shouldn't normally happen in V-Dem)
vdem = vdem.drop_duplicates(subset=['iso3', 'year'])

# ---- Merge onto main dataset using iso3 + year as the merge key ----
df = df.merge(
    vdem[['iso3', 'year', 'corrupt_vd', 'admin_vd']],
    on=['iso3', 'year'],
    how='left'
)

df.to_csv('080704_vdem_merged.csv', index=False)
print(df[['countryname', 'year', 'corrupt_vd', 'admin_vd']].head(20))
print('Missing corrupt_vd:', df['corrupt_vd'].isna().sum())
print('Missing admin_vd:', df['admin_vd'].isna().sum())
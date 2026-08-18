import pandas as pd
import re

# ---- Load data ----
df = pd.read_csv('080704_aiddata_merged.csv')
wb = pd.read_csv('wb.csv')

# ---- Keep only the two series we need ----
wb = wb[wb['Series Name'].isin([
    'Control of Corruption - Governance estimate (approx. -2.5 to +2.5)',
    'Government Effectiveness - Governance estimate (approx. -2.5 to +2.5)'
])].copy()

# ---- Reshape wide (year columns) -> long ----
year_cols = [c for c in wb.columns if re.match(r'^\d{4} \[YR\d{4}\]$', c)]

wb_long = wb.melt(
    id_vars=['Country Code', 'Series Name'],
    value_vars=year_cols,
    var_name='year',
    value_name='value'
)

# Extract the 4-digit year from "2000 [YR2000]" -> 2000
wb_long['year'] = wb_long['year'].str.extract(r'(\d{4})').astype(int)

# World Bank uses ".." for missing values in some exports; force numeric, coercing errors to NaN
wb_long['value'] = pd.to_numeric(wb_long['value'], errors='coerce')

# ---- Pivot so each series becomes its own column ----
wb_wide = wb_long.pivot_table(
    index=['Country Code', 'year'],
    columns='Series Name',
    values='value'
).reset_index()

wb_wide = wb_wide.rename(columns={
    'Country Code': 'iso3',
    'Control of Corruption - Governance estimate (approx. -2.5 to +2.5)': 'corrupt_wb',
    'Government Effectiveness - Governance estimate (approx. -2.5 to +2.5)': 'effect_wb'
})

# ---- Merge onto main dataset using iso3 + year as the merge key ----
df = df.merge(
    wb_wide[['iso3', 'year', 'corrupt_wb', 'effect_wb']],
    on=['iso3', 'year'],
    how='left'
)

df.to_csv('080704_wb_merged.csv', index=False)
print(df[['countryname', 'year', 'corrupt_wb', 'effect_wb']].head(20))
print('Missing corrupt_wb:', df['corrupt_wb'].isna().sum())
print('Missing effect_wb:', df['effect_wb'].isna().sum())
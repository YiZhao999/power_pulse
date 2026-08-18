import pandas as pd

# ---- Load data ----
df = pd.read_csv('080704_isofixed.csv')   # output from the iso3 patch step
new_us = pd.read_csv('gallup.csv')

# ---- Step 1: keep only the approve columns, drop disapprove, rename ----
df = df.drop(columns=['fav_chn_gallup_disapprove', 'fav_us_gallup_disapprove'])
df = df.rename(columns={
    'fav_chn': 'op_chn_gpoc',
    'fav_chn_gallup_approve': 'op_chn_gallup',
    'fav_us_gallup_approve': 'op_us_gallup'
})

# ---- Step 2: round to nearest whole number, no decimal point ----
# Use nullable Int64 so missing values stay missing instead of becoming 0
df['op_chn_gallup'] = df['op_chn_gallup'].round(0).astype('Int64')
df['op_us_gallup'] = df['op_us_gallup'].round(0).astype('Int64')

# ---- Step 3: bring in the new US public-approval dataset, reshape wide -> long ----
new_us = new_us.loc[:, ~new_us.columns.str.contains('^Unnamed')]  # drop stray blank cols
new_us = new_us.dropna(subset=['Country'])

new_us_long = new_us.melt(id_vars='Country', var_name='year', value_name='op_us_gallup_new')
new_us_long['year'] = new_us_long['year'].astype(int)
new_us_long['op_us_gallup_new'] = new_us_long['op_us_gallup_new'].round(0).astype('Int64')

# Merge onto main dataset using Countryname + year as the merge key
df = df.merge(
    new_us_long,
    left_on=['Countryname', 'year'],
    right_on=['Country', 'year'],
    how='left'
)
df = df.drop(columns=['Country'])  # duplicate key column from the merge

# ---- Step 4: fill only the blanks, treat missing as missing ----
# combine_first fills NaN in op_us_gallup with op_us_gallup_new, leaves existing values untouched,
# and leaves it NaN if both sources are missing
df['op_us_gallup'] = df['op_us_gallup'].combine_first(df['op_us_gallup_new'])
df = df.drop(columns=['op_us_gallup_new'])

df.to_csv('080704_gallup_merged.csv', index=False)
print(df[['Countryname', 'year', 'op_us_gallup', 'op_chn_gallup']].head(20))
print('Missing op_us_gallup:', df['op_us_gallup'].isna().sum())
print('Missing op_chn_gallup:', df['op_chn_gallup'].isna().sum())
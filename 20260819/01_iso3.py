import pandas as pd

df = pd.read_csv('080704.csv')

# Manual iso3 lookup for the countries missing a code
iso3_fix = {
    'Djibouti': 'DJI',
    'Equatorial Guinea': 'GNQ',
    'Eritrea': 'ERI',
    'Fiji': 'FJI',
    'Georgia': 'GEO',
    'Moldova': 'MDA',
    'Papua New Guinea': 'PNG',
    'Rwanda': 'RWA',
    'Suriname': 'SUR',
    'Somalia': 'SOM',
    'Central African Republic': 'CAF',
    'Iraq': 'IRQ',
}

# Fill in missing iso3 based on Countryname
df['iso3'] = df['iso3'].fillna(df['Countryname'].map(iso3_fix))

# Check nothing is missing anymore
still_missing = df[df['iso3'].isna()]['Countryname'].unique()
print('Still missing iso3 for:', still_missing)
print('Total missing iso3 rows:', df['iso3'].isna().sum())

df.to_csv('080704_isofixed.csv', index=False)
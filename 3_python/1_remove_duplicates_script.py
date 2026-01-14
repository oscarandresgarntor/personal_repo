#Description: Code to identify and remove participants with duplicated addressess
#Author: Oscar Andres Garnica Toro

import pandas as pd
import re
from Production.Database.getDatabase import getSingleTable  # Adjust path if necessary

us_state_to_abbrev = {
    "Alabama": "AL",
    "Alaska": "AK",
    "Arizona": "AZ",
    "Arkansas": "AR",
    "California": "CA",
    "Colorado": "CO",
    "Connecticut": "CT",
    "Delaware": "DE",
    "Florida": "FL",
    "Georgia": "GA",
    "Hawaii": "HI",
    "Idaho": "ID",
    "Illinois": "IL",
    "Indiana": "IN",
    "Iowa": "IA",
    "Kansas": "KS",
    "Kentucky": "KY",
    "Louisiana": "LA",
    "Maine": "ME",
    "Maryland": "MD",
    "Massachusetts": "MA",
    "Michigan": "MI",
    "Minnesota": "MN",
    "Mississippi": "MS",
    "Missouri": "MO",
    "Montana": "MT",
    "Nebraska": "NE",
    "Nevada": "NV",
    "New Hampshire": "NH",
    "New Jersey": "NJ",
    "New Mexico": "NM",
    "New York": "NY",
    "North Carolina": "NC",
    "North Dakota": "ND",
    "Ohio": "OH",
    "Oklahoma": "OK",
    "Oregon": "OR",
    "Pennsylvania": "PA",
    "Rhode Island": "RI",
    "South Carolina": "SC",
    "South Dakota": "SD",
    "Tennessee": "TN",
    "Texas": "TX",
    "Utah": "UT",
    "Vermont": "VT",
    "Virginia": "VA",
    "Washington": "WA",
    "West Virginia": "WV",
    "Wisconsin": "WI",
    "Wyoming": "WY",
    "District of Columbia": "DC",
    "American Samoa": "AS",
    "Guam": "GU",
    "Northern Mariana Islands": "MP",
    "Puerto Rico": "PR",
    "United States Minor Outlying Islands": "UM",
    "U.S. Virgin Islands": "VI",
}

def remove_duplicates_by_address(dataset):

    # keep only the first record for each user
    dataset = dataset[(dataset['taskType'] == 'Psychometrics')].reset_index(drop=True)
    dataset = dataset.sort_values('createdAt').reset_index(drop=True)

    # format for dataset columns
    dataset.columns = dataset.columns.str.replace('Psychometrics.Response.', '', regex=False)
    dataset['email'] = dataset['email'].str.strip().str.lower()

    # merge to manually updated addresses
    useraddresses = getSingleTable('useraddresses')
    useraddresses = pd.concat([useraddresses[['user']], useraddresses['address'].apply(pd.Series)], axis=1)

    dataset = pd.merge(dataset, useraddresses, left_on='userId', right_on='user', how='left')
    address_cols = [c.replace('_x', '') for c in dataset.columns if '_x' in c]
    for col in address_cols:
        dataset[col] = dataset[col + '_y'].combine_first(dataset[col + '_x'])

    # account for optional questions
    if 'street_address2' not in dataset.columns:
            dataset['street_address2'] = ''

    # throw out blank and/or invalid addresses
    dataset = dataset[dataset['street_address1'].str.len() > 0].reset_index(drop=True)
    dataset = dataset[dataset['zip_address'].str.len() == 5].reset_index(drop=True)

    # Create combined address column
    dataset['combined_address'] = (
            dataset['street_address1'] + dataset['street_address2'].fillna('')
    ).str.lower().replace(r'[\s|\.]', '', regex=True)

    def normalize_address(address):
        # Convert to lowercase
        address = address.lower()
        # Replace common street abbreviations
        address = address.replace("road", "rd").replace("street", "st").replace("avenue", "ave").replace("drive", "dr")
        address = address.replace("lane", "ln").replace("boulevard", "blvd").replace("court", "ct").replace("circle", "cir")
        # Remove any periods, spaces, or other punctuation using re.sub
        address = re.sub(r'[\s|\.]', '', address)
        return address

    # Apply normalization to combined address column
    dataset['combined_address'] = (
            dataset['street_address1'].fillna('').apply(normalize_address) +
            dataset['street_address2'].fillna('').apply(normalize_address)
    )

    # Handle exceptions for duplicate addresses
    dupe_address_exceptions = pd.read_csv('hsip_duplicate_address_exceptions.csv')
    mask = dataset['email'].isin(dupe_address_exceptions['email'].str.lower().str.strip())
    dataset.loc[mask, 'combined_address'] = range(0, mask.sum())  # Assign unique values to exception addresses

    # Print duplicate addresses for review
    print(dataset.dropna(subset=['street_address1']).loc[
              dataset['combined_address'].duplicated(keep=False), ['name', 'email', 'street_address1']
          ])

    # Keep only the first occurrence of each unique address
    dataset = dataset.dropna(subset=['street_address1']).loc[~dataset['combined_address'].duplicated()]

    return dataset
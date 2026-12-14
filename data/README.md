# Input data (public; not stored in this repository)

The raw files are too large for GitHub (up to about 255 MB each). Download them into one input folder.

1. **SBA 7(a) loan-level FOIA data**: https://data.sba.gov/dataset/7-a-504-foia
   - `FOIA_7a_FY2010_FY2019_asof_260630.csv`
   - `FOIA_7a_FY2020_Present_asof_260630.csv`
   - The September 30, 2026 release (`..._asof_260930.csv`) is used only by `exempt_vintage_check.R`.

2. **U.S. Census Bureau ACS 5-year estimates**, county level, 2010-2020
   - Tables B17001 (poverty status), B19013 (median household income), B01003 (population)
   - Run `code/acs5_download.R` with a free API key (https://api.census.gov/data/key_signup.html).
     It saves `acs5_2010_county.txt` ... `acs5_2020_county.txt`.

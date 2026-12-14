# =====================================================================
# KSB-622 | Insights Builders | Download the Census ACS 5-year county files used by CP5
# Saves acs5_2010_county.txt ... acs5_2020_county.txt in the working folder (put them in the CP5 input folder).
# Tables: B17001 (poverty status), B19013 (median household income), B01003 (population).
# =====================================================================
key <- Sys.getenv("CENSUS_API_KEY")   # free key: https://api.census.gov/data/key_signup.html (set it with Sys.setenv(CENSUS_API_KEY = "..."))
for (y in 2010:2020) {
  url <- paste0("https://api.census.gov/data/", y, "/acs/acs5",
                "?get=NAME,B17001_001E,B17001_002E,B19013_001E,B01003_001E",
                "&for=county:*&in=state:*&key=", key)
  download.file(url, sprintf("acs5_%d_county.txt", y), quiet = TRUE)
  cat("saved", y, "\n")
}
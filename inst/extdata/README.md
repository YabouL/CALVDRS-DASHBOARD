This directory contains code and raw data used to create the processed data used in the dashboard.

To add a new year of data:

Step 1: add the new data file to the raw_data folder

Step 2: install the package (top right panel of RStudio -> Build -> Install)

Step 3: go to line 71 of `data_prep.R` and add code to read the CSV file. If any year specific data cleaning
or manipulation needs to be done, do it here.

Step 4: go to line 83 and add the new year of data to the list of years of data

Step 5: source the `data_prep.R` file (ie run the whole script by pressing button at top right of file editor panel)

Step 6: install the package again (top right panel of RStudio -> Build -> Install)

Step 7: run the app and confirm the new data is there

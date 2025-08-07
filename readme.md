# Cal VDRS Dashboard




Steps to update CalVDRS data and Dashboard

1.  Once a new year of data is available or changes are needed to the data structure, update:
    a.  code/etl_process.R
    b.  code/circumstances_etl.R (as needed)
    c.  code/mentalhealth_etl.R (as needed)
    d.  code/toxicology_etl.R (as needed)
    e.  data/participating_counties.csv (ensure that new year counties that are participating are included)

2.  Run all of code/etl_process.R. This will generate the following 5 datasets which are used in the dashboard
    - data/data_extract.csv
    - data/circumstances_counts.csv
    - data/toxicology_counts.csv
    - data/mentalhealth_counts.csv
    - data/map_data.csv
  
3. Ensure that the following are updated as well
    - code/filter.R (this contains all the attributes we consider for filters within the dashboard)
    - code/data_processing.R (this contains code for generating a side by side view of gt tables and how bar charts are generated)
    - code/circumstances.R (this script generates the bar chart on the circumstances tab)

# treeline_review
Code and data supporting the in prep. publication "Limited evidence for northward advance of Arctic treelines calls for new remote sensing approaches"

# Code
**01_literature_review** = Combine the site-level data from the Rees et al (2020) treeline review paper with new sites from studies published since 2014. Generate summary information at the site and paper levels and reproduce all figures from the manuscript. 

**02_spatial_thinning** = Apply a spatial thinning algorithm with 1000 randomized trials to all circumpolar site locations. Summarise the proportion of sites exhibiting different behaviour types across trials using the median, 5th and 95th percentiles. Plot the global proportions for all sites, and proportions within each treeline type (latitudinal vs altitudinal). 

# Datasets
/data

**all_papers_merged.csv** = Summary information for all individual papers (year, author, methodological approach) examined in this review. Includes both the Rees et al (2020) papers and papers published since 2014. 

**all_sites.csv** = All site-level information for treeline behaviour, context, location, general region, measured parameter & time period analysed. This is the rees_2020.csv and tl_sites_2014_present.csv combined and cleaned. 

**rees_2020.csv** = The site-level data downloaded from the supplementary materials in the Rees et al. (2020) publication: https://onlinelibrary.wiley.com/doi/abs/10.1111/gcb.15113

**rs_treeline_papers.csv** = Summary information for papers using some form of satellite remote sensing including sensor type, spatial resolution, temporal extent, spatial extent and the measured parameter. 

**sensors.csv** =  A list of the remote sensing platforms and their characteristics.

**tl_sites_2014_present.csv** = The site-level data collected for this review including papers published between 2014 and 2026. 

# R script for "carob"

## REJECTED
# Already included in scripts/survey/doi_10.7910_DVN_WS38SA.R (harmonized RHoMIS compilation,
#   records prefixed et_ari_2018_*, which also include rounded GPS coordinates).
# This standalone deposit lacks lon/lat and is gated behind Harvard Dataverse guestbook #186.


carob_script <- function(path) { 
  
  "
This dataset is a result of a household survey of farmers who engaged with the Africa RISING Ethiopia program, for a period of about 4 years. The purpose was to assess the degree of uptake of Africa RISING promoted interventions (farm-integration, sustainable intensification); and to evaluate possible impacts of uptake on various indicators of “sustainability”. The outcome indicators related to agricultural production, human welfare, gender roles, innovation, food security, and poverty.
"

	uri <- "doi:10.7910/DVN/TZKTCK"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=3,
		project="AfricaRising",
		publication= NA,
		data_organization = "ILRI",
		data_type="survey", 
		response_vars = "none",
		treatment_vars = "none",
		carob_contributor="Robert Hijmans",
		carob_date="2024-01-29"
	)
  
  

	return(TRUE)	
}


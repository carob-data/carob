# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# hh_income_percapita: household income per household member (currency/year)
# soil_conservation: soil conservation structures present or used

carob_script <- function(path) {

"
Survey on adoption and impact of soil and water conservation (SWC) technologies
in Kongwa and Kiteto districts of Tanzania. Data covers 580 households with
demographic, socioeconomic and farm characteristics including SWC adoption status,
farm size, household income per capita, dietary diversity score and tropical
livestock units.
"

issues <- "
	The household size is 0 to 3 in the source. It seems to be a rounded logarithm, and the actual size cannot be computed.
	Farm size and TLU are rounded to whole numbers, so that 0 can also be less than 0.5.
	The questionnaire has plots, crops, inputs, and harvests, but these data are not in the source.
	The source of the district coordinates in this script is not known. They are close to the centers of the districts.
	For 18 households, the head has lived longer in the village than their age.
"

notes <- "
	Adopters used tied ridges or fanya juu terraces in the 2019/2020 season (from the publication).
	Farm size is the land owned by the household (from the publication).
	The income is per person. The source has cut off the lowest (15000) and highest (816667) values.
	Households 485, 579 and 580 have no data and are not used.
	market_timeto is the walking time to the district market, in minutes.
	Two of these times (3000 and 3360 minutes) are not plausible and were set to NA.
	Age, sex and education are for the head of the household.
	The coordinates are for the districts. The villages of the households are not given.
	NOT PROCESSED
	productionvalueca2: value of the crop production per person
	lnT_Hh_Size: household size
	distancapita, distance_extension: walking time to the district capital and the extension office
	Total_traders, Kinship, Yearsvillage, Neighbor_adopter: number of traders and relatives, and years in the village
	acess_nonfarm, climate_infor: access to off-farm income, and to climate information
"

	uri <- "doi:10.7910/DVN/MA4OWZ"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "IITA",
		publication = "doi:10.3389/fsufs.2023.1146678",
		project = "Africa RISING",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_completion = 90,
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-06-24",
		carob_effort = NA,
		carob_LLM = "Claude Opus 5.6",
		design = NA
	)

	f <- ff[basename(ff) == "SWC_data.csv"]
	r <- read.csv(f, fileEncoding = "UTF-8-BOM", na.strings = c("", "NA"))

	# households without data
	r <- r[!is.na(r$District), ]

	d <- data.frame(
		hhid = as.character(r$HHID),
		country = "Tanzania",
		adm1 = ifelse(r$District == 1, "Dodoma", "Manyara"),
		adm2 = ifelse(r$District == 1, "Kongwa", "Kiteto"),
		longitude = ifelse(r$District == 1, 36.6104, 36.8266),
		latitude = ifelse(r$District == 1, -5.9767, -5.1963),
		geo_uncertainty = ifelse(r$District == 1, 56168, 84918),
		geo_from_source = FALSE,
		survey_year = 2020L,
		age = r$Ageh,
		sex = ifelse(r$Sexhh == 1, "male", "female"),
		education_years = r$Educationhh,
		farmland_owned = r$Farmsize,
		TLU = r$TLU,
		cooperative_member = r$hhmember_group == "Yes",
		credit_access = r$Any_credit == "Yes",
		market_timeto = r$dist_districtmarket,
		diet_diversity = r$HDDS,
		diet_diversity_metric = "HDDS",
		hh_income_percapita = r$HHincomeca_w,
		currency = "TZS",
		soil_conservation = ifelse(r$adopt_SWC == "Adopters", "tied ridges or terraces", "none"),
		on_farm = TRUE,
		is_survey = TRUE
	)
	# the household is the unit of the survey
	d$trial_id <- d$hhid

	# more than two days of walking; likely 300 and 360
	d$market_timeto[which(d$market_timeto >= 3000)] <- NA

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

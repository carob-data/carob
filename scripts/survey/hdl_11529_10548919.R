# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# social_category: caste or other social group of the household (as in the other surveys)
# farm_income_perc: percentage of the household income that comes from the farm (as in the other surveys)
# off_farm_income: income of the household from outside the farm; currency/year (checked: hh_income; that is the total)

carob_script <- function(path) {

"
Data on scoping study for laser land levelling services in the rice-wheat cropping systems of western Nepal

The data comes from a survey designed to understand the scope of LLL services in four districts of Mid- and Far-western developmental regions of Nepal Terai that are part of the IGB and have the potential to scale-up LLL. Samples were collected from the districts Banke, Bardiya, Kailali and Kanchanpur. The International Maize and Wheat Improvement Center, Nepal, led the data collection in 2015. From each district, sub-districts (Village Developmental Committees, or VDCs) were purposively selected from Cereal Systems Initiatives for South Asia (CSISA) project (https://csisa.org/) working areas. The project was operational in 10 VDCs. The sampling strategy consisted of 50 percent of samples randomly selected from the list within CSISA project area and 50 percent of samples randomly selected beyond the CSISA project areas from the same VDCs. From each VDC, 40 sample households were selected randomly, resulting in an overall sample of 400 households (40 households from 10 sub-districts of four districts). An additional six samples were collected from one of the districts due to a higher proportion of rice-wheat systems in that district, bringing the overall sample size to 406.
"

issues <- "
	There are no data for single crops. The grain yield is the sum of rice and wheat (GY_R_W_kgha) and is not used.
	The codebook has NPR/ha as the unit of the yield, and 'share of off farm income' for On_farmincome_p; that variable 
	goes down if the off-farm income goes up, so it is taken as the share of the income from the farm.
	The costs per ha are for the area of rice plus the area of wheat (this is 1.5 times the farm size for the median farm).
	The household codes (1081xxx to 1099xxx) look like those of the wheat survey of 2020 and 2021 (hdl:11529/10549036), but it is
	not known if these are the same households; this survey is from 2015.
"

notes <- "
	Survey of 406 households in 2015 on the willingness to pay for laser land levelling. One record per household.
	irrigation_cost was in NPR per farm; it is now per ha. irrigated was TRUE for all; it is now only TRUE if there was a cost for irrigation or if parcels can be irrigated.
	Education is in years (education_years), and of the head of the household, as is sex. The district is adm3 (GADM); the other surveys in Nepal have the district in adm2.
	NOT PROCESSED: the bids and answers on the price of levelling, the yield of rice plus wheat, gross revenue and margin, the area of rice and wheat,
	the cost of levelling and bunds, the area of the bunds, farming experience, migrated members, bullocks, use of four wheel tractors,
	and the opinion on water use after making bunds.
"

	uri <- "hdl:11529/10548919"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIMMYT",
		publication = "doi:10.1016/j.atech.2022.100084",
		project = "CSISA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = "Blessing Dzuda",
		carob_date = "2026-07-09",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90,
		carob_effort = 6
	)

	f <- ff[basename(ff) == "Data_LLL_ Western_Nepal.xlsx"]
	r <- carobiner::read.excel(f)

	d <- data.frame(
		hhid = as.character(r$hhid),
		trial_id = as.character(r$hhid),
		country = "Nepal",
		adm1 = c(mwr="Mid-Western", fwr="Far-Western")[r$q11b_region],
		adm3 = carobiner::fix_name(r$q11c_district, "title"),
		survey_year = 2015L,
		on_farm = TRUE,
		is_survey = TRUE,
		geo_from_source = FALSE,
		# of the head of the household
		sex = ifelse(r$sex == 1, "male", "female"),
		is_head = TRUE,
		education_years = r$education,
		social_category = ifelse(r$caste == 1, "upper caste", "lower caste"),
		hh_size = r$hh_size,
		farmland = r$farm_sizeha,
		n_fields = as.integer(r$parcles_no),
		land_tenure = ifelse(r$land_tenure == 1, "leased-in", ifelse(r$land_tenure_s == 1, "shared-in", "other")),
		# 0.0001 is used for zero
		off_farm_income = ifelse(r$Off_farmincome < 1, 0, r$Off_farmincome),
		farm_income_perc = r$On_farmincome_p,
		irrigated = r$Irrgcost_Rsha > 0 | r$parcle_rrig_p > 0,
		land_prep_cost = r$Tillcost_Rsha,
		irrigation_cost = r$Irrgcost_Rsha,
		labour_cost = r$Tot_laborcost_Rsha,
		variable_cost = r$TVC_Rsha,
		currency = "NPR"
	)

	loc <- data.frame(
		adm2 = c("Mahakali", "Seti", "Bheri", "Bheri"),
		adm3 = c("Kanchanpur", "Kailali", "Banke", "Bardiya"),
		longitude = c(80.3233, 80.8808, 81.8242, 81.4032),
		latitude = c(28.8617, 28.7416, 28.087, 28.3836),
		geo_uncertainty = c(39487, 47766, 39293, 36249),
		geo_source = "GADM 4.1, adm3"
	)
	d <- merge(d, loc, by="adm3", all.x = TRUE)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

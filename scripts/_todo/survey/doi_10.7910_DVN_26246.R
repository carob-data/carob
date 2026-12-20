# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# fungicide_molluscicide_cost: combined product cost (PHP/ha)
# fungicide_molluscicide_app_cost: combined hired application cost (PHP/ha)
# labour_cost: total labour cost (PHP/ha)
# harvest_labour_cost: hired harvesting labour cost (PHP/ha)
# threshing_labour_cost: hired threshing labour cost (PHP/ha)
# household_workers: workers in the household (count)

carob_script <- function(path) {

"
Socio-Economic Evaluation of Hybrid Rice Cultivation in the Philippines

To estimate yield and profitability of gains in the cultivation of hybrids compared to inbreds.
"

	issues <- "
	Metadata gives collection in 2005–2006. Project details labels both cropping seasons 2005.
	Verify barangay coordinate uncertainty against survey parcel locations if available.
	"

	notes <- "
	325 cost-and-return records for 128 households. RECNO identifies the household.
	Codes and units follow the Costs & Return and Household variables sheets of the XLS codebook.
	All six locations use approximate barangay points from PhilAtlas.
	Project details.xlsx cites the companion conference paper. A full text was not located.
	Missing: Planting and harvest dates, yield moisture, and fertilizer nutrient rates are unavailable.
	Not processed: Pesticide amounts, unit prices and timings have mixed units or ambiguous compound entries.
	Not processed: Grain disposal quantities lack units in the codebook.
	Not processed: Remaining operation-specific labour, food and fuel are separate budget components.
	Not processed: Household income components and other household variables without standardized equivalents.
	Not processed: Household information (roster), Farmer's perception and hybrid seed availability are separate survey modules.
	Not processed: Utilization.xlsx has parcel records without a parcel key in costs and return.xlsx.
	"

	uri <- "doi:10.7910/DVN/26246"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI",
		publication = "Hossain, M. and Cabrera, E. (2005). Socio-economic evaluation of hybrid rice cultivation at farm level in the Philippines: An analysis of farm survey data. Presented at the 36th Crop Science Society of the Philippines Scientific Conference, 8–10 May 2006, Puerto Princesa, Palawan.",
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = NA,
		response_vars = "yield;crop_price",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6",
		carob_completion = 65,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "costs and return.xlsx"]
	f2 <- ff[basename(ff) == "Household variables.xlsx"]

	r1 <- carobiner::read.excel(f1)
	r2 <- carobiner::read.excel(f2)

	# COUNT, documented in the codebook, is the unlabeled fourth column.
	# COUNT 32 is shared by two records with different varieties.
	# AREA is planted hectares. Divide totals by AREA to get per-ha values.
	# PROD is in cavans and WEIGHT is kg per cavan. The zero production is retained.
	d1 <- data.frame(
		trial_id = paste(r1$RECNO, r1[[4]], trimws(r1$VAR), sep="-"),
		hhid = as.character(r1$RECNO),
		country = "Philippines",
		adm1 = carobiner::fix_name(r1$PROV, "title"),
		location = carobiner::fix_name(r1$VIL, "title"),
		landscape_position = unname(c("1"="upland", "2"="medium land", "3"="lowland",
			"12"="upland; medium land", "23"="medium land; lowland")[as.character(r1$LANDEL)]),
		land_tenure = c("owned", "CLT holder", "share tenant", "fixed rent", "mortgaged-in")[r1$TENURE],
		farmland = r1$FSIZEha,
		season = c("wet", "dry")[r1$SEASON],
		crop = "rice",
		field_size = r1$AREA,
		variety = trimws(r1$VAR),
		variety_type = c("hybrid", "inbred")[r1$VARTYP],
		planting_method = c("direct seeding", "transplanting")[r1$MESTB],
		seed_rate = r1$SEEDQ / r1$AREA,
		seed_cost = r1$SEEDC / r1$AREA,
		transplanting_days = ifelse(r1$MESTB == 2 & r1$AGEHS > 0, r1$AGEHS, NA_real_),
		irrigation_source = unname(c("1"="canal", "2"="unknown", "3"="none",
			"12"="canal; unknown")[as.character(r1$IRRIG)]),
		irrigation_lifting = unname(c("1"="gravity", "2"="motorized pump",
			"12"="gravity; motorized pump")[as.character(r1$IRRIG)]),
		irrigated = r1$IRRIG != 3,
		irrigation_cost = (r1$IRRNIA + r1$IRFUEL + r1$IRHLC + r1$IRFOOD) / r1$AREA,
		land_prep_cost = (r1$LPRENT + r1$LPRANI + r1$LPFUEL + r1$LPHLC + r1$LPFOOD) / r1$AREA,
		planting_cost = (r1$CEBS + r1$CEPBS + r1$CETPL + r1$CEFOOD) / r1$AREA,
		fertilizer_cost = r1$FRTCST / r1$AREA,
		OM_cost = r1$OFCST / r1$AREA,
		fertilizer_app_cost = (r1$FAHLC + r1$FAFOOD) / r1$AREA,
		fertilizer_labour = (r1$FAHLD + r1$FAFLD + r1$FAELD) / r1$AREA,
		insecticide_cost = r1$INSCST / r1$AREA,
		insecticide_app_cost = r1$INSHLC / r1$AREA,
		insecticide_times = as.integer(r1$IXAPP),
		herbicide_cost = r1$HERBC / r1$AREA,
		herbicide_app_cost = r1$HHLC / r1$AREA,
		herbicide_times = as.integer(ifelse(r1$HXAPP == floor(r1$HXAPP), r1$HXAPP, NA_real_)),
		herbicide_used = r1$HXAPP > 0,
		fungicide_molluscicide_cost = r1$FUNCST / r1$AREA,
		fungicide_molluscicide_app_cost = r1$FUNHLC / r1$AREA,
		pesticide_cost = r1$PSTCST / r1$AREA,
		weeding_labour_cost = r1$HWHLC / r1$AREA,
		weeding_cost = (r1$HWHLC + r1$HWFOOD) / r1$AREA,
		labour_cost = r1$LABCST / r1$AREA,
		harvest_labour_cost = r1$HVCST / r1$AREA,
		threshing_labour_cost = r1$THHLC / r1$AREA,
		yield = r1$PROD * r1$WEIGHT / r1$AREA,
		crop_price = r1$PRIKG,
		currency = "PHP"
	)

	d2 <- data.frame(
		hhid = as.character(r2$RECNO),
		age = r2$HHAGE,
		education_years = r2$HHEDU,
		hh_size = r2$HHSIZE,
		household_workers = r2$NWORKR
	)

	# PhilAtlas barangay profiles for Cauayan, Isabela and Valencia, Bukidnon.
	# https://www.philatlas.com/luzon/r02/isabela/cauayan.html
	# https://www.philatlas.com/mindanao/r10/bukidnon/valencia.html
	# Keep the workbook spelling Nabag-o, listed as Nabago in PhilAtlas.
	dgeo <- data.frame(
		adm1 = rep(c("Isabela", "Bukidnon"), c(2, 4)),
		adm2 = rep(c("Cauayan", "Valencia"), c(2, 4)),
		location = c("San Francisco", "Alinam", "Batangan", "Sinabuagan", "Nabag-O", "Colonia"),
		latitude = c(16.8906, 16.8560, 7.9058, 7.9444, 7.9649, 7.9903),
		longitude = c(121.7929, 121.7546, 125.1172, 125.2151, 125.1559, 125.1163),
		geo_source = "PhilAtlas barangay profiles"
	)
	d1$location[d1$location == "Nabag-o"] <- "Nabag-O"
	d <- merge(d1, d2, by="hhid", all.x=TRUE, sort=FALSE)
	d <- merge(d, dgeo, by=c("adm1", "location"), all.x=TRUE, sort=FALSE)
	d$geo_from_source <- FALSE
	d$insecticide_used <- d$insecticide_times > 0
	d$yield_part <- "grain"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

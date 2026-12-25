# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Maize yield and management practices in smallholder fields in Sub-Saharan Africa (One Acre Fund, 2016-2022)

Yield and management practices data were collected from smallholders' maize fields from 2016 to 2022. All fields corresponded to maize grown in pure stands (no intercropping). Data were collected from five maize producing regions in Sub-Saharan Africa: (i) north-central Nigeria (n = 115), (ii) Rwanda and Burundi (n = 2720), (iii) central Zambia (n = 861), (iv) southwest Tanzania (n = 3710), and (v) eastern Uganda and western Kenya (n = 7367). Data were collected by One Acre Fund. About half of the fields were of farmers who subscribed to the One Acre Fund program. Maize grain yield, plant density, and row spacing were measured in two randomly placed boxes of 36 square meters at harvest. Management practices were reported by farmers. Input rates per hectare were calculated as the ratio of the farmer-reported input amount and field size.
"

issues <- "
	The data have no household or field identifier. hhid is the number of the record in the file, so that each record is treated as a different household. The same farmer may be in the data more than once (in different years).
	263 yields of 0 kg/ha were set to NA.
	The field location was recorded for 70% of the records; for the others the coordinates are those of a nearby town (21%) or of the district (9%). The data do not say which records these are, so geo_from_source is TRUE for all. Some coordinates are not on land or just across a border.
	The data providers removed outliers (yield, plant density, fertilizer rates) and records without location, without N or P data, or with atypical planting dates.
"

notes <- "
	Yield was measured with crop cuts (two boxes of 36 m2); management was reported by the farmer. The moisture content of the grain is not given in the data.
	The N, P and K rates are elemental rates computed by the data providers from the fertilizer products and the field size.
	OM_amount is the amount of compost; OM_type is 'compost', or 'compost;farmyard manure' if the compost contained manure.
	variety_type is 'hybrid' or 'OPV' (which includes local varieties, retained seed and improved open pollinated varieties). For hybrids, the year of release and the disease tolerances come from seed catalogs; variety_traits lists the tolerances.
	The planting date is missing for 3,594 records; survey_year has the year of the survey.
	season_constraint lists the reported problems: disease, pest, excess water.
	'pesticide' is mainly insecticide against fall armyworm, and is recorded as insecticide_used.
	Not processed: the type and maturity class of the hybrids (hyb_type, hyb_mat), the deviation of the planting date (plant_date_dev), and the climate, topography and soil variables that the data providers took from gridded data (cz, avg_season_gdd, avg_season_ai, avg_season_tavg, season_prec, elev, twi, soil_rzpawhc, soil_clay, soil_pH, soil_orgC, soil_ECEC).
"

	uri <- "doi:10.5281/zenodo.11122388"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=4, minor=NA,
		data_organization = "UNL;OAF",
		publication="doi:10.1038/s41467-024-48859-0",
		project=NA,
		data_type= "survey",
		design = NA,
		response_vars = "yield",
		treatment_vars = "none",
		carob_contributor= "Robert Hijmans",
		carob_date="2024-06-23",
		carob_effort = NA,
		carob_LLM = "Claude Opus 5.6"
	)

	r <- read.csv(ff[basename(ff)=="One_Acre_Fund_MEL_maize_survey_data_2016-2022.csv"], na.strings = c("", "NA"))

	d <- data.frame(
		hhid = as.character(1:nrow(r)),
		crop="maize",
		yield_part= "grain",
		variety_type = ifelse(r$hybrid, "hybrid", "OPV"),
		variety_release_year = r$hyb_yor,
		country = carobiner::fix_name(r$country, "title"),
		season=gsub(" season", "", r$season),
		planting_date=r$plant_date,
		harvest_date=r$harvest_date,
		plant_density = r$pl_m2 * 10000,
		row_spacing = r$row_spacing,
		yield=r$yield_kg_ha,
		crop_cut = TRUE,
		intercrops = "none",
		N_fertilizer = r$N_kg_ha,
		P_fertilizer = r$P_kg_ha,
		K_fertilizer = r$K_kg_ha,
		lime = r$lime_kg_ha,
		fertilization_method = c("not in hole", "in hole")[r$fert_in_hole + 1],
		latitude = r$lat,
		longitude = r$lon,
		geo_from_source = TRUE,
		weeding_done = r$weeding,
		insecticide_used = r$pesticide,
		striga_damage = r$striga,
		OM_used = r$compost,
		OM_type = ifelse(r$compost, ifelse(r$manure, "compost;farmyard manure", "compost"), "none"),
		OM_amount = r$comp_kg_ha,
		survey_year = r$year,
		on_farm= TRUE,
		is_survey = TRUE,
		yield_isfresh = TRUE,
		trial_id = "1"
	)
	d$yield[which(d$yield == 0)] <- NA
	# if it is not known whether the compost had manure
	d$OM_type[which(r$compost & is.na(r$manure))] <- "compost"

	# problems reported for the season
	cnst <- cbind(ifelse(r$disease, "disease", NA), ifelse(r$pest, "pest", NA), ifelse(r$water_excess, "excess water", NA))
	d$season_constraint <- apply(cnst, 1, function(i) paste(na.omit(i), collapse=";"))
	d$season_constraint[d$season_constraint == ""] <- "none"
	d$season_constraint[is.na(r$disease) | is.na(r$pest) | is.na(r$water_excess)] <- NA

	# disease tolerance of the hybrids
	tol <- cbind(
		ifelse(r$hyb_tol_mln, "maize lethal necrosis", NA),
		ifelse(r$hyb_tol_msv, "maize streak virus", NA),
		ifelse(r$hyb_tol_gls, "gray leaf spot", NA),
		ifelse(r$hyb_tol_nclb, "northern corn leaf blight", NA),
		ifelse(r$hyb_tol_rust, "rust", NA),
		ifelse(r$hyb_tol_ear_rot, "ear rot", NA)
	)
	d$variety_traits <- apply(tol, 1, function(i) paste(na.omit(i), collapse=";"))
	d$variety_traits[d$variety_traits != ""] <- paste("tolerant to:", d$variety_traits[d$variety_traits != ""])
	d$variety_traits[d$variety_traits == ""] <- "no disease tolerance listed"
	d$variety_traits[is.na(r$hyb_tol_mln)] <- NA

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

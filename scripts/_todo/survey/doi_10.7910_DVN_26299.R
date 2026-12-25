# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# awd_used: did the farmer practice alternate wetting and drying (AWD)?
# awd_score: AWD score of the field from transplanting to harvest (0 to 1), estimated by the researchers
# awd_class: water management class of the field ("AWD", "continuous flooding" or "combination")
# irrigation_land_prep, irrigation_seedbed, irrigation_transplanting, irrigation_growth: depth of irrigation water applied by stage (mm)
# irrigation_hours: total duration of all irrigation events (hours)
# land_prep_date, land_prep_times: date and number of times of ploughing
# land_prep_labour, planting_labour, irrigation_labour, biocide_labour, OM_labour, harvest_labour, postharvest_labour: labour by operation; family, hired and exchange (person-days/ha)

carob_script <- function(path) {

"
The Impact of AWD on rice productivity and profitability in ZIS, Hubei, China

This is a component of a big research project in China whose objective is to develop irrigation management strategies and techniques  for rice based systems that are high in water efficiency, productivity and cost effective. This research is an interdisciplinary collaboration among scientists from Wuhan University, Zhanghe irrigation System, IWMI in Sri Lanka and IRRI.  This particular study was undertaken to evaluate the impact of AWD on crop management practices and the profitability of rice production in Zhnaghe Irrigation system.
"

issues <- "
	The location of Wenjiaxiang was not found; its coordinates are those of the city of Jingmen.
	The AWD variables are not consistent: some fields with practice of AWD are classified as continuous flooding and the reverse.
	AWD scores in the source are for the growing period and from 30 days after transplanting; only the first was used.
	Some yields are high for farmers' fields (up to 13.8 t/ha in 2000); they match production / area.
	The varieties are not given.
"

notes <- "
	Survey of 60 households in two villages in the Zhanghe Irrigation System, for the rice crops of 1999 (52 fields) and 2000 (60).
	One field per household and year (file IOMERGE.xls). WJX is Wenjiaxiang.
	Yields and inputs are per ha in the source. P2O5 and K2O were converted to P and K.
	K of household 222 in 2000 (409 kg K2O/ha) was set to NA.
	planting_date is the transplanting date minus the age of the seedlings.
	Three ploughing dates that are later than the transplanting date were removed.
	Labour is in 8-hour person-days/ha; labour is the sum of all operations, including hauling and drying.
	irrigation_labour includes the maintenance of canals.
	Costs include hired labour, food for workers, machine rental and fuel. Family labour is not included.
	Prices and crop values of zero were set to NA.
	landscape_position is the position of the field in the irrigation system (upper, middle, lower or combination).
	The other survey in this area (2008; doi:10.7910/DVN/27387) has other households.
	NOT PROCESSED: number of irrigations by soil condition, type of machines and ownership.
"

	uri <- "doi:10.7910/DVN/26299"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI",
		publication = "doi:10.1007/s10333-004-0063-2",
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "IOMERGE.xls"]
	r <- carobiner::read.excel(f)

	power <- toupper(r$PWSOURCE)
	power <- gsub("COW|ANIMAL|ANI", "animal", power)
	power <- gsub("TRACTOR", "tractor", power)
	power <- gsub("tractor/animal|animal/tractor", "animal;tractor", power)

	d <- data.frame(
		hhid = as.character(r$HHCODE),
		field_id = as.character(r$PARNO),
		country = "China",
		adm1 = "Hubei",
		location = c(TUANLIN="Tuanlin", WJX="Wenjiaxiang")[r$SITE],
		longitude = c(TUANLIN=112.1761, WJX=112.200)[r$SITE],
		latitude = c(TUANLIN=30.8769, WJX=31.035)[r$SITE],
		geo_uncertainty = c(TUANLIN=10000, WJX=30000)[r$SITE],
		geo_source = c(TUANLIN="GeoNames", WJX=NA)[r$SITE],
		geo_from_source = FALSE,
		survey_year = as.integer(r$YEAR),
		season = "wet",
		landscape_position = c(UPPER="upper", MIDDLE="middle", LOWER="lower", COMBI="combination")[r$ELEV],
		crop = "rice",
		field_size = r$AREAPLT,
		land_prep_date = as.Date(r$PLDATE),
		land_prep_times = as.integer(r$PLNOTIME),
		land_prep_traction = power,
		planting_method = "transplanting",
		planting_date = as.character(as.Date(r$CEDATE) - r$SEEDAGE),
		transplanting_date = as.character(as.Date(r$CEDATE)),
		transplanting_days = r$SEEDAGE,
		harvest_date = as.character(as.Date(r$HDATE)),
		seed_rate = r$QSEEDHA,
		N_fertilizer = r$NHA,
		P_fertilizer = r$PHA / 2.29,
		K_fertilizer = r$KHA / 1.2051,
		OM_used = r$MANQTYHA > 0,
		OM_type = ifelse(r$MANQTYHA > 0, "unknown", "none"),
		OM_amount = r$MANQTYHA,
		insecticide_used = r$INSCSTHA > 0,
		herbicide_used = r$HERCSTHA > 0,
		irrigated = TRUE,
		irrigation_scheme = "Zhanghe",
		irrigation_number = as.integer(r$FREQIRRG),
		irrigation_amount = r$TOTDEPTH,
		irrigation_seedbed = r$DEPSBED,
		irrigation_land_prep = r$DEPLPREP,
		irrigation_transplanting = r$DEPTPL,
		irrigation_growth = r$DEPGROW,
		irrigation_hours = r$IRRGHOUR,
		awd_used = r$PRACTAWD == 1,
		awd_score = r$AWDSCORE,
		awd_class = c(AWD="AWD", CF="continuous flooding", COMB="combination")[r$AWDGRP],
		yield = r$YIELDHA,
		crop_price = r$PRICE,
		crop_value = r$YLDVALHA,
		currency = "CNY",
		land_prep_cost = r$LPLBCSTH + r$LPCTCOST + r$LPOTCSTH + r$LPFUELHA + r$LPMARENH,
		seed_cost = r$SEEDCSTH,
		planting_cost = r$CELBCSTH + r$TRACSTHA + r$FODCSTHA,
		fertilizer_cost = r$FERCOSTH,
		insecticide_cost = r$INSCSTHA,
		herbicide_cost = r$HERCSTHA,
		irrigation_cost = r$IRRFEEHA,
		harvest_cost = r$HTLBCSTH + r$HTMRENTH + r$HTOICSTH + r$HTFOCSTH + r$HTOCOSTH,
		land_prep_labour = r$LPFALBHA + r$LPHILBHA + r$LPEXLBHA,
		planting_labour = r$CEFLABHA + r$CEHLABHA + r$CEXLABHA,
		weeding_labour = r$HWFLABHA + r$HWHLABHA + r$HWELABHA,
		fertilizer_labour = r$CFFLABHA + r$CFHLABHA + r$CFELABHA,
		OM_labour = r$MAFLABHA + r$MAHLABHA + r$MAELABHA,
		biocide_labour = r$INFLABHA + r$INHLABHA + r$INELABHA + r$HEFLABHA + r$HEHLABHA + r$HEELABHA,
		irrigation_labour = r$IRMFLABH + r$IRAFLABH,
		harvest_labour = r$HTFABHA + r$HTHLABHA + r$HTELABHA,
		postharvest_labour = r$HDCFLABH + r$HDCHLABH + r$HDCELABH
	)
	d$labour <- rowSums(d[grep("_labour$", names(d))])

	d$K_fertilizer[d$K_fertilizer > 300] <- NA
	d$crop_price[d$crop_price == 0] <- NA
	d$crop_value[d$crop_value == 0] <- NA
	d$land_prep_date[d$land_prep_date > as.Date(d$transplanting_date)] <- NA
	d$land_prep_date <- as.character(d$land_prep_date)

	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

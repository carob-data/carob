# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# irrigation_payment_method: water-market payment contract (hourly with farmer fuel, seasonal with farmer fuel, seasonal flat rate, crop share); checked terminag irrigation_* and economic variables.

carob_script <- function(path) {

"
Understanding clients, providers and the institutional dimensions of irrigation services in developing countries: A study of water markets in Bangladesh

The average Bangladeshi consumes more than 171kg of rice per year. Despite the is ranked 93rd among 239 countries of the world in terms of the physical size, the country is the 8th largest populace country in terms of the total population which is more than 164 million in 2017. Bangladesh has nonetheless largely achieved rice self-sufficiency. This development has been enabled in part by the rapid proliferation of small-scale irrigation pumps that enabled double rice cropping, as well as by a commercialized and competitive market system in which farmers purchase water from irrigation service providers. Excess groundwater abstraction in areas of high shallow tube-well density and increased fuel costs for pumping have however questioned the sustainability of Bangladesh's groundwater irrigation economy. To ensure sustainability, cost-saving agronomic methods can be widely deployed aligning with policies, markets, and farmers' incentives. We consequently studied the different institutions and water-pricing methods for irrigation services that have emerged in Bangladesh, each of which varies in their incentive structure for water conservation, and the level of economic risk involved for farmers and service providers. Using primary data collected from 139 irrigation service providers and 556 client farmers, we empirically examine the structure of irrigation services (hourly, seasonal with/without client pump fuel and crop sharing) and associated market and institutional dimensions. Our findings demonstrate that competition among pump owners, social capital and personal relationships, and economic and agronomic risk perceptions of both pump owners and farmers significantly influence the structure of irrigation service and water pricing method. Greater competition among pump owners increases the likelihood of hourly services and reduces the likelihood of crop-sharing arrangements. Based on these findings, we explore some policy implications for enhancing irrigation services and sustainability in Bangladesh.
"

	issues <- "
	Extreme boro rice yields (20 rows > 12 t/ha, max 34,306 kg/ha on small plots) are kept as reported.
	"

	notes <- "
	Survey of 556 boro rice client farmers buying irrigation from water-market providers in Bangladesh (2013/14).
	Administrative names reconciled to GADM 4.1 (Jamalpur moved to Mymensingh division; upazila names standardized).
	Irrigated land (iriland) is in decimals (tland/landfha = 247 exact across all rows); converted by /247 to ha.
	Pump power (hpp) is converted from horsepower to kW (* 0.746); alcost and phafu are joined from 07052019all.dta.
	Seven GPS points falling in water or India (typos in Char Fasson, Sharsha, Kala Para) replaced with GADM adm3 centroids.
	Not processed: 07052019serviceprovider.dta: business interviews of 139 irrigation service providers (no client crop yield records).
	Not processed: Provider pricing rationale, social-capital/risk indices, regression dummies, and unlabelled numeric codes (HH_water, occupation).
	Not processed: Non-agricultural GIS land-type classes (Forest, Rivers, Settlement, Water Bodies) omitted from land_type.
	Not processed: farmers.do, serviceprovider.do, descriptivetables.do: Stata analysis scripts (inspected for variable definitions).
	"

	uri <- "hdl:11529/10548186"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=5,
		data_organization = "CIMMYT",
		publication = "doi:10.1016/j.agwat.2019.05.038",
		project = "CSISA-MI",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 65,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "07052019clientfarmer.dta"]
	f2 <- ff[basename(ff) == "07052019all.dta"]

	# r1: client farmer survey (boro rice yield, farm area, demographics, soil/land, GPS)
	r1 <- carobiner::read.dta(f1)
	# r2: combined client-farmer analysis table (adds total variable cost alcost and fuel L/ha phafu)
	r2 <- carobiner::read.dta(f2)

	# Standardize administrative names to GADM 4.1
	adm1 <- carobiner::fix_name(as.character(r1$divi), "title")
	adm2 <- carobiner::fix_name(as.character(r1$district), "title")
	adm2[adm2 == "Jhalokathi"] <- "Jhalokati"
	adm1[adm2 == "Jamalpur"] <- "Mymensingh"

	adm3_raw <- trimws(as.character(r1$subdistrict))
	adm3_map <- c(
		"Babuganj" = "Babuganj",
		"Barisal Sadar" = "Barisal Sadar (Kotwali)",
		"Birol" = "Biral",
		"Charfashion" = "Char Fasson",
		"JhalokathiSadar" = "Jhalokati Sadar",
		"Kalkini" = "Kalkini",
		"kolapara" = "Kala Para",
		"Madripur Sadar" = "Madaripur Sadar",
		"Melandaha" = "Melandaha",
		"Najirpur" = "Nazirpur",
		"Sharsha" = "Sharsha",
		"Wazirpur" = "Wazirpur"
	)
	adm3 <- unname(adm3_map[adm3_raw])

	# Standardize soil texture, drainage, and land type
	stex_map <- c(
		"Clay" = "clay",
		"Loam" = "loam",
		"Silt Loam" = "silty loam",
		"Silty Clay" = "silty clay",
		"Silty Clay Loam" = "silty clay loam"
	)
	stex <- unname(stex_map[trimws(as.character(r1$stex))])

	dclass_map <- c(
		"Imperfectly Drained" = "somewhat poorly drained",
		"Mixed Imperfectly Drained & Poorly Drained" = "somewhat poorly drained; poorly drained",
		"Mixed Poorly Drained & Very Poorly Drained" = "poorly drained; very poorly drained",
		"Mostly Poorly Drained" = "poorly drained",
		"Poorly Drained" = "poorly drained",
		"Very Poorly Drained" = "very poorly drained"
	)
	drain <- unname(dclass_map[trimws(as.character(r1$dclass))])

	ltype_map <- c(
		"High Land" = "high",
		"Medium High Land" = "medium high",
		"Medium Low Land" = "medium low",
		"Low Land" = "low"
	)
	ltype <- unname(ltype_map[trimws(as.character(r1$ltype))])

	meth_map <- c(
		"0" = "hourly with farmer fuel",
		"1" = "seasonal with farmer fuel",
		"2" = "seasonal flat rate",
		"3" = "crop share"
	)

	d1 <- data.frame(
		country = "Bangladesh",
		adm1 = adm1,
		adm2 = adm2,
		adm3 = adm3,
		latitude = as.numeric(r1$hh_latitud),
		longitude = as.numeric(r1$hh_longitu),
		elevation = as.numeric(r1$altitud__m),
		hhid = as.character(r1$hh_id),
		trial_id = as.character(r1$hh_id),
		crop = "rice",
		season = "boro",
		planting_date = "2014",
		yield_part = "grain",
		yield = as.numeric(r1$yield),
		yield_isfresh = TRUE,
		field_size = as.numeric(r1$boroha),
		cropland = as.numeric(r1$landfha),
		# iriland is in decimals (verified tland / landfha = 247 exactly across all rows)
		land_irrigated = as.numeric(r1$iriland) / 247,
		hh_size = as.numeric(r1$tmem),
		sex = ifelse(r1$sex == 1, "male", ifelse(r1$sex == 0, "female", NA_character_)),
		age = as.numeric(r1$age),
		education_years = as.numeric(r1$educ),
		electricity = ifelse(r1$HH_electricity == 1, TRUE, ifelse(r1$HH_electricity == 0, FALSE, NA)),
		sanitation = ifelse(r1$HH_toilet == 1, "toilet inside home", ifelse(r1$HH_toilet == 0, "no toilet inside home", NA_character_)),
		market_distance = as.numeric(r1$disnmarket),
		soil_texture = stex,
		soil_drainage = drain,
		land_type = ltype,
		irrigated = TRUE,
		irrigation_source = ifelse(r1$llp == 1, "surface water", ifelse(r1$llp == 0, "groundwater", NA_character_)),
		irrigation_lifting = ifelse(!is.na(r1$elecbill) & r1$elecbill > 0, "electric pump", "motorized pump"),
		# Pump power converted from horsepower (hp) to kW (1 hp = 0.746 kW)
		pump_power = as.numeric(r1$hpp) * 0.746,
		irrigation_cost = as.numeric(r1$irixpha),
		irrigation_payment_method = unname(meth_map[as.character(r1$method)]),
		currency = "BDT",
		on_farm = TRUE,
		is_survey = TRUE,
		geo_from_source = TRUE,
		geo_source = "source GPS",
		geo_uncertainty = NA_real_,
		stringsAsFactors = FALSE
	)

	# d2: total production variable cost and seasonal fuel use per ha from r2
	d2 <- data.frame(
		hhid = as.character(r2$hh_id),
		variable_cost = as.numeric(r2$alcost),
		irrigation_fuel = as.numeric(r2$phafu),
		stringsAsFactors = FALSE
	)

	d <- merge(d1, d2, by="hhid", all.x=TRUE)

	# Replace 7 GPS coordinates falling outside Bangladesh land (water/India typos) with GADM 4.1 adm3 centroids
	fix_pts <- data.frame(
		hhid = c("9402", "10401", "28101", "28104", "30101", "31102", "32302"),
		lat_fix = c(23.0445, 23.0445, 21.9366, 21.9366, 22.1028, 22.1028, 22.1028),
		lon_fix = c(88.9416, 88.9416, 90.2196, 90.2196, 90.6983, 90.6983, 90.6983),
		unc_fix = c(12000, 12000, 15000, 15000, 18000, 18000, 18000),
		stringsAsFactors = FALSE
	)
	d <- merge(d, fix_pts, by="hhid", all.x=TRUE)
	rep_gps <- !is.na(d$lat_fix)
	d$latitude[rep_gps] <- d$lat_fix[rep_gps]
	d$longitude[rep_gps] <- d$lon_fix[rep_gps]
	d$geo_from_source[rep_gps] <- FALSE
	d$geo_source[rep_gps] <- "GADM 4.1, adm3"
	d$geo_uncertainty[rep_gps] <- d$unc_fix[rep_gps]
	d$lat_fix <- NULL
	d$lon_fix <- NULL
	d$unc_fix <- NULL

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

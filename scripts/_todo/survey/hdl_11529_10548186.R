# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# irrigation_payment_method: contract between the farmer and the owner of the pump (checked: irrigation_cost)

carob_script <- function(path) {

"
Understanding clients, providers and the institutional dimensions of irrigation services in developing countries: A study of water markets in Bangladesh

The average Bangladeshi consumes more than 171kg of rice per year. Despite the is ranked 93rd among 239 countries of the world in terms of the physical size, the country is the 8th largest populace country in terms of the total population which is more than 164 million in 2017. Bangladesh has nonetheless largely achieved rice self-sufficiency. This development has been enabled in part by the rapid proliferation of small-scale irrigation pumps that enabled double rice cropping, as well as by a commercialized and competitive market system in which farmers purchase water from irrigation service providers. Excess groundwater abstraction in areas of high shallow tube-well density and increased fuel costs for pumping have however questioned the sustainability of Bangladesh's groundwater irrigation economy. To ensure sustainability, cost-saving agronomic methods can be widely deployed aligning with policies, markets, and farmers' incentives. We consequently studied the different institutions and water-pricing methods for irrigation services that have emerged in Bangladesh, each of which varies in their incentive structure for water conservation, and the level of economic risk involved for farmers and service providers. Using primary data collected from 139 irrigation service providers and 556 client farmers, we empirically examine the structure of irrigation services (hourly, seasonal with/without client pump fuel and crop sharing) and associated market and institutional dimensions. Our findings demonstrate that competition among pump owners, social capital and personal relationships, and economic and agronomic risk perceptions of both pump owners and farmers significantly influence the structure of irrigation service and water pricing method. Greater competition among pump owners increases the likelihood of hourly services and reduces the likelihood of crop-sharing arrangements. Based on these findings, we explore some policy implications for enhancing irrigation services and sustainability in Bangladesh.
"

issues <- "
	12 yields were above 14 t/ha (up to 34 t/ha), which is not possible for rice; set to NA.
	Irrigation costs of up to 592800 BDT/ha are in the data; costs above 100000 were set to NA, also in variable_cost.
	Soil and land type are from a map, for the coordinates of the household; they are not observations of the field.
	Eleven households have coordinates far from their upazila.
"

notes <- "
	Households that bought water for boro rice in 2013/14, four farmers for each of 139 pump owners.
	yield is the reported production divided by the boro rice area. Zero harvests (3) were set to NA.
	The irrigation cost includes the fuel paid for by the farmer. The variable cost includes inputs and irrigation.
	irrigation_fuel is for the pump (total fuel divided by the area served); values above 1500 L/ha were set to NA.
	Farm size was in decimals (247 per ha, as in the data). Pump power was in horse power.
	Coordinates far from the upazila were replaced by the median of the other households in the upazila.
	Upazila names are as in GADM 4.1. Jamalpur is now in the Mymensingh division.
	Mixed soil drainage classes that include 'poorly drained' have that class.
	NOT PROCESSED: interviews of the pump owners, social relations, risk perception, food security, credit constraint, house.
	MISSING: varieties, fertilizer and other inputs (only the total cost), planting and harvest dates.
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
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 80
	)

	r1 <- carobiner::read.dta(ff[basename(ff) == "07052019clientfarmer.dta"])
	## the same farmers, with the total cost and fuel use
	r2 <- carobiner::read.dta(ff[basename(ff) == "07052019all.dta"])
	r <- merge(r1, r2[, c("hh_id", "alcost", "phafu")], by="hh_id")

	upazila <- c("Barisal Sadar"="Barisal Sadar (Kotwali)", "Birol"="Biral", "Charfashion"="Char Fasson", "JhalokathiSadar"="Jhalokati Sadar",
		"kolapara"="Kala Para", "Madripur Sadar"="Madaripur Sadar", "Najirpur"="Nazirpur")

	d <- data.frame(
		country = "Bangladesh",
		adm1 = ifelse(r$district == "Jamalpur", "Mymensingh", r$divi),
		adm2 = gsub("Jhalokathi", "Jhalokati", r$district),
		adm3 = ifelse(r$subdistrict %in% names(upazila), upazila[r$subdistrict], r$subdistrict),
		latitude = r$hh_latitud,
		longitude = r$hh_longitu,
		geo_from_source = TRUE,
		elevation = r$altitud__m,
		hhid = as.character(r$hh_id),
		trial_id = as.character(r$hh_id),
		crop = "rice",
		season = "boro",
		planting_date = "2014",
		yield = ifelse((r$yield == 0) | (r$yield > 14000), NA, r$yield),
		yield_part = "grain",
		yield_isfresh = TRUE,
		field_size = r$boroha,
		cropland = r$landfha,
		land_irrigated = r$iriland / 247,
		hh_size = r$tmem,
		sex = c("female", "male")[r$sex + 1],
		age = r$age,
		education_years = r$educ,
		electricity = r$HH_electricity == 1,
		market_distance = r$disnmarket,
		soil_texture = c("Clay"="clay", "Loam"="loam", "Silt Loam"="silty loam", "Silty Clay"="silty clay",
			"Silty Clay Loam"="silty clay loam")[r$stex],
		soil_drainage = c("Imperfectly Drained"="somewhat poorly drained", "Mixed Imperfectly Drained & Poorly Drained"="poorly drained",
			"Mixed Poorly Drained & Very Poorly Drained"="poorly drained", "Mostly Poorly Drained"="poorly drained",
			"Poorly Drained"="poorly drained", "Very Poorly Drained"="very poorly drained")[r$dclass],
		## other classes, such as 'settlement', are NA
		land_type = c("High Land"="high", "Medium High Land"="medium high", "Medium Low Land"="medium low", "Low Land"="low")[r$ltype],
		irrigated = TRUE,
		irrigation_source = c("groundwater", "surface water")[r$llp + 1], # shallow tube well or low-lift pump
		irrigation_lifting = ifelse(r$elecbill > 0, "electric pump", "diesel pump"),
		pump_power = r$hpp * 0.746,
		irrigation_payment_method = c("hourly, fuel by farmer", "seasonal, fuel by farmer", "seasonal", "crop share")[r$method + 1],
		irrigation_cost = ifelse(r$irixpha > 100000, NA, r$irixpha),
		irrigation_fuel = ifelse(r$phafu > 1500, NA, r$phafu),
		variable_cost = ifelse(r$irixpha > 100000, NA, r$alcost),
		currency = "BDT",
		on_farm = TRUE,
		is_survey = TRUE
	)

	## typing error in one longitude
	i <- d$hhid == "8101"
	d$longitude[i] <- d$longitude[i] + 1

	i <- d$hhid %in% c("8401", "9402", "10401", "14102", "17101", "28101", "28104", "30101", "31102", "32302")
	d$latitude[i] <- tapply(d$latitude[!i], d$adm3[!i], median)[d$adm3[i]]
	d$longitude[i] <- tapply(d$longitude[!i], d$adm3[!i], median)[d$adm3[i]]
	d$geo_from_source[i] <- FALSE
	d$geo_source <- ifelse(i, "median of the households in the upazila", NA)
	d$geo_uncertainty <- ifelse(i, 15000, NA)
	d[i, c("elevation", "soil_texture", "soil_drainage", "land_type")] <- NA

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

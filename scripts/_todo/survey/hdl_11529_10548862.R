# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# None.

carob_script <- function(path) {

"
Varietal turn-over and their effect on yield and food security - evidence from 20 years of household surveys in Kenya

The International Maize and Wheat Improvement Centre (CIMMYT), in collaboration with the Kenya Agriculture and Livestock Research Organization (KALRO) (previously the Kenya Agricultural Research Institute or KARI), conducted four nationally representative household surveys in the major maize growing areas during the last 30 years. All surveys used the same two-stage stratified design with maize production zones or agroecological zones (AEZs) as strata, census clusters or sublocations as primary sampling units, and maize-growing households as secondary sampling units. The first survey was conducted in 1992 and covered 79 clusters totaling 1397 farmers. This survey also defined the six AEZs, going from East to West, as the Coastal Lowlands, the Dry Mid-Altitude zone, the Dry Transitional zone, the Moist Transitional zone, the High Tropics, and the Moist-Mid Altitude zone. The second survey, conducted in 2002, covered 185 sublocations based on the 1999 census, with 1652 households. The third survey, of 2010, covered 120 sublocations with 1341 households while the fourth survey, of 2012, interviewed the same farmers with a replacement of 20% of randomly sampled households.
"

issues <- "
	Age of the household head, elevation and annual rainfall are not in the same row order as the other variables; not used.
	For the 1095 households in both 2010 and 2013 the correlation of these is 0; it is 1 for market distance and 0.6 for education.
	They are also not related to the zone or the sublocation (elevation has the same range in the coastal lowlands and the high tropics).
	The authors may be able to provide the correct order.
	The names of the fertilizers are not in the data.
	2002 has 131 households without the name of the sublocation; location has the name of the zone.
	Eight sublocations of 1992 have households in two zones; probably two clusters with the same name.
	The survey called '2012' in the description has the year 2013 in the data.
"

notes <- "
	Maize production of households in four surveys: 1992, 2002, 2010 and 2013.
	Yield is for the whole maize area of the household.
	hhid is the same for the 1095 households that were in both 2010 and 2013. Households of 1992 and 2002 are different ones.
	Yields of zero, or below 10 kg/ha, or above 15000 kg/ha were set to NA (667 households).
	fertilizer_amount is the product. N, P and K are NA if fertilizer was used because the products are unknown.
	Fertilizer rates above 1000 kg/ha were set to NA.
	Some large farms (up to 412 ha of maize in 1992) are in the survey.
	Owned land of more than 1500 ha, a household size of 0, 71 years of education, and a market at more than 50 km were set to NA.
	Coordinates are the center of the ward with the same name as the sublocation (GADM 4.1), if that is in the same zone.
	The other coordinates are the approximate center of the zone. A zone is up to 500 km long.
	NOT PROCESSED: seasonally weighted totals, sampling weights, average age of the varieties, and area by origin of the seed.
	NOT PROCESSED: food insecurity scores, extension, ownership of cattle and oxen.
	MISSING: names of varieties, planting and harvest dates, coordinates.
"

	uri <- "hdl:11529/10548862"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIMMYT;KALRO",
		publication = NA,
		project = NA,
		design = "two-stage stratified sample",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	f <- ff[basename(ff) == "1992_2013_DATA_Kenya Maize HH survey v9_curated.sav"]
	r <- as.data.frame(haven::zap_labels(haven::read_sav(f)))

	d <- data.frame(
		country = "Kenya",
		location = carobiner::fix_name(gsub("_", " ", r$SUBLOCAT), "title"),
		hhid = as.character(r$UNID),
		trial_id = paste0(r$UNID, "-", r$YEAR),
		planting_date = as.character(r$YEAR),
		crop = "maize",
		field_size = r$MAIZE_A_HA,
		yield = r$MAIZE_Y_KH,
		yield_part = "grain",
		yield_isfresh = TRUE,
		variety_type = c("local", "improved")[r$IMPV_USED + 1],
		fertilizer_used = r$FERT_USE == 1,
		fertilizer_amount = ifelse(r$FERT_D_KH > 1000, NA, r$FERT_D_KH),
		N_fertilizer = ifelse(r$FERT_USE == 1, NA, 0),
		P_fertilizer = ifelse(r$FERT_USE == 1, NA, 0),
		K_fertilizer = ifelse(r$FERT_USE == 1, NA, 0),
		sex = c("male", "female")[r$Fem_hhh + 1],
		education_years = ifelse(r$EDUCTN > 30, NA, r$EDUCTN),
		hh_size = ifelse(r$HH_SIZE == 0, NA, r$HH_SIZE),
		farmland_owned = ifelse(r$LAND_OWN > 1500, NA, r$LAND_OWN),
		cropland = ifelse(r$LAND_CUL > 0, r$LAND_CUL, NA),
		market_distance = ifelse(r$DISTANCE > 50, NA, r$DISTANCE),
		credit_access = r$CREDIT == 1,
		on_farm = TRUE,
		is_survey = TRUE,
		geo_from_source = FALSE
	)
	d$yield[(d$yield < 10) | (d$yield > 15000)] <- NA

	## approximate centers of the zones
	zones <- data.frame(
		zone = 1:6,
		name = c("Coastal Lowlands", "Dry Mid-Altitude", "Dry Transitional", "Moist Transitional", "High Tropics", "Moist Mid-Altitude"),
		longitude = c(39.6, 37.8, 37.2, 35.8, 35.6, 34.4),
		latitude = c(-3.8, -1.8, -1.5, 0.2, 0, -0.2),
		geo_uncertainty = c(150000, 150000, 100000, 250000, 200000, 120000)
	)
	i <- match(r$AEZ, zones$zone)
	d$longitude <- zones$longitude[i]
	d$latitude <- zones$latitude[i]
	d$geo_uncertainty <- zones$geo_uncertainty[i]
	d$geo_source <- "LLM memory; center of the agro-ecological zone"
	d$location <- ifelse(is.na(d$location) | (d$location == ""), paste(zones$name[i], "zone"), d$location)

	## wards (GADM 4.1, level 3) with the same name as a sublocation
	wards <- data.frame(
		location = c("Dabaso", "Gongoni", "Jilore", "Junju", "Kibarani", "Kinondo", "Gatunga", "Katangi",
			"Kithimani", "Kivaa", "Ndithini", "Waita", "Mitaboni", "Muthwani", "Bokoli", "Kabisaga",
			"Kapomboi", "Kiminini", "Kwanza", "Matulo", "Saboti", "Sigowet", "Siongiroi", "Tongaren",
			"Bahati", "Elburgon", "Geta", "Kabazi", "Kapsoya", "Moiben", "Molo", "Nessuit",
			"Olorropil", "Sirikwa", "Sogoo", "Kajulu", "Kapsimotwo", "Kasgunga"),
		adm1 = c("Kilifi", "Kilifi", "Kilifi", "Kilifi", "Kilifi", "Kwale", "Tharaka-Nithi", "Machakos",
			"Machakos", "Machakos", "Machakos", "Kitui", "Machakos", "Machakos", "Bungoma", "Nandi",
			"Trans Nzoia", "Trans Nzoia", "Trans Nzoia", "Bungoma", "Trans Nzoia", "Kericho", "Bomet", "Bungoma",
			"Nakuru", "Nakuru", "Nyandarua", "Nakuru", "Uasin Gishu", "Uasin Gishu", "Nakuru", "Nakuru",
			"Narok", "Nakuru", "Narok", "Kisumu", "Nandi", "Homa Bay"),
		longitude = c(39.967, 40.104, 39.870, 39.776, 39.813, 39.490, 38.113, 37.727,
			37.461, 37.763, 37.356, 38.144, 37.263, 37.127, 34.688, 35.138,
			35.028, 34.965, 34.966, 34.731, 34.812, 35.063, 35.181, 34.961,
			36.144, 35.814, 36.588, 36.179, 35.314, 35.361, 35.745, 35.901,
			35.930, 35.671, 35.599, 34.783, 35.181, 34.234),
		latitude = c(-3.302, -2.975, -3.232, -3.824, -3.565, -4.380, -0.125, -1.419,
			-1.173, -0.950, -0.869, -0.814, -1.364, -1.364, 0.673, 0.437,
			1.132, 0.907, 1.215, 0.622, 0.951, -0.430, -0.887, 0.796,
			-0.158, -0.304, -0.416, -0.084, 0.523, 0.786, -0.215, -0.414,
			-0.797, -0.270, -0.803, -0.017, 0.061, -0.442),
		geo_uncertainty = c(10000, 15000, 23000, 10000, 8500, 9300, 23000, 12000,
			15000, 20000, 15000, 19000, 8800, 21000, 9000, 11000,
			11000, 14000, 11000, 5000, 12000, 8400, 10000, 6000,
			8900, 14000, 7700, 18000, 4700, 11000, 8900, 13000,
			26000, 8100, 8300, 7500, 10000, 9700)
	)
	i <- match(d$location, wards$location)
	j <- !is.na(i)
	d$adm1 <- wards$adm1[i]
	d$longitude[j] <- wards$longitude[i[j]]
	d$latitude[j] <- wards$latitude[i[j]]
	d$geo_uncertainty[j] <- wards$geo_uncertainty[i[j]]
	d$geo_source[j] <- "GADM 4.1, center of the ward"

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

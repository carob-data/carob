# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# case_study: maca cropping system or cultivated pasture study system (checked land_use, crop_system, treatment)
# soil_d15N: soil nitrogen stable isotope ratio delta-15N by IRMS, per mil (checked variables_soil.csv, variables_soillife.csv)
# soil_d13C: soil organic carbon stable isotope ratio delta-13C by IRMS, per mil (checked variables_soil.csv, variables_soillife.csv)

carob_script <- function(path) {

"
Replication data for: Land Use Effects on Soil Fertility and Nutrient Cycling in the Peruvian High-Andean Puna Grasslands
"

	issues <- "
	Sampling depth for chemical analyses is not stated in the data dictionary (bulk density core is 15-20 cm).
	Bray-1 P (max 517.2 mg/kg) and total N (max 10860 mg/kg) exceed terminag maxima on organic-rich/manured Puna soils; kept as reported.
	\"maca\" (crop) and \"sheep manure\" (OM_type) are not yet in terminag controlled vocabularies; kept as exact terms.
	"

	notes <- "
	Soil fertility under maca, fallow, native grassland, and cultivated pasture in the Lake Junín / Chinchaycocha basin, Peru (Rolando et al., 2018, doi:10.2136/sssaj2017.07.0238).
	X and Y are WGS84 UTM Zone 18S (EPSG:32718), converted to decimal degrees (-76.21 to -75.87 E, -11.38 to -10.99 S).
	TOC (%) -> soil_SOC; TN (%) -> soil_N_total (mg/kg, * 10000); Bray-1 P (mg/kg) -> soil_P (Bray1); Ca, Mg, K, Na, Al+H, CEC are cmol(+)/kg (NH4OAc pH 7).
	Soil D15N and D13SOC (IRMS, per mil) are stored as soil_d15N and soil_d13C; Slope (degrees) -> land_slope; Cover (%) -> ground_cover.
	Where Fertilization is \"No\", OM_used = FALSE, OM_amount = 0, OM_type = \"none\"; \"Did not answer\" is NA. Manure rate (Mg/ha/yr) -> kg/ha (* 1000).
	Maca.yield (Mg/ha/yr, farmer estimate for previous season on 8 maca plots) -> yield (kg/ha, * 1000) with crop = \"maca\" and yield_part = \"roots\".
	Not processed: Paires: paired-plot ANOVA block label.
	Not processed: Land use years: years under current land use.
	Not processed: Carbonates: presence dummy (Yes/No) with no quantitative unit.
	Not processed: NH4-N and NO3-N: 14-day incubation mineralization rates (ug/cm2/day), not soil concentrations.
	Not processed: TOC:N ratio: derived ratio of already-mapped TOC and TN.
	Not processed: WSA: soil water stable aggregates (%).
	Not processed: BG biomass, AG biomass, Total biomass, Ntotal, N15.R: greenhouse pot-experiment guineagrass bioassay (g/pot).
	Not processed: Data_dictionary.xls: codebook, not an observation table.
	"

	uri <- "doi:10.21223/P3/W2M5KJ"
	group <- "soil_samples"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP; UFL",
		publication = "doi:10.2136/sssaj2017.07.0238",
		project = NA,
		design = NA,
		data_type = "survey",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 70,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Database_fertility.csv"]
	r <- read.csv(f, check.names=FALSE)

	# Inverse Transverse Mercator (WGS84 UTM Zone 18S -> decimal lon/lat)
	utm18s_to_ll <- function(x, y) {
		a <- 6378137.0
		fl <- 1 / 298.257223563
		e2 <- 2 * fl - fl^2
		ep2 <- e2 / (1 - e2)
		k0 <- 0.9996
		lon0 <- -75 * pi / 180
		x <- x - 500000.0
		y <- y - 10000000.0
		M <- y / k0
		mu <- M / (a * (1 - e2 / 4 - 3 * e2^2 / 64 - 5 * e2^3 / 256))
		e1 <- (1 - sqrt(1 - e2)) / (1 + sqrt(1 - e2))
		phi1 <- mu + (3 * e1 / 2 - 27 * e1^3 / 32) * sin(2 * mu) +
			(21 * e1^2 / 16 - 55 * e1^4 / 32) * sin(4 * mu) +
			(151 * e1^3 / 96) * sin(6 * mu) + (1097 * e1^4 / 512) * sin(8 * mu)
		N1 <- a / sqrt(1 - e2 * sin(phi1)^2)
		T1 <- tan(phi1)^2
		C1 <- ep2 * cos(phi1)^2
		R1 <- a * (1 - e2) / (1 - e2 * sin(phi1)^2)^1.5
		D <- x / (N1 * k0)
		lat <- phi1 - (N1 * tan(phi1) / R1) * (D^2 / 2 -
			(5 + 3 * T1 + 10 * C1 - 4 * C1^2 - 9 * ep2) * D^4 / 24 +
			(61 + 90 * T1 + 298 * C1 + 45 * T1^2 - 252 * ep2 - 3 * C1^2) * D^6 / 720)
		lon <- lon0 + (D - (1 + 2 * T1 + C1) * D^3 / 6 +
			(5 - 2 * C1 + 28 * T1 - 3 * C1^2 + 8 * ep2 + 24 * T1^2) * D^5 / 120) / cos(phi1)
		data.frame(longitude = lon * 180 / pi, latitude = lat * 180 / pi)
	}

	ll <- utm18s_to_ll(as.numeric(r$X), as.numeric(r$Y))
	qty <- trimws(as.character(r[["Fertilization quantity"]]))
	qty[qty %in% c("Did not answer", "NA", "")] <- NA_character_
	fert <- trimws(as.character(r$Fertilization))
	rate <- as.numeric(qty)
	rate[which(fert == "No")] <- 0
	manure <- trimws(as.character(r[["Fertilization type"]]))
	manure[manure %in% c("No", "NA", "")] <- NA_character_
	om_map <- c("Guano manure" = "guano", "Chicken manure" = "poultry manure", "Sheep manure" = "sheep manure")
	om_type <- unname(om_map[manure])
	om_type[which(fert == "No")] <- "none"

	land <- trimws(as.character(r[["Land use"]]))
	yld <- as.numeric(r$Maca.yield) * 1000
	yld[which(land != "Maca cropland")] <- NA_real_

	d <- data.frame(
		trial_id = "Junin_puna_fertility",
		sample_id = as.character(r$ID),
		country = "Peru",
		adm1 = "Junín",
		location = carobiner::fix_name(r$Location, "title"),
		longitude = round(ll$longitude, 5),
		latitude = round(ll$latitude, 5),
		land_use = land,
		case_study = trimws(as.character(r[["Case Study"]])),
		land_slope = as.numeric(r$Slope),
		ground_cover = as.numeric(r$Cover),
		crop = ifelse(land == "Maca cropland", "maca", NA_character_),
		yield = yld,
		yield_part = ifelse(!is.na(yld), "roots", NA_character_),
		OM_used = ifelse(fert == "Yes", TRUE, ifelse(fert == "No", FALSE, NA)),
		OM_type = om_type,
		OM_amount = rate * 1000,
		soil_pH = as.numeric(r$pH),
		soil_sand = as.numeric(r$Sand),
		soil_silt = as.numeric(r$Silt),
		soil_clay = as.numeric(r$Clay),
		soil_bd = as.numeric(r[["Bulk density"]]),
		soil_SOC = as.numeric(r$TOC),
		soil_N_total = as.numeric(r$TN) * 10000,
		soil_d15N = as.numeric(r$D15N),
		soil_d13C = as.numeric(r$D13SOC),
		soil_P = as.numeric(r[["Bray1-P"]]),
		soil_P_method = "Bray1",
		soil_CEC = as.numeric(r$CEC),
		soil_Ca_exch = as.numeric(r$Ca),
		soil_Mg_exch = as.numeric(r$Mg),
		soil_K_exch = as.numeric(r$K),
		soil_Na_exch = as.numeric(r$Na),
		soil_ex_acidity = as.numeric(r[["Al and H"]]),
		on_farm = TRUE,
		is_survey = TRUE,
		geo_from_source = TRUE
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

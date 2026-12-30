# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Duplicate of hdl:11529/10548390, which is kept. The same 208 plots, with the same yields and soil data (the data file is the same).
# 10548390 has more variables. The total biomass is there as fwy_total; the dmy_total in this script is that value x 0.875.
# The coordinates in 10548390 are rounded to 0.1 degree. The estimated coordinates of the villages in this script could be more precise.

carob_script <- function(path) {

"Performance trials (N=52) in two zones (West Shewa and Jimma) in Ethiopia. Trials comprise four nutrient management treatments, namely control with zero fertilizer ; and three fertilizer recommendations to achieve the same  target yield based on regional fertilizer recommendation, a Nutrient Expert (IPNI software) based recommendation and a soil-test NE based recommendation. Trials were conducted on-farm with four plots per farm. Observations  include biomass and grain yields, as well as pre-sowing pH, nitrogen and phosphorus levels. Some N & K data are missing."

notes <- "
	Coordinates are estimated (geo_from_source = FALSE) using GPS kebele centroids from sibling TAMASA Ethiopia trials (hdl:11529/10548239) where available and woreda/kebele centroids otherwise.
	Normalized Region spelling (Oromiya -> Oromia) and kebele variant (Hejelo -> Hajelo).
	Kernel yield is adjusted to 12.5% moisture (Variables sheet); set yield_moisture = 12.5 and yield_isfresh = FALSE.
	Metadata specifies Start 2016-05-01 and End 2016-12-01, so planting_date and harvest_date are recorded as 2016.
	MISSING: irrigated is not reported.
"

	uri <- "hdl:11529/11012"
	group <- "agronomy"

	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		project = "TAMASA",
		publication = NA,
		data_organization = "CIMMYT",
		data_type = "on-farm experiment",
		carob_contributor = "Mary Njogu",
		carob_effort = NA,
		carob_date = "2023-02-20",
		carob_modified_by = "Eduardo Garcia Bendito",
		carob_last_modified = "2024-03-05",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer",
		response_vars = "yield"
	)

	f <- ff[basename(ff) == "TAMASA_ET_PT_2016F.xlsx"]
	r <- carobiner::read.excel(f, sheet = 5, fix = TRUE)
	tr <- carobiner::read.excel(f, sheet = 6, fix = TRUE)[, c(1, 4, 8:11)]

	# Process treatment levels (52 trials in exact 1-to-1 order with r's 52 groups of 4 rows)
	tr$trial_id <- as.character(seq_len(nrow(tr)))
	vars <- c("Control", "NE.Recomm", "Regional.Recom", "Soil.Test.Based.Recom")
	dtr <- reshape(tr, direction = "long", varying = list(vars), timevar = "tidx", v.names = "fertilizer")
	dtr$treatment <- c("Control", "NE Recommendation", "Regional Recommendation", "Soil Test Based Recommendation")[dtr$tidx]
	npk <- do.call(rbind, strsplit(dtr$fertilizer, "-", fixed = TRUE))
	dtr <- data.frame(
		trial_id = dtr$trial_id,
		treatment = dtr$treatment,
		N_fertilizer = as.numeric(npk[, 1]),
		P_fertilizer = as.numeric(npk[, 2]) / 2.29, # P2O5 -> P
		K_fertilizer = as.numeric(npk[, 3]) / 1.2051 # K2O -> K
	)

	ph <- as.character(r$pH); ph[ph == "."] <- NA_character_
	tn <- as.character(r$TN.pct); tn[tn == "."] <- NA_character_
	loc <- carobiner::fix_name(r$Location, case = "title")
	loc[loc == "Hejelo"] <- "Hajelo"

	d <- data.frame(
		trial_id = as.character(rep(seq_len(nrow(r) / 4), each = 4)),
		country = "Ethiopia",
		adm1 = "Oromia",
		adm2 = r$Zone,
		adm3 = carobiner::fix_name(r$Districts, case = "title"),
		location = loc,
		elevation = as.numeric(r$Altitude),
		treatment = r$Treatments,
		crop = "maize",
		variety_type = "hybrid",
		plot_area = 100, # 10 m x 10 m from Plot layout sheet
		plant_density = as.numeric(r$Crop.Stand.count) / 18 * 10000,
		yield_part = "grain",
		yield = as.numeric(r$Kernel.yield.kg.ha),
		yield_moisture = 12.5,
		yield_isfresh = FALSE,
		dmy_total = (as.numeric(r$Total.Biomass.Weight.kg) / (18 / 10000)) * 0.875,
		soil_pH = as.numeric(ph),
		soil_N_total = as.numeric(tn) * 10000, # % -> mg/kg
		soil_P = as.numeric(r$Av.P.ppm)
	)

	# Propagate trial-level elevation and soil properties from first plot to all 4 plots per trial
	svars <- c("elevation", "soil_pH", "soil_N_total", "soil_P")
	x <- d[!is.na(d$elevation), c("trial_id", svars)]
	i <- match(d$trial_id, x$trial_id)
	d[, svars] <- x[i, svars]

	d <- merge(d, dtr, by = c("trial_id", "treatment"), all.x = TRUE)
	stopifnot(nrow(d) == nrow(r), !any(is.na(d$N_fertilizer)))

	# Kebele coordinates: GPS centroids from sibling TAMASA Ethiopia NOTs (hdl:11529/10548239)
	# where matched, and woreda/kebele centroids in Jimma and West Showa otherwise
	geo <- data.frame(
		adm2 = c(
			"West Showa", "Jimma", "Jimma", "West Showa", "Jimma", "Jimma",
			"West Showa", "West Showa", "West Showa", "West Showa", "Jimma", "West Showa",
			"Jimma", "Jimma", "Jimma", "West Showa", "West Showa", "West Showa",
			"West Showa", "West Showa", "West Showa", "West Showa", "Jimma", "West Showa",
			"Jimma", "Jimma"
		),
		adm3 = c(
			"Ilu Galen", "Kersa", "Tiro Afeta", "Bako Tibe", "Sekoru", "Sekoru",
			"Bako Tibe", "Bako Tibe", "Bako Tibe", "Gobu Sayo", "Kersa", "Bako Tibe",
			"Tiro Afeta", "Sekoru", "Kersa", "Bako Tibe", "Bako Tibe", "Bako Tibe",
			"Gobu Sayo", "Bako Tibe", "Gobu Sayo", "Bako Tibe", "Kersa", "Bako Tibe",
			"Omo Nada", "Sekoru"
		),
		location = c(
			"Ale Wara Ilu", "Babo", "Babo", "Bachera Oda Gibe", "Bore", "Chala",
			"Dambi Dima", "Dambi Gobu", "Gajo Kuyi", "Gambela Tare", "Ganda Girma", "Gudina Walkite",
			"Hajelo", "Liben", "Merewa", "Oda Gibe", "Oda Haro", "Oda Korma",
			"Ongobo Bakanisa", "Saden Kite", "Sombo Kejo", "Tarkanfata Gibe", "Tikurbalto", "Tulu Sangota",
			"Waktola", "Walmara"
		),
		longitude = c(
			37.252, 36.967, 36.967, 37.089, 37.428, 37.418,
			37.075, 37.044, 37.032, 36.975, 36.951, 37.235,
			37.233, 37.350, 36.916, 37.126, 37.191, 37.156,
			36.965, 37.146, 37.017, 37.168, 37.018, 37.151,
			37.223, 37.400
		),
		latitude = c(
			9.026, 7.685, 7.685, 9.082, 7.912, 7.926,
			9.097, 9.149, 9.175, 9.068, 7.727, 9.021,
			7.831, 7.751, 7.694, 9.050, 9.048, 9.066,
			9.075, 9.089, 9.124, 9.052, 7.718, 9.082,
			7.727, 7.890
		),
		geo_from_source = FALSE
	)

	d <- merge(d, geo, by = c("adm2", "adm3", "location"), all.x = TRUE)
	stopifnot(!any(is.na(d$longitude)))

	# Metadata specifies Start: 2016-05-01; End: 2016-12-01 (not site-specific)
	d$planting_date <- "2016"
	d$harvest_date <- "2016"
	d$treatment <- tolower(d$treatment)
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	carobiner::write_files(meta, d, path=path, notes=notes)
}

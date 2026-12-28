# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
5.4- Rabi (winter) crops-all nodes- Inter-cropping trial -Purnea-Bihar

Farmer participatory on-farm trials with CA technologies comparing with farmers’ practices (CT), were conducted in several fields in each community. Likewise, farmer-participatory intercropping leafy vegetables in maize trials were conducted comparing to exiting practices and to find out suitable and more profitable crop production practices, prioritized to increase visibility and to avoid implementation and management problems that emerge when utilizing small plots with significant edge effects. Most trials were replicated in several fields within each community and were farmer-managed with backstopping from project staff and NARES partners. Project partners and staff coordinated monitoring and data acquisition. Where possible, collaborating farmers were selected by the community, and the project worked with existing farmer groups, with groups of both men and women farmers.
"

issues <- "
	Yields in Katheli are very high (up to 15 t/ha of maize).
	Coordinates are given for only half of the farmers, see geo_uncertainty.
"

notes <- "
	Maize with coriander leaves or red amaranth, and sole maize, in one season (2015-16).
	The sheet 'Cost' was used. In the other sheets, some yields of the intercrops are 10 times too low, or in the wrong row.
	In Tikapatti, the data for coriander are in the row of the sole maize of the next farmer. This was corrected.
	Biomass was removed where it is computed from the grain with a fixed harvest index (0.43668).
	The intercrops have a separate record, with the same plot_id as the maize. Their yield is fresh.
	The three records of the long-term trial, and three plots without data, were not used.
	P2O5 and K2O were converted to P and K. The codes T1 to T4 in Katheli are not explained.
	MISSING: varieties, tillage, moisture of maize, dates of fertilizer and irrigation.
	NOT PROCESSED: labour, fuel, returns, energy, emissions, and ZnSO4 (type not known).
	duplicate_in: the maize (25 records) is also in hdl:11529/10547966.
"

	uri <- "hdl:11529/10548004"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT; BAUB",
		publication = "doi:10.1016/j.fcr.2019.04.005",
		project = "SRFSI",
		carob_date = "202?-??-??",
		design = "on-farm, farmers as replicates, unbalanced",
		data_type = "on-farm experiment",
		treatment_vars = "intercrops",
		response_vars = "yield",
		related_to = "overlaps:hdl_11529_10547966",
		carob_completion = 90,
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6"
	)

	f <- ff[grepl("\\.xlsx$", basename(ff))]
	r <- as.data.frame(carobiner::read.excel(f, sheet="Cost", col_names=FALSE, col_types="text"))
	names(r) <- unlist(r[which(r[[1]] == "Row index"), ])
	r <- r[grepl("^[0-9]+$", r[[1]]) & grepl("Sole|\\+", r$Crops), ]
	# the data for the coriander of the plot in row 209 are in row 210 (sole maize)
	v <- c("seedRate (kg/ha)", "seed cost (INR/ha)", "Inter crop Yield (t/ha)")
	r[r$"Row index" == "209", v] <- r[r$"Row index" == "210", v]
	r[r$"Row index" == "210", v] <- "0"
	r <- r[as.numeric(r$"Gy (t/ha)") > 0, ]
	# the names of the farmers are only used to number them
	farmer <- as.integer(factor(tolower(r$"Farmer name"), unique(tolower(r$"Farmer name"))))

	planting <- as.Date(as.numeric(r$"Date of seeding"), origin="1899-12-30")
	d <- data.frame(
		row = r$"Row index",
		location = r$Node,
		field_id = as.character(farmer),
		latitude = as.numeric(r$Lat),
		longitude = as.numeric(r$Long),
		treatment = r$Crops,
		crop = "maize",
		intercrops = c("cilantro", "red amaranth")[match(gsub("Maize\\+", "", r$Crops), c("Coriander", "Red Amaranth"))],
		plot_area = as.numeric(r$"Plot size (m2)"),
		soil_texture = tolower(ifelse(r$"Soil type" == "NA", NA, r$"Soil type")),
		planting_date = as.character(planting),
		harvest_days = as.numeric(r$"Harvesting (DAS)"),
		emergence_days = as.numeric(r$"50% emergence (DAS)"),
		flowering_days = as.numeric(r$"50% first flowering (DAS)"),
		maturity_days = as.numeric(r$"80% physiological maturity (DAS)"),
		seed_rate = as.numeric(r$"Seed rate (kg/ha)"),
		N_fertilizer = as.numeric(r$"N (kg/ha)"),
		P_fertilizer = as.numeric(r$"P2O5(kg/ha)") / 2.29,
		K_fertilizer = as.numeric(r$"K2O (kg/ha)") / 1.2051,
		B_fertilizer = as.numeric(r$"Boric acid (kg/ha)") * 0.175,
		fertilizer_cost = as.numeric(r$"Total fertiliser cost (Tk/ha)"),
		irrigation_amount = as.numeric(r$"Irrigation water ha-cm") * 10,
		irrigation_cost = as.numeric(r$"Total irrigation cost (RS/ha)"),
		irrigation_fuel = as.numeric(r$"Total irri-fuel(L/ha)"),
		pesticide_cost = as.numeric(r$"Cost of pestcide (Rs/ha)"),
		yield = as.numeric(r$"Gy (t/ha)") * 1000,
		fwy_total = as.numeric(r$"Biomass (t/ha)") * 1000,
		fwy_residue = as.numeric(r$"Straw yield (t/ha)") * 1000,
		harvest_index = as.numeric(r$HI) * 100,
		seed_cost = NA,
		crop_price = as.numeric(r$"Grain (INR/ha)"),
		yield_part = "grain"
	)
	## biomass that was computed from the grain yield
	d[round(d$harvest_index, 1) == 43.7, c("fwy_total", "fwy_residue", "harvest_index")] <- NA
	# harvest is before maturity
	d$harvest_days[d$harvest_days < d$maturity_days] <- NA
	d$harvest_date <- as.character(planting + d$harvest_days)

	## one record for each of the two crops of a plot
	i <- !is.na(d$intercrops)
	e <- d[i, ]
	e$crop <- d$intercrops[i]
	e$intercrops <- "maize"
	e$seed_rate <- as.numeric(r$"seedRate (kg/ha)")[i]
	e$seed_cost <- as.numeric(r$"seed cost (INR/ha)")[i]
	e$yield <- as.numeric(r$"Inter crop Yield (t/ha)")[i] * 1000
	e$crop_price <- as.numeric(r$"Leafy vegetable (INR/kg)")[i]
	e$yield_part <- "leaves"
	e[c("harvest_days", "harvest_date", "emergence_days", "flowering_days", "maturity_days", "fwy_total", "fwy_residue", "harvest_index")] <- NA
	# the yield and the seed rate are missing (zero) for one plot
	e <- e[e$yield > 0, ]
	d <- rbind(d, e)
	d$crop_rotation <- "rice;maize"
	d$crop_rotation[!is.na(d$intercrops)] <- ifelse(d$crop == "maize", paste0("rice;maize_", d$intercrops), paste0("rice;maize_", d$crop))[!is.na(d$intercrops)]
	d$previous_crop <- "rice"
	d$B_fertilizer[d$B_fertilizer == 0] <- NA

	d$country <- "India"
	d$adm1 <- "Bihar"
	d$adm2 <- "Purnea"
	## coordinates are given for one of the plots of a farmer. Otherwise use the other farmers of the node, or the district
	d$latitude[d$latitude == 0] <- NA
	d$longitude[d$longitude == 0] <- NA
	for (v in c("latitude", "longitude")) d[[v]] <- ave(d[[v]], d$field_id, FUN=\(x) mean(x, na.rm=TRUE))
	d$geo_from_source <- !is.nan(d$latitude)
	d$geo_uncertainty <- ifelse(d$geo_from_source, 100, 5000)
	d$geo_source <- ifelse(d$geo_from_source, NA, "mean of the other fields in the community")
	for (v in c("latitude", "longitude")) {
		m <- ave(d[[v]], d$location, FUN=\(x) mean(x, na.rm=TRUE))
		d[[v]] <- ifelse(is.nan(d[[v]]), m, d[[v]])
	}
	i <- is.nan(d$latitude)
	d$latitude[i] <- 25.777
	d$longitude[i] <- 87.475
	d$geo_uncertainty[i] <- 15000
	d$geo_source[i] <- "centroid of the district"
	d$season <- "rabi"

	d$trial_id <- paste(d$location, "2015-16", sep="_")
	d$plot_id <- paste(d$trial_id, d$field_id, d$row, sep="_")
	d$field_id <- paste(d$location, d$field_id, sep="_")
	d$row <- NULL
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- TRUE
	d$yield_isfresh <- TRUE
	d$yield_moisture <- as.numeric(NA)
	d$currency <- "INR"

	# found by location, treatment, planting date and yield
	d$duplicate_in <- ifelse(d$crop == "maize", "hdl_11529_10547966", NA)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

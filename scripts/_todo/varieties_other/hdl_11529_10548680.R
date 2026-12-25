# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# flowering_dae: days from emergence to flowering (yield legend).
# maturity_dae: days from emergence to maturity (yield legend).

carob_script <- function(path) {

"
Evaluation of international Low-ODAP grasspea lines for highlands in El Batán, México (2017)

Several varieties of Low-ODAP grass pea were evaluated. Some of the variables measured were Total biomass weight (g), Fresh weigth of the subsample (g), Dry weight of the subsample (g) and Harvest area (m²). The experiment was conducted in El Batán, México.
"

issues <- "
	The planting date is not given; plants were counted on 2 July 2017.
	The harvested area is very small for some plots (0.15 m2 is the smallest).
	The three harvest dates (2017-09-27, 2017-10-13, 2017-10-20) are not linked to plots.
	Entry 1 has a harvest width of 1.5 and 0.75 m in the yield data, but 0.75 and 1.5 m in the biomass data.
	The parcel number in the NDVI files is assumed to be the entry number, as in the other files.
"

notes <- "
	Rep 2, entries 24 and 25: harvest width of 2.5 and 3.5 m in the yield data is an Excel fill error.
	For these two plots the width is set to 1.5 m, as in the biomass data, and the yield is recomputed.
	Flowering and maturity are in days after emergence.
	Three plots have no grain yield data.
	Vetch is the check.
	The legend of the NDVI files is for a wheat trial; the two NDVI files have the same data.
	NOT PROCESSED: grain filling rates and grains per 'spike' (that is, per plant), computed from other variables.
"

	uri <- "hdl:11529/10548680"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		design = "alpha design",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;dmy_total;seed_weight;NDVI",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 80
	)

	f1 <- ff[basename(ff) == "DAT-BV105-17-Yield_Grasspea.xlsx"]
	f2 <- ff[basename(ff) == "DAT-BV105-17-Biomass_Grasspea.xlsx"]
	f3 <- ff[basename(ff) == "DAT-BV105-17-NDVI_V.xls"]

	r1 <- carobiner::read.excel(f1, sheet="Calculations")
	r2 <- carobiner::read.excel(f2, sheet="Calculation")
	r3 <- carobiner::read.excel(f3, sheet="Datos", skip=1)

	num <- function(x) {
		x[x == "."] <- NA
		as.numeric(x)
	}
	# correction for the wrong harvest widths
	width <- num(r1$WidthArea)
	fixw <- ifelse(r1$Rep == 2 & r1$Trt %in% 24:25, 1.5, width)

	# Entry list in BV105-17-Grasspea.docx
	key <- data.frame(
		variety_code = as.character(1:25),
		variety = c(
			"299", "368", "384", "243", "269", "303", "311", "659", "275", "728",
			"1118", "1123", "56", "65", "22", "1095", "18", "17", "25", "651",
			"991", "973", "bio520", "Sel190", "vetch"
		),
		variety_origin = c(
			"Morocco", "Pakistan", "Nepal", "Turkey", "Algeria", "Morocco", "Bangladesh",
			"Bangladesh", "Bulgaria", "Bangladesh", "Bangladesh", "Bangladesh", "Germany",
			"Greece", "Greece", "Bangladesh", "Greece", "Greece", "Greece", "Bangladesh",
			"Bangladesh", "Bangladesh", NA, NA, NA
		)
	)

	d1 <- data.frame(
		rep = as.integer(r1$Rep),
		variety_code = as.character(as.integer(r1$Trt)),
		yield = num(r1[["Yield_12%H₂O"]]) * width / fixw,
		yield_moisture = 12,
		seed_weight = num(r1$Thou),
		flowering_dae = num(r1$Flowering),
		maturity_dae = num(r1$Maturity),
		plot_width = fixw,
		plot_length = num(r1$LengthArea),
		plot_area = fixw * num(r1$LengthArea),
		# plant_density = 10000 * count / count area.
		plant_density = 10000 * num(r1$Count) / num(r1$AreaCount)
	)

	d2 <- data.frame(
		rep = as.integer(r2$Rep),
		variety_code = as.character(as.integer(r2$Trt)),
		dmy_total = num(r2$Yield_Dry),
		# Fresh aboveground biomass kg/ha.
		fwy_total = num(r2$WTotal) / num(r2$Area) * 10
	)

	d <- merge(d1, d2, by=c("rep", "variety_code"), all.x=TRUE, sort=FALSE)
	d <- merge(d, key, by="variety_code", all.x=TRUE, sort=FALSE)

	d$country <- "Mexico"
	d$adm1 <- "México"
	d$adm2 <- "Texcoco"
	d$location <- "El Batán"
	d$site <- "G5"
	d$latitude <- 19.5293
	d$longitude <- -98.8492
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 1000
	d$geo_source <- "LLM memory"
	d$trial_id <- "El Batan 2017"
	d$planting_date <- "2017"
	d$harvest_date <- "2017"
	d$plot_id <- paste(d$rep, d$variety, sep="_")
	d$crop <- ifelse(d$variety == "vetch", "vetch", "grass pea")
	d$variety_traits <- ifelse(d$variety == "vetch", "check", "low ODAP")
	d$treatment <- d$variety
	d$yield_part <- "seed"
	# two rows on 75 cm wide beds
	d$land_prep_method <- "permanent beds"
	d$N_fertilizer <- 20
	d$P_fertilizer <- 40 / 2.29
	d$K_fertilizer <- 0
	d$fertilizer_type <- "TSP;urea"
	d$irrigated <- FALSE
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$record_id <- 1:nrow(d)

	dlong <- data.frame(
		rep = as.integer(r3$REP),
		variety_code = as.character(as.integer(r3$PARC)),
		date = as.character(as.Date(r3$Fecha)),
		NDVI = r3[["Avg NDVI"]]
	)
	dlong <- merge(dlong, d[, c("record_id", "rep", "variety_code")], by=c("rep", "variety_code"))
	dlong$rep <- dlong$variety_code <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}

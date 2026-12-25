# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Evaluation of international Low-ODAP grasspea lines for highlands in El Batán, México (2016)

Several international varieties of Low-ODAP grass pea were evaluated. Some of the variables measured were Total biomass weight (g), Fresh weigth of the subsample (g), Dry weight of the subsample (g) and Harvest area (m²). The experiment was conducted in El Batán, México.
"

issues <- "
	The site, planting date, soil and irrigation are from the abstract of hdl:11529/10548650.
	Seed density is from that abstract; the field book recommends 200 seeds per 4.8 m2.
	The four harvest dates (2017-04-28 to 2017-05-22) are not linked to plots.
	Units of soil P and K are assumed to be kg/ha in the top 15 cm (bulk density 1.3 g/cm3).
"

notes <- "
	hdl:11529/10548650 has the same biomass file, but no field book; it was rejected for that reason.
	VAR in the data is the plot number within the rep; the variety is from the field book.
	Column 'Entry' in the data is not used: with the field book the two reps agree (r = 0.79), with 'Entry' they do not (r = -0.13).
	Yield is the fresh aboveground biomass; dmy_total is the dry weight.
	Vetch is the local check.
	NOT PROCESSED: 'yld kg/ha', the dry yield divided twice by the plot area.
"

	uri <- "hdl:11529/10548671"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIMMYT",
		publication = NA,
		project = "International Grasspea Yield Trial, Low-ODAP, 2016",
		design = "alpha lattice",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;dmy_total",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 70
	)

	f1 <- ff[basename(ff) == "DAT-BV105-OI2016-17-Grasspea-BiomassYield.xlsx"]

	f2 <- ff[basename(ff) == "FB-Grasspea 2016.xls"]

	r1 <- carobiner::read.excel(f1, sheet="Calculation")
	r1 <- r1[!is.na(r1$VAR), ]
	r2 <- carobiner::read.excel(f2, sheet="IGYT-LO", col_names=FALSE, col_types="text")
	r2 <- as.data.frame(r2)

	# list of entries
	i <- which(r2[[1]] == "Entry No.")
	e <- r2[i + 1:25, ]
	key <- data.frame(
		entry = as.integer(e[[1]]),
		variety = sub("\\.0$", "", trimws(e[[3]])),
		variety_origin = carobiner::fix_name(trimws(e[[10]]), "title")
	)
	key$variety[key$variety == "Local check"] <- "vetch"

	# plot numbers are 72101-72125 (rep 1) and 72201-72225 (rep 2)
	i <- which(r2[[4]] == "Entry" & r2[[5]] == "Rep 1")
	m <- r2[i + 1:25, ]
	plots <- data.frame(entry = as.integer(m[[4]]), plot = as.integer(c(m[[5]], m[[6]])))
	plots <- merge(plots, key, by="entry")

	d <- data.frame(
		country = "Mexico",
		adm1 = "México",
		adm2 = "Texcoco",
		location = "El Batán",
		site = "B-3",
		latitude = 19.5293,
		longitude = -98.8492,
		geo_from_source = FALSE,
		geo_uncertainty = 1000,
		geo_source = "LLM memory",
		trial_id = "IGYT-LO-2016",
		rep = as.integer(r1$REP),
		plot = 72000L + as.integer(r1$REP) * 100L + as.integer(r1$VAR),
		planting_date = "2016-11-23",
		harvest_date = "2017",
		yield_part = "aboveground biomass",
		# g/m2 to kg/ha
		yield = 10 * r1$WTotal / r1$Area,
		yield_isfresh = TRUE,
		yield_moisture = 100 * r1[["%Humidity"]],
		dmy_total = r1[["Yield_Dry/ plot"]],
		plot_width = r1$WidthArea,
		plot_length = r1$LengthArea,
		plot_area = r1$Area,
		land_prep_method = "raised beds",
		seed_density = 333333,
		seed_treatment = "carboxin;dichlorvos",
		irrigated = TRUE,
		irrigation_number = 1L,
		irrigation_dates = "2016-12-16",
		soil_texture = "silty clay loam",
		soil_SOM = 1.95,
		soil_pH = 7.19,
		soil_P = 35.7 / 1.95,
		soil_K = 425 / 1.95,
		on_farm = FALSE,
		is_survey = FALSE
	)

	d <- merge(d, plots, by="plot")
	d$plot_id <- as.character(d$plot)
	d$variety_code <- as.character(d$entry)
	d$crop <- ifelse(d$variety == "vetch", "vetch", "grass pea")
	d$variety_traits <- ifelse(d$variety == "vetch", "local check", "low ODAP")
	d$treatment <- d$variety
	d$plot <- d$entry <- NULL

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

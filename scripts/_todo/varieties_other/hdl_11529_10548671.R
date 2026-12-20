# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Evaluation of international Low-ODAP grasspea lines for highlands in El Batán, México (2016)

Several international varieties of Low-ODAP grass pea were evaluated. Some of the variables measured were Total biomass weight (g), Fresh weigth of the subsample (g), Dry weight of the subsample (g) and Harvest area (m²). The experiment was conducted in El Batán, México.
"

	issues <- "
	Reject candidate: duplicate biomass file of finished hdl:11529/10548650 (keep/replace that script?).
	Four harvest dates (2017-04-28 to 2017-05-22) are not assigned to plots.
	Field-book seed rate (200 seeds / 4.8 m2) conflicts with companion abstract (333333 seeds/ha); left NA.
	Fresh biomass reaches about 34 t/ha; kept as recorded from weight and area.
	"

	notes <- "
	Same biomass workbook as finished hdl:11529/10548650 (identical MD5); this deposit also has the field book.
	Entry (not VAR) is the genotype number; VAR does not match the field-book plot map.
	Yield_Dry/plot equals fresh biomass × (1 − subsample moisture). yld kg/ha does not and is unused.
	Harvest widths are mostly 1.5 m (two 0.75 m beds). Companion abstract for this file: planted 2016-11-23 on raised beds.
	CIMMYT El Batán coordinates are approximate (geo_from_source = FALSE).
	Missing: N_fertilizer, P_fertilizer, K_fertilizer, harvest_date (four harvest days not plot-linked).
	Not processed: yld kg/ha: does not match dry biomass from total weight, area, and moisture.
	Not processed: Field-book STAND, DFLR, DMAT, PTHT, YLD, BYLD: empty observation columns.
	Not processed: Subsample WFresh and WDry, except as used for moisture.
	Not processed: FB-Grasspea 2016.xls: entry list hard-coded; observation columns empty.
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
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 70,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "DAT-BV105-OI2016-17-Grasspea-BiomassYield.xlsx"]

	r1 <- carobiner::read.excel(f1, sheet="Calculation")
	r1 <- r1[!is.na(r1$Entry), ]

	# Field-book entry list (IGYT-LO sheet, rows 49-73).
	key <- data.frame(
		variety_code = as.character(1:25),
		variety = c(
			"299", "368", "384", "243", "269", "303", "311", "659", "275", "728",
			"1118", "1123", "56", "65", "22", "1095", "18", "17", "25", "651",
			"991", "973", "bio520", "Sel190", "local check"
		),
		variety_origin = c(
			"Morocco", "Pakistan", "Nepal", "Turkey", "Algeria", "Morocco", "Bangladesh",
			"Bangladesh", "Bulgaria", "Bangladesh", "Bangladesh", "Bangladesh", "Germany",
			"Greece", "Greece", "Bangladesh", "Greece", "Greece", "Greece", "Bangladesh",
			"Bangladesh", "Bangladesh", NA, NA, NA
		)
	)

	area <- as.numeric(r1$Area)
	moist <- as.numeric(r1[["%Humidity"]])
	# Subsample moisture is stored as a fraction.
	moist <- ifelse(!is.na(moist) & moist <= 1, moist * 100, moist)

	d1 <- data.frame(
		country = "Mexico",
		adm1 = "México",
		adm2 = "Texcoco",
		location = "El Batán",
		site = "CIMMYT station",
		latitude = 19.5293,
		longitude = -98.8492,
		geo_from_source = FALSE,
		geo_uncertainty = 1000,
		geo_source = "approximate CIMMYT El Batán station",
		trial_id = "IGYT-LO-2016",
		planting_date = "2016-11-23",
		rep = as.integer(r1$REP),
		variety_code = as.character(as.integer(r1$Entry)),
		plot_id = paste(r1$REP, as.integer(r1$Entry), sep="_"),
		crop = "grass pea",
		variety_type = ifelse(as.integer(r1$Entry) == 25, "check", "low-ODAP"),
		yield_part = "aboveground biomass",
		# Fresh aboveground biomass kg/ha from total weight (g) / area (m2) * 10.
		yield = as.numeric(r1$WTotal) / area * 10,
		dmy_total = as.numeric(r1[["Yield_Dry/ plot"]]),
		yield_moisture = moist,
		plot_width = as.numeric(r1$WidthArea),
		plot_length = as.numeric(r1$LengthArea),
		plot_area = area,
		# Harvest width 1.5 m matches two 0.75 m beds (companion abstract for this file).
		row_spacing = 75,
		land_prep_method = "raised beds",
		# Field book: Vitavax 200 (carboxin) and Cygnus 500 EC (dichlorvos).
		seed_treatment = "carboxin;dichlorvos",
		on_farm = FALSE,
		is_survey = FALSE,
		irrigated = FALSE
	)

	d <- merge(d1, key, by="variety_code", all.x=TRUE, sort=FALSE)
	d$treatment <- d$variety

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

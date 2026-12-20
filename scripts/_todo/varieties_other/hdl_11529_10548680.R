# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# flowering_dae: days from emergence to flowering (yield legend).
# maturity_dae: days from emergence to maturity (yield legend).

carob_script <- function(path) {

"
Several varieties of Low-ODAP grass pea were evaluated. Some of the variables measured were Total biomass weight (g), Fresh weigth of the subsample (g), Dry weight of the subsample (g) and Harvest area (m²). The experiment was conducted in El Batán, México.
"

	issues <- "
	Some harvest areas are well below the nominal 6 m2 plot (minimum 0.15 m2); sheet areas kept.
	Some grain yields are missing.
	Spikes/m2 equals plant count / count area for every row (cereal template); not stored separately.
	"

	notes <- "
	Low-ODAP grasspea lines at El Batán, Mexico, 2017. Protocol places the trial in lote G5.
	Alpha design with two replicates. Land preparation is narrow permanent beds (0.75 m).
	Fertilizer: 40 kg P2O5/ha as TSP and 20 kg N/ha as urea. P stored as P2O5/2.29. K is 0.
	Irrigation listed as temporal (rainfed).
	Grain yield is Yield_12%H2O (kg/ha) at 12% moisture. Biomass Yield_Dry is dry kg/ha.
	Flowering and maturity in the yield legend are days after emergence.
	Entry list from BV105-17-Grasspea.docx. Entry 25 is vetch (check).
	CIMMYT El Batán coordinates are approximate (geo_from_source = FALSE).
	Missing: harvest_date.
	Not processed: DAT-BV105-17-NDVI_H.xls and DAT-BV105-17-NDVI_V.xls: repeated NDVI, awkward headers.
	Not processed: GrainRateA, GrainRateB, KernelRate, DaysGrain: calculated rates from yield and duration.
	Not processed: Spikes/m2: identical to plant_density / 10000.
	Not processed: Subsample fresh and dry weights used to compute yield and biomass.
	Not processed: BV105-17-Grasspea.docx: protocol constants hard-coded.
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
		response_vars = "yield;dmy_total;seed_weight",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 80,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "DAT-BV105-17-Yield_Grasspea.xlsx"]
	f2 <- ff[basename(ff) == "DAT-BV105-17-Biomass_Grasspea.xlsx"]
	# Protocol Word file used for fertilizer, design, and entry list.

	r1 <- carobiner::read.excel(f1, sheet="Calculations")
	r2 <- carobiner::read.excel(f2, sheet="Calculation")

	# Entry list in BV105-17-Grasspea.docx
	key <- data.frame(
		variety_code = as.character(1:25),
		variety = c(
			"299", "368", "384", "243", "269", "303", "311", "659", "275", "728",
			"1118", "1123", "56", "65", "22", "1095", "18", "17", "25", "651",
			"991", "973", "bio520", "Sel190", "Vetch"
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
		yield = as.numeric(r1[["Yield_12%H₂O"]]),
		yield_moisture = 12,
		yield_dry = as.numeric(r1$Yield_Dry),
		seed_weight = as.numeric(r1$Thou),
		grains_per_spike = as.numeric(r1[["Grains/spike"]]),
		flowering_dae = as.numeric(r1$Flowering),
		maturity_dae = as.numeric(r1$Maturity),
		plot_width = as.numeric(r1$WidthArea),
		plot_length = as.numeric(r1$LengthArea),
		plot_area = as.numeric(r1$Area),
		# plant_density = 10000 * count / count area.
		plant_density = 10000 * as.numeric(r1$Count) / as.numeric(r1$AreaCount)
	)

	d2 <- data.frame(
		rep = as.integer(r2$Rep),
		variety_code = as.character(as.integer(r2$Trt)),
		dmy_total = as.numeric(r2$Yield_Dry),
		# Fresh aboveground biomass kg/ha.
		fwy_total = as.numeric(r2$WTotal) / as.numeric(r2$Area) * 10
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
	d$geo_source <- "approximate CIMMYT El Batán station"
	d$trial_id <- "El Batan 2017"
	d$planting_date <- "2017"
	d$plot_id <- paste(d$rep, d$variety, sep="_")
	d$crop <- ifelse(d$variety == "Vetch", "vetch", "grass pea")
	d$variety_type <- ifelse(d$variety == "Vetch", "check", "low-ODAP")
	d$treatment <- d$variety
	d$yield_part <- "seed"
	# Protocol: 2 rows on 75 cm narrow permanent beds.
	d$row_spacing <- 75
	d$land_prep_method <- "permanent beds"
	d$N_fertilizer <- 20
	d$P_fertilizer <- 40 / 2.29
	d$K_fertilizer <- 0
	d$fertilizer_type <- "TSP;urea"
	d$irrigated <- FALSE
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

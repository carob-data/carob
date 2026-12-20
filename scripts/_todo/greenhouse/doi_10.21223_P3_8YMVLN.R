# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# water_regime_: water treatment (C = well-watered control, S = water-deficit stress at 50% of control soil moisture)
# tio_days_: days after tuber initiation onset
# harvest_number_: harvest 1 to 6 in the biomass file
# narea_: leaf N (g/m2)
# agb_: dry aboveground biomass (g/plant)
# tb_: dry tuber biomass (g/plant)
# leaflet_d13c_: leaflet 13C discrimination (per mil)
# tuber_d13c_: tuber 13C discrimination (per mil)
# gs_: stomatal conductance (mol H2O m-2 s-1)
# A_: net photosynthesis (mmol CO2 m-2 s-1)
# ags_: intrinsic water-use efficiency, A/gs as recorded

carob_script <- function(path) {

"
Replication data for: Is Discrimination of 13C in Potato Leaflets and Tubers an Appropriate Trait to Describe Genotype Responses to Restrictive and Well-Watered Conditions?

Greenhouse experiment to compare physiological performance and biomass accumulation among genotypes along the growing period and to test the reliability of 13C discrimination (∆) of leaflet and ∆tuber to determine key mechanisms responsible of the varietal differences in biomass accumulation and tuber yield under different water availability levels.
"

	issues <- "
	Biomass is per plant, so yield in kg/ha is not computed.
	No fertilizer and no exact planting/harvest day (metadata window May-September 2013 stored as 2013-05 / 2013-09).
	The bounding box gives only the south and west edges, to 0.1 degree.
	The photosynthesis dictionary prints two different units on the intrinsic water-use row. A/gs is stored as recorded.
	"

	notes <- "
	Harvest_isotopes.csv and Photosynthesis_isototes.csv (the file name is spelled isototes).
	Dictionary: aboveground and tuber biomass are dry grams per plant. Leaf N is g/m2. They are not a yield in kg/ha.
	Treatment C is the control and S is the stress treatment at 50% of the control soil moisture.
	Days after TIO are days after tuber initiation onset.
	Greenhouse at La Molina, Lima, Peru. southLatitude 12.1 and westLongitude 77 are stored as positive edge values. They are used as -12.1 and -77.
	Not processed: none beyond the dictionary workbooks, which were used for units.
	Not processed: Data_Dictionary_Harvest_isotopes.xlsx: documentation or a codebook, not an observation table.
	Not processed: Data_Dictionary_Photosynthesis_isotopes.xlsx: documentation or a codebook, not an observation table.
	"

	uri <- "doi:10.21223/P3/8YMVLN"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;water_regime_",
		response_vars = "agb_;tb_",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 75,
		carob_effort = 0
	)

	blank <- function(x) {
		y <- trimws(as.character(x))
		y[!nzchar(y) | y == "NA"] <- NA_character_
		y
	}
	num <- function(x) as.numeric(blank(x))

	f1 <- ff[basename(ff) == "Harvest_isotopes.csv"]
	r1 <- read.csv(f1, check.names=FALSE)
	f2 <- ff[basename(ff) == "Photosynthesis_isototes.csv"]
	r2 <- read.csv(f2, check.names=FALSE)

	dh <- data.frame(
		plot_id = paste("H", blank(r1$ID), sep="_"),
		variety = blank(r1$Genotype),
		water_regime_ = blank(r1$Treatment),
		treatment = paste(blank(r1$Genotype), blank(r1$Treatment)),
		tio_days_ = num(r1[["Days after TIO"]]),
		harvest_number_ = num(r1$Harvest),
		narea_ = num(r1$Narea),
		agb_ = num(r1$AGB),
		tb_ = num(r1$TB),
		leaflet_d13c_ = num(r1$DeltaLeaflet),
		tuber_d13c_ = num(r1$DeltaT)
	)
	dp <- data.frame(
		plot_id = paste("P", blank(r2$ID), sep="_"),
		variety = blank(r2$Genotype),
		water_regime_ = blank(r2$Treatment),
		treatment = paste(blank(r2$Genotype), blank(r2$Treatment)),
		tio_days_ = num(r2[["Days after TIO"]]),
		gs_ = num(r2$gs),
		A_ = num(r2$A),
		ags_ = num(r2[["A/gs"]])
	)
	d <- carobiner::bindr(dh, dp)
	d$crop <- "potato"
	d$country <- "Peru"
	d$adm1 <- "Lima"
	d$location <- "La Molina"
	d$latitude <- -12.1
	d$longitude <- -77
	d$geo_from_source <- TRUE
	d$geo_uncertainty <- 12000
	d$geo_source <- "Dataverse bounding box edges southLatitude 12.1 and westLongitude 77, signs applied"
	d$planting_date <- "2013-05"
	d$harvest_date <- "2013-09"
	d$stress <- ifelse(d$water_regime_ == "S", "drought", "none")
	d$trial_id <- "LaMolina_greenhouse_2013"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- TRUE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

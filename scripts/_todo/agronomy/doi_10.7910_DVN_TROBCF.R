# R script for "carob"
# license: GPL (>=3)

## DUPLICATE
# doi_10.7910_DVN_WRBXUR has the N fixation of the same pigeon pea plots, and treatment means of their yields

## NEW VARIABLES
# dmy_nodules: dry weight of root nodules (kg/ha)
# nodule_effective: effective (N fixing) nodules (% of nodules)
# N_fixation_plant: fixed N in the above-ground plant parts; N_fixation also has the N left in the soil (kg/ha)
# shoot_N: N content of the above-ground plant parts (mg/g)

carob_script <- function(path) {

"
Pigeonpea Productivity and Parameters

This data study contains data on pigeonpea and soybean intensification through phosphorous fertilization. It contains data on cropping system, phosphorous level, treatments and variety of pigeonpea, and yields among many others.
"

issues <- "
	The coordinates of Nsipe in the thesis (14.917 S, 34.083 E) are not in the Nsipe area; approximate coordinates are used.
	Planting dates in the finished script for doi:10.7910/DVN/WRBXUR are assigned to other sites than in the thesis.
"

notes <- "
	Methods from Mzumara (2016), MSc thesis, LUANAR (hdl:10568/125473): P rate, dates, density, soil, rain, design.
	P is 165 kg/ha of single super phosphate (14 kg P/ha). One farmer per site.
	yield is grain at 10% moisture. Biomass at harvest was oven-dried.
	Records in long are for the sampling for N fixation, from the same plots: biomass, N and nodules.
	N_fixation is from the modified N difference method with maize as the control, and includes mineral N in the soil.
	Nodule weight per plant is multiplied by the number of plants in the net plot (30 m2).
	No grain yield is given for Linthipe.
	The soybean intercrop is not in these files.
	NOT PROCESSED: maize control plots, mineral N in the soil, sample weights, the nodule weight that is not labeled as dry.
"

	uri <- "doi:10.7910/DVN/TROBCF"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "LUANAR;MMOA;MSU;CIAT",
		publication = "hdl:10568/125473",
		project = "Africa RISING",
		design = "RCBD",
		data_type = "on-farm experiment",
		treatment_vars = "intercrops;P_fertilizer",
		response_vars = "yield;dmy_total;harvest_index;N_fixation",
		related_to = "overlaps:doi_10.7910_DVN_WRBXUR",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "001_pigeonpeaProductivityParameters_PPBNF.csv"]
	f2 <- ff[basename(ff) == "002_pigeonpeaProductivityParameters_Nodulation.csv"]
	f3 <- ff[basename(ff) == "003_pigeonpeaProductivityParameters_PPgrainYield.csv"]

	r1 <- read.csv(f1, check.names=FALSE)
	r2 <- read.csv(f2, check.names=FALSE)
	r3 <- read.csv(f3, check.names=FALSE)
	# empty rows at the bottom
	r1 <- r1[r1$Site != "", ]
	r2 <- r2[r2$Site != "", ]
	r3 <- r3[r3$Site != "", ]

	# N fixation
	d1 <- data.frame(
		location = r1$Site,
		rep = as.integer(r1$Rep),
		trt = r1[["Treatment No."]],
		treatment = r1[["Treatment Description"]],
		intercrops = ifelse(r1$Csystem == "pigeonpea/soybean", "soybean", "none"),
		P_fertilizer = ifelse(r1$plevel == "p1", 14, 0),
		# net plot of 30 m2
		plant_density = r1[["plant stand/net plot"]] / 30 * 10000,
		N_fixation = r1[["BNF (kgha-1)"]],
		N_fixation_plant = r1[["BNF plant tissue (kgha-1)"]]
	)

	# biomass at the sampling for N fixation
	d1long <- data.frame(
		location = r1$Site,
		rep = as.integer(r1$Rep),
		trt = r1[["Treatment No."]],
		dmy_total = r1[["dry biomass (kgha-1)"]],
		shoot_N = r1[["plant N concentration (%)"]] * 10,
		crop_N = r1[["N yield legume (kgha-1)"]]
	)

	# nodules
	d2long <- data.frame(
		location = r2$Site,
		rep = as.integer(r2$Rep),
		trt = as.integer(r2[["Treatment No."]]),
		nodule_plant = as.numeric(r2[["ave no. nod per plant"]]),
		# mg per plant and plants per net plot (30 m2) to kg/ha
		dmy_nodules = as.numeric(r2[["nod wt per plant (mg)"]]) * as.numeric(r2[["plant stand/net plot"]]) / 30 / 100,
		nodule_effective = as.numeric(r2[["% effective nodules"]])
	)

	# harvest
	d3 <- data.frame(
		location = r3$Site,
		rep = as.integer(r3$Rep),
		trt = as.integer(r3[["Treatment No."]]),
		yield = as.numeric(r3[["Grain Yield (Kg/ha)"]]),
		yield_moisture = 10,
		dmy_residue = as.numeric(r3[["dry biomass (kgha-1)"]]),
		dmy_total = as.numeric(r3[["total dry matter yield (kgha-1"]]),
		harvest_index = as.numeric(r3[["Harvest Index"]]) * 100
	)

	# from the thesis; soil at 0-20 cm. The coordinates of Nsipe are approximate
	site <- data.frame(
		location = c("Linthipe", "Golomoti", "Nsipe"),
		adm1 = c("Dedza", "Dedza", "Ntcheu"),
		latitude = c(-14.200, -14.433, -14.883),
		longitude = c(34.083, 34.600, 34.733),
		geo_from_source = c(TRUE, TRUE, FALSE),
		geo_uncertainty = c(2000, 2000, 5000),
		elevation = c(1240, 555, 880),
		planting_date = c("2013-12-07", "2013-12-20", "2013-12-16"),
		rain = c(944, 1007, 707),
		soil_pH = c(5.2, 5.7, 6.8),
		soil_N_total = c(0.104, 0.076, 0.092) * 10000,
		soil_P = c(44.4, 83.9, 39.1),
		soil_SOM = c(2.55, 1.63, 2.39),
		soil_Zn = c(0.27, 0.34, 0.34),
		soil_texture = c("sandy clay loam", "loamy sand", "sandy loam")
	)

	d <- merge(d1, d3, by=c("location", "rep", "trt"), all=TRUE)
	d <- merge(d, site, by="location", all.x=TRUE)

	d$country <- "Malawi"
	d$trial_id <- d$location
	d$plot_id <- paste(d$location, d$rep, d$trt, sep="_")
	d$trt <- NULL
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- FALSE
	d$crop <- "pigeon pea"
	d$variety <- "Mwaiwathualimi"
	d$intercropped <- d$intercrops != "none"
	d$yield_part <- "seed"
	d$inoculated <- FALSE
	d$row_spacing <- 75
	d$plot_area <- 52.5
	d$weeding_times <- 3L
	d$insecticide_used <- TRUE
	d$insecticide_product <- "dimethoate"
	# only single super phosphate was applied
	d$fertilizer_type <- ifelse(d$P_fertilizer > 0, "SSP", "none")
	d$N_fertilizer <- 0
	d$K_fertilizer <- 0
	d$depth_top <- 0
	d$depth_bottom <- 20

	dlong <- merge(d1long, d2long, by=c("location", "rep", "trt"), all=TRUE)
	dlong$plot_id <- paste(dlong$location, dlong$rep, dlong$trt, sep="_")
	dlong$timing <- "sampling for N fixation"
	dlong$location <- dlong$rep <- dlong$trt <- NULL

	soilmeta <- data.frame(variable="soil_P", method="Mehlich3")

	carobiner::write_files(path, meta, d, long=dlong, var_meta=soilmeta, issues=issues, notes=notes)
}

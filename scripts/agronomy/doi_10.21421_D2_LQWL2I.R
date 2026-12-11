# R script for "carob"
# license: GPL (>=3)

## NOTES
# Station chickpea trial of seven Streptomyces seed inoculants (BCA-546, BCA-659, BCA-667, BCA-689, BCA-698, CAI-133, CAI-8) plus an uninoculated control at ICRISAT Patancheru (field BP-13 and glasshouse), 2012 rabi season, RCBD with 3 replicates.
# Field agronomic file: grain, stover, and total dry matter are in t/ha (x1000 -> kg/ha). Grain + stover = dry matter on every row -> dry basis (yield_moisture = 0). 60 DAS plant traits are in long; per-plant weights are omitted because plant density is not given.
# Glasshouse repeated plant measurements (45 and 90 DAS) and field rhizosphere soil measurements (60 and 100 DAS, 0-15 cm, 2 replicates) are stored in the long table linked via record_id.
# Coordinates, elevation, variety (ICCV 2), soil texture (0-15 cm), Olsen P method, and irrigation are from the associated paper (doi:10.1007/s40003-017-0278-2).

## ISSUES
# Plot size is "4 m x 3 ridges" (area in m2 not stated).
# Glasshouse root length is recorded in the thousands (docx: cm; total scanned length); root volume is labeled cm2.
# Glasshouse rows have no grain yield (yield is NA on those rows). One field plot is missing seed number.

## MISSING
# N_fertilizer, P_fertilizer, K_fertilizer, harvest_date.

## NOT PROCESSED
# Antagonistic potential of the seven actinomycetes.xlsx: in vitro dual-culture ratings.
# Effect of temperature of seven actinomycetes.xlsx: in vitro temperature/pH/salinity/fungicide/metabolite assays.
# Metadata docx files: unit notes used above.
# Field agronomic and glasshouse sheets: Seed weight (g/plant), Leaf weight (g/plant), Shoot weight (g/plant), Root weight (g/plant), Pod weight (g/plant) — per-plant weights without plant density cannot be converted to weight per unit land area (kg/ha).

## NEW VARIABLES
# leaf_area_: leaf area (cm2/plant).
# pod_number_plant_: pods per plant.
# seed_number_plant_: seeds per plant.
# root_length_: scanned total root length (cm/plant).
# root_volume_: root volume as labeled in source (cm2/plant).


carob_script <- function(path) {

"
Data on biological control and plant growth promotion traits of Streptomyces species under greenhouse and field conditions in Chickpea

This dataset shows the seven most promising isolates of Streptomyces (BCA-546,BCA-659,BCA-667, BCA-689, BCA-698, CAI-133, and CAI-8) were evaluated for their physiological, plant growth-promoting traits and antagonistic activity under in vitro and in planta conditions and also performed their plant growth promoting activity under green house conditions. At 45 days after sowing, observations including the root length, root volume, leaf area, leaf weight, root weight, shoot weight and nodule weight were recorded, whereas at final harvest, the shoot weight, root weight, pod numbers and pod weight were recorded. The experiments were laid out in a randomized complete block design (RCBD) with three replicates and subplot sizes of 4 m × 3 ridges (rows) in 2012 Rabi season, nodule number, leaf area, leaf weight, pod number, shoot weight and root weight were recorded at 60 days. At final harvest, parameters including seed weight, seed number, stover yield, grain yield and total dry matter were recorded. soil samples were collected from the top 15 cm of the soil profile at the harvest stage and analysed for total nitrogen, available phosphorous and organic carbon %. Data sets were analysed and published. Publication details can be found below in publication section        Experiment location on Google Map
"

	uri <- "doi:10.21421/D2/LQWL2I"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "ICRISAT",
		publication = "doi:10.1007/s40003-017-0278-2",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "seed_treatment",
		response_vars = "yield;dmy_residue;dmy_total;nodule_plant",
		notes = NA,
		carob_contributor = "Cedric Ngakou",
		carob_date = "2026-12-10",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 85,
		carob_effort = 1
	)

	f <- ff[basename(ff) == "Effect of the seven actinomycetes on agronomic.xlsx"]
	f1 <- ff[basename(ff) == "Biological control and plant growth-promotion traits of glasshouse.xlsx"]
	f2 <- ff[basename(ff) == "Effect of the seven actinomycetes on the rhizosphere.xlsx"]
	r <- carobiner::read.excel(f, na="NA")
	r1 <- carobiner::read.excel(f1, na="NA")
	r2 <- carobiner::read.excel(f2, na="NA")
	trt <- trimws(as.character(r$Treatment))

	# Field data
	d1 <- data.frame(
		trial_id = "Patancheru_2012",
		country = "India",
		adm1 = "Telangana",
		adm2 = "Sangareddy",
		location = "Patancheru",
		site = "ICRISAT field BP-13",
		latitude = 17.50,
		longitude = 78.26667,
		elevation = 549,
		geo_from_source = TRUE, # from paper
		geo_uncertainty = 1500,
		variety = "ICCV 2",
		crop = "chickpea",
		treatment = trt,
		seed_treatment = trt,
		inoculant = ifelse(trt == "Control", NA_character_, trt),
		inoculated = trt != "Control",
		rep = as.integer(r[["Replication number"]]),
		planting_date = "2012",
		season = "rabi",
		seed_number_plant_ = as.numeric(r[["Seed number"]]),
		yield = as.numeric(r[["Grain weight"]]) * 1000,
		dmy_residue = as.numeric(r[["Stover weight"]]) * 1000,
		dmy_total = as.numeric(r[["Dry matter"]]) * 1000,
		yield_part = "seed",
		yield_moisture = 0,
		irrigated = TRUE,
		on_farm = FALSE,
		is_survey = FALSE,
		# site soil (0-15 cm) from the paper
		soil_clay = 53,
		soil_silt = 21,
		soil_sand = 25
	)

	# Glasshouse data (one wide row per treatment x rep; 45 and 90 DAS traits go in long)
	tg <- trimws(as.character(r1$Treatment))
	r1_rep <- as.integer(r1[["Replication number"]])
	gh_plots <- unique(data.frame(treatment = tg, rep = r1_rep))
	d2 <- data.frame(
		trial_id = "glasshouse_2012",
		country = "India",
		adm1 = "Telangana",
		adm2 = "Sangareddy",
		location = "Patancheru",
		site = "ICRISAT glasshouse",
		latitude = 17.50,
		longitude = 78.26667,
		elevation = 549,
		geo_from_source = TRUE, # from paper
		geo_uncertainty = 1500,
		variety = "ICCV 2",
		crop = "chickpea",
		treatment = gh_plots$treatment,
		seed_treatment = gh_plots$treatment,
		inoculant = ifelse(gh_plots$treatment == "Control", NA_character_, gh_plots$treatment),
		inoculated = gh_plots$treatment != "Control",
		rep = gh_plots$rep,
		planting_date = "2012",
		yield_part = "seed",
		irrigated = TRUE,
		on_farm = FALSE,
		is_survey = FALSE
	)

	d <- carobiner::bindr(d1, d2)
	d$record_id <- seq_len(nrow(d))
	dkey <- paste(d$trial_id, d$seed_treatment, d$rep, sep="|")

	# Field 60 DAS plant observations in long
	l1 <- data.frame(
		record_id = d$record_id[match(paste("Patancheru_2012", trt, as.integer(r[["Replication number"]]), sep="|"), dkey)],
		DAP = 60L,
		nodule_plant = as.numeric(r[["Nodule no plant"]]),
		leaf_area_ = as.numeric(r[["Leaf area"]]),
		pod_number_plant_ = as.numeric(r[["Pod number"]])
	)
	# Glasshouse 45 and 90 DAS plant observations in long
	l2 <- data.frame(
		record_id = d$record_id[match(paste("glasshouse_2012", tg, r1_rep, sep="|"), dkey)],
		DAP = as.integer(sub(" days", "", as.character(r1$Time))),
		root_length_ = as.numeric(r1[["Root length"]]),
		root_volume_ = as.numeric(r1[["Root volume"]]),
		leaf_area_ = as.numeric(r1[["Leaf area"]]),
		nodule_plant = as.numeric(r1[["Nodule no plant"]]),
		pod_number_plant_ = as.numeric(r1[["Pod number"]])
	)
	# Field rhizosphere soil (60 and 100 DAS, 0-15 cm) in long
	lsoil <- data.frame(
		record_id = d$record_id[match(paste("Patancheru_2012", trimws(as.character(r2$Treatment)), as.integer(r2[["Replication number"]]), sep="|"), dkey)],
		DAP = as.integer(r2$Days),
		depth_top = 0,
		depth_bottom = 15,
		soil_SOC = as.numeric(r2[["Organic Carbon"]]),
		soil_N_total = as.numeric(r2$Nitrogen),
		soil_P = as.numeric(r2$Phosphorus),
		soil_P_method = "Olsen"
	)

	long1 <- merge(l1, lsoil, by = c("record_id", "DAP"), all = TRUE)
	dlong <- carobiner::bindr(long1, l2)
	rownames(d) <- NULL
	rownames(dlong) <- NULL

	carobiner::write_files(path, meta, d, long=dlong)
}

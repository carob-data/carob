# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# tillers: tiller count as recorded (likely per m2; unit not stated in source).
# panicles_plant: panicles per plant.
# dehydrogenase: soil dehydrogenase activity (ug TPF g-1 soil 24 h-1).
# root_length: root length per area (m/m2).
# root_volume: root volume per area (cm3/m2).


carob_script <- function(path) {

"
Data on evaluation of Streptomyces strains isolated from herbal vermi compost for their plant growth-promotion traits in Rice

This dataset contains, Actinomycetes (CAI-13, CAI-85, CAI-93, CAI-140, CAI-155 and KAI-180) were evaluated for production of PGP traits including siderophore, chitinase, cellulase, lipase, protease, hydrocyanic acid (HCN) and indole acetic acid (IAA) and β-1,3-glucanase. Siderophore production was estimated as per the protocol. The field experiment was conducted as with a medium duration rice variety at ICRISAT. The experiment was conducted in randomized complete block design (RCBD) with three replications and subplot sizes of 10 m × 7.5 m. Rice was grown by the system of rice intensification (SRI) method. The 12-day-old single rice seedlings were uprooted from the nursery and the roots were dipped in the respective actinomycete broth (containing 108 CFU/ ml) for 45 min and transplanted at a row-to row and a plant-to-plant spacing of 25 cm. The actinomycetes (1000 ml; 108 CFU/ mL) were applied once in two weeks until the flowering stage along with the irrigation. observed for plant height (cm), total tillers, total panicles (per plant), panicle length (cm), filled grain number and weight (g), SPAD reading, stover yield, grain yield, total dry matter and 1000 grain weight. Root samples were also collected from 0–15 and 15–30 cm soil profile and analyzed for root length volume and dry weight Soil samples were collected from 0–15 cm soil profile, at harvest, and analyzed for soil chemistry and biological traits.        Experiment location on Google Map
"

issues <- "
	\"No of tillers\" has no stated unit (values 430-705 match tillers/m2 in sister dataset LYDOZ7; kept as tillers).
"

notes <- "
	SRI rice trial of six actinomycetes, a consortium, and control on ICRISAT field B1, Patancheru, RCBD (10 x 7.5 m, 25 x 25 cm, irrigated).
	Grain, shoot, and total dry matter converted from g/m2 to kg/ha on a dry basis (Shoot + Grain = Dry matter; yield_moisture = 0).
	Harvest rhizosphere soil (0-15 cm, reps 1-3; rep 4 NA, one soil N missing) merged onto d; root depth profile (0-15, 15-30 cm) in long.
	Four yield-file rows have missing grain/shoot/dry matter (kept with NA yield).
	ICRISAT Patancheru coordinates (17.511, 78.275; geo_from_source = FALSE, geo_uncertainty = 2000 m) assigned.
	MISSING
	Season/year, variety name, fertilizer rates, and planting/harvest dates are not reported in the files.
	NOT PROCESSED
	Effect of salinity, pH, temperature and Fungi.xlsx: in vitro tolerance assays of isolates.
"

	uri <- "doi:10.21421/D2/NWZJVP"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "ICRISAT",
		publication = "doi:10.1016/j.micres.2013.09.008",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "seed_treatment",
		response_vars = "yield;dmy_residue;dmy_total;plant_height;SPAD;seed_weight",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 85,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Effect of the six actinomycetes and yield of Rice.xlsx"]
	r <- carobiner::read.excel(f, na="NA")
	trt <- trimws(as.character(r$Treatment))

	d <- data.frame(
		record_id = seq_len(nrow(r)),
		trial_id = "Patancheru_B1",
		country = "India",
		adm1 = "Telangana",
		adm2 = "Sangareddy",
		location = "Patancheru",
		site = "ICRISAT field B1",
		latitude = 17.511,
		longitude = 78.275,
		geo_from_source = FALSE,
		geo_uncertainty = 2000,
		geo_source = "gazetteer",
		crop = "rice",
		treatment = trt,
		seed_treatment = trt,
		inoculant = ifelse(trt == "Control", NA_character_, trt),
		inoculated = trt != "Control",
		rep = as.integer(r[["Replication number"]]),
		plot_area = 10 * 7.5,
		row_spacing = 25,
		plant_spacing = 25,
		irrigated = TRUE,
		plant_height = as.numeric(r[["Plant height"]]),
		tillers = as.numeric(r[["No of tillers"]]),
		panicles_plant = as.numeric(r$Panicles),
		panicle_length = as.numeric(r[["Panicle length"]]),
		SPAD = as.numeric(r$SPAD),
		seed_weight = as.numeric(r[["Thousand seed weight"]]),
		yield = as.numeric(r[["Grain weight"]]) * 10,
		dmy_residue = as.numeric(r[["Shoot weight"]]) * 10,
		dmy_total = as.numeric(r[["Dry matter"]]) * 10,
		yield_part = "grain",
		yield_isfresh = FALSE,
		yield_moisture = 0,
		on_farm = FALSE,
		is_survey = FALSE
	)

	f1 <- ff[basename(ff) == "Effect of the six actinomycetes on soil properties.xlsx"]
	r1 <- carobiner::read.excel(f1, na="NA")
	s <- data.frame(
		seed_treatment = trimws(as.character(r1$Treatment)),
		rep = as.integer(r1[["Replication number"]]),
		soil_N_total = as.numeric(r1$Nitrogen),
		soil_P = as.numeric(r1$Phosphorus),
		soil_SOC = as.numeric(r1[["Organic carbon"]]),
		soil_MBC = as.numeric(r1[["Microbial boimass C"]]),
		soil_MBN = as.numeric(r1[["Microbial boimass N"]]),
		dehydrogenase = as.numeric(r1$Dehydrogenase)
	)
	d <- merge(d, s, by=c("seed_treatment", "rep"), all.x=TRUE, sort=FALSE)
	d <- d[order(d$record_id), ]

	f2 <- ff[basename(ff) == "Effect of the six actinomycetes on the development in Rice.xlsx"]
	r2 <- carobiner::read.excel(f2, na="NA")
	dkey <- paste(d$seed_treatment, d$rep, sep="|")
	rkey <- paste(trimws(as.character(r2$Treatment)), as.integer(r2[["Replication number"]]), sep="|")
	depth <- as.character(r2$Depth)
	dlong <- data.frame(
		record_id = d$record_id[match(rkey, dkey)],
		depth_top = as.numeric(sub("-.*", "", depth)),
		depth_bottom = as.numeric(sub(".*-", "", depth)),
		root_length = as.numeric(r2[["Root length"]]),
		root_volume = as.numeric(r2[["Root volume"]]),
		# Abstract states root dry weight; g/m2 * 10 -> kg/ha
		dmy_roots = as.numeric(r2[["Root weight"]]) * 10
	)
	rownames(d) <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}

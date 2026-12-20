# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# panicles_plant: panicles per plant
# filled_grain_count: filled grain count (basis not stated)
# dehydrogenase: soil dehydrogenase activity (ug TPF g-1 soil 24 h-1)
# root_length: root length per area as recorded (docx writes mm-2; matches m/m2 in sister dataset)
# root_volume: root volume (cm3/m2)


carob_script <- function(path) {

"
Data on evaluation of Streptomyces spp. for their plant-growth promotion traits in Rice

The dataset contains five strains of Streptomyces (CAI-17, CAI-68, CAI-78, KAI-26, and KAI-27) were previously reported to have potential for charcoal rot control and plant growth promotion (PGP) in sorghum. In this study, those 5 Streptomyces strains were characterized for their enzymatic activities and evaluated for their PGP capabilities on rice. All the Streptomyces strains were able to produce lipase and β-1,3-glucanase; grew in NaCl (up to 8%), at pH 5–13, and at temperatures 20–40 °C; and were resistant to ampicillin, sensitive to nalidixic acid, and highly sensitive to chloramphenicol, kanamycin, streptomycin, and tetracycline. They were highly tolerant to the fungicide bavistin but were highly sensitive to benlate, benomyl, and radonil. When evaluated on Rice in the field, Streptomyces significantly enhanced tiller and panicle numbers, stover and grain yields, dry matter, root length, volume and dry weight, compared with the control. In the rhizosphere at harvest, microbial biomass carbon and nitrogen, dehydrogenase activity, total nitrogen, available phosphorus, and % organic carbon were also found significantly higher in Streptomyces-treated plots than in the control plots.         Experiment location on Google Map
"

	issues <- "
	Root length docx unit says mm-2 (ambiguous; range 400-8000 matches m/m2 in sister doi:10.21421/D2/NWZJVP); kept as recorded in root_length.
	Filled grain count has no stated per-panicle vs per-plant basis in docx; kept in filled_grain_count.
"

	notes <- "
	Rice Streptomyces inoculant trial (5 strains + control) on ICRISAT field B1, Patancheru, India.
	Assigned ICRISAT Patancheru coordinates (17.511, 78.275; geo_from_source = FALSE, geo_uncertainty = 2000 m).
	Grain, stover, and total dry matter converted g/m2 * 10 -> kg/ha (dry basis, yield_moisture = 0); Total tillers/m2 * 10000 mapped to stem_density (4.8-6.5M stems/ha, legitimate for dense rice).
	Harvest 0-15 cm rhizosphere soil kept in d; 0-15 and 15-30 cm root length, volume, and dry weight stored in long.
	Missing: planting_date, harvest_date, variety, N_fertilizer, P_fertilizer, K_fertilizer, irrigated, design.
	Not processed: Effect of Streptomyces strains on the morphology-3-4-6.xlsx (duplicate of Field harvest analysis.xlsx); in vitro tolerance assays; metadata docx files.
	Not processed: Field harvest analysis.xlsx: Filled grain weight (g, basis unstated and no plant/panicle density to convert to kg/ha).
"

	uri <- "doi:10.21421/D2/LYDOZ7"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "ICRISAT",
		publication = "doi:10.1139/cjm-2013-0287",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "seed_treatment",
		response_vars = "yield;dmy_residue;dmy_total;plant_height",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 85,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Field harvest analysis.xlsx"]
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
		rep = as.integer(r[["Replication  number"]]),
		plant_height = as.numeric(r[["Plant height"]]),
		panicles_plant = as.numeric(r[["Total panicle"]]),
		panicle_length = as.numeric(r[["Panicle length"]]),
		filled_grain_count = as.numeric(r[["Filled grain count"]]),
		stem_density = as.numeric(r[["Total tillers"]]) * 10000,
		yield = as.numeric(r[["Grain yield"]]) * 10,
		dmy_residue = as.numeric(r[["Stover yield"]]) * 10,
		dmy_total = as.numeric(r[["Dry matter"]]) * 10,
		soil_MBC = as.numeric(r$MBC),
		soil_MBN = as.numeric(r$MBN),
		dehydrogenase = as.numeric(r$Dehydrogenase),
		soil_N_total = as.numeric(r$Nitrogen),
		soil_P = as.numeric(r$Phosphorus),
		soil_SOC = as.numeric(r[["Organic carbon"]]),
		yield_part = "grain",
		yield_isfresh = FALSE,
		yield_moisture = 0,
		on_farm = FALSE,
		is_survey = FALSE
	)

	f1 <- ff[basename(ff) == "Effect of Streptomyces strains root development of rice.xlsx"]
	r1 <- carobiner::read.excel(f1, na="NA")
	dkey <- paste(d$seed_treatment, d$rep, sep="|")
	rkey <- paste(trimws(as.character(r1$Treatment)), as.integer(r1[["Replication number"]]), sep="|")
	depth <- as.character(r1$Depth)
	dlong <- data.frame(
		record_id = d$record_id[match(rkey, dkey)],
		depth_top = as.numeric(sub("-.*", "", depth)),
		depth_bottom = as.numeric(sub(".*-", "", depth)),
		root_length = as.numeric(r1[["Root length"]]),
		root_volume = as.numeric(r1[["Root volume"]]),
		# Abstract states root dry weight; g/m2 * 10 -> kg/ha
		dmy_roots = as.numeric(r1[["Root weight"]]) * 10
	)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}

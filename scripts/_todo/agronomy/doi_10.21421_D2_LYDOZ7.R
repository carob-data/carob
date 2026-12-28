# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# panicles_plant: panicles per plant
# filled_grains_panicle: filled grains per panicle
# dehydrogenase: soil dehydrogenase activity (ug TPF/g soil/24 h)
# root_length: root length per area (m/m2)
# root_volume: root volume per area (cm3/m2)

carob_script <- function(path) {

"
Data on evaluation of Streptomyces spp. for their plant-growth promotion traits in Rice

The dataset contains five strains of Streptomyces (CAI-17, CAI-68, CAI-78, KAI-26, and KAI-27) were previously reported to have potential for charcoal rot control and plant growth promotion (PGP) in sorghum. In this study, those 5 Streptomyces strains were characterized for their enzymatic activities and evaluated for their PGP capabilities on rice. All the Streptomyces strains were able to produce lipase and β-1,3-glucanase; grew in NaCl (up to 8%), at pH 5–13, and at temperatures 20–40 °C; and were resistant to ampicillin, sensitive to nalidixic acid, and highly sensitive to chloramphenicol, kanamycin, streptomycin, and tetracycline. They were highly tolerant to the fungicide bavistin but were highly sensitive to benlate, benomyl, and radonil. When evaluated on Rice in the field, Streptomyces significantly enhanced tiller and panicle numbers, stover and grain yields, dry matter, root length, volume and dry weight, compared with the control. In the rhizosphere at harvest, microbial biomass carbon and nitrogen, dehydrogenase activity, total nitrogen, available phosphorus, and % organic carbon were also found significantly higher in Streptomyces-treated plots than in the control plots.
"

issues <- "
	Plant height, tillers, stover and grain yield of CAI-78 and KAI-26 are exchanged between the data and the paper; data kept.
	Control plots: the grain yields are 7800, 7800 and 7850 kg/ha (replicates 1, 2, 3), but 7500, 8200 and 7850 in doi:10.21421/D2/NWZJVP (replicates 1, 2, 4). The stover yield of replicate 3 is 100 kg/ha lower. These are the same plots: the soil data, and the numbers of panicles (35, 36), are the same by replicate, and other values differ in one digit (e.g. 473 and 483 tillers in replicate 1). Thus one of the yields is a data error in the source, not another measurement. It is not known which yields are right.
"

notes <- "
	Field trial of 5 Streptomyces strains and an untreated control on rice (system of rice intensification) at ICRISAT Patancheru.
	Variety, design, dates, spacing, irrigation, weeding and soil texture are from the paper.
	Planting date is the nursery sowing date: transplanting date minus 12 days (seedling age).
	duplicate_of: the 3 control plots are also in doi:10.21421/D2/NWZJVP.
	Dry matter = stover + grain, therefore yield_moisture = 0.
	Tillers per m2 are stored as stem_density; the values are above the terminag maximum but normal for rice.
	Root length has the unit mm-2 in the metadata; it is m m-2, as in NWZJVP.
	Filled grains are per panicle (the unit is not given), as follows from the yield.
	Coordinates are the center of field B1 as outlined on the Google map linked in the dataset description.
	MISSING: N_fertilizer, P_fertilizer, K_fertilizer.
	NOT PROCESSED: Effect of Streptomyces strains on the morphology-3-4-6.xlsx (same as Field harvest analysis.xlsx).
	NOT PROCESSED: laboratory tolerance tests, and filled grain weight per panicle.
"

	uri <- "doi:10.21421/D2/LYDOZ7"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "ICRISAT",
		publication = "doi:10.1139/cjm-2013-0287",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "inoculant",
		response_vars = "yield;dmy_residue;dmy_total;plant_height;stem_density;dmy_roots",
		related_to = "overlaps:doi_10.21421_D2_NWZJVP",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "Field harvest analysis.xlsx"]
	f2 <- ff[basename(ff) == "Effect of Streptomyces strains root development of rice.xlsx"]

	r1 <- carobiner::read.excel(f1, fix_names=TRUE, na="NA")
	r2 <- carobiner::read.excel(f2, fix_names=TRUE, na="NA")

	trt <- trimws(r1$Treatment)
	d <- data.frame(
		record_id = seq_len(nrow(r1)),
		country = "India",
		adm1 = "Telangana",
		adm2 = "Medak",
		location = "Patancheru",
		site = "ICRISAT field B1",
		longitude = 78.2707,
		latitude = 17.4948,
		geo_from_source = TRUE,
		geo_uncertainty = 100,
		geo_source = NA,
		trial_id = "Patancheru_2011",
		plot_id = paste(trt, r1$Replication.number, sep="-"),
		rep = as.integer(r1$Replication.number),
		crop = "rice",
		variety = "Sampada",
		treatment = trt,
		inoculant = ifelse(trt == "Control", "none", trt),
		inoculated = trt != "Control",
		season = "dry",
		planting_date = "2011-12-15",
		transplanting_date = "2011-12-27",
		transplanting_days = 12,
		harvest_date = "2012-05-23",
		planting_method = "transplanting",
		row_spacing = 25,
		plant_spacing = 25,
		plot_area = 75,
		irrigated = TRUE,
		irrigation_scheduling = "alternate wetting and drying",
		weeding_times = 4L,
		weeding_dates = "2012-01-06;2012-01-16;2012-01-26;2012-02-05",
		soil_texture = "sandy loam",
		soil_sand = 55,
		soil_silt = 17,
		soil_clay = 28,
		plant_height = r1$Plant.height,
		stem_density = r1$Total.tillers * 10000,
		panicles_plant = r1$Total.panicle,
		panicle_length = r1$Panicle.length,
		filled_grains_panicle = r1$Filled.grain.count,
		yield = r1$Grain.yield * 10,
		dmy_residue = r1$Stover.yield * 10,
		dmy_total = r1$Dry.matter * 10,
		yield_part = "grain",
		yield_moisture = 0,
		on_farm = FALSE,
		is_survey = FALSE
	)

	dsoil <- data.frame(
		record_id = d$record_id,
		growth_stage = "harvest",
		depth_top = 0,
		depth_bottom = 15,
		soil_SOC = r1$Organic.carbon,
		soil_N_total = r1$Nitrogen,
		soil_P = r1$Phosphorus,
		soil_MBC = r1$MBC,
		soil_MBN = r1$MBN,
		dehydrogenase = r1$Dehydrogenase
	)
	droot <- data.frame(
		record_id = d$record_id[match(paste(trimws(r2$Treatment), r2$Replication.number, sep="-"), d$plot_id)],
		growth_stage = "harvest",
		depth_top = as.numeric(sub("-.*", "", r2$Depth)),
		depth_bottom = as.numeric(sub(".*-", "", r2$Depth)),
		root_length = r2$Root.length,
		root_volume = r2$Root.volume,
		dmy_roots = r2$Root.weight * 10
	)
	dlong <- merge(dsoil, droot, by=c("record_id", "growth_stage", "depth_top", "depth_bottom"), all=TRUE)
	stopifnot(!anyNA(dlong$record_id))

	soilmeta <- data.frame(variable="soil_P", method="Olsen")

	# the control plots 1, 2 and 3 are replicates 1, 2 and 4 of NWZJVP; found by the stover yields (one differs by 100 kg/ha). The grain yields differ, see issues
	d$duplicate_of <- ifelse(d$treatment == "Control", "doi_10.21421_D2_NWZJVP", NA)
	# keep these records when compiling, because the experiment has no other control plots
	d$duplicate_keep <- ifelse(is.na(d$duplicate_of), NA, TRUE)

	carobiner::write_files(path, meta, d, long=dlong, var_meta=soilmeta, issues=issues, notes=notes)
}

# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# panicles_plant: panicles per plant
# dehydrogenase: soil dehydrogenase activity (ug TPF/g soil/24 h)
# root_length: root length per area (m/m2)
# root_volume: root volume per area (cm3/m2)

carob_script <- function(path) {

"
Data on evaluation of Streptomyces strains isolated from herbal vermi compost for their plant growth-promotion traits in Rice

This dataset contains, Actinomycetes (CAI-13, CAI-85, CAI-93, CAI-140, CAI-155 and KAI-180) were evaluated for production of PGP traits including siderophore, chitinase, cellulase, lipase, protease, hydrocyanic acid (HCN) and indole acetic acid (IAA) and β-1,3-glucanase. Siderophore production was estimated as per the protocol. The field experiment was conducted as with a medium duration rice variety at ICRISAT. The experiment was conducted in randomized complete block design (RCBD) with three replications and subplot sizes of 10 m × 7.5 m. Rice was grown by the system of rice intensification (SRI) method. The 12-day-old single rice seedlings were uprooted from the nursery and the roots were dipped in the respective actinomycete broth (containing 108 CFU/ ml) for 45 min and transplanted at a row-to row and a plant-to-plant spacing of 25 cm. The actinomycetes (1000 ml; 108 CFU/ mL) were applied once in two weeks until the flowering stage along with the irrigation. observed for plant height (cm), total tillers, total panicles (per plant), panicle length (cm), filled grain number and weight (g), SPAD reading, stover yield, grain yield, total dry matter and 1000 grain weight. Root samples were also collected from 0–15 and 15–30 cm soil profile and analyzed for root length volume and dry weight Soil samples were collected from 0–15 cm soil profile, at harvest, and analyzed for soil chemistry and biological traits.
"

issues <- "
	The paper has 3 replications; the yield and tiller data have 4 (kept).
	Control plots: the grain yields are 7500, 8200 and 7850 kg/ha (replicates 1, 2, 4), but 7800, 7800 and 7850 in doi:10.21421/D2/LYDOZ7 (replicates 1, 2, 3). The stover yield of replicate 4 is 100 kg/ha higher. These are the same plots: the soil data, and the numbers of panicles (35, 36), are the same by replicate, and other values differ in one digit (e.g. 473 and 483 tillers in replicate 1). Thus one of the yields is a data error in the source, not another measurement. It is not known which yields are right.
	The paper has a mean of 7730 kg/ha for the control; the mean of the data is 7850.
"

notes <- "
	Field trial of 6 Streptomyces strains, a consortium of these, and an untreated control on rice at ICRISAT Patancheru.
	Rice was grown with the system of rice intensification; dates, variety, irrigation and soil texture are from the paper.
	Planting date is the nursery sowing date: transplanting date minus 12 days (seedling age).
	duplicate_in: 3 of the 4 control plots are also in doi:10.21421/D2/LYDOZ7.
	Dry matter = shoot + grain, therefore yield_moisture = 0.
	Tillers per m2 are stored as stem_density; the values are above the terminag maximum but normal for rice.
	Four plots have no yield in the source; soil and roots were sampled in replications 1 to 3.
	Coordinates are the center of field B1 as outlined on the Google map linked in the dataset description.
	MISSING: N_fertilizer, P_fertilizer, K_fertilizer.
	NOT PROCESSED: laboratory tolerance tests.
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
		treatment_vars = "inoculant",
		response_vars = "yield;dmy_residue;dmy_total;plant_height;SPAD;seed_weight;stem_density;dmy_roots",
		related_to = "overlaps:doi_10.21421_D2_LYDOZ7",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "Effect of the six actinomycetes and yield of Rice.xlsx"]
	f2 <- ff[basename(ff) == "Effect of the six actinomycetes on soil properties.xlsx"]
	f3 <- ff[basename(ff) == "Effect of the six actinomycetes on the development in Rice.xlsx"]

	r1 <- carobiner::read.excel(f1, fix_names=TRUE, na="NA")
	r2 <- carobiner::read.excel(f2, fix_names=TRUE, na="NA")
	r3 <- carobiner::read.excel(f3, fix_names=TRUE, na="NA")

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
		inoculant = ifelse(trt == "Control", "none", ifelse(trt == "Consortia", "CAI-13;CAI-85;CAI-93;CAI-140;CAI-155;KAI-180", trt)),
		inoculated = trt != "Control",
		season = "dry",
		planting_date = "2011-12-16",
		transplanting_date = "2011-12-28",
		transplanting_days = 12,
		harvest_date = "2012-05-24",
		planting_method = "transplanting",
		row_spacing = 25,
		plant_spacing = 25,
		plot_area = 75,
		irrigated = TRUE,
		irrigation_scheduling = "alternate wetting and drying",
		weeding_times = 4L,
		weeding_dates = "2012-01-07;2012-01-17;2012-01-27;2012-02-06",
		soil_texture = "sandy loam",
		soil_sand = 55,
		soil_silt = 17,
		soil_clay = 28,
		plant_height = r1$Plant.height,
		stem_density = r1$No.of.tillers * 10000,
		panicles_plant = r1$Panicles,
		panicle_length = r1$Panicle.length,
		SPAD = r1$SPAD,
		seed_weight = r1$Thousand.seed.weight,
		yield = r1$Grain.weight * 10,
		dmy_residue = r1$Shoot.weight * 10,
		dmy_total = r1$Dry.matter * 10,
		yield_part = "grain",
		yield_moisture = 0,
		on_farm = FALSE,
		is_survey = FALSE
	)

	dsoil <- data.frame(
		record_id = d$record_id[match(paste(trimws(r2$Treatment), r2$Replication.number, sep="-"), d$plot_id)],
		growth_stage = "harvest",
		depth_top = 0,
		depth_bottom = 15,
		soil_SOC = r2$Organic.carbon,
		soil_N_total = r2$Nitrogen,
		soil_P = r2$Phosphorus,
		soil_MBC = r2$Microbial.boimass.C,
		soil_MBN = r2$Microbial.boimass.N,
		dehydrogenase = r2$Dehydrogenase
	)
	droot <- data.frame(
		record_id = d$record_id[match(paste(trimws(r3$Treatment), r3$Replication.number, sep="-"), d$plot_id)],
		growth_stage = "harvest",
		depth_top = as.numeric(sub("-.*", "", r3$Depth)),
		depth_bottom = as.numeric(sub(".*-", "", r3$Depth)),
		root_length = r3$Root.length,
		root_volume = r3$Root.volume,
		dmy_roots = r3$Root.weight * 10
	)
	dlong <- merge(dsoil, droot, by=c("record_id", "growth_stage", "depth_top", "depth_bottom"), all=TRUE)
	stopifnot(!anyNA(dlong$record_id))

	soilmeta <- data.frame(variable="soil_P", method="Olsen")

	# the control plots, except replicate 3 (no data), are also in LYDOZ7; found by the stover yields
	d$duplicate_in <- ifelse(d$treatment == "Control" & d$rep != 3, "doi_10.21421_D2_LYDOZ7", NA)

	carobiner::write_files(path, meta, d, long=dlong, var_meta=soilmeta, issues=issues, notes=notes)
}

# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# seed_number_plant: seeds per plant at harvest
# pod_number_plant: pods per plant
# leaf_area: leaf area per plant (cm2/plant)
# dehydrogenase: soil dehydrogenase activity (ug TPF/g soil/24 h)

carob_script <- function(path) {

"
Data on evaluation of broad-spectrum Streptomyces sp. for plant growth promotion traits in Chickpea (Cicer arietinum L.)

The experiment was done for two consecutive post-rainy cropping seasons in 2012−13 and 2013–14 at the International Crops Research Institute for the Semi-arid Tropics (ICRISAT). The test Streptomyces (CAI-21, CAI-26 and MMA-32) were grown individually on a starch casein broth at 28 °C for 4–5 days. Seeds of Chickpea (variety ICCV2) were treated individually with a Streptomyces strain (108 CFU per ml) for 45 min and sown by hand planting. Samplings were done at 30 days after sowing (DAS), 60 DAS and at crop maturity. On the day of sampling, plant aerial and underground parts were harvested separately with care to eliminate border effects in each plot, and dried to constant weight in dryers equipped with high air draught at 45 °C for 72 h; total dry weights were recorded. At 30 DAS, nodule number, nodule weight, root weight and shoot weight and at 60 DAS, plant height, pod number, pod weight, leaf area, leaf weight and stem weight were recorded in both seasons (2012–2013 and 2013–2014). At crop maturity, stover yield, grain yield, total dry matter (TDM), 1000 seed weight, pod weight, seed number and seed weight were recorded in both seasons.
"

issues <- "
	Soil samples have no plot numbers; the 2012-13 samples are assumed to be from replications 2 and 3 (see notes).
	Control plots 2012-13: the grain yields are 1697, 1690 and 1672 kg/ha (replicates 1, 2, 3), but 1707, 1700 and 1662 in doi:10.21421/D2/VR7CIY. Stover yields are the same.
	Control plots 2013-14: the grain yields are 1665, 1663 and 1646 kg/ha (replicates 1, 2, 3), but 1565, 1553 and 1546 in doi:10.21421/D2/LFIFZF. Stover yields are the same. These are the same plots. In 2012-13, by replicate, the numbers of nodules (9, 15, 13) and pods (38, 46, 44) are the same, and other values differ in one digit (e.g. leaf area 725, 705 and 655 in replicate 1). In 2013-14, by replicate, the numbers of nodules (48, 50, 50) and soil P are the same or nearly the same, and other values differ in one digit (e.g. soil N 758, 748 and 738 in replicate 1). Thus one of the yields is a data error in the source, not another measurement. The means are the same as in the papers, and it is not known which yields are right.
"

notes <- "
	Field trials of 3 Streptomyces strains and an untreated control on chickpea at ICRISAT Patancheru, 2012-13 and 2013-14.
	Design, sowing and harvest dates, row spacing, fertilizer, irrigation, and soil texture are from the paper.
	duplicate_of: the 6 control plots are also in doi:10.21421/D2/VR7CIY (2012-13) and doi:10.21421/D2/LFIFZF (2013-14), and in the other datasets listed in related_to.
	Soil replications 1 and 2 of 2012-13 are field replications 2 and 3: the controls equal those in VR7CIY, which has plot numbers.
	Leaf area and leaf weight are exchanged in the 2013-14 data; corrected.
	MBC and dehydrogenase of Control and CAI-21 are exchanged in the 2013-14 data; corrected with the paper and MMLD6W.
	Dry matter = stover + grain, therefore yield_moisture = 0.
	Coordinates for 2013-14 are the center of field BP13B on the Google map linked in the dataset description.
	The 2012-13 controls were in field BP11 according to VR7CIY; coordinates for that season are from VR7CIY.
	MISSING: K_fertilizer, plot_area (4 m x 3 ridges), plant_density (the paper has a target of 26 plants/m2).
	NOT PROCESSED: weights per plant, because the harvested plant density is not known.
"

	uri <- "doi:10.21421/D2/ZNKSUT"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "ICRISAT",
		publication = "http://oar.icrisat.org/9056/",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "seed_treatment",
		response_vars = "yield;dmy_residue;dmy_total;seed_weight;plant_height;nodule_plant",
		related_to = "overlaps:doi_10.21421_D2_VR7CIY;overlaps:doi_10.21421_D2_LFIFZF;overlaps:doi_10.21421_D2_GJF2XR;overlaps:doi_10.21421_D2_MMLD6W;overlaps:doi_10.21421_D2_8RNMPO;overlaps:doi_10.21421_D2_LQWL2I;overlaps:doi_10.21421_D2_AZWTBP",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "Effect of the three Streptomyces sp Chickpea.xlsx"]
	f2 <- ff[basename(ff) == "Effect of the three sp on rhizosphere.xlsx"]
	f3 <- ff[basename(ff) == "Effect of the three Streptomyces sp 30das.xlsx"]
	f4 <- ff[basename(ff) == "Effect of the three Streptomyces sp 60das.xlsx"]

	r1 <- carobiner::read.excel(f1, fix_names=TRUE, na="NA")
	r2 <- carobiner::read.excel(f2, fix_names=TRUE, na="NA")
	r3 <- carobiner::read.excel(f3, fix_names=TRUE, na="NA")
	r4 <- carobiner::read.excel(f4, fix_names=TRUE, na="NA")

	trt <- trimws(r1$Treatment)
	first <- r1$Year == "2012/13"
	d <- data.frame(
		record_id = seq_len(nrow(r1)),
		country = "India",
		adm1 = "Telangana",
		adm2 = "Medak",
		location = "Patancheru",
		site = ifelse(first, "ICRISAT field BP-11", "ICRISAT field BP-13B"),
		longitude = ifelse(first, 78.2678, 78.2684),
		latitude = ifelse(first, 17.5099, 17.5069),
		geo_from_source = !first,
		geo_uncertainty = ifelse(first, 250, 100),
		geo_source = ifelse(first, "doi:10.21421/D2/VR7CIY", NA),
		trial_id = ifelse(first, "Patancheru_2012", "Patancheru_2013"),
		plot_id = paste(r1$Year, trt, r1$Replication.number, sep="-"),
		rep = as.integer(r1$Replication.number),
		crop = "chickpea",
		variety = "ICCV 2",
		variety_type = "kabuli",
		treatment = trt,
		seed_treatment = ifelse(trt == "Control", "none", trt),
		inoculant = ifelse(trt == "Control", "none", trt),
		inoculated = trt != "Control",
		season = "rabi",
		planting_date = ifelse(first, "2012-10-10", "2013-11-02"),
		harvest_date = ifelse(first, "2013-01-17", "2014-02-07"),
		row_spacing = 30,
		N_fertilizer = 18,
		P_fertilizer = 20,
		fertilizer_type = "DAP",
		irrigated = TRUE,
		irrigation_number = 2L,
		irrigation_dates = ifelse(first, "2012-10-31;2012-11-28", "2013-11-23;2013-12-21"),
		weeding_method = "manual",
		soil_type = "Vertisol",
		soil_texture = "clay",
		soil_sand = 25,
		soil_silt = 21,
		soil_clay = 53,
		yield = r1$Grain.yield * 1000,
		dmy_residue = r1$Stover.yield * 1000,
		dmy_total = r1$Dry.matter * 1000,
		yield_part = "seed",
		yield_moisture = 0,
		seed_weight = r1$Thousand.seed.weight,
		seed_number_plant = r1$Seed.no,
		on_farm = FALSE,
		is_survey = FALSE
	)

	d30 <- data.frame(
		record_id = d$record_id[match(paste(r3$Year, trimws(r3$Treatment), r3$Replication.number, sep="-"), d$plot_id)],
		DAP = 30L,
		nodule_plant = r3$Nodules.number
	)
	d60 <- data.frame(
		record_id = d$record_id[match(paste(r4$Year, trimws(r4$Treatment), r4$Replication.number, sep="-"), d$plot_id)],
		DAP = 60L,
		plant_height = r4$Plant.height,
		pod_number_plant = r4$Pod.number,
		# the columns are exchanged in the second season
		leaf_area = ifelse(r4$Year == "2013/14", r4$Leaf.weight, r4$Leaf.area)
	)

	soilrep <- r2$Replication.number + ifelse(r2$Year == "2012/13", 1, 0)
	dchem <- data.frame(
		record_id = d$record_id[match(paste(r2$Year, trimws(r2$Treatment), soilrep, sep="-"), d$plot_id)],
		growth_stage = "harvest",
		depth_top = 0,
		depth_bottom = 15,
		soil_SOC = r2$OC,
		soil_N_total = r2$Nitrogen,
		soil_P = r2$Phosphorus
	)
	# the biological data of Control and CAI-21 are exchanged in the second season
	biotrt <- trimws(r2$Treatment)
	i <- which(r2$Year == "2013/14" & biotrt %in% c("Control", "CAI-21"))
	biotrt[i] <- ifelse(biotrt[i] == "Control", "CAI-21", "Control")
	dbio <- data.frame(
		record_id = d$record_id[match(paste(r2$Year, biotrt, soilrep, sep="-"), d$plot_id)],
		soil_MBC = r2$Microbial.carbon,
		dehydrogenase = r2$Dehydrogenase
	)
	dsoil <- merge(dchem, dbio, by="record_id", all=TRUE)

	dlong <- carobiner::bindr(d30, d60, dsoil)
	stopifnot(!anyNA(dlong$record_id))
	soilmeta <- data.frame(variable="soil_P", method="Olsen")

	# the control plots have the same stover yields as in VR7CIY (2012-13) and LFIFZF (2013-14); the grain yields differ, see issues
	d$duplicate_of <- ifelse(d$treatment == "Control", ifelse(d$trial_id == "Patancheru_2012", "doi_10.21421_D2_VR7CIY", "doi_10.21421_D2_LFIFZF"), NA)
	# keep these records when compiling, because the experiment has no other control plots
	d$duplicate_keep <- ifelse(is.na(d$duplicate_of), NA, TRUE)

	carobiner::write_files(path, meta, d, long=dlong, var_meta=soilmeta, issues=issues, notes=notes)
}

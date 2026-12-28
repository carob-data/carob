# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# seed_number_plant: seeds per plant at harvest
# branch_number: branches per plant
# pod_number_plant: pods per plant
# leaf_area: leaf area per plant (cm2/plant)
# dehydrogenase: soil dehydrogenase activity (ug TPF/g soil/24 h)

carob_script <- function(path) {

"
Data on plant growth-promoting broad-spectrum Streptomyces sp. in chickpea and its effect on grain yield 2013-14

This data set contain replicated observations on PGP capabilities of five strains (CAI-17, CAI-68, CAI-78, KAI-26 and KAI-27) under field conditions in chickpea in the 2013-14, post-rainy seasons on Vertisols. All experiments were carried out at the International Crops Research Institute for the Semi-Arid Tropics. The experiment were laid out in a randomized complete block design (RCBD) with three replicates and subplot sizes of 4 m × 3 ridges (rows). In both the 2013-14 seasons, the nodule number, nodule weight, root weight and shoot weight were recorded at 30 days after sowing (DAS), and at 60 DAS, the plant height, pod number, pod weight, leaf area and stem weight were recorded. At both harvests, stover yield, grain yield, total dry matter, 1000-seed weight, pod weight, seed number and seed weight were recorded. Soil samples were collected from the top 15 cm of the soil profile at the harvest stage and analysed for total nitrogen, available phosphorous and % organic carbon, microbial biomass carbon and dehydrogenase activity. Data sets were analysed and published. Publication details can be found below in publication section.
"

issues <- "
	Harvest: stover, grain, pods and seed number of CAI-78 and KAI-26 are exchanged between the data and the paper; data kept.
	Control plots: the grain yields are 1565, 1553 and 1546 kg/ha (replicates 1, 2, 3). For the same plots, they are 100 to 120 kg/ha higher in doi:10.21421/D2/MMLD6W, doi:10.21421/D2/ZNKSUT and doi:10.21421/D2/GJF2XR, and 200 to 220 kg/ha higher in doi:10.21421/D2/AZWTBP. These are the same plots: by replicate, the numbers of nodules (48, 50, 50) and soil P are the same or nearly the same, and other values differ in one digit (e.g. soil N 758, 748 and 738 in replicate 1). Thus one of the yields is a data error in the source, not another measurement. The means are the same as in the papers. It is not known which yields are right, but the yields in this dataset are the lowest, and the effect of the strains may be too large.
"

notes <- "
	Field trial of 5 Streptomyces strains and an untreated control on chickpea at ICRISAT Patancheru, 2013-14 post-rainy season.
	Sowing and harvest dates, row spacing, fertilizer, irrigation, and soil texture are from the paper.
	The same trial in 2012-13 is doi:10.21421/D2/VR7CIY.
	duplicate_in: all records are also in doi:10.21421/D2/8RNMPO, and the 3 control plots are in all datasets listed in related_to.
	At 60 days the labels Control and KAI-27 are exchanged; corrected with the plot numbers, and as in the paper.
	Dry matter = stover + grain, therefore yield_moisture = 0.
	Soil was sampled in replications 1 and 2.
	Coordinates are the center of field BP13 as outlined on the Google map linked in the dataset description.
	MISSING: K_fertilizer, plot_area (4 m x 3 ridges), plant_density (the paper has a target of 26 plants/m2).
	NOT PROCESSED: weights per plant, because the harvested plant density is not known.
"

	uri <- "doi:10.21421/D2/LFIFZF"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "ICRISAT",
		publication = "doi:10.1186/s40064-015-0811-3",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "seed_treatment",
		response_vars = "yield;dmy_residue;dmy_total;seed_weight;plant_height;nodule_plant",
		related_to = "overlaps:doi_10.21421_D2_GJF2XR;overlaps:doi_10.21421_D2_MMLD6W;overlaps:doi_10.21421_D2_ZNKSUT;overlaps:doi_10.21421_D2_8RNMPO;overlaps:doi_10.21421_D2_AZWTBP",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "Data on plant growth-promoting broad-spectrum Streptomyces sp. in chickpea harvesting.xlsx"]
	f2 <- ff[basename(ff) == "Data on plant growth-promoting broad-spectrum Streptomyces sp. in chickpea soil biological propertiee.xlsx"]
	f3 <- ff[basename(ff) == "Data on plant growth-promoting broad-spectrum Streptomyces sp. in chickpea soil chemical flowering stage.xlsx"]
	f4 <- ff[basename(ff) == "Data on plant growth-promoting broad-spectrum Streptomyces sp. in chickpea soil chemical harvesting stage.xlsx"]
	f5 <- ff[basename(ff) == "Data on plant growth-promoting broad-spectrum Streptomyces sp. in vegetative growth sampling of chickpea at 60 DAS.xlsx"]
	f6 <- ff[basename(ff) == "Plant growth-promoting nodulation at 30 DAS broad-spectrum Streptomyces sp. in chickpea.xlsx"]

	r1 <- carobiner::read.excel(f1, fix_names=TRUE, na="NA")
	r2 <- carobiner::read.excel(f2, fix_names=TRUE, na="NA")
	r3 <- carobiner::read.excel(f3, fix_names=TRUE, na="NA")
	r4 <- carobiner::read.excel(f4, fix_names=TRUE, na="NA")
	r5 <- carobiner::read.excel(f5, fix_names=TRUE, na="NA")
	r6 <- carobiner::read.excel(f6, fix_names=TRUE, na="NA")

	trt <- trimws(r1$Treatment)
	d <- data.frame(
		record_id = seq_len(nrow(r1)),
		country = "India",
		adm1 = "Telangana",
		adm2 = "Medak",
		location = "Patancheru",
		site = "ICRISAT field BP-13",
		longitude = 78.2681,
		latitude = 17.5074,
		geo_from_source = TRUE,
		geo_uncertainty = 150,
		geo_source = NA,
		trial_id = "Patancheru_2013",
		plot_id = as.character(r1$Plot.no),
		rep = as.integer(r1$Replication.number),
		crop = "chickpea",
		variety = "ICCV 2",
		variety_type = "kabuli",
		treatment = trt,
		seed_treatment = ifelse(trt == "Control", "none", trt),
		inoculant = ifelse(trt == "Control", "none", trt),
		inoculated = trt != "Control",
		season = "rabi",
		planting_date = "2013-11-01",
		harvest_date = "2014-02-06",
		row_spacing = 30,
		N_fertilizer = 18,
		P_fertilizer = 20,
		fertilizer_type = "DAP",
		irrigated = TRUE,
		irrigation_number = 2L,
		irrigation_dates = "2013-11-22;2013-12-20",
		weeding_method = "manual",
		soil_type = "Vertisol",
		soil_texture = "clay",
		soil_sand = 26,
		soil_silt = 21,
		soil_clay = 52,
		yield = r1$Grain.yield * 1000,
		dmy_residue = r1$Stover.yield * 1000,
		dmy_total = r1$Dry.matter * 1000,
		yield_part = "seed",
		yield_moisture = 0,
		seed_weight = r1$Thousand.seed.weight,
		seed_number_plant = r1$Seed.number,
		on_farm = FALSE,
		is_survey = FALSE
	)

	d30 <- data.frame(
		record_id = d$record_id[match(r6$Plot.no, d$plot_id)],
		DAP = 30L,
		plant_height = r6$Plant.height,
		branch_number = r6$No.of.branches,
		nodule_plant = r6$No.of.nodules
	)
	# linked by plot number because the labels of Control and KAI-27 are exchanged in r5
	d60 <- data.frame(
		record_id = d$record_id[match(r5$Plot.no, d$plot_id)],
		DAP = 60L,
		plant_height = r5$Plant.height,
		branch_number = r5$No.of.branches,
		nodule_plant = r5$Nodule.number.per.plant,
		pod_number_plant = r5$Pod.number,
		leaf_area = r5$Leaf.area
	)
	dharv <- data.frame(
		record_id = d$record_id,
		growth_stage = "harvest",
		pod_number_plant = r1$Filled.pod.number
	)

	dflow <- data.frame(
		record_id = d$record_id[match(r3$Plot.no, d$plot_id)],
		growth_stage = "flowering",
		depth_top = 0,
		depth_bottom = 15,
		soil_SOC = r3$Organic.carbon,
		soil_N_total = r3$Nitrogen,
		soil_P = r3$Phosphorus
	)
	dchem <- data.frame(
		record_id = d$record_id[match(r4$Plot.no, d$plot_id)],
		growth_stage = "harvest",
		depth_top = 0,
		depth_bottom = 15,
		soil_SOC = r4$Organic.carbon,
		soil_N_total = r4$Nitrogen,
		soil_P = r4$Phosphorus
	)
	dbio <- data.frame(
		record_id = d$record_id[match(r2$Plot.no, d$plot_id)],
		soil_MBC = r2$Microbial.boimass.Carbon,
		dehydrogenase = r2$Dehydrogenase.activity
	)
	dsoil <- merge(dchem, dbio, by="record_id", all=TRUE)

	dlong <- carobiner::bindr(d30, d60, dharv, dflow, dsoil)
	stopifnot(!anyNA(dlong$record_id))
	soilmeta <- data.frame(variable="soil_P", method="Olsen")

	# the whole trial is also in 8RNMPO (same yields); the control plots are in other datasets as well (found by the stover yields)
	d$duplicate_in <- ifelse(d$treatment == "Control", "doi_10.21421_D2_8RNMPO;doi_10.21421_D2_MMLD6W;doi_10.21421_D2_ZNKSUT;doi_10.21421_D2_GJF2XR;doi_10.21421_D2_AZWTBP", "doi_10.21421_D2_8RNMPO")

	carobiner::write_files(path, meta, d, long=dlong, var_meta=soilmeta, issues=issues, notes=notes)
}

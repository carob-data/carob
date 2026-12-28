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
Data on plant growth-promoting broad-spectrum Streptomyces sp. in chickpea and its effect on Grain yield 2012-13

This data set contain replicated observations on PGP capabilities of five strains (CAI-17, CAI-68, CAI-78, KAI-26 and KAI-27) under field conditions in chickpea in the 2012-13, post-rainy seasons on Vertisols. All experiments were carried out at the International Crops Research Institute for the Semi-Arid Tropics.  The experiment were laid out in a randomized complete block design (RCBD) with three replicates and subplot sizes of 4 m × 3 ridges (rows). In both the 2012-13 seasons, the nodule number, nodule weight, root weight and shoot weight were recorded at 30 days after sowing (DAS), and at 60 DAS, the plant height, pod number, pod weight, leaf area and stem weight were recorded. At both harvests, stover yield, grain yield, total dry matter, 1000-seed weight, pod weight, seed number and seed weight were recorded.   Soil samples were collected from the top 15 cm of the soil profile at the harvest stage and analysed for total nitrogen, available phosphorous and % organic carbon, microbial biomass carbon and dehydrogenase activity.  Data sets were analysed and published. Publication details can be found below in publication section.
"

issues <- "
	Soil at harvest: MBC, SOC and P of CAI-78 and KAI-26 are exchanged between the data and the paper; data kept.
	The biological soil data have no plot numbers; assumed to be from the plots of the chemical soil data.
	Control plots: the grain yields are 1707, 1700 and 1662 kg/ha (replicates 1, 2, 3). For the same plots, they are 1687, 1680 and 1672 in doi:10.21421/D2/MMLD6W, 1697, 1690 and 1672 in doi:10.21421/D2/ZNKSUT, and 1700, 1660 and 1662 in doi:10.21421/D2/LQWL2I. These are the same plots: by replicate, the numbers of nodules (9, 15, 13) and pods (38, 46, 44) are the same, and other values differ in one digit (e.g. leaf area 725, 705 and 655 in replicate 1). Thus one of the yields is a data error in the source, not another measurement. It is not known which yields are right.
"

notes <- "
	Field trial of 5 Streptomyces strains and an untreated control on chickpea at ICRISAT Patancheru, 2012-13 post-rainy season.
	Variety, sowing and harvest dates, row spacing, fertilizer, irrigation, and soil texture are from the paper.
	The same trial in 2013-14 is doi:10.21421/D2/LFIFZF.
	duplicate_in: all records are also in doi:10.21421/D2/8RNMPO, and the 3 control plots are in all datasets listed in related_to.
	The harvest file repeats the plot number of replication 2 for replication 1; plot numbers are from the 60 days file.
	Soil replications 1 and 2 are plots of field replications 2 and 3; soil is linked by plot number.
	Dry matter = stover + grain, therefore yield_moisture = 0.
	Yield is NA for CAI-17 replication 2, as in the source.
	Coordinates are the center of field BP11 as outlined on the Google map linked in the dataset description.
	MISSING: K_fertilizer, plot_area (4 m x 3 ridges), plant_density (the paper has a target of 26 plants/m2).
	NOT PROCESSED: weights per plant, because the harvested plant density is not known.
"

	uri <- "doi:10.21421/D2/VR7CIY"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=3,
		data_organization = "ICRISAT",
		publication = "doi:10.1186/s40064-015-0811-3",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "seed_treatment",
		response_vars = "yield;dmy_residue;dmy_total;seed_weight;plant_height;nodule_plant",
		related_to = "overlaps:doi_10.21421_D2_MMLD6W;overlaps:doi_10.21421_D2_ZNKSUT;overlaps:doi_10.21421_D2_8RNMPO;overlaps:doi_10.21421_D2_LQWL2I",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "Final Harvest for chickpea on plant growth-promoting broad-spectrum Streptomyces sp.xlsx"]
	f2 <- ff[basename(ff) == "Morphological observation at 60 DAS plant growth-promoting broad-spectrum Streptomyces sp. in chickpea.xlsx"]
	f3 <- ff[basename(ff) == "Nodulation at 30 DAS on plant growth-promoting broad-spectrum Streptomyces sp. in chickpea..xlsx"]
	f4 <- ff[basename(ff) == "Soil biological propertiee of plant growth-promoting broad-spectrum Streptomyces sp. in chickpea.xlsx"]
	f5 <- ff[basename(ff) == "Soil chemical analysis of flowering stage on plant growth-promoting broad-spectrum Streptomyces sp. in chickpea.xlsx"]
	f6 <- ff[basename(ff) == "Soil chemical analysis of Harvest stage on plant growth-promoting broad-spectrum Streptomyces sp. in chickpea.xlsx"]

	r1 <- carobiner::read.excel(f1, fix_names=TRUE, na="NA")
	r2 <- carobiner::read.excel(f2, fix_names=TRUE, na="NA")
	r3 <- carobiner::read.excel(f3, fix_names=TRUE, na="NA")
	r4 <- carobiner::read.excel(f4, fix_names=TRUE, na="NA")
	r5 <- carobiner::read.excel(f5, fix_names=TRUE, na="NA")
	r6 <- carobiner::read.excel(f6, fix_names=TRUE, na="NA")

	trt <- trimws(r1$Treatment)
	# plot numbers from r2 because r1 has the wrong ones for replication 1
	plot <- r2$Plot.no[match(paste(trt, r1$Replication.number), paste(trimws(r2$Treatment), r2$Replication.number))]
	d <- data.frame(
		record_id = seq_len(nrow(r1)),
		country = "India",
		adm1 = "Telangana",
		adm2 = "Medak",
		location = "Patancheru",
		site = "ICRISAT field BP-11",
		longitude = 78.2678,
		latitude = 17.5099,
		geo_from_source = TRUE,
		geo_uncertainty = 250,
		geo_source = NA,
		trial_id = "Patancheru_2012",
		plot_id = as.character(plot),
		rep = as.integer(r1$Replication.number),
		crop = "chickpea",
		variety = "ICCV 2",
		variety_type = "kabuli",
		treatment = trt,
		seed_treatment = ifelse(trt == "Control", "none", trt),
		inoculant = ifelse(trt == "Control", "none", trt),
		inoculated = trt != "Control",
		season = "rabi",
		planting_date = "2012-10-11",
		harvest_date = "2013-01-18",
		row_spacing = 30,
		N_fertilizer = 18,
		P_fertilizer = 20,
		fertilizer_type = "DAP",
		irrigated = TRUE,
		irrigation_number = 2L,
		irrigation_dates = "2012-11-01;2012-11-29",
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
		record_id = d$record_id[match(r3$Plot.no, d$plot_id)],
		DAP = 30L,
		nodule_plant = r3$No.of.nodules.per.plant
	)
	d60 <- data.frame(
		record_id = d$record_id[match(r2$Plot.no, d$plot_id)],
		DAP = 60L,
		plant_height = r2$Plant.height,
		branch_number = r2$No.of.branches,
		pod_number_plant = r2$Pod.number,
		leaf_area = r2$Leaf.area
	)
	dharv <- data.frame(
		record_id = d$record_id,
		growth_stage = "harvest",
		pod_number_plant = r1$Pod.number
	)

	dflow <- data.frame(
		record_id = d$record_id[match(r5$Plot.no, d$plot_id)],
		growth_stage = "flowering",
		depth_top = 0,
		depth_bottom = 15,
		soil_SOC = r5$Organic.carbon,
		soil_N_total = r5$Nitrogen,
		soil_P = r5$Phosphorus
	)
	dchem <- data.frame(
		record_id = d$record_id[match(r6$Plot.no, d$plot_id)],
		treatment = trimws(r6$Treatment),
		soilrep = r6$Replication.number,
		growth_stage = "harvest",
		depth_top = 0,
		depth_bottom = 15,
		soil_SOC = r6$Organic.carbon,
		soil_N_total = r6$Nitrogen,
		soil_P = r6$Phosphorus
	)
	dbio <- data.frame(
		treatment = trimws(r4$Treatment),
		soilrep = r4$Replication.number,
		soil_MBC = r4$Microbial.boimass.C,
		dehydrogenase = r4$Dehydrogenase
	)
	dsoil <- merge(dchem, dbio, by=c("treatment", "soilrep"), all=TRUE)
	dsoil$treatment <- dsoil$soilrep <- NULL

	dlong <- carobiner::bindr(d30, d60, dharv, dflow, dsoil)
	stopifnot(!anyNA(dlong$record_id))
	soilmeta <- data.frame(variable="soil_P", method="Olsen")

	# the whole trial is also in 8RNMPO (same yields); the control plots are in other datasets as well (found by the stover yields)
	d$duplicate_in <- ifelse(d$treatment == "Control", "doi_10.21421_D2_8RNMPO;doi_10.21421_D2_MMLD6W;doi_10.21421_D2_ZNKSUT;doi_10.21421_D2_LQWL2I", "doi_10.21421_D2_8RNMPO")

	carobiner::write_files(path, meta, d, long=dlong, var_meta=soilmeta, issues=issues, notes=notes)
}

# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# seed_number_plant: seeds per plant at harvest
# pod_number_plant: pods per plant
# leaf_area: leaf area per plant (cm2/plant)
# dehydrogenase: soil dehydrogenase activity (ug TPF/g soil/24 h)

carob_script <- function(path) {

"
Effect of Plant growth-promoting Streptomyces sp. on growth promotion and grain yield in Chickpea (Cicer arietinum L)

This dataset contains, field trials were conducted for two cropping seasons in 2012–13 and 2013–14 at ICRISAT, Patancheru. The experiment was laid out with three replicates and sub-plot sizes of 4 x 3 m rows in ridges in a randomized complete block design (RCBD) under irrigated condition. The Streptomyces strains (CAI-13, CAI-85, CAI-93, CAI-140, CAI-155 and KAI-180) were grown individually on starch casein at 28°C for 4 to 5 days. Seeds of Chickpea variety ICCV 2 (duration 90 days) were treated individually with a Streptomyces strain (108 CFU per ml) for 45 min and hand sown on Oct 2012 in the first year and Nov 2013 in the second year Streptomyces strain was applied once in 15 days, from the sowing day, on the soil close to the plant until the flowering stage. The Chickpea crop was harvested manually. Samplings were done at 30 DAS, 60 DAS and at crop maturity. On the sampling day, plant underground and aerial parts were harvested separately with care to eliminate border effects in each plot. During both the seasons of 2012–13, 2013–14, Chickpea growth performance was measured in terms of nodule number, nodule weight, root weight and shoot weight at 30 DAS; plant height, pod number, pod weight, leaf area, leaf weight and stem weight at 60 DAS; and stover yield, grain yield, total dry matter (TDM), 1000 seed weight, pod weight, seed number and seed weight at crop maturity. Also, at crop maturity, rhizosphere soil samples were collected from top 0 to 15 cm soil and analysed for total nitrogen, available phosphorous, organic carbon, microbial biomass carbon and dehydrogenase activity.
"

issues <- "
	Soil samples have no plot numbers; the 2012-13 samples are assumed to be from replications 2 and 3 (see notes).
	Control plots 2012-13: the grain yields are 1687, 1680 and 1672 kg/ha (replicates 1, 2, 3), but 1707, 1700 and 1662 in doi:10.21421/D2/VR7CIY. Stover yields are the same.
	Control plots 2013-14: the grain yields are 1685, 1663 and 1646 kg/ha (replicates 1, 2, 3), but 1565, 1553 and 1546 in doi:10.21421/D2/LFIFZF. Stover yields are the same. These are the same plots. In 2012-13, by replicate, the numbers of nodules (9, 15, 13) and pods (38, 46, 44) are the same, and other values differ in one digit (e.g. leaf area 725, 705 and 655 in replicate 1). In 2013-14, by replicate, the numbers of nodules (48, 50, 50) and soil P are the same or nearly the same, and other values differ in one digit (e.g. soil N 758, 748 and 738 in replicate 1). Thus one of the yields is a data error in the source, not another measurement. The means are the same as in the papers, and it is not known which yields are right.
"

notes <- "
	Field trials of 6 Streptomyces strains and an untreated control on chickpea at ICRISAT Patancheru, 2012-13 and 2013-14.
	Sowing and harvest month, row spacing, fertilizer, irrigation and soil texture are from the paper.
	duplicate_of: the 6 control plots are also in doi:10.21421/D2/VR7CIY (2012-13) and doi:10.21421/D2/LFIFZF (2013-14), and in the other datasets listed in related_to.
	Soil replications 1 and 2 of 2012-13 are field replications 2 and 3: the controls equal those in VR7CIY, which has plot numbers.
	The fields are not reported; they are the fields of the same control plots in VR7CIY (2012-13) and GJF2XR (2013-14).
	Dry matter = stover + grain, therefore yield_moisture = 0.
	MISSING: K_fertilizer, plot_area (4 m x 3 ridges), plant_density (the paper has a target of 26 plants/m2).
	NOT PROCESSED: weights per plant, because the harvested plant density is not known.
"

	uri <- "doi:10.21421/D2/MMLD6W"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "ICRISAT",
		publication = "doi:10.1007/s13205-015-0283-8",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "seed_treatment",
		response_vars = "yield;dmy_residue;dmy_total;seed_weight;plant_height;nodule_plant",
		related_to = "overlaps:doi_10.21421_D2_VR7CIY;overlaps:doi_10.21421_D2_LFIFZF;overlaps:doi_10.21421_D2_GJF2XR;overlaps:doi_10.21421_D2_ZNKSUT;overlaps:doi_10.21421_D2_8RNMPO;overlaps:doi_10.21421_D2_LQWL2I;overlaps:doi_10.21421_D2_AZWTBP",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "Effect of Plant growth-promoting Streptomyces sp 30 DAS, 60 DAS.xlsx"]
	f2 <- ff[basename(ff) == "Effect of the six Streptomyces sp microbial total N, P OC.xlsx"]
	f3 <- ff[basename(ff) == "Effect of the six Streptomyces sp. on agronomic.xlsx"]

	r1 <- carobiner::read.excel(f1, fix_names=TRUE, na="NA")
	r2 <- carobiner::read.excel(f2, fix_names=TRUE, na="NA")
	r3 <- carobiner::read.excel(f3, fix_names=TRUE, na="NA")

	trt <- trimws(r3$Treatment)
	first <- r3$Year == "2012/13"
	d <- data.frame(
		record_id = seq_len(nrow(r3)),
		country = "India",
		adm1 = "Telangana",
		adm2 = "Medak",
		location = "Patancheru",
		site = ifelse(first, "ICRISAT field BP-11", "ICRISAT field BP-13B"),
		longitude = ifelse(first, 78.2678, 78.2685),
		latitude = ifelse(first, 17.5099, 17.5069),
		geo_from_source = FALSE,
		geo_uncertainty = 250,
		geo_source = ifelse(first, "doi:10.21421/D2/VR7CIY", "doi:10.21421/D2/GJF2XR"),
		trial_id = ifelse(first, "Patancheru_2012", "Patancheru_2013"),
		plot_id = paste(r3$Year, trt, r3$Replication.number, sep="-"),
		rep = as.integer(r3$Replication.number),
		crop = "chickpea",
		variety = "ICCV 2",
		variety_type = "kabuli",
		treatment = trt,
		seed_treatment = ifelse(trt == "Control", "none", trt),
		inoculant = ifelse(trt == "Control", "none", trt),
		inoculated = trt != "Control",
		season = "rabi",
		planting_date = ifelse(first, "2012-10", "2013-11"),
		harvest_date = ifelse(first, "2013-01", "2014-02"),
		row_spacing = 30,
		N_fertilizer = 18,
		P_fertilizer = 20,
		fertilizer_type = "DAP",
		irrigated = TRUE,
		irrigation_number = 2L,
		weeding_method = "manual",
		soil_type = "Vertisol",
		soil_texture = "clay",
		soil_sand = 25,
		soil_silt = 21,
		soil_clay = 53,
		yield = r3$Grain.yield * 1000,
		dmy_residue = r3$Stover.yield * 1000,
		dmy_total = r3$Dry.matter * 1000,
		yield_part = "seed",
		yield_moisture = 0,
		seed_weight = r3$Thousand.seed.weight,
		seed_number_plant = r3$Seed.number,
		on_farm = FALSE,
		is_survey = FALSE
	)

	d1 <- data.frame(
		record_id = d$record_id[match(paste(r1$Year, trimws(r1$Treatment), r1$Replication.number, sep="-"), d$plot_id)],
		DAP = as.integer(r1$DAS),
		plant_height = r1$Plant.height,
		nodule_plant = r1$Nodule.number,
		pod_number_plant = r1$Pod.number,
		leaf_area = r1$Leaf.area
	)

	soilrep <- r2$Replication.number + ifelse(r2$Year == "2012/13", 1, 0)
	dsoil <- data.frame(
		record_id = d$record_id[match(paste(r2$Year, trimws(r2$Treatments), soilrep, sep="-"), d$plot_id)],
		growth_stage = "harvest",
		depth_top = 0,
		depth_bottom = 15,
		soil_SOC = r2$Organic.carbon,
		soil_N_total = r2$Nitrogen,
		soil_P = r2$Phosphorus,
		soil_MBC = r2$Microbial.biomass.C,
		dehydrogenase = r2$Dehydrogenase
	)

	dlong <- carobiner::bindr(d1, dsoil)
	stopifnot(!anyNA(dlong$record_id))
	soilmeta <- data.frame(variable="soil_P", method="Olsen")

	# the control plots have the same stover yields as in VR7CIY (2012-13) and LFIFZF (2013-14); the grain yields differ, see issues
	d$duplicate_of <- ifelse(d$treatment == "Control", ifelse(d$trial_id == "Patancheru_2012", "doi_10.21421_D2_VR7CIY", "doi_10.21421_D2_LFIFZF"), NA)
	# keep these records when compiling, because the experiment has no other control plots
	d$duplicate_keep <- ifelse(is.na(d$duplicate_of), NA, TRUE)

	carobiner::write_files(path, meta, d, long=dlong, var_meta=soilmeta, issues=issues, notes=notes)
}

# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# seed_number_plant: seeds per plant at harvest.
# branch_number: branches per plant at 60 DAS.
# pod_number_plant: pods per plant (at 60 DAS and harvest in long).
# leaf_area: leaf area at 60 DAS (cm2/plant).
# dehydrogenase: soil dehydrogenase activity at harvest (ug TPF/g soil/24 h).


carob_script <- function(path) {

"
Data on plant growth-promoting broad-spectrum Streptomyces sp. in chickpea and its effect on Grain yield 2012-13

This data set contain replicated observations on PGP capabilities of five strains (CAI-17, CAI-68, CAI-78, KAI-26 and KAI-27) under field conditions in chickpea in the 2012-13, post-rainy seasons on Vertisols. All experiments were carried out at the International Crops Research Institute for the Semi-Arid Tropics.  The experiment were laid out in a randomized complete block design (RCBD) with three replicates and subplot sizes of 4 m × 3 ridges (rows). In both the 2012-13 seasons, the nodule number, nodule weight, root weight and shoot weight were recorded at 30 days after sowing (DAS), and at 60 DAS, the plant height, pod number, pod weight, leaf area and stem weight were recorded. At both harvests, stover yield, grain yield, total dry matter, 1000-seed weight, pod weight, seed number and seed weight were recorded.   Soil samples were collected from the top 15 cm of the soil profile at the harvest stage and analysed for total nitrogen, available phosphorous and % organic carbon, microbial biomass carbon and dehydrogenase activity.  Data sets were analysed and published. Publication details can be found below in publication section.

  Experiment location on Google Map
"

issues <- "
	Raw Plot no differs across files and duplicates across reps 1-2 in harvest; sheets linked by treatment and rep.
"

notes <- "
	Station RCBD on Vertisol at ICRISAT field BP 11, Patancheru, rabi 2012-13 (sister trial to 2013-14 doi:10.21421/D2/LFIFZF).
	Grain, stover, and total DM converted from t/ha to kg/ha on a dry basis (Grain + Stover = Dry matter; yield_moisture = 0).
	30 DAS, 60 DAS, harvest pod counts, and rhizosphere soil (0-15 cm, flowering and harvest, 2 reps) stored in long.
	One harvest row (CAI-17, rep 2) has NA grain/stover/DM (kept as recorded).
	ICRISAT Patancheru coordinates (17.511, 78.275; geo_from_source = FALSE, geo_uncertainty = 2000 m) assigned.
	Missing: Fertilizer rates, harvest_date, irrigated, plant density, and available-P method are not reported.
	Not processed: Treatment no (numeric code); Plot no / Code no on non-harvest sheets (inconsistent IDs).
	Not processed: Per-plant weights (pod, seed, nodule, root, shoot, leaf, stem): plant density is unreported, so cannot convert to kg/ha.
"

	uri <- "doi:10.21421/D2/VR7CIY"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=3,
		data_organization = "ICRISAT",
		publication = "doi:10.1186/s40064-015-0811-3",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "inoculant;inoculated",
		response_vars = "yield;dmy_residue;dmy_total;nodule_plant;plant_height",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "Final Harvest for chickpea on plant growth-promoting broad-spectrum Streptomyces sp.xlsx"]
	f2 <- ff[basename(ff) == "Morphological observation at 60 DAS plant growth-promoting broad-spectrum Streptomyces sp. in chickpea.xlsx"]
	f3 <- ff[basename(ff) == "Nodulation at 30 DAS on plant growth-promoting broad-spectrum Streptomyces sp. in chickpea..xlsx"]
	f4 <- ff[basename(ff) == "Soil biological propertiee of plant growth-promoting broad-spectrum Streptomyces sp. in chickpea.xlsx"]
	f5 <- ff[basename(ff) == "Soil chemical analysis of flowering stage on plant growth-promoting broad-spectrum Streptomyces sp. in chickpea.xlsx"]
	f6 <- ff[basename(ff) == "Soil chemical analysis of Harvest stage on plant growth-promoting broad-spectrum Streptomyces sp. in chickpea.xlsx"]

	r1 <- carobiner::read.excel(f1, na="NA")
	r2 <- carobiner::read.excel(f2, na="NA")
	r3 <- carobiner::read.excel(f3, na="NA")
	r4 <- carobiner::read.excel(f4, na="NA")
	r5 <- carobiner::read.excel(f5, na="NA")
	r6 <- carobiner::read.excel(f6, na="NA")

	trt <- trimws(as.character(r1$Treatment))
	d <- data.frame(
		record_id = seq_len(nrow(r1)),
		treatment = trt,
		rep = as.integer(r1[["Replication number"]]),
		plot_id = as.character(r1[["Plot no"]]),
		yield = as.numeric(r1[["Grain yield"]]) * 1000,
		dmy_residue = as.numeric(r1[["Stover yield"]]) * 1000,
		dmy_total = as.numeric(r1[["Dry matter"]]) * 1000,
		seed_weight = as.numeric(r1[["Thousand seed weight"]]),
		seed_number_plant = as.numeric(r1[["Seed number"]]),
		inoculated = trt != "Control",
		inoculant = ifelse(trt == "Control", "none", trt),
		crop = "chickpea",
		yield_part = "seed",
		country = "India",
		adm1 = "Telangana",
		adm2 = "Sangareddy",
		location = "Patancheru",
		site = "Research field BP 11",
		season = "rabi",
		planting_date = "2012",
		soil_type = "Vertisol",
		trial_id = "Patancheru_2012",
		on_farm = FALSE,
		is_survey = FALSE,
		yield_moisture = 0,
		yield_isfresh = FALSE,
		longitude = 78.275,
		latitude = 17.511,
		geo_uncertainty = 2000,
		geo_from_source = FALSE,
		geo_source = "gazetteer"
	)

	dkey <- paste(d$treatment, d$rep, sep="|")
	rid <- function(tvec, rvec) d$record_id[match(paste(trimws(as.character(tvec)), as.integer(rvec), sep="|"), dkey)]

	l30 <- data.frame(
		record_id = rid(r3$Treatments, r3[["Replication number"]]),
		DAP = 30L,
		nodule_plant = as.numeric(r3[["No of nodules per plant"]])
	)
	l60 <- data.frame(
		record_id = rid(r2$Treatment, r2[["Replication number"]]),
		DAP = 60L,
		plant_height = as.numeric(r2[["Plant height"]]),
		branch_number = as.numeric(r2[["No of branches"]]),
		pod_number_plant = as.numeric(r2[["Pod number"]]),
		leaf_area = as.numeric(r2[["Leaf area"]])
	)
	l_har <- data.frame(
		record_id = d$record_id,
		growth_stage = "harvest",
		pod_number_plant = as.numeric(r1[["Pod number"]])
	)
	l_har <- l_har[!is.na(l_har$pod_number_plant), ]
	l_sf <- data.frame(
		record_id = rid(r5$Treatment, r5[["Replication number"]]),
		growth_stage = "flowering",
		depth_top = 0,
		depth_bottom = 15,
		soil_SOC = as.numeric(r5[["Organic carbon"]]),
		soil_N_total = as.numeric(r5$Nitrogen),
		soil_P = as.numeric(r5$Phosphorus)
	)
	l_sh <- data.frame(
		record_id = rid(r6$Treatment, r6[["Replication number"]]),
		growth_stage = "harvest",
		depth_top = 0,
		depth_bottom = 15,
		soil_SOC = as.numeric(r6[["Organic carbon"]]),
		soil_N_total = as.numeric(r6$Nitrogen),
		soil_P = as.numeric(r6$Phosphorus)
	)
	l_bio <- data.frame(
		record_id = rid(r4$Treatment, r4[["Replication number"]]),
		growth_stage = "harvest",
		depth_top = 0,
		depth_bottom = 15,
		soil_MBC = as.numeric(r4[["Microbial boimass C"]]),
		dehydrogenase = as.numeric(r4$Dehydrogenase)
	)
	l_sh_all <- merge(l_sh, l_bio, by=c("record_id", "growth_stage", "depth_top", "depth_bottom"), all=TRUE)

	dlong <- carobiner::bindr(l30, l60, l_har, l_sf, l_sh_all)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}

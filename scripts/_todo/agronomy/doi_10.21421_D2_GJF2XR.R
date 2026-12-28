# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# leaf_area: leaf area per plant (cm2/plant)
# pod_number_plant: pods per plant
# seed_number_plant: seeds per plant at harvest

carob_script <- function(path) {

"
Data on exploring plant growth-promotion actinomycetes from vermicompost and rhizosphere soil for yield enhancement in Chickpea

A total of 89 actinomycetes were screened for their antago-nistic activity against S. rolfsii, M. phaseolina (three strains viz.MP-6, MP-24 and MP-115) and FOC by dual culture assay asper the protocols on glucose casamino acid yeast extract agar plates. The culture filtrates of the promising isolates, based on the dual culture assay, were extracted by partitioning against ethyl acetate and the resultant organic and aqueous fractions were evaporated on a rotary evaporator and collected in a minimal volume of methanol. Both the fractions were evaluated for their antagonistic potential against the three fungal pathogens of Chickpea (M. phaseolina, FOC and S. rolfsii). For this, a fungal disc of 6 mm diameter was bored and kept at center of the potato dextrose agar plate amended with either organic or aqueous fractions.  The selected actinomycetes were evaluated for PGP potential on chickpea under on station field conditions in 2013–14 post-rainy season at Chickpea variety ICCV 2 was used for this trial. The actinomycete cultures were grown in SCB at 28 ± 2◦C for 5 days. Chickpea seeds were treated with the actinomycete cultures (108CFU per mL) for 50 min and sown. At 60 DAS, the nodule number, stem weight, pod number, pod weight, leaf weight and leaf area were noted and compared with un-inoculated control. The crop was harvested manually, stover yield, grain yield and total dry matter were noted.
"

issues <- "
	The Dataverse dates (November 2012 to April 2013) do not match the paper (November 2013 to February 2014, used).
	Row and plant spacing (60 x 10 cm) differ from the 30 cm rows in papers on the same control plots.
	Control plots 2013-14: the grain yields are 1685, 1663 and 1646 kg/ha (replicates 1, 2, 3), but 1565, 1553 and 1546 in doi:10.21421/D2/LFIFZF. Stover yields are the same. These are the same plots: by replicate, the numbers of nodules (48, 50, 50) and soil P are the same or nearly the same, and other values differ in one digit (e.g. soil N 758, 748 and 738 in replicate 1). Thus one of the yields is a data error in the source, not another measurement. The means are the same as in the papers, and it is not known which yields are right.
"

notes <- "
	Field trial of 4 actinomycetes and an untreated control on chickpea at ICRISAT Patancheru, 2013-14 post-rainy season.
	Design, sowing and harvest dates, spacing, irrigation, weeding and soil texture are from the paper.
	Fertilizer (DAP) is from doi:10.1007/s13205-015-0283-8, a paper that uses the same control plots.
	duplicate_of: the 3 control plots are also in doi:10.21421/D2/LFIFZF, and in the other datasets listed in related_to.
	Dry matter = stover + grain, therefore yield_moisture = 0.
	The metadata gives g/plant for seed weight, but it is 1000-seed weight (as for the same plots in MMLD6W).
	Nodules, pods, leaf area and plant height are at 60 days after sowing (from the paper).
	Coordinates are the center of field BP13B as outlined on the Google map linked in the dataset description.
	MISSING: K_fertilizer, plot_area (4 m x 3 ridges).
	NOT PROCESSED: laboratory workbooks (antagonism and enzymes).
	NOT PROCESSED: leaf and shoot weight per plant, because the harvested plant density is not known.
"

	uri <- "doi:10.21421/D2/GJF2XR"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "ICRISAT",
		publication = "doi:10.1016/j.bjm.2015.11.030",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "seed_treatment",
		response_vars = "yield;dmy_residue;dmy_total;seed_weight;plant_height;nodule_plant",
		related_to = "overlaps:doi_10.21421_D2_LFIFZF;overlaps:doi_10.21421_D2_MMLD6W;overlaps:doi_10.21421_D2_ZNKSUT;overlaps:doi_10.21421_D2_8RNMPO;overlaps:doi_10.21421_D2_AZWTBP",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "Effect of the four actinomycetes on agronomic performance.xlsx"]
	f2 <- ff[basename(ff) == "Effect of the four actinomycetes on rhizosphere.xlsx"]

	r1 <- carobiner::read.excel(f1, fix_names=TRUE, na="NA")
	r2 <- carobiner::read.excel(f2, fix_names=TRUE, na="NA")

	trt <- trimws(r1$Treatments)
	d <- data.frame(
		record_id = seq_len(nrow(r1)),
		country = "India",
		adm1 = "Telangana",
		adm2 = "Medak",
		location = "Patancheru",
		site = "ICRISAT field BP-13B",
		longitude = 78.2685,
		latitude = 17.5069,
		geo_from_source = TRUE,
		geo_uncertainty = 100,
		geo_source = NA,
		trial_id = "Patancheru_2013",
		plot_id = paste(trt, r1$Replication.number, sep="-"),
		rep = as.integer(r1$Replication.number),
		crop = "chickpea",
		variety = "ICCV 2",
		variety_type = "kabuli",
		treatment = trt,
		seed_treatment = ifelse(trt == "Control", "none", trt),
		inoculant = ifelse(trt == "Control", "none", trt),
		inoculated = trt != "Control",
		season = "rabi",
		planting_date = "2013-11-02",
		harvest_date = "2014-02-04",
		row_spacing = 60,
		plant_spacing = 10,
		N_fertilizer = 18,
		P_fertilizer = 20,
		fertilizer_type = "DAP",
		irrigated = TRUE,
		irrigation_number = 2L,
		irrigation_dates = "2013-11-25;2013-12-23",
		weeding_method = "manual",
		weeding_times = 2L,
		weeding_dates = "2013-11-24;2013-12-21",
		soil_type = "Vertisol",
		soil_texture = "clay",
		soil_sand = 25,
		soil_silt = 21,
		soil_clay = 52,
		yield = r1$Grain.yield * 1000,
		dmy_residue = r1$Stover.yield * 1000,
		dmy_total = r1$Dry.matter * 1000,
		yield_part = "seed",
		yield_moisture = 0,
		seed_weight = r1$Seed.weight,
		seed_number_plant = r1$Number.of.seeds,
		on_farm = FALSE,
		is_survey = FALSE
	)

	d60 <- data.frame(
		record_id = d$record_id,
		DAP = 60L,
		plant_height = r1$Plant.height,
		nodule_plant = r1$Nod.number.per.plant,
		pod_number_plant = r1$Pod.number.per.plant,
		leaf_area = r1$Leaf.area
	)

	dsoil <- data.frame(
		record_id = d$record_id[match(paste(trimws(r2$Treatments), r2$Replication.number, sep="-"), d$plot_id)],
		DAP = as.integer(sub(" days", "", r2$Days.after.sowing)),
		depth_top = 0,
		depth_bottom = 15,
		soil_SOC = r2$Organic.Carbon,
		soil_N_total = r2$Nitrogen,
		soil_P = r2$Phosphorus
	)
	stopifnot(!anyNA(dsoil$record_id))

	dlong <- carobiner::bindr(d60, dsoil)
	soilmeta <- data.frame(variable="soil_P", method="Olsen")

	# the control plots have the same stover yields as in LFIFZF; the grain yields differ, see issues
	d$duplicate_of <- ifelse(d$treatment == "Control", "doi_10.21421_D2_LFIFZF", NA)
	# keep these records when compiling, because the experiment has no other control plots
	d$duplicate_keep <- ifelse(is.na(d$duplicate_of), NA, TRUE)

	carobiner::write_files(path, meta, d, long=dlong, var_meta=soilmeta, issues=issues, notes=notes)
}

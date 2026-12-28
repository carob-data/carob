# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Iron and Zinc concentrations data in Peanut (Arachis hypogaea L.) seeds and their relationship with other nutritional and yield parameters in post rainy 2009-10

The data is on biofortification (delivery of micronutrients via micronutrient-dense crops) and this can be achieved through plant breeding and offers a cost-effective and sustainable approach to fighting micronutrient malnutrition. The present study was conducted to facilitate the initiation of a breeding programme to improve the concentration of iron (Fe) and zinc (Zn) in Peanut (Arachis hypogaea L.) seeds. The experiment was conducted with 64 diverse Peanut genotypes in eight different environments at the International Crops Research Institute for the Semi-Arid Tropics, Patancheru, India to assess the genetic variation for Fe and Zn concentrations in peanut seeds and their heritability and correlations with other traits. Significant differences were observed among the genotypes and environments for Fe, Zn, protein and oil concentration in seeds and their heritability was high, thus indicating the possibility of improving them through breeding. As seen in other plants, a significant positive association between concentrations of Fe and Zn was observed. Trade-offs between pod yield and Fe and Zn concentrations were not observed and the same was also true for oil content. Besides being high yielding, genotypes ICGV 06099 and ICGV 06040 had stable performance for Fe and Zn concentrations across environments. These are the ideal choices for use as parents in a breeding programme and in developing mapping populations.
"

issues <- "
	The genotypes are numbered 1 to 64; their names are not in the data.
"

notes <- "
	Trial of 64 groundnut genotypes at ICRISAT Patancheru, post-rainy season 2009-10 (2 of the 8 environments in the paper).
	The trial called rainfed was irrigated too: alternate irrigations were skipped from 60 days after sowing until harvest (paper).
	Design, spacing, plot size, fertilizer, gypsum, seed treatment, herbicide and soil type are from the paper.
	The replication of the irrigated trial is the first digit of the plot number, as in the other trial.
	Fe and Zn are in mg/kg (the metadata says mg/g), and in the defatted meal of the seeds (paper).
	Coordinates are the center of field RP3A as outlined on the Google map linked in the dataset description.
	MISSING: N_fertilizer, K_fertilizer, yield_moisture, planting and harvest day.
"

	uri <- "doi:10.21421/D2/NCNXL8"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "ICRISAT",
		publication = "doi:10.1017/S0021859614000525",
		project = NA,
		design = "alpha lattice",
		data_type = "experiment",
		treatment_vars = "variety;drought",
		response_vars = "yield;grain_Fe;grain_Zn;grain_protein;oil_content;shelling_percentage;seed_weight",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "Post rainy 2009-10 Irrigated.xlsx"]
	f2 <- ff[basename(ff) == "Post rainy 2009-10 Rainfed.xlsx"]

	r1 <- carobiner::read.excel(f1, fix_names=TRUE, na="NA")
	r2 <- carobiner::read.excel(f2, fix_names=TRUE, na="NA")

	r1$Replication.number <- r1$Plot.No %/% 100
	r1$trial <- "irrigated"
	r2$trial <- "drought"
	r <- carobiner::bindr(r1, r2)

	d <- data.frame(
		record_id = seq_len(nrow(r)),
		country = "India",
		adm1 = "Telangana",
		adm2 = "Medak",
		location = "Patancheru",
		site = "ICRISAT field RP3A",
		longitude = 78.2779,
		latitude = 17.5087,
		geo_from_source = TRUE,
		geo_uncertainty = 150,
		geo_source = NA,
		trial_id = paste0("Patancheru_2009_", r$trial),
		plot_id = as.character(r$Plot.No),
		block_id = as.character(r$Block),
		rep = as.integer(r$Replication.number),
		crop = "groundnut",
		variety = as.character(r$Genotype),
		treatment = paste("genotype", r$Genotype, r$trial),
		season = "rabi",
		planting_date = "2009",
		harvest_date = "2010",
		row_spacing = 30,
		plant_spacing = 10,
		plot_length = 4,
		plot_width = 1.2,
		plot_area = 4.8,
		irrigated = TRUE,
		drought = r$trial == "drought",
		# 60 kg/ha P2O5
		P_fertilizer = 60 / 2.29,
		gypsum = 400,
		seed_treatment = "mancozeb;imidacloprid",
		fungicide_product = "mancozeb",
		insecticide_product = "imidacloprid",
		herbicide_product = "pendimethalin",
		herbicide_amount = 1,
		soil_type = "Alfisol",
		yield = r$Pod.Yield,
		yield_part = "pod",
		yield_isfresh = TRUE,
		yield_moisture = NA,
		shelling_percentage = r$Shelling.outturn,
		seed_weight = r$Hundred.grain.weight * 10,
		grain_Fe = r$Iron / 1000,
		grain_Zn = r$Zinc / 1000,
		grain_protein = r$Seed.Protein.Content,
		oil_content = r$Seed.Oil.Content * 10,
		on_farm = FALSE,
		is_survey = FALSE
	)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

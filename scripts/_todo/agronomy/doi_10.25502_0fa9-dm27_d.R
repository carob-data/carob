# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# grain_ash: ash content of the grain (%)
# grain_fibre: crude fibre content of the grain (%)
# grain_amylose: amylose content of the grain (%)
# grain_phytic_acid: phytic acid content of the grain (%)
# grain_tannin: tannin content of the grain (mg/g)
# grain_water_absorption: water absorption capacity of the flour (%)
# grain_oil_absorption: oil absorption capacity of the flour (%)
# grain_bulk_density: bulk density of the flour (g/ml)
# grain_swelling_power: swelling power of the flour (unit not clear)
# grain_solubility: solubility index of the flour (%)
# grain_aflatoxin: total aflatoxin in the grain (ppb); of the unsorted grain for groundnut
# grain_aflatoxin_sorted: aflatoxin in the good groundnut kernels, after sorting (ppb)
# grain_aflatoxin_rejects: aflatoxin in the groundnut kernels that were rejected in sorting (ppb)
# grain_fumonisin: total fumonisin in the grain (ppm)
# grain_aspergillus, soil_aspergillus: population of Aspergillus (unit not given, probably CFU/g)
# grain_a_flavus, soil_a_flavus: Aspergillus flavus L-morphotype (% of the isolates)
# grain_a_parasiticus, soil_a_parasiticus: Aspergillus parasiticus (% of the isolates)
# grain_s_morphotype, soil_s_morphotype: Aspergillus S-morphotype (% of the isolates)

carob_script <- function(path) {

"
Gliricidia impacts on soil fertility, crop yields and nutrition in Zambia

The main objective of the research is to advise Norad on the relevance of continued support to Gliricidia based agroforestry systems under CA – and to assess the potential return rate – in social, economic, environmental and agronomic terms of such systems, as well as potential risk of the farming system for smallholders.
1)To evaluate crop yields of maize-legume systems and study the impacts on soil nutrient balance (e.g. N, P, organic Carbon) under Gliricidia-based agroforestry systems at different levels of intensification and land degradation levels
2)To establish the impact of Gliricidia-based agroforestry systems (as a soil management practices) on the soil nutrients uptake and crop nutrient composition.
"

issues <- "
	The fertilizer rate (T2, 100% of the recommendation) is not given.
	It is not reported if the legumes (T4 to T7) were fertilized.
	The treatment of three maize samples (CMS1, CMS 37 and CMS 42) is not given.
	Starch is higher than the reported total carbohydrates in 53 of the 166 laboratory records, mostly groundnut.
	The source of the coordinates (district centroids) is not known.
"

notes <- "
	Missing: yield and irrigated are not reported. There are no data to compute crop yield or the nutrient balance of the abstract.
	There is one record per plot (village and treatment); the grain composition is the mean of two laboratory replicates.
	Treatments T4 and T6 are not described in the data; they are from the CGIAR poster 'Impacts of Agroforestry conservation
	practices on soil health, crop nutrients and safety in Zambia' (on CGSpace). The other treatments are the same in both.
	Gliricidia leaves were used as manure in T1, T4 and T5. planting_date is from the poster (the trials started in November 2019).
	The soil samples (0-20 and 20-40 cm) are in the long table; they were taken in the maize and groundnut plots.
	Sample CGS1 has no village for one of the two replicates; the other one has Malata.
	yield_moisture is the moisture content of the grain sample. Fat (%) was changed to oil_content in g/kg.
	Not processed: Perc_CHO and Energy_KJ; these were computed from the other values (some with and some without the crude fibre;
	and energy is in kcal/100 g, not KJ).
	Not processed: giliricidia-project-crop-nutrients-results-all-crops-17102020.csv, which has the same data as all-crops-and-treatment.csv.
"

	uri <- "doi:10.25502/0fa9-dm27/d"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "Gliricidia Impacts on Soil fertility, Crop yields and Nutrition in Zambia",
		design = "one plot per treatment in each village",
		data_type = "on-farm experiment",
		treatment_vars = "intercrops;OM_used;fertilizer_used",
		response_vars = "grain_protein;oil_content;grain_starch;grain_aflatoxin;grain_fumonisin",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "all-crops-and-treatment.csv"]
	f2 <- ff[basename(ff) == "gnuts-samples-characterization.csv"]
	f3 <- ff[basename(ff) == "maize-samples-characterization.csv"]
	f4 <- ff[basename(ff) == "soil-samples-characterization.csv"]

	r1 <- read.csv(f1, na.strings=c("", " ", "NA"))
	r2 <- read.csv(f2, na.strings=c("", " ", "NA"))
	r3 <- read.csv(f3, na.strings=c("", " ", "NA"))
	r4 <- read.csv(f4, na.strings=c("", " ", "NA"))
	# remove empty rows
	r1 <- r1[!is.na(r1$Lab_code), ]
	r2 <- r2[!is.na(r2$CODE), ]
	r3 <- r3[!is.na(r3$LAB_CODE), ]
	r4 <- r4[!is.na(r4$SOIL_CODE), ]

	r1$Village[r1$Lab_code == "CGS1"] <- "MALATA"

	d1 <- data.frame(
		sample_id = r1$Lab_code,
		adm2 = r1$District,
		location = r1$Village,
		crop = tolower(r1$Crop),
		treatment = r1$Trt,
		yield_moisture = r1$Perc_MC,
		# from % to g/kg
		oil_content = r1$Fat_perc * 10,
		grain_protein = r1$PROTEIN,
		grain_starch = r1$Starch,
		sugar_content = r1$Sugar,
		grain_ash = r1$Ash,
		grain_fibre = r1$Perc_Crude_Fibre,
		grain_amylose = r1$Amylose,
		grain_phytic_acid = r1$Perc_Phytic,
		grain_tannin = r1$Tannin_mg_g,
		grain_water_absorption = r1$Perc_WAC,
		grain_oil_absorption = r1$OAC_perc,
		grain_bulk_density = r1$BD_g_ml,
		grain_swelling_power = r1$SP_perc,
		grain_solubility = r1$SI_perc
	)
	# mean of the laboratory replicates
	d1 <- aggregate(. ~ sample_id + adm2 + location + crop + treatment, data=d1, FUN=mean, na.rm=TRUE, na.action=na.pass)
	d1$grain_fibre[is.nan(d1$grain_fibre)] <- NA

	d2 <- data.frame(
		sample_id = r2$CODE,
		adm2 = r2$DISTRICT,
		location = r2$VILLAGE,
		crop = tolower(r2$CROP),
		treatment = r2$TRT_CODE,
		grain_aspergillus = r2$ASPERGILLUS_POPULATION,
		grain_a_flavus = r2$ASPERGILLUS_FLAVUS,
		grain_a_parasiticus = r2$ASPERGILLUS_PARASTICUS,
		grain_s_morphotype = r2$S_MORPHOTYPE,
		grain_aflatoxin = r2$AFLATOXIN_LEVEL_PPB_UNSORTED,
		grain_aflatoxin_sorted = r2$AFLATOXIN_LEVEL_SORTED,
		grain_aflatoxin_rejects = r2$AFLATOXIN_LEVEL_REJECTS
	)

	d3 <- data.frame(
		sample_id = r3$LAB_CODE,
		adm2 = r3$DISTRICT,
		location = r3$VILLAGE,
		crop = tolower(r3$CROP),
		treatment = r3$TRT_CODE,
		grain_aspergillus = r3$ASPERGILLUS_POPULATION,
		grain_a_flavus = r3$ASPERGILLUS_FLAVUS,
		grain_a_parasiticus = r3$ASPERGILLUS_PARASTICUS,
		grain_s_morphotype = r3$S_MORPHOTYPE,
		grain_aflatoxin = r3$MYCOTOXIN_LEVEL_AFLATOXIN._PPB,
		grain_fumonisin = r3$MYCOTOXIN_LEVEL_FUMONISIN._PPM
	)

	d4 <- carobiner::bindr(d2, d3)
	d4$sample_id <- gsub(" ", "", d4$sample_id)
	d <- merge(d1, d4, by=c("sample_id", "adm2", "location", "crop", "treatment"), all=TRUE)

	trts <- data.frame(
		treatment = c("T1", "T2", "T3", "T4", "T5", "T6", "T7"),
		description = c("maize with gliricidia, no mineral fertilizer", "sole maize, recommended fertilizer", "sole maize, no fertilizer",
			"soybean with gliricidia", "groundnut with gliricidia", "sole soybean", "sole groundnut"),
		intercropped = c(TRUE, FALSE, FALSE, TRUE, TRUE, FALSE, FALSE),
		intercrops = c("gliricidia", "none", "none", "gliricidia", "gliricidia", "none", "none"),
		OM_used = c(TRUE, FALSE, FALSE, TRUE, TRUE, FALSE, FALSE),
		OM_type = c("Gliricidia sepium leaves", "none", "none", "Gliricidia sepium leaves", "Gliricidia sepium leaves", "none", "none"),
		fertilizer_used = c(FALSE, TRUE, FALSE, NA, NA, NA, NA),
		N_fertilizer = c(0, NA, 0, NA, NA, NA, NA),
		P_fertilizer = c(0, NA, 0, NA, NA, NA, NA),
		K_fertilizer = c(0, NA, 0, NA, NA, NA, NA)
	)
	d <- merge(d, trts, by="treatment", all.x=TRUE)

	# approximate centers of the districts
	geo <- data.frame(
		adm2 = c("CHASEFU", "CHIPANGALI", "LUMEZI"),
		longitude = c(32.90, 32.75, 32.80),
		latitude = c(-11.95, -13.40, -12.50)
	)
	d <- merge(d, geo, by="adm2")
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 30000

	d$country <- "Zambia"
	d$adm1 <- "Eastern"
	d$planting_date <- "2019-11"
	d$yield_part <- ifelse(d$crop == "maize", "grain", "seed")
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$record_id <- 1:nrow(d)

	depth <- gsub(" |CM", "", r4$DEPTH)
	dlong <- data.frame(
		record_id = d$record_id[match(paste(r4$DISTRICT, r4$VILLAGE, r4$TRT_CODE), paste(d$adm2, d$location, d$treatment))],
		depth_top = as.numeric(gsub("-.*", "", depth)),
		depth_bottom = as.numeric(gsub(".*-", "", depth)),
		soil_aspergillus = r4$ASPERGILLUS_POPULATION,
		soil_a_flavus = r4$ASPERGILLUS_FLAVUS,
		soil_a_parasiticus = r4$ASPERGILLUS_PARASTICUS,
		soil_s_morphotype = r4$S_MORPHOTYPE
	)
	dlong <- dlong[!is.na(dlong$soil_aspergillus), ]

	d$treatment <- ifelse(is.na(d$treatment), NA, paste0(d$treatment, ": ", d$description))
	d$description <- NULL
	d$adm2 <- carobiner::fix_name(d$adm2, "title")
	d$location <- carobiner::fix_name(d$location, "title")
	d$trial_id <- paste(d$adm2, d$location, sep="_")

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}

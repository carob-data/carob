# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# entry_number: entry number of the trial (two entries can have the same genotype)
# glossiness_score: leaf surface glossiness (1 = glossy to 5 = non-glossy)
# seedling_vigor: seedling vigor score (1-5)
# leaf_sheath_pigmentation: leaf sheath pigmentation score (1-3)
# shoot_fly_eggs: shoot fly eggs per ha
# shoot_fly_egg_incidence: plants with shoot fly eggs, %

carob_script <- function(path) {

"
Phenotypic data of shoot fly introgression lines in Sorghum for the year 2015 rainy season

Sorghum is a major cereal crop cultivated mainly for food, feed and fodder purpose. But the major constraint in its production is shoot fly, which effects the plant at very early stage resulting in lower yield. Hence, this study was focused to develop shoot fly resistant varieties using host plant resistance mechanism. In this study, three QTLs associated with shoot fly resistance were introgressed into elite cultivars Parbhani Moti (SPV1411) and ICSB29004 using marker assisted backcrossing (MABC) and IS 18551 and 296B/swarna are used as resistant and susceptible check respectively. This database includes the phenotypic data generated in the shoot fly screening field for the development of shoot fly resistance elite varieties using marker assisted back crossing at ICRISAT Center, Patancheru (17°30'39.8'N 78°16'11.7'E). The data on five component traits contributing to shoot fly resistance were recorded in shoot fly screening block using interlard fish meal techniquethe data was recorded for season viz., 2015 rainy, at ICRISAT-Patancheru, Hyderabad, India. The component traits recorded in the field trial were leaf surface glossiness (GS), trichome density on adaxial (upper; TDU) and abaxial (lower; TDL) leaf surfaces, seedling vigor (SV), oviposition at 28 DAE (EG28) and dead hearts percentage (DH%). Leaf glossiness was visually scored on a scale of 1–5 scores with 1 being glossy (light green, shiny, narrow, and erect leaves), and 5 -non-glossy (dark green, dull, broad, and drooping leaves). Seedling vigor was recorded on a 1–5 scale, where 1 stands for low vigor and 5 for high vigor. Oviposition non-preference is the number of eggs laid on each seedling from each plot at 14, 21, and 28 DAE. The overall shoot fly damage was calculated by taking the percentage of dead hearts (DH%) on 14, 21, and 28 DAE. To record the trichome density both trichomes on the adaxial leaf surface (TDU) and abaxial surface (TDL) were recorded at 14 DAE. Finally the few best progenies among them are being evaluated in on-farm trials (OFTs).        Experiment location on Google Map
"

issues <- "
	The abstract says seedling vigor is 1 = low to 5 = high, but the resistant check IS 18551 has the lowest scores.
	The scale of leaf sheath pigmentation (1-3) is not explained.
	Plot 6015 has 19 of 18 plants with shoot fly eggs (incidence 105.6%); kept as reported.
	The field is RP 12B in the metadata and BP10 in the description file.
	The period covered ends before it starts (2014-09-15), so no harvest date is given.
	Eggs and dead hearts at 14 and 21 days after emergence, and trichome density, are described but were not deposited.
"

notes <- "
	Shoot fly (Atherigona soccata) screening of sorghum introgression lines at ICRISAT Patancheru, 2015 rainy season.
	Plot of 2 rows of 2 m at 0.75 m, 3 m2 (description file); 2 replications, randomized complete block design.
	Publication: Gorthy et al. (2017), Front. Plant Sci. 8:1494.
	Eggs per plot are converted to eggs per ha; plants per plot to plants per ha.
	Dead hearts, eggs and plant counts were all recorded 28 days after emergence, the only moment in the data.
	Plot 6011 (ICSB 29004, replication 2) has no observations; this record is removed.
	The name of the file says post-rainy season, but its content and the dataset title say 2015 rainy season.
	Planting date is the start of the period covered in the metadata.
	Coordinates are those in the abstract.
	MISSING: yield, yield_part, yield_moisture, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, harvest_date.
	NOT PROCESSED: SF eggs per plant and Pl.with SF eggs, which follow from the eggs and plants per ha.
"

	uri <- "doi:10.21421/D2/MSAXO1"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 3,
		data_organization = "ICRISAT",
		publication = "doi:10.3389/fpls.2017.01494",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "pest_severity;shoot_fly_eggs;shoot_fly_egg_incidence;glossiness_score;seedling_vigor;leaf_sheath_pigmentation;plant_density",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "Phenotypic data of shoot fly introgression lines in sorghum for the year 2015 rainy season.xlsx"]
	r <- carobiner::read.excel(f, sheet = "2015 rainy", na = "NA")
	# plot of 2 rows of 2 m at 0.75 m (description file)
	plot_area <- 3

	variety <- trimws(r$Genotype)
	vtype <- rep("introgression line", nrow(r))
	vtype[variety == "IS18551"] <- "resistant check"
	vtype[variety %in% c("296B", "Swarna")] <- "susceptible check"
	vtype[variety %in% c("ICSB 29004", "ICSB 29007", "SPV 1411")] <- "recurrent parent"

	d <- data.frame(
		country = "India",
		adm1 = "Telangana",
		location = "ICRISAT Patancheru",
		crop = "sorghum",
		variety = variety,
		variety_type = vtype,
		treatment = variety,
		rep = as.integer(r[["Replication number"]]),
		plot_id = as.character(r[["Plot no"]]),
		entry_number = as.integer(r[["Entry no"]]),
		plant_density = as.numeric(r[["No of plant per plot"]]) * 10000 / plot_area,
		glossiness_score = as.numeric(r[["Glossy score"]]),
		seedling_vigor = as.numeric(r[["Vigor  score"]]),
		leaf_sheath_pigmentation = as.numeric(r[["Leaf sheath pigmentation"]]),
		shoot_fly_eggs = as.numeric(r[["SF Total eggs"]]) * 10000 / plot_area,
		shoot_fly_egg_incidence = as.numeric(r[["Percent of plants with SF eggs"]]),
		# percentage of dead hearts 28 days after emergence
		pest_severity = as.character(round(as.numeric(r[["SFDH percent at 28DAE"]]), 2)),
		severity_scale = "0-100",
		pest_species = "Atherigona soccata",
		stress = "pests",
		season = "kharif",
		planting_date = "2015-06-15",
		row_spacing = 75,
		plot_length = 2,
		plot_width = 1.5,
		plot_area = plot_area,
		trial_id = "Patancheru_2015_kharif",
		on_farm = FALSE,
		is_survey = FALSE,
		# the abstract: 17°30'39.8"N, 78°16'11.7"E
		longitude = carobiner::dms_to_dd(78, 16, 11.7, default_hem = "E"),
		latitude = carobiner::dms_to_dd(17, 30, 39.8, default_hem = "N"),
		geo_from_source = TRUE,
		geo_uncertainty = 500
	)

	# plot 6011 has no observations
	d <- d[!is.na(d$plant_density), ]

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

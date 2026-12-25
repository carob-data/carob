# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# pest_control: product used against fall armyworm ("none" for the controls and the varieties)
# ear_length: mean length of the ears (cm)
# kernel_rows: mean number of kernel rows per ear
# kernels_per_row: mean number of kernels per row

carob_script <- function(path) {

"
Impact of different technologies against Spodoptera frugiperda (Lepidoptera: Noctuidae) on the maize yield in the Tropical humid forest of Cameroon

Assess the link between damage, abundance and yield
"

issues <- "
	The harvested area is not in the dataset; yield assumes 2.25 m2 (9 plants), as in doi:10.1093/jee/toae102.
	The units of the cob and grain weights are not given; they are assumed to be g per sample.
	The fertilizer rates are not in the dataset, nor if fertilizer was used with the six pest control products.
	The rates of the local products (detergent, leaves, soil, wood ash) are not in the dataset.
"

notes <- "
	Missing: yield_moisture, irrigated, harvest_date, N_fertilizer, P_fertilizer, K_fertilizer
	plot_id can be used to merge with doi:10.25502/h02h-bq18/d, which has the pest observations of the same plots.
	Planting dates, spacing, herbicide, insecticide rate and coordinates are from doi:10.1093/jee/toae102 (same fields).
	Planting took two days per district; planting_date is the first day.
	yield and cob_density are NA for samples of more than 12 cobs, as these must be from a larger area.
	Grain weight is missing for ID 158, 183 and 217.
	Not processed: Cobwt, the weight of the cobs in the sample.
"

	uri <- "doi:10.25502/zsnk-kk83/d"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "Coordinating elucidation of science and effectiveness of Local Innovations for Managing Fall armyworm in Africa",
		design = "4 blocks; 6 pest control products, 2 controls, and 2 varieties with and without fertilizer, at 4 sites in 2 seasons",
		data_type = "on-farm experiment",
		related_to = "pest:doi_10.25502_h02h-bq18_d",
		treatment_vars = "treatment;variety;pest_control;fertilizer_used",
		response_vars = "yield;cob_density;ear_length",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "yield-data.csv"]
	r <- read.csv(f)

	# names of the treatments, the same in doi:10.25502/h02h-bq18/d and doi:10.25502/zsnk-kk83/d
	trt <- c(
		"Control with fertilizer" = "control, fertilized",
		"Control without fertilizer" = "control, unfertilized",
		"Detergent-OMO" = "detergent (OMO)",
		"Insecticide-GREMEC" = "insecticide (GREMEC)",
		"Leaf of T. diversifolia" = "Tithonia diversifolia leaves",
		"Leaf of T. neriifolia" = "Thevetia neriifolia leaves",
		"Soil-treatment" = "soil",
		"Wood ash-treatment" = "wood ash",
		"ACRO6TZCOP4F2-fertilized" = "ACRO6TZCOMP4-C4F2, fertilized",
		"ACRO6TZCOMP4F2-unfertilized" = "ACRO6TZCOMP4-C4F2, unfertilized",
		"Local white fertilized" = "local white, fertilized",
		"Local white-unfertilized" = "local white, unfertilized"
	)
	treatment <- trt[trimws(r$Treatment)]
	year <- as.character(r$Cropping.season.1)
	# from doi:10.1093/jee/toae102
	planting <- c("Batchenga 2020" = "2020-09-08", "Mbalmayo 2020" = "2020-09-14",
		"Batchenga 2021" = "2021-03-18", "Mbalmayo 2021" = "2021-03-23")

	d <- data.frame(
		plot_id = paste(trimws(r$Field), year, treatment, r$Block, sep = "_"),
		site = trimws(r$Field),
		planting_date = planting[paste(trimws(r$District), year)],
		season = ifelse(r$Cropping.season == 1, "first", "second"),
		treatment = treatment,
		block_id = as.character(r$Block),
		rep = r$Block,
		ear_length = r$EL,
		kernel_rows = r$Row.Per.ear,
		kernels_per_row = r$Kernnels.Per.row
	)

	# assumed sample area of 2.25 m2 (9 plants), see issues
	d$yield <- r$GWT * 10 / 2.25
	d$cob_density <- r$NumCobs * 10000 / 2.25
	d$yield[r$NumCobs > 12] <- NA
	d$cob_density[r$NumCobs > 12] <- NA

	d$trial_id <- paste(d$site, substr(d$planting_date, 1, 4), sep = "_")
	d$crop <- "maize"
	d$yield_part <- "grain"

	d$variety <- "CMS 8704"
	d$variety[grepl("ACRO6", d$treatment)] <- "ACRO6TZCOMP4-C4F2"
	d$variety[grepl("local white", d$treatment)] <- "local white"
	d$fertilizer_used <- NA
	d$fertilizer_used[grepl(", fertilized", d$treatment)] <- TRUE
	d$fertilizer_used[grepl(", unfertilized", d$treatment)] <- FALSE

	gremec <- d$treatment == "insecticide (GREMEC)"
	d$pest_control <- ifelse(grepl("fertilized", d$treatment), "none", d$treatment)
	d$insecticide_used <- gremec
	d$insecticide_product <- ifelse(gremec, "emamectin benzoate", "none")
	d$insecticide_times <- ifelse(gremec, 2L, 0L)
	# 300 g/ha of a product with 5% emamectin benzoate, twice
	d$insecticide_amount <- ifelse(gremec, 2 * 0.3 * 0.05, 0)
	d$herbicide_used <- TRUE
	d$herbicide_product <- "glyphosate"
	d$row_spacing <- 50
	d$plant_spacing <- 50
	d$plant_density <- 40000

	geo <- data.frame(
		site = c("Avebe", "Memiam", "Okongolo", "Ndjie"),
		location = c("Mbalmayo", "Mbalmayo", "Batchenga", "Batchenga"),
		adm2 = c("Nyong-et-So'o", "Nyong-et-So'o", "Lekié", "Lekié"),
		latitude = c(3.36471, 3.47010, 4.25423, 4.34797),
		longitude = c(11.50853, 11.58514, 11.65100, 11.68201),
		elevation = c(673, 657, 510, 490)
	)
	i <- match(d$site, geo$site)
	d <- cbind(d, geo[i, -1])
	d$country <- "Cameroon"
	d$adm1 <- "Centre"
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 500
	d$geo_source <- "doi:10.1093/jee/toae102"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$stress <- "pests"

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

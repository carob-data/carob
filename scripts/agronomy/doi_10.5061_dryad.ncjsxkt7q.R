# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Seed treatment affected establishment and yield in two pennycress lines

This dataset contains data related to pennycress establishment, growth, and yield as affected by applied treatments and site effects. Data related to sites includes field location, management practices of tillage, rotational crop, and soil type, and precipitation before and after planting. Treatments tested include two genetic pennycress lines (black-seeded line called 'MN106NS' and a golden-seeded line called 'tt8-t/ARV1') and six seed treatments: 1) non-treated control, 2) a treatment where seeds were soaked for 12 hrs in 0.01% w/w solution of Gibberellic Acid A4+A7, 3) treament with fludioxonil fungicide at a rate of 50 μg ai per g of seed, 4) seeds were pelleted using a commercial binder and diatomaceous earth as the filler, 5) a combination of pelleting + fungicide, and 6) the pelleting treatment in 4) but added 0.01% w/w GA solution to the binding agent during pellet construction plus the fungicide. All combinations of pennycress line and seed treatment were assigned a unique value from 1-12 as described in the column header information for 'Treatment' within the dataset.
"


issues <- "
	N_fertilizer = 45 and P/K_fertilizer = 0 lack a documented source in the raw CSV; verify against doi:10.3389/fagro.2023.1205259 Methods.
	previous_crop 'stover' is mapped to maize assuming maize stover; verify against publication.
"

notes <- "
	First 5 rows of Pellet_field.csv are metadata header rows (description, data type, min, max, units) and are skipped.
	Retained establishment-only plots (missing yield) because plant_density is a primary response variable; high plant_density (up to 3,430,000 plants/ha = 343 plants/m2) is genuine for small-seeded pennycress.
	Per Pellet_field.csv metadata row, PC.Seed.Yield..kg.ha. is at 10% moisture (yield_moisture = 10, yield_isfresh = FALSE), and PC.Leaf.Disease is foliar lesion % coverage (mapped to disease_severity; removed non-standard diseases = 'leaf').
	Parsed GPS.Coordinates by splitting on comma/whitespace rather than fixed substr() widths; set on_farm = FALSE for university/USDA research stations; mapped Soil.Series.and.Texture to soil_texture.
	Not processed: Estimated.soil.moisture (1-5 visual surface wetness rating, previously mis-mapped to soil_WHC_sat), Precipitation 7 days before and 14 days after planting, irrigated.
"

	uri <- "doi:10.5061/dryad.ncjsxkt7q"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=7, minor=NA,
		data_organization = "OHSU;PSU;USDA-ARS;ILSU;WIU;UMINN;UWP",
		publication = "doi:10.3389/fagro.2023.1205259",
		project = NA,
		carob_effort = NA,
		carob_date = "2025-07-22",
		design = NA,
		data_type = "experiment",
		treatment_vars = "seed_treatment;variety",
		response_vars = "yield;plant_density",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "Pellet_field.csv"]
	# Rows 1-5 are metadata header rows (description, data type, expected min, expected max, units)
	r <- read.csv(f, na = ".")[-c(1:5), ]

	gps <- regmatches(r$GPS.Coordinates, gregexpr("-?[0-9]+\\.[0-9]+", r$GPS.Coordinates))
	lat <- as.numeric(sapply(gps, function(x) if (length(x) >= 1) x[1] else NA_character_))
	lon <- as.numeric(sapply(gps, function(x) if (length(x) >= 2) x[2] else NA_character_))

	d <- data.frame(
		location = r$Location,
		latitude = lat,
		longitude = lon,
		country = "United States",
		land_prep_method = carobiner::replace_values(trimws(r$Prepared.Tillage),
			c("Conventional Till", "disc", "fall disc", "fall disc and cultipack", "No-Till", "roto-till"),
			c("conventional", "disk tillage", "disk tillage", "disk tillage", "none", "rotovating")),
		planting_date = as.character(as.Date(as.numeric(r$Planting.Day..DOY.) - 1, origin = paste0(as.numeric(r$Year) - 1, "-01-01"))),
		rep = as.integer(r$Block..Rep.),
		trt_number = as.integer(r$Treatment),
		disease_severity = as.character(r$PC.Leaf.Disease),
		plant_density = as.numeric(r$PC.Autumn.establishment.in.plants.m2) * 10000,
		harvest_date = as.character(as.Date(as.numeric(r$PC.Harvest.Day..DOY.) - 1, origin = paste0(r$Year, "-01-01"))),
		soil_texture = tolower(trimws(r$Soil.Series.and.Texture)),
		crop = "pennycress",
		previous_crop = tolower(trimws(r$Previous.crop)),
		plot_id = r$PlotID,
		residue_prevcrop_used = !is.na(r$Residue.Coverage....),
		previous_crop_residue_perc = as.numeric(r$Residue.Coverage....),
		seed_weight = as.numeric(r$X1000.seed.weight),
		yield = as.numeric(r$PC.Seed.Yield..kg.ha.),
		yield_moisture = 10,
		yield_isfresh = FALSE,
		trial_id = paste(r$Location, r$Year, sep = "_"),
		on_farm = FALSE,
		is_survey = FALSE,
		yield_part = "seed",
		geo_from_source = TRUE
	)

	d$treatment <- d$seed_treatment <- rep(c("untreated", "gibberellic acid", "fludioxonil", "pellet", "pellet; fludioxonil", "pellet; fludioxonil; gibberellic acid"), 2)[d$trt_number]
	d$variety <- c(rep("MN106NS", 6), rep("tt8-t/ARV1", 6))[d$trt_number]
	d$trt_number <- NULL

	d$soil_texture <- carobiner::replace_values(d$soil_texture,
		c("kokomo silty clay loam", "waukeegan silt loam", "aazdahl-formdale-balaton clay loams",
		  "171b catlin silt loam", "68a sable silty clay loam", "kegonsa silt loam (85.5) plano silt loam (14.5)",
		  "fayette silt loam", "hoytville silty clay loam", "omulga silt loam"),
		c("silty clay loam", "silty loam", "clay loam",
		  "silty loam", "silty clay loam", "silty loam",
		  "silty loam", "silty clay loam", "silty loam")
	)

	d$previous_crop <- carobiner::replace_values(d$previous_crop,
		c("corn sillage", "sweetcorn", "spring wheat", "stover", "alfalfa residue", "fallow"),
		c("silage maize", "sweet corn", "wheat", "maize", "lucerne", "none")
	)

	d$N_fertilizer <- 45
	d$P_fertilizer <- d$K_fertilizer <- 0

	### Adding soil data from paper
	soil <- data.frame(
		location = c("OSU_Wat", "UMn_2", "USDA_Mn", "ISU", "WIU", "UW_1"),
		soil_SOM = c(34, 33, 37, 42, 34, 32) / 10, # g/kg -> %
		soil_CEC = c(16.6, 13.9, 17.4, 19.5, 22, 14.8),
		soil_pH = c(7, 5, 6.9, 5.9, 5.8, 7.2),
		soil_P = c(164, 36, 18, 85, 25, 35),
		soil_K = c(590, 99, 125, 155, 165, 163),
		soil_Ca = c(2250, 1100, 2400, 2300, 2500, 1800),
		soil_Mg = c(455, 260, 575, 340, 515, 645)
	)

	d <- merge(d, soil, by = "location", all.x = TRUE, sort = FALSE)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}


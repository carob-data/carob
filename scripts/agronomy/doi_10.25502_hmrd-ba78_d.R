# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# minisett_size: yam minisett planting propagule weight (g).
# sprout_percent: percentage of planted minisetts that sprouted (%).
# sprout_days50: days after planting until 50% of minisetts sprouted (days).
# vine_length: yam main vine length (m).
# plant_vigor: plant vigor rating on 1-5 scale.

carob_script <- function(path) {

"
The influence of minisett size and time of planting on the yield of seed yam (Dioscorea rotundata) in Abuja, Nigeria

The data is from an investigation of the influence of planting different minisett sizes at different periods on yield. The trial was carried out on the experimental field at IITA Abuja Station (9.164694 N, 7.345136 E) during the cropping seasons of 2015 and 2016. It was laid out in a Randomized Complete Block Design (RCBD) with three replications with nine treatment combinations: 30 g minisetts planted early (Early); 30 g minisetts planted 21 days after the early planting (Mid); 30 g minisetts planted 21 days after the mid planting (Late). Similarly, 60 g and 90 g minisetts were planted early, mid and late, respectively. The D. rotundata landrace 'Meccakusa' was used. Generated as part of the Yam Improvement for Income and Food Security in West Africa (YIIFSWA) project.
"

notes <- "
	Raw columns 10-11 are mislabeled/duplicated (Vigor is LAI; first Yield_t_ha is leaf count, second Yield_t_ha.1 is true yield), resolved via metadata_time_of_planting.csv and verified by back-calculation (corr 0.9999).
	Exact planting and harvest dates taken from Aighewi et al. (2020) Materials and Methods (doi:10.1017/S0014479720000095).
	Tuber, leaf, and vine counts are normalized to per-ha densities; MeanWt dropped as recoverable from yield / tuber_density.
	Pests (nematode, mealybug, scale insect, and Meloidogyne for CRZROOT_Gall root-knot/crazy-root galling) are stored in long format (record_id, pest_species, pest_severity); tuber rot is kept on d as disease/disease_severity.
	Missing: yield_moisture (not reported; fresh tuber weight).
"

	uri <- "doi:10.25502/hmrd-ba78/d"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = "doi:10.1017/S0014479720000095",
		project = "YIIFSWA",
		design = "RCBD",
		data_type = "on-station experiment",
		treatment_vars = "minisett_size;planting_date",
		response_vars = "yield",
		carob_contributor = "Oscar Bautista",
		carob_LLM = "Claude Sonnet 5",
		carob_date = "2026-07-23",
		carob_completion = 100,
		carob_effort = 0.2
	)

	f <- ff[basename(ff) == "time-of-planting-trials-yiifswa_abj_data.csv"]

	# raw file has trailing empty rows; nrows drops them at read time
	r <- read.csv(f, nrows = 54)

	# Year is coded 1/2 for the two cropping seasons (confirmed in the linked publication)
	year_lookup <- c("1" = 2015, "2" = 2016)
	r$year <- year_lookup[as.character(r$Year)]

	# planting time is inconsistently capitalized in the raw data (e.g. "late" vs "Late")
	r$TimePlant <- carobiner::fix_name(r$TimePlant, "title")

	# exact planting dates by year and planting period, from Aighewi et al. (2020) Materials and Methods
	planting_dates <- data.frame(
		year = c(2015, 2015, 2015, 2016, 2016, 2016),
		TimePlant = c("Early", "Mid", "Late", "Early", "Mid", "Late"),
		planting_date = c("2015-06-02", "2015-06-23", "2015-07-14",
			"2016-05-06", "2016-05-27", "2016-06-17")
	)
	# harvest was on a single date per year for all treatments (Aighewi et al. 2020)
	harvest_dates <- data.frame(
		year = c(2015, 2016),
		harvest_date = c("2015-12-17", "2016-12-20")
	)

	r <- merge(r, planting_dates, by = c("year", "TimePlant"), all.x = TRUE)
	r <- merge(r, harvest_dates, by = "year", all.x = TRUE)

	d <- data.frame(
		trial_id = as.character(r$year),
		plot_id = as.character(r$Plot),
		rep = as.integer(r$Rep),
		country = "Nigeria",
		adm1 = "Federal Capital Territory",
		adm2 = "Bwari",
		longitude = 7.3451,
		latitude = 9.1647,
		geo_from_source = TRUE,
		crop = "yam",
		variety = "Meccakusa",
		variety_type = "landrace",
		minisett_size = r$SettSize, # g
		treatment = paste0(r$SettSize, "g_", r$TimePlant),
		planting_date = r$planting_date,
		harvest_date = r$harvest_date,

		yield = r$Yield_t_ha.1 * 1000, # t/ha -> kg/ha; true yield col
		LAI = r$Vigor, # raw col mislabeled "Vigor"

		## non-standard variables with no matching terminag term
		sprout_percent = r$Perc_sprout,
		sprout_days50 = r$Day50_perc_Sprout,
		vine_length = r$STEM_LENGTH_m, # m
		plant_vigor = r$PL_Vigor, # scale 1-5

		# pest severity, scale 1-5 (1=least severe); pivoted to long below, ISSUES 5
		nematode_severity = r$CRACK,
		mealybug_severity = r$M_BUG,
		scaleinsect_severity = r$SCALE,
		crazyroot_severity = r$CRZROOT_Gall,
		rot_severity = r$ROT # scale 1-5; disease not pest, see ISSUES 5
	)

	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- FALSE

	# ridges 9 m long, 1 m apart (Aighewi et al. 2020)
	d$plot_area <- 9 * 1 # m2
	d$plant_density <- (r$PLST / d$plot_area) * 10000 # plants/ha

	# tuber count is a plot total -> divide by plot_area
	d$tuber_density <- (r$Number_of_tuber_trt / d$plot_area) * 10000 # tubers/ha
	# leaf/vine counts are per-plant means -> multiply by plant_density
	d$leaf_density <- r$Yield_t_ha * d$plant_density
	d$vine_density <- r$NO_VINE * d$plant_density

	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE

	# no fertilizer was applied (Aighewi et al. 2020)
	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- 0
	d$fertilizer_used <- FALSE
	d$fertilizer_type <- "none"

	d$disease <- "tuber rot"
	d$disease_severity <- as.character(d$rot_severity)
	d$rot_severity <- NULL

	d$record_id <- seq_len(nrow(d))
	pest_cols <- c("nematode_severity", "mealybug_severity", "scaleinsect_severity", "crazyroot_severity")
	long <- reshape(d[, c("record_id", pest_cols)], direction = "long",
		varying = pest_cols,
		timevar = "pest_species",
		times = c("nematode", "mealybug", "scale insect", "Meloidogyne"),
		v.names = "pest_severity",
		idvar = "record_id")
	rownames(long) <- NULL
	long$pest_severity <- as.character(long$pest_severity)
	long$severity_scale <- "1-5, 1=least severe" # constant, see metadata CSV
	long$id <- NULL
	d <- d[, !(names(d) %in% pest_cols)]

	carobiner::write_files(path, meta, d, long = long, notes=notes)
}

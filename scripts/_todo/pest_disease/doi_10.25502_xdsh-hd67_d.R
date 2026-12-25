# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_number: number of the sampled plant within the plot
# leaf_hairiness: hairiness score of the genotype (2 to 4; the scale is not described)

carob_script <- function(path) {

"
Distribution and impact of the predatory mite Typhlodromalus aripo on cassava green mite in diverse agroecological landscape in Central Africa.

Biological control of Mononychellus tanajoa.
"

issues <- "
	There is no yield.
	Genotype I090521 occurs twice per block, with hairiness 2 and 4; one of the two may be another genotype.
	The scales of the mite severity (2 to 4 in the data) and the hairiness are not described; 1-5 is assumed for severity.
	Meyomessala has only 200 plants at 6 months after planting, instead of 360.
"

notes <- "
	Missing: yield, yield_moisture, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, harvest_date
	There is one record per plot; the observations of 10 plants per plot are in the long table.
	planting_date was computed from the month of observation and the age of the crop (3, 6 or 9 months).
	DAP is the number of months after planting times 30.
	Bambui, Foumbot and Meyomessala have two trials that were planted in different months.
	Not processed: CGM_Incidence, which is the abundance times 100 / 30.
	Not processed: T_aripo_perc and Taripo_30plants, which are computed from T_aripo.
"

	uri <- "doi:10.25502/xdsh-hd67/d"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = NA, minor = NA,
		data_organization = "IITA",
		publication = NA,
		project = "Agriculture Investment and Market Development Project (PIDMA)",
		design = "12 cassava genotypes in 3 blocks at 7 sites; 10 plants sampled per plot",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "pest_incidence;pest_severity;insect_abundance",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "cgm-data.csv"]
	r <- read.csv(f)

	month <- trimws(r$Month)
	map <- as.integer(sub("MAP", "", trimws(r$MAP)))
	planted <- c("October 6" = "2016-04", "January 9" = "2016-04", "January 6" = "2016-07", "January 3" = "2016-10")
	planting_date <- planted[paste(month, map)]
	trial_id <- paste(trimws(r$Loc), planting_date, sep = "_")
	plot_id <- paste(trial_id, trimws(r$Genotypes), paste0("H", r$Hairiness), r$Block, sep = "_")

	d <- unique(data.frame(
		plot_id = plot_id,
		trial_id = trial_id,
		location = trimws(r$Loc),
		planting_date = planting_date,
		variety = trimws(r$Genotypes),
		leaf_hairiness = r$Hairiness,
		block_id = as.character(r$Block),
		rep = r$Block
	))
	d$record_id <- 1:nrow(d)

	# locations of the towns
	geo <- data.frame(
		location = c("Bambui", "Bertoua", "Ekona", "Foumbot", "Mbalmayo", "Meiganga", "Meyomessala"),
		adm1 = c("Nord-Ouest", "Est", "Sud-Ouest", "Ouest", "Centre", "Adamaoua", "Sud"),
		latitude = c(6.0500, 4.5773, 4.2306, 5.5080, 3.5167, 6.5300, 2.7203),
		longitude = c(10.2333, 13.6846, 9.3368, 10.6325, 11.5000, 14.3700, 11.7068)
	)
	d <- cbind(d, geo[match(d$location, geo$location), -1])
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 5000
	d$geo_source <- "Wikipedia/GeoNames"
	d$country <- "Cameroon"
	d$crop <- "cassava"
	d$yield_part <- "roots"
	d$on_farm <- NA
	d$is_survey <- FALSE
	d$stress <- "pests"

	base <- data.frame(
		record_id = d$record_id[match(plot_id, d$plot_id)],
		date = c("October" = "2016-10", "January" = "2017-01")[month],
		DAP = 30L * map,
		plant_number = r$Plant_number
	)

	dd <- carobiner::bindr(
		data.frame(base, pest_species = "Mononychellus tanajoa", pest_incidence = r$CGM_Abundance,
			pest_severity = as.character(r$CGM_Sev), severity_scale = "1-5"),
		# a predator of the cassava green mite
		data.frame(base, insect_species = "Typhlodromalus aripo", insect_abundance = ifelse(r$T_aripo == 1, "present", "absent"))
	)

	carobiner::write_files(path, meta, d, long = dd, issues = issues, notes = notes)
}

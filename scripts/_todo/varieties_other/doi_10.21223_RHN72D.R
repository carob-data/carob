# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# origin_latitude: latitude of the collecting site of the accession (degrees).
# origin_longitude: longitude of the collecting site of the accession (degrees).
# origin_elevation: elevation of the collecting site of the accession (m).
# pods_per_plant: number of pods per plant.
# primary_branches: number of primary branches per plant.
# seed_length: length of the seed (mm).
# seed_width: width of the seed (mm).
# seed_thickness: thickness of the seed (mm).

carob_script <- function(path) {

"
Dataset for: Phenotypic characterization of 142 Tarwi accessions using agro-morphological cualitiative traits.

Tarwi (Lupinus mutabilis S.) is a legume native to the andes that stands out for its nutritional value and potential in food security programs. In the experimental fields of the National Institute of Agrarian Innovation (INIA) - Santa Ana, in the period from 2022 to 2023, 140 accessions from the INIA national collection of Tarwi germoplasm were evaluated, along with 2 reference cultivars, 'INIA 445 Masacan-chino' and 'Andenes 90', selected for their high adaptation and genetic stability. The agromorphological characterization was carried out using 40 qualitative descriptors based on the Lupin descriptors (https://hdl.handle.net/10568/73417).
"

issues <- "
	The codebook says yield (YPLO) is in kg/ha; the paper has exactly half these values.
	Yield per plant, times the number of plants, would give about 4.5 t/ha; the plot yield is used.
	There is one record per accession; it is not clear if the accessions were replicated.
"

notes <- "
	Management, sowing dates and site coordinates are from the paper.
	Yield is taken as g per 20 m2 plot, which gives the mean, minimum and maximum of the paper.
	The paper has 57 accessions sown on 2022-10-21 and 85 on 2022-09-15, without a list.
	These are the 57 with 211 to 213 or 256 days to harvest (parcels 98 and up).
	VA1 and VM1 are the checks Andenes 90 and INIA-445 Masacanchino.
	Stem thickness is in mm; panicle_length is the length of the inflorescence.
	Colors, shapes and pubescence are in variety_traits, with labels from the frequency table.
	Fertilizer P and K were given as P2O5 and K2O and are converted to P and K.
	MISSING: yield_moisture.
	NOT PROCESSED: yield per plant, pods on the central axis, and leaflet number.
	NOT PROCESSED: scores for color intensity.
	NOT PROCESSED: season start, end and length from drone images, and cluster.
"

	uri <- "doi:10.21223/RHN72D"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIP;INIA",
		publication = "doi:10.17268/sci.agropecu.2026.016",
		project = NA,
		design = "one plot per accession, two sowing dates",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;seed_weight;pods_per_plant;pod_length;flowering_days;harvest_days",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "01_Data_Tarwi_accesions.xlsx"]
	r <- carobiner::read.excel(f, fix_names=TRUE)

	late <- r$DH %in% c(211:213, 256)

	d <- data.frame(
		record_id = 1:nrow(r),
		trial_id = "SantaAna_2022",
		plot_id = as.character(r$ID.PARCELA),
		crop = "tarwi",
		variety = r$PER.CODE,
		variety_code = r$PER.CODE,
		variety_alt = r$Local.code,
		origin_latitude = r$Latitude,
		origin_longitude = r$Longitude,
		origin_elevation = r$Altitude,
		planting_date = ifelse(late, "2022-10-21", "2022-09-15"),
		flowering_days = r$DF,
		harvest_days = r$DH,
		yield = r$YPLO / 20 * 10,   # g per 20 m2 plot to kg/ha
		yield_part = "seed",
		seed_weight = r$TSWHS * 10,   # 100 to 1000 seeds
		seed_length = r$SLE,
		seed_width = r$SWI,
		seed_thickness = r$STH,
		stem_diameter = r$ST / 10,   # mm to cm
		primary_branches = r$NPB,
		panicle_length = r$LI,
		pods_per_plant = r$TNPP,
		pod_length = r$PLMS,
		pod_width = r$PWMS
	)
	d$harvest_date <- as.character(as.Date(d$planting_date) + d$harvest_days)

	check <- r$PER.CODE %in% c("VA1", "VM1")
	d$variety[r$PER.CODE == "VA1"] <- "Andenes 90"
	d$variety[r$PER.CODE == "VM1"] <- "INIA-445 Masacanchino"
	d$variety_alt[check] <- NA
	d$treatment <- d$variety

	## labels of the qualitative traits
	color <- c("1"="white", "2"="yellow", "3"="orange", "4"="pink", "5"="red", "6"="green", "7"="blue", "8"="purple", "9"="brown", "10"="lilac")
	seedcolor <- c("0"="none", "1"="white", "6"="green", "7"="blue", "9"="brown", "10"="grey", "11"="beige", "12"="black")
	stipule <- c("1"="green", "3"="grey", "4"="green and blue", "5"="green and red", "6"="yellow and blue", "7"="yellow and red")
	pubescence <- c("3"="little", "5"="medium", "7"="much")
	labels <- list(
		"main stem" = c("1"="not prominent", "2"="prominent")[as.character(r$SF)],
		"leaflet" = c("1"="elliptical", "2"="widest towards the tip")[as.character(r$LS)],
		"leaflet tip" = c("1"="not acuminate", "2"="acuminate")[as.character(r$CLT)],
		"stipules" = stipule[as.character(r$STC)],
		"petiole pigmentation" = c("0"="absent", "1"="present")[as.character(r$PGPE)],
		"flower bud" = color[as.character(r$FBCJBO)],
		"wing (opening)" = color[as.character(r$FWCJBO)],
		"wing (wilting)" = color[as.character(r$FWCJBW)],
		"standard margin (opening)" = color[as.character(r$MBCSJOF)],
		"standard margin (wilting)" = color[as.character(r$MBCSFJBW)],
		"standard center (wilting)" = color[as.character(r$CCSSFJBW)],
		"standard middle (opening)" = color[as.character(r$IRCSJOF)],
		"standard middle (wilting)" = color[as.character(r$IRCSFJBW)],
		"keel (opening)" = color[as.character(r$FKCJBO)],
		"keel (wilting)" = color[as.character(r$FKCJBW)],
		"flowering uniformity" = pubescence[as.character(r$UFP)],
		"green pod pubescence" = pubescence[as.character(r$GPP)],
		"mature pod pubescence" = pubescence[as.character(r$MPP)],
		"seed shape" = c("2"="flattened spherical", "3"="oval", "4"="flattened oval")[as.character(r$SSH)],
		"secondary seed color" = seedcolor[as.character(r$SSC)],
		"secondary seed color pattern" = c("0"="none", "1"="crescent", "2"="eyebrow", "4"="spotted")[as.character(r$DSSC)]
	)
	traits <- lapply(names(labels), function(i) paste0(i, ": ", labels[[i]]))
	d$variety_traits <- paste0(ifelse(check, "check; ", ""), do.call(paste, c(traits, sep="; ")))
	d$grain_color <- unname(seedcolor[as.character(r$PSC)])

	d$country <- "Peru"
	d$adm1 <- "Junín"
	d$adm2 <- "Huancayo"
	d$location <- "Santa Ana"
	d$latitude <- -(12 + 0/60 + 42.36/3600)
	d$longitude <- -(75 + 13/60 + 17.60/3600)
	d$elevation <- 3303
	d$geo_from_source <- TRUE
	d$geo_uncertainty <- 100
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	d$plot_area <- 20
	d$row_spacing <- 100
	d$plant_spacing <- 80   # distance between hills with 3 seeds
	d$plant_density <- 96 / 20 * 10000
	d$N_fertilizer <- 20
	d$P_fertilizer <- 80 / 2.29
	d$K_fertilizer <- 40 / 1.2051
	d$irrigated <- TRUE
	d$irrigation_method <- "flood"
	d$irrigation_number <- 4L
	d$weeding_done <- TRUE
	d$weeding_times <- 2L
	d$weeding_method <- "manual"
	d$soil_texture <- "clay loam"
	d$soil_pH <- 6.6
	d$soil_SOM <- 3.09

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

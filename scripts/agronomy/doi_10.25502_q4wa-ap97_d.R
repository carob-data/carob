# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"N2Africa was aimed at increasing biological nitrogen fixation and productivity of grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings which was aimed at increasing soil fertility.The trails were conducted in 11 African countries."

issues <- "
	P_fertilizer is set to 30 kg/ha for DAP, TSP, TSP/KCL, and TSP/KCL+UREA; verify whether DAP N is missing and whether DAP rate is P2O5.
	Missing planting_date values were estimated as harvest_date minus 95 days; rows with missing yield (6 rows) are dropped.
"

notes <- "
	Retained plot_id, treatment (sub_treatment_inoc), variety, and fertilizer_type to preserve plot-level distinctions and prevent duplicate records.
	Added coordinates for Musanze, Nemba, and Kinoni (previously dropped by inner merge with incomplete location table).
	Not reported in source: irrigated, yield_moisture.
"

	uri <- "doi:10.25502/q4wa-ap97/d"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		project="N2Africa",
		publication=NA,
		carob_contributor="Effie Ochieng'",
		carob_effort=NA,
		carob_date="2022-08-12",
		data_type="on-farm experiment",
		data_organization="IITA;ICRAF;WUR",
		treatment_vars="N_fertilizer;P_fertilizer;K_fertilizer;inoculated",
		response_vars="yield"
	)

	f <- ff[basename(ff) == "data.csv"]
	f1 <- ff[basename(ff) == "general.csv"]
	d <- read.csv(f)
	d1 <- read.csv(f1)

	d$trial_id <- d$experiment_id
	pno <- trimws(as.character(d$plot_no))
	d$plot_id <- ifelse(!is.na(pno) & nzchar(pno), pno, paste0("t", d$treatment_no))
	d$rep <- as.integer(d$replication_no)
	d$on_farm <- TRUE
	d$treatment <- trimws(d$sub_treatment_inoc)
	d$variety <- carobiner::fix_name(d$variety)
	d$variety[d$variety == "PK"] <- "PK6"
	var_tr <- c("PK6", "SB24", "TGx1987-11F", "TGx1987-20F", "TGx1987-28F", "TGx1987-62F", "TGx1987-64")
	d$variety[is.na(d$variety) & d$treatment %in% var_tr] <- d$treatment[is.na(d$variety) & d$treatment %in% var_tr]
	d$variety[is.na(d$variety) & d$treatment == "PK6+Urea"] <- "PK6"
	d$variety[is.na(d$variety) & d$treatment == "SB24+Urea"] <- "SB24"

	d$planting_date <- as.character(as.Date(paste(d$planting_date_yyyy, d$planting_date_mm, d$planting_date_dd, sep="-")))
	d$harvest_date <- as.character(as.Date(paste(d$date_harvest_yyyy, d$date_harvest_mm, d$date_harvest_dd, sep="-")))
	d$inoculated <- grepl("INO", d$experiment_id)
	d$yield <- d$grain_yield_ha_calc

	# Fertilizer information
	d$P_fertilizer <- 0
	d$K_fertilizer <- 0
	d$N_fertilizer <- 0
	d$N_splits <- 0L

	d$P_fertilizer[d$treatment %in% c("DAP", "TSP", "TSP/KCL+UREA", "TSP/KCL", "TSP/KCL +UREA")] <- 30
	d$K_fertilizer[d$treatment %in% c("TSP/KCL+UREA", "TSP/KCL", "TSP/KCL +UREA")] <- 30
	d$N_fertilizer[d$treatment %in% c("TSP/KCL+UREA", "TSP/KCL +UREA", "PK6+Urea", "SB24+Urea")] <- 60
	d$N_splits[d$N_fertilizer > 0] <- 2L
	d$fertilizer_type <- ifelse(d$treatment == "DAP", "DAP",
		ifelse(d$treatment == "TSP", "TSP",
		ifelse(d$treatment == "TSP/KCL", "TSP;KCl",
		ifelse(d$treatment %in% c("TSP/KCL+UREA", "TSP/KCL +UREA"), "TSP;KCl;urea",
		ifelse(d$treatment %in% c("PK6+Urea", "SB24+Urea"), "urea", "none")))))

	d <- d[, c("trial_id", "plot_id", "rep", "on_farm", "treatment", "variety",
		"planting_date", "harvest_date", "inoculated", "fertilizer_type",
		"N_fertilizer", "P_fertilizer", "K_fertilizer", "N_splits", "yield")]

	d1$trial_id <- d1$experiment_id
	d1$country <- "Rwanda"
	d1$location <- gsub("[0-9]+", "", sub("(.*),.*", "\\1", sub(" .*", "", carobiner::fix_name(d1$action_site, "title"))))
	d1$crop[grepl("SOY", d1$crop)] <- "soybean"
	d1$crop[d1$crop %in% c("Bush BEANS INPUT", "Climbing BEANS INPUT")] <- "common bean"
	d1 <- d1[, c("trial_id", "country", "location", "crop")]

	s <- merge(d1, d, by="trial_id", all=TRUE)
	s$yield_part <- "seed"

	# Estimate missing planting dates from harvest_date
	s$planting_date[is.na(s$planting_date)] <- as.character(as.Date(s$harvest_date[is.na(s$planting_date)]) - 95)
	s <- s[!is.na(s$yield), ]

	gi <- data.frame(
		country="Rwanda",
		location=c("Musanze", "Nemba", "Kinoni", "Mareba", "Musambira", "Nyamiyaga", "Rukara",
			"Musenyi", "Nyamirama", "Kamonyi", "Nyamata", "Nyarubaka", "Rwinkwavu", "Bugesera", "Kayonza"),
		longitude=c(29.6350, 29.7860, 29.7391, 30.0565, 29.8376, 30.1350, 30.4768,
			30.0209, 30.5210, 29.9020, 30.1226, 29.8447, 30.6234, 30.1589, 30.6582),
		latitude=c(-1.4998, -1.6420, -1.4611, -2.2624, -2.0208, -1.6874, -1.7902,
			-2.1789, -1.9560, -2.0279, -2.1496, -2.0831, -1.9464, -2.2329, -1.8616)
	)
	s <- merge(s, gi, by=c("country", "location"), all.x=TRUE)
	s$is_survey <- FALSE
	s$geo_from_source <- FALSE

	carobiner::write_files(meta, s, path=path, issues=issues, notes=notes)
}

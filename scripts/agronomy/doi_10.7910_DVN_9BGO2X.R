# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
  "
Replication Data for: Reducing losses but failing to sequester carbon in soils – the case of Conservation Agriculture and Integrated Soil Fertility Management in the humid tropical agro-ecosystem of Western Kenya
Soil organic carbon content of topsoil (0-15 cm depths) of two agronomic long-term trial (CT1 and INM3), collected repeatedly throughout the years
"
notes <- "
	Topsoil (0-15 cm) total N (%) converted to mg/kg (* 10000) and SOC (%) stored in long across repeated sampling dates (2005-2015).
	INM3 trial used conventional hand-hoeing tillage across all plots (land_prep_method = \"conventional\") per doi:10.1016/j.agee.2017.11.004.
	Coordinates are estimated offline for Nyabeda (CT1) and Madeya (INM3) in Siaya County (geo_from_source = FALSE).
	MISSING: yield, planting_date, harvest_date, and irrigated are not reported in this soil-carbon dataset.
"

	uri <- "doi:10.7910/DVN/9BGO2X"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)
	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=4,
		data_organization = "CIAT",
		publication = "doi:10.1016/j.agee.2017.11.004",
		project = NA,
		design = "split-split-split plot design",
		data_type = "on-farm experiment",
		treatment_vars = "N_fertilizer;P_fertilizer;crop_rotation;land_prep_method",
		response_vars = "soil_SOC;soil_N_total",
		carob_contributor = "Premrose Masunungure",
		carob_date = "2026-08-04",
		carob_completion = 85,
		carob_effort = 15
	)

	f2 <- ff[basename(ff) == "02. SOC N CT1.xlsx"]
	f3 <- ff[basename(ff) == "03. SOC N INM3.xlsx"]

	r2 <- unique(carobiner::read.excel(f2))
	r3 <- unique(carobiner::read.excel(f3, sheet = "SOC N INM3", na = "Missing"))

	rec2 <- seq_len(nrow(r2))
	rec3 <- nrow(r2) + seq_len(nrow(r3))

	r2_long <- reshape(
		cbind(record_id = rec2, r2[, grepl("Nitrogen|Carbon", names(r2))]),
		varying = list(
			Nitrogen = c("Nitrogen% (01/Aug/06)", "Nitrogen% (01/Aug/09)",
				"Nitrogen% (06/Aug/12)", "Nitrogen% (06/Aug/15)"),
			Carbon = c("Carbon % (01/Aug/06)", "Carbon % (01/Aug/09)",
				"Carbon % (06/Aug/12)", "Carbon % (06/Aug/15)")
		),
		v.names = c("soil_N_total", "soil_SOC"),
		timevar = "date",
		times = c("2006-08-01", "2009-08-01", "2012-08-06", "2015-08-06"),
		direction = "long"
	)
	r2_long$id <- NULL

	r3_long <- reshape(
		cbind(record_id = rec3, r3[, grepl("Nitrogen|Carbon", names(r3))]),
		varying = list(
			Nitrogen = c("Nitrogen% (16/Sep/05)", "Nitrogen% (11/Sep/07)",
				"Nitrogen% (31/Aug/09)", "Nitrogen% (30/Aug/11)",
				"Nitrogen% (13/Sep/13)", "Nitrogen% (01/Sep/15)"),
			Carbon = c("Carbon% (16/Sep/05)", "Carbon% (11/Sep/07)",
				"Carbon% (31/Aug/09)", "Carbon% (30/Aug/11)",
				"Carbon% (13/Sep/13)", "Carbon% (01/Sep/15)")
		),
		v.names = c("soil_N_total", "soil_SOC"),
		timevar = "date",
		times = c("2005-09-16", "2007-09-11", "2009-08-31", "2011-08-30", "2013-09-13", "2015-09-01"),
		direction = "long"
	)
	r3_long$id <- NULL

	d_lon <- carobiner::bindr(r2_long, r3_long)
	d_lon$soil_N_total <- as.numeric(d_lon$soil_N_total) * 10000 # % -> mg/kg
	d_lon$soil_SOC <- as.numeric(d_lon$soil_SOC)
	d_lon$depth_top <- 0
	d_lon$depth_bottom <- 15
	d_lon <- d_lon[!is.na(d_lon$soil_N_total) | !is.na(d_lon$soil_SOC), ]

	d1 <- data.frame(
		country = "Kenya",
		trial_id = "CT1",
		record_id = rec2,
		plot_id = as.character(r2$Plot),
		treatment = as.character(r2$`Treatm/ Cluster`),
		rep = as.integer(r2$Rep),
		N_fertilizer = r2$N,
		P_fertilizer = r2$P,
		K_fertilizer = 60, # 60 kg/ha from publication
		residue_prevcrop_used = grepl("R\\+", r2$Stover),
		crop_rotation = ifelse(r2$Rotation == "M-M", "maize",
			ifelse(r2$Rotation == "S-M", "soybean;maize",
			ifelse(r2$Rotation == "M-S", "maize;soybean",
			ifelse(r2$Rotation == "Inter", "maize;soybean", r2$Rotation)))),
		intercrops = ifelse(r2$Rotation == "Inter", "soybean", "none"),
		land_prep_method = ifelse(r2$Tillage == "CT", "conventional",
			ifelse(r2$Tillage == "0T", "none", r2$Tillage)),
		crop = "maize"
	)

	d2 <- data.frame(
		country = "Kenya",
		trial_id = "INM3",
		plot_id = as.character(r3$Plot),
		record_id = rec3,
		treatment = as.character(r3$`Trt#`),
		rep = as.integer(r3$Rep),
		crop_rotation = ifelse(r3$Rotation == "M-M", "maize",
			ifelse(r3$Rotation == "T-M", "tephrosia;maize",
			ifelse(r3$Rotation == "M-T", "maize;tephrosia",
			ifelse(r3$Rotation == "Intercr", "maize;tephrosia", r3$Rotation)))),
		intercrops = ifelse(r3$Rotation == "Intercr", "tephrosia", "none"),
		land_prep_method = "conventional", # uniform hand-hoeing in INM3 per publication
		N_fertilizer = r3$N,
		P_fertilizer = r3$P,
		K_fertilizer = 60, # 60 kg/ha from publication
		OM_used = r3$FYM == "PlusFYM",
		OM_type = ifelse(r3$FYM == "PlusFYM", "farmyard manure",
			ifelse(r3$FYM == "Minus FYM", "none", r3$FYM)),
		crop = "maize"
	)

	d <- carobiner::bindr(d1, d2)
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$latitude <- ifelse(d$trial_id == "CT1", 0.1297, 0.144)
	d$longitude <- ifelse(d$trial_id == "CT1", 34.405, 34.404)
	d$geo_from_source <- FALSE
	d$fertilizer_type <- "urea;KCl;TSP" # publication Methods

	carobiner::write_files(path, meta, d, long = d_lon, notes=notes)
} 



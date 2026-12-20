# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# soil_color_dry: air-dried laboratory soil colour (checked soil_color)
# straw_management: rice straw management at sampling, e.g. Burnt, Removed, Incorporated (checked crop_residue, residue_management)
# soil_moisture_status: field aerobic/anaerobic moisture status at sampling (checked variables_soil.csv, values_soil_moisture_status.csv)
# plough_pan_depth: depth to plough pan, cm, character due to "15 - 20" range (checked soil_depth, land_prep_depth)
# bund_height: average height of field bunds, cm (checked variables_soil.csv, variables_crop.csv)
# n_auger_samples: number of auger subsamples composited (checked variables_soil.csv)
# n_cores: number of core rings sampled for bulk density (checked variables_soil.csv)

carob_script <- function(path) {

"
Explaining rice yields and yield gaps in Central Luzon, Philippines: An application of stochastic frontier analysis and crop modelling

The objective of the study was to decompose the rice yield gap into an efficiency, resource and technology yield gaps and to explain those using information related to crop management, farmers' objectives and constraints and production technology employed. Soil samples were collected to assess the influence of key soil properties on the efficiency yield gap.
"

	issues <- "
	Field GPS coordinates mentioned in the methodology note are absent from the workbook; GADM municipality centroids are used.
	Methodology note states 0-20 cm composite depth while workbook records \"0 - 15\"; data value used.
	Plough pan depth includes range text \"15 - 20\" on 2 fields; kept as character in plough_pan_depth.
	Two composite samples are missing pH and two are missing dry soil colour.
	"

	notes <- "
	Soil survey (Oct-Nov 2014) of 96 rice fields in the Central Luzon Loop Survey (CLLS), Philippines (Silva et al., 2017, doi:10.1016/j.eja.2016.06.017; PDF bundled).
	HHCODE, PARNO, and FSIZE (ha) link to CLLS households and parcels; soil measurements are distinct from the CLLS crop/management datasets.
	Composite auger samples (0-15 cm: hydrometer texture, Walkley-Black SOC, Olsen P, NH4OAc exch. K in meq/100g = cmol(+)/kg, 1:1 water pH) and bulk-density core samples (5-10 cm) are stored as separate records per field; 10 fields without cores have composite records only.
	Field observations (land use, phenology, straw management, moisture, plough pan, bund height, soil colour) are stored on the composite record.
	Region = province (adm1), Municip = municipality (adm2); Cabanatuan, Gapan, San Jose, and Urdaneta aligned to GADM 4.1 City names; Pozzorubio matches GADM 4.1 spelling.
	Coordinates and radii are GADM 4.1 adm2 municipality centroids (geo_from_source = FALSE, 21/21 municipalities matched).
	Not processed: Auger_B: derived auger sampling density (#/ha = Auger_A / FSIZE).
	Not processed: METHODOLOGY DESCRIPTION.pdf, Project Description.docx, Silva et al. (2017).pdf: documentation and paper, not observation tables.
	"

	uri <- "doi:10.7910/DVN/HMRZID"
	group <- "soil_samples"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "IRRI; WUR",
		publication = "doi:10.1016/j.eja.2016.06.017",
		project = "Central Luzon Loop Survey",
		design = NA,
		data_type = "survey",
		treatment_vars = NA,
		response_vars = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "DATA SOIL SURVEY CLLS_FINAL.xlsx"]
	r <- carobiner::read.excel(f, sheet="Summary Data", na="NA", fix_names=TRUE)

	# Row 1 holds unit strings; observations start at row 2
	i <- seq(2, nrow(r))
	lu <- tolower(r$Land.Use[i])
	d1 <- data.frame(
		sample_id = paste0(r$ID[i], "_composite"),
		hhid = as.character(r$HHCODE[i]),
		field_id = as.character(r$PARNO[i]),
		field_size = as.numeric(r$FSIZE[i]),
		adm1 = r$Region[i],
		adm2 = r$Municip[i],
		date = as.character(as.Date(r$Sampling.Date[i], format="%d.%m.%Y")),
		depth_top = as.numeric(sub(" - .*", "", r$Auger.Depth[i])),
		depth_bottom = as.numeric(sub(".* - ", "", r$Auger.Depth[i])),
		soil_clay = as.numeric(r$Clay[i]),
		soil_silt = as.numeric(r$Silt[i]),
		soil_sand = as.numeric(r$Sand[i]),
		soil_SOC = as.numeric(r$Org.C[i]),
		soil_P = as.numeric(r$Olsen.P[i]),
		soil_P_method = "Olsen",
		soil_K_exch = as.numeric(r$Exch.K[i]),
		soil_pH = as.numeric(r$pH.H2O[i]),
		soil_color = r$Color_BD[i],
		soil_color_dry = r$Color_AD[i],
		land_use = lu,
		crop = ifelse(lu %in% c("rice", "maize", "melon"), lu, NA_character_),
		growth_stage = r$Phenology[i],
		straw_management = r$Rice.Straw[i],
		soil_moisture_status = r$Moisture[i],
		plough_pan_depth = r$Plough.Pan[i],
		bund_height = as.numeric(r$Bund.Height[i]),
		n_auger_samples = as.numeric(r$Auger_A[i])
	)

	ic <- i[!is.na(r$BD_50pct[i])]
	d2 <- data.frame(
		sample_id = paste0(r$ID[ic], "_core"),
		hhid = as.character(r$HHCODE[ic]),
		field_id = as.character(r$PARNO[ic]),
		field_size = as.numeric(r$FSIZE[ic]),
		adm1 = r$Region[ic],
		adm2 = r$Municip[ic],
		date = as.character(as.Date(r$Sampling.Date[ic], format="%d.%m.%Y")),
		depth_top = as.numeric(sub(" - .*", "", r$Core.Depth[ic])),
		depth_bottom = as.numeric(sub(".* - ", "", r$Core.Depth[ic])),
		soil_bd = as.numeric(r$BD_50pct[ic]),
		n_cores = as.numeric(r$Core[ic])
	)

	d <- carobiner::bindr(d1, d2)
	d$soil_sample_date <- d$date
	d$country <- "Philippines"
	d$trial_id <- paste(d$hhid, d$field_id, sep="_")
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	# Align municipality names to GADM 4.1
	d$adm2[which(d$adm1 == "Nueva Ecija" & d$adm2 == "Cabanatuan")] <- "Cabanatuan City"
	d$adm2[which(d$adm1 == "Nueva Ecija" & d$adm2 == "Gapan")] <- "Gapan City"
	d$adm2[which(d$adm1 == "Nueva Ecija" & d$adm2 == "San Jose")] <- "San Jose City"
	d$adm2[which(d$adm1 == "Pangasinan" & d$adm2 == "Urdaneta")] <- "Urdaneta City"

	# GADM 4.1 adm2 municipality centroids and enclosing radii (m)
	geo <- data.frame(
		adm1 = c("Bulacan", "Bulacan", "La Union", "Nueva Ecija", "Nueva Ecija", "Nueva Ecija", "Nueva Ecija", "Nueva Ecija", "Nueva Ecija", "Nueva Ecija", "Pangasinan", "Pangasinan", "Pangasinan", "Pangasinan", "Pangasinan", "Pangasinan", "Pangasinan", "Pangasinan", "Tarlac", "Tarlac", "Tarlac"),
		adm2 = c("San Miguel", "San Rafael", "Rosario", "Bongabon", "Cabanatuan City", "Gapan City", "San Jose City", "San Leonardo", "Santo Domingo", "Talavera", "Pozzorubio", "Rosales", "Santa Maria", "Sison", "Tayug", "Umingan", "Urdaneta City", "Villasis", "Moncada", "San Manuel", "Tarlac City"),
		longitude = c(121.0401, 120.9915, 120.459, 121.2313, 120.9899, 121.0054, 120.9976, 120.9474, 120.8804, 120.9345, 120.5195, 120.6338, 120.694, 120.5495, 120.7435, 120.8199, 120.5586, 120.5717, 120.5534, 120.5974, 120.6018),
		latitude = c(15.1731, 14.9835, 16.2454, 15.6514, 15.4924, 15.2828, 15.7846, 15.3596, 15.62, 15.614, 16.1201, 15.8747, 15.9694, 16.177, 16.0188, 15.8987, 15.978, 15.9188, 15.7446, 15.8288, 15.4844),
		geo_uncertainty = c(12069, 9885, 6208, 12904, 12945, 14921, 9739, 6941, 7372, 11385, 6540, 6546, 7708, 11615, 5565, 14670, 9265, 7573, 10113, 6747, 12471),
		geo_source = "GADM 4.1, adm2"
	)
	d <- merge(d, geo, by=c("adm1", "adm2"), all.x=TRUE, sort=FALSE)
	d$geo_from_source <- FALSE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

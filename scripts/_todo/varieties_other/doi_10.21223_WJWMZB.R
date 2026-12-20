# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# irrigation_regime: water-stress regime from the five treatments.

carob_script <- function(path) {

"
Dataset for: Remote sensing and agronomic data for drought trials evaluated at Umbeluzi Research Station in 2019 (1st experiment).

The trial had 24 clones. Check clones were 199062.1, Nhacoongo 1, Caromex, Xiadlaxakau, TIS2534, Irene and Xitsekele. The remaining 17 are parents from Gurue and Umbeluzi. The trials were planted at Umbeluzi from 20 to 23 December 2018. Each plot was 25m2. In this trial, there were 5 treatments namely, (i) optimum irrigation & fertilizer (ii) optimum irrigation (iii) early season drought (iv) mid-season drought & (v) late season drought. The treatments are defined as follows;  (i)	Irrigation + fertilizer – no water stress and fertilizer (NPK) applied at 35 days after planting in the treatment. (irrigation to water holding capacity of the soil)  (ii)	Irrigation – no water stress in the treatment (irrigation to water holding capacity of the soil)  (iii)	Early season drought – water withheld at 40 days after planting for 15 days. Drought intensity targetted is moderate to severe (40 to 70 % stress). Irrigation resumed at 50 to 56 days after planting.    (iv)	Mid-season drought – water withheld at 65 days after planting for 15 days. Drought intensity targetted is moderate to severe (40 to 70 % stress). Irrigation resumed at 80 to 86 days after planting.  (v)	Terminal drought - water withheld at 120 days after planting. No irrigation applied thereafter. Drought intensity targetted is moderate to severe (40 to 70 % stress). 

Experimental design: row column design (6 rows x 8 columns per each treatment), 2 replications per treatment. Soil analysis done for each field. The trial was mainly supported by irrigation.
"

	issues <- "
	No yield in the files.
	Replication is described but not labeled on the rows; genotypes repeat within a treatment.
	Fertilizer rate not stated (fertilizer_type = NPK only on fertilized plots).
	"

	notes <- "
	Umbeluzi Research Station, Mozambique; planted 20-23 Dec 2018; row-column design, 2 reps, 25 m2 plots; 24 clones.
	Five water/fertilizer regimes; UAV means on 2019-03-19 (87 DAP) and 2019-06-15 (175 DAP) stored in long.
	Coordinates from Image_description_Moz1.xlsx (Lon/Lat). Check clones named in the description set in variety_type.
	NPK fertilizer mentioned without rate for the fert treatment.
	Missing: yield, yield_moisture, yield_part, N_fertilizer, P_fertilizer, K_fertilizer, harvest_date.
	Not processed: Within-plot stdev columns on both flight dates.
	Not processed: Image_description_Moz1.xlsx metadata beyond coordinates (altitude, sensor, pixel size).
	Not processed: Data_Dictionary_Moz1.xlsx: codebook only.
	Not processed: Soil analysis mentioned in the description but not in these files.
	"

	uri <- "doi:10.21223/WJWMZB"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "row-column",
		data_type = "experiment",
		treatment_vars = "variety;irrigation_regime",
		response_vars = "NDVI;NDVI_green;canopy_temperature;chlorophyll_index;ground_cover",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 70,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Umbeluzi_2019_Moz1.xlsx"]
	fi <- ff[basename(ff) == "Image_description_Moz1.xlsx"]
	ri <- carobiner::read.excel(fi)

	one <- function(sheet, date, dap) {
		r <- carobiner::read.excel(f, sheet=sheet)
		r <- r[-1, ]
		data.frame(
			plot_id = trimws(as.character(r[[1]])),
			trial_label = trimws(as.character(r[[2]])),
			variety = trimws(as.character(r[[3]])),
			date = date,
			DAP = dap,
			canopy_temperature = as.numeric(r[[4]]),
			NDVI = as.numeric(r[[6]]),
			NDVI_green = as.numeric(r[[8]]),
			chlorophyll_index = as.numeric(r[[10]]),
			ground_cover = as.numeric(r[[12]]),
			stringsAsFactors = FALSE
		)
	}
	x <- rbind(
		one("190319", "2019-03-19", 87L),
		one("150619", "2019-06-15", 175L)
	)

	# regime mapping from trial labels
	lab <- x$trial_label
	regime <- lab
	regime[grepl("Optimum Irrigation & Fertilizer|Optimum Irrigation \\+ Fertilizer", lab, ignore.case=TRUE)] <- "optimum irrigation"
	regime[grepl("^Optimum Irrigation$", lab)] <- "optimum irrigation"
	regime[grepl("Early", lab, ignore.case=TRUE)] <- "early-season drought"
	regime[grepl("Mid", lab, ignore.case=TRUE)] <- "mid-season drought"
	regime[grepl("Late|Terminal", lab, ignore.case=TRUE)] <- "late-season drought"
	fert <- grepl("fert", lab, ignore.case=TRUE)

	x$record_key <- paste(regime, x$plot_id, x$variety, sep="|")
	uk <- !duplicated(x$record_key)
	checks <- c("199062.1", "Nhacoongo 1", "Caromex", "Xiadlaxakau", "TIS2534", "Irene", "Xitsekele")

	d <- data.frame(
		record_id = seq_len(sum(uk)),
		plot_id = paste(regime[uk], x$plot_id[uk], sep="_"),
		variety = x$variety[uk],
		treatment = x$variety[uk],
		variety_type = ifelse(x$variety[uk] %in% checks, "check", NA_character_),
		irrigation_regime = regime[uk],
		stress = ifelse(grepl("drought", regime[uk]), "drought", "none"),
		fertilizer_type = ifelse(fert[uk], "NPK", NA_character_),
		crop = "sweetpotato",
		plot_area = 25,
		country = "Mozambique",
		adm1 = "Maputo",
		adm2 = "Boane",
		location = "Umbeluzi",
		longitude = as.numeric(ri$Lon[1]),
		latitude = as.numeric(ri$Lat[1]),
		geo_from_source = TRUE,
		geo_uncertainty = 200,
		planting_date = "2018-12",
		trial_id = "Umbeluzi_2019",
		on_farm = FALSE,
		is_survey = FALSE,
		irrigated = TRUE,
		N_fertilizer = as.numeric(NA),
		P_fertilizer = as.numeric(NA),
		K_fertilizer = as.numeric(NA),
		stringsAsFactors = FALSE
	)

	dlong <- merge(
		data.frame(record_key=x$record_key, date=x$date, DAP=x$DAP,
			canopy_temperature=x$canopy_temperature, NDVI=x$NDVI, NDVI_green=x$NDVI_green,
			chlorophyll_index=x$chlorophyll_index, ground_cover=x$ground_cover,
			stringsAsFactors=FALSE),
		data.frame(record_id=d$record_id, record_key=x$record_key[uk], stringsAsFactors=FALSE),
		by="record_key", all.x=TRUE
	)
	dlong$record_key <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}

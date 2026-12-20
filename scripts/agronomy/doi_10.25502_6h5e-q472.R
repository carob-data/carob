# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
  
"N2Africa is to contribute to increasing biological nitrogen fixation  and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project. The dataset is N2Africa agronomy trials - Uganda, 2016, I Crop: Climbing bean Crop system: intercropped with banana vs. sole"

issues <- "
	sector_ward is split on spaces into adm4, adm5, and location; verify GADM administrative names.
	Mineral fertilizer (TSP) and organic manure (farmyard manure) application rates are not recorded in data_table.csv; confirm rates from the N2Africa Uganda 2016 climbing bean + banana intercrop protocol.
	Yield uses a fixed 36 m2 harvested plot area (6 m x 6 m) per protocol, though a few plots have non-standard width_of_harvested_plot or row_spacing values and one plot (SN=2, plot 4) records 30.01 kg (8,336 kg/ha).
"

notes <- "
	Replaced positional column indexing with explicit raw column names.
	Removed previously hard-coded P/K/Zn/B fertilizer and OM_amount treatments that belonged to a different N2Africa protocol; actual treatments in data_table.csv are banana pruning x bean variety x intercropping (sole vs banana intercrop).
	Coordinates assigned from GeoNames lookup (geo_from_source = FALSE).
	Not processed: banana mat counts, banana girths, shaded/unshaded net-plot subsamples, and previous-season survey columns.
"

	uri <- "doi:10.25502/6h5e-q472"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		project="N2Africa",
		publication=NA,
		data_organization = "IITA;ICRAF;WUR",
		carob_contributor="Samar Attaher",
		carob_effort = NA,
		carob_date="2023-08-06",
		data_type="on-farm experiment",
		response_vars= "yield",
		treatment_vars="variety;intercrops;treatment"
	)

	f <- ff[basename(ff) == "data_table.csv"]
	r <- read.csv(f)

	# Build base farm-level data using explicit column names
	loc_parts <- strsplit(trimws(gsub(",", " ", r$sector_ward)), "\\s+")
	adm4 <- sapply(loc_parts, function(x) if (length(x) >= 1) carobiner::fix_name(x[1], "title") else NA_character_)
	adm5 <- sapply(loc_parts, function(x) if (length(x) >= 2) carobiner::fix_name(x[2], "title") else NA_character_)
	location <- sapply(loc_parts, function(x) if (length(x) >= 3) carobiner::fix_name(paste(x[3:length(x)], collapse = " "), "title") else NA_character_)

	pdate <- ifelse(r$date_of_planting_whole_n2africa_field.date == "1-Jan-99", NA, r$date_of_planting_whole_n2africa_field.date)
	hdate <- ifelse(r$date_of_final_harvest_whole_n2a_field.date == "1-Jan-99", NA, r$date_of_final_harvest_whole_n2a_field.date)
	pdate <- as.character(as.Date(pdate, format = "%d-%b-%y"))
	hdate <- as.character(as.Date(hdate, format = "%d-%b-%y"))
	# planted 2016-10-12, harvested 2017-02-16 (year typo 2016 in raw data)
	hdate[pdate == "2016-10-12" & hdate == "2016-02-16"] <- "2017-02-16"

	dis <- carobiner::replace_values(trimws(r$type_of_disease),
		c("Angular leaf spot", "Anthracnose", "Anthracnose, angular leaf spot",
		  "Bean common mosaic virus", "Hall bright, angular leaf spot",
		  "Hallow blight ,angular leaf spot, anthracnose"),
		c("angular leaf spot", "anthracnose", "anthracnose;angular leaf spot",
		  "bean common mosaic virus", "halo blight;angular leaf spot",
		  "halo blight;angular leaf spot;anthracnose")
	)

	d0 <- data.frame(
		SN = r$SN,
		trial_id = as.character(r$id),
		country = "Uganda",
		adm1 = "Western",
		adm2 = r$lga_district_woreda,
		adm3 = ifelse(adm4 == "Rutenga", "Kinkizi East", ifelse(adm4 == "Mpungu", "Kinkizi West", NA_character_)),
		adm4 = adm4,
		adm5 = adm5,
		location = location,
		elevation = r$gps_homestead_device_altitude.m,
		previous_crop = r$crop_1_previous_season,
		planting_date = pdate,
		harvest_date = hdate,
		fertilizer_type = r$type_mineral_fertilizer_experiment,
		OM_used = r$type_organic_fertilizer_experiment == "farmyard_manure",
		OM_type = ifelse(r$type_organic_fertilizer_experiment == "farmyard_manure", "farmyard manure", NA_character_),
		disease = dis,
		local_var = carobiner::fix_name(r$local_variety_name),
		improved_var = carobiner::fix_name(r$improved_variety_name)
	)

	# Stack the 6 plots per farm
	lst <- lapply(1:6, function(i) {
		tr <- r[[paste0("treatment", i)]]
		gw <- r[[paste0("grain_weight_crop_1_plot_", i, ".kg")]]
		rs <- r[[paste0("row_spacing_crop_1_plot_", i, ".cm")]]
		di <- d0
		di$plot_id <- as.character(i)
		di$treatment <- tr
		di$intercrops <- ifelse(grepl("^sole_", tr), "none", ifelse(tr == "not_planted", NA_character_, "banana"))
		di$variety <- ifelse(grepl("local_variety", tr), di$local_var,
			ifelse(grepl("improved_variety", tr), di$improved_var, NA_character_))
		di$row_spacing <- rs
		# reference protocol plot area is 36 m2 (6 m x 6 m)
		di$yield <- gw * (10000 / 36)
		di
	})
	d <- do.call(rbind, lst)

	d$variety <- carobiner::replace_values(d$variety,
		c("Mubano / kabweseri", "Mubano/kabweseri", "Nabe 12c"),
		c("Mubano;Kabweseri", "Mubano;Kabweseri", "Nabe12c")
	)

	s <- data.frame(
		adm1 = c("Western", "Western"),
		adm2 = c("Kanungu", "Kanungu"),
		adm4 = c("Mpungu", "Rutenga"),
		latitude = c(-0.99308, -0.99617),
		longitude = c(29.72256, 29.84895),
		geo_from_source = FALSE
	)
	d <- merge(d, s, by = c("adm1", "adm2", "adm4"), all.x = TRUE, sort = FALSE)

	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$crop <- "common bean"
	d$variety_type <- "climbing"
	d$yield_part <- "seed"
	d$SN <- d$local_var <- d$improved_var <- NULL

	d <- d[!is.na(d$yield), ]

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

# # EGB: Georeferencing
# s <- unique(d3[,c("country", "adm1", "adm2", "adm4")])
# s$latitude <- NA
# s$longitude <- NA
# for (i in 1:nrow(s)) {
#   if(is.na(s$latitude[i]) | is.na(s$longitude[i])){
#     ll <- carobiner::geocode(country = s$country[i], adm1 = s$adm1[i], adm2 = s$adm2[i], location = s$adm4[i], service = "geonames", username = "efyrouwa")
#     ii <- unlist(jsonlite::fromJSON(ll))
#     c <- as.integer(ii["totalResultsCount"][[1]])
#     s$latitude[i] <- as.numeric(ifelse(c == 1, ii["geonames.lat"][1], ii["geonames.lat1"][1]))
#     s$longitude[i] <- as.numeric(ifelse(c == 1, ii["geonames.lng"][1], ii["geonames.lng1"][1]))
#   }
# }
# s <- dput(s)

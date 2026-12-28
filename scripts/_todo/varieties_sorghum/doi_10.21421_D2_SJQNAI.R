# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Enhancing farmer's access to technology  for varietal demonstration trial ATASP-1 increased Sorghum productivity in the selected staple crop processing zones

The Agricultural Transformation Agenda Support Program Phase 1 (AT ASP-1) of the Federal Government of Nigeria was launched m 2015 as a follow up to the previous. Agricultural  Transformation Agenda (ATA). It is expected to create in 120.000jobs along the value chain of priority commodities and add additional 20 million metric tons of food. Project activities included thematic training, on-farm technology  demonstrations, community seed production and formation of Innovation Platforms for market linkages. The project has made remarkable progress in enhancing access to quality seeds and other inputs to over 34.300 farmers while expanding knowledge of best-bet productron technologies in over 100 communities across three staple crop processing zones (SCPZ).
"

issues <- "
	The planting date is not given; only that the data are for the 2016 season
	Fertilizer use is not reported
	Yields of 3.6 to 5.6 t/ha in four communities are much higher than elsewhere
	The varieties 03H, 04H, 21128 and 1201-2N are not explained in the data (possibly hybrids)
"

notes <- "
	Each community has one demonstration with two to four varieties (nearly always four), without replication
	The three communities in Kware have two demonstrations, each with a local variety
	The three zero yields are kept as failures of the crop
	Coordinates are the same as for doi:10.21421/D2/ORJQWZ (fertilizer demonstrations in the same communities)
	Koaoje (Bagudo) is Kaoje, and has the coordinates of that place
	MISSING: harvest dates, irrigation, moisture content, plot area
	NOT PROCESSED: the staple crop processing zone (SCPZ), which is a group of states
"

	uri <- "doi:10.21421/D2/SJQNAI"
	group <- "varieties_sorghum"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "ICRISAT",
		publication = NA,
		project = "ATASP-1",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "Data file of ICRISAT on Varietal demonstration trial ATASP-1.xlsx"]
	r <- carobiner::read.excel(f)

	d <- data.frame(
		country = "Nigeria",
		adm1 = carobiner::fix_name(r$State, "title"),
		adm2 = carobiner::fix_name(r$LGA, "title"),
		location = trimws(r$Community),
		variety = trimws(r$Treatment),
		yield = r$GHvYld_C_kgha,
		crop = "sorghum",
		yield_part = "grain",
		yield_moisture = as.numeric(NA),
		yield_isfresh = NA,
		planting_date = "2016",
		on_farm = TRUE,
		is_survey = FALSE
	)

	d$variety <- carobiner::replace_values(d$variety,
		c("ICSV111", "ICSV400", "samsorg 44", "Local"),
		c("ICSV 111", "ICSV 400", "Samsorg 44", "local")
	)

	# a second demonstration starts after the first four varieties
	d$record_id <- 1:nrow(d)
	nr <- ave(d$record_id, d$adm2, d$location, FUN=seq_along)
	d$trial_id <- paste(d$adm2, d$location, ifelse(nr > 4, 2, 1), sep="_")

	# names in GADM 4.1
	d$adm2 <- carobiner::replace_values(d$adm2, c("G/mallam", "M/madori"), c("Garum Mallam", "Malam Maduri"))
	d$location[d$location == "Koaoje"] <- "Kaoje"

	# coordinates of communities (GeoNames), or else of the LGA (GADM 4.1), from the script for doi:10.21421/D2/ORJQWZ
	geo_loc <- data.frame(
		adm2 = c("Gbako", "Lavun", "Lavun", "Lavun", "Wushishi", "Wushishi", "Auyo", "Auyo", "Auyo", "Gwaram", "Gwaram", "Gwaram", "Gwaram", "Hadejia", "Hadejia", "Hadejia", "Hadejia", "Kafin Hausa", "Kafin Hausa", "Malam Maduri", "Malam Maduri", "Malam Maduri", "Malam Maduri", "Malam Maduri", "Bebeji", "Bebeji", "Bunkure", "Dawakin Kudu", "Dawakin Kudu", "Kura", "Kura", "Rano", "Rano", "Rano", "Rano", "Dandi", "Dandi", "Dandi", "Dandi", "Dandi", "Ngaski", "Ngaski", "Ngaski", "Ngaski", "Bagudo", "Bagudo", "Bagudo", "Bagudo", "Bagudo", "Shanga", "Shanga", "Shanga", "Kware", "Kware"),
		location = c("Shabalegbo", "Kutigi", "Lanle", "Rugachibo", "Makusidi", "Tungankawu", "Auyo", "Ayama", "Gamsarka", "Fagam", "Farin Dutse", "Kila", "Zandam", "Atafi 1", "Atafi 2", "Gagulmari", "Rumfa", "Ruba", "Sarawa", "M/Madori", "Mai Rakumi", "Makaddari", "Shayya", "Tonikutara", "Bebeji", "Gwarmai", "Gafan", "Dawakin Kudu", "Unguwar Duniya", "Dalili", "Dan Hassan", "Rurum S/Gari", "Rurum T/Gari", "Yalwa", "Zurgu", "Fana", "Geza", "Gorun Yamma", "Kamba", "Kyangakwai", "Kambuwa", "Libata", "Ngaski", "Utono", "Buya", "Ganten Tudu", "Kaoje", "Karallaje", "Takalafiya", "Duguraha", "Giron Masa", "Shanga", "Durbawa", "Hamma Ali"),
		longitude = c(6.0719, 5.5950, 5.6464, 5.6122, 6.1466, 6.0524, 9.9389, 9.8697, 9.8591, 9.9791, 9.9095, 9.7667, 9.8922, 10.0467, 10.0467, 10.0418, 10.0449, 9.8667, 9.9922, 9.8808, 9.9825, 9.8225, 9.8361, 10.0253, 8.2619, 8.2572, 8.4497, 8.5869, 8.6158, 8.3954, 8.5245, 8.4699, 8.4509, 8.5182, 8.5285, 3.9053, 3.8784, 3.6992, 3.6548, 3.7479, 4.9696, 4.5932, 4.8307, 4.6739, 4.0629, 4.2017, 4.1200, 4.0256, 3.9836, 4.5594, 4.7212, 4.5794, 5.3400, 5.3167),
		latitude = c(9.4432, 9.2010, 9.2272, 9.2682, 9.5754, 9.6679, 12.3333, 12.2671, 12.3128, 11.0485, 11.1889, 11.3333, 11.3464, 12.4479, 12.4479, 12.4557, 12.4504, 12.0197, 12.2614, 12.5647, 12.5842, 12.4961, 12.4450, 12.5203, 11.6675, 11.5297, 11.6736, 11.8372, 11.8781, 11.7680, 11.7853, 11.5159, 11.4510, 11.4086, 11.5476, 11.6932, 12.0124, 11.9725, 11.8517, 11.9692, 10.9133, 10.1495, 10.3748, 10.5837, 11.0755, 11.2194, 11.1823, 11.1986, 11.1827, 11.1667, 11.1026, 11.2137, 13.0639, 13.1667),
		geo_source = "GeoNames"
	)

	geo_adm2 <- data.frame(
		adm1 = c("Jigawa", "Jigawa", "Jigawa", "Jigawa", "Jigawa", "Kano", "Kano", "Kano", "Kano", "Kano", "Kano", "Kebbi", "Kebbi", "Kebbi", "Kebbi", "Kebbi", "Niger", "Niger", "Niger", "Niger", "Niger", "Niger", "Sokoto"),
		adm2 = c("Auyo", "Gwaram", "Hadejia", "Kafin Hausa", "Malam Maduri", "Bebeji", "Bunkure", "Dawakin Kudu", "Garum Mallam", "Kura", "Rano", "Bagudo", "Dandi", "Ngaski", "Shanga", "Suru", "Agaie", "Gbako", "Katcha", "Lavun", "Mokwa", "Wushishi", "Kware"),
		lon = c(9.9969, 9.9918, 10.0311, 10.0102, 9.9821, 8.2841, 8.568, 8.6459, 8.373, 8.47, 8.4988, 3.9641, 3.8375, 4.7743, 4.7267, 4.1363, 6.4082, 5.9861, 6.2422, 5.6833, 5.1464, 5.9333, 5.312),
		lat = c(12.3155, 11.1783, 12.4271, 12.1324, 12.5263, 11.4917, 11.6632, 11.7965, 11.6469, 11.7708, 11.4665, 11.3169, 11.7948, 10.5439, 11.2084, 11.7707, 8.9306, 9.2846, 9.1167, 9.2735, 9.2437, 9.6762, 13.1497),
		uncertainty = c(32584, 43960, 4913, 27090, 25498, 24763, 18688, 17536, 13222, 16798, 20758, 56649, 35224, 62519, 39141, 41146, 40982, 39850, 55993, 75197, 87356, 40941, 27349),
		source = "GADM 4.1, adm2"
	)

	d <- merge(d, geo_loc, by=c("adm2", "location"), all.x=TRUE)
	d <- merge(d, geo_adm2, by=c("adm1", "adm2"), all.x=TRUE)
	i <- is.na(d$longitude)
	d$longitude[i] <- d$lon[i]
	d$latitude[i] <- d$lat[i]
	d$geo_uncertainty <- as.numeric(NA)
	d$geo_uncertainty[i] <- d$uncertainty[i]
	d$geo_source[i] <- d$source[i]
	d$lon <- d$lat <- d$uncertainty <- d$source <- NULL
	d$geo_from_source <- FALSE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

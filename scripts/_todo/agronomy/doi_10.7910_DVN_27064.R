# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# milling_recovery: rice milling recovery (%)
# rank_male: variety rank by principal male farmer (1 = best)
# rank_female: variety rank by principal female farmer (1 = best)
# expected_harvest_date: expected harvest date recorded at first visit (YYYY-MM-DD)
# soil_fertility: farmer-reported soil fertility class ("very fertile", "fertile", "unfertile")


carob_script <- function(path) {

"
Baby Trial Monitoring Survey of Participatory Varietal Selection under STRASA

To evaluate the performance of stress-tolerant varieties in farmer's field and compared it with the common varieties (local check).
"

	issues <- "
	General info lists 2009 season for all rows, but sowing dates span 2006-2011 (Bangladesh mostly 2011); verify years.
	About 15% of yield rows lack general info, ~18% fail to match trial details, 44 lack variety name, and some duplicate trial-variety rows remain.
	TYPSTRESS code 3 is sodicity in codebook but drought in questionnaire; mapped to \"other\".
	plot_area reaches 40000 m2 (above terminag valid_max 350); some values may use another unit, kept as recorded.
"

	notes <- "
	STRASA PVS on-farm baby trials in Bangladesh, India, and Nepal comparing 1-3 stress-tolerant varieties vs local check per farmer.
	Overall performance joined to trial details (normalized variety names) and general info; exact duplicates removed with unique().
	District centroids assigned for Bangladesh, India, and Nepal (Nepal districts -> adm3; geo_from_source = FALSE).
	FIELDTYP 3 (semi-irrigated) -> irrigated = NA; combined soil textures kept in soil_type; 0 and NA yields kept.
	Missing: adm1, fertilizer rates, yield moisture, and actual harvest date (only expected harvest date recorded) not reported.
	Not processed: Farmer ratings vs local variety (files 4, 5), submergence/salinity conditions (3.1, 3.2), seed distribution (7), technology tracking (8), ranking remarks.
"

	uri <- "doi:10.7910/DVN/27064"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=2,
		data_organization = "IRRI",
		publication = NA,
		project = "STRASA",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 55,
		carob_effort = 0
	)

	rd <- function(name) carobiner::read.excel(ff[basename(ff) == name], na=c("", "."))
	rG <- rd("1. General information.xlsx")
	rT <- rd("2. Trial details.xlsx")
	rO <- rd("6. Overall performance.xlsx")

	vkey <- function(r) paste(r$COUNTRY, r$RESPNO, gsub("[^a-z0-9]", "", tolower(r$VARNAME)))
	tr <- match(vkey(rO), vkey(rT))
	g <- match(paste(rO$COUNTRY, rO$RESPNO), paste(rG$COUNTRY, rG$RESPNO))

	d <- data.frame(
		country = rO$COUNTRY,
		trial_id = paste(rO$COUNTRY, rO$RESPNO, sep="-"),
		variety = trimws(rO$VARNAME),
		variety_type = ifelse(rO$VARTYPE == 1, "stress-tolerant test variety", "local check"),
		yield = rO$GRNYLDKGHA,
		milling_recovery = rO$MILRECPER,
		rank_male = as.integer(rO$MALERANK),
		rank_female = as.integer(rO$FEMRANK),
		plot_area = rT$AREA[tr],
		planting_method = c("transplanting", "direct seeding")[rT$ESTMETH[tr]],
		planting_date = as.character(as.Date(rT$DTSOWN[tr])),
		transplanting_date = as.character(as.Date(rT$DTTRANS[tr])),
		expected_harvest_date = as.character(as.Date(rT$DTHARV[tr])),
		adm2 = trimws(rG$DISTRICT[g]),
		location = trimws(rG$VILLAGE[g]),
		season = tolower(gsub("^2009 |T\\.", "", rG$SEASON[g])),
		stress = c("flood", "soil salinity", "other")[rG$TYPSTRESS[g]],
		soil_type = c("loamy", "sandy", "sandy-loamy", "clay", "clay-loam", "loamy-sand", "saline/alkaline",
			"sandy & clay", "sandy-loamy & saline/alkaline", "sandy, sandy-loamy & clay", "loamy, sandy-loamy & clay",
			"sandy & sandy-loamy", "clay & saline/alkaline", "clay-loam & saline/alkaline", "sandy loam/clay loam",
			"loamy & clay-loam", "loamy & sandy-loam", "clay & clay-loam", "sandy-loam & clay")[rG$SOILTEX[g]],
		soil_texture = c("loam", "sand", "sandy loam", "clay", "clay loam", "loamy sand")[rG$SOILTEX[g]],
		soil_fertility = c("very fertile", "fertile", "unfertile")[rG$FERTLITY[g]],
		landscape_position = c("lowland", "midland", "upland", "lowland & midland", "lowland, midland & upland",
			"lowland & upland", "midland & upland")[rG$LANDTYPE[g]],
		land_tenure = c("owned", "not owned", "owned & not owned")[rG$TENURE[g]],
		irrigated = c(TRUE, FALSE, NA)[rG$FIELDTYP[g]]
	)

	d$season[d$season == "wet season"] <- "wet"
	adm <- c("24th South Parganas"="South 24 Parganas", "Chaipainaw"="Chapai Nawabganj", "Chapainawa"="Chapai Nawabganj",
		"Jagalsinghpur"="Jagatsinghpur", "Kendrapada"="Kendrapara", "Madhugani"="Madhubani", "Naogoan"="Naogaon",
		"Mahotari"="Mahottari", "Poligang"="Paliganj")
	i <- match(d$adm2, names(adm))
	d$adm2[!is.na(i)] <- adm[i[!is.na(i)]]
	geo <- data.frame(
		dist = c("Chapai Nawabganj", "Khulna", "Mymensingh", "Naogaon", "Rajshahi", "Satkhira", "Sherpur",
			"South 24 Parganas", "Baleswar", "Ballia", "Bhadrak", "Bhojpur", "Darbhanga", "Faizabad",
			"Golaghat", "Hooghly", "Howrah", "Jagatsinghpur", "Jajpur", "Jehanabad", "Kendrapara",
			"Madhubani", "Mau", "Muzaffarpur", "Nawada", "Patna", "Paliganj", "Puri", "Samastipur",
			"Sibsagar", "Unnao", "Vaishali",
			"Banke", "Dhanusha", "Mahottari", "Rautahat", "Saptari", "Sunsari"),
		latitude = c(24.60, 22.82, 24.75, 24.80, 24.37, 22.72, 25.02,
			22.14, 21.49, 25.76, 21.06, 25.47, 26.15, 26.78,
			26.52, 22.90, 22.59, 20.26, 20.85, 25.21, 20.50,
			26.35, 25.94, 26.12, 24.89, 25.59, 25.32, 19.81, 25.86,
			26.98, 26.55, 25.68,
			28.05, 26.82, 26.78, 26.95, 26.62, 26.63),
		longitude = c(88.27, 89.55, 90.40, 88.94, 88.60, 89.07, 90.02,
			88.42, 86.93, 84.15, 86.50, 84.52, 85.90, 82.14,
			93.97, 88.25, 88.26, 86.17, 86.33, 84.99, 86.42,
			86.07, 83.56, 85.39, 85.54, 85.14, 84.82, 85.83, 85.78,
			94.63, 80.49, 85.22,
			81.62, 85.97, 85.82, 85.30, 86.75, 87.17)
	)
	gi <- match(d$adm2, geo$dist)
	d$latitude <- geo$latitude[gi]
	d$longitude <- geo$longitude[gi]
	# Nepal districts are GADM level 3
	d$adm3 <- ifelse(d$country == "Nepal", d$adm2, NA)
	d$adm2[d$country == "Nepal"] <- NA

	d$treatment <- d$variety
	d$crop <- "rice"
	d$yield_part <- "grain"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 20000
	d$geo_source <- "gazetteer"
	d <- unique(d)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

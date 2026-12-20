# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# None (all retained columns and categorical values match terminag).

carob_script <- function(path) {

"Baseline Study for SWEF Project in Mozambique

The Sofala Province Water, Energy, and Food Security (SWEF) project and Climate Smart Agriculture and Water Project (CSAW) project are two 4-year – 1 August 2020 to 31 July 2024 – initiatives implemented by the International Institute of Tropical Agriculture (IITA) and the National Cooperative Business Association (NCBA), Cooperative League of the United States of America (CLUSA) in the Sofala province of Mozambique. Funded by the Austrian Development Agency (ADA), the initiatives aim to improve adaptive capacities to climate change, crop and livestock productivity and access to market, clean energy alternatives, safe water and sanitation facilities, and to reduce poverty among smallholder farmers in three districts of Sofala, namely, Búzi, Caia and Machanga.
"

	issues <- "
	Most harvests use Maxi bag; bag weights are not in the deposit, so yield is missing for those rows.
	GPS altitudes include negative and extreme values; elevations outside 0-300 m are set to NA.
	No publication DOI. Abstract also names NCBA CLUSA (not a data_organization term).
	"

	notes <- "
	SWEF/CSAW baseline survey in Buzi, Caia and Machanga (Sofala Province, Mozambique).
	Maize plots from section-c; other crops from section-e; harvest from section-d; land from section-a.
	Land and other-crop areas in acres converted with x 0.404686. area_maize is the same acre figure used as fallback.
	Harvest to kg only when unit is 100Kg (x100), Kg (as-is), or Metric ton (x1000). Maxi/Mini bag and Bowl omitted.
	District \"Busi\" mapped to Buzi. One household without GPS uses the GADM 4.1 adm2 centroid.
	Qtyfert_1st/2nd have no unit, so fertilizer_amount and elemental N/P/K are not computed.
	Missing: planting_date, harvest_date, yield_moisture, irrigated, fertilizer_amount (no unit), variety for other crops
	Not processed: section-b SAS adoption; section-f expenditure; section-g networks.
	Not processed: Maxi bag, Mini bag and Bowl harvest/sold quantities (no bag weights in deposit).
	Not processed: Qtyfert_1st and Qtyfert_.2nd (no unit); seed source, seed cost, herbicide/insecticide cost.
	Not processed: section-d consumed/sold/stored/gift quantities beyond the harvest total used for yield.
	Not processed: section-e soldGHS/Pric_unit (bag units; column name GHS is a questionnaire leftover).
	Not processed: responses.csv Age (all missing), Exp_farm (includes calendar years), food security and credit blocks.
	Implemented with NCBA CLUSA
	"

	uri <- "doi:10.25502/fp09-8k31/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "SWEF",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 50,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "responses.csv"]
	f2 <- ff[basename(ff) == "section-a.-land.csv"]
	f3 <- ff[basename(ff) == "section-c.-crop-budget.csv"]
	f4 <- ff[basename(ff) == "section-d.-harvest-.csv"]
	f5 <- ff[basename(ff) == "section-e.-other-crop.csv"]

	# Household roster and GPS
	r1 <- read.csv(f1, stringsAsFactors=FALSE)
	# Plot land sizes and tenure
	r2 <- read.csv(f2, stringsAsFactors=FALSE)
	# Maize crop budget (one main plot per household)
	r3 <- read.csv(f3, stringsAsFactors=FALSE)
	# Maize harvest quantities by plot
	r4 <- read.csv(f4, stringsAsFactors=FALSE)
	# Other crops grown by the household
	r5 <- read.csv(f5, stringsAsFactors=FALSE)

	# Convert acres to hectares
	acres_to_ha <- function(value, unit) {
		u <- tolower(trimws(as.character(unit)))
		v <- as.numeric(value)
		out <- rep(NA_real_, length(v))
		out[u %in% c("acre", "acres")] <- v[u %in% c("acre", "acres")] * 0.404686
		out[!is.na(out) & out <= 0] <- NA_real_
		out
	}

	# Harvest quantity to kg for units with known mass
	kg_from <- function(qty, unit) {
		u <- trimws(as.character(unit))
		qtxt <- trimws(as.character(qty))
		# Explicit free-text leftovers observed in section-d Qty_Valu
		qtxt[qtxt == "4  Flood affected the farm"] <- "4"
		qtxt[qtxt == "6 Yes, the farm  was flooded"] <- "6"
		qtxt[qtxt == "3.5 maxi bag Please, the plot is 4 acres and not 20  Reason  for low harvest is flood"] <- "3.5"
		qtxt <- sub("(?i)\\s+bags?$", "", qtxt, perl=TRUE)
		q <- as.numeric(qtxt)
		out <- rep(NA_real_, length(q))
		out[u == "100Kg"] <- q[u == "100Kg"] * 100
		out[u %in% c("Kg", "kg")] <- q[u %in% c("Kg", "kg")]
		out[u == "Metric ton"] <- q[u == "Metric ton"] * 1000
		out
	}

	# --- d_hh: Household demographics and location ---
	gps <- strsplit(as.character(r1$GPS), ",", fixed=TRUE)
	lat <- lon <- elev <- rep(NA_real_, length(gps))
	for (i in seq_along(gps)) {
		z <- trimws(gps[[i]])
		if (length(z) < 2) next
		if (nzchar(z[1])) lat[i] <- as.numeric(z[1])
		if (nzchar(z[2])) lon[i] <- as.numeric(z[2])
		if (length(z) >= 3 && nzchar(z[3])) elev[i] <- as.numeric(z[3])
	}
	# Sofala coastal plains: drop GPS altitudes outside 0-300 m
	elev[!is.na(elev) & (elev < 0 | elev > 300)] <- NA_real_

	dist <- trimws(as.character(r1$District))
	dist[tolower(dist) == "busi"] <- "Buzi"
	dist[!nzchar(dist)] <- NA_character_

	sex <- ifelse(r1$Sex == 1, "male", ifelse(r1$Sex == 2, "female", NA_character_))
	hh_size <- as.numeric(r1$Hhold_size)
	hh_size[!is.na(hh_size) & hh_size <= 0] <- NA_real_
	edu_yr <- as.numeric(r1$Yrs_educ)
	edu_yr[!is.na(edu_yr) & edu_yr < 0] <- NA_real_
	coop <- ifelse(tolower(trimws(r1$mem_org)) == "yes", TRUE,
		ifelse(tolower(trimws(r1$mem_org)) == "no", FALSE, NA))

	# Market distance to km
	du <- tolower(trimws(as.character(r1$Unit_dist)))
	dv_txt <- trimws(as.character(r1$Val_dist))
	# Explicit leftover with unit baked into the value
	dv_txt[tolower(dv_txt) == "9km"] <- "9"
	dv <- as.numeric(dv_txt)
	mdist <- rep(NA_real_, length(dv))
	mdist[du %in% c("km")] <- dv[du %in% c("km")]
	mdist[du == "miles"] <- dv[du == "miles"] * 1.60934
	mdist[du == "metres"] <- dv[du == "metres"] / 1000
	mdist[!is.na(mdist) & mdist <= 0] <- NA_real_

	# GADM 4.1 Sofala district centroids (fallback for missing GPS)
	geo <- data.frame(
		adm2 = c("Buzi", "Caia", "Machanga"),
		g_lon = c(34.3597, 35.0044, 34.5192),
		g_lat = c(-20.0261, -17.7828, -20.9131),
		g_unc = c(40000, 45000, 40000)
	)

	d_hh <- data.frame(
		Response = r1$Response,
		hhid = as.character(r1$Response),
		country = "Mozambique",
		adm1 = "Sofala",
		adm2 = carobiner::fix_name(dist, "title"),
		longitude = lon,
		latitude = lat,
		elevation = elev,
		sex = sex,
		hh_size = hh_size,
		education_years = edu_yr,
		cooperative_member = coop,
		market_distance = mdist
	)
	d_hh <- d_hh[!is.na(d_hh$Response), ]
	d_hh <- d_hh[!duplicated(d_hh$Response), ]
	d_hh$geo_from_source <- !is.na(d_hh$longitude) & !is.na(d_hh$latitude)
	d_hh <- merge(d_hh, geo, by="adm2", all.x=TRUE, sort=FALSE)
	miss_xy <- !d_hh$geo_from_source
	d_hh$longitude[miss_xy] <- d_hh$g_lon[miss_xy]
	d_hh$latitude[miss_xy] <- d_hh$g_lat[miss_xy]
	d_hh$geo_uncertainty <- ifelse(d_hh$geo_from_source, 50, d_hh$g_unc)
	d_hh$geo_source <- ifelse(d_hh$geo_from_source, "source GPS", "GADM 4.1 adm2 centroid")
	d_hh$g_lon <- d_hh$g_lat <- d_hh$g_unc <- NULL

	# Farmland from summed plot areas
	d_land_sum <- data.frame(
		Response = r2$Response,
		plot_ha = acres_to_ha(r2$LndSiz_val, r2$LndSiz_unt)
	)
	farmland <- aggregate(plot_ha ~ Response, data=d_land_sum, FUN=function(x) sum(x, na.rm=TRUE))
	names(farmland)[2] <- "farmland"
	farmland$farmland[farmland$farmland <= 0] <- NA_real_
	d_hh <- merge(d_hh, farmland, by="Response", all.x=TRUE, sort=FALSE)

	# Plot land size and tenure lookup
	tenure <- tolower(trimws(as.character(r2$Lndtenu)))
	tenure_out <- rep(NA_character_, length(tenure))
	tenure_out[tenure == "owned by respondent"] <- "owned"
	tenure_out[tenure == "owned by family"] <- "family"
	tenure_out[tenure == "owned by other household member"] <- "family"
	tenure_out[grepl("community land", tenure)] <- "communal"
	land_key <- data.frame(
		Response = r2$Response,
		plot_id = trimws(r2$Plt_farm),
		field_size = acres_to_ha(r2$LndSiz_val, r2$LndSiz_unt),
		land_tenure = tenure_out
	)
	land_key <- land_key[!duplicated(land_key[, c("Response", "plot_id")]), ]

	# --- d_mz: Maize plots ---
	map_fert <- function(s) {
		s <- tolower(trimws(as.character(s)))
		out <- rep(NA_character_, length(s))
		out[grepl("npk", s)] <- "NPK"
		out[grepl("urea", s)] <- "urea"
		out[grepl("ammonium sulfate", s)] <- "DAS"
		out
	}
	f1m <- map_fert(r3$Tofert_1st)
	f2m <- map_fert(r3$Tofert_2nd)
	fert_type <- ifelse(!is.na(f1m) & !is.na(f2m) & f1m != f2m, paste(f1m, f2m, sep=";"),
		ifelse(!is.na(f1m), f1m, f2m))
	applied <- tolower(trimws(r3$applyfert))
	fert_type[applied == "no"] <- "none"
	fert_used <- ifelse(applied == "yes", TRUE, ifelse(applied == "no", FALSE, NA))

	var_raw <- trimws(as.character(r3$Variety))
	var_raw[var_raw %in% c("", "Do not know", "insyt_other")] <- NA_character_
	# "Wang data" is an inspection artifact, not a variety name
	var_raw[grepl("Wang data", var_raw, ignore.case=TRUE)] <- NA_character_
	var_raw <- gsub(",\\s*$", "", var_raw)
	var_raw[!nzchar(var_raw)] <- NA_character_
	vtype <- ifelse(grepl("hybrid", var_raw, ignore.case=TRUE), "hybrid",
		ifelse(grepl("Local/traditional", var_raw), "landrace", NA_character_))

	sow <- tolower(trimws(as.character(r3$How_sowcrp)))
	pmeth <- ifelse(grepl("line", sow), "line sowing",
		ifelse(grepl("random", sow), "dibbling", NA_character_))

	d_mz <- data.frame(
		Response = r3$Response,
		plot_id = trimws(r3$mainplot),
		crop = "maize",
		variety = var_raw,
		variety_type = vtype,
		fertilizer_used = fert_used,
		fertilizer_type = fert_type,
		herbicide_used = ifelse(tolower(trimws(r3$herbicide)) == "yes", TRUE,
			ifelse(tolower(trimws(r3$herbicide)) == "no", FALSE, NA)),
		insecticide_used = ifelse(tolower(trimws(r3$insecticide)) == "yes", TRUE,
			ifelse(tolower(trimws(r3$insecticide)) == "no", FALSE, NA)),
		planting_method = pmeth,
		area_maize_ac = as.numeric(r3$area_maize)
	)
	d_mz <- merge(d_mz, land_key, by=c("Response", "plot_id"), all.x=TRUE, sort=FALSE)
	d_mz$field_size <- ifelse(!is.na(d_mz$field_size), d_mz$field_size, d_mz$area_maize_ac * 0.404686)
	d_mz$area_maize_ac <- NULL

	d_harv <- data.frame(
		Response = r4$Response,
		plot_id = trimws(r4$Plt_farmn),
		harvest_kg = kg_from(r4$Qty_Valu, r4$Qty_harUnt)
	)
	d_mz <- merge(d_mz, d_harv, by=c("Response", "plot_id"), all.x=TRUE, sort=FALSE)
	d_mz$yield <- ifelse(!is.na(d_mz$field_size) & d_mz$field_size > 0 & !is.na(d_mz$harvest_kg),
		d_mz$harvest_kg / d_mz$field_size, NA_real_)
	d_mz$harvest_kg <- NULL
	d_mz$yield_part <- "grain"
	d_mz$yield_isfresh <- NA

	# --- d_oc: Other crops ---
	ocrop <- tolower(trimws(r5$Crop_type))
	ocrop[ocrop == "millet"] <- "pearl millet"
	ocrop[ocrop == "soybeans"] <- "soybean"
	ocrop[ocrop %in% c("beans", "bean")] <- "common bean"
	ocrop[grepl("bambara", ocrop)] <- "bambara groundnut"
	ocrop[ocrop == "cashew"] <- "cashew"
	ocrop[ocrop == "groundnut"] <- "groundnut"
	ocrop[ocrop == "cotton"] <- "cotton"
	ocrop[ocrop == "rice"] <- "rice"
	ocrop[ocrop == "sorghum"] <- "sorghum"
	ocrop[ocrop %in% c("", "na")] <- NA_character_

	d_oc <- data.frame(
		Response = r5$Response,
		plot_id = trimws(r5$Plt_farmn),
		crop = ocrop,
		field_size = acres_to_ha(r5$Area_Value, r5$Area_Unit),
		harvest_kg = kg_from(r5$Value_Yield, r5$Yield_Unit),
		variety = NA_character_,
		variety_type = NA_character_,
		fertilizer_used = NA,
		fertilizer_type = NA_character_,
		herbicide_used = NA,
		insecticide_used = NA,
		planting_method = NA_character_
	)
	d_oc <- merge(d_oc, land_key[, c("Response", "plot_id", "land_tenure")],
		by=c("Response", "plot_id"), all.x=TRUE, sort=FALSE)
	d_oc$yield <- ifelse(!is.na(d_oc$field_size) & d_oc$field_size > 0 & !is.na(d_oc$harvest_kg),
		d_oc$harvest_kg / d_oc$field_size, NA_real_)
	d_oc$harvest_kg <- NULL
	d_oc$yield_part <- ifelse(d_oc$crop %in% c("pearl millet", "rice", "sorghum"), "grain",
		ifelse(d_oc$crop %in% c("soybean", "common bean", "bambara groundnut", "cashew", "groundnut"), "seed",
		ifelse(d_oc$crop == "cotton", "lint", NA_character_)))
	d_oc$yield_isfresh <- NA
	d_oc <- d_oc[!is.na(d_oc$crop), ]

	# --- Assemble final d ---
	common <- intersect(names(d_mz), names(d_oc))
	d <- rbind(d_mz[, common], d_oc[, common])
	d$hhid <- as.character(d$Response)
	d <- merge(d, d_hh[, setdiff(names(d_hh), "hhid")], by="Response", all.x=TRUE, sort=FALSE)
	d$Response <- NULL
	d <- d[!is.na(d$crop) & !is.na(d$hhid), ]
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$record_id <- seq_len(nrow(d))
	d$trial_id <- paste0(d$hhid, "_", d$plot_id, "_", d$crop)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

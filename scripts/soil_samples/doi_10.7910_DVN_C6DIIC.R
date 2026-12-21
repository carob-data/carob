# R script for "carob"
# license: GPL (>=3)

## NOTES
# All 635 wet-chemistry soil samples (533 topsoil 0-20 cm, 102 subsoil 20-50 cm) collected across 12 AfSIS Phase 1
#   diagnostic trial sentinel sites in 5 countries (Kenya, Malawi, Mali, Nigeria, Tanzania; Kihara et al. 2016,
#   doi:10.1016/j.agee.2016.05.012).
# Field GPS coordinates are joined from 02. DiagnosticTrials_2009-2012_SSA_Yld.xlsx (same DOI) by unique FieldID;
#   samples without matching/valid field coordinates (including Ibi, Kasungu, Pampaida, and extra sampled fields)
#   receive sentinel-site centroids with geo_from_source = FALSE.
# Preserves FieldID in trial_id and ICRAF SSN in sample_id so Tier 2 collections can join directly to the
#   matching AfSIS agronomy trials.

## ISSUES
# Total_Nitrogen at Kandara (0.94-4.72%, impossible soil C:N ~1.5 vs Acidified_N 0.35-0.71%) is corrupted
#   upstream and set to NA.
# 26 samples (mostly Finkolo/Kontela/etc.) have NA for Mehlich-3 chemistry; 7 samples have m3.P > 200 mg/kg
#   (kept as reported).
# Negative PSI values (down to -15.9) are kept as reported.

## NOT PROCESSED
# ExBas: redundant sum of ExNa + ExCa + ExMg + ExK (max difference 5e-9).
# Acidified_N: retained Acidified_Carbon as soil_SOC and Total_Nitrogen as soil_N_total.

carob_script <- function(path) {

"
Omission trials conducted in 5 countries under AfSIS Phase 1 under CIAT
"

	uri <- "doi:10.7910/DVN/C6DIIC"
	group <- "soil_samples"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=5,
		data_organization = "CIAT",
		publication = "doi:10.1016/j.agee.2016.05.012",
		project = "AfSIS",
		data_type = "experiment",
		treatment_vars = "none",
		response_vars = "none",
		related_to = "agronomy:doi_10.7910_DVN_C6DIIC;agronomy:doi_10.25502_20180814_0923_HJ;agronomy:doi_10.25502_20180814_1135_HJ;agronomy:doi_10.25502_20180814_1154_HJ;agronomy:doi_10.25502_20180814_1219_HJ;agronomy:doi_10.25502_20180814_1355_HJ;agronomy:doi_10.25502_20180814_1415_HJ;agronomy:doi_10.25502_20180814_1446_HJ;agronomy:doi_10.25502_20180814_1514_HJ;agronomy:doi_10.25502_20180814_1554_HJ",
		carob_contributor = "Andrew Sila",
		carob_date = "2024-05-14"
	)

	f1 <- ff[basename(ff) == "03. DiagnosticTrials_2009-2012_SSA_Wetchem.csv"]
	f2 <- ff[basename(ff) == "02. DiagnosticTrials_2009-2012_SSA_Yld.xlsx"]
	r1 <- read.csv(f1, na.strings=c("", "NA"))
	r2 <- carobiner::read.excel(f2, col_types="text")

	# Unique field coordinates from companion yield file (avoid many-to-one merge fan-out)
	r2_geo <- data.frame(
		FieldID = trimws(r2$FieldID),
		Flat = as.numeric(r2$Flat),
		Flong = as.numeric(r2$Flong)
	)
	r2_geo$Flat[r2_geo$Flat == 0] <- NA
	r2_geo$Flong[r2_geo$Flong == 0] <- NA
	r2_geo <- r2_geo[!is.na(r2_geo$FieldID) & !is.na(r2_geo$Flat) & !is.na(r2_geo$Flong), ]
	r2_geo <- aggregate(cbind(Flat, Flong) ~ FieldID, data=r2_geo, FUN=mean)

	r <- merge(r1, r2_geo, by="FieldID", all.x=TRUE, sort=FALSE)

	# Standardize sample year (10LR / 10SR -> 2010)
	syr <- trimws(as.character(r$Year))
	syr[syr %in% c("10LR", "10SR")] <- "2010"
	syr[!grepl("^[0-9]{4}$", syr)] <- NA_character_

	is_top <- grepl("top", r$Type, ignore.case=TRUE)
	is_sub <- grepl("sub", r$Type, ignore.case=TRUE)

	d <- data.frame(
		sample_id = trimws(r$SSN),
		trial_id = trimws(r$FieldID),
		country = trimws(r$Country),
		location = trimws(r$Site),
		soil_sample_date = syr,
		depth_top = ifelse(is_top, 0, ifelse(is_sub, 20, NA_real_)),
		depth_bottom = ifelse(is_top, 20, ifelse(is_sub, 50, NA_real_)),
		longitude = r$Flong,
		latitude = r$Flat,
		soil_pH = r$pH,
		soil_EC = r$m3.ECS / 1000,
		soil_Al = r$m3.Al,
		soil_B = r$m3.B,
		soil_Ca = r$m3.Ca,
		soil_Cu = r$m3.Cu,
		soil_Fe = r$m3.Fe,
		soil_K = r$m3.K,
		soil_Mg = r$m3.Mg,
		soil_Mn = r$m3.Mn,
		soil_Na = r$m3.Na,
		soil_P = r$m3.P,
		soil_S = r$m3.S,
		soil_Zn = r$m3.Zn,
		soil_ex_acidity = r$m3.Hp,
		soil_PSI = r$PSI,
		soil_Na_exch = r$ExNa,
		soil_Ca_exch = r$ExCa,
		soil_Mg_exch = r$ExMg,
		soil_K_exch = r$ExK,
		soil_clay = r$psa.c4clay,
		soil_silt = r$psa.c4silt,
		soil_sand = r$psa.c4sand,
		soil_C_total = r$Total_Carbon,
		soil_SOC = r$Acidified_Carbon,
		# Kandara Total_Nitrogen (0.94-4.72%) is corrupted upstream; set to NA
		soil_N_total = ifelse(r$Site == "Kandara", NA_real_, r$Total_Nitrogen * 10000)
	)
	d$is_survey <- FALSE
	d$on_farm <- TRUE

	# Fix Finkolo invalid coordinates (positive longitude / swapped) and missing coords using site centroids
	geo <- data.frame(
		location = c("Finkolo", "Ibi", "Kandara", "Kasungu", "Kiberashi", "Koloko",
		             "Kontela", "Mbinga", "Nkhata Bay", "Pampaida", "Sidindi", "Thuchila"),
		lon_c = c(-5.511, 9.750, 37.025, 33.472, 37.443, -6.280,
		          -11.005, 34.996, 34.230, 8.120, 34.389, 35.355),
		lat_c = c(11.229, 8.180, -0.882, -12.992, -5.375, 12.470,
		          14.770, -10.935, -11.608, 11.330, 0.154, -15.888)
	)
	d <- merge(d, geo, by="location", all.x=TRUE, sort=FALSE)
	bad_geo <- is.na(d$latitude) | is.na(d$longitude) |
	           (d$location == "Finkolo" & (d$longitude > 0 | d$latitude < 0))
	d$geo_from_source <- !bad_geo
	d$longitude[bad_geo] <- d$lon_c[bad_geo]
	d$latitude[bad_geo] <- d$lat_c[bad_geo]
	d$lon_c <- d$lat_c <- NULL

	soilmeta <- data.frame(
		variable = "soil_P",
		method = "Mehlich3"
	)

	carobiner::write_files(path, meta, d, var_meta=soilmeta)
}

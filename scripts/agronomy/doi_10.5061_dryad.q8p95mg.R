# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Title: Bean yield and economic response to fertilizer in eastern and southern Africa

Description: Bean (Phaseolus vulgaris L.) is important in sub-Saharan Africa for human dietary protein. Low yields are attributed to biotic and abiotic constraints including inadequate nutrient availability. Research was conducted to determine nutrient response functions for bean production areas of Kenya, Mozambique, Rwanda, Tanzania, and Zambia."

notes <- "
	Verified GrainYld is in Mg/ha across all five country sheets (Kenya 0-2.56, Mozambique 0.48-2.38, Rwanda 0.22-8.54, Tanzania 0.73-4.13, Zambia 0.12-2.13) and converted to kg/ha (* 1000).
	Included the Kenya sheet (d0, 324 rows) with approximate coordinates for Njoro, Kisii, Kandara, Eldoret, Kitale, and Oyani.
	Removed duplicate Mareba and Sake rows from the geo lookup table (which previously duplicated those records on merge).
	Not reported in source: harvest_date, on_farm, yield_moisture.
	Not processed: Figures and Readme sheets (no trial data).
"

	uri <- "doi:10.5061/dryad.q8p95mg"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=NA,
		publication="doi:10.1007/s10705-018-9915-9",
		project="Optimizing Fertilizer Use in Africa",
		data_organization="NARL;RAB;KALRO;TARI;ZARI;IIAM;UNL",
		carob_contributor="Rachel Mukami",
		carob_effort=NA,
		carob_date="2023-07-06",
		data_type="experiment",
		response_vars="yield",
		treatment_vars="N_fertilizer;P_fertilizer;K_fertilizer"
	)

	f <- ff[basename(ff) == "ESA Bean Nutrient Response Dataset.xlsx"]

	### Kenya
	r0 <- carobiner::read.excel(f, sheet=1)
	r0$Yr[r0$Yr == "2015b"] <- "2015"

	d0 <- data.frame(
		country="Kenya",
		adm1=NA_character_,
		adm2=NA_character_,
		location=carobiner::fix_name(r0$S, "title"),
		planting_date=as.character(r0$Yr),
		trial_id=paste0("KE_", r0$S, "_", r0$Yr),
		variety=NA_character_,
		N_fertilizer=r0$Nrate,
		P_fertilizer=r0$Prate,
		K_fertilizer=r0$Krate,
		treatment=as.character(r0$Trtcode),
		rep=r0$Rep,
		yield=r0$GrainYld
	)

	### Mozambique
	r1 <- carobiner::read.excel(f, sheet=2)
	d1 <- data.frame(
		country="Mozambique",
		adm1=NA_character_,
		adm2=NA_character_,
		location=r1$District,
		planting_date=as.character(r1$Y),
		trial_id=paste0("MZ_", r1$District, "_", r1$Y),
		variety=as.character(r1$v),
		N_fertilizer=r1$n,
		P_fertilizer=r1$p,
		K_fertilizer=r1$k,
		treatment=paste0(r1$n, "N", r1$p, "P", r1$k, "K", "v", r1$v, "d", r1$Diagnostic),
		rep=r1$Rep,
		yield=r1$GrainYld
	)

	### Rwanda
	r2 <- carobiner::read.excel(f, sheet=3)
	r2$Prov[r2$Tr %in% c("E_Ngoma_Sake_15A", "E_Busegerwa_Mareba_15A")] <- "E"

	d2 <- data.frame(
		country="Rwanda",
		adm1=ifelse(r2$Prov == "N", "Amajyaruguru",
			ifelse(r2$Prov == "E", "Iburasirazuba", "Amajyepfo")),
		planting_date=as.character(ifelse(grepl("14", r2$Tr), 2014, 2015)),
		trial_id=paste0("RW_", r2$Tr),
		variety=ifelse(r2$BT == "CL", "MAC44", "RWR2245"),
		N_fertilizer=r2$N,
		P_fertilizer=r2$P,
		K_fertilizer=r2$K,
		treatment=as.character(r2$Treatment),
		rep=r2$Rep,
		yield=r2$GrainYld
	)

	loc <- gsub("^E|^S|^N|A$|B$", "", r2$Tr, TRUE)
	loc <- gsub("_", "XXX", loc)
	loc <- gsub("[^[[:alpha:]]", "", loc)
	loc <- trimws(gsub("XXX", " ", loc))
	loc <- gsub("Nyagat", "Nyagat ", loc, TRUE)
	loc <- gsub("Nyagat ara", "Nyagatara", loc, TRUE)
	loc <- gsub("BURERA", "Burera ", loc)
	loc <- gsub("BUGESE", "Bugese ", loc, TRUE)
	loc <- gsub("Nyanza", "Nyanza ", loc, TRUE)
	loc <- gsub("Huye", "Huye ", loc)
	loc <- gsub("NGOMA", "Ngoma ", loc)
	loc <- gsub("KIREHE", "Kirehe ", loc)
	loc <- carobiner::fix_name(gsub("  ", " ", loc), "title")
	loc <- gsub("Burera Rwerer", "Burera Rwerere", loc)
	loc <- gsub("Huye Statio", "Huye Station", loc)
	loc <- do.call(rbind, strsplit(loc, " "))
	d2$adm2 <- loc[, 1]
	d2$location <- loc[, 2]

	### Tanzania
	r3 <- carobiner::read.excel(f, sheet=4)
	r3$S[r3$S %in% c("Kar", "Kar2")] <- "Karangai"
	r3$Diagnostic[is.na(r3$Diagnostic)] <- 0

	d3 <- data.frame(
		country="Tanzania",
		adm1=NA_character_,
		adm2=NA_character_,
		location=r3$S,
		planting_date=as.character(r3$Yr),
		trial_id=paste0("TZ_", r3$S, r3$Yr),
		variety=NA_character_,
		N_fertilizer=r3$n,
		P_fertilizer=r3$p,
		K_fertilizer=r3$k,
		treatment=paste0(r3$n, "N", r3$p, "P", r3$k, "K", "diag", r3$Diagnostic),
		rep=r3$Rep,
		yield=r3$GrainYld
	)

	### Zambia
	r4 <- carobiner::read.excel(f, sheet=5)
	r4$Diagnostic[is.na(r4$Diagnostic)] <- 0

	d4 <- data.frame(
		country="Zambia",
		adm1=NA_character_,
		adm2=NA_character_,
		location=r4$S,
		planting_date=as.character(r4$Yr),
		trial_id=paste0("ZM_", r4$S, "_", r4$Yr),
		variety=NA_character_,
		N_fertilizer=r4$N,
		P_fertilizer=r4$P,
		K_fertilizer=r4$K,
		treatment=paste0(r4$N, "N", r4$P, "P", r4$K, "K", "diag", r4$Diagnostic),
		rep=r4$R,
		yield=r4$GrainYld
	)
	d4$location[d4$location == "Mt.Makulu"] <- "Mt. Makulu"

	z <- rbind(d0, d1, d2, d3, d4)
	z$rep <- as.integer(z$rep)
	z$crop <- "common bean"
	z$inoculated <- FALSE
	z$yield_part <- "seed"
	z$irrigated <- FALSE
	z$variety_type <- ifelse(z$variety %in% c("RWR2245", "GLP2"), "bush bean",
		ifelse(z$variety == "MAC44", "climbing bean", NA_character_))
	z$yield <- z$yield * 1000 # Mg/ha -> kg/ha

	geo <- data.frame(
		country=c(
			rep("Kenya", 6),
			"Mozambique",
			rep("Tanzania", 3),
			rep("Zambia", 6),
			rep("Rwanda", 22)
		),
		location=c(
			"Njoro", "Kisii", "Kandara", "Eldoret", "Kitale", "Oyani",
			"Gurue",
			"Selian", "Karangai", "Uyole",
			"Mt. Makulu", "Kasama", "Mufulira", "Msekera", "Mt Makulu", "Mochipapa",
			"Justin", "Katabagemu", "Mareba", "Mbazi", "Mukama", "Musenyi", "Mushikiri",
			"Rubona", "Rugazi", "Rukira", "Rusatira", "Rwabicuma", "Rwerere", "Sake",
			"Station", "Mushirkiri", "Rwereree", "Twagir", "Ufitub", "Hakizi", "Kataba", "Museny"
		),
		longitude=c(
			35.9433, 34.7667, 37.0000, 35.2698, 35.0062, 34.4833,
			36.9410,
			36.6496, 36.8836, 33.5279,
			28.2608, 31.1877, 28.1922, 32.5404, 28.2619, 27.0667,
			29.0895, 30.3139, 30.0567, 29.7309, 30.1710, 30.0209, 30.6852,
			30.3960, 29.4802, 30.6201, 29.7761, 29.6990, 29.8774, 30.4071,
			30.0650, 30.7104, 29.8266, 29.7088, 30.4572, 30.3167, 30.3167, 29.6370
		),
		latitude=c(
			-0.3333, -0.6817, -0.9000, 0.5143, 1.0157, -0.8333,
			-15.4545,
			-3.3255, -3.5229, -8.9172,
			-15.5443, -10.2045, -12.5441, -13.6210, -15.5450, -16.8333,
			-2.5771, -1.4766, -2.2628, -2.5486, -1.4713, -2.1789, -2.1889,
			-2.0394, -2.3864, -2.1611, -2.4320, -2.3592, -1.5117, -2.2247,
			-1.9301, -2.2337, -1.4662, -2.5246, -2.1829, -1.3000, -1.3000, -1.5305
		),
		geo_from_source=FALSE
	)

	d <- merge(z, geo, by=c("country", "location"), all.x=TRUE)
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, notes=notes)
}

# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# none

carob_script <- function(path) {

"
Exploitations cotonnières et pratiques culturales dans quatre villages de la zone CMDT au Mali, campagne 1997-98

Données issues du suivi de 55 exploitations dans quatre villages pour cerner leurs caractéristiques structurelles et connaître les opérations culturales réalisées dans toutes les parcelles des exploitations, soit une dizaine en moyenne, portant du coton et les cultures venant en rotation. Les informations collectées ont correspondu aux dates et aux modes de réalisation des opérations, aux quantités d'intrants utilisées et aux productions obtenues
"

	issues <- "
	Eight January harvest dates and one May ploughing date had 1-year typos (1997/1996); corrected to 1998/1997.
	Nutrient grades of CMDT cotton and cereal compound fertilizers are unstated; N/P/K left NA when compound NPK used.
	55 harvest and 51 emergence plant density values recorded as 0 on yielding plots treated as missing (NA).
	16 intercropped plots split into two rows sharing plot_id; second crop has NA yield.
	25 plots have no reported yield and 12 lack Surface; kept as NA (one completely empty row BE22 dropped).
	Village coordinates are approximate (GeoNames); verify against local maps.
	"

	notes <- "
	545 cultivated plots across 55 farms in four Sikasso villages, Mali (1997-98 season).
	Farm structure (farmland, hh_size, hh_elders) merged from ML_97_Struc.xlsx on hhid.
	fertilizer_amount computed from plot-level urea and compound NPK quantities divided by Surface; FM columns omitted.
	Repeated weed severity ratings (0-10, 8 times) and emergence/harvest plant densities stored in long.
	Previous crops 1992-1996 mapped to previous_crop (1996) and crop_rotation; jachère mapped to none.
	Not processed: ML_97_Struc.xlsx: farm equipment counts, cattle/donkey counts, active workers, children <14, farm-level mean yields, total farm manure.
	Not processed: ML_97_parcelles.xlsx: herbicide and insecticide product volume (litres, no a.i. concentration), manure transport units, thinning/resowing dates, CMDT typology.
	"

	uri <- "doi:10.18167/DVN1/PKCW2S"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD; IER",
		publication = "https://agritrop.cirad.fr/477369/; https://agritrop.cirad.fr/263812/",
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 75,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "ML_97_parcelles.xlsx"]
	f2 <- ff[basename(ff) == "ML_97_Struc.xlsx"]

	# r1: plot-level crops, management, dates, inputs, yields, densities, and weed scores
	r1 <- carobiner::read.excel(f1, sheet="BaseParcel", fix_names=TRUE)
	# r2: farm-level structural characteristics (55 households)
	r2 <- carobiner::read.excel(f2, sheet="baseStruc", fix_names=TRUE)

	# Drop completely empty plot row BE22 (no crop, no area, no yield, no management)
	keep <- !is.na(r1$Culture)
	r1k <- r1[keep, ]

	crop_map <- c(
		coton = "cotton", riz = "rice", sorgho = "sorghum", "maïs" = "maize",
		mais = "maize", "niébé" = "cowpea", mil = "millet", voandzou = "bambara groundnut",
		arachide = "groundnut", patate = "sweetpotato", igname = "yam",
		sesame = "sesame", "sésame" = "sesame", "pois de terre" = "bambara groundnut",
		pois = "bambara groundnut", "pastèques" = "watermelon", "pastèque" = "watermelon",
		fonio = "fonio", haricot = "common bean", "jachère" = "none",
		piment = "chili pepper", aubergine = "eggplant", gombo = "okra"
	)
	part_map <- c(
		cotton = "seed", rice = "grain", sorghum = "grain", maize = "grain",
		cowpea = "seed", millet = "grain", "bambara groundnut" = "seed",
		groundnut = "seed", sweetpotato = "roots", yam = "tubers",
		sesame = "seed", watermelon = "fruit", fonio = "seed", "common bean" = "seed"
	)
	map_crop_str <- function(x) {
		vapply(as.character(x), function(s) {
			if (is.na(s) || !nzchar(trimws(s))) return(NA_character_)
			parts <- unlist(strsplit(tolower(trimws(s)), "[/-]"))
			mapped <- unname(crop_map[trimws(parts)])
			paste(mapped, collapse="_")
		}, character(1), USE.NAMES=FALSE)
	}

	crop1 <- unname(crop_map[tolower(trimws(as.character(r1k$Culture)))])
	crop2 <- unname(crop_map[tolower(trimws(as.character(r1k$Culture.2)))])
	has_c2 <- !is.na(crop2)

	# Fix verifiable 1-year date typos: 1997-01-* harvests belong to Jan 1998; 1996-05-01 labour belongs to May 1997
	sow1 <- as.Date(r1k$Date.semis.1.10, tz="UTC")
	em1 <- as.Date(r1k$Date.levée.1, tz="UTC")
	har1 <- as.Date(r1k$Date.récolte.1.culture.1, tz="UTC")
	har1_chr <- as.character(har1)
	bad_h <- !is.na(har1) & !is.na(sow1) & har1 < sow1
	har1_chr[bad_h] <- sub("^1997-", "1998-", har1_chr[bad_h])

	lab_dt <- as.Date(r1k$Date.labour, tz="UTC")
	lab_chr <- as.character(lab_dt)
	lab_chr[!is.na(lab_dt) & lab_dt < as.Date("1997-01-01")] <- sub("^1996-", "1997-", lab_chr[!is.na(lab_dt) & lab_dt < as.Date("1997-01-01")])

	# Land preparation method and traction
	tl <- tolower(trimws(as.character(r1k$Type.labour)))
	tb <- tolower(trimws(as.character(r1k$Type.billonage)))
	lp_method <- ifelse(tl == "aucun", "none",
		ifelse(tl == "buttes", "raised beds",
		ifelse(tl == "attelé", "ploughing",
		ifelse(tl == "manuel", "hoeing", NA_character_))))
	lp_method[!is.na(tb) & tb %in% c("attelé", "manuel")] <- ifelse(
		is.na(lp_method[!is.na(tb) & tb %in% c("attelé", "manuel")]) | lp_method[!is.na(tb) & tb %in% c("attelé", "manuel")] == "none",
		"ridge tillage",
		paste(lp_method[!is.na(tb) & tb %in% c("attelé", "manuel")], "ridge tillage", sep="; ")
	)
	lp_traction <- ifelse(tl == "aucun", "none",
		ifelse(tl == "attelé", "animal",
		ifelse(tl %in% c("manuel", "buttes"), "manual", NA_character_)))

	pm_map <- c("manuel" = "manual", "attelé" = "mechanized", "volée" = "broadcasting")
	pm1 <- unname(pm_map[tolower(trimws(as.character(r1k$Mode.semis.1)))])
	pm2 <- unname(pm_map[tolower(trimws(as.character(r1k$Mode.semis.2)))])

	# Inorganic fertilizer quantities (kg/plot) divided by plot Surface (ha)
	surf <- as.numeric(r1k$Surface)
	qcc <- as.numeric(r1k$Quantité.com.coton)
	qcer <- as.numeric(r1k$Quantité.com.céréale)
	qur <- as.numeric(r1k$Quantité.urée)
	has_cc <- !is.na(qcc) & qcc > 0
	has_cer <- !is.na(qcer) & qcer > 0
	has_ur <- !is.na(qur) & qur > 0
	has_npk <- has_cc | has_cer
	fert_used <- has_npk | has_ur
	fert_tot_plot <- ifelse(is.na(qcc), 0, qcc) + ifelse(is.na(qcer), 0, qcer) + ifelse(is.na(qur), 0, qur)
	fert_amt <- ifelse(fert_tot_plot == 0, 0, ifelse(!is.na(surf) & surf > 0, fert_tot_plot / surf, NA_real_))
	fert_type <- ifelse(!fert_used, "none",
		ifelse(has_npk & has_ur, "NPK; urea",
		ifelse(has_npk, "NPK", "urea")))
	# Elemental N, P, K known only when no ungraded compound NPK was applied (urea = 46% N)
	N_fert <- ifelse(!fert_used, 0, ifelse(!has_npk & has_ur & !is.na(surf) & surf > 0, qur * 0.46 / surf, NA_real_))
	P_fert <- ifelse(!has_npk, 0, NA_real_)
	K_fert <- ifelse(!has_npk, 0, NA_real_)

	# Join multi-date operation columns with "; "
	join_dates <- function(df, cols) {
		m <- lapply(cols, function(col) as.character(as.Date(df[[col]], tz="UTC")))
		apply(do.call(cbind, m), 1, function(row) {
			u <- unique(stats::na.omit(row))
			if (length(u)) paste(sort(u), collapse="; ") else NA_character_
		})
	}
	fert_dates <- join_dates(r1k, c("Date.ép.CC", "Date.épandage.49", "Date.ép.Uré"))
	weed_dates <- join_dates(r1k, c("Date.sar.1", "Date.sar.2", "Date.sar.3", "Date.sar.4"))
	ins_dates <- join_dates(r1k, c("Date.trait.1", "Date.trait.2", "Date.trait.3", "Date.trait.4", "Date.trait.5", "Date.trait.6"))

	wm_map <- c("manuel" = "manual", "attelé" = "animal traction")
	wm_cols <- c("Mode.sar.1", "Mode.sar.2", "Mode.sar.3", "Mode.sar.4")
	weed_method <- apply(do.call(cbind, lapply(wm_cols, function(col) unname(wm_map[tolower(trimws(as.character(r1k[[col]])))]))), 1, function(row) {
		u <- unique(stats::na.omit(row))
		if (length(u)) paste(u, collapse="; ") else NA_character_
	})

	# Previous crop (1996) and crop rotation (1992 to 1997)
	p92 <- map_crop_str(r1k$Précédent.92)
	p93 <- map_crop_str(r1k$Précédent.93)
	p94 <- map_crop_str(r1k$Précédent.94)
	p95 <- map_crop_str(r1k$Précédent.95)
	p96 <- map_crop_str(r1k$Précédent.96)
	c97 <- ifelse(has_c2, paste(crop1, crop2, sep="_"), crop1)
	rot <- apply(cbind(p92, p93, p94, p95, p96, c97), 1, function(row) {
		u <- stats::na.omit(row)
		if (length(u) > 1) paste(u, collapse=";") else NA_character_
	})

	# Harvest plant density (0 on yielding plots is a missing sentinel)
	pd_harv <- as.numeric(r1k$Densité.récolte.82)
	pd_harv[!is.na(pd_harv) & pd_harv == 0] <- NA_real_
	pd_emer <- as.numeric(r1k$Desité.levée)
	pd_emer[!is.na(pd_emer) & pd_emer == 0] <- NA_real_

	om <- as.numeric(r1k$F.O)
	herb <- as.integer(r1k$Herbicidage)
	ins_n <- as.integer(r1k$Nombre.traitements)
	weed_n <- as.integer(r1k$Nombre.sarclage.11)

	d1a <- data.frame(
		trial_id = trimws(as.character(r1k$Clé.parcelle)),
		plot_id = trimws(as.character(r1k$Clé.parcelle)),
		hhid = trimws(as.character(r1k$Exploitation)),
		country = "Mali",
		adm1 = "Sikasso",
		adm2 = "Sikasso",
		location = trimws(as.character(r1k$Village)),
		crop = crop1,
		intercropped = has_c2,
		intercrops = ifelse(has_c2, crop2, "none"),
		yield = as.numeric(r1k$Rendement.ha),
		yield_part = unname(part_map[crop1]),
		field_size = surf,
		soil_type = trimws(as.character(r1k$type.sol)),
		previous_crop = p96,
		crop_rotation = rot,
		land_prep_date = lab_chr,
		land_prep_method = lp_method,
		land_prep_traction = lp_traction,
		planting_date = as.character(sow1),
		planting_method = pm1,
		emergence_date = as.character(em1),
		harvest_date = har1_chr,
		fertilizer_used = fert_used,
		fertilizer_type = fert_type,
		fertilizer_amount = fert_amt,
		fertilizer_date = fert_dates,
		N_fertilizer = N_fert,
		P_fertilizer = P_fert,
		K_fertilizer = K_fert,
		OM_used = ifelse(is.na(om), NA, om > 0),
		OM_amount = om,
		OM_type = ifelse(is.na(om), NA_character_, ifelse(om > 0, "farmyard manure", "none")),
		herbicide_used = ifelse(is.na(herb), NA, herb == 1L),
		herbicide_dates = as.character(as.Date(r1k$Date.herbicidage, tz="UTC")),
		insecticide_used = ifelse(is.na(ins_n), NA, ins_n > 0L),
		insecticide_times = ins_n,
		insecticide_dates = ins_dates,
		weeding_done = ifelse(is.na(weed_n), NA, weed_n > 0L),
		weeding_times = weed_n,
		weeding_dates = weed_dates,
		weeding_method = weed_method,
		date = "1997",
		survey_year = 1997L,
		on_farm = TRUE,
		is_survey = TRUE,
		geo_from_source = FALSE
	)

	# Split intercrop component 2 rows (sharing plot_id, swapping crop/intercrops, NA yield)
	d1b <- d1a[has_c2, ]
	d1b$trial_id <- paste0(d1b$plot_id, "_2")
	d1b$crop <- crop2[has_c2]
	d1b$intercrops <- crop1[has_c2]
	d1b$yield <- NA_real_
	d1b$yield_part <- unname(part_map[d1b$crop])
	d1b$planting_date <- as.character(as.Date(r1k$Date.semis.2[has_c2], tz="UTC"))
	d1b$planting_method <- pm2[has_c2]
	d1b$emergence_date <- as.character(as.Date(r1k$Date.levée.2[has_c2], tz="UTC"))
	d1b$harvest_date <- NA_character_

	d1 <- rbind(d1a, d1b)
	d1$record_id <- seq_len(nrow(d1))

	# d2: farm-level area and household counts from ML_97_Struc.xlsx
	d2 <- data.frame(
		hhid = trimws(as.character(r2$Exploitation)),
		farmland = as.numeric(r2$Surface.total),
		hh_size = as.numeric(r2$Population),
		hh_elders = as.numeric(r2$Nombres.ascendants)
	)

	# dlong: repeated weed severity ratings (0-10 across 8 periods) and emergence/harvest plant density (linked via record_id of main crop rows 1..nrow(d1a))
	rid_main <- seq_len(nrow(d1a))
	wblocks <- lapply(1:8, function(k) {
		col <- paste0("Note.enherbement.", k)
		v <- as.character(as.integer(r1k[[col]]))
		ok <- !is.na(v)
		data.frame(
			record_id = rid_main[ok],
			order = as.integer(k),
			growth_stage = NA_character_,
			weed_severity = v[ok],
			severity_scale = "0-10",
			plant_density = NA_real_
		)
	})
	dlong_w <- do.call(rbind, wblocks)
	ok_em <- !is.na(pd_emer)
	ok_ha <- !is.na(pd_harv)
	dlong_p <- rbind(
		data.frame(record_id=rid_main[ok_em], order=NA_integer_, growth_stage="emergence", weed_severity=NA_character_, severity_scale=NA_character_, plant_density=pd_emer[ok_em]),
		data.frame(record_id=rid_main[ok_ha], order=NA_integer_, growth_stage="harvest", weed_severity=NA_character_, severity_scale=NA_character_, plant_density=pd_harv[ok_ha])
	)
	dlong <- rbind(dlong_w, dlong_p)

	# Approximate village coordinates in Sikasso cercle, Mali (verified inside GADM 4.1 adm3)
	geo <- data.frame(
		location = c("Dampéla", "Danderesso", "Kodougouni", "Nténa"),
		adm3 = c("Klela", "Sikasso", "Klela", "Klela"),
		latitude = c(11.517, 11.462, 11.500, 11.583),
		longitude = c(-5.683, -5.774, -5.850, -5.733),
		geo_uncertainty = 5000,
		geo_source = "GeoNames approximate village coordinates"
	)

	# Assemble final d
	d <- merge(d1, d2, by="hhid", all.x=TRUE, sort=FALSE)
	d <- merge(d, geo, by="location", all.x=TRUE, sort=FALSE)
	d <- d[order(d$record_id), ]

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}

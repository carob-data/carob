# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Maize, Migration and Gender Dynamics in Nepal

The gender dimension of the maize-based farming system is extremely important. The phenomenon of male out-migration has greatly impacted the dynamics of agricultural labor, leading to more complex gender roles and relationships within households. This research aims to fill this knowledge gap by examining the gendered relationship between maize producers and labor out-migration in Nepal's three agro-ecological regions, namely the mountain, hill, and terai areas.
"

	issues <- "
	Extreme yield (up to 442,269 kg/ha) and N_fertilizer (up to 4,747 kg/ha) occur on 6 rows with tiny PlanArea_Maize* (0.0004-0.0034 ha); kept as reported.
	86 duplicate Form_ID values belong to distinct households; disambiguated with make.unique().
	Seven Interview_Date entries outside Sep-Nov 2020 (2000-2021 tablet clock errors) were set to NA.
	Source GPS columns are blank; rural municipality centroids assigned (geo_from_source = FALSE).
	"

	notes <- "
	Household maize survey across three rural municipalities in Nepal (Gandaki, Panchpokhari Thangpal, Ichchhyakamana) conducted Sep-Nov 2020.
	Per Codebook row 144, all MaizeProd_* values are already converted to quintals (100 kg) regardless of original local unit; yield = production * 100 / area.
	Four recall seasons included: BS 2077 (2020), BS 2076 (2019), BS 2075 (2018), and BS 2072 (2015); 2020 inputs and varieties attached only to 2020 rows.
	Elemental fertilizer rates computed from whole-field kg / PlanArea_Maize2077 using standard grades (urea 46% N; DAP 18% N, 20.1% P; potash 49.8% K).
	Admin hierarchy follows GADM 4.1 Nepal (adm1=Development Region, adm2=Zone, adm3=District, location=Palika); livestock herd counts stored in long format.
	Not processed: Migration, remittance, COVID-19 lockdown, gender decision-making, labor-hour breakdown, housing materials, food security, and perception modules.
	Not processed: Winter maize flag, maize products sold flags (no quantities/prices), and bio-pesticide product names (column empty).
	"

	uri <- "hdl:11529/10549020"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 60,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "CRP_Maize_NEPAL_HH_DATA_Excel.xlsx"]

	# Household maize, migration, and gender survey (1053 households across 3 rural municipalities)
	r <- carobiner::read.excel(f, sheet="CRPmaize_Data_Nepal", col_types="text", na=c("", "NA", "-"))

	# GADM 4.1 Nepal hierarchy and approximate rural municipality centroids/radii
	geo <- data.frame(
		palika_code = c("1", "2", "3"),
		adm1 = c("West", "Central", "Central"),
		adm2 = c("Gandaki", "Bagmati", "Narayani"),
		adm3 = c("Gorkha", "Sindhupalchok", "Chitawan"),
		location = c("Gandaki", "Panchpokhari Thangpal", "Ichchhyakamana"),
		longitude = c(84.725, 85.643, 84.648),
		latitude = c(27.848, 27.968, 27.835),
		geo_uncertainty = c(10000, 15000, 12000),
		geo_source = "municipality centroid verified against GADM 4.1"
	)

	marital_map <- c("1"="unmarried", "2"="married", "3"="widowed", "4"="separated", "5"="divorced")
	owner_map <- c("1"="men", "2"="women", "3"="both")

	idate <- trimws(as.character(r$Interview_Date))
	# Seven dates outside Sep-Nov 2020 (2000, 2015, 2016, 2019, 2021) are tablet clock errors
	idate[idate < "2020-09-01" | idate > "2020-12-31"] <- NA_character_

	dh <- data.frame(
		hhid = make.unique(trimws(as.character(r$Form_ID))),
		palika_code = trimws(as.character(r$Palika)),
		country = "Nepal",
		survey_year = 2020L,
		interview_date = idate,
		is_head = as.character(r$HH_Head_Yn) == "1",
		age = as.numeric(r$Resp_Age),
		sex = ifelse(as.character(r$Resp_Sex) == "1", "male",
			ifelse(as.character(r$Resp_Sex) == "2", "female", NA_character_)),
		civil_status = unname(marital_map[trimws(as.character(r$Resp_Marital))]),
		education_years = as.numeric(r$Resp_Education),
		hh_size = as.numeric(r$Tot_FamMem_Num),
		hh_child_5 = as.numeric(r$Less5_Mem_Num),
		hh_child_18 = as.numeric(r$Children_Less18_Num),
		cropland = as.numeric(r$Cultivable_Khetland) + as.numeric(r$Cultivable_Bariland),
		cropland_used = as.numeric(r$Cultivated_Khetland) + as.numeric(r$Cultivated_Bariland),
		land_ownedby = unname(owner_map[trimws(as.character(r$LandOwn_Who))]),
		cooperative_member = ifelse(as.character(r$Hold_Group_Members) == "1", TRUE,
			ifelse(as.character(r$Hold_Group_Members) == "2", FALSE, NA)),
		geo_from_source = FALSE,
		on_farm = TRUE,
		is_survey = TRUE
	)
	dh <- merge(dh, geo, by="palika_code", all.x=TRUE)
	dh$palika_code <- NULL

	# Build 2020 (BS 2077) maize records with full input and management details
	a77 <- as.numeric(r$PlanArea_Maize2077)
	p77 <- as.numeric(r$MaizeProd_ThisYr)
	v1 <- trimws(as.character(r$NameVar_Maize1))
	v2 <- trimws(as.character(r$NameVar_Maize2))
	v3 <- trimws(as.character(r$NameVar_Maize3))
	v1[v1 %in% c("No maize cultivation", "No maize cultivation / No idea", "No idea")] <- NA_character_
	v2[v2 %in% c("No maize cultivation", "No maize cultivation / No idea", "No idea")] <- NA_character_
	v3[v3 %in% c("No maize cultivation", "No maize cultivation / No idea", "No idea")] <- NA_character_
	var77 <- apply(cbind(v1, v2, v3), 1, function(z) {
		z <- unique(z[!is.na(z)])
		if (length(z) == 0) NA_character_ else paste(z, collapse="; ")
	})
	vtype77 <- apply(
		cbind(
			ifelse(as.character(r$MaizeType_ThisYr_Loc) == "1", "local", NA_character_),
			ifelse(as.character(r$MaizeType_ThisYr_Imp) == "1", "improved", NA_character_),
			ifelse(as.character(r$MaizeType_ThisYr_Hyb) == "1", "hybrid", NA_character_)
		), 1, function(z) { z <- z[!is.na(z)]; if (length(z) == 0) NA_character_ else paste(z, collapse="; ") }
	)

	sow_map <- c(
		"Magh (January/ February)"="2020-02",
		"Falgun (February/ March)"="2020-03",
		"Chaitra (March/ April)"="2020-04",
		"Baishak (April/ May)"="2020-05",
		"Jestha (May/ June)"="2020-06",
		"Shrawan (July/ August)"="2020-08",
		"Bhadra (August/ September)"="2020-09"
	)
	harv_map <- c(
		"Ashar (June/ July)"="2020-07",
		"Shrawan (July/ August)"="2020-08",
		"Bhadra (August/ September)"="2020-09",
		"Ashoj (September/ October)"="2020-10"
	)
	pdate77 <- unname(sow_map[trimws(as.character(r$Recent_Maize_SowMonth))])
	pdate77[is.na(pdate77)] <- "2020"
	hdate77 <- unname(harv_map[trimws(as.character(r$Recent_Maize_HarvMonth))])
	hdate77[!is.na(hdate77) & nchar(pdate77) == 7 & hdate77 < pdate77] <- NA_character_

	urea_kg <- ifelse(as.character(r$Fert_MaizeUse_Urea) == "1", as.numeric(r$AmtUsed_Urea), 0)
	dap_kg <- ifelse(as.character(r$Fert_MaizeUse_DAP) == "1", as.numeric(r$AmtUsed_DAP), 0)
	pot_kg <- ifelse(as.character(r$Fert_MaizeUse_Pot) == "1", as.numeric(r$AmtUsed_Pot), 0)
	fert_type77 <- apply(
		cbind(
			ifelse(as.character(r$Fert_MaizeUse_Urea) == "1", "urea", NA_character_),
			ifelse(as.character(r$Fert_MaizeUse_DAP) == "1", "DAP", NA_character_),
			ifelse(as.character(r$Fert_MaizeUse_Pot) == "1", "KCl", NA_character_)
		), 1, function(z) { z <- z[!is.na(z)]; if (length(z) == 0) "none" else paste(z, collapse="; ") }
	)
	om_type77 <- apply(
		cbind(
			ifelse(as.character(r$Fert_MaizeUse_FYM) == "1", "farmyard manure", NA_character_),
			ifelse(as.character(r$Fert_MaizeUse_Comp) == "1", "vermicompost", NA_character_)
		), 1, function(z) { z <- z[!is.na(z)]; if (length(z) == 0) NA_character_ else paste(z, collapse="; ") }
	)
	herb_map <- c("2,4-D"="2,4-D", "Round up"="glyphosate", "D-quat"="diquat dibromide", "Gramex"="paraquat dichloride")
	ins_map <- c("Emamectin benzoate"="emamectin benzoate", "Kobra"="chlorpyrifos;cypermethrin", "Kingstar"="unknown")

	irri_raw <- trimws(as.character(r$IrrgnSource_Maize))
	ok77 <- !is.na(a77) & a77 > 0 & !is.na(p77)
	hhid_all <- make.unique(trimws(as.character(r$Form_ID)))

	d2020 <- data.frame(
		hhid = hhid_all[ok77],
		trial_id = paste0(hhid_all[ok77], "_2020"),
		crop = "maize",
		variety = var77[ok77],
		variety_type = vtype77[ok77],
		planting_date = pdate77[ok77],
		harvest_date = hdate77[ok77],
		field_size = a77[ok77],
		yield_part = "grain",
		# Production in quintals (100 kg) per Codebook row 144
		yield = (p77[ok77] * 100) / a77[ok77],
		irrigated = irri_raw[ok77] != "1",
		irrigation_source = ifelse(irri_raw[ok77] == "1", "none",
			ifelse(grepl("3|4", irri_raw[ok77]), "groundwater", "unknown")),
		fertilizer_used = (as.character(r$Fert_MaizeUse_Urea) == "1" |
			as.character(r$Fert_MaizeUse_DAP) == "1" | as.character(r$Fert_MaizeUse_Pot) == "1")[ok77],
		fertilizer_type = fert_type77[ok77],
		N_fertilizer = (urea_kg[ok77] * 0.46 + dap_kg[ok77] * 0.18) / a77[ok77],
		P_fertilizer = (dap_kg[ok77] * 0.201) / a77[ok77],
		K_fertilizer = (pot_kg[ok77] * 0.498) / a77[ok77],
		OM_used = (as.character(r$Fert_MaizeUse_FYM) == "1" | as.character(r$Fert_MaizeUse_Comp) == "1")[ok77],
		OM_type = om_type77[ok77],
		herbicide_used = as.character(r$Weedi_MaizeUse[ok77]) == "1",
		herbicide_product = unname(herb_map[trimws(as.character(r$Weedi_MaizeUse_Name[ok77]))]),
		biocide_used = as.character(r$Pesti_MaizeUse[ok77]) == "1",
		insecticide_product = unname(ins_map[trimws(as.character(r$Pesti_MaizeUse_Name[ok77]))]),
		flood = ifelse(as.character(r$OthDamage_ByMonsoon_Flood[ok77]) == "1", TRUE,
			ifelse(as.character(r$OthDamage_ByMonsoon_Flood[ok77]) == "0", FALSE, NA)),
		drought = ifelse(as.character(r$OthDamage_ByMonsoon_Drought[ok77]) == "1", TRUE,
			ifelse(as.character(r$OthDamage_ByMonsoon_Drought[ok77]) == "0", FALSE, NA))
	)

	# Earlier recall seasons: BS 2076 (2019), BS 2075 (2018), BS 2072 (2015)
	hist_yrs <- list(
		c("2019", "PlanArea_Maize2076", "MaizeProd_2076"),
		c("2018", "PlanArea_Maize2075", "MaizeProd_2075"),
		c("2015", "PlanArea_Maize2072", "MaizeProd_2072")
	)
	hist_parts <- list()
	for (hy in hist_yrs) {
		ay <- as.numeric(r[[hy[2]]])
		py <- as.numeric(r[[hy[3]]])
		oky <- !is.na(ay) & ay > 0 & !is.na(py)
		hist_parts[[length(hist_parts) + 1]] <- data.frame(
			hhid = hhid_all[oky],
			trial_id = paste0(hhid_all[oky], "_", hy[1]),
			crop = "maize",
			planting_date = hy[1],
			field_size = ay[oky],
			yield_part = "grain",
			yield = (py[oky] * 100) / ay[oky]
		)
	}
	dc <- carobiner::bindr(d2020, hist_parts[[1]], hist_parts[[2]], hist_parts[[3]])
	d <- merge(dh, dc, by="hhid")

	# Livestock herd counts per household in long format
	dlong <- rbind(
		data.frame(hhid=hhid_all, animal="cattle", heads=as.numeric(r$Cow_Num) + as.numeric(r$Ox_Num)),
		data.frame(hhid=hhid_all, animal="buffalo", heads=as.numeric(r$Buffalo_Num)),
		data.frame(hhid=hhid_all, animal="goat", heads=as.numeric(r$Goat_Num)),
		data.frame(hhid=hhid_all, animal="pig", heads=as.numeric(r$Pig_Num)),
		data.frame(hhid=hhid_all, animal="poultry", heads=as.numeric(r$Poultry_Num)),
		data.frame(hhid=hhid_all, animal="sheep", heads=as.numeric(r$Sheep_Num)),
		data.frame(hhid=hhid_all, animal="rabbit", heads=as.numeric(r$Rabbit_Num))
	)
	dlong <- dlong[!is.na(dlong$heads) & dlong$heads > 0, ]

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}

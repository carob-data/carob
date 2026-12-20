# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# cooking_method: cooking treatment (Raw, Boiled, Baked).
# storage_code: storage treatment code (T0-T3).

carob_script <- function(path) {

"
Replication data for: B-Carotene, Iron and Zinc Content, Effect of Storage and Type of Cooking in Sweet Potato (Ipomoea batatas L.) Genotypes

Sweet potato (Ipomoea batatas L) is the main component in the diet of millions of people living in tropical countries, and an improvement in β-carotene content could increase the supply of vitamin A to meet a greater part of the daily requirements of people. In the present study, the content of β-carotene (BC), iron (Fe) and zinc (Zn) were determined in 25 genotypes of sweet potato from two localities: La Molina and San Ramón. Furthermore, the changes in BC content in seven sweet potato genotypes were investigated using different cooking methods and storage times. The content of BC was measured via absorbance at 450 nm and identified through HPLC while Fe and Zn content were determined through ICP-OES techniques. The results show significant variation between genotype, environment and in the genotype-environment interaction. BC content in freshly harvested raw root ranged from 7.62 to 18.93 mg /100 g in fresh weight (PF), iron content ranged from 0.40 to 0.9 6mg/100 g PF and the zinc content ranged from 0.25 to 0.51 mg/100 mg PF. Genotypes 440442 and 440518 showed the highest levels of BC in both localities. Differences in BC content were found among cooking methods and storage times. BC concentration in boiled roots (15.15 mg/100 g PF) evaluated was higher than in baked roots (14.29 mg/100 g PF); however, without differences between genotypes 440442 and 420081 due to the cooking methods. BC content of root increased with storage time, where genotype 440442 showed the highest levels of BC during storage time, while genotypes 440413 and 440513 did not differ during storage time.
"

	issues <- "
	Cooking and storage sheets have no trial site, so coordinates are NA on those rows.
	No field yield, fertilizer, irrigation, or dates.
	Storage treatment duration for T0-T3 is not defined in the workbook.
	"

	notes <- "
	Sweetpotato root composition (beta-carotene, Fe, Zn) from La Molina and San Ramon; cooking and storage subsets for selected genotypes.
	BCFW is mg/100 g FW (terminag beta_carotene); FeFW/ZnFW are mg/100 g FW converted to mg/g DW as value/DM.
	roots_moisture = 100 - DM (%). Cooking TYPE is Raw/Boiled/Baked; storage codes T0-T3 (duration not defined in workbook).
	variety_pedigree from Material_List_genotypes where parents are given.
	Related paper cited as hdl:10568/83093 (no DOI in metadata).
	Missing: yield, yield_moisture, yield_part, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, planting_date, harvest_date.
	Not processed: Data_dictionary.xls: codebook only.
	"

	uri <- "doi:10.21223/P3/TMFHKL"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "CIP; UNALM",
		publication = "hdl:10568/83093",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "beta_carotene;vitamin_A;tuber_Fe;tuber_Zn",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 80,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Data_storage_cooking_sweetpotato.xls"]
	r0 <- carobiner::read.excel(f, sheet="Material_List_genotypes")
	r1 <- carobiner::read.excel(f, sheet="Genotypes (SR-LM)")
	r2 <- carobiner::read.excel(f, sheet="Cooking")
	r3 <- carobiner::read.excel(f, sheet="Storage")

	ped <- trimws(paste(r0$Female_AcceNumb, r0$Male_AcceNumb, sep=" x "))
	ped[is.na(r0$Female_AcceNumb) & is.na(r0$Male_AcceNumb)] <- NA_character_
	ped[grepl("^NA x NA$|^ x $", ped)] <- NA_character_
	names(ped) <- trimws(as.character(r0$Accession_Number))
	vname <- trimws(as.character(r0$Accession_Name))
	names(vname) <- trimws(as.character(r0$Accession_Number))

	sites <- data.frame(
		environment = c("La Molina", "San Ramon"),
		adm1 = c("Lima", "Junin"),
		adm2 = c(NA_character_, "Chanchamayo"),
		location = c("La Molina", "San Ramon"),
		latitude = c(-12.076289, -11.1275),
		longitude = c(-76.948417, -75.356389),
		stringsAsFactors = FALSE
	)

	code1 <- trimws(as.character(r1$INSTN))
	d1 <- data.frame(
		environment = trimws(as.character(r1$ENVIRONMENT)),
		variety = ifelse(!is.na(vname[code1]), unname(vname[code1]), code1),
		variety_code = code1,
		variety_pedigree = unname(ped[code1]),
		treatment = ifelse(!is.na(vname[code1]), unname(vname[code1]), code1),
		rep = as.integer(r1$REP),
		beta_carotene = as.numeric(r1$BCFW),
		# mg/100g FW -> mg/g DW: FeFW/DM (DM as percent)
		tuber_Fe = as.numeric(r1$FeFW) / as.numeric(r1$DM),
		tuber_Zn = as.numeric(r1$ZnFW) / as.numeric(r1$DM),
		roots_moisture = 100 - as.numeric(r1$DM),
		cooking_method = NA_character_,
		storage_code = NA_character_,
		vitamin_A = NA_real_,
		trial_id = paste(trimws(as.character(r1$ENVIRONMENT)), "composition", sep="_"),
		stringsAsFactors = FALSE
	)
	d1 <- merge(d1, sites, by="environment", all.x=TRUE)
	d1$environment <- NULL
	d1$geo_from_source <- FALSE
	d1$geo_uncertainty <- 1000
	d1$geo_source <- "CIP station gazetteer"
	d1$on_farm <- FALSE

	code2 <- trimws(as.character(r2$INSTN))
	d2 <- data.frame(
		variety = ifelse(!is.na(vname[code2]), unname(vname[code2]), code2),
		variety_code = code2,
		variety_pedigree = unname(ped[code2]),
		treatment = ifelse(!is.na(vname[code2]), unname(vname[code2]), code2),
		cooking_method = trimws(as.character(r2$TYPE)),
		storage_code = NA_character_,
		rep = as.integer(r2$REP),
		beta_carotene = as.numeric(r2$BCFW),
		vitamin_A = as.numeric(r2[["Pro-vitamin A (ug RAE/100g FW)"]]),
		tuber_Fe = NA_real_,
		tuber_Zn = NA_real_,
		roots_moisture = 100 - as.numeric(r2$DM),
		trial_id = "cooking",
		country = "Peru",
		adm1 = NA_character_,
		adm2 = NA_character_,
		location = NA_character_,
		latitude = NA_real_,
		longitude = NA_real_,
		geo_from_source = NA,
		geo_uncertainty = NA_real_,
		geo_source = NA_character_,
		on_farm = NA,
		stringsAsFactors = FALSE
	)

	code3 <- trimws(as.character(r3$INSTN))
	d3 <- data.frame(
		variety = ifelse(!is.na(vname[code3]), unname(vname[code3]), code3),
		variety_code = code3,
		variety_pedigree = unname(ped[code3]),
		treatment = ifelse(!is.na(vname[code3]), unname(vname[code3]), code3),
		cooking_method = NA_character_,
		storage_code = trimws(as.character(r3$TREATMENT)),
		rep = as.integer(r3$REP),
		beta_carotene = as.numeric(r3$BCFW),
		vitamin_A = NA_real_,
		tuber_Fe = NA_real_,
		tuber_Zn = NA_real_,
		roots_moisture = 100 - as.numeric(r3$DM),
		trial_id = "storage",
		country = "Peru",
		adm1 = NA_character_,
		adm2 = NA_character_,
		location = NA_character_,
		latitude = NA_real_,
		longitude = NA_real_,
		geo_from_source = NA,
		geo_uncertainty = NA_real_,
		geo_source = NA_character_,
		on_farm = NA,
		stringsAsFactors = FALSE
	)

	d <- carobiner::bindr(d1, d2, d3)
	d$crop <- "sweetpotato"
	d$country <- "Peru"
	d$is_survey <- FALSE
	d$irrigated <- NA
	d$N_fertilizer <- as.numeric(NA)
	d$P_fertilizer <- as.numeric(NA)
	d$K_fertilizer <- as.numeric(NA)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

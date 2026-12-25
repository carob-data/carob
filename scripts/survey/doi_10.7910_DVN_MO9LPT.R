# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_area: area planted with the crop (ha) (checked: cropland_used is for all crops) (as in doi_10.7910_DVN_HE6CEM)
# hh_head_sex: sex of the household head (checked: sex is for the respondent)
# farmer_group: is the respondent a member of a farmer group? (as in doi_10.7910_DVN_HE6CEM)
# seed_buyer: household member who buys the seed, if it is bought
# seed_financier: household member who provides the money to buy seed
# sale_manager: household member who sells the crop (as in doi_10.25502_6W1Q-XJ07_D)
# missing_traits: variety traits that the farmer needs but that the current varieties do not have
# increases_drudgery: does this variety increase the drudgery of women? (long table)
# decreases_drudgery: does this variety reduce the drudgery of women? (long table)
# displaces_women: does this variety displace women from their usual activities? (long table)
# maintains_women_employment: does this variety maintain or increase the employment of women? (long table)
# needs_hard_to_access_inputs: does this variety need more inputs that are difficult to access for women? (long table)
# improves_women_product: does this variety maintain or increase the quantity or quality of products controlled by women? (long table)
# reduces_women_benefit_control: does this variety reduce the control of women over the benefits? (long table)
# gender_impact_notes: explanation by the farmer of the effect on the control over the benefits (long table)

carob_script <- function(path) {

"
Gender-Responsive Participatory Variety Selection in Kenya: Implications for Common Bean (Phaseolus vulgaris L.) Breeding in Kenya

The data collection aimed to investigate gender-responsive participatory variety selection (PVS) for common bean breeding in Kenya. It was conducted across Embu and Nakuru Counties in 2019 to understand gender differences in varietal and trait preferences among farmers. The study focused on preferences for biofortified released and local bean varieties, covering major topics like yield, maturity, pest resistance, marketability, and cooking time. The Principal Investigators sought to identify gender-specific adoption barriers, potential trade-offs, and socio-economic influences on varietal preferences.

Methodology: The study used a modified gender-responsive PVS tool integrating socio-demographic data with gender gap questions. Data was collected from 93 farmers through systematic random sampling. On-farm trials and demonstrations were conducted to facilitate farmer engagement, and participants ranked their preferred bean varieties. Descriptive statistical analysis was used to highlight gendered differences in preferences, examining factors such as land ownership, age, and education.
"

issues <- "
	The Nakuru codebook has no labels for the codes. Variety codes 0, 12 and 14 are not known, and are 'unknown (Nakuru code ..)'.
	There are no labels for the Embu codes for the reasons of a ranking, and for who decides; nor for the degree of the effects on women (both counties).
	The county tables have areas in acres. The combined table has the same areas in ha, but its label is 'acres'.
	farmland and cropland are not consistent for 4 Nakuru farmers who have more cropland than farmland.
"

notes <- "
	A survey of 93 farmers who evaluated bean varieties at on-farm demonstrations in 2019. There are no plot data or yields.
	Data paper: Nchanji et al. 2021, doi:10.3390/su132313164.
	The Nakuru table has no farmer id. It is used in the order of the combined table (id 41 to 93).
	That order was checked: sex, age group, education, marital status, land, bean area, varieties, buyer and seller are the same for all 53 farmers.
	Nakuru variety codes 1 to 11 are from the combined table, that has the same records with labels.
	Nakuru variety code 13 is Angaza. With that, the first and second choice in Nakuru are the percentages in the paper.
	For women these are Nyota 48.1, Angaza 40.7, Mwitemania 11.1; and for men 60.9, 26.1 and 4.3.
	seed_buyer: the labels in the combined table ('Man/Woman', 'Spouse') are wrong. The codes are 1 = man and 2 = woman, as follows from the sex of the respondent in Embu.
	The holder of the land title is the same information as land_ownedby. Its labels are wrong for Nakuru; not used.
	age: the combined table has the code of the age group for Nakuru. Therefore age is only known for Embu.
	The seasons are the first and second season in the Embu questionnaire. In Nakuru there was one ranking.
	long table: rank_variable is 'grown', 'known', 'preferred' or 'rejected'; or 'gender evaluation' for the varieties that were considered best.
	long table: rank_score is the order given by the farmer (1 is the first). It is not used for 'known' varieties. It also has the livestock.
	Not processed: Nakuru sub-county, division, location and village (codes without labels), planting season, degree of effects, names of enumerators.
	Not processed: Embu occupation, household type, number of persons above and below 35 years, who decides on variety and seed, codes for reasons.
"

	uri <- "doi:10.7910/DVN/MO9LPT"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIAT",
		publication = "doi:10.3390/su132313164",
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = "Cedric Ngakou",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_date = "2026-08-19",
		carob_completion = 85,
		carob_effort = 3
	)

	f1 <- ff[basename(ff) == "Combined Dataset.dta"]
	f2 <- ff[basename(ff) == "02b. Nakuru.csv"]
	f3 <- ff[basename(ff) == "02c. Embu.csv"]

	r1 <- carobiner::read.dta(f1)
	r2 <- utils::read.csv(f2, na.strings = "")
	r3 <- utils::read.csv(f3, na.strings = "")

	# ids 1-40 are Embu (r3) and ids 41-93 are Nakuru (r2; it has no id). See the notes
	hhid_embu <- as.character(r3$id)
	hhid_nakuru <- as.character(41:93)

	# Embu variety codes (1-25 match Combined Dataset.dta value labels; 99 = other)
	embu_var <- c(
		"1" = "Angaza", "2" = "Nyota", "3" = "Faida", "4" = "Local white",
		"5" = "Local", "6" = "Mwitamania", "7" = "Mama Safi", "8" = "Rose coco",
		"9" = "Yellow bean", "10" = "Katune", "11" = "Raila", "12" = "Duriandu",
		"13" = "Gacuma", "14" = "KAT B1", "15" = "Saitoti", "16" = "Red beans",
		"17" = "Loni", "18" = "Moviki", "19" = "Wairimu", "20" = "Kifam",
		"21" = "Gituru", "22" = "Noe", "23" = "Mukura", "24" = "Canadian wonder",
		"25" = "Mexican", "99" = "other"
	)

	# Nakuru variety codes (1-11 from Combined Dataset.dta; 13 from the paper; others not known)
	nakuru_var <- c(
		"1" = "Mwitamania", "2" = "Wairimu", "3" = "Nyota", "4" = "Kifam",
		"5" = "Gituru", "6" = "Noe", "7" = "Mukura", "8" = "Canadian wonder",
		"9" = "KAT B1", "10" = "Rose coco", "11" = "Mexican", "13" = "Angaza"
	)

	decode_var <- function(x, lookup, prefix) {
		k <- as.character(x)
		out <- unname(lookup[k])
		unk <- !is.na(k) & is.na(out)
		if (any(unk)) {
			out[unk] <- paste0("unknown (", prefix, " code ", k[unk], ")")
		}
		out
	}

	# Clean desired missing traits in Embu
	mt_cols <- grep("^missingtraits", names(r3), value = TRUE)
	clean_trait <- function(v) {
		v <- trimws(tolower(as.character(v)))
		v <- gsub("^high yieldig$", "high yielding", v)
		v <- gsub("^high folliage$", "high foliage", v)
		v <- gsub("^drought tolerant$", "drought tolerance", v)
		v <- v[!is.na(v) & nzchar(v)]
		if (length(v) == 0L) NA_character_ else paste(unique(v), collapse = ";")
	}
	embu_missing_traits <- apply(r3[, mt_cols, drop = FALSE], 1, clean_trait)

	# Wide table: 1 row per surveyed household (93 farmers)
	acre_to_ha <- 0.404686
	d <- data.frame(
		hhid = as.character(r1$id),
		country = "Kenya",
		adm1 = as.character(r1$county),
		crop = "common bean",
		is_survey = TRUE,
		on_farm = TRUE,
		survey_year = 2019L,
		sex = tolower(as.character(r1$sex)),
		age = ifelse(r1$county == "Embu", as.numeric(r1$age), NA_real_),
		age_group = as.character(r1$age_2),
		hh_head_sex = tolower(gsub("-headed$", "", as.character(r1$hh_head))),
		education = tolower(as.character(r1$educlevel)),
		civil_status = tolower(gsub("Seperated", "Separated", as.character(r1$marital))),
		land_ownedby = tolower(as.character(r1$ownership)),
		seed_source = tolower(as.character(r1$bean_source)),
		seed_buyer = c(`Man/Woman` = "man", Spouse = "woman", Both = "both man and woman")[as.character(r1$Who_buys)],
		seed_financier = tolower(as.character(r1$Who_provides_money)),
		sale_manager = tolower(as.character(r1$Who_sells))
	)

	d_embu <- data.frame(
		hhid = hhid_embu,
		location = trimws(as.character(r3$village)),
		is_head = ifelse(r3$hhead == 1, TRUE, ifelse(r3$hhead == 2, FALSE, NA)),
		education_years = as.numeric(r3$educ),
		hh_size = as.numeric(r3$hhsize),
		farmer_group = ifelse(r3$group == 1, TRUE, ifelse(r3$group == 2, FALSE, NA)),
		farmland = as.numeric(r3$land) * acre_to_ha,
		cropland = as.numeric(r3$land_cropped) * acre_to_ha,
		crop_area = as.numeric(r3$land_beans) * acre_to_ha,
		missing_traits = embu_missing_traits
	)

	d_nakuru <- data.frame(
		hhid = hhid_nakuru,
		interview_date = format(as.Date(r2$Date_interview, format = "%d.%m.%Y"), "%Y-%m-%d"),
		farmland = as.numeric(r2$Tot_farmsize) * acre_to_ha,
		cropland = as.numeric(r2$Tot_croparea) * acre_to_ha,
		crop_area = as.numeric(r2$Area_bean) * acre_to_ha
	)

	d <- merge(d, carobiner::bindr(d_embu, d_nakuru), by = "hhid", all.x = TRUE, sort = FALSE)

	geo <- data.frame(
		adm1 = c("Embu", "Nakuru"),
		longitude = c(37.6259, 36.0777),
		latitude = c(-0.5922, -0.4573),
		geo_from_source = FALSE,
		geo_uncertainty = c(60722, 91977),
		geo_source = "GADM 4.1, adm1"
	)
	d <- merge(d, geo, by = "adm1", all.x = TRUE, sort = FALSE)
	d$planting_date <- "2019"
	# different questionnaires
	d$trial_id <- d$adm1
	d <- d[order(as.integer(d$hhid)), ]
	rownames(d) <- NULL

	# Long table: farmer x variety evaluations (grown, known, preferred, rejected, gender_evaluation)
	yn <- function(x) ifelse(x == 1, TRUE, ifelse(x == 2, FALSE, NA))

	make_long_block <- function(hhid, variety, rank_variable, rank_score, season = NA_character_, variety_traits = NA_character_) {
		keep <- !is.na(variety) & nzchar(trimws(variety))
		if (!any(keep)) return(NULL)
		data.frame(
			hhid = hhid[keep],
			rank_variable = rank_variable,
			season = season,
			rank_score = as.integer(rank_score),
			variety = trimws(as.character(variety[keep])),
			variety_traits = trimws(as.character(variety_traits[keep]))
		)
	}

	blocks <- list()

	# 1. Grown varieties: Season 1 (all 93 farmers from Combined Dataset.dta) + Season 2 (Embu)
	for (k in 1:3) {
		blocks[[length(blocks) + 1L]] <- make_long_block(
			as.character(r1$id), as.character(r1[[paste0("variety", k)]]),
			"grown", k, season = "first"
		)
		blocks[[length(blocks) + 1L]] <- make_long_block(
			hhid_embu, decode_var(r3[[paste0("bvariaty", k, "sn2")]], embu_var, "Embu"),
			"grown", k, season = "second"
		)
	}

	# 2. Known varieties (Embu variety1..7)
	for (k in 1:7) {
		blocks[[length(blocks) + 1L]] <- make_long_block(
			hhid_embu, decode_var(r3[[paste0("variety", k)]], embu_var, "Embu"),
			"known", NA
		)
	}

	# 3. Preferred (ranked) varieties: Embu season 1 & 2, Nakuru ranksn1 & ranksn2 with reasons
	for (k in 1:4) {
		blocks[[length(blocks) + 1L]] <- make_long_block(
			hhid_embu, decode_var(r3[[paste0("rank", k, "_sn1")]], embu_var, "Embu"),
			"preferred", k, season = "first"
		)
	}
	for (k in 1:3) {
		blocks[[length(blocks) + 1L]] <- make_long_block(
			hhid_embu, decode_var(r3[[paste0("rank", k, "_sn2")]], embu_var, "Embu"),
			"preferred", k, season = "second"
		)
	}
	blocks[[length(blocks) + 1L]] <- make_long_block(
		hhid_nakuru, decode_var(r2$ranksn1, nakuru_var, "Nakuru"),
		"preferred", 1L, variety_traits = r2$Reason1
	)
	blocks[[length(blocks) + 1L]] <- make_long_block(
		hhid_nakuru, decode_var(r2$ranksn2, nakuru_var, "Nakuru"),
		"preferred", 2L, variety_traits = r2$Reason2
	)

	# 4. Rejected (worst) varieties: Embu season 1 & 2, Nakuru Rejected_variety1 & 2 with reasons
	for (k in 1:3) {
		blocks[[length(blocks) + 1L]] <- make_long_block(
			hhid_embu, decode_var(r3[[paste0("worstvariety", k, "_sn1")]], embu_var, "Embu"),
			"rejected", k, season = "first"
		)
		blocks[[length(blocks) + 1L]] <- make_long_block(
			hhid_embu, decode_var(r3[[paste0("worstvariety", k, "_sn2")]], embu_var, "Embu"),
			"rejected", k, season = "second"
		)
	}
	blocks[[length(blocks) + 1L]] <- make_long_block(
		hhid_nakuru, decode_var(r2$Rejected_variety1, nakuru_var, "Nakuru"),
		"rejected", 1L, variety_traits = r2$Reason_rej1
	)
	blocks[[length(blocks) + 1L]] <- make_long_block(
		hhid_nakuru, decode_var(r2$Rejected_variety2, nakuru_var, "Nakuru"),
		"rejected", 2L, variety_traits = r2$Reason_rej2
	)

	# 5. Gender-gap evaluation of best varieties (Embu F1_1..F15_4; Nakuru household-level on ranksn1)
	for (k in 1:4) {
		v <- decode_var(r3[[paste0("F1_", k)]], embu_var, "Embu")
		keep <- !is.na(v) & nzchar(v)
		if (any(keep)) {
			blocks[[length(blocks) + 1L]] <- data.frame(
				hhid = hhid_embu[keep],
				rank_variable = "gender evaluation",
				season = NA_character_,
				rank_score = as.integer(k),
				variety = v[keep],
				variety_traits = NA_character_,
				increases_drudgery = yn(r3[[paste0("F2_", k)]][keep]),
				decreases_drudgery = yn(r3[[paste0("F4_", k)]][keep]),
				displaces_women = yn(r3[[paste0("F6_", k)]][keep]),
				maintains_women_employment = yn(r3[[paste0("F8_", k)]][keep]),
				needs_hard_to_access_inputs = yn(r3[[paste0("F10_", k)]][keep]),
				improves_women_product = yn(r3[[paste0("F12_", k)]][keep]),
				reduces_women_benefit_control = yn(r3[[paste0("F14_", k)]][keep]),
				gender_impact_notes = NA_character_
			)
		}
	}

	v_nak <- decode_var(r2$ranksn1, nakuru_var, "Nakuru")
	keep_nak <- !is.na(v_nak) & nzchar(v_nak)
	blocks[[length(blocks) + 1L]] <- data.frame(
		hhid = hhid_nakuru[keep_nak],
		rank_variable = "gender evaluation",
		season = NA_character_,
		rank_score = 1L,
		variety = v_nak[keep_nak],
		variety_traits = NA_character_,
		increases_drudgery = yn(r2$Variety_increase_drudgery[keep_nak]),
		decreases_drudgery = yn(r2$Variety_decrease_drudgery[keep_nak]),
		displaces_women = yn(r2$Displace_women[keep_nak]),
		maintains_women_employment = yn(r2$Employement_Inc_Maint[keep_nak]),
		needs_hard_to_access_inputs = yn(r2$input_diff_access[keep_nak]),
		improves_women_product = yn(r2$trait_inc_qlnty[keep_nak]),
		reduces_women_benefit_control = yn(r2$Affect_ctrl_benefit[keep_nak]),
		gender_impact_notes = trimws(as.character(r2$No_explain[keep_nak]))
	)

	# 6. Household livestock (standard animal + heads in long table)
	make_animal_block <- function(hhid, animal, heads) {
		heads <- as.numeric(heads)
		keep <- !is.na(heads)
		if (!any(keep)) return(NULL)
		data.frame(
			hhid = hhid[keep],
			animal = animal,
			heads = heads[keep]
		)
	}
	blocks[[length(blocks) + 1L]] <- make_animal_block(hhid_embu, "cattle", r3$cattle)
	blocks[[length(blocks) + 1L]] <- make_animal_block(hhid_embu, "goat;sheep;donkey", r3$goat_sheep)
	blocks[[length(blocks) + 1L]] <- make_animal_block(hhid_embu, "poultry", r3$poultry)
	blocks[[length(blocks) + 1L]] <- make_animal_block(hhid_nakuru, "cattle", r2$Cattle_owned)
	blocks[[length(blocks) + 1L]] <- make_animal_block(hhid_nakuru, "sheep", r2$Sheep_owned)
	blocks[[length(blocks) + 1L]] <- make_animal_block(hhid_nakuru, "donkey", r2$Donkey_owned)
	blocks[[length(blocks) + 1L]] <- make_animal_block(hhid_nakuru, "chicken", r2$Chicken)

	blocks <- Filter(Negate(is.null), blocks)
	dlong <- do.call(carobiner::bindr, blocks)
	dlong <- dlong[order(as.integer(dlong$hhid), dlong$rank_variable, dlong$season, dlong$rank_score, dlong$animal), ]
	rownames(dlong) <- NULL

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}

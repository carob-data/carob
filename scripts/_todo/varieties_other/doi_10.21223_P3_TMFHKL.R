# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# cooking_method: how the sample was prepared (raw, boiled or baked).
# storage_days: number of days between harvest and the analysis of the roots (days).

carob_script <- function(path) {

"
Replication data for: B-Carotene, Iron and Zinc Content, Effect of Storage and Type of Cooking in Sweet Potato (Ipomoea batatas L.) Genotypes

Sweet potato (Ipomoea batatas L) is the main component in the diet of millions of people living in tropical countries, and an improvement in β-carotene content could increase the supply of vitamin A to meet a greater part of the daily requirements of people. In the present study, the content of β-carotene (BC), iron (Fe) and zinc (Zn) were determined in 25 genotypes of sweet potato from two localities: La Molina and San Ramón. Furthermore, the changes in BC content in seven sweet potato genotypes were investigated using different cooking methods and storage times. The content of BC was measured via absorbance at 450 nm and identified through HPLC while Fe and Zn content were determined through ICP-OES techniques. The results show significant variation between genotype, environment and in the genotype-environment interaction. BC content in freshly harvested raw root ranged from 7.62 to 18.93 mg /100 g in fresh weight (PF), iron content ranged from 0.40 to 0.9 6mg/100 g PF and the zinc content ranged from 0.25 to 0.51 mg/100 mg PF. Genotypes 440442 and 440518 showed the highest levels of BC in both localities. Differences in BC content were found among cooking methods and storage times. BC concentration in boiled roots (15.15 mg/100 g PF) evaluated was higher than in baked roots (14.29 mg/100 g PF); however, without differences between genotypes 440442 and 420081 due to the cooking methods. BC content of root increased with storage time, where genotype 440442 showed the highest levels of BC during storage time, while genotypes 440413 and 440513 did not differ during storage time.
"

issues <- "
	The paper says the cooked roots were from La Molina; the data do not name the site.
	Some raw values of the cooking test equal those of roots stored from San Ramon.
	The planting date of the roots used for cooking is uncertain; the second planting is assumed.
	The rate of the NPK (20-20-20) fertilizer is not known.
"

notes <- "
	Management, storage times and cooking methods are from the paper.
	Storage treatments T0 to T3 are 0, 3, 6 and 9 weeks, for roots from San Ramon.
	Storage time zero repeats the San Ramon composition data; these 14 copies are dropped.
	Fe and Zn per fresh weight are converted to dry weight with the dry matter content.
	Two varieties are named unknown; their accession number is used instead.
	MISSING: yield, irrigated, N_fertilizer, P_fertilizer, K_fertilizer.
"

	uri <- "doi:10.21223/P3/TMFHKL"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "CIP; UNALM",
		publication = "hdl:10568/83093",
		project = NA,
		design = "randomized complete block, 2 replicates",
		data_type = "experiment",
		treatment_vars = "variety;cooking_method;storage_days",
		response_vars = "beta_carotene;vitamin_A;tuber_Fe;tuber_Zn;storage_moisture",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "Data_storage_cooking_sweetpotato.xls"]

	r1 <- carobiner::read.excel(f, sheet="Genotypes (SR-LM)", fix_names=TRUE)
	r2 <- carobiner::read.excel(f, sheet="Cooking", fix_names=TRUE)
	r3 <- carobiner::read.excel(f, sheet="Storage", fix_names=TRUE)
	r4 <- carobiner::read.excel(f, sheet="Material_List_genotypes", fix_names=TRUE)

	## composition of raw roots of 25 varieties at two sites
	d1 <- data.frame(
		variety_code = r1$INSTN,
		location = r1$ENVIRONMENT,
		planting_date = "2009-09",
		rep = as.integer(r1$REP),
		cooking_method = "raw",
		storage_days = 0,
		beta_carotene = r1$BCFW,
		tuber_Fe = r1$FeFW / r1$DM,   # mg/100g fresh to mg/g dry; DM is in %
		tuber_Zn = r1$ZnFW / r1$DM,
		storage_moisture = 100 - r1$DM
	)
	d1$trial_id <- paste0(gsub(" ", "", d1$location), "_2009")

	## cooking
	d2 <- data.frame(
		variety_code = r2$INSTN,
		location = "La Molina",
		planting_date = "2010",
		rep = as.integer(r2$REP),
		cooking_method = tolower(r2$TYPE),
		storage_days = 0,
		beta_carotene = r2$BCFW,
		vitamin_A = r2$Pro.vitamin.A.ug.RAE.100g.FW,
		storage_moisture = 100 - r2$DM,
		trial_id = "LaMolina_2010_cooking"
	)

	## storage
	weeks <- data.frame(
		TREATMENT = c("T0", "T1", "T2", "T3"),
		storage_days = c(0, 21, 42, 63)
	)
	r3 <- merge(r3, weeks, by="TREATMENT")
	d3 <- data.frame(
		variety_code = r3$INSTN,
		location = "San Ramon",
		planting_date = "2009-09",
		rep = as.integer(r3$REP),
		cooking_method = "raw",
		storage_days = r3$storage_days,
		beta_carotene = r3$BCFW,
		storage_moisture = 100 - r3$DM,
		trial_id = "SanRamon_2009"
	)
	# time zero is also in d1
	d3 <- d3[d3$storage_days > 0, ]

	d <- carobiner::bindr(d1, d2, d3)

	genotypes <- data.frame(
		variety_code = r4$Accession_Number,
		variety = r4$Accession_Name,
		variety_alt = r4$Accession_Code,
		variety_pedigree = paste(r4$Female_AcceNumb, r4$Male_AcceNumb, sep=" x ")
	)
	genotypes$variety_pedigree[is.na(r4$Female_AcceNumb)] <- NA
	unnamed <- is.na(genotypes$variety) | (tolower(genotypes$variety) == "unknown")
	genotypes$variety[unnamed] <- genotypes$variety_code[unnamed]
	d <- merge(d, genotypes, by="variety_code", all.x=TRUE)
	d$treatment <- paste0(d$variety, ", ", d$cooking_method, ", ", d$storage_days, " days")

	# coordinates from the dataset metadata
	sites <- data.frame(
		location = c("La Molina", "San Ramon"),
		adm1 = c("Lima", "Junin"),
		adm2 = c("Lima", "Chanchamayo"),
		latitude = c(-12.076289, -11.1275),
		longitude = c(-76.948417, -75.356389),
		elevation = c(241, 800)
	)
	d <- merge(d, sites, by="location", all.x=TRUE)
	d$country <- "Peru"
	d$geo_from_source <- TRUE
	d$geo_uncertainty <- 1000

	d$crop <- "sweetpotato"
	d$yield_part <- "roots"
	d$harvest_days <- 140
	d$row_spacing <- 90
	d$plant_spacing <- 25
	d$plant_density <- 10000 / (0.9 * 0.25)
	d$fertilizer_type <- "NPK"
	d$fertilizer_dap <- "0"
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: Adoption and Diffusion of C88 Potato Variety in Yunnan, China

International Potato Center (CIP) and Yunnan Normal University collaborated to develop a late blight resistant potato variety, Cooperation-88 (C88). A household survey representative of Yunnan potato producers was conducted from July to September 2015. The sample size includes 615 households located in 41 villages. Information was gathered on household and farm characteristics, adoption of potato varieties, potato production, and market participation, among others.
"

	issues <- "
	The year of the harvest is not given; it is assumed to be 2015, but it may be 2014 for some farmers.
"

	notes <- "
	Only the 143 households that grew C88 in the survey year are included; area, seed and harvest are only given for C88.
	The names of prefectures and counties are the value labels in the Stata file.
	A harvest of 0 (1 household) gives yield NA. Two seed rates above 10 t/ha are NA.
	The abstract says 615 households and the file has 616.
	NOT PROCESSED: households that did not grow C88, reasons for (dis)adoption, trait scores, source of information.
	NOT PROCESSED: wealth, livestock index, equipment, village level data on disease and pests, cost of labour.
	MISSING: planting and harvest dates, fertilizer and other inputs, area and harvest of other varieties.
"

	uri <- "doi:10.21223/P3/IYDCGU"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "CIP; VT; YNU",
		publication = NA,
		project = NA,
		design = "clustered random sample",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 75
	)

	f <- ff[basename(ff) == "Data_Adoption and Diffusion of C88.dta"]
	r <- haven::read_dta(f)
	r$Prefecture <- as.character(haven::as_factor(r$Prefecture))
	r$County <- as.character(haven::as_factor(r$County))
	r <- as.data.frame(haven::zap_labels(r))
	r <- r[r$c88area > 0, ]

	## one year: the area with C88 may be on several plots
	d <- data.frame(
		hhid = as.character(r$scode),
		country = "China",
		adm1 = "Yunnan",
		## correct the spelling in the labels
		adm2 = ifelse(r$Prefecture == "Quijin", "Qujing", r$Prefecture),
		adm3 = ifelse(r$County == "Ningliang", "Ninglang", r$County),
		location = ifelse(r$a14_English == "", NA, r$a14_English),
		elevation = r$elevation,
		planting_date = "2015",
		crop = "potato",
		variety = "Cooperation-88",
		cropland_used = r$c88area,
		yield = r$c88harvest / r$c88area,
		yield_part = "tubers",
		yield_isfresh = TRUE,
		yield_moisture = as.numeric(NA),
		seed_rate = r$c88seed / r$c88area,
		farmland = r$totalarea_ha,
		age = r$age,
		sex = ifelse(r$male == 1, "male", "female"),
		is_head = TRUE,
		education = ifelse(r$none == 1, "none", ifelse(r$primary == 1, "primary", ifelse(r$secondary == 1, "secondary",
			ifelse(r$highschool == 1, "high school", ifelse(r$technicalsecondary == 1, "vocational", ifelse(r$juniorcollege == 1, "college", NA)))))),
		education_years = r$eduyears,
		occupation = tolower(trimws(r$occupation)),
		farming_experience = r$d11_Experience,
		hh_size = r$family,
		cooperative_member = r$farmorg == 1,
		TLU = r$livestock_index
	)
	d$yield[d$yield == 0] <- NA
	d$seed_rate[d$seed_rate > 10000] <- NA
	d$occupation[d$occupation == ""] <- NA
	d$occupation[d$occupation == "farmer"] <- "farming"

	geo <- data.frame(
		adm3 = c("Zhaoyang", "Huize", "Luxi", "Luquan", "Xiangyun", "Jianchuan", "Ninglang", "Lushui", "Dayao", "Qilin", "Shizong", "Fuyuan", "Zhanyi"),
		latitude = c(27.34, 26.42, 24.53, 25.55, 25.48, 26.54, 27.28, 25.82, 25.73, 25.50, 24.82, 25.67, 25.60),
		longitude = c(103.72, 103.30, 103.77, 102.47, 100.55, 99.91, 100.85, 98.86, 101.32, 103.80, 103.99, 104.25, 103.82)
	)
	d <- merge(d, geo, by="adm3", all.x=TRUE)
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 40000
	d$geo_source <- "LLM memory"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

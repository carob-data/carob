# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# land_prep_implement: "foot plough" (Andean foot plough, chaquitaclla)

carob_script <- function(path) {

"
Dataset for: Micronutrient Concentration Assessment in Potato Varieties with Varied Tillage Treatments in Huancavelica, 2006

A micronutrient analysis was conducted on iron, zinc, and vitamin C using three potato varieties: Canchan, Peruanita, and Suytu shiri. This was done under a factorial design with three tillage treatments: Barcheccho, Chacma, and Chiwa, and two fertilizer treatments: guano and NPK, in the Ccasapata and Santa Rosa locality in the Huancavelica region.
"

issues <- "
	The dataset does not explain the tillage treatments, nor give the rates of NPK and guano; Oswald et al. (2009) may have these.
	The link with Oswald et al. (2009) is inferred (same tillage systems, area, season and institute); the full text was not available.
	The sheet Installation has 12 repetitions and 2 treatments; the data have 3 varieties x 3 tillage x 2 fertilizers x 4 blocks.
	The district is Vilca in the sheets with data, but Paucara and Huancavelica in the sheet Minimal (used; they agree with the coordinates).
"

notes <- "
	Tuber minerals and vitamin C of 3 potato varieties with 3 tillage systems and guano or NPK; two sites in Huancavelica, 2006-07.
	The tillage systems are made with the Andean foot plough; barbecho is the most intensive one, and chiwa the least.
	Minerals are per dry weight (mg/kg to mg/g); vitamin C is per fresh weight.
	Values below the detection limit are 0, as in the rules of the dataset (sheet Notes, rule_8). This occurs for Na, Ti, Cd, Mo and Ni.
	The Excel files are used, because the text files do not show which values are below the detection limit.
	Minerals and vitamin C are merged by site and laboratory code; variety, tillage, fertilizer and block agree.
	MISSING: yield, fertilizer rates, soil data.
	NOT PROCESSED: Cr, Se, Pb and Co (below the detection limit in all samples); minerals per fresh weight; vitamin C per dry weight.
	NOT PROCESSED: text files with the same data; summaries by clone.
"

	uri <- "doi:10.21223/NFVD8U"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIP",
		publication = "doi:10.1017/S0021859609008545",
		project = NA,
		design = "factorial (variety x tillage x fertilizer), 4 blocks",
		data_type = "experiment",
		treatment_vars = "variety;land_prep_method;fertilizer_type;OM_type",
		response_vars = "tuber_Fe;tuber_Zn;vitamin_C",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 3.1 Pro;Claude Opus 5.6",
		carob_completion = 90
	)

	sites <- data.frame(
		file = c("200611_CCASAP_Tillaje.xls", "200611_HUANC_Santa_Rosa_Tillaje.xls"),
		trial_id = c("Ccasapata_2006", "SantaRosa_2006"),
		adm2 = c("Acobamba", "Huancavelica"),
		adm3 = c("Paucara", "Huancavelica"),
		location = c("Ccasapata", "Santa Rosa"),
		longitude = c(-74.7643, -74.94753),
		latitude = c(-12.7742, -12.78186),
		elevation = c(3766, 3719)
	)

	r <- NULL
	for (i in 1:nrow(sites)) {
		f1 <- ff[basename(ff) == paste0("TMIN", sites$file[i])]
		f2 <- ff[basename(ff) == paste0("TVIT", sites$file[i])]
		r1 <- carobiner::read.excel(f1, sheet="Minerals", skip=5)
		r2 <- carobiner::read.excel(f2, sheet="VitaminC", skip=5)
		r2 <- r2[, c("Code laboratory", "Ascorbic acid (mg/100g,FW)")]
		names(r2)[2] <- "vitamin_C"
		x <- merge(r1[!is.na(r1$REP), ], r2[!is.na(r2$vitamin_C), ], by="Code laboratory", all=TRUE)
		x$trial_id <- sites$trial_id[i]
		r <- rbind(r, x)
	}

	# below the detection limit
	for (v in grep("DW", names(r), value=TRUE)) {
		r[[v]] <- as.numeric(ifelse(grepl("<", r[[v]]), 0, r[[v]]))
	}

	npk <- r$Treatment2 == "NPK"
	tillage <- c(Barbecho="conventional", Chacma="reduced tillage", Chiwa="minimum tillage")

	d <- data.frame(
		record_id = 1:nrow(r),
		trial_id = r$trial_id,
		plot_id = as.character(r$Numeration),
		rep = as.integer(r$REP),
		crop = "potato",
		variety = r[["Accession name"]],
		variety_code = ifelse(grepl("^CIP", r$INSTN), r$INSTN, NA),
		treatment = paste(r[["Accession name"]], r$Treatment, r$Treatment2, sep="; "),
		land_prep_method = tillage[r$Treatment],
		land_prep_implement = "foot plough",
		fertilizer_used = npk,
		fertilizer_type = ifelse(npk, "NPK", "none"),
		N_fertilizer = ifelse(npk, NA, 0),
		P_fertilizer = ifelse(npk, NA, 0),
		K_fertilizer = ifelse(npk, NA, 0),
		OM_used = !npk,
		OM_type = ifelse(npk, "none", "guano"),
		planting_date = "2006-11-14",
		harvest_date = "2007-05-08",
		plot_area = 28.35,
		plant_spacing = 35,
		row_spacing = 90,
		plant_density = 10000 / (0.35 * 0.9),
		yield_part = "tubers",
		storage_moisture = 100 - r[["Percentage Dry matter(%)"]],
		vitamin_C = r$vitamin_C,
		# mg/kg to mg/g
		tuber_Fe = r[["Fe (mg/kg,DW)"]] / 1000,
		tuber_Mn = r[["Mn (mg/kg,DW)"]] / 1000,
		tuber_B = r[["B (mg/kg,DW)"]] / 1000,
		tuber_Cu = r[["Cu (mg/kg,DW)"]] / 1000,
		tuber_Zn = r[["Zn (mg/kg,DW)"]] / 1000,
		tuber_Ca = r[["Ca (mg/kg,DW)"]] / 1000,
		tuber_Mg = r[["Mg (mg/kg,DW)"]] / 1000,
		tuber_K = r[["K (mg/kg,DW)"]] / 1000,
		tuber_P = r[["P (mg/kg,DW)"]] / 1000,
		tuber_S = r[["S (mg/kg,DW)"]] / 1000,
		tuber_Na = r[["Na (mg/kg,DW)"]] / 1000,
		tuber_Al = r[["Al (mg/kg,DW)"]] / 1000,
		tuber_Ti = r[["Ti (mg/kg,DW)"]] / 1000,
		tuber_Cd = r[["Cd (mg/kg,DW)"]] / 1000,
		tuber_Mo = r[["Mo (mg/kg,DW)"]] / 1000,
		tuber_Ni = r[["Ni (mg/kg,DW"]] / 1000,
		country = "Peru",
		adm1 = "Huancavelica",
		geo_from_source = TRUE,
		on_farm = NA,
		is_survey = FALSE
	)
	sites$file <- NULL
	d <- merge(d, sites, by="trial_id")
	d <- d[order(d$record_id), ]

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

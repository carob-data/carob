# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: Micronutrient Concentration Assessment in Potato Varieties with Varied Tillage Treatments in Huancavelica, 2006

A micronutrient analysis was conducted on iron, zinc, and vitamin C using three potato varieties: Canchan, Peruanita, and Suytu shiri. This was done under a factorial design with three tillage treatments: Barcheccho, Chacma, and Chiwa, and two fertilizer treatments: guano and NPK, in the Ccasapata and Santa Rosa locality in the Huancavelica region.
"

	issues <- "
	Installation sheets state Two-way Factorial Design (12 reps, 2 treatments), whereas data are a 3-way factorial (3 varieties x 3 tillage x 2 fertilizers x 4 reps).
	Raw Minerals/VitaminC sheets list Huancavelica/Vilca, conflicting with Minimal/Identification sheets and source coordinates (GADM Acobamba/Paucara for Ccasapata; Huancavelica/Huancavelica for Santa Rosa).
"

	notes <- "
	Excel workbooks (.xls) used over lossy .txt exports (which strip '<' below-detection prefixes and drop 11 minerals in Ccasapata).
	Below-detection ICP-OES strings set to 0 per CIP fieldbook Notes rule_8 (Cr, Se, Pb, Co below detection in all samples).
	Andean tillage (Barbecho, Chacma, Chiwa) mapped to conventional, reduced tillage, and minimum tillage (originals kept in treatment).
	DW minerals converted mg/kg -> mg/g; yield_moisture from TMIN subsample DM%; redundant FW minerals and DW ascorbic acid omitted.
	Missing: yield, irrigated, on_farm; NPK and guano application rates.
	Not processed: 01_Fieldbook_*.txt through 04_Fieldbook_*.txt (lossy exports); 05_Material_list.txt, 06_Data_Dictionary.txt, summary/duplicate sheets.
	Not processed: TVIT Percentage Dry matter(%); Breeder Code or Collecting Number, Code laboratory (used for TMIN-TVIT merge).
"

	uri <- "doi:10.21223/NFVD8U"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		# Installation sheets report "Two-way Factorial Design" (data are 3 varieties x 3 tillage x 2 fertilizers x 4 reps)
		design = "Two-way Factorial Design",
		data_type = "experiment",
		treatment_vars = "variety;land_prep_method;fertilizer_type;OM_type",
		response_vars = "yield_moisture;tuber_Fe;tuber_Mn;tuber_B;tuber_Cu;tuber_Zn;tuber_Ca;tuber_Mg;tuber_K;tuber_P;tuber_S;tuber_Na;tuber_Al;tuber_Ti;tuber_Cr;tuber_Se;tuber_Pb;tuber_Cd;tuber_Mo;tuber_Co;tuber_Ni;vitamin_C",
		carob_contributor = NA,
		carob_LLM = "Gemini 3.1 Pro",
		carob_date = "202?-??-??",
		carob_completion = 95,
		carob_effort = 0
	)

	parse_num <- function(x) {
		z <- trimws(as.character(x))
		z[!nzchar(z) | z %in% c("NA", "-")] <- NA_character_
		# Below-detection results (e.g. "< 0.3", "< 5") are set to 0 per CIP fieldbook Notes rule_8
		z[grepl("^<", z)] <- "0"
		as.numeric(z)
	}

	read_cip_sheet <- function(fname, sheet) {
		f <- ff[basename(ff) == fname]
		raw <- carobiner::read.excel(f, sheet=sheet, col_names=FALSE, col_types="text")
		hdr <- which(trimws(as.character(raw[[1]])) == "Numeration")[1]
		out <- as.data.frame(raw[(hdr + 1L):nrow(raw), , drop=FALSE], stringsAsFactors=FALSE)
		names(out) <- trimws(as.character(raw[hdr, ]))
		out[!is.na(out$Numeration) & nzchar(trimws(out$Numeration)), , drop=FALSE]
	}

	process_site <- function(tmin_file, tvit_file, trial_id, adm2, adm3, location, elevation, latitude, longitude) {
		rm <- read_cip_sheet(tmin_file, "Minerals")
		rv <- read_cip_sheet(tvit_file, "VitaminC")

		# Standardize Andean tillage systems to terminag land_prep_method:
		# Barbecho = full soil-turning conventional tillage; Chacma = intermediate sod-turning reduced tillage;
		# Chiwa = minimum tillage directly in grassland turf (de Haan / CIP Huancavelica taxonomy)
		tillage_raw <- trimws(rm$Treatment)
		tillage_map <- c(
			"Barbecho" = "conventional",
			"Chacma" = "reduced tillage",
			"Chiwa" = "minimum tillage"
		)
		fert_raw <- trimws(rm$Treatment2)
		instn <- trimws(rm$INSTN)
		variety <- trimws(rm[["Accession name"]])

		dm <- data.frame(
			trial_id = trial_id,
			plot_id = paste0(trial_id, "_", trimws(rm$Numeration)),
			rep = as.integer(rm$REP),
			crop = "potato",
			variety = variety,
			variety_code = ifelse(grepl("^CIP", instn), instn, NA_character_),
			land_prep_method = unname(tillage_map[tillage_raw]),
			fertilizer_used = fert_raw == "NPK",
			fertilizer_type = ifelse(fert_raw == "NPK", "NPK", "none"),
			# Guano plots receive no inorganic fertilizer; NPK rates are unreported
			N_fertilizer = ifelse(fert_raw == "Guano", 0, NA_real_),
			P_fertilizer = ifelse(fert_raw == "Guano", 0, NA_real_),
			K_fertilizer = ifelse(fert_raw == "Guano", 0, NA_real_),
			OM_used = fert_raw == "Guano",
			OM_type = ifelse(fert_raw == "Guano", "guano", "none"),
			treatment = paste(variety, tillage_raw, fert_raw, sep="; "),
			country = "Peru",
			adm1 = "Huancavelica",
			adm2 = adm2,
			adm3 = adm3,
			location = location,
			elevation = elevation,
			latitude = latitude,
			longitude = longitude,
			geo_from_source = TRUE,
			# Planting/harvest dates and plot geometry from Installation sheets of all 4 .xls workbooks
			planting_date = "2006-11-14",
			harvest_date = "2007-05-08",
			plot_area = 28.35,
			plant_spacing = 35,
			row_spacing = 90,
			seed_density = round(90 / 28.35 * 10000),
			yield_part = "tubers",
			yield_moisture = 100 - parse_num(rm[["Percentage Dry matter(%)"]]),
			# Tuber dry-weight minerals converted from mg/kg DW to mg/g DW (terminag unit)
			tuber_Fe = parse_num(rm[["Fe (mg/kg,DW)"]]) / 1000,
			tuber_Mn = parse_num(rm[["Mn (mg/kg,DW)"]]) / 1000,
			tuber_B = parse_num(rm[["B (mg/kg,DW)"]]) / 1000,
			tuber_Cu = parse_num(rm[["Cu (mg/kg,DW)"]]) / 1000,
			tuber_Zn = parse_num(rm[["Zn (mg/kg,DW)"]]) / 1000,
			tuber_Ca = parse_num(rm[["Ca (mg/kg,DW)"]]) / 1000,
			tuber_Mg = parse_num(rm[["Mg (mg/kg,DW)"]]) / 1000,
			tuber_K = parse_num(rm[["K (mg/kg,DW)"]]) / 1000,
			tuber_P = parse_num(rm[["P (mg/kg,DW)"]]) / 1000,
			tuber_S = parse_num(rm[["S (mg/kg,DW)"]]) / 1000,
			tuber_Na = parse_num(rm[["Na (mg/kg,DW)"]]) / 1000,
			tuber_Al = parse_num(rm[["Al (mg/kg,DW)"]]) / 1000,
			tuber_Ti = parse_num(rm[["Ti (mg/kg,DW)"]]) / 1000,
			tuber_Cr = parse_num(rm[["Cr (mg/kg,DW)"]]) / 1000,
			tuber_Se = parse_num(rm[["Se (mg/kg,DW)"]]) / 1000,
			tuber_Pb = parse_num(rm[["Pb (mg/kg,DW)"]]) / 1000,
			tuber_Cd = parse_num(rm[["Cd (mg/kg,DW)"]]) / 1000,
			tuber_Mo = parse_num(rm[["Mo (mg/kg,DW)"]]) / 1000,
			tuber_Co = parse_num(rm[["Co (mg/kg,DW)"]]) / 1000,
			tuber_Ni = parse_num(rm[["Ni (mg/kg,DW"]]) / 1000,
			merge_key = paste(
				as.integer(rm$REP), variety, tillage_raw, fert_raw,
				sprintf("%.1f", as.numeric(rm[["Code laboratory"]]))
			),
			stringsAsFactors = FALSE
		)

		dv <- data.frame(
			merge_key = paste(
				as.integer(rv$REP), trimws(rv[["Accession name"]]),
				trimws(rv$Treatment), trimws(rv$Treatment2),
				sprintf("%.1f", as.numeric(rv[["Code laboratory"]]))
			),
			# Primary ascorbic acid measurement in mg/100g FW (terminag unit for vitamin_C)
			vitamin_C = parse_num(rv[["Ascorbic acid (mg/100g,FW)"]]),
			stringsAsFactors = FALSE
		)

		d_site <- merge(dm, dv, by="merge_key", all=TRUE, sort=FALSE)
		d_site$merge_key <- NULL
		d_site
	}

	# Coordinates, elevation, and GADM-consistent adm2/adm3 from Minimal & Identification sheets of the .xls files
	d1 <- process_site(
		tmin_file = "TMIN200611_CCASAP_Tillaje.xls",
		tvit_file = "TVIT200611_CCASAP_Tillaje.xls",
		trial_id = "Ccasapata_2006",
		adm2 = "Acobamba",
		adm3 = "Paucara",
		location = "Ccasapata",
		elevation = 3766,
		latitude = -12.7742,
		longitude = -74.7643
	)

	d2 <- process_site(
		tmin_file = "TMIN200611_HUANC_Santa_Rosa_Tillaje.xls",
		tvit_file = "TVIT200611_HUANC_Santa_Rosa_Tillaje.xls",
		trial_id = "SantaRosa_2006",
		adm2 = "Huancavelica",
		adm3 = "Huancavelica",
		location = "Santa Rosa",
		elevation = 3719,
		latitude = -12.78186,
		longitude = -74.94753
	)

	d <- rbind(d1, d2)
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

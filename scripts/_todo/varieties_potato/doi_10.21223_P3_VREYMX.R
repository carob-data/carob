# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# tuber_code_: tuber number on the sheet (not unique within a field).
# source_field_area_: area of the farmer source field (m2).
# seed_tuber_weight_: planted seed tuber fresh weight (g).
# sprout_number_: sprouts per seed tuber.
# emerged_: 1 if emerged at 45 days after planting, 0 otherwise.
# stem_number_: stems per plant.
# misshapen_: 1 if seed tuber was misshapen.
# mechanical_damage_: 1 if seed tuber was mechanically damaged.
# immature_: 1 if seed tuber was immature.
# defect_: physiological/mechanical tuber defect (cracking, misshapen, mechanical damage) in long table.
# defect_pct_: percentage severity or incidence for physiological/mechanical tuber defects.

carob_script <- function(path) {

"
Dataset for: Replication Data for: Potato crop health quality and yield losses in Ecuador

A survey and a field experiment were performed in Ecuador to: (1) determine the incidence and severity of seed borne pests affecting the seed health quality, (2) understand how altitude and seed sources affect seed health quality, and (3) identify the influence of the seed health quality on the yield. The survey was performed, in 2010, in three provinces: Bolivar, Chimborazo and Tungurahua at an altitude between 2751 and 3634 meters above the sea level (m.a.s.l). It consisted on collecting tubers from farmers' fields, and assesing the prevalence of seed borne pests, and mechanical and physiological problems per tuber collected. These tubers were later planted (October 2010-December 2011) in a field experiment at CIP-Quito (altitude of 3058 m.a.s.l). Growth variables, yield and production quality were registered per tuber at harvest. The general characteristics of farmer fields (e.g., geographic information, farmer's seed sources, potato varieties and field sizes) are described in the \"Fields_Geographic_locations\" sheet, and the detailed information about the survey and field experiment is available in the \"Losses_yield_determination\" sheet.
"

	issues <- "
	No fertilizer, irrigation, harvest date, or CIP-Quito coordinates.
	I_Agrietamiento has one value above 100 (140%), kept as recorded in defect_pct_.
	"

	notes <- "
	Coordinates and source_field_area_ refer to the 11 farmer source fields (geo_from_source = TRUE); grow-out at CIP-Quito (3058 m) has no plot area/spacing to convert progeny weights (g/plant) to kg/ha.
	Geographic sheet does not number the two Calerita de Santa Rosa fields; sheet order is mapped to Localidad 4 and 5.
	One Altura entry (108.5, row 1283) was clearly entered in cm rather than m (all others <= 1.18 m) and is stored as 108.5 cm.
	Not processed: Losses yield determination.xls: progeny per-plant tuber counts (Num_prim..Num_cuar) and per-plant weights in g/plant (P_prim..P_cuar) dropped because plot area/spacing at CIP-Quito is absent; Brote (undocumented) and CIC (quality index without formula).
	Not processed: Dictionary.xlsx: codebook.
	"

	uri <- "doi:10.21223/P3/VREYMX"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP; INIAP; ESPOCH; UCE",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "variety",
		response_vars = "plant_height;disease_incidence;disease_severity;pest_incidence;pest_severity",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 80,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "Losses yield determination.xls"]
	r1 <- carobiner::read.excel(f1, col_types="text")
	f2 <- ff[basename(ff) == "Field geographic locations.xlsx"]
	r2 <- carobiner::read.excel(f2)
	num <- function(x) {
		x <- trimws(as.character(x))
		x[!nzchar(x) | x %in% c("NA", ".")] <- NA_character_
		as.numeric(x)
	}
	flag <- function(x) as.integer(num(x))
	dms <- function(x) {
		x <- trimws(as.character(x))
		hem <- substr(x, 1, 1)
		p <- strsplit(trimws(gsub("[^0-9.]+", " ", x)), " +")
		deg <- vapply(p, function(z) {
			z <- as.numeric(z)
			z[1] + z[2] / 60 + z[3] / 3600
		}, numeric(1))
		ifelse(hem %in% c("S", "W"), -deg, deg)
	}

	prov <- trimws(as.character(r2$Province))
	prov[!nzchar(prov)] <- NA_character_
	for (i in seq_along(prov)[-1]) {
		if (is.na(prov[i])) prov[i] <- prov[i - 1]
	}
	# localidad 1 to 11, in the dictionary order, pointing at geographic-sheet rows
	geo_row <- c(1, 3, 2, 5, 6, 8, 10, 11, 7, 4, 9)
	area_col <- grep("^Area", names(r2), value=TRUE)[1]
	sites <- data.frame(
		loc_id_ = seq_along(geo_row),
		adm1 = carobiner::fix_name(prov[geo_row], "title"),
		location = carobiner::fix_name(as.character(r2[["Community name"]])[geo_row], "title"),
		elevation = as.numeric(r2$Altitude[geo_row]),
		latitude = dms(r2$Latitude)[geo_row],
		longitude = dms(r2$Longitude)[geo_row],
		seed_source = trimws(as.character(r2[["Seed source"]][geo_row])),
		source_field_area_ = as.numeric(r2[[area_col]][geo_row])
	)
	varmap <- c(
		"1"="Dolores",
		"2"="Única",
		"3"="INIAP-Fripapa",
		"4"="Chaucha Roja",
		"5"="INIAP-Gabriela",
		"6"="INIAP-Yana Shungo"
	)
	variety <- unname(varmap[trimws(r1$Variedad)])
	loc <- as.integer(r1$Localidad)
	alt <- num(r1$Altura)

	d <- data.frame(
		record_id = seq_len(nrow(r1)),
		loc_id_ = loc,
		trial_id = paste0("F", loc),
		crop = "potato",
		variety = variety,
		treatment = variety,
		plot_id = paste(loc, seq_len(nrow(r1)), sep="-"),
		tuber_code_ = trimws(r1$Numero),
		country = "Ecuador",
		planting_date = "2010-10",
		seed_tuber_weight_ = num(r1$Peso),
		sprout_number_ = num(r1$NumBrote),
		emerged_ = flag(r1$Emerg),
		stem_number_ = num(r1$Num_tallos),
		plant_height = ifelse(alt > 10, alt, alt * 100),
		misshapen_ = flag(r1$Deformidad),
		mechanical_damage_ = flag(r1$D_mecanico),
		immature_ = flag(r1$Pelona),
		stress = "pests;disease",
		on_farm = TRUE,
		is_survey = TRUE,
		geo_from_source = TRUE
	)
	d <- merge(d, sites, by="loc_id_", all.x=TRUE, sort=FALSE)
	d <- d[order(d$record_id), ]
	d$loc_id_ <- NULL

	# Seed-tuber virus ELISA (0/1 -> 0/100% incidence), disease, pest, and defect records in long table
	virus_specs <- list(
		list("PVX", "potato virus X"),
		list("PVY", "potato virus Y"),
		list("PVS", "potato virus S"),
		list("PLRV", "potato leafroll virus"),
		list("PVA", "potato virus A"),
		list("APLV", "Andean potato latent virus"),
		list("APMoV", "Andean potato mottle virus"),
		list("PYVV", "potato yellow vein virus")
	)
	vparts <- lapply(virus_specs, function(sp) {
		val <- flag(r1[[sp[[1]]]])
		keep <- !is.na(val)
		data.frame(
			record_id = d$record_id[keep],
			order = 1L,
			timing = "seed",
			disease = sp[[2]],
			disease_incidence = as.character(val[keep] * 100)
		)
	})

	# kind: "disease", "pest", or "defect"; measure: "severity" or "incidence"
	specs <- list(
		list("Pie_Negro", "seed", 1L, "disease", "black leg", "severity"),
		list("Agrietamiento", "seed", 1L, "defect", "cracking", "severity"),
		list("Rhizoctoniasis", "seed", 1L, "disease", "black scurf", "severity"),
		list("Fusariosis", "seed", 1L, "disease", "fusarium", "severity"),
		list("Mancha_plateada", "seed", 1L, "disease", "silver scurf", "severity"),
		list("Ronia", "seed", 1L, "disease", "powdery scab", "severity"),
		list("Gusano_blanco", "seed", 1L, "pest", "Andean potato weevil", "severity"),
		list("Polilla", "seed", 1L, "pest", "potato tuber moth", "severity"),
		list("Cutzo", "seed", 1L, "pest", "white grub", "severity"),
		list("Gusano_alambre", "seed", 1L, "pest", "wireworm", "severity"),
		list("Pulguilla", "seed", 1L, "pest", "flea beetle", "severity"),
		list("S_Rhizoc", "progeny", 2L, "disease", "black scurf", "severity"),
		list("S_Fusarium", "progeny", 2L, "disease", "fusarium", "severity"),
		list("S_Gusano_blanco", "progeny", 2L, "pest", "Andean potato weevil", "severity"),
		list("S_Cutzo", "progeny", 2L, "pest", "white grub", "severity"),
		list("S_Agrietamiento", "progeny", 2L, "defect", "cracking", "severity"),
		list("I_Deformes", "progeny", 2L, "defect", "misshapen", "incidence"),
		list("I_Danio_Mec", "progeny", 2L, "defect", "mechanical damage", "incidence"),
		list("I_Erwinia", "progeny", 2L, "disease", "black leg", "incidence"),
		list("I_Rhizoc", "progeny", 2L, "disease", "black scurf", "incidence"),
		list("I_Fusarium", "progeny", 2L, "disease", "fusarium", "incidence"),
		list("I_Gusano_blanco", "progeny", 2L, "pest", "Andean potato weevil", "incidence"),
		list("I_Cutzo", "progeny", 2L, "pest", "white grub", "incidence"),
		list("I_Agrietamiento", "progeny", 2L, "defect", "cracking", "incidence")
	)
	parts <- lapply(specs, function(sp) {
		val <- r1[[sp[[1]]]]
		if (sp[[1]] == "Rhizoctoniasis") val[trimws(val) == "0,1"] <- "0.1"
		pct <- num(val)
		keep <- !is.na(pct)
		out <- data.frame(
			record_id = d$record_id[keep],
			order = sp[[3]],
			timing = sp[[2]]
		)
		if (sp[[4]] == "disease") {
			out$disease <- sp[[5]]
			if (sp[[6]] == "severity") {
				out$disease_severity <- as.character(pct[keep])
				out$severity_scale <- "0-100"
			} else {
				out$disease_incidence <- as.character(pct[keep])
			}
		} else if (sp[[4]] == "pest") {
			out$pest_species <- sp[[5]]
			if (sp[[6]] == "severity") {
				out$pest_severity <- as.character(pct[keep])
			} else {
				out$pest_incidence <- as.integer(round(pct[keep]))
			}
		} else {
			out$defect_ <- sp[[5]]
			out$defect_pct_ <- pct[keep]
		}
		out
	})
	long <- do.call(carobiner::bindr, c(vparts, parts))
	rownames(d) <- NULL
	rownames(long) <- NULL

	carobiner::write_files(path, meta, d, long=long, issues = issues, notes = notes)
}

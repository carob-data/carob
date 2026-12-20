# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# village_code_: village code (VIL)
# season_code_: season code (SSN), not documented
# N_straight_: elemental N from straight N fertilizers (kg/ha)
# NP_nutrients_: N + P2O5 from NP fertilizers (kg/ha)
# NPK_nutrients_: N + P2O5 + K2O from NPK fertilizers (kg/ha)
# pesticide_times_: number of sprays

carob_script <- function(path) {

"
A Survey on Livelihood System of Rural Household in the Philippines

The study examines the changes in the livelihood of the rural household that comprises data on household's basic information, migration, landholdings, costs and return of rice production, sources of income, borrowing, lending, assets holding, decision making in farming, calamity and accident and the coping mechanism, Integrated Pest Management (IPM), formal and informal relationship with different agencies/institutions, and about trust and sociability.
"

	issues <- "
	No coordinates. Village codes 1-3 are not documented (the manual only names Pandan, Dingle, Iloilo, here assumed to be code 4); probably the TIDP villages (Tubuan, Gabaldon, Signe), see doi:10.7910/DVN/26294. Kept as village_code_.
	Season codes (SSN 1, 2, 3) are not documented: season not mapped (season_code_).
	N/P/K rates not computed: NP and NPK nutrient totals would need the product grades (16-20-0 and 14-14-14 are the most common FRTYPE entries, but others are listed).
	Rice variety codes (RVAR) have no code list; kept as variety_code.
	COSRET2-M has a separate \"PANDAN\" sheet with a different layout; the \"All\" sheet is used. Duplicate household x village x season records are reduced to the first.
	OPAR (parcel characteristics and wet/dry/third crop harvests) not used: crop codes are undocumented and it cannot be linked to seasons in COSRET.
	Labour (family and hired days per operation) not mapped: most entries are empty, the per ha sum has a median of 1.5 days/ha, and some values are very large (1000 days).
	Extreme values not removed: yield up to 57.6 t/ha and seed rate up to 5333 kg/ha on small parcels.
	write_files: no coordinates; out of bounds seed_rate; high rice yield; NA yield.
	Unmapped: all other modules (HUCAP, ASSETS, BORROW, LENDNG, EMPINC1-4, INCHMSTD, INCLDMCH, IPM, LABMDYS, PRODISP, MKTCRP, LIVESTK, TRUST, ...).
	"

	notes <- "
	Household-head characteristics are from the household module matched by survey household ID.
	IRRI/FASID/TODAI survey on the livelihood system of rural households in the Philippines, 2000-01 (Laguna, Nueva Ecija and Iloilo provinces).
	Codes from \"Coding Manual LIVELIHOOD Phils_2000-01.docx\".
	One row per household x season rice crop from the costs and returns files COSRET4-M (harvest, threshing, production in kg, price), joined with COSRET1-M (land preparation, crop establishment, seed), COSRET2-M (fertilizer, irrigation) and COSRET3-M (weeding, pesticide) by household, village and season (sheet \"All\").
	Area in ha.
	Fertilizer: NKG is elemental N from straight N fertilizers (NPR, its price per kg, equals the urea price / 0.46), NPKG is N + P2O5 from NP fertilizers (16-20-0: 18 kg per 50 kg bag) and NPKKG is N + P2O5 + K2O from NPK fertilizers (14-14-14). Kept as new variables (kg/ha).
	Negative values (-99) are missing values.
	Not processed: ANEQUIP.xls: not read. sheet All: Filename : ANEQUIP. Observation records are missing from d until this file is standardized.
	Not processed: BNEEDS.xls: not read. sheet ALL: Filename :BNEEDS. Observation records are missing from d until this file is standardized.
	Not processed: CAL-AC-M.xls: not read. sheet All: Filename:  CAL-AC-M. Observation records are missing from d until this file is standardized.
	Not processed: CONSDRBL-M.xls: not read. sheet TUBUAN (of 4): Filename:  CONSDRBL-M. Observation records are missing from d until this file is standardized.
	Not processed: CURRENT-M.xls: not read. sheet All: Filename: CURRENT-M. Observation records are missing from d until this file is standardized.
	Not processed: DECISION-M.xls: not read. sheet All: Filename:  DECISION-M. Observation records are missing from d until this file is standardized.
	Not processed: EMPINC1-M.xls: not read. sheet All: Filename : EMPINC1-M. Observation records are missing from d until this file is standardized.
	Not processed: EMPINC2-M.xls: not read. sheet All: Filename : EMPINC2-M. Observation records are missing from d until this file is standardized.
	Not processed: EMPINC3-M.xls: not read. sheet All: Filename : EMPINC3-M. Observation records are missing from d until this file is standardized.
	Not processed: EMPINC4-M.xls: not read. sheet All: Filename: EMPINC4. Observation records are missing from d until this file is standardized.
	Not processed: EMPLOY4D-M.xls: not read. sheet All: Filename : EMPLOY4D-M. Observation records are missing from d until this file is standardized.
	Not processed: HHESTB.xls: not read. sheet All: Filename : HHESTB. Observation records are missing from d until this file is standardized.
	Not processed: HHESTBSN.xls: not read. sheet Sheet1 (of 3): Filename : HHESTBSN. Observation records are missing from d until this file is standardized.
	Not processed: HLTPROB.xls: not read. sheet All: Filename:  HLTPROB. Observation records are missing from d until this file is standardized.
	Not processed: INFLUENCE.xls: not read. sheet all: Filename : INFLUENCE. Observation records are missing from d until this file is standardized.
	Not processed: LANDOWN.xls: not read. sheet LANDOWN: Filename:  LANDOWN. Observation records are missing from d until this file is standardized.
	Not processed: MEMOUT.xls: not read. sheet All: Filename:  MEMOUT. Observation records are missing from d until this file is standardized.
	Not processed: MISECON.xls: not read. sheet All: Filename :MISCECON. Observation records are missing from d until this file is standardized.
	Not processed: OTHERBUS-M.xls: not read. sheet All: Filename:  OTHERBUS. Observation records are missing from d until this file is standardized.
	Not processed: PAWNIN.xls: not read. sheet All: Filename:    PAWNIN. Observation records are missing from d until this file is standardized.
	Not processed: PORFARM.xls: not read. sheet All: Filename:    PORFARM. Observation records are missing from d until this file is standardized.
	Not processed: Project details.xlsx: not read. sheet PROJECT: Title of the Study, ...2, A Survey on Livelihood System of Rural Household in the Philippines. Observation records are missing from d until this file is standardized.
	Not processed: RENTOPOR.xls: not read. sheet All: Filename:    RENTOPOR. Observation records are missing from d until this file is standardized.
	Not processed: RENTOUT.xls: not read. sheet All: Filename:    RENTOUT. Observation records are missing from d until this file is standardized.
	Not processed: ROLES.xls: not read. sheet All: Filename:  ROLES. Observation records are missing from d until this file is standardized.
	Not processed: STRUCTR.xls: not read. sheet All: Filename : STRUCTR. Observation records are missing from d until this file is standardized.
	"

	uri <- "doi:10.7910/DVN/26227"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "IRRI",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = NA,
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6",
		carob_completion = 30,
		carob_effort = 0
	)

	# header row is the row starting with HHNO
	fHh <- ff[basename(ff) == "HUCAP.xls"]
	rd <- function(fname) {
		f <- ff[basename(ff) == fname]
		r <- carobiner::read.excel(f, sheet="All", col_names=FALSE, .name_repair="minimal")
		h <- which(grepl("^HHNO", r[[1]]))[1]
		nms <- make.unique(as.character(unlist(r[h, ])))
		r <- r[-(1:h), ]
		names(r) <- nms
		r <- r[grepl("^[0-9]+$", r$HHNO), ]
		r[!duplicated(paste(r$HHNO, r$VIL, r$SSN)), ]
	}
	num <- function(x) {
		x <- trimws(as.character(x))
		x[!grepl("^-?[0-9]*\\.?[0-9]+$", x)] <- NA
		x <- as.numeric(x)
		x[x < 0] <- NA
		x
	}
	sumNA <- function(x) {
		m <- sapply(x, num)
		ifelse(rowSums(!is.na(m)) > 0, rowSums(m, na.rm=TRUE), NA)
	}

	r4 <- rd("COSRET4-M.xls")
	rHh <- carobiner::read.excel(fHh, sheet="All", skip=5, col_types="text", na=c("", "."))
	k <- paste(r4$HHNO, r4$VIL, r4$SSN)
	m <- function(x) x[match(k, paste(x$HHNO, x$VIL, x$SSN)), ]
	r1 <- m(rd("COSRET1-M.xls"))
	r2 <- m(rd("COSRET2-M.xls"))
	r3 <- m(rd("COSRET3-M.xls"))

	ha <- num(r4$AREA)
	ha[ha == 0] <- NA
	vil <- num(r4$VIL)

	d <- data.frame(
		hhid = paste(vil, num(r4$HHNO), sep="_"),
		village_code_ = vil,
		season_code_ = num(r4$SSN),
		crop = "rice",
		variety_code = as.character(num(r1$RVAR)),
		field_size = ha,
		yield = num(r4$PRODKG) / ha,
		crop_price = num(r4$PRICEKG),
		land_prep_times = as.integer(num(r1$NUMTILL)),
		seed_rate = num(r1$AMTSEED) / ha,
		seed_cost = num(r1$SEDCOST) / ha,
		N_straight_ = num(r2$NKG) / ha,
		NP_nutrients_ = num(r2$NPKG) / ha,
		NPK_nutrients_ = num(r2$NPKKG) / ha,
		irrigation_cost = sumNA(r2[, c("IRGCOST", "IRGGOV")]) / ha,
		weeding_times = as.integer(num(r3$NOWEED)),
		herbicide_cost = num(r3$HRBCOST) / ha,
		pesticide_cost = num(r3$PSTICOST) / ha,
		pesticide_times_ = num(r3$NUMSP),
		currency = "PHP",
		yield_part = "grain",
		country = "Philippines"
	)
	irg <- num(r2$IRGSRC)
	d$irrigation_source <- c("canal", "unknown", "none")[match(irg, 1:3)]
	d$irrigation_lifting <- c("gravity", "motorized pump", NA)[match(irg, 1:3)]
	d$irrigated <- ifelse(is.na(d$irrigation_source), NA, d$irrigation_source != "none")
	d$location <- ifelse(vil %in% 4, "Pandan", NA)
	d$adm2 <- ifelse(vil %in% 4, "Dingle", NA)
	d$adm1 <- ifelse(vil %in% 4, "Iloilo", NA)
	d$latitude <- ifelse(vil %in% 4, 10.9964, NA_real_)
	d$longitude <- ifelse(vil %in% 4, 122.6717, NA_real_)
	d$geo_from_source <- FALSE
	d$crop_price[d$crop_price %in% 0] <- NA
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	# Retain a household-level value only when the source has one distinct head record.
	rHead <- rHh[rHh$RLHH %in% "1", ]
	dHh <- data.frame(
		hhid = paste(as.integer(rHead$VILL), as.integer(rHead$HHNO), sep="_"),
		age = as.numeric(rHead$AGE),
		sex = unname(c("1"="male", "2"="female")[trimws(rHead$GNDR)]),
		education_years = as.numeric(replace(rHead$EDUCYR, rHead$EDUCYR %in% c("?", "6!"), NA_character_))
	)
	dHh <- unique(dHh[!is.na(dHh$hhid), ])
	repeated <- duplicated(dHh$hhid) | duplicated(dHh$hhid, fromLast=TRUE)
	dHh <- dHh[!repeated, ]
	d <- merge(d, dHh, by="hhid", all.x=TRUE, sort=FALSE)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}

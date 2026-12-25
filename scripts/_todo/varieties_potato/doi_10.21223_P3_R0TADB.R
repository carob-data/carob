# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# virus_symptoms: symptoms observed and ELISA result of one greenhouse inoculation, as recorded

carob_script <- function(path) {

"
Dataset for: Standard Evaluation Trial for Potato Virus X

Potato virus X (PVX) although less important alone, is commonly found in combined infections with other viruses thereby increasing the disease effect. PVX is easily transmitted by contact through knives; secateurs or movement of equipment, people and animals across a field. As PVY three different types of resistance to PVX have recognize: Extreme resistance, hypersensitive and relative resistance. Plants infected by PVX symptoms include mild leaf mottle or yellow mosaic between veins.
Field evaluation trials for relative resistance requires the testing material to be exposed to virus infection during two seasons in a location and season of high aphid population and virus incidence. The extreme resistance test is conducted under greenhouse conditions to complement the whole set of evaluations. A total of 319 advanced clones divided into 6 Subset was evaluated until now showing the percentage of field infection and extreme resistance results turning out on six levels of resistance: Hypersensitive, highly susceptible, susceptible, resistant and extreme resistance. The interpretation of these evaluations provides important information to guide potato breeding and selection programs, as well as for the recommendation of varieties for specific uses.
"

issues <- "
	Dataverse names CIP La Molina but links no site to rows or trials, so no coordinates are assigned.
	Greenhouse symptom text has typos (\"Ncrotic spots\", Spanish \"Mosaico\"); kept as recorded.
	Abstract announces 319 clones, the sheet has 317.
"

notes <- "
	Sheet \"Potato Virus X\" has 317 clone rows and 16 control rows whose trait columns shift one to the right.
	Control rows give the check class (variety_traits), the CIP number (variety_code) and the cultivar name (variety).
	virus_severity is the reaction type, lowercased, on the SES 7 point scale of the dictionary.
	The 3 field infection trials and the 2 greenhouse inoculations are repeated readings, stacked in long by method and order.
	Greenhouse symptoms are lowercased and spaces around \"/\" removed; the wording is kept as recorded.
	Primary Trait is kept as written, so variety_population has both \"Virus\" (82) and \"virus\" (1).
	MISSING
	Yield, planting and harvest dates, fertilizer and irrigation are not reported in this dataset.
	NOT PROCESSED
	Data_Dictionary.xls: codebook.
"

	uri <- "doi:10.21223/P3/R0TADB"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "virus_severity;disease_incidence;virus_symptoms",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "Potato Virus X.xls"]
	# three header rows, a main block, a blank row, three more header rows and a control block
	r <- carobiner::read.excel(f, sheet="Potato Virus X", col_names=FALSE, col_types="text", na=c("", "NA", "Pend", "-", "."))

	clean <- function(x) {
		x <- trimws(gsub("\u00a0", " ", as.character(x), fixed=TRUE))
		x[!nzchar(x)] <- NA_character_
		x
	}

	# main block: Set, Clone, Primary Trait, 3 field trials, 2 greenhouse inoculations, reaction type.
	# control block: Set, check class, CIP Number, Cultivar Name, and the same six trait columns one to the right.
	stack_block <- function(x, off) {
		data.frame(
			set = clean(x[[1]]),
			class = if (off == 1L) clean(x[[2]]) else NA_character_,
			code = clean(x[[2 + off]]),
			name = if (off == 1L) clean(x[[4]]) else clean(x[[2]]),
			population = if (off == 1L) NA_character_ else clean(x[[3]]),
			infection1 = clean(x[[4 + off]]),
			infection2 = clean(x[[5 + off]]),
			infection3 = clean(x[[6 + off]]),
			greenhouse1 = clean(x[[7 + off]]),
			greenhouse2 = clean(x[[8 + off]]),
			reaction = clean(x[[9 + off]])
		)
	}
	b <- rbind(
		stack_block(r[grepl("^CIP[0-9]", clean(r[[2]])), ], 0L),
		stack_block(r[grepl("^CIP[0-9]", clean(r[[3]])), ], 1L)
	)

	d <- data.frame(
		record_id = seq_len(nrow(b)),
		trial_id = paste0("set", b$set),
		plot_id = paste0("set", b$set, "-", b$code),
		crop = "potato",
		variety = b$name,
		variety_code = b$code,
		variety_population = b$population,
		variety_traits = tolower(b$class),
		treatment = b$name,
		disease = "potato virus X",
		stress = "disease",
		virus_severity = tolower(b$reaction),
		severity_scale = ifelse(is.na(b$reaction), NA_character_, "1-7"),
		country = "Peru",
		on_farm = FALSE,
		is_survey = FALSE,
		geo_from_source = FALSE
	)
	stopifnot(!anyDuplicated(d$plot_id))

	stack_reading <- function(cols, method, variable) {
		v <- unlist(b[cols], use.names=FALSE)
		out <- data.frame(
			record_id = rep(d$record_id, length(cols)),
			order = rep(seq_along(cols), each=nrow(b)),
			method = method
		)
		out[[variable]] <- v
		out[!is.na(v), ]
	}
	long <- carobiner::bindr(
		stack_reading(c("infection1", "infection2", "infection3"), "natural field infection", "disease_incidence"),
		stack_reading(c("greenhouse1", "greenhouse2"), "greenhouse inoculation", "virus_symptoms")
	)
	long$disease_incidence <- as.character(round(as.numeric(long$disease_incidence), 2))
	long$virus_symptoms <- gsub(" */ *", "/", tolower(long$virus_symptoms))
	rownames(long) <- NULL
	stopifnot(!anyDuplicated(long[, c("record_id", "method", "order")]))

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}

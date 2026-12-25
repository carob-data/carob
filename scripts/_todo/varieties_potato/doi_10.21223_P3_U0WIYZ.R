# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# trial_number: number of the bacterial wilt trial (1, 2 or 3) a reading comes from

carob_script <- function(path) {

"
Dataset for: Standard evaluation trial for bacterial wilt (BW) resistance documentation of CIP advanced breeding clones

Bacterial wilt (BW) or brown rot is caused by the bacteria Ralstonia solanacearum (Smith), previously called Pseudomonas solanacearum. The disease is a major constraint to potato production in most tropical and subtropical regions and a threat to the potato seed industry in European countries (EPPO/CABI 1997; Elphinstone 2005). Latent infection is responsible for spread of the disease and overcoming of resistance. Disease symptoms include wilting, stunting and yellowing of the foliage and external symptoms on the tuber are visible at the harvest when infection is severe. Tuber symptoms are often described as brown rot. Clones or varieties are evaluated in fields naturally infested by R. solanacearum or inoculated with the bacteria. Wilt severity is evaluated using a three point scale (1=healthy plant, 2= below or equal to 50% plan wilted, 3= above 50% plant wilted and eventually dead). Al harvest, the percentage of symptomatic tubers is computed by recording the number of symptomatic tubers and the number of the healthy looking tubers in all plants of the experimental unit. To measure latent infections of tubers only asymptomatic tubers of selected clones are analyzed infecting with bacteria. For each clone and over all replications, a minimum of 30 tubers of any size above 30mm and without visible symptoms is selected and random in the field. Individual asymptomatic tuber are analyzed with the ELISA test or NCM- ELISA.
"

issues <- "
	Dataverse lists Carhuaz and La Molina but links neither to rows, so no coordinates are assigned.
	Abstract says wilt severity is a 3 point scale, the dictionary a 5 point scale with 6 classes; data reach 5.
	CIP393617.1 has wilt severity 0 in the first trial, below the scale minimum; kept as reported.
"

notes <- "
	Sheet \"Bacterial Wilt\" has 205 clone rows and 11 control rows whose trait columns shift one to the right.
	Control rows give the check class (variety_traits), the CIP number (variety_code) and the cultivar name (variety).
	Control CIP numbers are stored as numbers (720118, 380389.09999999998); prefixed to CIP720118 and CIP380389.1.
	long holds the 3 wilt severity evaluations of each of the 3 trials and the 2 tuber infection percentages, keyed by method.
	Percent symptomatic tubers belongs to the first trial, percent latent infection to no single trial.
	4 clones of sets 3 and 4 are \"Pend\" (pending) throughout; the rows are kept without measurements.
	MISSING
	Yield, planting and harvest dates, fertilizer and irrigation are not reported in this dataset.
	NOT PROCESSED
	Reaction Type (column 22), the overall resistance class of the clone; the dictionary names a \"SES 5 pt scale\" but lists six classes (extreme resistant to highly susceptible), and the severity readings it summarizes are in long.
	Derived wilt severity summaries: Aver., Last Evaluation Mean and Max., # eval, Mean All Evaluation.
	Standard Evaluation Trial for Bacterial Wilt Resistance Dictionary.xls: codebook.
"

	uri <- "doi:10.21223/P3/U0WIYZ"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "disease_severity;disease_incidence",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5",
		carob_completion = 85
	)

	f <- ff[basename(ff) == "Standard Evaluation Trial for Bacterial Wilt Resistance Data.xls"]
	# two header rows, a main block, a blank row, two more header rows and a control block
	r <- carobiner::read.excel(f, sheet="Bacterial Wilt", col_names=FALSE, col_types="text", na=c("", "NA", "Pend", "-", "."))

	clean <- function(x) {
		x <- trimws(gsub("\u00a0", " ", as.character(x), fixed=TRUE))
		x[!nzchar(x)] <- NA_character_
		x
	}

	# main block: Set, Clone, Primary Trait, then per trial Ev.1-3 and Aver. (4-7, 9-12, 13-16),
	# % Tot. Infect. Tubers of the first trial (8), Last Evaluation Mean/Max (17-18), # eval (19),
	# Mean All Evaluation (20), and Tuber Latent Infection (21).
	# control block: Set, check class, CIP Number, Cultivar Name, the same trial columns one to the
	# right, and no "# eval" column, so columns 20-22 are not shifted.
	stack_block <- function(x, off) {
		ev <- c(4:6, 9:11, 13:15) + off
		out <- data.frame(
			set = clean(x[[1]]),
			class = if (off == 1L) clean(x[[2]]) else NA_character_,
			code = clean(x[[2 + off]]),
			name = if (off == 1L) clean(x[[4]]) else clean(x[[2]]),
			population = if (off == 1L) NA_character_ else clean(x[[3]]),
			tubers = clean(x[[8 + off]]),
			latent = clean(x[[21]])
		)
		out[paste0("wilt", 1:9)] <- lapply(ev, function(i) clean(x[[i]]))
		out
	}
	b <- rbind(
		stack_block(r[grepl("^CIP", clean(r[[2]])), ], 0L),
		stack_block(r[grepl("^[0-9]", clean(r[[3]])), ], 1L)
	)
	# control CIP numbers are stored as numbers, with the float noise of a one decimal clone number
	code <- b$code
	i <- !is.na(code) & !grepl("^CIP", code)
	code[i] <- paste0("CIP", sub("\\.$", "", sub("0+$", "", sprintf("%.2f", as.numeric(code[i])))))

	d <- data.frame(
		record_id = seq_len(nrow(b)),
		trial_id = paste0("set", b$set),
		plot_id = paste0("set", b$set, "-", code),
		crop = "potato",
		variety = b$name,
		variety_code = code,
		variety_population = b$population,
		variety_traits = tolower(b$class),
		treatment = b$name,
		disease = "bacterial wilt",
		pathogen = "Ralstonia solanacearum",
		stress = "disease",
		country = "Peru",
		on_farm = FALSE,
		is_survey = FALSE,
		geo_from_source = FALSE
	)
	stopifnot(!anyDuplicated(d$plot_id))

	# the 3 evaluations of each of the 3 trials, and the two tuber infection percentages
	wilt <- data.frame(
		record_id = rep(d$record_id, 9),
		trial_number = rep(rep(1:3, each=3), each=nrow(b)),
		order = rep(rep(1:3, 3), each=nrow(b)),
		method = "visual wilt severity",
		disease_severity = unlist(b[paste0("wilt", 1:9)], use.names=FALSE),
		severity_scale = "1-6"
	)
	tubers <- data.frame(
		record_id = rep(d$record_id, 2),
		trial_number = rep(c(1L, NA_integer_), each=nrow(b)),
		order = 1L,
		method = rep(c("symptomatic tubers at harvest", "latent tuber infection by NCM-ELISA"), each=nrow(b)),
		disease_incidence = c(b$tubers, b$latent)
	)
	long <- carobiner::bindr(wilt[!is.na(wilt$disease_severity), ], tubers[!is.na(tubers$disease_incidence), ])
	long$disease_severity <- as.character(round(as.numeric(long$disease_severity), 2))
	long$disease_incidence <- as.character(round(as.numeric(long$disease_incidence), 2))
	rownames(long) <- NULL
	stopifnot(!anyDuplicated(long[, c("record_id", "method", "trial_number", "order")]))

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}

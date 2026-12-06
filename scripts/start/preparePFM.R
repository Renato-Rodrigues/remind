# Make a REMIND run folder self-contained for the PFM coupling.
#
# The coupling is invoked from GAMS as `Rscript -e 'pfm::iterativePFM()'`, whose
# working directory IS the run folder. Everything it needs therefore lives under
# <run>/pfm/ and is addressed RELATIVELY, so the folder can be moved, archived or
# re-run on another machine without editing a path. Nothing outside the run folder is
# read at coupling time.
#
# This replaces putting PFM settings in REMIND's own .Rprofile: that file is shared
# with every non-coupled run, is not per-scenario, and would have carried absolute
# paths. Called from submit.R after the standard files2export copy.

preparePFM <- function(cfg, verbose = TRUE) {
  say <- function(...) if (isTRUE(verbose)) cat("[preparePFM] ", ..., "
", sep = "")

  # Settings come from cfg$pfm (default.cfg, overridable per scenario). Every field
  # has a working default, so a coupled run needs NO environment set up at all. The
  # PFM_* variables still win if present - handy for a one-off experiment - but
  # nothing depends on them, and a fresh shell is never a reason for a run to fail.
  p <- cfg$pfm %||% list()
  gv <- function(field, env, default) {
    v <- Sys.getenv(env, "")
    if (nzchar(v)) return(v)
    if (!is.null(p[[field]]) && nzchar(as.character(p[[field]]))) return(p[[field]])
    default
  }
  sourceDir <- gv("source", "PFM_SOURCE", "../../output/remind-inputs")

  # --- settings DERIVED from the REMIND run, not restated -----------------------
  # Anything REMIND already knows is taken from REMIND. A second place to write the
  # same fact is a second place for it to be wrong, and this coupling has already
  # produced one silently-wrong configuration that way.
  #
  # SSP: cm_GDPpopScen is the run's GDP/population scenario, and the final-energy
  # weights must be projected under the SAME one or they describe a different world.
  ssp <- as.character(cfg$gms$cm_GDPpopScen %||% "")
  ssp <- if (nzchar(ssp)) sub("^gdp_", "", ssp) else gv("ssp", "PFM_SSP", "SSP2")
  # Institution-projection rule (cfg$pfmInstitutions, scenario column `pfmInstitutions`).
  institutions <- as.character(cfg$pfmInstitutions %||% "")
  if (!nzchar(institutions)) institutions <- "storyline"
  if (!institutions %in% c("storyline", "convergence", "hold", "gapclosure", "gapclosureAndrijevic")) {
    stop("preparePFM: cfg$pfmInstitutions must be storyline, convergence, hold, gapclosure or gapclosureAndrijevic, got '",
         institutions, "'")
  }
  # How REMIND's fossil rents are valued for a group with fossil rents in its panel (pfm ADR 0061): the region's own
  # price (default) or the world price (the sensitivity). Scenario column `pfmRentsPrice`; written only when set.
  rentsPrice <- as.character(cfg$pfmRentsPrice %||% "")
  if (length(rentsPrice) != 1 || is.na(rentsPrice)) rentsPrice <- ""
  if (nzchar(rentsPrice) && !rentsPrice %in% c("regional", "world")) {
    stop("preparePFM: cfg$pfmRentsPrice must be regional or world, got '", rentsPrice, "'")
  }
  # Where the reference price P_ref comes from: input_ref.gdx (default, path_gdx_ref) or input_refpolicycost.gdx
  # (path_gdx_refpolicycost). A sequential step fixes its past to the previous step through path_gdx_ref, so it reads
  # the current-policy price from the policy-cost reference instead. The GAMS switch cm_pfmRefPrice decides, because
  # the GAMS rebuild of the cap (cm_pfmBoundRebuild) must use the same P_ref as the R side (2026-10-30: it did not,
  # and the hold-the-budget 2040 step aborted). The older column `pfmRefPrice` is read when the switch is unset, and
  # the two must agree when both are set.
  norm <- function(x) { x <- as.character(x %||% ""); if (length(x) != 1 || is.na(x)) "" else trimws(x) }
  refGms <- norm(cfg$gms$cm_pfmRefPrice); refCol <- norm(cfg$pfmRefPrice)
  if (nzchar(refGms) && nzchar(refCol) && !identical(refGms, refCol)) {
    stop("preparePFM: cm_pfmRefPrice = '", refGms, "' but pfmRefPrice = '", refCol, "' - R and GAMS would read P_ref ",
         "from different runs. Set cm_pfmRefPrice only.")
  }
  # Only a run that rebuilds the cap in GAMS (hold the budget) reads P_ref there; a hold-the-price step configured with
  # the column alone (the first v8 submission, still chaining) is unaffected and goes on.
  if (nzchar(refCol) && !nzchar(refGms) && !identical(refCol, "ref") &&
      identical(norm(cfg$gms$cm_pfmBoundRebuild), "1")) {
    stop("preparePFM: pfmRefPrice = '", refCol, "' without cm_pfmRefPrice - the GAMS rebuild of the cap ",
         "(cm_pfmBoundRebuild = 1) would still read P_ref from path_gdx_ref. Set cm_pfmRefPrice = ", refCol, ".")
  }
  refPrice <- if (nzchar(refGms)) refGms else if (nzchar(refCol)) refCol else "ref"
  if (!refPrice %in% c("ref", "refpolicycost")) {
    stop("preparePFM: cm_pfmRefPrice must be ref or refpolicycost, got '", refPrice, "'")
  }
  refFile <- paste0("input_", refPrice, ".gdx")
  #
  # Region mapping: the run's own, so the coupling can never deliver at a different
  # resolution than the model solves at.
  rmap <- basename(as.character(cfg$regionmapping %||% ""))
  if (!nzchar(rmap)) rmap <- gv("regionmapping", "PFM_MAPPING", "regionmapping_21_EU11.csv")
  #
  # Reference gdx: REMIND already copies path_gdx_ref into the run folder as
  # input_ref.gdx, so bind mode 2 needs no new switch and no copy of ours - it is
  # already there, already relative, already self-contained.
  refRun <- file.path(cfg$results_folder, refFile)

  coupled <- identical(as.character(cfg$gms$cm_taxCO2_regiDiff %||% ""), "11")
  if (!coupled) return(invisible(FALSE))

  dest <- file.path(cfg$results_folder, "pfm")

  # Which Run-Group? Normally there is exactly one prepared in output/remind-inputs, so asking
  # the user to name it again is asking them to repeat a decision already made when
  # the folder was assembled - and to keep it in sync forever after. Auto-detect, and
  # only demand an answer when the folder is genuinely ambiguous.
  say("looking for PFM data under '", normalizePath(sourceDir, mustWork = FALSE),
      "' (cfg$pfm$source = '", sourceDir, "', wd = '", getwd(), "')")

  # Where the Run-Group lives. Two layouts, in order of preference:
  #   1. <source>/            - the files sitting directly in output/remind-inputs (simplest)
  #   2. <source>/<group>/    - one or more Run-Group directories side by side
  # A Run-Group is identified by its spec file, not by its name, so neither layout needs
  # the group spelled out anywhere unless there are several to choose from. The file was
  # selected-models-psm.yml until the psm -> pfm rename (2026-10-02); Run-Groups exported
  # before it (v5 and earlier) carry that name, so both are accepted.
  markers <- c("selected-models-pfm.yml", "selected-models-psm.yml")
  marker <- paste(markers, collapse = "' or '")
  hasMarker <- function(d) any(file.exists(file.path(d, markers)))
  markerIn <- function(d) markers[file.exists(file.path(d, markers))][1]
  # Precedence: the scenario row (cfg$pfmGroup, column `pfmGroup`) first, then PFM_GROUP,
  # then cfg$pfm$group, then auto-detection. The row must win over the environment: in a
  # config mixing v5, v5-specalt and v5-noinc rows, an environment variable left set in the
  # shell would otherwise put EVERY row on one group, and nothing downstream could tell.
  rowGroup <- as.character(cfg$pfmGroup %||% "")
  if (length(rowGroup) != 1L || is.na(rowGroup)) rowGroup <- ""
  group <- if (nzchar(rowGroup)) rowGroup else gv("group", "PFM_GROUP", "")
  groupFrom <- if (nzchar(rowGroup)) "scenario config column pfmGroup" else
    if (nzchar(Sys.getenv("PFM_GROUP", ""))) "environment variable PFM_GROUP" else
    if (nzchar(group)) "cfg$pfm$group" else "auto-detection"

  if (nzchar(group)) {
    src <- file.path(sourceDir, group)
    if (!hasMarker(src)) {
      stop("preparePFM: Run-Group '", group, "' (from ", groupFrom, ") but no '", marker, "'",
           " at '", src, "'. Export it with pfmRun(group = '", group,
           "', stage = 'remind', remindDir = '", sourceDir, "').")
    }
    say("Run-Group: ", group, " (from ", groupFrom, ")")
  } else if (hasMarker(sourceDir)) {
    src <- sourceDir
    group <- basename(normalizePath(sourceDir, mustWork = FALSE))
    say("layout: files directly in the source folder")
  } else {
    cand <- list.dirs(sourceDir, full.names = FALSE, recursive = FALSE)
    cand <- cand[vapply(cand, function(g)
      hasMarker(file.path(sourceDir, g)), logical(1))]
    if (length(cand) == 1L) {
      group <- cand
      src <- file.path(sourceDir, group)
      say("layout: Run-Group auto-detected: ", group)
    } else if (length(cand) > 1L) {
      stop("preparePFM: ", length(cand), " Run-Groups in '", sourceDir, "' (",
           paste(cand, collapse = ", "), "). Set cfg$pfm$group to choose.")
    } else {
      stop("preparePFM: no PFM Run-Group found. Looked for '", marker, "' in '",
           sourceDir, "' and in each directory directly under it. ",
           "cfg$pfm$source is currently '", sourceDir, "'.")
    }
  }

  # Only what iterativePFM() actually reads. Copying the whole Run-Group would drag in
  # sweep.rds and the projection fan-out - hundreds of MB of things the coupling never
  # opens - into every run folder.
  need <- c(markerIn(src), "manifest.json", "frontier.rds",
            "temporal-validation.rds",
            "donor-assignment-band-Bulk.rds", "donor-assignment-band-Diffuse.rds")
  missing <- need[!file.exists(file.path(src, need))]
  if (length(missing)) {
    stop("preparePFM: the Run-Group is missing ", paste(missing, collapse = ", "),
         ". The band assignments come from the pfm pfm-donor step ",
         "(pfmRun(group = <group>, stage = 'downstream')); without ",
         "them the coupling refuses to run rather than reverting to phi = 1.")
  }
  # Only now, once every source file is confirmed present. Creating the folder earlier
  # left an EMPTY pfm/ behind on failure, which reads as "the copy worked" - the most
  # misleading possible state to leave a run folder in.
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  file.copy(file.path(src, need), file.path(dest, need), overwrite = TRUE)
  # Optional test instrument (GP-23, GP-24): a Run-Group may carry phi-override.yml, which
  # pfm::iterativePFM() (pfm >= 0.4.1) applies to the regional shares on every call. Copied
  # when present and announced, because a run with overridden shares must never be mistaken
  # for a deployed one. A stale override from a reused run folder is removed.
  ovSrc <- file.path(src, "phi-override.yml")
  if (file.exists(ovSrc)) {
    file.copy(ovSrc, file.path(dest, "phi-override.yml"), overwrite = TRUE)
    say("PHI OVERRIDE in this Run-Group: ", paste(readLines(ovSrc, warn = FALSE), collapse = " | "))
  } else if (file.exists(file.path(dest, "phi-override.yml"))) {
    file.remove(file.path(dest, "phi-override.yml"))
  }

  # The v6 anchor artifact (pfm design note 0005 C6/F6): q, the regional ranking and the lean
  # frontier design, written by the pfm-anchor step. Copied when the Run-Group has one; a stale one
  # from a reused run folder is removed, so a v5 group can never pick up a v6 anchor.
  anSrc <- file.path(src, "phi-anchor.rds")
  if (file.exists(anSrc)) {
    file.copy(anSrc, file.path(dest, "phi-anchor.rds"), overwrite = TRUE)
    say("anchor artifact phi-anchor.rds copied")
  } else if (file.exists(file.path(dest, "phi-anchor.rds"))) {
    file.remove(file.path(dest, "phi-anchor.rds"))
  }

  # The panel the deployed spec was fitted on, addressed by the hash in the manifest.
  mf <- jsonlite::read_json(file.path(dest, "manifest.json"))
  panel <- paste0("panel_", mf$panel_hash, ".rds")
  # panels/ sits beside the group in the nested layout, and inside it in the flat one.
  # Exactly ONE panel is ever needed - the one named by panel_hash in manifest.json -
  # so a panels/ folder holding a single file is optional ceremony. Accept it flat
  # beside the other artifacts first, then the panels/ subfolder for a store copied
  # straight from a pfm Run-Group.
  panelCand <- c(file.path(src, panel),
                 file.path(sourceDir, panel),
                 file.path(src, "panels", panel),
                 file.path(sourceDir, "panels", panel))
  panelSrc <- panelCand[file.exists(panelCand)][1]
  if (is.na(panelSrc)) {
    stop("preparePFM: panel '", panel, "' not found in any of: ",
         paste(panelCand, collapse = ", "),
         " - the Run-Group and the panel store are out of sync.")
  }
  # In the RUN folder it always lands in pfm/panels/, because that is where
  # iterativePFM(modelDir = "pfm") looks. Only the SOURCE layout is flexible.
  dir.create(file.path(dest, "panels"), showWarnings = FALSE)
  file.copy(panelSrc, file.path(dest, "panels", panel), overwrite = TRUE)

  # The coupling's madrat cache files, staged with the Run-Group by pfm's REMIND export from
  # the project's prepared cache (pfm::pfmPrepareCache). With them the coupling reads the data
  # versions the Run-Group was prepared with; without them it falls back to madrat's own cache,
  # which is what the v5 runs did - and why they read other calcFE/calcPE versions than the
  # v5 estimation.
  mcSrc <- file.path(src, "madrat-cache")
  mcDest <- file.path(dest, "madrat-cache")
  unlink(mcDest, recursive = TRUE)
  if (dir.exists(mcSrc)) {
    dir.create(mcDest)
    mcFiles <- list.files(mcSrc)
    file.copy(file.path(mcSrc, mcFiles), file.path(mcDest, mcFiles), copy.date = TRUE)
    say("madrat cache: ", sum(grepl("[.]rds$", mcFiles)), " staged files (pfm/madrat-cache)")
  } else {
    say("madrat cache: none staged with the Run-Group - the coupling reads madrat's own cache")
  }

  # Static settings, RELATIVE to the run folder. bindMode and theta are deliberately
  # absent: presolve.gms writes them to pfm-coupling-runtime.yml from the scenario
  # config, so there is exactly one place they are set.
  cfgLines <- c(
    "# Written by scripts/start/preparePFM.R - do not edit by hand.",
    "# All paths are RELATIVE to the run folder, which is the working directory when",
    "# GAMS calls Rscript. bindMode and theta come from pfm-coupling-runtime.yml.",
    paste0("group: ", group),
    paste0("# group chosen by: ", groupFrom),
    "resultsDir: pfm",
    "modelDir: pfm",
    paste0("couplingMapping: ", rmap),
    paste0("gdxRegionMapping: ", rmap),
    paste0("weightScenario: ", ssp),
    # weightYear: the year whose country-size distribution sets the within-region
    # aggregation weights. Kept NEAR-TERM on purpose - see default.cfg.
    paste0("weightYear: ", gv("weightYear", "PFM_WEIGHT_YEAR", 2025)),
    # institutions: the projection rule for institution series without an SSP projection
    # (cfg$pfmInstitutions, column `pfmInstitutions`); pfm::pfmInstitutionProjection().
    paste0("institutions: ", institutions),
    if (nzchar(rentsPrice)) paste0("rentsPrice: ", rentsPrice)
  )
  # The v6 coupling's options (pfm design note 0005 F8; pfm::pfmV6CouplingDefaults), from the scenario
  # row's columns pfmFormulation, pfmPhiHoldYear, pfmPhiHold, pfmPhiSpread, pfmPhiOrdering,
  # pfmPhiOrderingSeed, pfmPhiKappa, pfmPhiStrength, pfmPhiWindowEnd. Written only when set, so every existing row
  # keeps the headline values; pfm validates them and echoes them in the log.
  v6cols <- c(formulation = "pfmFormulation", phiHoldYear = "pfmPhiHoldYear", phiHold = "pfmPhiHold",
              phiSpread = "pfmPhiSpread", phiOrdering = "pfmPhiOrdering", phiOrderingSeed = "pfmPhiOrderingSeed",
              phiKappa = "pfmPhiKappa", phiStrength = "pfmPhiStrength", phiWindowEnd = "pfmPhiWindowEnd",
              phiWindowAfter = "pfmPhiWindowAfter", phiStrengthGdx = "pfmPhiStrengthGdx")
  for (k in names(v6cols)) {
    v <- as.character(cfg[[v6cols[[k]]]] %||% "")
    if (length(v) == 1 && nzchar(v) && !is.na(v)) cfgLines <- c(cfgLines, paste0(k, ": ", v))
  }
  if (dir.exists(mcDest)) cfgLines <- c(cfgLines, "cachefolder: pfm/madrat-cache")
  # Declared, NOT tested for existence. REMIND copies input_ref.gdx into the run folder
  # AFTER this script runs, so a file.exists() check here is always false and the entry
  # was never written - which made bind modes 2 and 3 refuse at iteration 15 even though
  # the file was sitting right there by then. iterativePFM() validates it at run time,
  # where the answer is actually knowable, so a declared-but-absent path is safe.
  cfgLines <- c(cfgLines, paste0("refGdx: ", refFile))
  if (file.exists(refRun)) {
    say("reference price path: ", refFile, " (already present)")
  } else {
    say("reference price path: ", refFile, " (REMIND copies it in later; ",
        "iterativePFM checks at run time)")
  }
  say("derived from the run: ssp = ", ssp, ", regionmapping = ", rmap)
  writeLines(cfgLines, file.path(cfg$results_folder, "pfm-coupling.yml"))

  say("run folder is self-contained: ", dest)
  say("copied ", length(need), " artifacts + ", panel)
  invisible(TRUE)
}

`%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a

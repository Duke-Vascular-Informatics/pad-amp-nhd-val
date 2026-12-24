#!/usr/bin/env Rscript
# =============================================================================
# scripts/author_covariate_cohorts.R
#
# Purpose : Author the seven Limit=All covariate cohorts added on 2026-10-05
#           (ids 9100021-9100028) as circe cohort JSON under inst/cohorts/.
#           This repo is R-only, so the JSON is generated here from a single
#           declarative table rather than hand-edited.
# Inputs  : A live connection to the omop_vocab schema (concept metadata for the
#           circe `concept` objects), via the same connection settings
#           tests/regression/ uses. Run inside the devcontainer.
# Outputs : inst/cohorts/<id>.json for each cohort below. SQL is NOT written
#           here; run scripts/render_cohort_sql.R afterwards.
# Assumes : Concept ids below are [vocab query] verified (2026-10-05) against
#           this workspace's vocabulary build; this script re-reads each id's
#           name/domain/vocabulary from omop_vocab so the JSON cannot carry a
#           stale or mistyped label, and stops if an id is not a standard,
#           valid concept.
#
# WHY NEW IDS INSTEAD OF EDITING 9100005 / 9100006 IN PLACE
# ---------------------------------------------------------
# 9100001-9100011 are shared with pad-amp-nhd-prog (see CLAUDE.md "Cohort id
# allocation"). Redefining 9100005 (dependent functional status) and 9100006
# (ambulatory deficit) here would leave the same id meaning two different
# things in two repos. The revised definitions therefore get new ids in this
# repo's own block (9100021-9100049, ledger: STRATEGUS_CONVENTIONS.md 6.1), and
# 9100005 / 9100006 are dropped from this repo's manifest.
#
# WHY THE FOUR VA-FI COHORTS (1797949-1797952) ARE REPLACED
# ---------------------------------------------------------
# They are PrimaryCriteriaLimit = "First": one row per person at their first-ever
# record, so a lookback window cannot bind and the item is effectively "ever
# prior to index". The 2026-10-05 decision is a 365-day window on every score
# item (except where the published definition says otherwise), which requires
# Limit=All. DM / HTN / HF / CAD therefore get purpose-authored cohorts built
# from each score CSV's own concept set.
#
# EVERY COHORT BELOW
#   * PrimaryCriteriaLimit / QualifiedLimit / ExpressionLimit = "All"
#   * EndStrategy = DateOffset(StartDate, 0)  -- load-bearing: the scoring step
#     uses start-in-window while FeatureExtraction uses interval overlap; the two
#     coincide only when cohort_end_date == cohort_start_date.
#   * CollapseSettings ERA / 0
# =============================================================================

suppressMessages({
  library(jsonlite)
  library(DatabaseConnector)
})

Sys.setenv(DATABASECONNECTOR_JAR_FOLDER = "/workspace/synthea-omop-template/drivers/jdbc-runtime")

# -----------------------------------------------------------------------------
# Connect (the HCPCS device list below and the concept-metadata fetch both need it).
# -----------------------------------------------------------------------------
cd <- createConnectionDetails(
  dbms = "sql server",
  server   = Sys.getenv("MSSQL_HOST", unset = "mssql_dev"),
  user     = Sys.getenv("MSSQL_USER", unset = "sa"),
  password = Sys.getenv("MSSQL_SA_PASSWORD"),
  extraSettings = paste0("database=omop_synth;trustServerCertificate=true;portNumber=",
                         Sys.getenv("MSSQL_PORT", unset = "1433"))
)
con <- connect(cd)
on.exit(disconnect(con), add = TRUE)


# -----------------------------------------------------------------------------
# HCPCS ambulatory-aid DEVICE concepts, selected by HCPCS code range.
#
# Duke records canes, crutches, walkers and wheelchairs as HCPCS device_exposure rows
# (Characterization of the 2026-10-15 export), NOT as the SNOMED Device concepts, so the
# SNOMED walker/frame/crutch concepts alone capture almost nothing. All three ranges are
# Device-domain, standard and valid in this vocabulary ([vocab query] 2026-10-15):
#   E0100-E0118  canes and crutches        (10 concepts)
#   E0130-E0149  walkers                    (12 concepts)
#   E1050-E1298  wheelchairs and related    (66 concepts; includes attachments and seat
#                modifications -- accepted for the same reason as SNOMED Wheelchair's
#                accessories: a parts record still implies wheelchair use)
# Selected by range at author time so a re-run tracks the vocabulary; the covariate CSVs
# carry the same ids and the regression test fails if the two ever differ.
# -----------------------------------------------------------------------------
hcpcs_aid_ids <- querySql(con, "
  SELECT concept_id FROM omop_vocab.concept
  WHERE vocabulary_id = 'HCPCS' AND standard_concept = 'S' AND invalid_reason IS NULL
    AND domain_id = 'Device'
    AND ((concept_code BETWEEN 'E0100' AND 'E0118') OR (concept_code BETWEEN 'E0130' AND 'E0149')
      OR (concept_code BETWEEN 'E1050' AND 'E1298'))
  ORDER BY concept_code")[[1]]
if (length(hcpcs_aid_ids) != 88L)
  stop("Expected 88 HCPCS aid device concepts, found ", length(hcpcs_aid_ids),
       " -- the vocabulary changed; re-verify the E-code ranges before authoring.")
hcpcs_aid_items <- lapply(as.integer(hcpcs_aid_ids), function(i) list(i, FALSE, FALSE))

# Device concepts shared by the strict and broad ambulatory cohorts.
aid_device_items <- c(
  list(list(4240470L,  TRUE, FALSE),   # [vocab query] SNOMED: Wheelchair (+ descendants, 2026-08-03 decision)
       list(37165652L, TRUE, FALSE),   # [vocab query] Wheeled walker
       list(4141765L,  TRUE, FALSE),   # [vocab query] SNOMED: Walking frame
       list(4251933L,  TRUE, FALSE)),  # [vocab query] SNOMED: Crutch
  hcpcs_aid_items)                     # [vocab query] HCPCS canes / crutches / walkers / wheelchairs (88)

# Observation concepts that mean "uses an ambulatory aid" -- the STRICT (Iannuzzi) set.
aid_obs_items <- list(
  list(4012645L, TRUE,  FALSE),  # [vocab query] SNOMED: Walking aid use
  list(4044714L, FALSE, FALSE),  # [vocab query] SNOMED: Using wheelchair
  list(4022073L, FALSE, FALSE),  # [vocab query] SNOMED: Dependence on wheelchair (NEW 2026-10-15; 55 of 587 at Duke)
  list(4052477L, FALSE, FALSE),  # [vocab query] SNOMED: Needs walking aid in home
  list(4052045L, FALSE, FALSE),  # [vocab query] SNOMED: Mobile outside with aid
  list(4032531L, FALSE, FALSE),  # [vocab query] SNOMED: Impaired wheelchair mobility
  list(619446L,  FALSE, FALSE),  # [vocab query] Does mobilize using walker
  list(619444L,  FALSE, FALSE)   # [vocab query] Does mobilize using crutch
)

# -----------------------------------------------------------------------------
# Declarative cohort table.
#
# Each cohort has one or more concept sets; each concept set is bound to exactly
# one circe primary-criteria type (so a concept that lives in the Device or
# Observation domain is not silently missed by a Condition-only criterion --
# the failure that once made the ambulatory item activate in 0 of 225 patients).
#
# items: list(concept_id, include_descendants, is_excluded)
# -----------------------------------------------------------------------------
cohorts <- list(

  `9100021` = list(
    readme = c(
      "Diabetes mellitus, ALL TYPES (type 1, type 2, secondary and diabetic complications) - the mFI-5 and sVQI-FS dm items,",
      "the Table 1 diabetes indication, and the diabetes requirement of the Iannuzzi insulin item.",
      "Concept set is EXACTLY the target cohort's diabetes indication (cohort 9100011) and the score CSVs' dm concepts:",
      "201820 Diabetes mellitus + 442793 Complication due to diabetes mellitus, each with descendants.",
      "442793 is NOT a descendant of 201820 in this vocabulary (it adds 469 concepts: diabetic nephropathy, neuropathy,",
      "retinopathy and other complication concepts that can be coded without a general diabetes code), so it was added",
      "2026-11-05 to give ONE diabetes definition everywhere. Until then this cohort held 201820 alone.",
      "Replaces the reused Limit=First [DVI] VA-FI Diabetes cohort 1797952, which was also broader than the CSV (adds 4034964)."),
    sets = list(list(name = "[DVI] Diabetes mellitus (risk score item)", criterion = "ConditionOccurrence",
                     items = list(list(201820L, TRUE, FALSE),    # [vocab query] SNOMED: Diabetes mellitus
                                  list(442793L, TRUE, FALSE))))  # [vocab query] SNOMED: Complication due to diabetes mellitus
  ),

  `9100022` = list(
    readme = c(
      "Hypertension - the mFI-5 and Kraiss sVQI-FS htn items (1 point each).",
      "Concept set is EXACTLY the score CSVs' htn concept (316866 + descendants).",
      "Replaces the reused Limit=First [DVI] VA-FI Hypertension cohort 1797951, which was broader than the CSV (adds hypertensive heart / renal disease)."),
    sets = list(list(name = "[DVI] Hypertension (risk score item)", criterion = "ConditionOccurrence",
                     items = list(list(316866L, TRUE, FALSE))))  # [vocab query] SNOMED: Hypertensive disorder
  ),

  `9100023` = list(
    readme = c(
      "Heart failure - the mFI-5 chf item (30-day window per the original publication) and the Kraiss sVQI-FS chf item (365-day window).",
      "One cohort backs both; the window lives in covariates/cohort_map.csv, which is the whole point of Limit=All.",
      "Concept set is EXACTLY the score CSVs' chf concept (316139 + descendants).",
      "Replaces the reused Limit=First [DVI] VA-FI Heart failure cohort 1797950, whose Limit=First made the published 30-day mFI-5 window collapse to 'ever prior'."),
    sets = list(list(name = "[DVI] Heart failure (risk score item)", criterion = "ConditionOccurrence",
                     items = list(list(316139L, TRUE, FALSE))))  # [vocab query] SNOMED: Heart failure
  ),

  `9100024` = list(
    readme = c(
      "Coronary artery disease - the Kraiss sVQI-FS cad item (1 point).",
      "ALIGNED 2026-11-01 WITH OHDSI PHENOTYPE LIBRARY ENTRY 197 ('Coronary Artery Disease from vessel disease to ischemic injury') per workspace Rule 1 (use the published phenotype unless there is a clear analytic reason to deviate). Concept set = PL 197's roots + descendants, EXCEPT its root 318443 'Arteriosclerotic vascular disease', which is replaced by its coronary branch 317576 'Coronary arteriosclerosis'.",
      "WHY THE ONE DEVIATION: 318443 spans every vascular bed (aortic, carotid, renal, upper/lower-limb and limb bypass-graft atherosclerosis; 95 concepts reached only through it, none cardiac). In a PAD amputation cohort that would label nearly every patient as having coronary disease. The 82 concepts this set adds over the earlier 4185932-only version are all coronary or myocardial-infarction related; the earlier set missed coronary arteriosclerosis / coronary atherosclerosis (e.g. ICD-10 I25.10) entirely, and Duke prevalence was 21 percent (124 of 587).",
      "Five other PL 197 roots are NOT carried: 319038 and 45766212 are deprecated in the vocabulary (no mapping, no descendants) and 4058723 / 4177223 / 44809539 (H/O angina, H/O PTCA, H/O acute coronary syndrome) are non-standard and map only to the generic 'History of event' (1340204), which cannot define coronary disease.",
      "Both a ConditionOccurrence and an Observation criterion are used, as in PL 197 (the emergency-admission concept is Observation-domain). covariates/covariate_concepts_vqifs.csv :: cad lists the same roots and its domain is 'auto'.",
      "Replaces the reused Limit=First [DVI] VA-FI Coronary artery disease cohort 1797949."),
    sets = list(
      list(name = "[DVI] Coronary artery disease (risk score item)", criterion = "ConditionOccurrence",
           items = list(
             list(4185932L, TRUE, FALSE),  # [vocab query] Ischemic heart disease
             list(317576L, TRUE, FALSE),  # [vocab query] Coronary arteriosclerosis (coronary branch of PL root 318443; keeps coronary atherosclerosis without the all-vessel parent)
             list(316995L, TRUE, FALSE),  # [vocab query] Coronary occlusion
             list(4127089L, TRUE, FALSE),  # [vocab query] Coronary artery spasm
             list(4108215L, TRUE, FALSE),  # [vocab query] Coronary thrombosis not resulting in myocardial infarction
             list(4080593L, TRUE, FALSE),  # [vocab query] Syphilitic coronary artery disease
             list(43020660L, TRUE, FALSE),  # [vocab query] Ischemic dilated cardiomyopathy due to coronary artery disease
             list(45766165L, TRUE, FALSE),  # [vocab query] Heart failure with reduced ejection fraction due to coronary artery disease
             list(37109910L, TRUE, FALSE),  # [vocab query] Ventricular aneurysm due to and following acute myocardial infarction
             list(37109911L, TRUE, FALSE),  # [vocab query] Pulmonary embolism due to and following acute myocardial infarction
             list(37109912L, TRUE, FALSE),  # [vocab query] Arrhythmia due to and following acute myocardial infarction
             list(438172L, TRUE, FALSE),  # [vocab query] Atrial septal defect due to and following acute myocardial infarction
             list(4108678L, TRUE, FALSE),  # [vocab query] Hemopericardium due to and following acute myocardial infarction
             list(4124687L, TRUE, FALSE),  # [vocab query] Cardiac rupture due to and following acute myocardial infarction
             list(4108220L, TRUE, FALSE),  # [vocab query] Rupture of papillary muscle as current complication following acute myocardial infarction
             list(4108680L, TRUE, FALSE),  # [vocab query] Thrombosis of atrium, auricular appendage, and ventricle due to and following acute myocardial infarction
             list(42537729L, TRUE, FALSE),  # [vocab query] Aortocoronary bypass graft present
             list(44783188L, TRUE, FALSE),  # [vocab query] Emergency hospital admission for ischemic heart disease
             list(37312532L, FALSE, FALSE)   # [vocab query] Coronary arteriosclerosis in artery of transplanted heart
           )),
      list(name = "[DVI] Coronary artery disease (risk score item, observation domain)", criterion = "Observation",
           items = list(
             list(4185932L, TRUE, FALSE),  # [vocab query] Ischemic heart disease
             list(317576L, TRUE, FALSE),  # [vocab query] Coronary arteriosclerosis (coronary branch of PL root 318443; keeps coronary atherosclerosis without the all-vessel parent)
             list(316995L, TRUE, FALSE),  # [vocab query] Coronary occlusion
             list(4127089L, TRUE, FALSE),  # [vocab query] Coronary artery spasm
             list(4108215L, TRUE, FALSE),  # [vocab query] Coronary thrombosis not resulting in myocardial infarction
             list(4080593L, TRUE, FALSE),  # [vocab query] Syphilitic coronary artery disease
             list(43020660L, TRUE, FALSE),  # [vocab query] Ischemic dilated cardiomyopathy due to coronary artery disease
             list(45766165L, TRUE, FALSE),  # [vocab query] Heart failure with reduced ejection fraction due to coronary artery disease
             list(37109910L, TRUE, FALSE),  # [vocab query] Ventricular aneurysm due to and following acute myocardial infarction
             list(37109911L, TRUE, FALSE),  # [vocab query] Pulmonary embolism due to and following acute myocardial infarction
             list(37109912L, TRUE, FALSE),  # [vocab query] Arrhythmia due to and following acute myocardial infarction
             list(438172L, TRUE, FALSE),  # [vocab query] Atrial septal defect due to and following acute myocardial infarction
             list(4108678L, TRUE, FALSE),  # [vocab query] Hemopericardium due to and following acute myocardial infarction
             list(4124687L, TRUE, FALSE),  # [vocab query] Cardiac rupture due to and following acute myocardial infarction
             list(4108220L, TRUE, FALSE),  # [vocab query] Rupture of papillary muscle as current complication following acute myocardial infarction
             list(4108680L, TRUE, FALSE),  # [vocab query] Thrombosis of atrium, auricular appendage, and ventricle due to and following acute myocardial infarction
             list(42537729L, TRUE, FALSE),  # [vocab query] Aortocoronary bypass graft present
             list(44783188L, TRUE, FALSE),  # [vocab query] Emergency hospital admission for ischemic heart disease
             list(37312532L, FALSE, FALSE)   # [vocab query] Coronary arteriosclerosis in artery of transplanted heart
           )))
  ),

  `9100025` = list(
    readme = c(
      "Pneumonia - the 'current pneumonia' arm of the Subramaniam mFI-5 'COPD or current pneumonia' item.",
      "Scored over a 30-day window (current pneumonia); the COPD arm (cohort 9100002) keeps 365 days. covariates/cohort_map.csv carries two rows for the pair (mfi5, copd) and the item is positive if EITHER arm hits.",
      "Concept set: 255848 Pneumonia + descendants (188 concepts, [vocab query] 2026-10-05), MINUS two EXCLUDED non-infectious concepts: 4273378 Interstitial pneumonia and 1340380 Exacerbation of interstitial pneumonia (an ILD diagnosis, not acute pneumonia).",
      "THE EXCLUSIONS CARRY includeDescendants=FALSE ON PURPOSE. 4294404 Pittsburgh pneumonia (Legionella - infectious) is a DESCENDANT of 4273378, so excluding 4273378 with descendants would silently drop a real pneumonia. 1340380 is itself a descendant of 4273378, hence listed separately. Verified 2026-10-05.",
      "The score CSV expresses the same exclusion with concept_role = 'exclude' on those two rows (covariate_concepts_mfi5.csv), implemented in query_covariate_counts()'s generic domain path; the regression test compares included and excluded concept sets separately.",
      "Congenital / neonatal pneumonia stays in (irrelevant in an adult amputation cohort, harmless)."),
    sets = list(list(name = "[DVI] Pneumonia (mFI-5 current pneumonia)", criterion = "ConditionOccurrence",
                     items = list(
                       list(255848L, TRUE,  FALSE),  # [vocab query] SNOMED: Pneumonia (+ descendants)
                       list(4273378L, FALSE, TRUE),  # [vocab query] SNOMED: Interstitial pneumonia -- EXCLUDED, no descendants (Pittsburgh pneumonia is one)
                       list(1340380L, FALSE, TRUE))))  # [vocab query] Exacerbation of interstitial pneumonia -- EXCLUDED
  ),

  `9100026` = list(
    readme = c(
      "Dependent functional status - the Subramaniam mFI-5 fs_dep item (1 point): partial or total dependence for activities of daily living.",
      "REVISED 2026-10-05 (replaces 9100005, which is shared with pad-amp-nhd-prog). The old set (Frailty + Impaired mobility, both with descendants) measured MOBILITY and mild frailty, not ADL dependence, and overlapped the ambulatory item.",
      "New set = ADL-dependence findings (Dependent for bathing/dressing/feeding/grooming/hygiene/drinking/rising/sitting/standing/walking; Needs help with ...; Requires assistance with ...) + Bed-ridden + Confined to chair + Severe frailty (CFS 7: completely dependent for personal care). Mild / moderate frailty and the deprecated quality-measure concept are deliberately dropped. IADL concepts (housework, shopping, cooking, medications) are NOT included: the mFI-5 item is ADL dependence.",
      "TWO primary criteria because the set spans two OMOP domains: Severe frailty is Condition, the rest are Observation.",
      "Overlap with the ambulatory cohorts 9100027/9100028 is deliberate and clinically meaningful: Dependent for walking, Needs help with walking, Bed-ridden and Confined to chair are both ADL dependence and an ambulatory deficit.",
      "ADDED 2026-10-15 after the Duke export showed this item at 3.4% (20 of 587): 4022073 Dependence on wheelchair (55 patients at Duke, never in any earlier set) and the three HCPCS 'Self care functional limitation' PT-reporting codes (current / projected goal / discharge status; about 56 patients; DEPRECATED codes, severity modifier not retained in OMOP, so presence means a PT reported a self-care limitation of any severity). Broad on purpose: the study team wants anyone with a functional limitation regardless of etiology, because these patients are likely undercounted.",
      "ADDED 2026-12-23 for omop_vocab v5.0 29-AUG-26: 37465478 Dependent for standing up, the direct replacement for 36716241 Dependent for rising to feet, which that release retired. 36716241 is kept so the set works on both older and newer vocabularies."),
    sets = list(
      list(name = "[DVI] Dependent Functional Status - Condition domain", criterion = "ConditionOccurrence",
           items = list(list(45770280L, FALSE, FALSE))),   # [vocab query] SNOMED: Severe frailty
      list(name = "[DVI] Dependent Functional Status - Observation domain", criterion = "Observation",
           items = list(
             list(4044722L,  FALSE, FALSE),  # [vocab query] SNOMED: Dependent for bathing
             list(4043532L,  FALSE, FALSE),  # [vocab query] SNOMED: Dependent for dressing
             list(4012662L,  FALSE, FALSE),  # [vocab query] SNOMED: Dependent for feeding
             list(36717538L, FALSE, FALSE),  # [vocab query] SNOMED: Dependent for drinking
             list(45767125L, FALSE, FALSE),  # [vocab query] SNOMED: Dependent for personal grooming
             list(36716238L, FALSE, FALSE),  # [vocab query] SNOMED: Dependent for personal hygiene activity
             list(36716241L, FALSE, FALSE),  # [vocab query] SNOMED: Dependent for rising to feet (retired in v5.0 29-AUG-26; kept for older vocabularies)
             list(37465478L, FALSE, FALSE),  # [vocab query] SNOMED: Dependent for standing up (replaces 36716241; added 2026-12-23)
             list(36716239L, FALSE, FALSE),  # [vocab query] SNOMED: Dependent for sitting
             list(37206158L, FALSE, FALSE),  # [vocab query] SNOMED: Dependent for sitting down
             list(36716240L, FALSE, FALSE),  # [vocab query] SNOMED: Dependent for standing
             list(4146424L,  FALSE, FALSE),  # [vocab query] SNOMED: Dependent for walking
             list(4043370L,  FALSE, FALSE),  # [vocab query] SNOMED: Needs help with dressing
             list(4012838L,  FALSE, FALSE),  # [vocab query] SNOMED: Needs help with feeding
             list(1450437L,  FALSE, FALSE),  # [vocab query] SNOMED: Needs help with personal grooming
             list(1450204L,  FALSE, FALSE),  # [vocab query] SNOMED: Needs help with walking
             list(1450205L,  FALSE, FALSE),  # [vocab query] SNOMED: Needs help with washing self
             list(1450206L,  FALSE, FALSE),  # [vocab query] SNOMED: Needs help with performing mouthcare activities
             list(44791682L, FALSE, FALSE),  # [vocab query] SNOMED: Needs assistance with shaving
             list(40481489L, FALSE, FALSE),  # [vocab query] SNOMED: Requires assistance with all daily activities
             list(35610195L, FALSE, FALSE),  # [vocab query] SNOMED: Requires assistance with personal care activities
             list(42537792L, FALSE, FALSE),  # [vocab query] SNOMED: Requires continuous supervision for activities of daily living
             list(4058155L,  FALSE, FALSE),  # [vocab query] SNOMED: Bed-ridden
             list(4058154L,  FALSE, FALSE),  # [vocab query] SNOMED: Confined to chair
             list(4022073L,  FALSE, FALSE),  # [vocab query] SNOMED: Dependence on wheelchair (added 2026-10-15)
             list(43533317L, FALSE, FALSE),  # [vocab query] HCPCS: Self care functional limitation, current status (Deprecated) (added 2026-10-15)
             list(43533284L, FALSE, FALSE),  # [vocab query] HCPCS: Self care functional limitation, projected goal status (Deprecated)
             list(43533210L, FALSE, FALSE)   # [vocab query] HCPCS: Self care functional limitation, discharge status (Deprecated)
           )))
  ),

  `9100027` = list(
    readme = c(
      "Ambulatory AID USE (STRICT) - the Iannuzzi ambu_deficit item (3 points): use of an ambulatory aid.",
      "SPLIT 2026-10-15. Until then one cohort (this id) backed BOTH the Iannuzzi item and the Kraiss sVQI-FS nonambulatory item. The two items measure different things -- Iannuzzi's published item is use of an aid; sVQI-FS's is impaired preadmission ambulation -- so the broad ambulation set now lives in 9100028 and this one keeps only aids and wheelchair dependence.",
      "Observation: Walking aid use, Using wheelchair, Dependence on wheelchair (NEW; 55 of 587 at Duke), Needs walking aid in home, Mobile outside with aid, Impaired wheelchair mobility, Does mobilize using walker / crutch.",
      "Device: SNOMED Wheelchair / Wheeled walker / Walking frame / Crutch (each + descendants) AND 88 HCPCS cane, crutch, walker and wheelchair device codes -- Duke records aids as HCPCS device_exposure, which the SNOMED concepts do not reach.",
      "REMOVED vs the 2026-10-05 set: Walking disability, Unable to walk, Bed-ridden, Confined to chair, Needs help with walking, Dependent for walking (status findings, not aid use); they remain in 9100028.",
      "Two primary criteria (Observation, Device). The regression test compares this cohort against query_auto_domain_covariate_counts() person for person."),
    sets = list(
      list(name = "[DVI] Ambulatory Aid Use - Observation domain", criterion = "Observation", items = aid_obs_items),
      list(name = "[DVI] Ambulatory Aid Use - Device domain", criterion = "DeviceExposure", items = aid_device_items))
  ),

  `9100028` = list(
    readme = c(
      "Impaired ambulation (BROAD) - the Kraiss sVQI-FS nonambulatory item (1 point): any documented limitation of ambulation, regardless of etiology.",
      "Added 2026-10-15 after the Duke export showed the previous (narrow) ambulatory set at 3.4% (20 of 587). The study team's rationale: these patients are likely undercounted, so the definition is deliberately broad.",
      "= everything in 9100027 (aid use) PLUS: Impaired mobility WITH descendants (Bed-ridden, Confined to chair, Impaired bed mobility, Reduced mobility, Mobility poor, Mobility very poor, plus three aid-related members); Walking disability; Unable to walk; Needs help with walking; Dependent for walking; Difficulty walking and Abnormal gait WITH descendants (these were dropped on 2026-10-05 as 'gait descriptors' and carried most of the old signal -- 92 and 56 of 587 at Duke; the etiology-specific descendants such as 'Abnormal gait due to muscle weakness' are kept on purpose); and the three HCPCS 'Mobility: walking & moving around functional limitation' PT-reporting codes (current / projected goal / discharge status; about 78 patients; DEPRECATED codes, severity not retained, so presence means a PT reported a mobility limitation of any severity).",
      "NOT included: PT/OT SERVICES (ADL training, gait training, PT evaluation) -- they record care delivered, not a status.",
      "THREE primary criteria (Observation, Device, Condition): five descendants of Impaired mobility / Difficulty walking / Abnormal gait are Condition-domain concepts, so the Condition criterion repeats those three roots."),
    sets = list(
      list(name = "[DVI] Impaired Ambulation - Observation domain", criterion = "Observation",
           items = c(aid_obs_items, list(
             list(4306934L,  TRUE,  FALSE),  # [vocab query] SNOMED: Impaired mobility (+ descendants: Bed-ridden, Confined to chair, Reduced mobility, ...)
             list(439405L,   FALSE, FALSE),  # [vocab query] SNOMED: Walking disability
             list(4086548L,  FALSE, FALSE),  # [vocab query] SNOMED: Unable to walk
             list(1450204L,  FALSE, FALSE),  # [vocab query] SNOMED: Needs help with walking
             list(4146424L,  FALSE, FALSE),  # [vocab query] SNOMED: Dependent for walking
             list(36714126L, TRUE,  FALSE),  # [vocab query] SNOMED: Difficulty walking (+ descendants; 92 of 587 at Duke)
             list(437643L,   TRUE,  FALSE),  # [vocab query] SNOMED: Abnormal gait (+ descendants; 56 of 587 at Duke)
             list(43533361L, FALSE, FALSE),  # [vocab query] HCPCS: Mobility: walking & moving around functional limitation, current status (Deprecated)
             list(43533324L, FALSE, FALSE),  # [vocab query] HCPCS: Mobility ... projected goal status (Deprecated)
             list(43533180L, FALSE, FALSE)   # [vocab query] HCPCS: Mobility ... discharge status (Deprecated)
           ))),
      list(name = "[DVI] Impaired Ambulation - Device domain", criterion = "DeviceExposure", items = aid_device_items),
      # Five descendants of the restored roots are CONDITION-domain concepts (found by the
      # domain-placement check 2026-10-15). An Observation criterion cannot see them, but the
      # domain-query path would count them, so the cohort needs its own Condition criterion over
      # the same roots. circe applies the concept set to condition_occurrence only, so this adds
      # exactly the Condition-domain members and nothing else.
      list(name = "[DVI] Impaired Ambulation - Condition domain", criterion = "ConditionOccurrence",
           items = list(list(4306934L,  TRUE, FALSE),   # [vocab query] SNOMED: Impaired mobility (+ descendants)
                        list(36714126L, TRUE, FALSE),   # [vocab query] SNOMED: Difficulty walking (+ descendants)
                        list(437643L,   TRUE, FALSE)))) # [vocab query] SNOMED: Abnormal gait (+ descendants)
  )
)

all_ids <- unique(unlist(lapply(cohorts, function(co)
  unlist(lapply(co$sets, function(s) vapply(s$items, `[[`, integer(1), 1))))))
meta <- querySql(con, sprintf(
  "SELECT concept_id, concept_name, standard_concept, invalid_reason, concept_code,
          domain_id, vocabulary_id, concept_class_id
   FROM omop_vocab.concept WHERE concept_id IN (%s)", paste(all_ids, collapse = ",")))
names(meta) <- tolower(names(meta))

# Guard: every id must exist, be standard, and be valid. A pretraining-era id
# that was never verified would otherwise be written into a cohort silently.
missing <- setdiff(all_ids, meta$concept_id)
if (length(missing) > 0) stop("Concept id(s) not in omop_vocab: ", paste(missing, collapse = ", "))
# Concepts retired by a later vocabulary release but kept on purpose, so a cohort still works on sites with
# an older vocabulary. Each needs its replacement in the same set. circe matches them by id either way.
retired_ok <- c(36716241L)  # [vocab query] Dependent for rising to feet -> 37465478 Dependent for standing up
bad <- meta[is.na(meta$standard_concept) | meta$standard_concept != "S" |
            !is.na(meta$invalid_reason), ]
bad <- bad[!bad$concept_id %in% retired_ok, ]
if (nrow(bad) > 0) stop("Non-standard / invalid concept(s): ", paste(bad$concept_id, collapse = ", "))

# Guard: the ids added 2026-10-15 were resolved by name; confirm each id still carries the name
# it was verified under, so a transposed digit cannot slip into a cohort.
expected_names <- c(`4022073` = "Dependence on wheelchair", `4310235` = "Reduced mobility",
  `43533361` = "Mobility: walking & moving around functional limitation, current status",
  `43533324` = "Mobility: walking & moving around functional limitation, projected goal status",
  `43533180` = "Mobility: walking & moving around functional limitation, discharge status",
  `43533317` = "Self care functional limitation, current status",
  `43533284` = "Self care functional limitation, projected goal status",
  `43533210` = "Self care functional limitation, discharge status",
  `4306934` = "Impaired mobility", `36714126` = "Difficulty walking", `437643` = "Abnormal gait")
for (id in names(expected_names)) {
  got <- meta$concept_name[meta$concept_id == as.integer(id)]
  if (length(got) == 1L && !startsWith(got, expected_names[[id]]))
    stop("Concept ", id, " is '", got, "' but was verified as '", expected_names[[id]], "'.")
}

# circe's expression JSON labels a valid concept INVALID_REASON "V".
concept_obj <- function(id) {
  m <- meta[meta$concept_id == id, ]
  list(CONCEPT_ID = as.integer(m$concept_id), CONCEPT_NAME = m$concept_name,
       STANDARD_CONCEPT = "S", STANDARD_CONCEPT_CAPTION = "Standard",
       INVALID_REASON = "V", INVALID_REASON_CAPTION = "Valid",
       CONCEPT_CODE = m$concept_code, DOMAIN_ID = m$domain_id,
       VOCABULARY_ID = m$vocabulary_id, CONCEPT_CLASS_ID = m$concept_class_id)
}

# -----------------------------------------------------------------------------
# Assemble and write each cohort's circe JSON.
# -----------------------------------------------------------------------------
empty_obj <- structure(list(), names = character(0))  # serialises as {} not []

for (cid in names(cohorts)) {
  co <- cohorts[[cid]]

  concept_sets <- lapply(seq_along(co$sets), function(i) {
    s <- co$sets[[i]]
    list(id = i - 1L, name = s$name,
         expression = list(items = lapply(s$items, function(it)
           list(concept = concept_obj(it[[1]]), isExcluded = it[[3]],
                includeDescendants = it[[2]], includeMapped = FALSE))))
  })
  criteria <- lapply(seq_along(co$sets), function(i) {
    out <- list(list(CodesetId = i - 1L)); names(out) <- co$sets[[i]]$criterion; out
  })

  expr <- list(
    cdmVersionRange = ">=5.0.0",
    `_README` = c(co$readme,
      "PrimaryCriteriaLimit / QualifiedLimit / ExpressionLimit are all \"All\" and EndStrategy is StartDate+0, unlike the [DVI] VA-FI cohorts (1797948-1797977) which are \"First\". A first-ever-only cohort cannot answer a lookback-window question."),
    ConceptSets = concept_sets,
    PrimaryCriteria = list(
      CriteriaList = criteria,
      ObservationWindow = list(PriorDays = 0L, PostDays = 0L),
      PrimaryCriteriaLimit = list(Type = "All")),
    QualifiedLimit  = list(Type = "All"),
    ExpressionLimit = list(Type = "All"),
    InclusionRules  = list(),
    CensoringCriteria = list(),
    CollapseSettings = list(CollapseType = "ERA", EraPad = 0L),
    CensorWindow = empty_obj,
    EndStrategy = list(DateOffset = list(DateField = "StartDate", Offset = 0L))
  )

  path <- file.path("inst", "cohorts", paste0(cid, ".json"))
  writeLines(toJSON(expr, pretty = TRUE, auto_unbox = TRUE, null = "null"), path)
  cat(sprintf("  wrote %s  (%d concept set(s), %d concept(s))\n", path, length(concept_sets),
              sum(vapply(co$sets, function(s) length(s$items), integer(1)))))
}
cat("\nNext: Rscript scripts/render_cohort_sql.R   (renders SQL for ids whose .sql is absent)\n")

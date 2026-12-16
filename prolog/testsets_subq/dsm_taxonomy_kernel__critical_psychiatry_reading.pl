% ============================================================================
% CONSTRAINT STORY: dsm_taxonomy_kernel__critical_psychiatry_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dsm_taxonomy_kernel__critical_psychiatry_reading, []).

:- use_module(constraint_indexing).
:- use_module(domain_priors).
:- use_module(narrative_ontology).

% --- Constraint Identity Rule (DP-001: ε-Invariance) ---
% Each constraint story must have a single, stable base extractiveness (ε).
% If changing the observable used to evaluate this constraint would change ε,
% you are looking at two distinct constraints. Write separate .pl files for
% each, link them with affects_constraint/2, and document the relationship
% in both files' narrative context sections.
%
% The context tuple is CLOSED at arity 4: (P, T, E, S).
% Do not add measurement_basis, beneficiary/victim, or any other arguments.
% Linter Rule 23 enforces context/4.
%
% See: epsilon_invariance_principle.md

% --- Namespace Hooks (Required for loading) ---
:- multifile
    domain_priors:base_extractiveness/2,
    domain_priors:suppression_score/2,
    domain_priors:theater_ratio/2,
    domain_priors:requires_active_enforcement/1,
    narrative_ontology:has_sunset_clause/1,
    narrative_ontology:interval/3,
    narrative_ontology:measurement/5,
    narrative_ontology:constraint_metric/3,
    narrative_ontology:constraint_beneficiary/2,
    narrative_ontology:constraint_victim/2,
    narrative_ontology:constraint_claim/2,
    narrative_ontology:affects_constraint/2,
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
    narrative_ontology:omega_variable/3,
    narrative_ontology:cs_story_uid/2,
    narrative_ontology:cs_kernel_codification/2,
    narrative_ontology:cs_authority_grounding/2,
    narrative_ontology:cs_interpretation_layer_present/1,
    narrative_ontology:cs_kernel_id/2,
    narrative_ontology:cs_reading_relation/3,
    narrative_ontology:cs_axiom/3,
    narrative_ontology:cs_axiom_status/2,
    narrative_ontology:cs_axiom_grounding/3,
    narrative_ontology:cs_reference_frame/2,
    narrative_ontology:cs_drift_state/3,
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: dsm_taxonomy_kernel__critical_psychiatry_reading
 *   human_readable: DSM Diagnostic Categories as Pharmaceutical Market Construction
 *   domain: medical epistemology / psychiatric taxonomy / social construction of illness
 *
 * SUMMARY:
 *   This story is the critical psychiatry reading of the DSM taxonomy:
 *   diagnostic categories are reverse-engineered from the treatments that
 *   exist, so that the manual's boundaries encode the pharmacopoeia and
 *   thereby construct the market for psychotropic drugs. The reading does not
 *   deny that the manual coordinates something real (a shared vocabulary,
 *   reliable communication, adjudicable reimbursement); it claims that the
 *   same structure that coordinates also transfers, and that the transfer
 *   runs from patients and payers to pharmaceutical capital and to the
 *   academic psychiatrists whose standing depends on the categories. Metrics
 *   are authored from the reading's own account of the standing arrangement,
 *   not from its preferred alternative.
 *
 * KEY AGENTS:
 *   - dsm_revision_task_force: agenda setter (institutional/constrained) - writes and defends the criteria
 *   - pharmaceutical_capital: primary beneficiary (institutional/arbitrage) - captures the prescribing revenue the categories organize
 *   - industry_funded_psychiatrists: beneficiary (powerful/constrained) - expert standing built on the categories, funded by the parties that profit from them
 *   - primary_care_prescribers: payer and incidental beneficiary (moderate/constrained) - do most prescribing, set no criteria
 *   - patients_subjected_to_overprescription: primary target (powerless/constrained) - bear the drug effects and the label
 *   - low_income_medicaid_psychiatric_patients: target (powerless/trapped) - the label is the only door to care
 *   - psychiatric_survivor_movement: excluded (organized/constrained) - would object, is not seated
 *   - psychiatric_epistemologists: analytical observer (analytical/analytical) - reconstructs the coupling from outside
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dsm_taxonomy_kernel__critical_psychiatry_reading, 0.64).
domain_priors:suppression_score(dsm_taxonomy_kernel__critical_psychiatry_reading, 0.48).
domain_priors:theater_ratio(dsm_taxonomy_kernel__critical_psychiatry_reading, 0.57).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dsm_taxonomy_kernel__critical_psychiatry_reading, extractiveness, 0.64).
narrative_ontology:constraint_metric(dsm_taxonomy_kernel__critical_psychiatry_reading, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(dsm_taxonomy_kernel__critical_psychiatry_reading, theater_ratio, 0.57).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dsm_taxonomy_kernel__critical_psychiatry_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(dsm_taxonomy_kernel__critical_psychiatry_reading, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dsm_taxonomy_kernel__critical_psychiatry_reading, tangled_rope).
narrative_ontology:human_readable(dsm_taxonomy_kernel__critical_psychiatry_reading, "DSM Diagnostic Categories as Pharmaceutical Market Construction").
narrative_ontology:topic_domain(dsm_taxonomy_kernel__critical_psychiatry_reading, "medical epistemology / psychiatric taxonomy / social construction of illness").

domain_priors:requires_active_enforcement(dsm_taxonomy_kernel__critical_psychiatry_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dsm_taxonomy_kernel__critical_psychiatry_reading, 'a60385f6-707b-4242-b74c-d96147fcd8bb').
narrative_ontology:cs_kernel_codification('a60385f6-707b-4242-b74c-d96147fcd8bb', fixed_text).
narrative_ontology:cs_authority_grounding('a60385f6-707b-4242-b74c-d96147fcd8bb', extraction).
narrative_ontology:cs_interpretation_layer_present('a60385f6-707b-4242-b74c-d96147fcd8bb').
narrative_ontology:cs_reading_relation('a60385f6-707b-4242-b74c-d96147fcd8bb', dsm_taxonomy_kernel__biomedical_reading, forecloses).
narrative_ontology:cs_reading_relation('a60385f6-707b-4242-b74c-d96147fcd8bb', dsm_taxonomy_kernel__neurodiversity_reading, influences).
narrative_ontology:cs_axiom('a60385f6-707b-4242-b74c-d96147fcd8bb', foundational, category_boundaries_track_available_pharmacopoeia).
narrative_ontology:cs_axiom_status(category_boundaries_track_available_pharmacopoeia, holdable).
narrative_ontology:cs_axiom_grounding('a60385f6-707b-4242-b74c-d96147fcd8bb', category_boundaries_track_available_pharmacopoeia, empirically_contingent).
narrative_ontology:cs_axiom('a60385f6-707b-4242-b74c-d96147fcd8bb', foundational, taxonomy_legitimacy_requires_independence_from_market_beneficiaries).
narrative_ontology:cs_axiom_status(taxonomy_legitimacy_requires_independence_from_market_beneficiaries, holdable).
narrative_ontology:cs_axiom_grounding('a60385f6-707b-4242-b74c-d96147fcd8bb', taxonomy_legitimacy_requires_independence_from_market_beneficiaries, deontological).
narrative_ontology:cs_axiom('a60385f6-707b-4242-b74c-d96147fcd8bb', secondary, diagnostic_expansion_is_market_construction).
narrative_ontology:cs_axiom_status(diagnostic_expansion_is_market_construction, holdable).
narrative_ontology:cs_axiom_grounding('a60385f6-707b-4242-b74c-d96147fcd8bb', diagnostic_expansion_is_market_construction, instrumental).
narrative_ontology:cs_reference_frame('a60385f6-707b-4242-b74c-d96147fcd8bb', atheoretical_descriptive_nosology).
narrative_ontology:cs_drift_state('a60385f6-707b-4242-b74c-d96147fcd8bb', post_dsm5_pharmaceutical_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('a60385f6-707b-4242-b74c-d96147fcd8bb', '').
narrative_ontology:cs_kernel_id(dsm_taxonomy_kernel__critical_psychiatry_reading, dsm_taxonomy_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dsm_taxonomy_kernel__critical_psychiatry_reading, pharmaceutical_capital).
narrative_ontology:constraint_beneficiary(dsm_taxonomy_kernel__critical_psychiatry_reading, industry_funded_psychiatrists).
narrative_ontology:constraint_victim(dsm_taxonomy_kernel__critical_psychiatry_reading, patients_subjected_to_overprescription).
narrative_ontology:constraint_victim(dsm_taxonomy_kernel__critical_psychiatry_reading, low_income_medicaid_psychiatric_patients).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(dsm_taxonomy_kernel__critical_psychiatry_reading, primary_care_prescribers).
narrative_ontology:constraint_victim(dsm_taxonomy_kernel__critical_psychiatry_reading, primary_care_prescribers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Convenes in closed workgroups to revise diagnostic criteria and defends the resulting manual as scientifically warranted. Members are academic psychiatrists whose careers, speaking engagements, and research funding are entangled with the categories they adjudicate, and the manual's copyright revenue accrues to the professional association. Exit looks like declining a workgroup appointment; changing the manual from outside is nearly impossible.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__critical_psychiatry_reading, dsm_revision_task_force, agenda_setter,
    institutional, generational, constrained, national).

% Develops and markets compounds whose indications are keyed to DSM categories. It gains when a category widens, when a new category is carved near an existing compound's response profile, and when screening tools spread the label into primary care. It moves capital across jurisdictions and product lines with little commitment to any particular category, finances continuing education, guideline panels, and patient-advocacy groups, and is never present at the diagnostic interview as a party.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__critical_psychiatry_reading, pharmaceutical_capital, beneficiary,
    institutional, generational, arbitrage, global).

% Academic clinicians and key opinion leaders who receive consulting fees, speaking honoraria, and industry-funded research. They sit on the task forces and guideline committees that define categories and first-line treatment. Their standing is built on the manual's categories; leaving the arrangement means losing grants, invitations, and the authority that attaches to being an expert in a named disorder.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__critical_psychiatry_reading, industry_funded_psychiatrists, beneficiary,
    powerful, biographical, constrained, national).

% See most psychiatric prescribing under ten-minute visits. They use DSM checklists to satisfy insurers and to choose among drugs, and are reimbursed for medication management far more readily than for psychotherapy. They carry liability for adverse effects but set neither criteria nor rates; leaving the coding system means being unable to bill at all.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__critical_psychiatry_reading, primary_care_prescribers, payer,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(dsm_taxonomy_kernel__critical_psychiatry_reading, primary_care_prescribers, beneficiary).

% Arrive with distress, receive a category label, and are started on medication, often for years. They bear weight gain, sexual dysfunction, sedation, withdrawal, and reduced life expectancy, and find that tapering is harder than starting. Many are told the diagnosis explains their life. Exit looks like stopping against medical advice, changing clinicians, or being labeled non-compliant.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__critical_psychiatry_reading, patients_subjected_to_overprescription, payer,
    powerless, biographical, constrained, national).

% Have coverage for medication and brief medication checks but little or none for long-term therapy, housing, or social support. The category label is the ticket to any care at all, so contesting the label means losing the only treatment available. From where they stand the arrangement is the single door that opens.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__critical_psychiatry_reading, low_income_medicaid_psychiatric_patients, payer,
    powerless, biographical, trapped, national).

% Organized former patients and allies who argue that the categories name social distress rather than disease, and that coerced treatment and drug harm are the primary injuries. They produce testimony, peer support, and alternative crisis services, but are not seated on revision workgroups and their evidence is rarely admitted to guideline panels; their objection lives in advocacy literature rather than in the manual.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__critical_psychiatry_reading, psychiatric_survivor_movement, excluded,
    organized, biographical, constrained, national).

% Historians, philosophers, and sociologists of medicine who reconstruct how criteria, drug indications, and reimbursement rules have shaped one another. They hold no stake in prescribing or licensing and can set the manual's revisions against industry archives, trial registries, and patient testimony. Their exit is purely analytical: a hypothesis can be abandoned without cost to livelihood.
narrative_ontology:constraint_stakeholder(dsm_taxonomy_kernel__critical_psychiatry_reading, psychiatric_epistemologists, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(dsm_taxonomy_kernel__critical_psychiatry_reading, pharmaceutical_capital).
narrative_ontology:fixing_cost_class(dsm_taxonomy_kernel__critical_psychiatry_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, reliable diagnostic vocabulary that lets clinicians communicate about patients, researchers aggregate comparable samples, and payers adjudicate coverage against one classification rather than many local ones.
% TRANSFER_FUNCTION: Moves prescribing volume and the revenue attached to it from patients and from public and private insurers to pharmaceutical manufacturers, with fees and industry funding flowing to prescriber-academics; it also moves epistemic credibility from clinical description to the drug classes whose response profiles the categories encode.
% ABSENT_VOICES: Patients subject to long-term overprescription, low-income patients whose only covered option is medication, and the survivor movement that rejects the disease framing outright. They are absent from revision workgroups, from guideline panels, and from the design of the trials that establish what counts as evidence.
% DISAPPEARANCE_RATIONALE: If the categories vanished overnight, reimbursement codes, clinical-trial endpoints, regulatory indications, guideline algorithms, and post-marketing surveillance would all need rebuilding. Pharmaceutical pipelines keyed to category indications would reorganize, and clinicians would fall back on descriptive symptom-based care with locally negotiated coding. Some genuine communication capacity would be lost, and some market construction would be lost with it.
% FOUNDING_PROBLEM: In the 1970s psychiatry lacked a reliable classificatory vocabulary: diagnoses varied across clinicians, researchers could not compare cohorts, insurers could not adjudicate claims, and the profession's scientific credibility was under attack after the anti-psychiatry critiques and the fight over removing homosexuality from the manual.
% FOUNDING_PROBLEM_CORROBORATION: The professional association and its task forces attest that the reliability problem remains live and that the manual solves it. Independent historians of psychiatry, insurance-policy analysts, survivor-movement writers, and financial-disclosure analysts outside the benefiting parties attest that reliability was purchased by a manual whose criteria revisions track the available pharmacopoeia. No beneficiary attests the market-construction account; it is corroborated only from outside that set, by archival work on criterion changes and by marketing records.
narrative_ontology:disappearance_verdict(dsm_taxonomy_kernel__critical_psychiatry_reading, world_rearranges).
narrative_ontology:founding_problem_status(dsm_taxonomy_kernel__critical_psychiatry_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dsm_taxonomy_kernel__critical_psychiatry_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(dsm_taxonomy_kernel__critical_psychiatry_reading, 'none', 1).
narrative_ontology:epsilon_provenance(dsm_taxonomy_kernel__critical_psychiatry_reading, 0.64, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dsm_taxonomy_kernel__critical_psychiatry_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dsm_taxonomy_kernel__critical_psychiatry_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dsm_taxonomy_kernel__critical_psychiatry_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.64: the reading's case is that category changes track drug availability and that prescribing follows category labels, so a substantial share of what the manual organizes is transfer rather than communication. Suppression is 0.48 rather than higher because the arrangement works mostly through reimbursement gates and professional authority rather than force; coercion appears at the edges (involuntary treatment, civil commitment) but is not the mechanism that holds the structure. Theater is 0.57: a growing share of the manual's scientific activity (reliability studies, field trials, validity work) functions to legitimate boundaries that the reading says are set elsewhere. Accessibility collapse 0.50 and resistance 0.52 reflect that alternatives exist (descriptive formulation, other professions' nosologies, peer support) but are hard to reach and are actively contested. The claim is tangled rope while the theater and extractiveness series describe a structure drifting toward extraction; the claim and the metrics are authored independently and are not reconciled.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the task force's position the manual is a hard-won scientific instrument that it maintains under criticism; from the prescriber's position it is a billing and decision aid; from the patients' positions it is a label that arrives with a drug and a set of harms. The engine computes per-seat types from power, exit options, and directionality, and the divergence is the measurement: an institutional seat with arbitrage-grade mobility reads the arrangement as coordination, while a powerless seat with constrained exit reads the same arrangement as imposed.
 *
 * DIRECTIONALITY LOGIC:
 *   Pharmaceutical capital is declared beneficiary: it collects the revenue the categories organize and holds global mobility, so its directionality sits nearest the beneficiary end. Industry-funded psychiatrists are beneficiaries with less mobility: they collect status and funding but cannot leave the professional structure that makes them experts. Patients and Medicaid enrollees are targets: they pay with health, money, and time, and their exits are constrained or trapped. Primary care prescribers sit near the middle: they gain billable work and pay with liability and time. Survivors are excluded rather than coordinated: their exclusion is part of what the enforcement maintains. Epistemologists are analytical, neither collecting nor paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (unreliable classification) is contested rather than dead: the coordination function that the manual was built to serve is still served, which is why the claim is tangled rope rather than snare. The reading's case is that the mandate has not died but has been captured: the reliability machinery now serves boundary maintenance for a market. Because the founding problem is contested and the disappearance verdict is that the world would rearrange, the story does not assert a zombie institution; it asserts a live coordination function carrying a large and growing transfer.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_dsm_taxonomy,
    'Which structural element do the readings of the DSM taxonomy kernel actually disagree on, and what would a sibling reading change if adopted?',
    'Compare the three readings'' constraint files: if their beneficiary and victim sets and their epsilons differ only in the explanation offered for the same category boundaries, the disagreement is about causal origin; if they differ in what counts as a category, the disagreement is about the object itself.',
    'Determines whether this reading is a rival explanation of one object or a rival object. If the disagreement is only explanatory, the readings share a referent and their epsilons can be compared directly; if not, they must be treated as separate constraints.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_dsm_taxonomy, conceptual, 'Committer structure: this is the critical psychiatry reading of kernel dsm_taxonomy_kernel. The biomedical reading would replace the market-construction account with a discovery account; the neurodiversity reading would replace the victim set with people whose natural variation is pathologized. The disagreement is located at the causal origin of category boundaries.').

omega_variable(
    reverse_engineering_causality,
    'Did available drug classes precede and shape DSM criteria, or did criteria precede and shape drug development?',
    'Archival dating of criterion revisions against approval dates of matching drug classes, plus task-force minutes, conflict-of-interest disclosures, and industry marketing records.',
    'Strict precedence for drugs would support the market-construction reading and raise extractiveness; co-evolution would support a weaker mutual-shaping account in which the coordination function remains dominant and the claimed type moves toward rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reverse_engineering_causality, empirical, 'Whether the coupling runs from pharmacopoeia to taxonomy or in both directions.').

omega_variable(
    coordination_extraction_share,
    'How much of the manual''s function is genuine clinical coordination (communication, reliability, coverage adjudication) rather than market construction?',
    'Measure inter-rater reliability gains from the third edition onward against prescribing-volume changes attributable to criterion changes; compare jurisdictions that use alternative coding systems for the same disorders.',
    'If coordination dominates, the constraint computes toward rope; if transfer dominates, toward snare. This is the single largest source of uncertainty in the claimed type.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_share, conceptual, 'The split between the manual''s coordination service and its market function.').

omega_variable(
    harm_concentration,
    'Do the adverse effects of overprescription concentrate in the populations named as victims, or diffuse across all patients?',
    'Prescription-level cohort data by payer and duration, linked to adverse-event registries and to discontinuation and withdrawal records.',
    'Concentration would raise effective extraction on those seats and strengthen the victim declaration; diffusion would weaken it and shift the victim set toward all patients.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(harm_concentration, empirical, 'Whether the named victim groups bear a disproportionate share of the drug harms.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dsm_taxonomy_kernel__critical_psychiatry_reading, 1980, 2020).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dsm__tr_t1980, dsm_taxonomy_kernel__critical_psychiatry_reading, theater_ratio, 1980, 0.24).
narrative_ontology:measurement(dsm__tr_t1988, dsm_taxonomy_kernel__critical_psychiatry_reading, theater_ratio, 1988, 0.33).
narrative_ontology:measurement(dsm__tr_t1994, dsm_taxonomy_kernel__critical_psychiatry_reading, theater_ratio, 1994, 0.42).
narrative_ontology:measurement(dsm__tr_t2000, dsm_taxonomy_kernel__critical_psychiatry_reading, theater_ratio, 2000, 0.47).
narrative_ontology:measurement(dsm__tr_t2007, dsm_taxonomy_kernel__critical_psychiatry_reading, theater_ratio, 2007, 0.51).
narrative_ontology:measurement(dsm__tr_t2013, dsm_taxonomy_kernel__critical_psychiatry_reading, theater_ratio, 2013, 0.55).
narrative_ontology:measurement(dsm__tr_t2020, dsm_taxonomy_kernel__critical_psychiatry_reading, theater_ratio, 2020, 0.57).

% Extraction over time
narrative_ontology:measurement(dsm__be_t1980, dsm_taxonomy_kernel__critical_psychiatry_reading, base_extractiveness, 1980, 0.35).
narrative_ontology:measurement(dsm__be_t1988, dsm_taxonomy_kernel__critical_psychiatry_reading, base_extractiveness, 1988, 0.43).
narrative_ontology:measurement(dsm__be_t1994, dsm_taxonomy_kernel__critical_psychiatry_reading, base_extractiveness, 1994, 0.51).
narrative_ontology:measurement(dsm__be_t2000, dsm_taxonomy_kernel__critical_psychiatry_reading, base_extractiveness, 2000, 0.56).
narrative_ontology:measurement(dsm__be_t2007, dsm_taxonomy_kernel__critical_psychiatry_reading, base_extractiveness, 2007, 0.6).
narrative_ontology:measurement(dsm__be_t2013, dsm_taxonomy_kernel__critical_psychiatry_reading, base_extractiveness, 2013, 0.62).
narrative_ontology:measurement(dsm__be_t2020, dsm_taxonomy_kernel__critical_psychiatry_reading, base_extractiveness, 2020, 0.64).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(dsm_taxonomy_kernel__critical_psychiatry_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(dsm_taxonomy_kernel__critical_psychiatry_reading, information_standard).
narrative_ontology:affects_constraint(dsm_taxonomy_kernel__critical_psychiatry_reading, dsm_taxonomy_kernel__biomedical_reading).
narrative_ontology:affects_constraint(dsm_taxonomy_kernel__critical_psychiatry_reading, dsm_taxonomy_kernel__neurodiversity_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of a single colloquial object ('the DSM'). The three readings share a referent but differ in epsilon: the biomedical reading treats the manual as a discovery instrument (low extraction from the arrangement itself), the critical psychiatry reading treats it as market construction (moderate-high extraction), and the neurodiversity reading treats it as norm enforcement (extraction concentrated on people whose variation is pathologized). Each is a separate constraint with its own stakeholder set; they are linked here because claims from one are routinely cited as evidence in the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

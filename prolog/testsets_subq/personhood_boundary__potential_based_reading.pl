% ============================================================================
% CONSTRAINT STORY: personhood_boundary__potential_based_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-28
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_personhood_boundary__potential_based_reading, []).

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
    narrative_ontology:constraint_vindicates/2,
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
 *   constraint_id: personhood_boundary__potential_based_reading
 *   human_readable: Potential-for-Rational-Agency Personhood Boundary
 *   domain: moral_philosophy/historical_ethics/commitment_systems
 *
 * SUMMARY:
 *   The potential-based reading holds that moral standing attaches to the
 *   capacity for rational agency in its potential form, not only to its
 *   present exercise. Under this reading, an infant with severe disability
 *   may be judged to fall outside the protected community if the potential
 *   for personhood-relevant capacities is absent or too attenuated. Parental
 *   and medical authority to assess potential and make exclusion judgments is
 *   central to the arrangement. The reading is presented as a principled way
 *   to avoid both unconditional vitalism and unaccountable discretion;
 *   structurally, it also concentrates the cost of uncertainty on the infants
 *   assessed and on family members who dissent, while expanding the
 *   discretion of the seats that decide.
 *
 * KEY AGENTS:
 *   - infants_with_contested_potential: Primary target (powerless/trapped) â bears assessment and risk of exclusion
 *   - severely_disabled_infants_judged_lacking_potential: Excluded class (powerless/trapped) â outside the reading's moral community
 *   - dissenting_family_members: Secondary target (moderate/constrained) â bears grief and care costs without decision power
 *   - parental_decision_makers: Agenda setter and beneficiary (moderate/constrained) â exercises exclusion authority
 *   - medical_institutions: Agenda setter and beneficiary (institutional/constrained) â produces prognosis and controls access
 *   - disabled_advocacy_organizations: Excluded voice (organized/mobile) â contests the reading from outside
 *   - courts_or_legislatures: Analytical observer (institutional/analytical) â reviews but typically defers
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(personhood_boundary__potential_based_reading, 0.68).
domain_priors:suppression_score(personhood_boundary__potential_based_reading, 0.62).
domain_priors:theater_ratio(personhood_boundary__potential_based_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(personhood_boundary__potential_based_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(personhood_boundary__potential_based_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(personhood_boundary__potential_based_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(personhood_boundary__potential_based_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(personhood_boundary__potential_based_reading, resistance, 0.66).

% --- Constraint claim ---
narrative_ontology:constraint_claim(personhood_boundary__potential_based_reading, tangled_rope).
narrative_ontology:human_readable(personhood_boundary__potential_based_reading, "Potential-for-Rational-Agency Personhood Boundary").
narrative_ontology:topic_domain(personhood_boundary__potential_based_reading, "moral_philosophy/historical_ethics/commitment_systems").

domain_priors:requires_active_enforcement(personhood_boundary__potential_based_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(personhood_boundary__potential_based_reading, '56d32cd2-186f-4774-ba78-21a00dfbe492').
narrative_ontology:cs_kernel_codification('56d32cd2-186f-4774-ba78-21a00dfbe492', formalized).
narrative_ontology:cs_authority_grounding('56d32cd2-186f-4774-ba78-21a00dfbe492', expertise).
narrative_ontology:cs_interpretation_layer_present('56d32cd2-186f-4774-ba78-21a00dfbe492').
narrative_ontology:cs_reading_relation('56d32cd2-186f-4774-ba78-21a00dfbe492', personhood_boundary__birth_threshold_reading, coexists_with).
narrative_ontology:cs_reading_relation('56d32cd2-186f-4774-ba78-21a00dfbe492', personhood_boundary__fitness_contingent_reading, forecloses).
narrative_ontology:cs_axiom('56d32cd2-186f-4774-ba78-21a00dfbe492', foundational, potential_for_rational_agency_grounds_moral_standing).
narrative_ontology:cs_axiom_status(potential_for_rational_agency_grounds_moral_standing, holdable).
narrative_ontology:cs_axiom_grounding('56d32cd2-186f-4774-ba78-21a00dfbe492', potential_for_rational_agency_grounds_moral_standing, deontological).
narrative_ontology:cs_axiom('56d32cd2-186f-4774-ba78-21a00dfbe492', secondary, parental_and_medical_authority_to_assess_potential).
narrative_ontology:cs_axiom_status(parental_and_medical_authority_to_assess_potential, holdable).
narrative_ontology:cs_axiom_grounding('56d32cd2-186f-4774-ba78-21a00dfbe492', parental_and_medical_authority_to_assess_potential, conventional).
narrative_ontology:cs_reference_frame('56d32cd2-186f-4774-ba78-21a00dfbe492', potential_as_protective_criterion).
narrative_ontology:cs_drift_state('56d32cd2-186f-4774-ba78-21a00dfbe492', post_crpd_disability_rights_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('56d32cd2-186f-4774-ba78-21a00dfbe492', '').
narrative_ontology:cs_kernel_id(personhood_boundary__potential_based_reading, personhood_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(personhood_boundary__potential_based_reading, parental_decision_makers).
narrative_ontology:constraint_beneficiary(personhood_boundary__potential_based_reading, medical_institutions).
narrative_ontology:constraint_victim(personhood_boundary__potential_based_reading, infants_with_contested_potential).
narrative_ontology:constraint_victim(personhood_boundary__potential_based_reading, dissenting_family_members).
narrative_ontology:constraint_vindicates(personhood_boundary__potential_based_reading, potential_for_rational_agency_grounds_moral_standing).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Their future rational agency is uncertain and is assessed by adults. They bear the bodily and relational consequences of the assessment, cannot contest it, and may be moved from the protected community to the unprotected one if the prognosis crosses the threshold.
narrative_ontology:constraint_stakeholder(personhood_boundary__potential_based_reading, infants_with_contested_potential, payer,
    powerless, biographical, trapped, local).

% Judged to lack the potential the reading treats as the ground of standing, they fall outside the moral community it constitutes. Decisions about treatment and care are made about them by others; they have no standing to object and are spoken for, if at all, by advocates.
narrative_ontology:constraint_stakeholder(personhood_boundary__potential_based_reading, severely_disabled_infants_judged_lacking_potential, excluded,
    powerless, biographical, trapped, local).

% They disagree with the exclusion judgment but do not control it. They bear grief, care burdens, and family conflict while the decisional authority sits elsewhere. Exit means withdrawing from the dispute or from the relationship, both costly.
narrative_ontology:constraint_stakeholder(personhood_boundary__potential_based_reading, dissenting_family_members, payer,
    moderate, biographical, constrained, local).

% They hold legal authority to consent to or refuse treatment in consultation with clinicians. The reading gives their judgment about potential a decisive role; they may experience this as responsibility, as relief from an unbearable burden, or as coercion by institutions that frame the choice.
narrative_ontology:constraint_stakeholder(personhood_boundary__potential_based_reading, parental_decision_makers, agenda_setter,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(personhood_boundary__potential_based_reading, parental_decision_makers, beneficiary).

% They produce the prognoses, administer the criteria, and control access to treatment. The reading expands their discretion and reduces their obligation to treat where standing is denied; they are constrained by law and professional ethics but remain the seat that operationalizes the boundary.
narrative_ontology:constraint_stakeholder(personhood_boundary__potential_based_reading, medical_institutions, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(personhood_boundary__potential_based_reading, medical_institutions, beneficiary).

% They contest the reading as discriminatory and argue that potential is being used to justify exclusion. They are organized and mobile but are not seated at the bedside or in the statutory criteria; their objection enters only through litigation, public advocacy, or invited consultation.
narrative_ontology:constraint_stakeholder(personhood_boundary__potential_based_reading, disabled_advocacy_organizations, excluded,
    organized, generational, mobile, national).

% They review disputes over the boundary, set legal limits on parental and medical authority, and can revise the criteria. They typically defer to clinical judgment about potential while adjudicating whether the exclusion judgment followed procedure.
narrative_ontology:constraint_stakeholder(personhood_boundary__potential_based_reading, courts_or_legislatures, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(personhood_boundary__potential_based_reading, medical_institutions).
narrative_ontology:fixing_cost_class(personhood_boundary__potential_based_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared criterion for moral and legal standing when an infant's future rational agency is uncertain or absent, and allocates decision authority among parents, clinicians, courts, and the state.
% TRANSFER_FUNCTION: Moves standing, protective obligation, and decisional authority away from infants judged to lack potential and toward parents and medical institutions; care resources and legal liability follow the same boundary.
% ABSENT_VOICES: The infants themselves cannot speak in the assessment. Disability advocacy organizations and dissenting relatives are outside the decision; they would argue that potential is being used to justify exclusion and that the cost of prognostic error falls on the least powerful party.
% DISAPPEARANCE_RATIONALE: If the reading vanished overnight, the legal and moral status of severely disabled infants, the scope of parental authority, and the liability of medical institutions would reorganize around a different boundary criterion. Treatment obligations, guardianship, and resource allocation would all shift.
% FOUNDING_PROBLEM: How to fix moral standing and decision authority when an infant's future rational agency is uncertain or absent, without either treating every born human as a person regardless of capacity or leaving the question to unaccountable discretion.
% FOUNDING_PROBLEM_CORROBORATION: Medical ethicists and disability rights scholars outside the benefiting institutions attest that the problem remains contested; they disagree about whether the potential criterion resolves it or merely relocates discretion. Parental and clinical beneficiaries attest that the criterion is necessary for humane decisions, while advocacy organizations attest that it licenses exclusion.
narrative_ontology:disappearance_verdict(personhood_boundary__potential_based_reading, world_rearranges).
narrative_ontology:founding_problem_status(personhood_boundary__potential_based_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(personhood_boundary__potential_based_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(personhood_boundary__potential_based_reading, 'none', 1).
narrative_ontology:epsilon_provenance(personhood_boundary__potential_based_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(personhood_boundary__potential_based_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(personhood_boundary__potential_based_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(personhood_boundary__potential_based_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.68 because the arrangement transfers standing and authority away from the assessed infant and toward the deciding seats. Suppression is 0.62 because exclusion judgments require legal and clinical enforcement rather than mere persuasion. Theater ratio is 0.45: the reading still does real moral work, but a growing share of its justification is performative, framing exclusion in protective language while the operative boundary remains. Accessibility collapse is 0.42 because alternative readings remain available in public discourse but are not available at the bedside. Resistance is 0.66 because disability advocacy contests the reading directly. The measurement series uses one shared time grid so every tracked metric is authored at every examined point; both extraction and theater rise gradually across the interval.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seats, potential assessment is a humane triage that prevents pointless suffering and allocates scarce care. From the payer seats, the same assessment is an externally imposed judgment about whose life is protectable, made without their participation. The engine should compute divergent per-seat classifications because the same structural data appears as coordination to those exercising authority and as extraction to those subjected to it.
 *
 * DIRECTIONALITY LOGIC:
 *   Parental decision-makers and medical institutions are the declared beneficiaries: they gain authority, discretion, and liability relief. Infants with contested potential and dissenting family members are the declared victims: they bear the bodily, emotional, and relational costs. The class of severely disabled infants judged to lack potential is recorded as excluded rather than as beneficiaries, because the reading's own criterion places them outside the moral community; the structural declaration records that exclusion rather than converting it into standing. Advocacy organizations are excluded from the conversation but retain organized power.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is contested, not dead: decision-makers still face the question of how to treat infants whose future agency is uncertain. The reading's mandate has not atrophied into pure theater; assessment and enforcement remain functional. But theater ratio rises as the criterion is increasingly justified in protective language while exclusion persists. The tangled-rope classification prevents two errors: reading the coordination function as pure rope would ignore the asymmetric costs, while reading the exclusion as pure snare would ignore the genuine problem of moral uncertainty and the absence of an obviously better decision procedure.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Which structural element of the personhood_boundary kernel does this reading fix, and what would the sibling readings change?',
    'Compare this reading''s structural data against the birth_threshold and fitness_contingent readings: victim-set membership, authority location, and the criterion for standing.',
    'If the disagreement is only about the timing of the same protective criterion, the readings converge and extraction is lower. If the criterion itself differs, the victim set and directionality diverge sharply.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Records that this is one reading of the personhood_boundary kernel and what a sibling reading would change structurally.').

omega_variable(
    potential_assessment_reliability,
    'How reliably can potential for rational agency be assessed in severely disabled infants, and who bears the cost of error?',
    'Longitudinal outcome studies, independent second assessments, and comparison of decisions made with and without independent advocacy.',
    'If assessment is unreliable, the reading''s coordination function is weaker and its extraction and suppression are higher. If assessment is reliable, the boundary is more defensible.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(potential_assessment_reliability, empirical, 'Whether prognostic error is a marginal or central feature of the potential boundary.').

omega_variable(
    authority_capture_in_exclusion_judgments,
    'Does parental and medical authority to make exclusion judgments serve the infant''s interests or the decision-makers'' interests?',
    'Compare outcomes where parents and clinicians agree against cases where independent advocates contest the judgment; examine resource and liability effects.',
    'If authority is captured, the beneficiary structure is extractive rather than coordinative and the tangled-rope classification is too mild. If it is not captured, the classification may be too severe.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(authority_capture_in_exclusion_judgments, empirical, 'Whether the authority to exclude is exercised for the infant or for the seats that hold it.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(personhood_boundary__potential_based_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(pers_tr_t0, personhood_boundary__potential_based_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(pers_tr_t5, personhood_boundary__potential_based_reading, theater_ratio, 5, 0.23).
narrative_ontology:measurement(pers_tr_t10, personhood_boundary__potential_based_reading, theater_ratio, 10, 0.27).
narrative_ontology:measurement(pers_tr_t15, personhood_boundary__potential_based_reading, theater_ratio, 15, 0.32).
narrative_ontology:measurement(pers_tr_t20, personhood_boundary__potential_based_reading, theater_ratio, 20, 0.37).
narrative_ontology:measurement(pers_tr_t25, personhood_boundary__potential_based_reading, theater_ratio, 25, 0.42).
narrative_ontology:measurement(pers_tr_t30, personhood_boundary__potential_based_reading, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(pers_be_t0, personhood_boundary__potential_based_reading, base_extractiveness, 0, 0.52).
narrative_ontology:measurement(pers_be_t5, personhood_boundary__potential_based_reading, base_extractiveness, 5, 0.55).
narrative_ontology:measurement(pers_be_t10, personhood_boundary__potential_based_reading, base_extractiveness, 10, 0.58).
narrative_ontology:measurement(pers_be_t15, personhood_boundary__potential_based_reading, base_extractiveness, 15, 0.61).
narrative_ontology:measurement(pers_be_t20, personhood_boundary__potential_based_reading, base_extractiveness, 20, 0.64).
narrative_ontology:measurement(pers_be_t25, personhood_boundary__potential_based_reading, base_extractiveness, 25, 0.66).
narrative_ontology:measurement(pers_be_t30, personhood_boundary__potential_based_reading, base_extractiveness, 30, 0.68).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(personhood_boundary__potential_based_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(personhood_boundary__potential_based_reading, identity_coordination).
narrative_ontology:affects_constraint(personhood_boundary__potential_based_reading, personhood_boundary__birth_threshold_reading).
narrative_ontology:affects_constraint(personhood_boundary__potential_based_reading, personhood_boundary__fitness_contingent_reading).

% DUAL FORMULATION NOTE:
% The personhood_boundary kernel decomposes into readings with distinct victim sets and authority locations. This story is the potential-based member of the family and is linked to its sibling readings so comparison and contamination analysis can propagate.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

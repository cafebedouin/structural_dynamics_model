% ============================================================================
% CONSTRAINT STORY: deferential_realism_ontology__immutable_diagnostic_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_deferential_realism_ontology__immutable_diagnostic_reading, []).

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
 *   constraint_id: deferential_realism_ontology__immutable_diagnostic_reading
 *   human_readable: Immutable Diagnostic Reading of the Constraint Typology
 *   domain: epistemology/normative_theory/institutional_design
 *
 * SUMMARY:
 *   This constraint is the immutable_diagnostic_reading of the
 *   deferential_realism_ontology kernel: the reading on which the typology is
 *   an observational instrument with fixed referents, so that a disagreement
 *   about how a case should be typed is an observational deficiency
 *   correctable by better measurement. The story is not about whether
 *   extraction exists; it is about the arrangement that adjudicates how
 *   extraction is described. That arrangement coordinates genuinely (a
 *   shared, checkable vocabulary across domains) and enforces genuinely (a
 *   fail-closed schema, a classification engine, a corpus of certified
 *   stories, and custodians who set thresholds). The authored claim is
 *   tangled_rope and the authored metrics describe moderate extraction with
 *   high suppression of alternative framings; the reading's own presentation
 *   is closer to pure coordination, and that divergence is the measurement
 *   this story exists to take. This is one reading only:
 *   hybrid_pragmatic_reading and rhetorical_scaffold_reading are separate
 *   constraints with their own epsilon, linked through
 *   network.affects_constraints.
 *
 * KEY AGENTS:
 *   - framework_custodians: agenda setter (institutional/constrained) - administer the schema, engine, and thresholds; their authority depends on the fixed-referent premise
 *   - applied_constraint_analysts: primary beneficiary (organized/mobile) - gain a transferable comparative vocabulary and a citable shared instrument
 *   - corpus_contributing_authors: primary target (moderate/constrained) - perform the measurement labor and absorb fail-closed validation
 *   - rhetorical_framing_proponents: dissenting payer (moderate/constrained) - hold that the typology is normative vocabulary and must express it as one reading of a fixed-referent kernel
 *   - hybrid_pragmatic_proponents: dissenting payer (moderate/constrained) - argue the contested periphery turns on normative judgment
 *   - classified_subject_populations: excluded (powerless/constrained) - described by others, absent from the classification conversation
 *   - epistemic_instrument_observers: analytical observer (analytical/analytical) - study the typology as a measurement instrument
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(deferential_realism_ontology__immutable_diagnostic_reading, 0.48).
domain_priors:suppression_score(deferential_realism_ontology__immutable_diagnostic_reading, 0.72).
domain_priors:theater_ratio(deferential_realism_ontology__immutable_diagnostic_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(deferential_realism_ontology__immutable_diagnostic_reading, extractiveness, 0.48).
narrative_ontology:constraint_metric(deferential_realism_ontology__immutable_diagnostic_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(deferential_realism_ontology__immutable_diagnostic_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(deferential_realism_ontology__immutable_diagnostic_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(deferential_realism_ontology__immutable_diagnostic_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(deferential_realism_ontology__immutable_diagnostic_reading, tangled_rope).
narrative_ontology:human_readable(deferential_realism_ontology__immutable_diagnostic_reading, "Immutable Diagnostic Reading of the Constraint Typology").
narrative_ontology:topic_domain(deferential_realism_ontology__immutable_diagnostic_reading, "epistemology/normative_theory/institutional_design").

domain_priors:requires_active_enforcement(deferential_realism_ontology__immutable_diagnostic_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(deferential_realism_ontology__immutable_diagnostic_reading, '333db5eb-42ec-40a8-87cf-514035f02ec5').
narrative_ontology:cs_kernel_codification('333db5eb-42ec-40a8-87cf-514035f02ec5', formalized).
narrative_ontology:cs_authority_grounding('333db5eb-42ec-40a8-87cf-514035f02ec5', expertise).
narrative_ontology:cs_interpretation_layer_present('333db5eb-42ec-40a8-87cf-514035f02ec5').
narrative_ontology:cs_reading_relation('333db5eb-42ec-40a8-87cf-514035f02ec5', deferential_realism_ontology__hybrid_pragmatic_reading, influences).
narrative_ontology:cs_reading_relation('333db5eb-42ec-40a8-87cf-514035f02ec5', deferential_realism_ontology__rhetorical_scaffold_reading, forecloses).
narrative_ontology:cs_axiom('333db5eb-42ec-40a8-87cf-514035f02ec5', foundational, typology_referents_are_observer_independent).
narrative_ontology:cs_axiom_status(typology_referents_are_observer_independent, holdable).
narrative_ontology:cs_axiom_grounding('333db5eb-42ec-40a8-87cf-514035f02ec5', typology_referents_are_observer_independent, empirically_contingent).
narrative_ontology:cs_axiom('333db5eb-42ec-40a8-87cf-514035f02ec5', secondary, classification_dispute_is_measurement_error).
narrative_ontology:cs_axiom_status(classification_dispute_is_measurement_error, holdable).
narrative_ontology:cs_axiom_grounding('333db5eb-42ec-40a8-87cf-514035f02ec5', classification_dispute_is_measurement_error, empirically_contingent).
narrative_ontology:cs_reference_frame('333db5eb-42ec-40a8-87cf-514035f02ec5', fixed_referent_measurement_instrument).
narrative_ontology:cs_drift_state('333db5eb-42ec-40a8-87cf-514035f02ec5', contemporary_reading_indexed_corpus, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('333db5eb-42ec-40a8-87cf-514035f02ec5', '').
narrative_ontology:cs_kernel_id(deferential_realism_ontology__immutable_diagnostic_reading, deferential_realism_ontology).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(deferential_realism_ontology__immutable_diagnostic_reading, framework_custodians).
narrative_ontology:constraint_beneficiary(deferential_realism_ontology__immutable_diagnostic_reading, applied_constraint_analysts).
narrative_ontology:constraint_victim(deferential_realism_ontology__immutable_diagnostic_reading, rhetorical_framing_proponents).
narrative_ontology:constraint_victim(deferential_realism_ontology__immutable_diagnostic_reading, hybrid_pragmatic_proponents).
narrative_ontology:constraint_victim(deferential_realism_ontology__immutable_diagnostic_reading, corpus_contributing_authors).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(deferential_realism_ontology__immutable_diagnostic_reading, hybrid_pragmatic_proponents).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Maintain the schema, the classification engine, the metric thresholds, and the documentation that defines what counts as a valid story. Their standing to settle classification disputes rests on the claim that the typology measures something independent of the classifier. They gain authority over the vocabulary's meaning and over which analyses are certified; leaving would mean abandoning the corpus and the position it supports.
narrative_ontology:constraint_stakeholder(deferential_realism_ontology__immutable_diagnostic_reading, framework_custodians, agenda_setter,
    institutional, generational, constrained, global).

% Use the vocabulary to make comparative claims across institutions and domains. They receive a citable, shared measurement language and can compare cases that would otherwise be incommensurable. They can move to another framework, but at the cost of losing the shared corpus and the audience that reads it; inside the framework they must accept its categories and thresholds as given.
narrative_ontology:constraint_stakeholder(deferential_realism_ontology__immutable_diagnostic_reading, applied_constraint_analysts, beneficiary,
    organized, biographical, mobile, global).

% Do the measurement labor: convert situations into schema-conformant structures, assign metric values, declare parties and seats, and absorb fail-closed validation when a story is rejected. Their work enters a corpus they do not control and is certified by machinery they did not build. They receive credit and legitimacy from participation, and pay in conformity time and in having their judgments normalized to categories they did not choose.
narrative_ontology:constraint_stakeholder(deferential_realism_ontology__immutable_diagnostic_reading, corpus_contributing_authors, payer,
    moderate, biographical, constrained, global).

% Hold that the typology is a normative vocabulary: a mechanism is named coercive when it serves illegitimate beneficiaries, and the framework's value lies in its persuasive force rather than in its measurement. They are admitted to the conversation only as one reading of a kernel whose structure already assumes fixed referents, so their position is recoded as a variant rather than as a denial. They can leave the framework but lose the audience.
narrative_ontology:constraint_stakeholder(deferential_realism_ontology__immutable_diagnostic_reading, rhetorical_framing_proponents, payer,
    moderate, biographical, constrained, global).

% Hold that the typology has a fixed core grounded in physical and coordination limits but a contested periphery where classification turns on judgments about legitimate beneficiaries. They are served by the instrument for the core and pressed to defend the periphery against the demand for better measurement. Exiting means giving up the core vocabulary they find useful.
narrative_ontology:constraint_stakeholder(deferential_realism_ontology__immutable_diagnostic_reading, hybrid_pragmatic_proponents, payer,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(deferential_realism_ontology__immutable_diagnostic_reading, hybrid_pragmatic_proponents, beneficiary).

% The people and groups whose situations are classified by others. They do not author the descriptions, do not sit where types are assigned, and may not recognize their own situation in the categories applied to it. What flows from them is raw material for the corpus; what flows to them is a public description they did not consent to and cannot easily contest.
narrative_ontology:constraint_stakeholder(deferential_realism_ontology__immutable_diagnostic_reading, classified_subject_populations, excluded,
    powerless, biographical, constrained, local).

% Study the typology as a measurement instrument: whether its categories converge with outside coders, whether the scales are calibrated, and whether normative commitments enter through the choice of structural inputs. They can analyze but cannot settle the dispute from inside the instrument, and they hold no authority over its thresholds.
narrative_ontology:constraint_stakeholder(deferential_realism_ontology__immutable_diagnostic_reading, epistemic_instrument_observers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(deferential_realism_ontology__immutable_diagnostic_reading, framework_custodians).
narrative_ontology:fixing_cost_class(deferential_realism_ontology__immutable_diagnostic_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, checkable form for claims about coordination and its costs: the same vocabulary, the same metrics, and the same structural inputs across domains, so that two analyses of different institutions can be compared and disputed on common ground rather than in local idioms.
% TRANSFER_FUNCTION: Moves classification labor and interpretive authority: contributing authors convert situations into schema-conformant structures; the engine and custodians convert those into certified types; legitimacy and the authority to adjudicate flow back to the instrument and to its custodians.
% ABSENT_VOICES: The populations whose situations are classified are described by others and are not in the room; so are practitioners who reject the vocabulary wholesale, since a party that denies the kernel has referents cannot be seated as a reading of it. They would object that the categories impose an outside account on lived situations and that a normative disagreement is being processed as a measurement gap.
% DISAPPEARANCE_RATIONALE: The phenomena the typology names would persist unchanged if it vanished: arrangements that coordinate and arrangements that concentrate costs do not depend on being described. What would reorganize immediately is the arrangement built on the description: the corpus, the comparative claims, the engine's certified verdicts, and the sibling dispute itself. Whether that counts as the world rearranging is exactly what the readings dispute: the rhetorical reading says only the vocabulary goes; this reading says the diagnostic capacity goes with it.
% FOUNDING_PROBLEM: Cross-domain critiques of extraction were incommensurable: 'this is coercion' and 'this is just coordination' had no common measurement form, so each dispute restarted from local vocabulary and could be settled by whoever held the most authority rather than by checkable structure.
% FOUNDING_PROBLEM_CORROBORATION: The problem's liveness is attested outside the benefiting set: normative critics and rival frameworks also begin from the incommensurability of extraction claims, and they do not need the instrument to see it. What is NOT corroborated from outside is this reading's solution claim that the referents are fixed and epsilon discoverable: no independent coding literature attests that the typology's categories converge with outside observers, and the framework's own documentation now records epsilon as reading-indexed.
narrative_ontology:disappearance_verdict(deferential_realism_ontology__immutable_diagnostic_reading, contested).
narrative_ontology:founding_problem_status(deferential_realism_ontology__immutable_diagnostic_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(deferential_realism_ontology__immutable_diagnostic_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(deferential_realism_ontology__immutable_diagnostic_reading, 'none', 1).
narrative_ontology:epsilon_provenance(deferential_realism_ontology__immutable_diagnostic_reading, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(deferential_realism_ontology__immutable_diagnostic_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(deferential_realism_ontology__immutable_diagnostic_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(deferential_realism_ontology__immutable_diagnostic_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.48) rather than high: the dominant burden is conformity labor and framing translation rather than rent, and the vocabulary performs comparative work users could not get for free. Suppression is high (0.72) because the reading's central move converts a normative disagreement into a measurement gap: once 'misclassification is error correctable through better observation' is accepted, a dissenter must produce better data rather than a better argument, and fail-closed validation enforces the form of that demand. Theater is moderate (0.38): the apparatus is functional, but a growing share of activity is certification, provenance recording, and schema maintenance relative to the epistemic gain those activities produce. Accessibility collapse is moderate (0.55) because ordinary language and rival frameworks remain available; resistance is moderate (0.45) because the sibling readings and outside critics actively contest the instrument's status. All series run on one shared grid (0,2,4,6,8,10) so no metric is sampled on a different time base; suppression_requirement is tracked because this story's dynamic is precisely the maturing of the enforcement apparatus, not a static picture.
 *
 * PERSPECTIVAL GAP:
 *   Seats compute differently. From the custodians' seat the arrangement is an instrument maintained at cost, and the demand for measurement is a service to clarity. From the contributing authors' seat the same structure is a fail-closed gate that rejects their judgment in the schema's name. From the dissenters' seat it is an authority that has already decided the question by naming their objection a bad measurement. From the classified subjects' seat it is an outside description. The engine computes these divergences from power and exit; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: framework_custodians (institutional power, constrained exit) hold authority over classification and over the vocabulary's meaning; applied_constraint_analysts (organized power, mobile exit) hold a transferable comparative language. Both sit toward the beneficiary end, though the custodians are less mobile and therefore less cleanly subsidized. Targets: corpus_contributing_authors pay conformity labor under constrained exit; rhetorical_framing_proponents and hybrid_pragmatic_proponents pay by having their positions recoded as readings of a kernel whose structure presupposes the answer. Classified subject populations are excluded rather than coordinated: they are the object of description, not a party to it. No proposition is listed as a beneficiary; nothing collects on a doctrine's behalf.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the typology's diagnostic function has outlived its use. It has not: the founding problem (incommensurable extraction claims) is still live, and the corpus still produces comparative claims that would otherwise be unavailable. The analysis must separate this from a piton reading - the apparatus is not merely theatrical, since theater is moderate and classification work is real - and from a rope reading - pure coordination would show symmetric directionality, and it does not, because dissenters bear translation costs that custodians do not. tangled_rope is authored on that basis: a genuine coordination function and an asymmetric burden carried through the same structure, held in place by active enforcement (schema validation, engine certification, threshold authority). If the measurement program were abandoned while certification remained, the constraint would drift toward piton; if normative classification were admitted and dissenters' costs removed, it would drift toward rope. Keeping coordination evidence and extraction evidence in one record is what prevents mislabeling in both directions.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story is one reading of the deferential_realism_ontology kernel; where exactly does the immutable_diagnostic_reading diverge from its siblings?',
    'Compare against the hybrid_pragmatic_reading and rhetorical_scaffold_reading stories: if the disagreement survives agreement on every metric value and is located at the interpretive status of the metric (discovered versus declared), the readings are not measurement rivals.',
    'If the disagreement is interpretive, the claim that disputes are correctable by observation fails, and the account drifts toward the rhetorical reading''s description of an authority structure operating under a measurement story.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'One reading of the deferential_realism_ontology kernel; disagreement located at the status of the metric, not its value.').

omega_variable(
    epsilon_discoverability,
    'Do independent classifiers converge on the same epsilon and type for the same case without sharing the framework''s training and vocabulary?',
    'Inter-coder studies with coders trained outside the framework, compared against framework-trained coders on the same corpus of cases.',
    'High convergence supports the reading''s claim that epsilon is discovered; systematic divergence along normative lines supports the claim that epsilon is constructed and the typology is a normative vocabulary.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(epsilon_discoverability, empirical, 'Whether epsilon is a discoverable property or a constructed metric.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression of alternative framings structural (schema validation, compiler rejection, engine verdicts) or internalized (practitioners come to experience normative objections as bad measurement)?',
    'Post-exit trajectory: observe dissenters who leave the framework; if they continue to police their own objections as measurement errors, the suppression is partly internalized.',
    'If internalized, effective suppression is higher than the structural measure and the constraint sits nearer the pure-extraction end than the authored tangled_rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression of alternative framings.').

omega_variable(
    fixed_referent_status,
    'Are the typology''s referents fixed by the world, or fixed by the framework''s definitions and therefore revisable?',
    'Test whether a case satisfying the framework''s extraction criteria but violating no independent measure of harm still classifies as extractive; if so, the referent is definitional.',
    'If definitional, mountains and extraction mechanisms are not the same kind of object and the reading''s flat ontology of referents fails, supporting the hybrid reading''s core/periphery split instead.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(fixed_referent_status, conceptual, 'Whether the fixed referents are worldly or definitional.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(deferential_realism_ontology__immutable_diagnostic_reading, 0, 10).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(defe_tr_t0, deferential_realism_ontology__immutable_diagnostic_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(defe_tr_t2, deferential_realism_ontology__immutable_diagnostic_reading, theater_ratio, 2, 0.14).
narrative_ontology:measurement(defe_tr_t4, deferential_realism_ontology__immutable_diagnostic_reading, theater_ratio, 4, 0.18).
narrative_ontology:measurement(defe_tr_t6, deferential_realism_ontology__immutable_diagnostic_reading, theater_ratio, 6, 0.24).
narrative_ontology:measurement(defe_tr_t8, deferential_realism_ontology__immutable_diagnostic_reading, theater_ratio, 8, 0.31).
narrative_ontology:measurement(defe_tr_t10, deferential_realism_ontology__immutable_diagnostic_reading, theater_ratio, 10, 0.38).

% Extraction over time
narrative_ontology:measurement(defe_be_t0, deferential_realism_ontology__immutable_diagnostic_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(defe_be_t2, deferential_realism_ontology__immutable_diagnostic_reading, base_extractiveness, 2, 0.32).
narrative_ontology:measurement(defe_be_t4, deferential_realism_ontology__immutable_diagnostic_reading, base_extractiveness, 4, 0.36).
narrative_ontology:measurement(defe_be_t6, deferential_realism_ontology__immutable_diagnostic_reading, base_extractiveness, 6, 0.4).
narrative_ontology:measurement(defe_be_t8, deferential_realism_ontology__immutable_diagnostic_reading, base_extractiveness, 8, 0.44).
narrative_ontology:measurement(defe_be_t10, deferential_realism_ontology__immutable_diagnostic_reading, base_extractiveness, 10, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(defe_su_t0, deferential_realism_ontology__immutable_diagnostic_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(defe_su_t2, deferential_realism_ontology__immutable_diagnostic_reading, suppression_requirement, 2, 0.44).
narrative_ontology:measurement(defe_su_t4, deferential_realism_ontology__immutable_diagnostic_reading, suppression_requirement, 4, 0.52).
narrative_ontology:measurement(defe_su_t6, deferential_realism_ontology__immutable_diagnostic_reading, suppression_requirement, 6, 0.6).
narrative_ontology:measurement(defe_su_t8, deferential_realism_ontology__immutable_diagnostic_reading, suppression_requirement, 8, 0.67).
narrative_ontology:measurement(defe_su_t10, deferential_realism_ontology__immutable_diagnostic_reading, suppression_requirement, 10, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(deferential_realism_ontology__immutable_diagnostic_reading, information_standard).
narrative_ontology:affects_constraint(deferential_realism_ontology__immutable_diagnostic_reading, deferential_realism_ontology__hybrid_pragmatic_reading).
narrative_ontology:affects_constraint(deferential_realism_ontology__immutable_diagnostic_reading, deferential_realism_ontology__rhetorical_scaffold_reading).

% DUAL FORMULATION NOTE:
% The deferential_realism_ontology kernel decomposes into three readings sharing one referent (the typology as an instrument) but assessing it differently: the immutable_diagnostic_reading finds fixed referents and discoverable epsilon; the hybrid_pragmatic_reading finds a fixed core with a normative periphery; the rhetorical_scaffold_reading finds a normative vocabulary whose function is persuasive. Their epsilon values differ because the readings disagree about whether the apparatus's costs are coordination cost or extraction. They are linked rather than merged so each keeps a single stable epsilon.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

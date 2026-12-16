% ============================================================================
% CONSTRAINT STORY: us_constitution_text__originalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_us_constitution_text__originalist_reading, []).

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
    narrative_ontology:measurement_basis/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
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
 *   constraint_id: us_constitution_text__originalist_reading
 *   human_readable: Originalist Reading of the United States Constitutional Text
 *   domain: legal/constitutional
 *
 * SUMMARY:
 *   This story is one reading of the kernel us_constitution_text: the claim
 *   that constitutional meaning was fixed at ratification and that
 *   interpretation must recover the original public understanding. It is a
 *   member of a three-story constraint family with
 *   us_constitution_text__living_constitutionalist_reading and
 *   us_constitution_text__positivist_reading. The readings share the kernel
 *   text but are structurally distinct constraints with different epsilon
 *   values: the originalist reading treats the ratification-era record as an
 *   evidentiary gate that determines which claims are cognizable at all, the
 *   living reading treats contemporary self-understanding as the
 *   meaning-fixing reference point, and the positivist reading treats formal
 *   enactment as the source of validity without committing to historical
 *   meaning. The interval spans 1971 to 2021 (t=0 maps to 1971, t=50 to
 *   2021), the period in which the reading moved from a minority academic
 *   position to the operative method of a judicial majority.
 *
 * KEY AGENTS:
 *   - originalist_judiciary: agenda setter (institutional/constrained) - decides which historical sources count and what they must show
 *   - conservative_legal_movement: beneficiary (organized/mobile) - staffs the pipeline and collects the outcomes without being bound by the evidentiary discipline
 *   - unenumerated_rights_claimants: payer (powerless/constrained) - must recast claims in ratification-era idiom or lose
 *   - federal_administrative_agencies: payer (institutional/constrained) - must locate every delegated authority in an enumerated clause or a clear statement
 *   - living_constitutionalist_jurists: excluded (organized/constrained) - audible but not admissible in the deciding framework
 *   - legal_historians: observer (moderate/mobile) - supply the evidence both sides use selectively
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(us_constitution_text__originalist_reading, 0.62).
domain_priors:suppression_score(us_constitution_text__originalist_reading, 0.65).
domain_priors:theater_ratio(us_constitution_text__originalist_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(us_constitution_text__originalist_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(us_constitution_text__originalist_reading, suppression_requirement, 0.65).
narrative_ontology:constraint_metric(us_constitution_text__originalist_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(us_constitution_text__originalist_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(us_constitution_text__originalist_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(us_constitution_text__originalist_reading, tangled_rope).
narrative_ontology:human_readable(us_constitution_text__originalist_reading, "Originalist Reading of the United States Constitutional Text").
narrative_ontology:topic_domain(us_constitution_text__originalist_reading, "legal/constitutional").

domain_priors:requires_active_enforcement(us_constitution_text__originalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(us_constitution_text__originalist_reading, 'da230c67-496e-4142-a7bc-cbcdf051fe04').
narrative_ontology:cs_kernel_codification('da230c67-496e-4142-a7bc-cbcdf051fe04', fixed_text).
narrative_ontology:cs_authority_grounding('da230c67-496e-4142-a7bc-cbcdf051fe04', lineage).
narrative_ontology:cs_interpretation_layer_present('da230c67-496e-4142-a7bc-cbcdf051fe04').
narrative_ontology:cs_reading_relation('da230c67-496e-4142-a7bc-cbcdf051fe04', us_constitution_text__living_constitutionalist_reading, coexists_with).
narrative_ontology:cs_reading_relation('da230c67-496e-4142-a7bc-cbcdf051fe04', us_constitution_text__positivist_reading, influences).
narrative_ontology:cs_axiom('da230c67-496e-4142-a7bc-cbcdf051fe04', foundational, original_public_meaning_controls_interpretation).
narrative_ontology:cs_axiom_status(original_public_meaning_controls_interpretation, holdable).
narrative_ontology:cs_axiom_grounding('da230c67-496e-4142-a7bc-cbcdf051fe04', original_public_meaning_controls_interpretation, conventional).
narrative_ontology:cs_axiom('da230c67-496e-4142-a7bc-cbcdf051fe04', secondary, framers_subjective_intent_controls_interpretation).
narrative_ontology:cs_axiom_status(framers_subjective_intent_controls_interpretation, overridden).
narrative_ontology:cs_axiom_grounding('da230c67-496e-4142-a7bc-cbcdf051fe04', framers_subjective_intent_controls_interpretation, conventional).
narrative_ontology:cs_reference_frame('da230c67-496e-4142-a7bc-cbcdf051fe04', ratification_public_meaning).
narrative_ontology:cs_drift_state('da230c67-496e-4142-a7bc-cbcdf051fe04', contemporary_post_new_deal_administrative_state, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('da230c67-496e-4142-a7bc-cbcdf051fe04', '').
narrative_ontology:cs_kernel_id(us_constitution_text__originalist_reading, us_constitution_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(us_constitution_text__originalist_reading, conservative_legal_movement).
narrative_ontology:constraint_victim(us_constitution_text__originalist_reading, unenumerated_rights_claimants).
narrative_ontology:constraint_victim(us_constitution_text__originalist_reading, federal_administrative_agencies).
narrative_ontology:constraint_vindicates(us_constitution_text__originalist_reading, written_constitution_supremacy).
narrative_ontology:constraint_vindicates(us_constitution_text__originalist_reading, popular_sovereignty_at_ratification).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the authority to decide which historical sources count and what they must show. Is bound by the same record it wields: a judge departing from the evidence must justify the departure in the evidence's own terms, and a judge following it must still choose among competing dictionaries, ratification debates, and early practice. With life tenure there is no career exit, only interpretive exit, and interpretive exit costs the judge's own stated method.
narrative_ontology:constraint_stakeholder(us_constitution_text__originalist_reading, originalist_judiciary, agenda_setter,
    institutional, generational, constrained, national).

% Builds and staffs the pipeline that produces judges sympathetic to the method, funds the litigation that supplies historical arguments, and maintains the scholarly apparatus that generates the findings. Collects the legal outcomes the method produces without being personally bound by its evidentiary discipline: members can change arguments, forums, or emphasis when a historical conclusion proves inconvenient.
narrative_ontology:constraint_stakeholder(us_constitution_text__originalist_reading, conservative_legal_movement, beneficiary,
    organized, generational, mobile, national).

% Bring constitutional claims for protection the ratified text never contemplated, over privacy, intimate life, and medical decisions. Bear the cost of a method that requires them to recast their claims in eighteenth- or nineteenth-century idiom or lose, and that treats their strongest contemporary justification as legally irrelevant. Their practical alternative is to persuade a court that the historical record already contains their right, which requires archival research and expert testimony they rarely command.
narrative_ontology:constraint_stakeholder(us_constitution_text__originalist_reading, unenumerated_rights_claimants, payer,
    powerless, biographical, constrained, national).

% Exercise delegated authority with no explicit textual home. Bear the cost of a reading that treats broad delegation as suspect: each exercise of authority must be located in a specific enumerated clause or in a clear statement from Congress. Exit is not exit from the arrangement but from the strategy, either litigating the historical basis of each statute or waiting for a Congress willing to legislate with greater specificity.
narrative_ontology:constraint_stakeholder(us_constitution_text__originalist_reading, federal_administrative_agencies, payer,
    institutional, generational, constrained, national).

% Argue in dissents and scholarship that constitutional meaning develops with the polity's self-understanding. Their reasoning is audible in the conversation but not admissible in the deciding framework: to be answered they must argue on the historical terrain they consider mistaken, and their most characteristic arguments are the ones most sharply filtered out.
narrative_ontology:constraint_stakeholder(us_constitution_text__originalist_reading, living_constitutionalist_jurists, excluded,
    organized, generational, constrained, national).

% Supply the evidence both sides depend on: dictionaries, ratification records, early statutes, and patterns of common-law practice. Their findings are used selectively, cited when they support the desired outcome and discounted as presentist when they document indeterminacy. They hold no stake in the outcomes and can publish regardless of how their work is received in court.
narrative_ontology:constraint_stakeholder(us_constitution_text__originalist_reading, legal_historians, observer,
    moderate, biographical, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(us_constitution_text__originalist_reading, conservative_legal_movement).
narrative_ontology:fixing_cost_class(us_constitution_text__originalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies one public, text-anchored criterion for constitutional meaning so that legislators, litigants, agencies, and courts can anticipate what the founding settlement authorizes without depending on the personal views of the sitting judges, and gives losing parties a reason to accept outcomes as law rather than as preference.
% TRANSFER_FUNCTION: Moves interpretive authority, and the legal outcomes that follow from it, toward those who control the historical-research apparatus and the appointment pipeline; shifts the burden of justification onto claimants who must recast their claims in the idiom of the ratification era.
% ABSENT_VOICES: People whose constitutional interests have no historical antecedent (surveillance, digital search, medical privacy) are absent because the historical record is the gate through which a claim must pass. Legal historians are present but functionally absent when their archival findings support indeterminacy rather than a determinate original meaning, since those findings are usable only when they favor a preferred outcome.
% DISAPPEARANCE_RATIONALE: If the reading vanished overnight, a large doctrinal apparatus would lose its justification within a term: nondelegation and major-questions reasoning, historical tests for firearm and unenumerated-rights cases, and several standing and remedy doctrines. Confirmation politics organized around interpretive commitments would reorganize, and the burden on rights claimants would shift immediately back to contemporary justification. Courts would not stop deciding cases; they would decide them on other stated grounds.
% FOUNDING_PROBLEM: Constitutional adjudication after the New Deal had no stable public criterion: judges resolved contested moral questions through open-ended formulas, and outcomes tracked the preferences of whoever sat on the court. The reading was built to give constitutional meaning a source that is fixed, public, and checkable against evidence rather than against judicial self-direction.
% FOUNDING_PROBLEM_CORROBORATION: The conservative legal movement and originalist judges attest the problem is still live, citing recent decisions constraining agencies as evidence that doctrine had drifted from the enacted text. From outside the benefiting circles, living-constitutionalist scholars, legal historians, and empirical studies of judicial behavior attest that the problem is either solved or merely displaced: they document that judges applying the same method to the same record reach divergent outcomes. No one outside the movement attests that the reading has reduced discretion rather than relocated it.
narrative_ontology:disappearance_verdict(us_constitution_text__originalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(us_constitution_text__originalist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(us_constitution_text__originalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(us_constitution_text__originalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(us_constitution_text__originalist_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(us_constitution_text__originalist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(us_constitution_text__originalist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(us_constitution_text__originalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is tangled rope: the reading performs a real coordination function (a public, checkable criterion for constitutional meaning that does not reduce to the sitting judges' preferences) and simultaneously distributes its costs asymmetrically (claimants without historical antecedents and agencies with delegated authority bear them, while the movement that supplies the interpretive personnel collects the outcomes). Metrics are authored descriptively and independently of the claim: extractiveness 0.62 because the historical gate determines outcomes for whole classes of claims; suppression 0.65 because the method's persistence depends on an actively maintained evidentiary and appointment apparatus rather than on participant consent; theater 0.38 because a growing share of historical argument is performed to reach a predetermined conclusion while a real share does constrain. The temporal series (one shared grid at t = 0, 10, 20, 30, 40, 50) traces the reading's institutional ascent: extraction and theater rise together as historical argument becomes professionalized and ritualized, and suppression_requirement rises because enforcement capacity (law reviews, litigation shops, judicial pipelines, doctrinal elaboration) genuinely hardened over the interval rather than because suppression is stable.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the originalist judiciary the arrangement is a discipline it administers and also submits to: authority and constraint in one position. From the movement that staffs it, the same structure is pure benefit with mobile exit. From the claimants and agencies the structure is a gate that closes off arguments they already have, with no available route around it. From the living-constitutionalist dissenters it is an authority they must argue inside while being structurally unable to win on their own premises. The engine computes this divergence from the structural data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   conservative_legal_movement is the declared beneficiary: it collects outcomes and is not bound by the method's evidentiary discipline, so it sits near the beneficiary end with mobile exit. unenumerated_rights_claimants and federal_administrative_agencies are the declared targets: they bear the gate's costs and their exit is constrained by the scope of constitutional litigation, so they sit near the target end. No directionality overrides are authored: overrides are keyed by power atom, and the two institutional seats (originalist_judiciary and federal_administrative_agencies) are structurally opposite despite sharing the institutional atom, so a single institutional override would corrupt one of them. Their difference is carried instead by the beneficiary/victim declarations, which the derivation reads first.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the discretion-limiting function is still live. If it is, the reading is a tangled rope: genuine coordination plus asymmetric distribution. If the historical record is indeterminate and judges select sources to reach desired outcomes, then the coordination story is cover and the arrangement drifts toward a snare, with the movement as capturer. If the founding problem (unconstrained judicial preference) is genuinely solved while the apparatus persists for its own sake, the theater path carries it toward a piton. The R5 interview is authored as contested rather than dead because the evidence cuts both ways: some margins show real constraint, others show divergence on identical records. The piton test is cost asymmetry, not theatricality, and it is not yet met: the administrator could change the method, but the cost of doing so exceeds what any single administrator bears.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    historical_determinacy,
    'Can the public understanding at ratification be recovered with enough determinacy to constrain outcomes, or does the interpreter''s selection among equally defensible sources decide the case?',
    'Compare independent historical research on the same provision against the outcomes judges reach, and check whether judges reaching opposite results cite different but equally well-supported bodies of evidence.',
    'If the record is indeterminate at the margin, the discretion-limiting function is partly cover and the constraint computes more extractively than its own justification claims.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(historical_determinacy, empirical, 'Whether the historical record fixes outcomes or supplies post hoc justification.').

omega_variable(
    public_whose_understanding,
    'Whose understanding counts as the original public meaning, given that the ratifying public excluded women, enslaved people, the propertyless, and most adults from any voice in the process?',
    'Archival work on popular constitutional culture (pamphlets, petitions, jury practice) set against the official ratification record, or a normative argument for why the excluded understanding remains authoritative.',
    'If the relevant public is the whole public rather than the enfranchised ratifiers, the fixed meaning''s content changes substantially and the victim set either contracts or is confirmed as structurally baked into the founding settlement.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(public_whose_understanding, conceptual, 'The reference public whose understanding is treated as fixed.').

omega_variable(
    constraint_discretion_tradeoff,
    'Has the reading reduced judicial discretion, or relocated it from policy choice into historical source selection?',
    'Measure outcome variance across judges nominally applying the same method to the same provision, and compare it against outcome variance under a living-constitutionalist method.',
    'If discretion is merely relocated, the coordination function is thinner than claimed and the extraction account dominates the classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(constraint_discretion_tradeoff, empirical, 'Whether the method constrains or relocates judicial discretion.').

omega_variable(
    kernel_reading_committer_axis,
    'This story is one reading of the kernel us_constitution_text: where exactly does the originalist reading diverge structurally from the living-constitutionalist and positivist readings?',
    'Set the three readings side by side on the same provision. The disagreement is located at the meaning-fixing reference point (ratification public understanding versus evolving principle versus formal enactment validity), which determines whose claims are constitutionally cognizable.',
    'Adopting a sibling reading would move the reference point, redistribute the beneficiary/victim structure (under the living reading, unenumerated-rights claimants become beneficiaries and the historical-evidence holders become payers), and change the extraction profile while leaving the kernel text identical.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_committer_axis, conceptual, 'Committer-axis location of this reading within the us_constitution_text kernel.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(us_constitution_text__originalist_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(us_c_tr_t0, us_constitution_text__originalist_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement_basis(us_c_tr_t0, observed).
narrative_ontology:measurement(us_c_tr_t10, us_constitution_text__originalist_reading, theater_ratio, 10, 0.15).
narrative_ontology:measurement_basis(us_c_tr_t10, observed).
narrative_ontology:measurement(us_c_tr_t20, us_constitution_text__originalist_reading, theater_ratio, 20, 0.2).
narrative_ontology:measurement_basis(us_c_tr_t20, observed).
narrative_ontology:measurement(us_c_tr_t30, us_constitution_text__originalist_reading, theater_ratio, 30, 0.25).
narrative_ontology:measurement_basis(us_c_tr_t30, observed).
narrative_ontology:measurement(us_c_tr_t40, us_constitution_text__originalist_reading, theater_ratio, 40, 0.32).
narrative_ontology:measurement_basis(us_c_tr_t40, observed).
narrative_ontology:measurement(us_c_tr_t50, us_constitution_text__originalist_reading, theater_ratio, 50, 0.38).
narrative_ontology:measurement_basis(us_c_tr_t50, observed).

% Extraction over time
narrative_ontology:measurement(us_c_be_t0, us_constitution_text__originalist_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement_basis(us_c_be_t0, observed).
narrative_ontology:measurement(us_c_be_t10, us_constitution_text__originalist_reading, base_extractiveness, 10, 0.36).
narrative_ontology:measurement_basis(us_c_be_t10, observed).
narrative_ontology:measurement(us_c_be_t20, us_constitution_text__originalist_reading, base_extractiveness, 20, 0.42).
narrative_ontology:measurement_basis(us_c_be_t20, observed).
narrative_ontology:measurement(us_c_be_t30, us_constitution_text__originalist_reading, base_extractiveness, 30, 0.48).
narrative_ontology:measurement_basis(us_c_be_t30, observed).
narrative_ontology:measurement(us_c_be_t40, us_constitution_text__originalist_reading, base_extractiveness, 40, 0.55).
narrative_ontology:measurement_basis(us_c_be_t40, observed).
narrative_ontology:measurement(us_c_be_t50, us_constitution_text__originalist_reading, base_extractiveness, 50, 0.62).
narrative_ontology:measurement_basis(us_c_be_t50, observed).

% Suppression requirement over time
narrative_ontology:measurement(us_c_su_t0, us_constitution_text__originalist_reading, suppression_requirement, 0, 0.25).
narrative_ontology:measurement_basis(us_c_su_t0, observed).
narrative_ontology:measurement(us_c_su_t10, us_constitution_text__originalist_reading, suppression_requirement, 10, 0.32).
narrative_ontology:measurement_basis(us_c_su_t10, observed).
narrative_ontology:measurement(us_c_su_t20, us_constitution_text__originalist_reading, suppression_requirement, 20, 0.4).
narrative_ontology:measurement_basis(us_c_su_t20, observed).
narrative_ontology:measurement(us_c_su_t30, us_constitution_text__originalist_reading, suppression_requirement, 30, 0.48).
narrative_ontology:measurement_basis(us_c_su_t30, observed).
narrative_ontology:measurement(us_c_su_t40, us_constitution_text__originalist_reading, suppression_requirement, 40, 0.56).
narrative_ontology:measurement_basis(us_c_su_t40, observed).
narrative_ontology:measurement(us_c_su_t50, us_constitution_text__originalist_reading, suppression_requirement, 50, 0.65).
narrative_ontology:measurement_basis(us_c_su_t50, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(us_constitution_text__originalist_reading, identity_coordination).
narrative_ontology:affects_constraint(us_constitution_text__originalist_reading, us_constitution_text__living_constitutionalist_reading).
narrative_ontology:affects_constraint(us_constitution_text__originalist_reading, us_constitution_text__positivist_reading).

% DUAL FORMULATION NOTE:
% us_constitution_text is a kernel decomposed into three readings. Each reading is a separate constraint with its own epsilon, beneficiary/victim structure, and stakeholder set; they share the kernel text but not the constraint. The originalist reading is linked to its siblings because arguments from one are routinely cited as evidence in the others' disputes, which is the contamination path.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

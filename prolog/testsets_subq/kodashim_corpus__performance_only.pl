% ============================================================================
% CONSTRAINT STORY: kodashim_corpus__performance_only
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-20
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_kodashim_corpus__performance_only, []).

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
 *   constraint_id: kodashim_corpus__performance_only
 *   human_readable: Kodashim Corpus Held as Restorable Blueprint (Performance-Only Reading)
 *   domain: religious/rabbinic/commitment-system
 *
 * SUMMARY:
 *   Seder Kodashim, the order of the Talmud that specifies the sacrificial
 *   service, survives as a complete operational archive: materials,
 *   quantities, disqualifications, allocations, and the statuses that govern
 *   who may perform what. Under this reading the corpus is a husk. The
 *   service cannot be performed without the standing House, a verified
 *   priesthood, and the restored order, so the ongoing study, liturgy, and
 *   institutional custody of the archive do not enact anything; they preserve
 *   a specification. The custodial institutions that hold, teach, and certify
 *   the corpus derive their authority from being the indispensable keepers of
 *   that specification and the interpreters of what readiness would mean.
 *   Devotees pour lifetimes into study and liturgy under the promise that it
 *   keeps the service alive; what they receive is custody, not performance.
 *   The arrangement coordinates real goods (transmission, literacy, communal
 *   continuity, liturgical synchronization) while drawing asymmetric
 *   legitimacy from a future the institutions cannot deliver.
 *
 * KEY AGENTS:
 *   - kodashim_custodial_institutions: agenda setter and primary collector (institutional/constrained) - holds, teaches, and certifies the corpus
 *   - halakhic_authorities: agenda setter (institutional/constrained) - decide how the archive governs present practice
 *   - restoration_advocacy_bodies: beneficiary (organized/constrained) - convert the archive's promise into projects
 *   - archive_as_practice_devotees: primary target (powerless/identity_locked) - bear the devotion and identity cost
 *   - non_orthodox_movements: excluded seat (organized/mobile) - hold the practice superseded or the waiting unnecessary
 *   - academic_rabbinics_scholars: analytical observer (analytical/analytical) - read the corpus as historical document
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(kodashim_corpus__performance_only, 0.66).
domain_priors:suppression_score(kodashim_corpus__performance_only, 0.52).
domain_priors:theater_ratio(kodashim_corpus__performance_only, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(kodashim_corpus__performance_only, extractiveness, 0.66).
narrative_ontology:constraint_metric(kodashim_corpus__performance_only, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(kodashim_corpus__performance_only, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(kodashim_corpus__performance_only, accessibility_collapse, 0.46).
narrative_ontology:constraint_metric(kodashim_corpus__performance_only, resistance, 0.38).

% --- Constraint claim ---
narrative_ontology:constraint_claim(kodashim_corpus__performance_only, tangled_rope).
narrative_ontology:human_readable(kodashim_corpus__performance_only, "Kodashim Corpus Held as Restorable Blueprint (Performance-Only Reading)").
narrative_ontology:topic_domain(kodashim_corpus__performance_only, "religious/rabbinic/commitment-system").

domain_priors:requires_active_enforcement(kodashim_corpus__performance_only).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(kodashim_corpus__performance_only, 'c4434fee-0be4-4d02-a787-de56362cfc35').
narrative_ontology:cs_kernel_codification('c4434fee-0be4-4d02-a787-de56362cfc35', fixed_text).
narrative_ontology:cs_authority_grounding('c4434fee-0be4-4d02-a787-de56362cfc35', lineage).
narrative_ontology:cs_interpretation_layer_present('c4434fee-0be4-4d02-a787-de56362cfc35').
narrative_ontology:cs_reading_relation('c4434fee-0be4-4d02-a787-de56362cfc35', kodashim_corpus__study_as_exercise, forecloses).
narrative_ontology:cs_reading_relation('c4434fee-0be4-4d02-a787-de56362cfc35', kodashim_corpus__substitution_archive, influences).
narrative_ontology:cs_axiom('c4434fee-0be4-4d02-a787-de56362cfc35', foundational, operative_service_requires_standing_house).
narrative_ontology:cs_axiom_status(operative_service_requires_standing_house, holdable).
narrative_ontology:cs_axiom_grounding('c4434fee-0be4-4d02-a787-de56362cfc35', operative_service_requires_standing_house, theological).
narrative_ontology:cs_axiom('c4434fee-0be4-4d02-a787-de56362cfc35', foundational, study_is_custody_not_performance).
narrative_ontology:cs_axiom_status(study_is_custody_not_performance, holdable).
narrative_ontology:cs_axiom_grounding('c4434fee-0be4-4d02-a787-de56362cfc35', study_is_custody_not_performance, deontological).
narrative_ontology:cs_reference_frame('c4434fee-0be4-4d02-a787-de56362cfc35', provisional_custody_pending_restoration).
narrative_ontology:cs_drift_state('c4434fee-0be4-4d02-a787-de56362cfc35', post_emancipation_voluntary_orthodoxy, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('c4434fee-0be4-4d02-a787-de56362cfc35', '').
narrative_ontology:cs_kernel_id(kodashim_corpus__performance_only, kodashim_corpus).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(kodashim_corpus__performance_only, kodashim_custodial_institutions).
narrative_ontology:constraint_beneficiary(kodashim_corpus__performance_only, restoration_advocacy_bodies).
narrative_ontology:constraint_victim(kodashim_corpus__performance_only, archive_as_practice_devotees).
narrative_ontology:constraint_vindicates(kodashim_corpus__performance_only, restoration_of_sacrificial_service).
narrative_ontology:constraint_vindicates(kodashim_corpus__performance_only, rabbinic_chain_of_transmission).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The academies and seminaries that hold, teach, and certify mastery of the sacrificial corpus. They decide what is taught, who may teach it, and how the archive's authority is explained to those who study it. Status, funding, and communal authority flow to them because they are the indispensable interpreters of a specification no one else can read, and they are the ones who would declare what readiness for restoration means.
narrative_ontology:constraint_stakeholder(kodashim_corpus__performance_only, kodashim_custodial_institutions, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(kodashim_corpus__performance_only, kodashim_custodial_institutions, beneficiary).

% The decisors who determine how the corpus governs present practice: which laws remain binding, which are contingent on the House, and how the liturgical memory of the offerings is performed. They sit inside the same custody they adjudicate, and their rulings shape what the archive demands of everyone else.
narrative_ontology:constraint_stakeholder(kodashim_corpus__performance_only, halakhic_authorities, agenda_setter,
    institutional, generational, constrained, global).

% Organizations that prepare for the resumption: reconstructing vessels and vestments, compiling genealogical and purity records, training for the service, and pressing for the political conditions of restoration. They convert the archive's promise into concrete projects and attract donations and recruits on the strength of a coming performance.
narrative_ontology:constraint_stakeholder(kodashim_corpus__performance_only, restoration_advocacy_bodies, beneficiary,
    organized, generational, constrained, national).

% Individuals and households who treat the archive as living practice: studying the order, reciting the liturgical references, and organizing their lives around the service's return. They give time, money, and identity to an arrangement that returns custody rather than performance. Exit is available on paper but runs through family, community, and self-concept, so it is rarely taken.
narrative_ontology:constraint_stakeholder(kodashim_corpus__performance_only, archive_as_practice_devotees, payer,
    powerless, biographical, identity_locked, local).

% Reform, Conservative, Reconstructionist, and secular Jewish positions that hold the sacrificial order superseded, or the waiting unnecessary, or the corpus a documentary inheritance. They would contest the custodians' authority to define Jewish continuity around a restoration they do not expect, but they are outside the institutional conversation in which that authority is exercised.
narrative_ontology:constraint_stakeholder(kodashim_corpus__performance_only, non_orthodox_movements, excluded,
    organized, generational, mobile, global).

% Historians and philologists of rabbinic literature who read Kodashim as a late-antique legal and ritual compilation, reconstruct its sources, and compare it with priestly and Near Eastern materials. They neither perform the service nor submit to the custodians' authority, and their account of the corpus as a historical artifact is available to everyone.
narrative_ontology:constraint_stakeholder(kodashim_corpus__performance_only, academic_rabbinics_scholars, observer,
    analytical, biographical, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(kodashim_corpus__performance_only, kodashim_custodial_institutions).
narrative_ontology:fixing_cost_class(kodashim_corpus__performance_only, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Preserves and transmits an operative specification that could not otherwise survive the absence of the institutions it describes; synchronizes a dispersed community's liturgy, calendar, and legal statuses around one shared text; and maintains the chain of authorized interpretation without which no future resumption could be recognized as valid.
% TRANSFER_FUNCTION: Moves devotion, tuition, donations, deference, and life-choices from devotees and their households to the custodial institutions that hold the corpus and certify its interpreters; what returns is custody of a future the institutions cannot deliver, along with the real goods of literacy, community, and meaning that the same structure provides.
% ABSENT_VOICES: Non-Orthodox and secular Jews who hold the sacrificial order superseded or the waiting unnecessary; women and other classes the blueprint bars from service; academic critics who read the corpus as a historical document; and the non-Jewish parties whose sacred sites and political arrangements would be implicated by restoration. They are outside the room in which the corpus's authority is decided.
% DISAPPEARANCE_RATIONALE: If the corpus's normative authority and the custodial apparatus vanished overnight, Orthodox liturgy (Musaf, the daily references to the offerings), conversion and marriage law, the yeshiva curriculum, the restoration project, and a whole structure of communal identity would have to be re-grounded. The text would survive as literature; the community organized around it would not survive unchanged.
% FOUNDING_PROBLEM: After the destruction, how to keep both the operative details of the service and the hope of its resumption alive across a dispersed community that no longer possessed the House, the verified priesthood, or the sacred space on which the service depended.
% FOUNDING_PROBLEM_CORROBORATION: The custodial institutions attest that the problem is live and the archive is its solution. Academic historians of the period corroborate that the corpus's compilation and the study-instead-of-sacrifice reflex were responses to the destruction. Non-Orthodox movements attest that the problem has been solved by substitution and that the archive now functions as a source of authority rather than a solution. No party outside the benefiting institutions corroborates the stronger claim that the present arrangement delivers performance rather than custody.
narrative_ontology:disappearance_verdict(kodashim_corpus__performance_only, world_rearranges).
narrative_ontology:founding_problem_status(kodashim_corpus__performance_only, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(kodashim_corpus__performance_only, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(kodashim_corpus__performance_only, 'none', 1).
narrative_ontology:epsilon_provenance(kodashim_corpus__performance_only, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(kodashim_corpus__performance_only_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(kodashim_corpus__performance_only, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(kodashim_corpus__performance_only_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.66) because the arrangement's legitimacy is drawn from a future performance it cannot deliver, and the draw is continuous while the delivery is not. Suppression is moderate (0.52) because the costs are borne through identity-lock and communal boundary maintenance rather than physical coercion; the temporal series tracks the enforcement arc on one shared grid (0 = the Talmudic horizon, 1800 = the present): communal jurisdiction in the pre-modern period, the emancipation opening of exits around time point 1600 (the suppression dip to 0.40), and the reconstruction of voluntary Orthodox boundaries after it. Theater is substantial (0.48) because study is real work presented as something it is not: under this reading it is custody, not service. Accessibility collapse (0.46) is middling: alternatives exist and are widely available (secular, non-Orthodox, academic) but are costly to take up. Resistance (0.38) is real but dispersed. The claimed type is tangled_rope rather than snare because the coordination is genuine: the corpus is transmitted with extraordinary fidelity, communities are actually synchronized, and literacy and welfare flow through the same institutions that collect the legitimacy. The decomposition's seed hypothesis was snare; the refinement is recorded here, not in the metrics, which were authored independently of it.
 *
 * PERSPECTIVAL GAP:
 *   From the custodians' seat the arrangement is stewardship under impossible conditions: someone must keep the specification intact, and communal continuity depends on it. From the devotees' seat the same arrangement is a demand whose payoff is indefinitely deferred: the study is real, the service is not, and the institution cannot say when it will be. From the excluded seat it is an authority structure that has outlived its object and now maintains itself. From the scholars' seat it is a documentary tradition with a self-reproducing institution attached. The engine computes these differences from power, exit, and role; the story does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The custodial institutions and the restoration bodies are declared beneficiaries: the arrangement delivers legitimacy, funding, and authority to them, which places them toward the beneficiary end of the scale (low d). The devotees are declared victims: they bear the devotion and the identity cost while receiving custody rather than the claimed performance, and because their exit is identity-locked rather than mobile, the derivation places them near the full-target end (high d). The excluded movements sit outside the transfer rather than at its symmetric middle: they neither collect from the arrangement nor are compelled by it, but they are barred from the conversation that defines it. The scholars are analytical: they observe without collecting or paying. No overrides are needed, because the declared beneficiary/victim structure and the exit options already distinguish the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate has not clearly died, and that is the point. The founding problem (keeping the service available) remains formally unresolved, so the arrangement cannot be declared obsolete; but the function actually served has drifted from preserving a blueprint to preserving the institutions of preservation. Classifying it as tangled_rope keeps both facts visible: the coordination is real, so the institution is not pure extraction, and the extraction is real, so it is not pure coordination. The R5 status is contested rather than dead because the parties disagree about whether the problem is gone, and the disappearance verdict is world_rearranges because so much is organized around it either way.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_location_in_kodashim_kernel,
    'Where does the disagreement between the readings of the kodashim_corpus kernel actually sit: in whether present study occupies the kernel, or in whether the kernel is still live at all?',
    'Comparison across the kernel family: each reading authors its own extractiveness over the same standing arrangement (the corpus held in custody and studied). The family resolves only when the readings'' structural differences are laid side by side: performance_only denies present occupancy, study_as_exercise affirms it, and substitution_archive denies that the kernel is still operative.',
    'Adopting study_as_exercise shifts occupancy to the present and lowers extractiveness, since study then delivers the good it claims. Adopting substitution_archive removes the forward-looking authority claim entirely and recasts the corpus as documentary. Under performance_only the extraction is maximal because the good is deferred past any deliverable horizon.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_location_in_kodashim_kernel, conceptual, 'One reading of the kodashim_corpus kernel; the kernel contest located at present occupancy.').

omega_variable(
    custody_or_capture,
    'Is the custodial institutions'' extraction parasitic on a genuine coordination service (preservation, transmission, communal continuity), or is the coordination story cover for institutional maintenance?',
    'Counterfactual test: would the corpus and community persist under an institutional structure that made no forward-looking authority claim (for example an academic or non-rabbinic transmission)? If the goods survive, the extraction is separable and the arrangement is a hybrid; if they do not, the extraction is constitutive of the coordination.',
    'If separable, the constraint is a hybrid whose extraction can be reduced without losing coordination. If not separable, it is closer to a pure extraction in which the coordination story is the extraction mechanism itself.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(custody_or_capture, conceptual, 'Whether the custodial extraction is separable from the coordination it rides on.').

omega_variable(
    sunset_deliverability,
    'The arrangement presents itself as transitional custody, but its termination condition is an event no party controls. Is there any mechanism by which the transition could be certified complete?',
    'Specification of a recognition procedure: who would certify that the restoration had occurred, and by what evidence? Absent such a procedure, the arrangement has no operative sunset clause.',
    'If no certification mechanism exists, the arrangement is transitional in name only: the transitional justification is unfalsifiable and cannot discipline the institution, which shifts the structural weight toward permanent custody.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sunset_deliverability, conceptual, 'Whether the claimed transition has any certifiable completion.').

omega_variable(
    suppression_mechanism,
    'Is the suppression this constraint exerts structural (communal sanctions, licensing, marriage and burial authority) or internalized (identity fused with the corpus, so that exit is experienced as self-abandonment)?',
    'Post-exit suppression trajectory: individuals and communities who leave the custodial framework - some continuing to study Kodashim, some leaving entirely - observed for whether the corpus''s authority persists after the sanctions are removed.',
    'If internalized, effective suppression is higher than the structural measure suggests: the devotee carries the institution''s authority after exit, and the identity_locked classification is dominant. If structural, suppression falls with communal jurisdiction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, empirical, 'Structural versus internalized suppression in the custodial arrangement.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(kodashim_corpus__performance_only, 0, 1800).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(koda_tr_t0, kodashim_corpus__performance_only, theater_ratio, 0, 0.1).
narrative_ontology:measurement(koda_tr_t300, kodashim_corpus__performance_only, theater_ratio, 300, 0.14).
narrative_ontology:measurement(koda_tr_t600, kodashim_corpus__performance_only, theater_ratio, 600, 0.19).
narrative_ontology:measurement(koda_tr_t900, kodashim_corpus__performance_only, theater_ratio, 900, 0.25).
narrative_ontology:measurement(koda_tr_t1200, kodashim_corpus__performance_only, theater_ratio, 1200, 0.31).
narrative_ontology:measurement(koda_tr_t1500, kodashim_corpus__performance_only, theater_ratio, 1500, 0.38).
narrative_ontology:measurement(koda_tr_t1600, kodashim_corpus__performance_only, theater_ratio, 1600, 0.43).
narrative_ontology:measurement(koda_tr_t1800, kodashim_corpus__performance_only, theater_ratio, 1800, 0.48).

% Extraction over time
narrative_ontology:measurement(koda_be_t0, kodashim_corpus__performance_only, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(koda_be_t300, kodashim_corpus__performance_only, base_extractiveness, 300, 0.38).
narrative_ontology:measurement(koda_be_t600, kodashim_corpus__performance_only, base_extractiveness, 600, 0.45).
narrative_ontology:measurement(koda_be_t900, kodashim_corpus__performance_only, base_extractiveness, 900, 0.5).
narrative_ontology:measurement(koda_be_t1200, kodashim_corpus__performance_only, base_extractiveness, 1200, 0.55).
narrative_ontology:measurement(koda_be_t1500, kodashim_corpus__performance_only, base_extractiveness, 1500, 0.58).
narrative_ontology:measurement(koda_be_t1600, kodashim_corpus__performance_only, base_extractiveness, 1600, 0.61).
narrative_ontology:measurement(koda_be_t1800, kodashim_corpus__performance_only, base_extractiveness, 1800, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(koda_su_t0, kodashim_corpus__performance_only, suppression_requirement, 0, 0.45).
narrative_ontology:measurement(koda_su_t300, kodashim_corpus__performance_only, suppression_requirement, 300, 0.55).
narrative_ontology:measurement(koda_su_t600, kodashim_corpus__performance_only, suppression_requirement, 600, 0.6).
narrative_ontology:measurement(koda_su_t900, kodashim_corpus__performance_only, suppression_requirement, 900, 0.58).
narrative_ontology:measurement(koda_su_t1200, kodashim_corpus__performance_only, suppression_requirement, 1200, 0.56).
narrative_ontology:measurement(koda_su_t1500, kodashim_corpus__performance_only, suppression_requirement, 1500, 0.52).
narrative_ontology:measurement(koda_su_t1600, kodashim_corpus__performance_only, suppression_requirement, 1600, 0.4).
narrative_ontology:measurement(koda_su_t1800, kodashim_corpus__performance_only, suppression_requirement, 1800, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(kodashim_corpus__performance_only, identity_coordination).
narrative_ontology:affects_constraint(kodashim_corpus__performance_only, kodashim_corpus__study_as_exercise).
narrative_ontology:affects_constraint(kodashim_corpus__performance_only, kodashim_corpus__substitution_archive).

% DUAL FORMULATION NOTE:
% The kodashim_corpus family decomposes into three readings of one persisting commitment: whether present study occupies the sacrificial kernel (study_as_exercise), documents a superseded practice (substitution_archive), or preserves a husk awaiting restoration (performance_only). The readings share a referent but differ in extractiveness because they locate the good differently - present, past, or future. This reading is the most forward-looking of the three, and the one under which current devotion is least recompensed.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

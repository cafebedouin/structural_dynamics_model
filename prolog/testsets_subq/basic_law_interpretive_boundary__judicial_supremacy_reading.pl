% ============================================================================
% CONSTRAINT STORY: basic_law_interpretive_boundary__judicial_supremacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_basic_law_interpretive_boundary__judicial_supremacy_reading, []).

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
 *   constraint_id: basic_law_interpretive_boundary__judicial_supremacy_reading
 *   human_readable: Basic Laws as Higher-Order Framework Enforced by the Supreme Court
 *   domain: constitutional_law/judicial_review
 *
 * SUMMARY:
 *   Israel has no codified constitution. The Basic Laws, especially the 1992
 *   Basic Laws on Human Dignity and Liberty and on Freedom of Occupation,
 *   were read by the Supreme Court in the 1995 Mizrahi Bank ruling as
 *   constitutional law of higher rank, giving the Court authority to
 *   invalidate Knesset legislation inconsistent with them, with that
 *   invalidation binding on the legislature. This story generates ONE reading
 *   of the basic_law_interpretive_boundary kernel: the
 *   judicial_supremacy_reading, on which the Court is the authoritative
 *   interpreter and the Basic Laws are a higher-order framework the Knesset
 *   cannot outrank by ordinary legislation. The sibling readings
 *   (parliamentary_sovereignty_reading and balanced_contestation_reading) are
 *   separate constraints and are not folded into this one. The claimed type
 *   and the metrics are authored independently: the claim is what I believe
 *   structurally true, the metrics describe substantially extractive,
 *   actively enforced operation, and the engine computes per-seat types from
 *   the structural data rather than from the claim.
 *
 * KEY AGENTS:
 *   - supreme_court: agenda setter and institutional beneficiary (institutional/constrained) â interprets the Basic Laws and invalidates legislation
 *   - knesset_legislative_majority: primary payer (institutional/constrained) â its legislation is subject to nullification
 *   - rights_claimants: beneficiary (moderate/constrained) â invoke the entrenched rights in litigation
 *   - human_rights_ngos: beneficiary and docket setter (organized/constrained) â supply the legal capacity for petitions
 *   - under_resourced_litigants: payer (powerless/trapped) â formally protected, practically excluded from the forum
 *   - attorney_general: institutional gatekeeper (institutional/constrained) â decides whether contested laws are defended
 *   - palestinians_under_military_administration: excluded (powerless/trapped) â outside the protective scope the Court claims over the Knesset
 *   - constitutional_law_scholars: analytical observer (analytical/analytical) â supply the comparative vocabulary
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(basic_law_interpretive_boundary__judicial_supremacy_reading, 0.66).
domain_priors:suppression_score(basic_law_interpretive_boundary__judicial_supremacy_reading, 0.68).
domain_priors:theater_ratio(basic_law_interpretive_boundary__judicial_supremacy_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(basic_law_interpretive_boundary__judicial_supremacy_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(basic_law_interpretive_boundary__judicial_supremacy_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(basic_law_interpretive_boundary__judicial_supremacy_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(basic_law_interpretive_boundary__judicial_supremacy_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(basic_law_interpretive_boundary__judicial_supremacy_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(basic_law_interpretive_boundary__judicial_supremacy_reading, tangled_rope).
narrative_ontology:human_readable(basic_law_interpretive_boundary__judicial_supremacy_reading, "Basic Laws as Higher-Order Framework Enforced by the Supreme Court").
narrative_ontology:topic_domain(basic_law_interpretive_boundary__judicial_supremacy_reading, "constitutional_law/judicial_review").

domain_priors:requires_active_enforcement(basic_law_interpretive_boundary__judicial_supremacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(basic_law_interpretive_boundary__judicial_supremacy_reading, '9d2d100f-46c4-4bbb-a7b6-62a92e29fe1c').
narrative_ontology:cs_kernel_codification('9d2d100f-46c4-4bbb-a7b6-62a92e29fe1c', formalized).
narrative_ontology:cs_authority_grounding('9d2d100f-46c4-4bbb-a7b6-62a92e29fe1c', lineage).
narrative_ontology:cs_interpretation_layer_present('9d2d100f-46c4-4bbb-a7b6-62a92e29fe1c').
narrative_ontology:cs_reading_relation('9d2d100f-46c4-4bbb-a7b6-62a92e29fe1c', basic_law_interpretive_boundary__parliamentary_sovereignty_reading, forecloses).
narrative_ontology:cs_reading_relation('9d2d100f-46c4-4bbb-a7b6-62a92e29fe1c', basic_law_interpretive_boundary__balanced_contestation_reading, influences).
narrative_ontology:cs_axiom('9d2d100f-46c4-4bbb-a7b6-62a92e29fe1c', foundational, basic_laws_bind_knesset_as_higher_order_law).
narrative_ontology:cs_axiom_status(basic_laws_bind_knesset_as_higher_order_law, holdable).
narrative_ontology:cs_axiom_grounding('9d2d100f-46c4-4bbb-a7b6-62a92e29fe1c', basic_laws_bind_knesset_as_higher_order_law, conventional).
narrative_ontology:cs_axiom('9d2d100f-46c4-4bbb-a7b6-62a92e29fe1c', foundational, judicial_finality_over_legislative_interpretation).
narrative_ontology:cs_axiom_status(judicial_finality_over_legislative_interpretation, holdable).
narrative_ontology:cs_axiom_grounding('9d2d100f-46c4-4bbb-a7b6-62a92e29fe1c', judicial_finality_over_legislative_interpretation, instrumental).
narrative_ontology:cs_reference_frame('9d2d100f-46c4-4bbb-a7b6-62a92e29fe1c', basic_laws_constitutional_supremacy).
narrative_ontology:cs_drift_state('9d2d100f-46c4-4bbb-a7b6-62a92e29fe1c', post_judicial_overhaul_confrontation, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('9d2d100f-46c4-4bbb-a7b6-62a92e29fe1c', '').
narrative_ontology:cs_kernel_id(basic_law_interpretive_boundary__judicial_supremacy_reading, basic_law_interpretive_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(basic_law_interpretive_boundary__judicial_supremacy_reading, supreme_court).
narrative_ontology:constraint_beneficiary(basic_law_interpretive_boundary__judicial_supremacy_reading, rights_claimants).
narrative_ontology:constraint_beneficiary(basic_law_interpretive_boundary__judicial_supremacy_reading, human_rights_ngos).
narrative_ontology:constraint_victim(basic_law_interpretive_boundary__judicial_supremacy_reading, knesset_legislative_majority).
narrative_ontology:constraint_victim(basic_law_interpretive_boundary__judicial_supremacy_reading, under_resourced_litigants).
narrative_ontology:constraint_vindicates(basic_law_interpretive_boundary__judicial_supremacy_reading, constitutional_supremacy_of_basic_laws).
narrative_ontology:constraint_vindicates(basic_law_interpretive_boundary__judicial_supremacy_reading, judicial_review_of_knesset_legislation).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sits as the final interpreter of the Basic Laws and decides whether Knesset legislation is consistent with them. It sets the doctrinal boundaries of its own authority (justiciability, standing, reasonableness) and its rulings bind the legislature. It controls no coercive apparatus: its judgments are carried out by the executive and accepted by the legislature, so its authority rests on continued political compliance. Its institutional interest is in maintaining the interpretive boundary it administers.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__judicial_supremacy_reading, supreme_court, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(basic_law_interpretive_boundary__judicial_supremacy_reading, supreme_court, beneficiary).

% Enacts legislation that the Court may invalidate. It can respond by amending Basic Laws, attempting override legislation, or curtailing the Court's jurisdiction, but each route is itself legally contestable and politically costly. It bears the policy loss when its statutes are struck, and its members bear the electoral cost of appearing either to accept or to resist judicial authority.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__judicial_supremacy_reading, knesset_legislative_majority, payer,
    institutional, biographical, constrained, national).

% Individuals and groups whose liberties are entrenched by the Basic Laws and who can invoke the Court against legislation. Access requires standing, counsel, and years of litigation; success is rare but consequential. Their benefit is real and their exit is constrained: the alternative forum is the legislature they are litigating against.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__judicial_supremacy_reading, rights_claimants, beneficiary,
    moderate, biographical, constrained, national).

% Bring and support the petitions that set the Court's rights docket, and supply the legal expertise that makes the litigation path usable for claimants who lack it. Their organizational standing depends on the salience of that docket, and they bear the reputational cost of being identified with the Court's jurisprudence.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__judicial_supremacy_reading, human_rights_ngos, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(basic_law_interpretive_boundary__judicial_supremacy_reading, human_rights_ngos, agenda_setter).

% Governed by the same framework but cannot practically use it: without counsel, standing, or the time to litigate through multiple instances, their claims rarely reach the Court, while the Court's authority legitimates the legal order that governs them. The protection is formally universal and practically selective, and they carry that gap.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__judicial_supremacy_reading, under_resourced_litigants, payer,
    powerless, biographical, trapped, national).

% As the state's chief legal officer, advises the government on the legality of legislation and represents it before the Court; the office can decline to defend a law it considers unconstitutional, which shapes whether a contested issue reaches the Court at all. It is institutionally part of the executive it sometimes must argue against.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__judicial_supremacy_reading, attorney_general, agenda_setter,
    institutional, biographical, constrained, national).

% Live under a military administration to which the Court applies a different doctrinal framework: the Basic Laws' protections have historically been held not to apply extraterritorially and some questions declared non-justiciable, even as the Court hears petitions about the administration's conduct. They have no vote in the Knesset and no access to the constitutional supremacy the Court exercises over it. Their objection would be that a court claiming supremacy over the Knesset's rights violations does not extend that supremacy to the legal order governing them.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__judicial_supremacy_reading, palestinians_under_military_administration, excluded,
    powerless, biographical, trapped, regional).

% Analyze the Court's interpretive authority comparatively; their models (judicial supremacy, parliamentary sovereignty, weak-form review) supply the vocabulary the other seats use. They neither collect the arrangement's benefits nor bear its costs directly, and their exit is the detachment of comparison.
narrative_ontology:constraint_stakeholder(basic_law_interpretive_boundary__judicial_supremacy_reading, constitutional_law_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(basic_law_interpretive_boundary__judicial_supremacy_reading, supreme_court).
narrative_ontology:fixing_cost_class(basic_law_interpretive_boundary__judicial_supremacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: A constitutional order without a codified founding document still must answer what counts as valid law when an ordinary statute conflicts with a Basic Law. The arrangement supplies one authoritative answer, resolves branch disputes without political escalation, and lets rights-holders, legislators, and administrators plan against a single interpretation.
% TRANSFER_FUNCTION: Moves final interpretive authority over legislation from the Knesset majority to the Supreme Court and the litigant class able to invoke it; also transfers the legitimacy cost of contested decisions from the legislature to the judiciary.
% ABSENT_VOICES: Residents under military administration, outside the Court's protective scope by standing and doctrinal exclusion; unrepresented litigants without counsel, who cannot reach the courtroom; and Knesset members who reject the Basic Laws' higher-order status, who are present as payers but never occupy the interpretive seat.
% DISAPPEARANCE_RATIONALE: If judicial invalidation vanished overnight, statutes struck or chilled by the Court would immediately operate differently, the Knesset would amend or repeal Basic Laws without review, rights groups would lose their central forum, and the Court would become an advisory interpreter. The legal order would reorganize around legislative supremacy, which is precisely why both coalitions fight over the boundary.
% FOUNDING_PROBLEM: Israel reached statehood without a codified constitution because the constituent assembly could not agree on its content in 1950; the Basic Laws were the incremental substitute. As rights-sensitive legislation accumulated, the problem became how a legislature of unlimited competence could be bound by anything it had itself enacted, sharpened by the 1992 Basic Laws on Human Dignity and Freedom of Occupation, which the Court read as constitutional in the 1995 Mizrahi Bank ruling.
% FOUNDING_PROBLEM_CORROBORATION: Legal historians and comparative constitutional scholars outside the Court's beneficiary set attest that the problem of binding a legislature without a written constitution is live; international human-rights bodies attest the need for entrenched rights protection; the Knesset majority and its legal advisers attest that the problem is resolved by electoral accountability and that the Court's answer has outlived its mandate. No consensus exists among the parties.
narrative_ontology:disappearance_verdict(basic_law_interpretive_boundary__judicial_supremacy_reading, world_rearranges).
narrative_ontology:founding_problem_status(basic_law_interpretive_boundary__judicial_supremacy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(basic_law_interpretive_boundary__judicial_supremacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(basic_law_interpretive_boundary__judicial_supremacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(basic_law_interpretive_boundary__judicial_supremacy_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(basic_law_interpretive_boundary__judicial_supremacy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(basic_law_interpretive_boundary__judicial_supremacy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(basic_law_interpretive_boundary__judicial_supremacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.66 at the final point) is high because the arrangement transfers final authority over legislation from an elected majority to an unelected court and the litigant class that can reach it. Suppression (0.68) is high because the arrangement depends on the Knesset's compliance and on the legal unavailability of rival interpreters, not on any coercive apparatus the Court controls. Theater (0.42) is moderate and peaks before the 2023-24 confrontation (0.44 at t=24): the rights-protective discourse long outran the small annual number of invalidations, and the confrontation forced more functional choices. All three metrics are authored on ONE shared grid (t = 0, 6, 12, 18, 24, 30, with t=0 the mid-1990s constitutional revolution and t=30 the 2024 confrontation) so no metric is sampled on a different grid and no end-state value is backfilled into earlier points. The receipt surface records gain_flow = supreme_court (the seat to which final authority accrues; rights claimants benefit without receiving the authority) and fixing_cost = prohibitive (the formal route is a simple-majority Basic Law amendment, but within this reading any such fix is itself reviewable by the authority it must overcome, and the political cost has exceeded what a majority could bear).
 *
 * PERSPECTIVAL GAP:
 *   From the Court's seat the arrangement is coordination: it settles what counts as valid law, resolves branch conflict without political escalation, and protects rights no majority would entrench voluntarily. From the Knesset majority's seat the same structure is extraction: electoral decisions are nullified by an institution the voters do not select, justified by a document the Knesset itself enacted. From under-resourced litigants' seat the structure is formal inclusion with practical exclusion: protection is universal in principle and reachable mainly through counsel. The engine computes each seat from power, exit, and beneficiary/victim status; the divergence among seats is the measurement the corpus exists to take.
 *
 * DIRECTIONALITY LOGIC:
 *   The Supreme Court, rights claimants, and human rights NGOs are declared beneficiaries: the arrangement subsidizes them (authority, protection, docket access), so their derived d sits low, raised modestly for the constrained-exit claimants and NGOs. The Knesset legislative majority and under-resourced litigants are declared victims: the first loses policy directly, the second bears the cost of protection it cannot practically use, so their derived d sits high and highest for the trapped litigants. Palestinians under military administration are structurally excluded from the protective scope and sit near the target end. The Attorney General sits near the middle: the office both serves and polices the executive, and neither beneficiary nor victim status plus constrained exit places it there. No directionality override is authored: the override surface is keyed by power atom, and an institutional-atom override would incorrectly move the Court and the Knesset together although their structural positions are opposite.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's mandate is the 1950s problem of binding a legislature that could not agree on a written constitution. If that problem is now served by ordinary rights jurisprudence and electoral accountability, the arrangement survives on theatrical maintenance of a rights discourse while its real function is the authority of the legal profession. The classification question is whether this is an atrophied arrangement with no concentrated beneficiary, or a hybrid of live coordination and asymmetric cost-bearing. It is not the former: a concentrated beneficiary exists in the Court and the organized bar, and they have both the incentive and the capacity to maintain the arrangement, so the cost-asymmetry test fails. The founding-problem status is authored as contested because the Court and rights groups attest it is live while the Knesset majority and its advisers attest it is dead; the R5 mismatch consumer reads status against disappearance_verdict, and contested plus world_rearranges does not trigger the capture flag.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement located between the judicial supremacy reading and its sibling readings of the basic_law_interpretive_boundary kernel?',
    'Compare the three readings'' structural outputs on two axes: the locus of final interpretive authority (Court, Knesset, or shared) and whether Basic Law amendments are themselves reviewable.',
    'If the disagreement is at the locus of final authority, the parliamentary sovereignty reading flips the beneficiary set (the Knesset becomes beneficiary and the Court payer); if it is at amendment review, the balanced contestation reading becomes the stable compromise. This constraint is the judicial_supremacy_reading; the sibling readings are parliamentary_sovereignty_reading and balanced_contestation_reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-frame omega: this is one reading of kernel basic_law_interpretive_boundary; the location of the disagreement determines how sibling readings restructure the seat set.').

omega_variable(
    constituent_power_provenance,
    'Did the Knesset enact the Basic Laws as constituent power, making them higher-order law that binds the legislature, or as ordinary legislation of the same rank as any other statute?',
    'Historical and doctrinal analysis of the 1950 constituent-assembly declaration, the Harari proposal, and the enactment record of the 1992 Basic Laws; comparison with states that legislated their way into a constitution.',
    'If ordinary legislation, the Court''s higher-order framework claim is asserted rather than derived, the conventional grounding of the axiom basic_laws_bind_knesset_as_higher_order_law weakens, and the parliamentary sovereignty reading gains structural support.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(constituent_power_provenance, empirical, 'Whether the Basic Laws'' higher-order status derives from the Knesset''s own constituent authority.').

omega_variable(
    litigation_access_capture,
    'Does the litigation path distribute the arrangement''s protection according to rights need, or according to representation, resources, and organizational capacity?',
    'Empirical study of petition outcomes by petitioner representation and resource level; comparison of represented and unrepresented constitutional petitions.',
    'If captured, under_resourced_litigants move from nominal beneficiaries to actual payers, the beneficiary set narrows to the Court, the bar, and organized NGOs, and the seat''s computed type shifts toward the extraction pole.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(litigation_access_capture, empirical, 'Whether the litigation pathway distributes the arrangement''s benefits evenly.').

omega_variable(
    enforcement_dependence_on_legislative_compliance,
    'How much does the constraint rest on voluntary Knesset compliance rather than on coercive enforcement the Court actually controls?',
    'Observe whether the Knesset and executive comply with rulings they oppose, including the 2024 reasonableness-amendment ruling; compare court-defiance and compliance episodes.',
    'If compliance is voluntary, the authored suppression (0.68) overstates the Court''s coercive capacity and the constraint is closer to a coordination arrangement sustained by legitimacy; if the Court has real enforcement leverage, suppression is correctly high.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_dependence_on_legislative_compliance, empirical, 'Whether the Court''s authority is enforced or merely complied with.').

omega_variable(
    authority_grounding_framing,
    'Is the Court''s authority best framed as lineage (heir to the constitutional project) or as extraction (benefiting from preventing Basic Law revision)?',
    'Examine whether the Court''s interpretive doctrine has systematically expanded its own jurisdiction against legislative attempts to contract it.',
    'Under the extraction framing, cs_structure.authority_grounding becomes extraction, the Court''s directionality rises toward the target pole, and the seat''s computed type shifts from coordination toward extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authority_grounding_framing, conceptual, 'CS-framing under-determination between lineage and extraction as the grounding of the Court''s authority.').

omega_variable(
    professional_class_interest,
    'Is strong judicial supremacy a structural requirement of rights protection, or the institutional interest of a legal-professional class expressed as constitutional theory?',
    'Comparative analysis of rights outcomes in systems with weak-form review and legislative override versus systems with strong judicial supremacy.',
    'If rights outcomes are comparable under weak-form review, the coordination function is separable from the asymmetric structure, and the claimed tangled_rope resolves toward the extraction pole for the Knesset seat.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(professional_class_interest, conceptual, 'Whether strong judicial supremacy is functionally necessary or professionally self-serving.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(basic_law_interpretive_boundary__judicial_supremacy_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(basi_tr_t0, basic_law_interpretive_boundary__judicial_supremacy_reading, theater_ratio, 0, 0.26).
narrative_ontology:measurement(basi_tr_t6, basic_law_interpretive_boundary__judicial_supremacy_reading, theater_ratio, 6, 0.3).
narrative_ontology:measurement(basi_tr_t12, basic_law_interpretive_boundary__judicial_supremacy_reading, theater_ratio, 12, 0.34).
narrative_ontology:measurement(basi_tr_t18, basic_law_interpretive_boundary__judicial_supremacy_reading, theater_ratio, 18, 0.4).
narrative_ontology:measurement(basi_tr_t24, basic_law_interpretive_boundary__judicial_supremacy_reading, theater_ratio, 24, 0.44).
narrative_ontology:measurement(basi_tr_t30, basic_law_interpretive_boundary__judicial_supremacy_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(basi_be_t0, basic_law_interpretive_boundary__judicial_supremacy_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(basi_be_t6, basic_law_interpretive_boundary__judicial_supremacy_reading, base_extractiveness, 6, 0.47).
narrative_ontology:measurement(basi_be_t12, basic_law_interpretive_boundary__judicial_supremacy_reading, base_extractiveness, 12, 0.51).
narrative_ontology:measurement(basi_be_t18, basic_law_interpretive_boundary__judicial_supremacy_reading, base_extractiveness, 18, 0.55).
narrative_ontology:measurement(basi_be_t24, basic_law_interpretive_boundary__judicial_supremacy_reading, base_extractiveness, 24, 0.6).
narrative_ontology:measurement(basi_be_t30, basic_law_interpretive_boundary__judicial_supremacy_reading, base_extractiveness, 30, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(basi_su_t0, basic_law_interpretive_boundary__judicial_supremacy_reading, suppression_requirement, 0, 0.48).
narrative_ontology:measurement(basi_su_t6, basic_law_interpretive_boundary__judicial_supremacy_reading, suppression_requirement, 6, 0.51).
narrative_ontology:measurement(basi_su_t12, basic_law_interpretive_boundary__judicial_supremacy_reading, suppression_requirement, 12, 0.54).
narrative_ontology:measurement(basi_su_t18, basic_law_interpretive_boundary__judicial_supremacy_reading, suppression_requirement, 18, 0.58).
narrative_ontology:measurement(basi_su_t24, basic_law_interpretive_boundary__judicial_supremacy_reading, suppression_requirement, 24, 0.62).
narrative_ontology:measurement(basi_su_t30, basic_law_interpretive_boundary__judicial_supremacy_reading, suppression_requirement, 30, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(basic_law_interpretive_boundary__judicial_supremacy_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(basic_law_interpretive_boundary__judicial_supremacy_reading, basic_law_interpretive_boundary__parliamentary_sovereignty_reading).
narrative_ontology:affects_constraint(basic_law_interpretive_boundary__judicial_supremacy_reading, basic_law_interpretive_boundary__balanced_contestation_reading).

% DUAL FORMULATION NOTE:
% Constraint family from the basic_law_interpretive_boundary kernel: the judicial supremacy reading (this story), the parliamentary sovereignty reading, and the balanced contestation reading are three structurally distinct claims about who holds final interpretive authority over Knesset legislation. Their extractiveness profiles differ under their own readings: judicial supremacy concentrates the cost on the Knesset seat; parliamentary sovereignty would reverse the beneficiary set; balanced contestation would split it. They are linked rather than merged because each has a stable value under its own reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: us_constitution_meaning__positivist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_us_constitution_meaning__positivist_reading, []).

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
 *   constraint_id: us_constitution_meaning__positivist_reading
 *   human_readable: Constitutional Validity as Formal Enactment (Positivist Reading of US Constitutional Meaning)
 *   domain: legal/constitutional/political
 *
 * SUMMARY:
 *   This constraint is the positivist reading of United States constitutional
 *   meaning: the claim that what makes a constitutional norm valid is its
 *   enactment through the prescribed formal procedure and its administration
 *   by authorized institutions, not its conformity to any external moral
 *   principle. On this reading the Constitution's authority is procedural all
 *   the way down: Article V supplies the revision channel, courts apply
 *   enacted text, and a judge who prefers a moral outcome but cannot locate
 *   it in enacted law has no constitutional warrant to impose it. The
 *   reading's promise is settlement, one authoritative answer about what
 *   counts as supreme law, and its price is that substantive claims lacking a
 *   textual hook wait on a supermajoritarian amendment process. The story
 *   models the standing arrangement this reading describes rather than an
 *   ideal version of it: the coordination function is real, and so is the
 *   asymmetric entrenchment that appears when the revision channel is
 *   practically closed.
 *
 * KEY AGENTS:
 *   - constitutional_court_judiciary: agenda setter (institutional/constrained) â administers the enacted-text validity criterion and is itself bound by it; gains practical authority as the amendment channel closes
 *   - entrenched_status_quo_coalitions: beneficiary (powerful/arbitrage) â protected by the supermajoritarian revision barrier without administering it
 *   - small_state_bloc: beneficiary (organized/arbitrage) â holds a structural veto in the ratification arithmetic
 *   - justice_claimants_without_textual_hook: payer (powerless/constrained) â bear the cost of the textual-hook requirement
 *   - amendment_reform_coalitions: payer (moderate/trapped) â attempt the formal channel and are blocked by its arithmetic
 *   - moral_principle_advocates: excluded (moderate/constrained) â would contest the exclusion of moral reasoning from validity but are not seated in the validity determination
 *   - comparative_constitutional_scholars: observer (analytical/analytical) â study the arrangement from outside
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(us_constitution_meaning__positivist_reading, 0.5).
domain_priors:suppression_score(us_constitution_meaning__positivist_reading, 0.55).
domain_priors:theater_ratio(us_constitution_meaning__positivist_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(us_constitution_meaning__positivist_reading, extractiveness, 0.5).
narrative_ontology:constraint_metric(us_constitution_meaning__positivist_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(us_constitution_meaning__positivist_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(us_constitution_meaning__positivist_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(us_constitution_meaning__positivist_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(us_constitution_meaning__positivist_reading, tangled_rope).
narrative_ontology:human_readable(us_constitution_meaning__positivist_reading, "Constitutional Validity as Formal Enactment (Positivist Reading of US Constitutional Meaning)").
narrative_ontology:topic_domain(us_constitution_meaning__positivist_reading, "legal/constitutional/political").

domain_priors:requires_active_enforcement(us_constitution_meaning__positivist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(us_constitution_meaning__positivist_reading, '57a4b4e9-5f4c-4535-98a6-e3aa8b5ed0c1').
narrative_ontology:cs_kernel_codification('57a4b4e9-5f4c-4535-98a6-e3aa8b5ed0c1', formalized).
narrative_ontology:cs_authority_grounding('57a4b4e9-5f4c-4535-98a6-e3aa8b5ed0c1', practice).
narrative_ontology:cs_interpretation_layer_present('57a4b4e9-5f4c-4535-98a6-e3aa8b5ed0c1').
narrative_ontology:cs_reading_relation('57a4b4e9-5f4c-4535-98a6-e3aa8b5ed0c1', us_constitution_meaning__originalist_reading, influences).
narrative_ontology:cs_reading_relation('57a4b4e9-5f4c-4535-98a6-e3aa8b5ed0c1', us_constitution_meaning__living_constitutionalist_reading, coexists_with).
narrative_ontology:cs_axiom('57a4b4e9-5f4c-4535-98a6-e3aa8b5ed0c1', foundational, validity_from_enacted_procedure_not_moral_truth).
narrative_ontology:cs_axiom_status(validity_from_enacted_procedure_not_moral_truth, holdable).
narrative_ontology:cs_axiom_grounding('57a4b4e9-5f4c-4535-98a6-e3aa8b5ed0c1', validity_from_enacted_procedure_not_moral_truth, conventional).
narrative_ontology:cs_axiom('57a4b4e9-5f4c-4535-98a6-e3aa8b5ed0c1', secondary, amendment_process_as_exclusive_revision_channel).
narrative_ontology:cs_axiom_status(amendment_process_as_exclusive_revision_channel, holdable).
narrative_ontology:cs_axiom_grounding('57a4b4e9-5f4c-4535-98a6-e3aa8b5ed0c1', amendment_process_as_exclusive_revision_channel, conventional).
narrative_ontology:cs_reference_frame('57a4b4e9-5f4c-4535-98a6-e3aa8b5ed0c1', formal_enactment_authority).
narrative_ontology:cs_drift_state('57a4b4e9-5f4c-4535-98a6-e3aa8b5ed0c1', contemporary_amendment_gridlock, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('57a4b4e9-5f4c-4535-98a6-e3aa8b5ed0c1', '').
narrative_ontology:cs_kernel_id(us_constitution_meaning__positivist_reading, us_constitution_meaning).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(us_constitution_meaning__positivist_reading, constitutional_court_judiciary).
narrative_ontology:constraint_beneficiary(us_constitution_meaning__positivist_reading, entrenched_status_quo_coalitions).
narrative_ontology:constraint_beneficiary(us_constitution_meaning__positivist_reading, small_state_bloc).
narrative_ontology:constraint_victim(us_constitution_meaning__positivist_reading, justice_claimants_without_textual_hook).
narrative_ontology:constraint_victim(us_constitution_meaning__positivist_reading, amendment_reform_coalitions).
narrative_ontology:constraint_vindicates(us_constitution_meaning__positivist_reading, procedural_legitimacy).
narrative_ontology:constraint_vindicates(us_constitution_meaning__positivist_reading, rule_of_recognition).
narrative_ontology:constraint_vindicates(us_constitution_meaning__positivist_reading, formal_amendment_authority).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Applies the enacted text as the criterion of validity: a claim prevails only if it can be located in the Constitution's formal provisions, and a justice who believes an outcome morally required but textually unsupported must still rule against it. The court administers the arrangement and is bound by it, but it also gains practical authority as the formal amendment channel becomes unavailable, because it becomes the only institution able to change constitutional meaning. Its exit is constrained: it cannot abandon the text without abandoning the ground of its own legitimacy.
narrative_ontology:constraint_stakeholder(us_constitution_meaning__positivist_reading, constitutional_court_judiciary, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(us_constitution_meaning__positivist_reading, constitutional_court_judiciary, beneficiary).

% Political and economic interests advantaged by the existing constitutional settlement. They do not administer the arrangement; they collect from it. Because amendment requires supermajorities in Congress and three-quarters of the states, any coalition able to block is able to preserve the arrangement it prefers at no cost to itself. The formal process is available to them when they want change and unavailable to their opponents when they do not.
narrative_ontology:constraint_stakeholder(us_constitution_meaning__positivist_reading, entrenched_status_quo_coalitions, beneficiary,
    powerful, generational, arbitrage, national).

% Low-population states whose ratification weight far exceeds their share of the population. The three-quarters requirement gives them a structural veto over any amendment, whether or not they exercise it. They benefit without needing to act, and they can bargain over the terms of any proposed change.
narrative_ontology:constraint_stakeholder(us_constitution_meaning__positivist_reading, small_state_bloc, beneficiary,
    organized, generational, arbitrage, national).

% People with substantial claims (unprotected criminal defendants, unenumerated liberties, prisoners, poor litigants) who cannot locate their claim in an enacted provision. The validity criterion tells them their claim is not a constitutional claim at all, however weighty. They can petition courts, pursue state constitutions, or organize politically, but the national amendment channel is practically closed to them, so their exit is constrained rather than open.
narrative_ontology:constraint_stakeholder(us_constitution_meaning__positivist_reading, justice_claimants_without_textual_hook, payer,
    powerless, biographical, constrained, national).

% Organized movements that try to change the Constitution through Article V (rights expansion, structural reform, campaign finance reform). They bear the cost of the arrangement directly: two-thirds of both chambers plus three-quarters of the states, a threshold no serious proposal has cleared in decades. With respect to the formal channel their exit is closed, because that channel is the only legitimate route the validity criterion recognizes and it does not admit them.
narrative_ontology:constraint_stakeholder(us_constitution_meaning__positivist_reading, amendment_reform_coalitions, payer,
    moderate, biographical, trapped, national).

% Natural-law theorists, living constitutionalists, and moral-reasoning advocates who argue that some norms are constitutionally authoritative because they are just, not because they were enacted. Under this reading they are not seated in the validity determination: their arguments are received as policy or legislative arguments rather than constitutional ones. They can publish, dissent, and lobby, but they cannot convert moral weight into constitutional validity from inside the arrangement.
narrative_ontology:constraint_stakeholder(us_constitution_meaning__positivist_reading, moral_principle_advocates, excluded,
    moderate, biographical, constrained, national).

% Study the arrangement from outside, comparing written-constitution orders with different revision thresholds and different validity criteria. They neither collect from nor pay into this arrangement; they measure its outputs, such as amendment rates and judicial review patterns, across jurisdictions.
narrative_ontology:constraint_stakeholder(us_constitution_meaning__positivist_reading, comparative_constitutional_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(us_constitution_meaning__positivist_reading, entrenched_status_quo_coalitions).
narrative_ontology:fixing_cost_class(us_constitution_meaning__positivist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles what counts as supreme law: one authoritative procedure determines which norms are constitutional, so courts, legislatures, and citizens can coordinate on a single answer rather than litigating competing moral or religious authorities. Supplies predictability, a rule of recognition, and a designated revision channel.
% TRANSFER_FUNCTION: Moves final decision authority from moral argument to institutional procedure. Effective revision power transfers to any blocking coalition that can veto an amendment (small-state blocs, entrenched interests), while interpretive authority transfers to courts that must justify themselves from enacted text.
% ABSENT_VOICES: Claimants whose moral case is strong but whose textual hook is missing; natural-law and living-constitutionalist dissenters who contest the premise that enactment is the only ground of validity; and the populations of ratifying-minority states weighted out by the three-quarters rule. They appear in the record as dissents, as denied petitions, and as proposed amendments that never move.
% DISAPPEARANCE_RATIONALE: If the enactment criterion vanished overnight, courts would have to ground constitutional decisions in something else (moral reasoning, tradition, policy, popular will) and the amendment procedure would lose its claim to be the exclusive revision channel. Every branch's authority, every constitutional doctrine, and every strategic calculation about change would reorganize around a different ground of validity.
% FOUNDING_PROBLEM: How to settle constitutional disagreement without recourse to competing moral or religious authorities, and how to make an authoritative text revisable without revolution.
% FOUNDING_PROBLEM_CORROBORATION: The settlement half is corroborated from outside the beneficiary set by constitutional historians and comparative legal scholars, who document the move from revolutionary appeal to authoritative legal procedure. The revisability half is contested: political scientists and constitutional historians who study amendment rates attest that Article V has become an effective barrier (27 amendments, the last in 1992), while courts and formal defenders of the arrangement attest that the process remains available. No beneficiary of the arrangement attests that the revision channel is closed, which is itself signal.
narrative_ontology:disappearance_verdict(us_constitution_meaning__positivist_reading, world_rearranges).
narrative_ontology:founding_problem_status(us_constitution_meaning__positivist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(us_constitution_meaning__positivist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(us_constitution_meaning__positivist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(us_constitution_meaning__positivist_reading, 0.5, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(us_constitution_meaning__positivist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(us_constitution_meaning__positivist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(us_constitution_meaning__positivist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Measured at the end of the interval: extractiveness 0.50, suppression 0.55, theater 0.35, accessibility collapse 0.62, resistance 0.50. The scores are moderate rather than extreme because the arrangement performs a real coordination function: it produces authoritative answers, and no competing institution has produced a workable substitute. Extraction is asymmetric rather than total: costs concentrate on claimants without textual hooks and on reform coalitions, while benefits concentrate on blocking coalitions and on the court, which gains discretion as the amendment channel closes. The claimed type (tangled rope) and the metrics are authored independently: the claim reflects the structure I believe true, the metrics reflect the observed operation, and the engine decides the seat-level classification. Suppression is substantial because the arrangement does not merely fail to help claimants, it defines their claims as non-constitutional; alternatives (state constitutions, political mobilization) are real but do not reach the national document. Theater rises steadily across the interval because the formal procedure is maintained and celebrated while the revision function it exists to serve has atrophied: a piton-like dynamic inside a tangled rope, not a piton overall. The cs_structure authority grounding is practice rather than lineage because on this reading the ultimate ground of validity is convergent official acceptance of the enacted rule, not continuity with a founding text. The measurement series share one seven-point grid (0, 40, 80, 120, 160, 200, 240, indexing years from 1789 toward the present decade), so no metric is sampled on a different time base.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the agenda setter's position (institutional power, constrained exit, national scope) the arrangement is the constitution itself: it is what makes decisions legitimate, and abandoning it would be a coup. From the payer seats (powerless or moderate, constrained or trapped) the same arrangement is a gate that converts moral weight into nothing and reserves change for those who can clear a supermajoritarian threshold. The beneficiary seats sit nearer the free end: they collect the protection without administering it. The engine computes these per-seat classifications from the structural data; the difference is not a disagreement about facts but a difference in where each seat stands relative to the same structure.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: entrenched status quo coalitions and the small-state bloc collect protection from the amendment arithmetic, and the court collects expanded practical authority as the formal channel closes. Victims: claimants without textual hooks and reform coalitions bear the costs, which places them near the full-target end, modulated by exit: claimants are constrained, so slightly below the maximum; reform coalitions are trapped with respect to the only legitimate channel, so nearer the maximum. The court is genuinely dual-positioned: it is an agenda setter bound by the text (a cost) and a beneficiary of the closed revision channel (a gain), so its derived d should sit nearer the middle than at either extreme. No overrides are authored because the beneficiary/victim declarations plus exit options already carry these relationships; if the engine's derivation places the court at a pure beneficiary extreme, that is the seat-level measurement worth inspecting.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is coordination (rope), extraction (snare), or something degraded (piton). Pure snare would be wrong: the arrangement settles what law is, and the settlement is a public good even its critics use. Pure rope would be wrong too: the revision valve that would make the arrangement fair is effectively closed, and the closure is structural (supermajoritarian arithmetic) rather than incidental. Tangled rope is the honest classification: coordination and extraction run through the same structure and cannot be separated without removing the structure. Within the arrangement, the amendment procedure specifically shows a piton-like profile: the theater ratio rises while the revision function atrophies, and no single party benefits enough from the procedure itself to repair it, though blocking coalitions benefit from its dysfunction. Distinguishing these matters because treating the arrangement as pure extraction would license unilateral judicial change, while treating it as pure coordination would license the current distribution of costs as though it were the price of settlement.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading (positivist_reading) of the us_constitution_meaning kernel: where exactly does the disagreement with the sibling readings sit structurally?',
    'Compare the sibling constraints'' beneficiary/victim sets and extractiveness under the epsilon-invariance test: if the positivist, originalist, and living readings share a referent but differ in who bears extraction, the disagreement is at the validity-criterion level; if they differ only in interpretive method, it is at the meaning level.',
    'If the disagreement is at the validity level, this reading is structurally distinct from both siblings. If it is only at the meaning level, the positivist reading shares its extraction structure with whichever interpretive reading is practiced and the family''s epsilon values should converge.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the kernel disagreement between this reading and its siblings.').

omega_variable(
    gridlock_collapse_into_originalism,
    'Does the positivist reading collapse into the originalist reading in practice once the formal amendment process is gridlocked?',
    'Measure amendment rates over time and the interpretive moves courts actually make when enacted text is the sole validity criterion: if judges systematically resolve cases by fixing meaning at ratification, practice is originalist regardless of the validity theory.',
    'If it collapses, this reading''s practical extraction profile is the originalist reading''s and the two constraints should carry convergent epsilon despite their distinct validity theories; if not, judges find other text-bound moves (precedent, structure, doctrine) and the readings stay distinct.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gridlock_collapse_into_originalism, empirical, 'Whether amendment gridlock forces the positivist reading into originalist practice.').

omega_variable(
    amendment_channel_availability,
    'Is Article V a live revision channel or a formal fiction maintained for legitimacy?',
    'Count successful amendments against attempted ones, compare the ratification barrier''s effective veto power to the distribution of policy preferences, and inspect whether the procedure is used for anything other than low-conflict measures.',
    'If the channel is effectively closed, the coordination function has atrophied into maintenance of the procedure while entrenchment rises; if it is live, the arrangement is a tangled rope with a functioning revision valve and lower effective extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(amendment_channel_availability, empirical, 'Whether the formal revision channel still functions.').

omega_variable(
    moral_exclusion_cost,
    'Is excluding moral reasoning from validity determination a legitimate price of settlement or an extraction from those whose claims lack textual support?',
    'Compare outcomes for claimants whose claims are morally weighty but textually unsupported across jurisdictions where courts may consider moral principles and where they may not.',
    'If exclusion systematically costs the same groups the amendment arithmetic already blocks, the extraction is compounded and epsilon rises; if the costs fall on a scattered set of claimants, the arrangement is closer to pure coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(moral_exclusion_cost, preference, 'The normative status of excluding moral reasoning from validity.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(us_constitution_meaning__positivist_reading, 0, 240).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(us_c_tr_t0, us_constitution_meaning__positivist_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(us_c_tr_t40, us_constitution_meaning__positivist_reading, theater_ratio, 40, 0.14).
narrative_ontology:measurement(us_c_tr_t80, us_constitution_meaning__positivist_reading, theater_ratio, 80, 0.18).
narrative_ontology:measurement(us_c_tr_t120, us_constitution_meaning__positivist_reading, theater_ratio, 120, 0.22).
narrative_ontology:measurement(us_c_tr_t160, us_constitution_meaning__positivist_reading, theater_ratio, 160, 0.26).
narrative_ontology:measurement(us_c_tr_t200, us_constitution_meaning__positivist_reading, theater_ratio, 200, 0.31).
narrative_ontology:measurement(us_c_tr_t240, us_constitution_meaning__positivist_reading, theater_ratio, 240, 0.35).

% Extraction over time
narrative_ontology:measurement(us_c_be_t0, us_constitution_meaning__positivist_reading, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(us_c_be_t40, us_constitution_meaning__positivist_reading, base_extractiveness, 40, 0.38).
narrative_ontology:measurement(us_c_be_t80, us_constitution_meaning__positivist_reading, base_extractiveness, 80, 0.42).
narrative_ontology:measurement(us_c_be_t120, us_constitution_meaning__positivist_reading, base_extractiveness, 120, 0.44).
narrative_ontology:measurement(us_c_be_t160, us_constitution_meaning__positivist_reading, base_extractiveness, 160, 0.46).
narrative_ontology:measurement(us_c_be_t200, us_constitution_meaning__positivist_reading, base_extractiveness, 200, 0.48).
narrative_ontology:measurement(us_c_be_t240, us_constitution_meaning__positivist_reading, base_extractiveness, 240, 0.5).

% Suppression requirement over time
narrative_ontology:measurement(us_c_su_t0, us_constitution_meaning__positivist_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(us_c_su_t40, us_constitution_meaning__positivist_reading, suppression_requirement, 40, 0.36).
narrative_ontology:measurement(us_c_su_t80, us_constitution_meaning__positivist_reading, suppression_requirement, 80, 0.42).
narrative_ontology:measurement(us_c_su_t120, us_constitution_meaning__positivist_reading, suppression_requirement, 120, 0.47).
narrative_ontology:measurement(us_c_su_t160, us_constitution_meaning__positivist_reading, suppression_requirement, 160, 0.5).
narrative_ontology:measurement(us_c_su_t200, us_constitution_meaning__positivist_reading, suppression_requirement, 200, 0.53).
narrative_ontology:measurement(us_c_su_t240, us_constitution_meaning__positivist_reading, suppression_requirement, 240, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(us_constitution_meaning__positivist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(us_constitution_meaning__positivist_reading, us_constitution_meaning__originalist_reading).
narrative_ontology:affects_constraint(us_constitution_meaning__positivist_reading, us_constitution_meaning__living_constitutionalist_reading).

% DUAL FORMULATION NOTE:
% Constraint family: us_constitution_meaning decomposes into three readings of one kernel. This story is the positivist reading (validity from formal enactment and institutional authority). The originalist reading (meaning fixed at ratification) and the living-constitutionalist reading (application evolves with social attitudes) are separate constraints with their own epsilon, beneficiary sets, and stakeholders. The readings share the kernel and the referent but differ in the structural element they treat as authoritative: enacted procedure, historical meaning, or evolving application. They are linked rather than merged because a single story with one epsilon cannot carry three distinct validity criteria without violating epsilon-invariance.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

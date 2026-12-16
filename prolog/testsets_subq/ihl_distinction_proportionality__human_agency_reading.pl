% ============================================================================
% CONSTRAINT STORY: ihl_distinction_proportionality__human_agency_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ihl_distinction_proportionality__human_agency_reading, []).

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
 *   constraint_id: ihl_distinction_proportionality__human_agency_reading
 *   human_readable: Human-Agency Requirement at the Point of Lethal Force (IHL targeting reading)
 *   domain: international_humanitarian_law/military_ethics/technology_governance
 *
 * SUMMARY:
 *   International humanitarian law requires belligerents to distinguish
 *   combatants from civilians and to weigh expected civilian harm against
 *   military advantage. This reading holds that the required judgment is
 *   irreducibly human and must be exercised at the moment lethal force is
 *   applied, so no machine may make the final decision to kill; the Martens
 *   Clause's principles of humanity are invoked to prohibit delegation. The
 *   constraint is the human-agency requirement itself: it suppresses fully
 *   autonomous engagement, authorizes only human-supervised autonomy, and is
 *   enforced through weapons review, interpretive guidance, and the
 *   reputational stake of the IHL establishment. Its beneficiaries are the
 *   interpretive authorities whose centrality depends on keeping the question
 *   legal rather than technical, the civilians in whose name the rule is
 *   justified, and states that cannot field autonomous mass. Its payers are
 *   the states and commanders whose operational freedom is restricted and the
 *   contractors whose autonomy market is curtailed.
 *
 * KEY AGENTS:
 *   - icrc_interpretive_authority: Interpretive authority and institutional beneficiary (institutional/identity_locked) - defines the standard and preserves its centrality
 *   - states_party_fielding_autonomy: Constrained payer (institutional/constrained) - bears operational restriction, pushes interpretive boundaries
 *   - military_commanders: Front-line payer (organized/constrained) - carries the decision and personal legal exposure
 *   - civilians_under_targeting: Protected beneficiary (powerless/trapped) - the justification for the rule, without a seat
 *   - autonomy_defense_contractors: Market payer (organized/mobile) - builds the suppressed capability and the compliance tooling
 *   - non_autonomous_states: Relative beneficiary (moderate/constrained) - gains from slowing leaders it cannot match
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ihl_distinction_proportionality__human_agency_reading, 0.66).
domain_priors:suppression_score(ihl_distinction_proportionality__human_agency_reading, 0.62).
domain_priors:theater_ratio(ihl_distinction_proportionality__human_agency_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ihl_distinction_proportionality__human_agency_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(ihl_distinction_proportionality__human_agency_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(ihl_distinction_proportionality__human_agency_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ihl_distinction_proportionality__human_agency_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(ihl_distinction_proportionality__human_agency_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ihl_distinction_proportionality__human_agency_reading, tangled_rope).
narrative_ontology:human_readable(ihl_distinction_proportionality__human_agency_reading, "Human-Agency Requirement at the Point of Lethal Force (IHL targeting reading)").
narrative_ontology:topic_domain(ihl_distinction_proportionality__human_agency_reading, "international_humanitarian_law/military_ethics/technology_governance").

domain_priors:requires_active_enforcement(ihl_distinction_proportionality__human_agency_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ihl_distinction_proportionality__human_agency_reading, 'aac7fa6e-23d0-46b5-ab2c-8e5bd9423e02').
narrative_ontology:cs_kernel_codification('aac7fa6e-23d0-46b5-ab2c-8e5bd9423e02', fixed_text).
narrative_ontology:cs_authority_grounding('aac7fa6e-23d0-46b5-ab2c-8e5bd9423e02', lineage).
narrative_ontology:cs_interpretation_layer_present('aac7fa6e-23d0-46b5-ab2c-8e5bd9423e02').
narrative_ontology:cs_reading_relation('aac7fa6e-23d0-46b5-ab2c-8e5bd9423e02', ihl_distinction_proportionality__outcomes_based_reading, forecloses).
narrative_ontology:cs_reading_relation('aac7fa6e-23d0-46b5-ab2c-8e5bd9423e02', ihl_distinction_proportionality__categorical_prohibition_reading, influences).
narrative_ontology:cs_axiom('aac7fa6e-23d0-46b5-ab2c-8e5bd9423e02', foundational, human_judgment_is_the_legal_test).
narrative_ontology:cs_axiom_status(human_judgment_is_the_legal_test, holdable).
narrative_ontology:cs_axiom_grounding('aac7fa6e-23d0-46b5-ab2c-8e5bd9423e02', human_judgment_is_the_legal_test, deontological).
narrative_ontology:cs_axiom('aac7fa6e-23d0-46b5-ab2c-8e5bd9423e02', secondary, accountability_requires_identifiable_human_agent).
narrative_ontology:cs_axiom_status(accountability_requires_identifiable_human_agent, holdable).
narrative_ontology:cs_axiom_grounding('aac7fa6e-23d0-46b5-ab2c-8e5bd9423e02', accountability_requires_identifiable_human_agent, conventional).
narrative_ontology:cs_axiom('aac7fa6e-23d0-46b5-ab2c-8e5bd9423e02', secondary, physical_presence_at_the_platform).
narrative_ontology:cs_axiom_status(physical_presence_at_the_platform, overridden).
narrative_ontology:cs_axiom_grounding('aac7fa6e-23d0-46b5-ab2c-8e5bd9423e02', physical_presence_at_the_platform, conventional).
narrative_ontology:cs_reference_frame('aac7fa6e-23d0-46b5-ab2c-8e5bd9423e02', human_judgment_at_point_of_force).
narrative_ontology:cs_drift_state('aac7fa6e-23d0-46b5-ab2c-8e5bd9423e02', autonomous_weapons_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('aac7fa6e-23d0-46b5-ab2c-8e5bd9423e02', '').
narrative_ontology:cs_kernel_id(ihl_distinction_proportionality__human_agency_reading, ihl_distinction_proportionality).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ihl_distinction_proportionality__human_agency_reading, icrc_interpretive_authority).
narrative_ontology:constraint_beneficiary(ihl_distinction_proportionality__human_agency_reading, civilians_under_targeting).
narrative_ontology:constraint_beneficiary(ihl_distinction_proportionality__human_agency_reading, non_autonomous_states).
narrative_ontology:constraint_victim(ihl_distinction_proportionality__human_agency_reading, states_party_fielding_autonomy).
narrative_ontology:constraint_victim(ihl_distinction_proportionality__human_agency_reading, military_commanders).
narrative_ontology:constraint_victim(ihl_distinction_proportionality__human_agency_reading, autonomy_defense_contractors).
narrative_ontology:constraint_vindicates(ihl_distinction_proportionality__human_agency_reading, martens_clause_principles_of_humanity).
narrative_ontology:constraint_vindicates(ihl_distinction_proportionality__human_agency_reading, human_accountability_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Issues the authoritative commentaries and expert guidance that define what distinction, proportionality, and 'meaningful human control' require. Its standing rests on being custodian of IHL interpretation: it convenes experts, briefs states, and supplies the vocabulary in which the autonomy debate is conducted. It cannot step outside the interpretive role without ceasing to be itself, and its centrality is preserved precisely to the extent that the human-judgment question stays a legal question rather than an engineering performance test.
narrative_ontology:constraint_stakeholder(ihl_distinction_proportionality__human_agency_reading, icrc_interpretive_authority, agenda_setter,
    institutional, generational, identity_locked, global).
narrative_ontology:stakeholder_secondary_role(ihl_distinction_proportionality__human_agency_reading, icrc_interpretive_authority, beneficiary).

% Develop and field autonomous and semi-autonomous systems under Article 36 weapons-review obligations, reputational cost, and the interpretive authority of the human-judgment norm. They bear the constraint as slower decision cycles, restricted engagement envelopes, and legal exposure for their commanders. They can read 'meaningful human control' narrowly and keep fielding systems, but cannot openly abandon the requirement without a legitimacy price.
narrative_ontology:constraint_stakeholder(ihl_distinction_proportionality__human_agency_reading, states_party_fielding_autonomy, payer,
    institutional, generational, constrained, global).

% Make or ratify the final targeting decisions and carry personal criminal exposure for them under domestic and international law. The requirement preserves their authority to decide while loading them with the full moral and legal weight of each strike and the time cost of reviewing machine-generated target packages. Neither delegating the decision entirely nor refusing to make it is open to them individually.
narrative_ontology:constraint_stakeholder(ihl_distinction_proportionality__human_agency_reading, military_commanders, payer,
    organized, biographical, constrained, regional).

% Live where targeting decisions are executed. They are the stated object of distinction and proportionality, and the human-judgment requirement is justified in their name, yet they hold no seat in the processes that define adequate human control. They bear the consequences of both machine and human error and cannot exit the situation.
narrative_ontology:constraint_stakeholder(ihl_distinction_proportionality__human_agency_reading, civilians_under_targeting, beneficiary,
    powerless, immediate, trapped, regional).

% Build autonomy, targeting support, and human-machine interface compliance tooling for states. The requirement shrinks the market for fully autonomous engagement while creating a market for 'meaningful control' interfaces and audit trails. They can shift capital across product lines and jurisdictions far more easily than states can shift legal positions.
narrative_ontology:constraint_stakeholder(ihl_distinction_proportionality__human_agency_reading, autonomy_defense_contractors, payer,
    organized, biographical, mobile, global).

% Lack the industrial base to field large autonomous forces and gain relative advantage from a norm that restricts those who can. They align with the human-judgment requirement in treaty fora not because they bear its costs equally but because it slows leaders they cannot match. They are bound by the same norm and would be exposed if it eroded asymmetrically.
narrative_ontology:constraint_stakeholder(ihl_distinction_proportionality__human_agency_reading, non_autonomous_states, beneficiary,
    moderate, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ihl_distinction_proportionality__human_agency_reading, icrc_interpretive_authority).
narrative_ontology:fixing_cost_class(ihl_distinction_proportionality__human_agency_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single ex ante standard of lawful targeting all parties can apply: who counts as a combatant, what collateral harm is disproportionate, and who bears responsibility for the decision. It lets states train officers, conduct weapons reviews, investigate incidents, and assign liability on common terms, and it protects noncombatants by making the decision answerable to human judgment rather than an optimization target.
% TRANSFER_FUNCTION: Moves final authority over life-and-death targeting from machine processes to human decision-makers, and with it moves operational speed, engagement tempo, and force-protection advantage away from the states and contractors that would otherwise capture them. Interpretive authority over the rule's content accrues to the IHL establishment that defines what counts as 'meaningful control'.
% ABSENT_VOICES: Civilians living under targeting have no seat in the expert and treaty processes that decide how much human judgment is 'meaningful'; they are spoken for by the ICRC and by advocacy coalitions. Military autonomy developers speak through industry associations and states rather than as parties. Affected populations would likely press for more protection than the norm delivers in practice, not less.
% DISAPPEARANCE_RATIONALE: Weapons reviews would no longer need to establish human control, states and contractors would field faster autonomous engagement envelopes within months, the ICRC's interpretive centrality would migrate to a different question, and the criminal-accountability architecture for targeting would have to be rebuilt around machines or abandoned.
% FOUNDING_PROBLEM: Industrial warfare made killing at scale impersonal and indiscriminate. IHL needed a workable standard for separating combatants from civilians and for weighing collateral harm, and the human being making the decision was the only locus of judgment and accountability that could be trained, reviewed, and punished.
% FOUNDING_PROBLEM_CORROBORATION: The ICRC and human-agency proponents attest the problem is live, citing persistent civilian harm and the absence of any accountability mechanism for machine decisions. States fielding autonomy and outcomes-based scholars attest it is substantially solved by better sensors and faster decision support, citing reduced civilian casualties in recent operations. No party outside the debate attests either status decisively; independent empirical comparison of human and machine targeting performance does not yet exist.
narrative_ontology:disappearance_verdict(ihl_distinction_proportionality__human_agency_reading, world_rearranges).
narrative_ontology:founding_problem_status(ihl_distinction_proportionality__human_agency_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ihl_distinction_proportionality__human_agency_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ihl_distinction_proportionality__human_agency_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ihl_distinction_proportionality__human_agency_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ihl_distinction_proportionality__human_agency_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ihl_distinction_proportionality__human_agency_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ihl_distinction_proportionality__human_agency_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored high (0.66) because the requirement forecloses an entire class of weapons and imposes decision-cycle costs on those it governs - it is extraction from operational capacity, not a measured harm to any person. Suppression (0.62) reflects enforcement by law and legitimacy rather than by a binding instrument: no treaty bans autonomous weapons, so the constraint holds through interpretation, review, and pressure. Theater (0.38) is moderate and rising: 'meaningful human control' does real work in some reviews and is also used as a label over systems whose humans monitor rather than decide. Accessibility collapse (0.45) is middling because states retain genuine alternatives - reinterpretation, narrower review practice, non-binding political commitments. Resistance (0.58) is substantial: major military states and industry push for a thinner control standard. All three tracked metrics share one time grid (2013, 2015, 2017, 2019, 2021, 2023, 2025) so every metric is authored at every examined point: extractiveness rises as autonomy capability raises the opportunity cost of the constraint, theater rises as compliance language outpaces compliance substance, and suppression rises modestly as the norm is institutionalized in UN processes without becoming binding.
 *
 * PERSPECTIVAL GAP:
 *   From the interpretive authority's seat the arrangement is coordination: a shared vocabulary that lets legal review, training, and accountability operate across states. From the commander's seat it is a burden that assigns personal criminal exposure while removing time and information advantages. From the contractor's seat it is a market distortion. From the civilian's seat it is a promise that may be real or rhetorical. The engine computes these per-seat classifications from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: icrc_interpretive_authority (centrality preserved), civilians_under_targeting (protected in principle, powerless in practice), non_autonomous_states (relative advantage from slowing leaders). Victims: states_party_fielding_autonomy (operational restriction), military_commanders (personal legal exposure and time cost), autonomy_defense_contractors (market suppression). Exit options modulate directionality: contractors are mobile and sit nearer the beneficiary end of the target range than commanders, who are constrained. Civilians are trapped but are not the constraint's targets, so their directionality is set by beneficiary status rather than by exit. The ICRC's identity_locked exit keeps it near the beneficiary end despite carrying the interpretive burden.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the human-agency requirement still solves its founding problem or has become institutional performance. It is not a piton: real capability is foreclosed and real protection is produced, and there is a concentrated party with a stake in maintaining it. It is not pure rope: the interpretive authority's centrality and the asymmetry between those who bear the cost and those who set the terms are structural, not incidental. Tangled rope captures both - the coordination function (a common, ex ante standard of lawful targeting) and the extraction (operational capacity, legal exposure, market suppression) run through the same structure. If the coordination function were shown separable from the human-decision requirement - machine outcomes equal or better, accountability rebuildable - the constraint would decompose into a rope plus a rent, and the snare reading would gain force.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_locus,
    'Is the IHL targeting obligation a constraint on the deciding agent (who judges) or on the outcome (what the strike produces)? This story is one reading (human_agency_reading) of kernel ihl_distinction_proportionality; siblings are outcomes_based_reading and categorical_prohibition_reading.',
    'Track how states, courts, and the ICRC adjudicate concrete cases: whether weapons reviews and investigations turn on the presence of a human decision-maker or on measured distinction/proportionality performance.',
    'If the outcome-locus is accepted, this reading collapses into outcomes_based_reading and its high extractiveness (suppression of all fully autonomous systems) falls to the coordination cost of a performance standard; if the categorical locus is accepted, this reading is superseded by a total prohibition.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_locus, conceptual, 'Where the kernel''s legal test is located: process, outcome, or act-category').

omega_variable(
    meaningful_human_control_content,
    'What must a human actually do for control to be ''meaningful'' - approve a machine-generated target list, veto an engagement, or form the judgment that the target is lawful?',
    'Compare the operational reality of deployed human-supervised systems: the time, information, and authority a human holds before an engagement, and whether the human can meaningfully countermand.',
    'If a veto over a machine-produced list counts as meaningful, the constraint suppresses very little and the reading becomes a label over continued autonomy; if the human must form the judgment, the constraint stays high-extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(meaningful_human_control_content, conceptual, 'The under-specified content of ''meaningful human control''').

omega_variable(
    judgment_irreducibility,
    'Is the moral judgment at the moment of force genuinely irreducible to computation, or is ''irreducible'' a placeholder for capabilities machines will eventually match?',
    'Sustained comparison of machine and human targeting performance on distinction and proportionality, including review of the reasoning a machine can produce versus the reasoning a commander can produce.',
    'If the judgment is in principle computable, the reading''s foundational premise weakens and the norm becomes a temporary precaution rather than a legal requirement.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(judgment_irreducibility, empirical, 'Whether human moral judgment is a real limit or a capability gap').

omega_variable(
    interpretive_authority_benefit,
    'Does the ICRC''s centrality come from the coordination value of its interpretation or from institutional rent in controlling the vocabulary?',
    'Observe whether the interpretive guidance improves outcomes for civilians beyond what alternative interpreters (states, courts, NGOs) would produce, and whether the authority resists clarifications that would reduce its centrality.',
    'If rent-driven, the constraint''s beneficiary structure is more snare-like than the claimed tangled rope; if coordination-driven, the measured extraction is largely the cost of a genuine public good.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(interpretive_authority_benefit, empirical, 'Whether the interpretive authority''s benefit is coordination or rent').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ihl_distinction_proportionality__human_agency_reading, 2013, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ihl__tr_t2013, ihl_distinction_proportionality__human_agency_reading, theater_ratio, 2013, 0.12).
narrative_ontology:measurement(ihl__tr_t2015, ihl_distinction_proportionality__human_agency_reading, theater_ratio, 2015, 0.16).
narrative_ontology:measurement(ihl__tr_t2017, ihl_distinction_proportionality__human_agency_reading, theater_ratio, 2017, 0.21).
narrative_ontology:measurement(ihl__tr_t2019, ihl_distinction_proportionality__human_agency_reading, theater_ratio, 2019, 0.25).
narrative_ontology:measurement(ihl__tr_t2021, ihl_distinction_proportionality__human_agency_reading, theater_ratio, 2021, 0.3).
narrative_ontology:measurement(ihl__tr_t2023, ihl_distinction_proportionality__human_agency_reading, theater_ratio, 2023, 0.34).
narrative_ontology:measurement(ihl__tr_t2025, ihl_distinction_proportionality__human_agency_reading, theater_ratio, 2025, 0.38).

% Extraction over time
narrative_ontology:measurement(ihl__be_t2013, ihl_distinction_proportionality__human_agency_reading, base_extractiveness, 2013, 0.42).
narrative_ontology:measurement(ihl__be_t2015, ihl_distinction_proportionality__human_agency_reading, base_extractiveness, 2015, 0.46).
narrative_ontology:measurement(ihl__be_t2017, ihl_distinction_proportionality__human_agency_reading, base_extractiveness, 2017, 0.51).
narrative_ontology:measurement(ihl__be_t2019, ihl_distinction_proportionality__human_agency_reading, base_extractiveness, 2019, 0.55).
narrative_ontology:measurement(ihl__be_t2021, ihl_distinction_proportionality__human_agency_reading, base_extractiveness, 2021, 0.59).
narrative_ontology:measurement(ihl__be_t2023, ihl_distinction_proportionality__human_agency_reading, base_extractiveness, 2023, 0.63).
narrative_ontology:measurement(ihl__be_t2025, ihl_distinction_proportionality__human_agency_reading, base_extractiveness, 2025, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(ihl__su_t2013, ihl_distinction_proportionality__human_agency_reading, suppression_requirement, 2013, 0.44).
narrative_ontology:measurement(ihl__su_t2015, ihl_distinction_proportionality__human_agency_reading, suppression_requirement, 2015, 0.48).
narrative_ontology:measurement(ihl__su_t2017, ihl_distinction_proportionality__human_agency_reading, suppression_requirement, 2017, 0.52).
narrative_ontology:measurement(ihl__su_t2019, ihl_distinction_proportionality__human_agency_reading, suppression_requirement, 2019, 0.55).
narrative_ontology:measurement(ihl__su_t2021, ihl_distinction_proportionality__human_agency_reading, suppression_requirement, 2021, 0.58).
narrative_ontology:measurement(ihl__su_t2023, ihl_distinction_proportionality__human_agency_reading, suppression_requirement, 2023, 0.6).
narrative_ontology:measurement(ihl__su_t2025, ihl_distinction_proportionality__human_agency_reading, suppression_requirement, 2025, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ihl_distinction_proportionality__human_agency_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(ihl_distinction_proportionality__human_agency_reading, ihl_distinction_proportionality__outcomes_based_reading).
narrative_ontology:affects_constraint(ihl_distinction_proportionality__human_agency_reading, ihl_distinction_proportionality__categorical_prohibition_reading).

% DUAL FORMULATION NOTE:
% The three readings share the kernel (the IHL distinction/proportionality obligation) but locate the legal test differently: in the act-category (categorical prohibition), in the deciding agent (this reading), or in the outcome (outcomes-based). Each has a distinct extraction profile - the categorical reading suppresses all machine involvement, this reading suppresses only unsupervised autonomy, the outcomes reading suppresses nothing that performs adequately. They are separate constraints with separate extractiveness, not one constraint viewed from three angles.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

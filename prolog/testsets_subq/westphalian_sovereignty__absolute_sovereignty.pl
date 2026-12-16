% ============================================================================
% CONSTRAINT STORY: westphalian_sovereignty__absolute_sovereignty
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_westphalian_sovereignty__absolute_sovereignty, []).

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
 *   constraint_id: westphalian_sovereignty__absolute_sovereignty
 *   human_readable: Unconditional Domestic Jurisdiction (Absolute Sovereignty Reading)
 *   domain: international_law/political_philosophy
 *
 * SUMMARY:
 *   This story is one reading of the Westphalian sovereignty kernel: the
 *   absolute reading, which holds that a state's authority over its domestic
 *   affairs is unconditional and that external interference is categorically
 *   illegitimate. The reading has a real coordination function (reciprocal
 *   restraint assigns one final authority per territory and ends the wars of
 *   overlapping jurisdiction) and an asymmetric cost (the same shield makes
 *   domestic conduct unreviewable, and it is administered selectively by the
 *   powers that define the exceptions). It is authored as a hybrid of
 *   coordination and extraction, both running through one structure. The
 *   metrics are authored independently of the claimed type; if the engine
 *   computes a different seat-level result, that divergence is the
 *   measurement, not an error.
 *
 * KEY AGENTS:
 *   - repressive_incumbent_regimes: primary beneficiary and agenda setter (institutional/arbitrage) â collects the shield and shapes its interpretation
 *   - great_power_states: primary beneficiary and secondary agenda setter (institutional/arbitrage) â holds the shield and administers the exceptions
 *   - domestic_populations_under_repressive_rule: primary target (powerless/trapped) â bears the shielded conduct
 *   - targeted_smaller_states: secondary target (moderate/constrained) â bears the interventions the shield does not stop
 *   - international_criminal_court: excluded actor (institutional/constrained) â the jurisdiction the reading denies
 *   - human_rights_and_civil_society_organizations: excluded actor (organized/constrained) â access depends on the consent the norm makes unreviewable
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(westphalian_sovereignty__absolute_sovereignty, 0.52).
domain_priors:suppression_score(westphalian_sovereignty__absolute_sovereignty, 0.58).
domain_priors:theater_ratio(westphalian_sovereignty__absolute_sovereignty, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(westphalian_sovereignty__absolute_sovereignty, extractiveness, 0.52).
narrative_ontology:constraint_metric(westphalian_sovereignty__absolute_sovereignty, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(westphalian_sovereignty__absolute_sovereignty, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(westphalian_sovereignty__absolute_sovereignty, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(westphalian_sovereignty__absolute_sovereignty, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(westphalian_sovereignty__absolute_sovereignty, tangled_rope).
narrative_ontology:human_readable(westphalian_sovereignty__absolute_sovereignty, "Unconditional Domestic Jurisdiction (Absolute Sovereignty Reading)").
narrative_ontology:topic_domain(westphalian_sovereignty__absolute_sovereignty, "international_law/political_philosophy").

domain_priors:requires_active_enforcement(westphalian_sovereignty__absolute_sovereignty).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(westphalian_sovereignty__absolute_sovereignty, '903a3bf8-d597-4e19-afdf-a879f9d1d599').
narrative_ontology:cs_kernel_codification('903a3bf8-d597-4e19-afdf-a879f9d1d599', fixed_text).
narrative_ontology:cs_authority_grounding('903a3bf8-d597-4e19-afdf-a879f9d1d599', practice).
narrative_ontology:cs_interpretation_layer_present('903a3bf8-d597-4e19-afdf-a879f9d1d599').
narrative_ontology:cs_reading_relation('903a3bf8-d597-4e19-afdf-a879f9d1d599', westphalian_sovereignty__conditional_sovereignty, forecloses).
narrative_ontology:cs_reading_relation('903a3bf8-d597-4e19-afdf-a879f9d1d599', westphalian_sovereignty__graduated_sovereignty, influences).
narrative_ontology:cs_axiom('903a3bf8-d597-4e19-afdf-a879f9d1d599', foundational, domestic_jurisdiction_is_unreviewable_by_external_authority).
narrative_ontology:cs_axiom_status(domestic_jurisdiction_is_unreviewable_by_external_authority, holdable).
narrative_ontology:cs_axiom_grounding('903a3bf8-d597-4e19-afdf-a879f9d1d599', domestic_jurisdiction_is_unreviewable_by_external_authority, conventional).
narrative_ontology:cs_axiom('903a3bf8-d597-4e19-afdf-a879f9d1d599', foundational, intervention_is_wrong_regardless_of_its_outcomes).
narrative_ontology:cs_axiom_status(intervention_is_wrong_regardless_of_its_outcomes, holdable).
narrative_ontology:cs_axiom_grounding('903a3bf8-d597-4e19-afdf-a879f9d1d599', intervention_is_wrong_regardless_of_its_outcomes, deontological).
narrative_ontology:cs_reference_frame('903a3bf8-d597-4e19-afdf-a879f9d1d599', unconditional_domestic_jurisdiction).
narrative_ontology:cs_drift_state('903a3bf8-d597-4e19-afdf-a879f9d1d599', contemporary_human_rights_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('903a3bf8-d597-4e19-afdf-a879f9d1d599', '').
narrative_ontology:cs_kernel_id(westphalian_sovereignty__absolute_sovereignty, westphalian_sovereignty).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(westphalian_sovereignty__absolute_sovereignty, repressive_incumbent_regimes).
narrative_ontology:constraint_beneficiary(westphalian_sovereignty__absolute_sovereignty, great_power_states).
narrative_ontology:constraint_victim(westphalian_sovereignty__absolute_sovereignty, domestic_populations_under_repressive_rule).
narrative_ontology:constraint_victim(westphalian_sovereignty__absolute_sovereignty, targeted_smaller_states).
narrative_ontology:constraint_vindicates(westphalian_sovereignty__absolute_sovereignty, sovereign_equality_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Govern detention, censorship, policing and internal armed response inside their own borders, and invoke non-interference to keep outside institutions from reviewing any of it. They staff the diplomatic bodies that interpret the norm and admit only the outside mechanisms they choose, a treaty body but not the criminal court. Their diplomats move freely abroad while their domestic conduct is shielded, so the arrangement costs them very little. What looks like exit for them is selective engagement: they can adopt, ignore, withdraw from or reinterpret each outside mechanism case by case.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__absolute_sovereignty, repressive_incumbent_regimes, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(westphalian_sovereignty__absolute_sovereignty, repressive_incumbent_regimes, beneficiary).

% Sit on the body that decides when an intervention is lawful and when it is aggression. They hold the shield over their own territory and their spheres while classifying other states' conduct as the exception, so they collect the protection and the discretion at once. The norm constrains them least and costs them least; their horizon is generational and their reach is global.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__absolute_sovereignty, great_power_states, beneficiary,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(westphalian_sovereignty__absolute_sovereignty, great_power_states, agenda_setter).

% Live under the jurisdiction the norm makes the final authority. Every external remedy for abuse, whether a treaty-body complaint, a criminal-court referral, a humanitarian corridor or resettlement, runs through the state causing the harm or through a Security Council whose members invoke the same non-interference logic. Practical exit is emigration or asylum, which requires the state's permission, a border to cross and another state's admission. Their horizon is a lifetime and their scope is the territory they are in.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__absolute_sovereignty, domestic_populations_under_repressive_rule, payer,
    powerless, biographical, trapped, national).

% Hold the same formal sovereignty as the great powers but not the capacity to make it stick. They have been the object of interventions that the powerful classified as humanitarian or counter-terrorist exceptions, and they have watched recognized governments armed or abandoned according to other states' priorities. The language of equal non-interference does not describe their situation: the shield is enforced for the strong and negotiated over the weak.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__absolute_sovereignty, targeted_smaller_states, payer,
    moderate, biographical, constrained, national).

% Can act only where a state consents or is judged unable or unwilling, and that judgment is itself treated by absolutists as outside interference. It receives complaints, issues warrants and publishes findings, but it has no police: cooperation depends on the same states whose conduct is at issue. Its jurisdiction is precisely what the reading denies.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__absolute_sovereignty, international_criminal_court, excluded,
    institutional, generational, constrained, global).

% Document abuses, carry testimony across borders and press the case in whatever forum admits them. They have no standing in the domestic jurisdiction the reading treats as the only legitimate one, and their access depends on the state's consent, which is the very consent the norm makes unreviewable. They work nationally in practice while addressing a global audience.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__absolute_sovereignty, human_rights_and_civil_society_organizations, excluded,
    organized, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(westphalian_sovereignty__absolute_sovereignty, repressive_incumbent_regimes).
narrative_ontology:fixing_cost_class(westphalian_sovereignty__absolute_sovereignty, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Assigns one final authority to each territory and rules out unauthorized crossing of that boundary. This solves the collective-action problem of overlapping jurisdictional claims (dynastic, confessional, imperial) that made every domestic conflict an international one, and it gives states a predictable basis for diplomacy, for deciding who has standing to speak for a population, and for settling territory after war.
% TRANSFER_FUNCTION: Moves final authority over domestic conduct to the incumbent government, and moves the costs of that government's conduct onto the population it governs. Secondarily it moves freedom of action to great powers, which keep the shield while administering the exceptions for others.
% ABSENT_VOICES: The populations under the jurisdiction the norm protects from review, and the dissidents, minorities and stateless people who have no standing in the only jurisdiction the absolute reading recognizes as legitimate. They appear only through exiled organizations, treaty-body submissions the state can ignore, and NGO documentation.
% DISAPPEARANCE_RATIONALE: If the unconditional shield vanished overnight, for instance if the Security Council could authorize intervention on human-rights grounds without the target's consent, the territorial settlement would reorganize immediately. States would arm against the new intervention license, opposition and secessionist movements would reorient toward external patrons, and the recognition system would need a new account of who holds authority. The pattern of who intervenes where would track power even more openly than it does now.
% FOUNDING_PROBLEM: The wars of religion and the overlapping dynastic and confessional jurisdictions of early modern Europe, in which external religious authority, inheritance claims and internal rebellion were inseparable, so that every civil war was also a proxy war. The arrangement was built to end that by assigning one authority per territory and declaring outside authority illegitimate.
% FOUNDING_PROBLEM_CORROBORATION: Incumbent governments and the absolute-sovereignty legal tradition attest the problem is live, citing foreign sponsorship of internal conflict and great-power revisionism (Ukraine, Syria, Sudan). Historians of Westphalia and human-rights bodies attest that the sovereignty settlement story is partly retrojected and that the problem now managed is different from the one it was founded for. No party outside the beneficiary set claims the shield's current operation solves the founding problem.
narrative_ontology:disappearance_verdict(westphalian_sovereignty__absolute_sovereignty, world_rearranges).
narrative_ontology:founding_problem_status(westphalian_sovereignty__absolute_sovereignty, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(westphalian_sovereignty__absolute_sovereignty, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(westphalian_sovereignty__absolute_sovereignty, 'none', 1).
narrative_ontology:epsilon_provenance(westphalian_sovereignty__absolute_sovereignty, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(westphalian_sovereignty__absolute_sovereignty_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(westphalian_sovereignty__absolute_sovereignty, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(westphalian_sovereignty__absolute_sovereignty_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.52) is substantial but not total: the norm delivers genuine order while shielding conduct that would otherwise be reviewable. Suppression (0.58) exceeds extraction because alternatives are actively kept out rather than merely unavailable: criminal-court jurisdiction, treaty-body petitions, humanitarian corridors and conditional-recognition doctrines all exist and are blocked at the point of enforcement. Theater (0.48) sits just below half: the universal-equality language is not pure performance, since reciprocal restraint is real, but it is administered selectively. Accessibility collapse (0.50) is moderate: the alternatives are live and documented, yet they collapse at the moment a population needs them. Resistance (0.55) is real and unsuccessful. The temporal series runs on one shared grid (1648, 1815, 1919, 1945, 1990, 2011, 2024); suppression is tracked because the norm's enforcement capacity genuinely rose and fell (Charter legalization in 1945, the post-1990 opening toward intervention, the post-2022 re-hardening), which is a change in enforcement capacity rather than a static picture. Against the conditional sibling the relation is foreclosure, because the two premises contradict each other directly on the legitimacy of interference. Against the graduated sibling the relation is influence rather than foreclosure, because the absolute reading does not deny that states differ in capacity; it forces capacity-based differentiation to operate as exception or suspension rather than as entitlement.
 *
 * PERSPECTIVAL GAP:
 *   From the incumbent's seat the norm is the constitutional basis of international order and its own conduct is a domestic matter. From the population's seat the same norm authorizes unaccountable power: the only institution with authority over their lives is the one causing the harm, and every external remedy routes through it or through a Security Council bound by the same logic. From a great power's seat the norm is a shield at home and an instrument abroad. From a weaker state's seat it is a promise enforced for others and negotiated over them. The engine computes these seat-level results from power, exit and role; the divergence between seats is the expected output, not a defect.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries collect: repressive incumbent regimes collect the shield over their domestic conduct, and great power states collect both the shield and the discretion to classify exceptions, so both sit near the beneficiary end. Targets pay: domestic populations under repressive rule bear the shielded conduct with no exit but emigration, and targeted smaller states bear the interventions the shield does not stop, so both sit toward the target end. The excluded seats (the criminal court and civil society organizations) neither collect nor pay the transfer; they are blocked from the jurisdiction, which is why their position is exclusion rather than a directionality value with the same meaning.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandatrophy risk runs both ways. Read only the Charter's human rights clauses and the post-1990 intervention era, one could describe the arrangement as a coordination mechanism with a residual gap. Read only the shielded repression, one could describe it as pure extraction. Declaring the hybrid forces both facts to be carried: coordination (reciprocal restraint, conflict prevention, a workable territorial settlement) and asymmetric cost (unreviewable jurisdiction, selective administration). The omega on the coordination-extraction balance records the part this story cannot settle from its own data.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_absolute_sovereignty,
    'This constraint is the absolute_sovereignty reading of the westphalian_sovereignty kernel. Where is the disagreement with the conditional_sovereignty and graduated_sovereignty readings located structurally?',
    'Compare the sibling stories field by field: if they differ at the trigger for legitimate interference (rights violations, capacity thresholds) but share the premise that sovereignty is the baseline entitlement, the disagreement sits at the trigger; if they deny the baseline, it sits at the premise.',
    'If the disagreement is at the trigger, the readings coexist inside one legal framework, which already contains both the domestic-jurisdiction clause and the human rights clauses. If it is at the premise, the absolute reading forecloses its siblings and the kernel has no shared framework.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location_absolute_sovereignty, conceptual, 'Committer-frame under-determination for this reading of the sovereignty kernel.').

omega_variable(
    shield_selectivity_by_power,
    'Is the non-interference shield applied uniformly to all states, or does it protect incumbents selectively while weaker states remain intervenable?',
    'Compare intervention incidence across state-power strata for roughly comparable domestic conduct (Kosovo 1999, Iraq 2003, Libya 2011, Ukraine 2022).',
    'If selective, the cost is asymmetric along power and the true beneficiary set includes great powers beyond incumbents, so the coordination story covers a much harsher core for weaker states. If uniform, the shield is genuine reciprocal coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(shield_selectivity_by_power, empirical, 'Whether the shield is uniform or power-selective.').

omega_variable(
    coordination_extraction_balance,
    'Does the non-interference norm prevent more violence than it enables?',
    'Counterfactual comparison of intervention outcomes against non-intervention outcomes over matched cases, together with an estimate of the wars averted by the existence of a territorial settlement.',
    'If prevention dominates, the constraint sits nearer coordination and the cost is the price of order. If enabling dominates, it sits nearer pure extraction. The absolute reading holds that the question is inadmissible, which is itself a datum.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_balance, preference, 'Whether the norm''s order benefits outweigh its repression costs; the weighing is normative.').

omega_variable(
    westphalian_retrojection,
    'Is the absolute reading a faithful account of the 1648 settlement, or a later retrojection of 19th and 20th century sovereignty doctrine onto it?',
    'Historical-legal analysis of the treaties of Osnabruck and Munster and of the imperial constitution they left intact: the settlement preserved estates, imperial courts and layered jurisdiction rather than creating one sovereign per territory.',
    'If the reading is a retrojection, the founding-problem narrative is a later construction and the arrangement''s persistence is explained by the interests it serves now rather than by the problem it solved then. If it is faithful, the coordination account gains historical support.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(westphalian_retrojection, empirical, 'Whether the absolute reading describes 1648 or projects later doctrine onto it.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(westphalian_sovereignty__absolute_sovereignty, 1648, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(west_tr_t1648, westphalian_sovereignty__absolute_sovereignty, theater_ratio, 1648, 0.32).
narrative_ontology:measurement_basis(west_tr_t1648, projected).
narrative_ontology:measurement(west_tr_t1815, westphalian_sovereignty__absolute_sovereignty, theater_ratio, 1815, 0.36).
narrative_ontology:measurement_basis(west_tr_t1815, projected).
narrative_ontology:measurement(west_tr_t1919, westphalian_sovereignty__absolute_sovereignty, theater_ratio, 1919, 0.42).
narrative_ontology:measurement_basis(west_tr_t1919, projected).
narrative_ontology:measurement(west_tr_t1945, westphalian_sovereignty__absolute_sovereignty, theater_ratio, 1945, 0.44).
narrative_ontology:measurement_basis(west_tr_t1945, observed).
narrative_ontology:measurement(west_tr_t1990, westphalian_sovereignty__absolute_sovereignty, theater_ratio, 1990, 0.4).
narrative_ontology:measurement_basis(west_tr_t1990, observed).
narrative_ontology:measurement(west_tr_t2011, westphalian_sovereignty__absolute_sovereignty, theater_ratio, 2011, 0.52).
narrative_ontology:measurement_basis(west_tr_t2011, observed).
narrative_ontology:measurement(west_tr_t2024, westphalian_sovereignty__absolute_sovereignty, theater_ratio, 2024, 0.48).
narrative_ontology:measurement_basis(west_tr_t2024, observed).

% Extraction over time
narrative_ontology:measurement(west_be_t1648, westphalian_sovereignty__absolute_sovereignty, base_extractiveness, 1648, 0.6).
narrative_ontology:measurement_basis(west_be_t1648, projected).
narrative_ontology:measurement(west_be_t1815, westphalian_sovereignty__absolute_sovereignty, base_extractiveness, 1815, 0.56).
narrative_ontology:measurement_basis(west_be_t1815, projected).
narrative_ontology:measurement(west_be_t1919, westphalian_sovereignty__absolute_sovereignty, base_extractiveness, 1919, 0.52).
narrative_ontology:measurement_basis(west_be_t1919, projected).
narrative_ontology:measurement(west_be_t1945, westphalian_sovereignty__absolute_sovereignty, base_extractiveness, 1945, 0.46).
narrative_ontology:measurement_basis(west_be_t1945, observed).
narrative_ontology:measurement(west_be_t1990, westphalian_sovereignty__absolute_sovereignty, base_extractiveness, 1990, 0.49).
narrative_ontology:measurement_basis(west_be_t1990, observed).
narrative_ontology:measurement(west_be_t2011, westphalian_sovereignty__absolute_sovereignty, base_extractiveness, 2011, 0.44).
narrative_ontology:measurement_basis(west_be_t2011, observed).
narrative_ontology:measurement(west_be_t2024, westphalian_sovereignty__absolute_sovereignty, base_extractiveness, 2024, 0.52).
narrative_ontology:measurement_basis(west_be_t2024, observed).

% Suppression requirement over time
narrative_ontology:measurement(west_su_t1648, westphalian_sovereignty__absolute_sovereignty, suppression_requirement, 1648, 0.52).
narrative_ontology:measurement_basis(west_su_t1648, projected).
narrative_ontology:measurement(west_su_t1815, westphalian_sovereignty__absolute_sovereignty, suppression_requirement, 1815, 0.48).
narrative_ontology:measurement_basis(west_su_t1815, projected).
narrative_ontology:measurement(west_su_t1919, westphalian_sovereignty__absolute_sovereignty, suppression_requirement, 1919, 0.46).
narrative_ontology:measurement_basis(west_su_t1919, projected).
narrative_ontology:measurement(west_su_t1945, westphalian_sovereignty__absolute_sovereignty, suppression_requirement, 1945, 0.62).
narrative_ontology:measurement_basis(west_su_t1945, observed).
narrative_ontology:measurement(west_su_t1990, westphalian_sovereignty__absolute_sovereignty, suppression_requirement, 1990, 0.5).
narrative_ontology:measurement_basis(west_su_t1990, observed).
narrative_ontology:measurement(west_su_t2011, westphalian_sovereignty__absolute_sovereignty, suppression_requirement, 2011, 0.42).
narrative_ontology:measurement_basis(west_su_t2011, observed).
narrative_ontology:measurement(west_su_t2024, westphalian_sovereignty__absolute_sovereignty, suppression_requirement, 2024, 0.58).
narrative_ontology:measurement_basis(west_su_t2024, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(westphalian_sovereignty__absolute_sovereignty, enforcement_mechanism).
narrative_ontology:affects_constraint(westphalian_sovereignty__absolute_sovereignty, westphalian_sovereignty__conditional_sovereignty).
narrative_ontology:affects_constraint(westphalian_sovereignty__absolute_sovereignty, westphalian_sovereignty__graduated_sovereignty).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the westphalian_sovereignty kernel: absolute_sovereignty (this story), conditional_sovereignty and graduated_sovereignty are three readings of one commitment, not one constraint with a measurement parameter. All three share the same referent, the standing non-interference arrangement, and assess it by their own lights; their epsilon values differ because a reading is part of the identity of the constraint it emits. Per the epsilon-invariance principle each reading is authored as its own constraint, and the family is linked through affects_constraints so that contamination analysis can propagate between them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

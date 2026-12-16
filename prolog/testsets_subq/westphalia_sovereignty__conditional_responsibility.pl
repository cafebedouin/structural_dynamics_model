% ============================================================================
% CONSTRAINT STORY: westphalia_sovereignty__conditional_responsibility
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-10
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_westphalia_sovereignty__conditional_responsibility, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: westphalia_sovereignty__conditional_responsibility
 *   human_readable: Conditional Sovereignty: Responsibility to Protect and the Forfeiture of Territorial Inviolability
 *   domain: international_law/political_theory/state_systems
 *
 * SUMMARY:
 *   This story is the conditional_responsibility reading of the Westphalia
 *   sovereignty kernel: sovereignty is a revocable license held on condition
 *   that the state protect its population, and the international community
 *   holds a residual authority to act when it manifestly fails. The reading
 *   is codified in the 2005 World Summit Outcome (paras 138-139) and in
 *   successive Security Council resolutions, and it is contested by an
 *   absolute_non_intervention reading (categorical inviolability regardless
 *   of internal conduct) and a graded_sovereignty reading (authority as a
 *   scalar calibrated to state capacity). Per the epsilon-invariance
 *   principle it is authored as a clean single-epsilon constraint: the
 *   referent is the standing arrangement under contest - the
 *   conditional-authority regime as it operates - assessed by this reading's
 *   own lights, not against the intervention-free alternative. The claimed
 *   type is tangled rope: a genuine coordination function (assigning a
 *   responder to atrocity risk, standardizing when a sovereignty claim stops
 *   barring collective action) is carried by an enforcement structure whose
 *   authorizations are selective and whose costs fall on parties with no seat
 *   in the decision.
 *
 * KEY AGENTS:
 *   - permanent_five_members: agenda setter and adjudicative-authority holder (institutional/arbitrage) - administers the determination and is structurally exempt from it
 *   - intervening_coalition_states: operational beneficiary (organized/mobile) - conducts authorized intervention, gains standing and access
 *   - target_state_governments: primary target (organized/trapped) - sovereignty placed in question, no legal exit
 *   - atrocity_affected_populations: target and named beneficiary (powerless/trapped) - bears the atrocity and the intervention, holds no seat
 *   - humanitarian_governance_institutions: institutional beneficiary (institutional/mobile) - mandate and budget follow the norm's authority
 *   - accountability_tribunals: secondary enforcer (institutional/constrained) - converts findings into jurisdiction without force
 *   - neighboring_refugee_host_states: secondary target (organized/constrained) - absorbs the displacement
 *   - patronized_incumbent_regimes: shielded beneficiary (powerful/mobile) - immunity reinforced by patronage
 *   - civil_society_atrocity_warning_networks: excluded (moderate/constrained) - produces the warnings, holds no standing
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(westphalia_sovereignty__conditional_responsibility, 0.62).
domain_priors:suppression_score(westphalia_sovereignty__conditional_responsibility, 0.72).
domain_priors:theater_ratio(westphalia_sovereignty__conditional_responsibility, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(westphalia_sovereignty__conditional_responsibility, extractiveness, 0.62).
narrative_ontology:constraint_metric(westphalia_sovereignty__conditional_responsibility, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(westphalia_sovereignty__conditional_responsibility, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(westphalia_sovereignty__conditional_responsibility, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(westphalia_sovereignty__conditional_responsibility, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(westphalia_sovereignty__conditional_responsibility, tangled_rope).
narrative_ontology:human_readable(westphalia_sovereignty__conditional_responsibility, "Conditional Sovereignty: Responsibility to Protect and the Forfeiture of Territorial Inviolability").
narrative_ontology:topic_domain(westphalia_sovereignty__conditional_responsibility, "international_law/political_theory/state_systems").

domain_priors:requires_active_enforcement(westphalia_sovereignty__conditional_responsibility).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(westphalia_sovereignty__conditional_responsibility, '1ceba5ca-561b-4689-840d-bfa5710e0457').
narrative_ontology:cs_kernel_codification('1ceba5ca-561b-4689-840d-bfa5710e0457', formalized).
narrative_ontology:cs_authority_grounding('1ceba5ca-561b-4689-840d-bfa5710e0457', practice).
narrative_ontology:cs_interpretation_layer_present('1ceba5ca-561b-4689-840d-bfa5710e0457').
narrative_ontology:cs_reading_relation('1ceba5ca-561b-4689-840d-bfa5710e0457', westphalia_sovereignty__absolute_non_intervention, forecloses).
narrative_ontology:cs_reading_relation('1ceba5ca-561b-4689-840d-bfa5710e0457', westphalia_sovereignty__graded_sovereignty, coexists_with).
narrative_ontology:cs_axiom('1ceba5ca-561b-4689-840d-bfa5710e0457', foundational, sovereignty_contingent_on_protection_duty).
narrative_ontology:cs_axiom_status(sovereignty_contingent_on_protection_duty, holdable).
narrative_ontology:cs_axiom_grounding('1ceba5ca-561b-4689-840d-bfa5710e0457', sovereignty_contingent_on_protection_duty, deontological).
narrative_ontology:cs_axiom('1ceba5ca-561b-4689-840d-bfa5710e0457', foundational, international_community_residual_authority).
narrative_ontology:cs_axiom_status(international_community_residual_authority, holdable).
narrative_ontology:cs_axiom_grounding('1ceba5ca-561b-4689-840d-bfa5710e0457', international_community_residual_authority, conventional).
narrative_ontology:cs_axiom('1ceba5ca-561b-4689-840d-bfa5710e0457', secondary, regional_or_assembly_authorization_fallback).
narrative_ontology:cs_axiom_status(regional_or_assembly_authorization_fallback, overridden).
narrative_ontology:cs_axiom_grounding('1ceba5ca-561b-4689-840d-bfa5710e0457', regional_or_assembly_authorization_fallback, conventional).
narrative_ontology:cs_reference_frame('1ceba5ca-561b-4689-840d-bfa5710e0457', sovereignty_as_protective_trust).
narrative_ontology:cs_drift_state('1ceba5ca-561b-4689-840d-bfa5710e0457', contemporary_selective_enforcement, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('1ceba5ca-561b-4689-840d-bfa5710e0457', '').
narrative_ontology:cs_kernel_id(westphalia_sovereignty__conditional_responsibility, westphalia_sovereignty).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(westphalia_sovereignty__conditional_responsibility, intervening_coalition_states).
narrative_ontology:constraint_beneficiary(westphalia_sovereignty__conditional_responsibility, humanitarian_governance_institutions).
narrative_ontology:constraint_beneficiary(westphalia_sovereignty__conditional_responsibility, humanitarian_aid_organizations).
narrative_ontology:constraint_beneficiary(westphalia_sovereignty__conditional_responsibility, patronized_incumbent_regimes).
narrative_ontology:constraint_victim(westphalia_sovereignty__conditional_responsibility, target_state_governments).
narrative_ontology:constraint_victim(westphalia_sovereignty__conditional_responsibility, atrocity_affected_populations).
narrative_ontology:constraint_victim(westphalia_sovereignty__conditional_responsibility, neighboring_refugee_host_states).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(westphalia_sovereignty__conditional_responsibility, permanent_five_members).
narrative_ontology:constraint_beneficiary(westphalia_sovereignty__conditional_responsibility, atrocity_affected_populations).
narrative_ontology:constraint_vindicates(westphalia_sovereignty__conditional_responsibility, responsibility_to_protect_norm).
narrative_ontology:constraint_vindicates(westphalia_sovereignty__conditional_responsibility, conditional_sovereignty_doctrine).
narrative_ontology:constraint_vindicates(westphalia_sovereignty__conditional_responsibility, crimes_against_humanity_prohibition).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the veto over any binding determination that a state has failed to protect its population. They decide whether a situation becomes a Chapter VII matter, and they are structurally exempt from the mechanism they administer: no member has ever faced a sovereignty-forfeiture proceeding. They collect adjudicative authority over the norm and are shielded by it, and they can leave any particular crisis untouched at no cost to themselves.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__conditional_responsibility, permanent_five_members, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(westphalia_sovereignty__conditional_responsibility, permanent_five_members, beneficiary).

% Contribute the aircraft, troops, and command structure that carry out an authorized intervention, typically in a theater where they also hold strategic interests. They gain basing access, operational experience, and standing in the governance of the post-intervention territory, and they can disengage when domestic support falls. Their publics bear the casualties and the fiscal cost; the coalition's political leadership bears the accountability if the intervention goes badly.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__conditional_responsibility, intervening_coalition_states, beneficiary,
    organized, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(westphalia_sovereignty__conditional_responsibility, intervening_coalition_states, agenda_setter).

% The state whose population is at risk. Its territorial inviolability is the thing placed in question by the determination, and it has no legal exit once the Council adopts a binding resolution: no appeal, and no adjudicative forum in which it can contest the factual finding. It may cooperate and retain some standing, be coerced, or collapse. Its sovereignty is revoked conditionally in fact, but rarely in form.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__conditional_responsibility, target_state_governments, payer,
    organized, immediate, trapped, national).

% The people the norm names. They have no seat in the determination, no standing to petition the body that decides, and no exit from the territory. They receive whatever protection the intervention actually delivers, and they bear the bombardment, displacement, and post-intervention insecurity that accompany it. Their reports reach the Council through the Special Advisers and humanitarian agencies, filtered through other agents' narratives.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__conditional_responsibility, atrocity_affected_populations, payer,
    powerless, immediate, trapped, local).
narrative_ontology:stakeholder_secondary_role(westphalia_sovereignty__conditional_responsibility, atrocity_affected_populations, beneficiary).

% The Secretariat offices, R2P focal points, OCHA, and the Special Advisers who produce the assessments, convene the debates, and staff the atrocity-prevention machinery. Their mandate, budget, and institutional standing grow with the norm's authority, and they lose standing when the norm is dismissed as empty rhetoric. They can relocate their programmatic activity but cannot exit the institutional system that houses them.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__conditional_responsibility, humanitarian_governance_institutions, beneficiary,
    institutional, generational, mobile, global).

% Deliver relief in the areas the norm makes visible. Access, donor funding, and staff security typically follow the attention the norm generates; they depend on the same authorization machinery for access while being exposed to the violence it does not stop. They can withdraw, but withdrawal abandons the population that is their stated purpose.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__conditional_responsibility, humanitarian_aid_organizations, beneficiary,
    organized, biographical, constrained, regional).

% The ICC's Office of the Prosecutor, commissions of inquiry, and the ad hoc tribunals that convert the norm's factual findings into legal process. They depend on state cooperation for arrests and evidence, so their effectiveness is bounded by the same Council politics that bound the use of force, and they can proceed where military action is vetoed. They do not collect from the arrangement's coercive transfers, but they convert its authority into jurisdiction.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__conditional_responsibility, accountability_tribunals, agenda_setter,
    institutional, generational, constrained, global).

% Absorb the displacement that comes before, during, and after an intervention. They bear the fiscal and political costs of hosting, receive inadequate international support, and have little voice in the decision that produces the flows. Their exit is to close borders, which is itself costly and often condemned.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__conditional_responsibility, neighboring_refugee_host_states, payer,
    organized, biographical, constrained, regional).

% Governments facing credible atrocity allegations against their own populations while a patron on the Council shields them. The norm's nominal universality does not reach them: the conditional authority that would revoke their immunity is suspended in their case. They collect the practical benefit of selectivity, relying on their patron's arbitrage rather than on their own conduct.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__conditional_responsibility, patronized_incumbent_regimes, beneficiary,
    powerful, biographical, mobile, national).

% Genocide-prevention organizations, field documentation networks, and diaspora groups that produce the earliest warnings. They have no vote and no standing to trigger a determination, and they depend on the Special Advisers and member states to carry their findings into the room. They would object that the mechanism responds to the severity of evidence only when a patron permits it, and they are mostly absent from the consultations where the decision is made.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__conditional_responsibility, civil_society_atrocity_warning_networks, excluded,
    moderate, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(westphalia_sovereignty__conditional_responsibility, permanent_five_members).
narrative_ontology:fixing_cost_class(westphalia_sovereignty__conditional_responsibility, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Assigns a responder for mass-atrocity risk so that a protective response is not everyone's job and therefore no one's; standardizes when a sovereignty claim stops barring collective action; and chains military, diplomatic, and judicial instruments under a single authorization. Solves a real collective-action problem: the protection of populations is a public good that no single state has an incentive to supply and every state has an incentive to free-ride on.
% TRANSFER_FUNCTION: Moves adjudicative authority from the target state to the Security Council and its subsidiary bodies; moves coercive means from the intervening coalition into the target territory; moves the protective duty from the state to the international community as a residual responsibility. Materially it moves troops, aircraft, sanctions, and reconstruction funds from contributor and donor states into the intervention and the follow-on governance mission, and it moves people out of the territory as refugees.
% ABSENT_VOICES: The populations under atrocity regimes appear only through reports, never as seats with standing in the determination; the target state's own diplomats are excluded from the consultations in which the determination is made; the General Assembly majority and the Non-Aligned Movement, which object to the P5 veto filter, are excluded from the operative decision; rival regional organizations are excluded by the Council's primacy. They are outside the room, or represented inside it by another seat's narrative.
% DISAPPEARANCE_RATIONALE: If the reading vanished overnight, the atrocity-prevention machinery (Special Advisers, focal points, ICC referrals grounded in the doctrine), the interpretive basis for Chapter VII civilian-protection mandates, and the legitimacy frame for coalitions would lose their doctrinal foundation. Target governments under credible allegation would regain an unqualified inviolability shield, coalitions would fall back on naked strategic justification, and the Charter's collective-security architecture would be reinterpreted around a strictly state-centric reading. The P5 would retain the veto but lose the adjudicative license it currently carries.
% FOUNDING_PROBLEM: The post-Cold War gap between the sovereignty shield and mass atrocities: Bosnia, Rwanda, and Kosovo showed that a state's immunity could be claimed by those killing their own population, and that no authority was assigned the response. The arrangement was built to assign that responsibility (ICISS 2001; World Summit Outcome 2005 paras 138-139; Security Council Resolution 1674).
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the intervening-coalition beneficiary set by: the ICISS commissioners (only some of whom are interventionist states), the UN Secretary-General's Special Advisers on the Responsibility to Protect, the Genocide Network and atrocity-prevention NGOs, and the ICC Office of the Prosecutor. It is also attested by critics who are outside the beneficiary set but reject this reading's solution: Brazil's 'responsibility while protecting' note (2011), the Russian, Chinese, Indian, and South African selectivity arguments, the UK Foreign Affairs Committee's report on Libya, and the post-2011 Libyan authorities. No single corroborator attests that the arrangement solves the problem; the corroboration is that the problem is live, which is exactly what founding_problem_status asserts.
narrative_ontology:disappearance_verdict(westphalia_sovereignty__conditional_responsibility, world_rearranges).
narrative_ontology:founding_problem_status(westphalia_sovereignty__conditional_responsibility, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(westphalia_sovereignty__conditional_responsibility, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(westphalia_sovereignty__conditional_responsibility, 'none', 1).
narrative_ontology:epsilon_provenance(westphalia_sovereignty__conditional_responsibility, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(westphalia_sovereignty__conditional_responsibility_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(westphalia_sovereignty__conditional_responsibility, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(westphalia_sovereignty__conditional_responsibility_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is substantial (0.62) rather than near-zero because the coercive operation is decoupled from the severity of the triggering conduct: comparable evidence produced a Chapter VII mandate in Libya and a veto in Syria, and the states most exposed to the mechanism are those without a Council patron. Suppression (0.72) exceeds extractiveness because once a determination is made the target has no appeal, no adjudicative forum, and no legal exit - Chapter VII is binding - and because the authorization gate is itself a suppressive structure for the populations waiting on it. Theater (0.55) is high: the declaratory, reporting, and summit machinery grew much faster than the operational response, and in veto-locked cases the norm's performance consists largely of statements substituting for action. Accessibility collapse (0.55) is middling: for the target state alternatives close completely at activation, while for the international community the non-intervention alternative remains permanently available - which is exactly what the selectivity record shows. Resistance (0.60) is substantial from both directions: sovereignty-protective states and post-Libya publics resist activation, and target governments resist the determination. The receipt of the arrangement's authority is recorded as accruing to permanent_five_members: no intervention occurs without them and none can occur against them. The measurement series share one six-point grid (2001-2026) so every metric is authored at every examined time point; theater rises monotonically while suppression rises and then plateaus after 2011, which is the veto-paralysis signature.
 *
 * PERSPECTIVAL GAP:
 *   From the Council seat the arrangement is a coordination norm it administers, with the veto defended as a stability device keeping great-power conflict out of the authorization. From the target state's seat the same structure is a revocable license: the factual finding is made by the body that also decides whether to act, and there is no forum in which the state can contest it. From the affected population's seat both descriptions miss the experience - the arrangement is the difference between being killed by one's own government and being displaced or killed in an intervention - and they hold no seat under either description. The engine computes these divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the intervening coalitions (basing, operational standing, post-intervention governance), the humanitarian governance institutions (mandate and budget follow the norm's authority), the aid organizations (access and donor attention), and the patronized incumbent regimes shielded from the mechanism. Victims: the target state governments (forfeiture with no exit), the atrocity-affected populations (trapped, powerless, bearing both the atrocity and the intervention), and the refugee host states (they absorb the displacement and have no voice in producing it). The P5 are agenda setters who also collect the arrangement's authority, which is why they are not in the victim set despite being able to enter an intervention. One directionality override is authored: the powerless atom is set to d=0.6 rather than the derived near-full-target value, because the affected population is both the norm's named beneficiary and its object - in the cases where protection is real (Kenya mediation, Cote d'Ivoire, early South Sudan) the benefit is real, and in the contested cases (Libya) the harm is real. Full-target would deny the protection; full-beneficiary would deny the harm.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading's mandate has not outlived its function: mass atrocities continue in Myanmar, Sudan, Ukraine, and Gaza, so the founding problem is live and the arrangement is not a mandatrophic residue overall. But its authorization layer behaves mandatrophically during veto-locked crises - the machinery of reports, briefings, and presidential statements persists while the protective function atrophies, maintained by the institutions that would lose standing if it were declared dead. The classification as tangled rope rather than piton turns on the presence of concentrated beneficiaries that actively maintain the structure: the P5's adjudicative authority and the coalitions' operational gains are real returns sustaining the arrangement independent of its protective output. If those returns were absent and only rhetoric remained, the story would be a piton; the fact that interventions still occur and still accrue to identifiable seats is what keeps it a hybrid. The same analysis distinguishes it from a pure rope: a rope would not need a veto, a standing exemption for its administrators, and a target set selected by patronage.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between the readings of the westphalia_sovereignty kernel actually located - in the locus of adjudicative authority, in the trigger for conditionality, or in the remedy?',
    'Structural comparison of the three readings'' cs_structure blocks: authority_grounding, the trigger axiom (conduct-based failure vs capacity deficit vs no trigger), and the remedy each authorizes. If the readings share a trigger but differ on authority, the kernel''s real axis is adjudication rather than conditionality.',
    'If the axis is adjudication, this reading is a variant of graded_sovereignty with a different trigger, and the family''s epsilon differences should be re-attributed to who decides rather than to what is decided.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates the kernel disagreement among the three sovereignty readings.').

omega_variable(
    sibling_reading_structural_delta,
    'What would change structurally if this constraint were the absolute_non_intervention or the graded_sovereignty reading instead?',
    'Author the sibling readings as separate stories and diff the compiled structural facts: victim set (populations under atrocity regimes appear in this reading and in graded_sovereignty but not in absolute_non_intervention), adjudicative authority (international community here, none there, capacity-ranking in graded), and the P5''s seat (agenda setter here, agenda setter under a different justification in graded, absent as adjudicator under absolute).',
    'Documents that the three readings share a kernel but not a victim set or an authority structure, which is why they are three constraints and not one constraint with an observer parameter.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'The structural delta between this reading and its siblings.').

omega_variable(
    selectivity_by_patronage,
    'Is the activation of the mechanism predicted by the severity of the atrocities or by the absence of a great-power patron?',
    'Comparative data on Council referrals and Chapter VII authorizations (Libya 2011, Cote d''Ivoire 2011, Syria 2011-2026, Myanmar 2017-2026, Sudan 2023-2026, Ukraine 2022) coded by atrocity severity and by patron alignment. If patron alignment outpredicts severity, selectivity is structural rather than a matter of political will.',
    'If patronage dominates, the coordination share of the constraint is small and the effective extraction from unprotected states is much higher than the base measure, strengthening a reclassification toward pure extraction. If severity dominates with patron noise, the tangled-rope reading holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(selectivity_by_patronage, empirical, 'Whether enforcement tracks atrocity severity or patron alignment.').

omega_variable(
    intervention_outcome_counterfactual,
    'Do authorized interventions improve protection for the affected population on average, or do they trade one set of harms for another?',
    'Comparative case analysis with explicit counterfactuals: Libya 2011 (Benghazi protected; post-intervention order collapsed), Cote d''Ivoire 2011, Kosovo 1999, and the non-interventions (Rwanda 1994, Syria). Requires a defensible baseline, which is itself contested.',
    'If interventions are net protective, the affected population sits nearer the beneficiary end and the extraction concentrates in the target government and the coalitions. If not, the population is a genuine target and the coordination story is substantially cover.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(intervention_outcome_counterfactual, empirical, 'Whether the protected population is actually protected.').

omega_variable(
    protection_vs_regime_change_boundary,
    'Does the reading authorize protection only, or does it include the removal of the offending government?',
    'Read the mandate language of adopted resolutions against their operational effect (Resolution 1973''s no-fly zone and civilian-protection mandate vs the resulting regime change in Libya) and against the Council''s subsequent statements. The boundary is observable in whether ground forces and targeting support regime removal.',
    'If the mandate includes regime change, the target government''s loss is an end rather than a means and the reading''s coordination share shrinks. If it is protection only, the target government''s forfeiture is conditional and reversible and the reading sits closer to genuine coordination with a coercive enforcement arm.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(protection_vs_regime_change_boundary, conceptual, 'Whether the authorized remedy is protection or regime change.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(westphalia_sovereignty__conditional_responsibility, 0, 25).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(west_tr_t0, westphalia_sovereignty__conditional_responsibility, theater_ratio, 0, 0.18).
narrative_ontology:measurement(west_tr_t5, westphalia_sovereignty__conditional_responsibility, theater_ratio, 5, 0.3).
narrative_ontology:measurement(west_tr_t10, westphalia_sovereignty__conditional_responsibility, theater_ratio, 10, 0.4).
narrative_ontology:measurement(west_tr_t15, westphalia_sovereignty__conditional_responsibility, theater_ratio, 15, 0.49).
narrative_ontology:measurement(west_tr_t20, westphalia_sovereignty__conditional_responsibility, theater_ratio, 20, 0.54).
narrative_ontology:measurement(west_tr_t25, westphalia_sovereignty__conditional_responsibility, theater_ratio, 25, 0.55).

% Extraction over time
narrative_ontology:measurement(west_be_t0, westphalia_sovereignty__conditional_responsibility, base_extractiveness, 0, 0.36).
narrative_ontology:measurement(west_be_t5, westphalia_sovereignty__conditional_responsibility, base_extractiveness, 5, 0.44).
narrative_ontology:measurement(west_be_t10, westphalia_sovereignty__conditional_responsibility, base_extractiveness, 10, 0.55).
narrative_ontology:measurement(west_be_t15, westphalia_sovereignty__conditional_responsibility, base_extractiveness, 15, 0.59).
narrative_ontology:measurement(west_be_t20, westphalia_sovereignty__conditional_responsibility, base_extractiveness, 20, 0.62).
narrative_ontology:measurement(west_be_t25, westphalia_sovereignty__conditional_responsibility, base_extractiveness, 25, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(west_su_t0, westphalia_sovereignty__conditional_responsibility, suppression_requirement, 0, 0.26).
narrative_ontology:measurement(west_su_t5, westphalia_sovereignty__conditional_responsibility, suppression_requirement, 5, 0.44).
narrative_ontology:measurement(west_su_t10, westphalia_sovereignty__conditional_responsibility, suppression_requirement, 10, 0.62).
narrative_ontology:measurement(west_su_t15, westphalia_sovereignty__conditional_responsibility, suppression_requirement, 15, 0.66).
narrative_ontology:measurement(west_su_t20, westphalia_sovereignty__conditional_responsibility, suppression_requirement, 20, 0.69).
narrative_ontology:measurement(west_su_t25, westphalia_sovereignty__conditional_responsibility, suppression_requirement, 25, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(westphalia_sovereignty__conditional_responsibility, enforcement_mechanism).
narrative_ontology:affects_constraint(westphalia_sovereignty__conditional_responsibility, westphalia_sovereignty__absolute_non_intervention).
narrative_ontology:affects_constraint(westphalia_sovereignty__conditional_responsibility, westphalia_sovereignty__graded_sovereignty).

% DUAL FORMULATION NOTE:
% Family decomposition of the Westphalia sovereignty kernel. absolute_non_intervention reads sovereignty as categorical inviolability regardless of internal conduct; conditional_responsibility reads it as forfeitable on protection failure; graded_sovereignty reads it as scalar capacity. Each reading instantiates a different epsilon: absolute_non_intervention authors epsilon against external interference (near-zero when no interference occurs), conditional_responsibility authors epsilon against the population under a sovereignty shield that failed to protect it (high), graded_sovereignty authors epsilon against the nominal-sovereignty state whose authority is discounted by capacity. They are linked because each is cited as evidence in disputes over the others: the practice recorded under the conditional reading is the empirical material for both the absolute reading (as warning) and the graded reading (as capacity finding).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(westphalia_sovereignty__conditional_responsibility, powerless, 0.6).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

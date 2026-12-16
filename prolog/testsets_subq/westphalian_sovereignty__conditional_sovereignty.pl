% ============================================================================
% CONSTRAINT STORY: westphalian_sovereignty__conditional_sovereignty
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_westphalian_sovereignty__conditional_sovereignty, []).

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
 *   constraint_id: westphalian_sovereignty__conditional_sovereignty
 *   human_readable: Conditional Sovereignty: Responsibility to Protect as Intervention Trigger
 *   domain: international_law/political_philosophy/global_governance
 *
 * SUMMARY:
 *   Conditional sovereignty is the reading of the Westphalian kernel
 *   according to which a state's right to non-interference is contingent on
 *   discharging a responsibility to protect its population, so that
 *   systematic human rights violations trigger legitimate external
 *   intervention. The kernel is contested: absolute sovereignty denies that
 *   any external condition applies, and graduated sovereignty makes the
 *   condition a matter of capacity and legitimacy rather than a threshold.
 *   This story models the conditional reading only. Structurally the
 *   arrangement coordinates a real protection problem while concentrating the
 *   authority to define and enforce the condition in the Security Council's
 *   permanent members, who are exempt from it; application is selective, and
 *   costs fall on target states and on the populations living where
 *   intervention does or does not occur.
 *
 * KEY AGENTS:
 *   - security_council_p5: agenda setter and exempt beneficiary (institutional/arbitrage) - sets the threshold, authorizes or blocks, never subject to it
 *   - intervening_coalition_states: enforcer and secondary beneficiary (institutional/mobile) - carries out the operation and gains strategic position
 *   - intervention_advocates: beneficiary (organized/mobile) - gains standing and influence as the norm institutionalizes
 *   - populations_facing_atrocity: claimed beneficiary (powerless/trapped) - protected only when the machinery happens to reach them
 *   - target_state_governments: primary target (moderate/trapped) - bears the condition's enforcement
 *   - intervened_populations: target (powerless/trapped) - bears the war and its aftermath
 *   - non_p5_sovereign_states: standing target class (moderate/constrained) - conditional jurisdiction without exemption
 *   - atrocity_victims_in_immune_states: excluded voice (powerless/trapped) - named by the norm, unreachable through it
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(westphalian_sovereignty__conditional_sovereignty, 0.42).
domain_priors:suppression_score(westphalian_sovereignty__conditional_sovereignty, 0.52).
domain_priors:theater_ratio(westphalian_sovereignty__conditional_sovereignty, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(westphalian_sovereignty__conditional_sovereignty, extractiveness, 0.42).
narrative_ontology:constraint_metric(westphalian_sovereignty__conditional_sovereignty, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(westphalian_sovereignty__conditional_sovereignty, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(westphalian_sovereignty__conditional_sovereignty, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(westphalian_sovereignty__conditional_sovereignty, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(westphalian_sovereignty__conditional_sovereignty, tangled_rope).
narrative_ontology:human_readable(westphalian_sovereignty__conditional_sovereignty, "Conditional Sovereignty: Responsibility to Protect as Intervention Trigger").
narrative_ontology:topic_domain(westphalian_sovereignty__conditional_sovereignty, "international_law/political_philosophy/global_governance").

domain_priors:requires_active_enforcement(westphalian_sovereignty__conditional_sovereignty).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(westphalian_sovereignty__conditional_sovereignty, 'fc08bb9d-15fd-4e46-9063-7ec9837bb466').
narrative_ontology:cs_kernel_codification('fc08bb9d-15fd-4e46-9063-7ec9837bb466', fixed_text).
narrative_ontology:cs_authority_grounding('fc08bb9d-15fd-4e46-9063-7ec9837bb466', extraction).
narrative_ontology:cs_interpretation_layer_present('fc08bb9d-15fd-4e46-9063-7ec9837bb466').
narrative_ontology:cs_reading_relation('fc08bb9d-15fd-4e46-9063-7ec9837bb466', westphalian_sovereignty__absolute_sovereignty, forecloses).
narrative_ontology:cs_reading_relation('fc08bb9d-15fd-4e46-9063-7ec9837bb466', westphalian_sovereignty__graduated_sovereignty, influences).
narrative_ontology:cs_axiom('fc08bb9d-15fd-4e46-9063-7ec9837bb466', foundational, sovereignty_conditional_on_protection_duty).
narrative_ontology:cs_axiom_status(sovereignty_conditional_on_protection_duty, holdable).
narrative_ontology:cs_axiom_grounding('fc08bb9d-15fd-4e46-9063-7ec9837bb466', sovereignty_conditional_on_protection_duty, deontological).
narrative_ontology:cs_axiom('fc08bb9d-15fd-4e46-9063-7ec9837bb466', foundational, collective_authorization_conditions_intervention).
narrative_ontology:cs_axiom_status(collective_authorization_conditions_intervention, holdable).
narrative_ontology:cs_axiom_grounding('fc08bb9d-15fd-4e46-9063-7ec9837bb466', collective_authorization_conditions_intervention, conventional).
narrative_ontology:cs_axiom('fc08bb9d-15fd-4e46-9063-7ec9837bb466', secondary, external_intervention_improves_protection).
narrative_ontology:cs_axiom_status(external_intervention_improves_protection, holdable).
narrative_ontology:cs_axiom_grounding('fc08bb9d-15fd-4e46-9063-7ec9837bb466', external_intervention_improves_protection, empirically_contingent).
narrative_ontology:cs_reference_frame('fc08bb9d-15fd-4e46-9063-7ec9837bb466', sovereignty_as_responsibility).
narrative_ontology:cs_drift_state('fc08bb9d-15fd-4e46-9063-7ec9837bb466', post_libya_contemporary, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('fc08bb9d-15fd-4e46-9063-7ec9837bb466', '').
narrative_ontology:cs_kernel_id(westphalian_sovereignty__conditional_sovereignty, westphalian_sovereignty).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(westphalian_sovereignty__conditional_sovereignty, intervention_advocates).
narrative_ontology:constraint_beneficiary(westphalian_sovereignty__conditional_sovereignty, populations_facing_atrocity).
narrative_ontology:constraint_beneficiary(westphalian_sovereignty__conditional_sovereignty, intervening_coalition_states).
narrative_ontology:constraint_beneficiary(westphalian_sovereignty__conditional_sovereignty, security_council_p5).
narrative_ontology:constraint_victim(westphalian_sovereignty__conditional_sovereignty, target_state_governments).
narrative_ontology:constraint_victim(westphalian_sovereignty__conditional_sovereignty, intervened_populations).
narrative_ontology:constraint_victim(westphalian_sovereignty__conditional_sovereignty, non_p5_sovereign_states).
narrative_ontology:constraint_vindicates(westphalian_sovereignty__conditional_sovereignty, chapter_vii_primacy_over_domestic_jurisdiction).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the sole authority to authorize enforcement and to decide when a state has failed its protection duties; each permanent member can block action against itself or its clients while staying exempt from the condition it applies to others. The five disagree sharply over particular cases (Russia and China blocked Syria; the US, UK and France promoted Libya), but the gate and the exemption are common property.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__conditional_sovereignty, security_council_p5, agenda_setter,
    institutional, generational, arbitrage, global).

% Once authorized, conducts the military operation (NATO in Kosovo and Libya, regional coalitions elsewhere), shapes the post-intervention order, and gains strategic position, basing access, and influence over reconstruction. It absorbs operational costs and political risk, but it is never the object of the condition it enforces.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__conditional_sovereignty, intervening_coalition_states, agenda_setter,
    institutional, biographical, mobile, global).
narrative_ontology:stakeholder_secondary_role(westphalian_sovereignty__conditional_sovereignty, intervening_coalition_states, beneficiary).

% Human rights organizations, R2P proponents, scholars, and norm entrepreneurs who invoke the doctrine, staff the atrocity-prevention machinery, and gain standing, funding, and influence as it institutionalizes. Their advocacy is morally motivated and materially rewarded at once; they almost never decide whether an intervention happens.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__conditional_sovereignty, intervention_advocates, beneficiary,
    organized, generational, mobile, global).

% Civilians under threat from their own government or armed groups. The norm names them as its reason for existing and protects them when an operation actually reaches them (Benghazi in 2011, Kosovo Albanians in 1999); they have no voice in the decision and no exit from the place where it lands.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__conditional_sovereignty, populations_facing_atrocity, beneficiary,
    powerless, immediate, trapped, local).

% States whose conduct is judged against the protection standard. They face sanctions, referral, no-fly zones, or armed intervention, and their sovereignty claim stops being a bar once the threshold is adjudicated against them. Their officials lose authority and sometimes the state is remade; they cannot appeal to the exempt members.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__conditional_sovereignty, target_state_governments, payer,
    moderate, biographical, trapped, national).

% People living where intervention happens. They bear destroyed infrastructure, factional war, and the disorder that follows the removal of authority (Libya after 2011). They are counted both as the reason for the operation and among its casualties, with no exit from the aftermath.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__conditional_sovereignty, intervened_populations, payer,
    powerless, biographical, trapped, local).

% Every state outside the permanent five. Their domestic jurisdiction is in principle open to scrutiny and their sovereignty claim is conditional, while the condition never reaches the exempt members. They must justify themselves in the norm's language; many push back through assemblies and coalitions, but none can change the gate.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__conditional_sovereignty, non_p5_sovereign_states, payer,
    moderate, generational, constrained, global).

% Populations being harmed in states shielded by great-power alignment or by the veto (Syria after 2012-13, Darfur at points, the Rohingya, and others). The doctrine names them but cannot reach them; they would object that the condition is applied by alignment rather than by conduct, but they are not in the room where the decision is made.
narrative_ontology:constraint_stakeholder(westphalian_sovereignty__conditional_sovereignty, atrocity_victims_in_immune_states, excluded,
    powerless, immediate, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(westphalian_sovereignty__conditional_sovereignty, security_council_p5).
narrative_ontology:fixing_cost_class(westphalian_sovereignty__conditional_sovereignty, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared standard that a state's internal conduct is a matter of international concern, assigns residual responsibility for protecting populations when the state itself is the perpetrator, and gives would-be protectors a common justification language and a single gate through which collective action is organized.
% TRANSFER_FUNCTION: Moves decision authority over a state's domestic conduct from that state to the Security Council and to intervening coalitions; moves military and political resources into targeted states; moves standing and influence to intervention advocates and to the authorizing powers.
% ABSENT_VOICES: People under atrocity in states shielded by great-power alignment or the veto, and the states outside the P5 that bear the condition without the exemption. They would argue that application tracks alignment rather than conduct; they are absent because authorization is decided by the five, and the norm's machinery has no seat for the unprotected.
% DISAPPEARANCE_RATIONALE: If the condition vanished overnight, the Council's intervention machinery, the atrocity-prevention offices, the legal doctrines of human rights exceptions to domestic jurisdiction, and the strategic calculations of interveners would all have to reorganize. Interventions would not disappear, since power politics would still drive them, but they would lose the common justification and the gate, and states would regain an unqualified jurisdictional shield. The named claimants, payers, and beneficiaries are all arranged around it.
% FOUNDING_PROBLEM: State sovereignty sheltered governments that killed, starved, or displaced their own populations, and no authority existed to allocate responsibility for protection when the perpetrator was the state itself.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the beneficiary set by UN atrocity documentation (Syria, Sudan, Myanmar, Ukraine) and by the populations in target and immune states; critics outside the beneficiaries (Russia, China, the Non-Aligned Movement, sovereignty-first international lawyers, post-colonial scholars) corroborate that atrocities continue while disputing that this arrangement protects rather than selects. The P5 members' own statements are not corroboration, since several of them are the shield.
narrative_ontology:disappearance_verdict(westphalian_sovereignty__conditional_sovereignty, world_rearranges).
narrative_ontology:founding_problem_status(westphalian_sovereignty__conditional_sovereignty, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(westphalian_sovereignty__conditional_sovereignty, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(westphalian_sovereignty__conditional_sovereignty, 'none', 1).
narrative_ontology:epsilon_provenance(westphalian_sovereignty__conditional_sovereignty, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(westphalian_sovereignty__conditional_sovereignty_tests).
:- end_tests(westphalian_sovereignty__conditional_sovereignty_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.42) is moderate: the condition is real and can extinguish a government's authority, but its incidence is episodic and much of the norm operates as justification pressure rather than material transfer. Suppression (0.52) is moderate: the norm closes the domestic-jurisdiction defense and is backed by sanctions and force, yet it cannot suppress the sovereignty-first counter-norm, which remains politically powerful. Theater ratio (0.48) is near half: the declaratory machinery (summit paragraphs, annual reports, special advisers, Council debates) is continuous while protective operations are rare, though the discursive work is itself partly functional. Accessibility collapse (0.35) is low: rival readings of the kernel stay fully available and rejecting conditionality is not foreclosed. Resistance (0.60) is high from target states, sovereignty-first states, and even protection advocates who object to selectivity. Both tracked metrics are authored at every point of one shared time grid; the extractiveness dip at t=18 models post-Libya retrenchment and the later rise models institutionalization of the doctrine's machinery.
 *
 * PERSPECTIVAL GAP:
 *   From the P5 seat the arrangement is a discretionary authority that costs nothing and is shared with rivals; from an intervening coalition's seat it is a costly but strategically and reputationally productive tool; from a target state's seat it is a coercive override with no appeal; from an at-risk population's seat it is protection that arrives selectively or not at all; from the excluded victims' seat it is a promise made in their name but not to them. Equal nominal statehood does not equalize these positions: the P5 hold arbitrage, target states are trapped, and non-P5 states are constrained.
 *
 * DIRECTIONALITY LOGIC:
 *   The constraint subsidizes the P5 (exemption and threshold authority), intervening coalitions (strategic position), advocates (standing), and at-risk populations (protection when it happens); these sit toward the beneficiary end. It targets target-state governments (authority terminated), intervened populations (war costs), and non-P5 states (conditional jurisdiction without exemption); these sit toward the target end. Exit modulates the rest: P5 arbitrage keeps that seat nearest the beneficiary end, trapped target seats sit nearest the target end, and mobile advocates stay beneficiary-side even though they hold no coercive authority.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is live - atrocities persist - so this is not an atrophied mandate. But there is a capture pattern: the machinery's formal function is protection while its operations track alignment, and the gap between the declared status of the founding problem and what the arrangement delivers is exactly what the claim/metric divergence measures. Calling the reading pure coordination would mislabel as a mutual-benefit institution what is also a discretionary authority; calling it pure extraction would ignore protection that has actually occurred and the genuine standard states must now answer to. The hybrid claim is what the structure supports, and the receipt surface (gains to the Council's exempt members, fixing cost prohibitive) records that the hybrid leans extractive.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest_westphalian_sovereignty,
    'Which reading of westphalian sovereignty governs: this conditional reading (protection failure triggers intervention), the absolute reading (unconditional authority, interference categorically illegitimate), or the graduated reading (sovereignty as a capacity-scaled spectrum)?',
    'Compare state practice and opinio juris across cases: whether intervention is treated as legitimate only on failure of protection, on any failure whatsoever, or proportionally to capacity and legitimacy; judicial and General Assembly statements adjudicate among them.',
    'Each reading yields a different victim set, a different authority to adjudicate the threshold, and a different epsilon. Under the absolute reading nothing external is authorized; under the graduated reading the condition is distributed by capacity rather than triggered.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest_westphalian_sovereignty, conceptual, 'This story instantiates the conditional reading of the westphalian sovereignty kernel; siblings are absolute_sovereignty and graduated_sovereignty, and the disagreement is located at the adjudication authority and the conditionality of sovereignty.').

omega_variable(
    protection_coordination_or_great_power_discretion,
    'Is the protection norm a genuine coordination function, or a justification that lets the powerful choose targets?',
    'Test whether authorization and intervention rates are predicted by severity of atrocities or by the target''s alignment with the P5; if alignment predicts and severity does not, the coordination story is substantially cover.',
    'If cover dominates, the claimed hybrid structure is extraction with a normative veneer, and the victim set expands to include populations the norm declines to protect.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(protection_coordination_or_great_power_discretion, empirical, 'Whether the shared protection standard actually coordinates or merely legitimizes.').

omega_variable(
    intervention_net_protection_effect,
    'Does externally enforced protection improve outcomes for the populations it names, on net, across cases?',
    'Comparative case evidence from Kosovo, Sierra Leone, Cote d''Ivoire, and Libya against non-intervention cases (Syria, Darfur), measured on civilian mortality, displacement, and post-intervention political order.',
    'If net protection is positive, part of the measured extraction is the price of a real coordination good and the at-risk population seat is genuinely beneficiary; if negative, that seat is nominal and the extraction dominates.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(intervention_net_protection_effect, empirical, 'Whether intervention protects the populations it invokes.').

omega_variable(
    gain_capture_attribution,
    'Do the gains of conditionality accrue to the P5 as a body, to the intervening coalition, or diffusely to advocates and protected populations?',
    'Trace who gains in each case: veto-holders who block, coalitions that intervene, advocates who gain standing. If no seat is a consistent gainer, receipt is diffuse.',
    'Determines whether the receipt surface names a capturer. A captured constraint is read as extraction; a diffuse receipt with prohibitive fixing cost is read differently again.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gain_capture_attribution, conceptual, 'Where the extraction actually lands.').

omega_variable(
    cs_authority_grounding_framing,
    'Is the authority structure''s legitimacy best read as extraction through the Council hierarchy, or as a distributed interpretive field among states, courts, and scholars?',
    'Observe which actors'' interpretations actually determine outcomes in contested cases: if the Council gate is decisive, extraction; if competing interpreters determine legitimacy, distributed.',
    'Changes the commitment-system classification and whether an interpretation layer is declared present; extraction supports the capture reading, distributed supports the contested-kernel reading.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(cs_authority_grounding_framing, conceptual, 'Under-determination between institutional-hierarchy and interpretive-distribution framings of the sovereignty commitment system.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(westphalian_sovereignty__conditional_sovereignty, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(west_tr_t0, westphalian_sovereignty__conditional_sovereignty, theater_ratio, 0, 0.26).
narrative_ontology:measurement(west_tr_t6, westphalian_sovereignty__conditional_sovereignty, theater_ratio, 6, 0.3).
narrative_ontology:measurement(west_tr_t12, westphalian_sovereignty__conditional_sovereignty, theater_ratio, 12, 0.34).
narrative_ontology:measurement(west_tr_t18, westphalian_sovereignty__conditional_sovereignty, theater_ratio, 18, 0.41).
narrative_ontology:measurement(west_tr_t24, westphalian_sovereignty__conditional_sovereignty, theater_ratio, 24, 0.45).
narrative_ontology:measurement(west_tr_t30, westphalian_sovereignty__conditional_sovereignty, theater_ratio, 30, 0.48).

% Extraction over time
narrative_ontology:measurement(west_be_t0, westphalian_sovereignty__conditional_sovereignty, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(west_be_t6, westphalian_sovereignty__conditional_sovereignty, base_extractiveness, 6, 0.33).
narrative_ontology:measurement(west_be_t12, westphalian_sovereignty__conditional_sovereignty, base_extractiveness, 12, 0.41).
narrative_ontology:measurement(west_be_t18, westphalian_sovereignty__conditional_sovereignty, base_extractiveness, 18, 0.36).
narrative_ontology:measurement(west_be_t24, westphalian_sovereignty__conditional_sovereignty, base_extractiveness, 24, 0.39).
narrative_ontology:measurement(west_be_t30, westphalian_sovereignty__conditional_sovereignty, base_extractiveness, 30, 0.42).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(westphalian_sovereignty__conditional_sovereignty, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(westphalian_sovereignty__conditional_sovereignty, enforcement_mechanism).
narrative_ontology:affects_constraint(westphalian_sovereignty__conditional_sovereignty, westphalian_sovereignty__absolute_sovereignty).
narrative_ontology:affects_constraint(westphalian_sovereignty__conditional_sovereignty, westphalian_sovereignty__graduated_sovereignty).

% DUAL FORMULATION NOTE:
% The westphalian sovereignty kernel decomposes into three readings of one commitment: absolute (unconditional authority), conditional (protection-triggered intervention), and graduated (capacity-scaled authority). Each reading instantiates a different constraint with its own epsilon and victim set; this story models only the conditional reading, and the sibling links record the kernel family rather than a one-way causal dependency.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: total_war_winnability_post1945__normative_reading_drop
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_total_war_winnability_post1945__normative_reading_drop, []).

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
 *   constraint_id: total_war_winnability_post1945__normative_reading_drop
 *   human_readable: Normative Illegitimation of Total War (UN Charter Article 2(4) and Humanitarian Law)
 *   domain: political/legal/international
 *
 * SUMMARY:
 *   Article 2(4) of the UN Charter prohibits the threat or use of force
 *   against the territorial integrity or political independence of any state,
 *   and the parallel development of humanitarian law (the Geneva Conventions
 *   and their Protocols, the tribunals from Nuremberg to the ICC) regulates
 *   conduct within wars that nonetheless occur. This reading holds that total
 *   war remains physically possible but became normatively illegitimate, and
 *   that the illegitimation did autonomous causal work in the post-1945 fall
 *   of great-power war. The arrangement is genuinely coordinating in part: it
 *   supplies shared justificatory language, a channel for collective
 *   authorization, and a protective baseline for non-combatants. It also
 *   allocates interpretive authority, enforcement discretion, and legal
 *   immunity to the five permanent members, while the coercive edge of
 *   enforcement falls on states and populations outside that circle. The
 *   authored structure is therefore hybrid; the reading's own
 *   self-presentation is closer to pure coordination. Claim and metrics are
 *   authored independently and not reconciled to each other.
 *
 * KEY AGENTS:
 *   - p5_veto_holders: Agenda setter and residual beneficiary (institutional/arbitrage) â holds interpretive authority, enforcement discretion, and legal immunity
 *   - global_civilian_populations: Primary beneficiary (powerless/constrained) â protected in aggregate by the illegitimation of conquest and of attacks on non-combatants
 *   - revisionist_powers: Constrained target (powerful/constrained) â pays through sanctions, exclusion, and criminalization
 *   - sanction_target_populations: Primary target (powerless/trapped) â bears the coercive edge of enforcement
 *   - international_criminal_tribunals: Enforcement agent (institutional/constrained) â converts the norm into cases, dependent on state cooperation
 *   - non_p5_states: Excluded majority (organized/constrained) â governed by an order they did not write
 *   - military_commanders: Compliance-cost bearer (moderate/constrained) â carries targeting restrictions and personal legal liability
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(total_war_winnability_post1945__normative_reading_drop, 0.4).
domain_priors:suppression_score(total_war_winnability_post1945__normative_reading_drop, 0.55).
domain_priors:theater_ratio(total_war_winnability_post1945__normative_reading_drop, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(total_war_winnability_post1945__normative_reading_drop, extractiveness, 0.4).
narrative_ontology:constraint_metric(total_war_winnability_post1945__normative_reading_drop, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(total_war_winnability_post1945__normative_reading_drop, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(total_war_winnability_post1945__normative_reading_drop, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(total_war_winnability_post1945__normative_reading_drop, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(total_war_winnability_post1945__normative_reading_drop, tangled_rope).
narrative_ontology:human_readable(total_war_winnability_post1945__normative_reading_drop, "Normative Illegitimation of Total War (UN Charter Article 2(4) and Humanitarian Law)").
narrative_ontology:topic_domain(total_war_winnability_post1945__normative_reading_drop, "political/legal/international").

domain_priors:requires_active_enforcement(total_war_winnability_post1945__normative_reading_drop).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(total_war_winnability_post1945__normative_reading_drop, '331708b6-3c69-486f-b16c-a98135c4ce7b').
narrative_ontology:cs_kernel_codification('331708b6-3c69-486f-b16c-a98135c4ce7b', fixed_text).
narrative_ontology:cs_authority_grounding('331708b6-3c69-486f-b16c-a98135c4ce7b', lineage).
narrative_ontology:cs_interpretation_layer_present('331708b6-3c69-486f-b16c-a98135c4ce7b').
narrative_ontology:cs_reading_relation('331708b6-3c69-486f-b16c-a98135c4ce7b', total_war_winnability_post1945__structural_contraction_reading, coexists_with).
narrative_ontology:cs_reading_relation('331708b6-3c69-486f-b16c-a98135c4ce7b', total_war_winnability_post1945__strategic_culture_drift, influences).
narrative_ontology:cs_axiom('331708b6-3c69-486f-b16c-a98135c4ce7b', foundational, aggressive_war_criminalized_as_legal_injury_not_merely_imprudence).
narrative_ontology:cs_axiom_status(aggressive_war_criminalized_as_legal_injury_not_merely_imprudence, holdable).
narrative_ontology:cs_axiom_grounding('331708b6-3c69-486f-b16c-a98135c4ce7b', aggressive_war_criminalized_as_legal_injury_not_merely_imprudence, deontological).
narrative_ontology:cs_axiom('331708b6-3c69-486f-b16c-a98135c4ce7b', foundational, normative_illegitimation_independent_of_capability_contraction).
narrative_ontology:cs_axiom_status(normative_illegitimation_independent_of_capability_contraction, holdable).
narrative_ontology:cs_axiom_grounding('331708b6-3c69-486f-b16c-a98135c4ce7b', normative_illegitimation_independent_of_capability_contraction, empirically_contingent).
narrative_ontology:cs_reference_frame('331708b6-3c69-486f-b16c-a98135c4ce7b', charter_legalism_primacy).
narrative_ontology:cs_drift_state('331708b6-3c69-486f-b16c-a98135c4ce7b', post_1999_humanitarian_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('331708b6-3c69-486f-b16c-a98135c4ce7b', '').
narrative_ontology:cs_kernel_id(total_war_winnability_post1945__normative_reading_drop, total_war_winnability_post1945).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(total_war_winnability_post1945__normative_reading_drop, global_civilian_populations).
narrative_ontology:constraint_beneficiary(total_war_winnability_post1945__normative_reading_drop, p5_veto_holders).
narrative_ontology:constraint_victim(total_war_winnability_post1945__normative_reading_drop, revisionist_powers).
narrative_ontology:constraint_victim(total_war_winnability_post1945__normative_reading_drop, sanction_target_populations).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(total_war_winnability_post1945__normative_reading_drop, military_commanders).
narrative_ontology:constraint_vindicates(total_war_winnability_post1945__normative_reading_drop, war_crimes_individual_liability).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold permanent seats on the Security Council, and with them the authority to authorize force, to interpret when the prohibition applies, and to exempt their own conduct through the veto. The charter's architecture runs through them: they decide when war is collective security and when it is aggression. Their own uses of force are almost never adjudicated. The arrangement costs them little and returns legitimacy, security, and discretion.
narrative_ontology:constraint_stakeholder(total_war_winnability_post1945__normative_reading_drop, p5_veto_holders, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(total_war_winnability_post1945__normative_reading_drop, p5_veto_holders, beneficiary).

% Protected in the aggregate by the illegitimation of conquest and of deliberate attacks on non-combatants, though the protection is uneven and depends on where one lives. They have no seat at the interpretive table; their protection is largely an externality of agreements among states. Individually they cannot exit the system, and their power over it is latent and collective rather than wielded.
narrative_ontology:constraint_stakeholder(total_war_winnability_post1945__normative_reading_drop, global_civilian_populations, beneficiary,
    powerless, biographical, constrained, global).

% States seeking to change the territorial or status quo. Their use of force is criminalized while comparable moves by incumbents are authorized or tolerated, and they pay in sanctions, exclusion, and legal jeopardy; the populations they rule often pay more. Renouncing the arrangement entirely would forfeit legitimacy they still need, so their defection is partial and always argued in the order's own language.
narrative_ontology:constraint_stakeholder(total_war_winnability_post1945__normative_reading_drop, revisionist_powers, payer,
    powerful, biographical, constrained, global).

% Ordinary people in states penalized by the order's enforcement: comprehensive sanctions, asset freezes, and intervention damage livelihoods they had no part in deciding. They bear the coercive edge of a system whose protection they share in principle. Exit is practically unavailable; sanctions follow the state, not the person.
narrative_ontology:constraint_stakeholder(total_war_winnability_post1945__normative_reading_drop, sanction_target_populations, payer,
    powerless, immediate, trapped, national).

% Convert the norm into cases: the ICC, ad hoc tribunals, and the ICJ interpret the kernel and produce findings. They depend on states for funding, arrests, and cooperation, which makes them effective against the weak and weak against the powerful. Their authority is real but borrowed from the same states they would judge.
narrative_ontology:constraint_stakeholder(total_war_winnability_post1945__normative_reading_drop, international_criminal_tribunals, agenda_setter,
    institutional, generational, constrained, global).

% The majority of states, most of which joined after the text was written and none of which can revise its basic terms. They rely on the sovereignty norm for survival and are also the most exposed to enforcement authorized by others. Their objection is structural rather than voiced: the order protects them and governs them without granting the interpretive authority it grants the five.
narrative_ontology:constraint_stakeholder(total_war_winnability_post1945__normative_reading_drop, non_p5_states, excluded,
    organized, generational, constrained, global).

% Officers and fighters who carry the compliance costs of humanitarian law: targeting restrictions, legal review, and personal liability for violations. Legal capacity is affordable to wealthy militaries and exposes the fighters of poor states disproportionately. Their exit is constrained by duty, chain of command, and profession.
narrative_ontology:constraint_stakeholder(total_war_winnability_post1945__normative_reading_drop, military_commanders, payer,
    moderate, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(total_war_winnability_post1945__normative_reading_drop, p5_veto_holders).
narrative_ontology:fixing_cost_class(total_war_winnability_post1945__normative_reading_drop, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes shared expectations that aggressive war and unlimited warfare are illegitimate, giving states a common language of justification, a channel for collective authorization, and a protective baseline for non-combatants. It addresses a real collective-action problem: without a common norm, every state's security preparation is another state's threat signal and conquest is a rational strategy.
% TRANSFER_FUNCTION: Moves legitimacy and restraint: states surrender aggressive force and certain conduct in war, civilian populations receive protection, and the permanent members receive interpretive authority and enforcement discretion. In the other direction, sanctions, tribunals, and interventions move cost onto revisionist states and their populations.
% ABSENT_VOICES: Populations of sanctioned states have no seat; colonial subjects at drafting had none then, though their successor states now sit as the excluded majority; non-state armed groups are addressed by the law without any voice in making it. They would object that an order written by the victors criminalizes the losers' violence while authorizing the winners'.
% DISAPPEARANCE_RATIONALE: If the prohibition and its institutions vanished overnight, states would revert to self-help: alliance structures, deterrence postures, and the whole apparatus of justification would reorganize around the absence, and conquest would immediately become a live strategy for the strongest. The norm is load-bearing for the current territorial distribution even where it is unevenly enforced.
% FOUNDING_PROBLEM: Two industrial great-power wars in a generation demonstrated that unlimited war could destroy the fabric of societies and that conquest was a live strategy; the victorious powers sought a legal architecture criminalizing aggressive war and regulating its conduct, while retaining the means to police it.
% FOUNDING_PROBLEM_CORROBORATION: The permanent members attest the problem is live whenever they justify their own force as self-defense or authorization; the ICRC, international lawyers, and states outside the P5 attest that inter-state aggression is now prosecuted selectively and that the order's policing has shifted toward the weak; independent scholarship on the decline of great-power war corroborates that the norm has measurably shaped justifications and behavior, while historians of decolonization and the Global South attest that the founding settlement entrenched the victors' prerogatives. No single outside source settles the status.
narrative_ontology:disappearance_verdict(total_war_winnability_post1945__normative_reading_drop, world_rearranges).
narrative_ontology:founding_problem_status(total_war_winnability_post1945__normative_reading_drop, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(total_war_winnability_post1945__normative_reading_drop, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(total_war_winnability_post1945__normative_reading_drop, 'none', 1).
narrative_ontology:epsilon_provenance(total_war_winnability_post1945__normative_reading_drop, 0.4, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(total_war_winnability_post1945__normative_reading_drop_tests).
:- end_tests(total_war_winnability_post1945__normative_reading_drop_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.40) and rises gently across the interval: the order delivers large security benefits to nearly all governed parties, but the extractive edge (legitimation cover for great-power force, selective enforcement, permanent-member immunity) hardened as membership universalized and the enforcement apparatus professionalized. Suppression (0.55) is far from minimal: the norm is sustained by tribunals, sanctions regimes, Chapter VII authorization, and the threat of collective response, not by internalization alone. Theater (0.45) captures the gap between universalist charter language and particularist Security Council operation. Accessibility collapse (0.45) is moderate: defection is frequent and possible, but even violators must inhabit the norm's justificatory language. Resistance (0.35) is moderate: overt rejection is rare, and resistance appears as claims of self-defense, authorization, or humanitarian exception. All three temporal series share one six-point grid; suppression_requirement is tracked because the enforcement apparatus is the arrangement's most dynamic component (tribunals after 1945, the ICC from 2002, targeted sanctions, and head-of-state warrants in the 2020s).
 *
 * PERSPECTIVAL GAP:
 *   From the permanent-member seat the order is a costly coordination achievement they maintain and interpret; from the revisionist and sanctioned-population seats the same structure is a coercive distribution they cannot revise; from the tribunals seat it is a legal mission executed with borrowed authority. The reading's central claim, that the norm did the work, is most visible from the civilian-beneficiary seat and least visible from the enforcement-target seats. The engine computes these divergences from the declared structure; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary end: p5_veto_holders are agenda setters with arbitrage-grade exit (they can authorize, tolerate, or exempt), and global_civilian_populations collect protection while holding almost no agency (powerless, constrained exit), so their position sits near symmetric rather than at the full-beneficiary extreme. Target end: sanction_target_populations are powerless and trapped, the nearest thing to a full target; revisionist_powers are powerful but constrained, penalized in status and resources; military_commanders bear legal exposure under asymmetric compliance capacity. international_criminal_tribunals sit near symmetric: they wield the norm but depend on the states it governs, and non_p5_states are governed without interpretive authority.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification problem is mistaking the norm's self-description for its structure. Read as pure coordination, the enforcement asymmetry disappears and the permanent members' position looks like service rather than privilege; read as pure extraction, the genuine protective function disappears and the steep decline in great-power war becomes inexplicable. The hybrid classification holds both at once: coordination that works, and asymmetry that rides on it. The R5 interview records the founding problem as contested because the victors' account (collective security) and the revisionist and critical account (a victors' cartel) are each corroborated by different evidence. The mandate has not atrophied into theater, but its function has shifted from preventing great-power war toward distributing the legitimacy of force, which is the drift cs_structure records.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest_mechanism,
    'Which mechanism accounts for the post-1945 drop in total war: normative illegitimation (this reading: Article 2(4), humanitarian law, tribunals), material capability contraction (structural_contraction_reading: nuclear weapons), or strategic-culture drift?',
    'Process-trace decision records where capability was present but war was foregone, and cases where norms were overridden; compare against the pre-nuclear period; test whether justification practices changed before or after capability changed.',
    'If capability contraction is decisive, this reading''s epsilon describes a superstructure over a physical constraint and the normative order''s extractiveness should be assessed as legitimation rather than cause; if norms are autonomous, the standing arrangement stands as authored and the permanent members'' interpretive authority is the load-bearing structure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest_mechanism, conceptual, 'The kernel contest: where the explanation of the drop is located, and what each sibling reading would change structurally.').

omega_variable(
    coordination_vs_victor_cartel,
    'Is the post-1945 normative order a genuine coordination good for all states, or a victors'' cartel that uses legal and humanitarian language to legitimate a privileged enforcement monopoly?',
    'Measure the distribution of Chapter VII authorizations, enforcement actions, and legal immunity by state power; compare intervention frequency against authorization; test whether the norm''s protection correlates with alignment or with vulnerability.',
    'If cartel-like, the authored hybrid leans toward extraction with coordination cover and the extractiveness series is understated; if genuine, it leans toward coordination with residual asymmetry and the series is roughly right. It also determines whether the gentle rise in extractiveness is a real trend or a measurement artifact.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_vs_victor_cartel, empirical, 'Whether coordination or victors'' privilege dominates the normative order.').

omega_variable(
    humanitarian_law_legitimation_effect,
    'Does humanitarian law development reduce total war, or does it legitimize limited war and thereby sustain the institution of war?',
    'Compare war frequency and intensity before and after the jus in bello expansion; track legal-compliance claims as legitimation in recent conflicts; assess whether regulated war has crowded out abolition.',
    'If humanitarian law legitimates war, the constraint''s extractiveness is higher than measured, because the protection function also underwrites violence; if it restrains, the opposite. This would move the reading toward the extraction end or the coordination end respectively.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(humanitarian_law_legitimation_effect, conceptual, 'Whether regulating war entrenches or restrains it.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(total_war_winnability_post1945__normative_reading_drop, 0, 80).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tota_tr_t0, total_war_winnability_post1945__normative_reading_drop, theater_ratio, 0, 0.25).
narrative_ontology:measurement(tota_tr_t16, total_war_winnability_post1945__normative_reading_drop, theater_ratio, 16, 0.3).
narrative_ontology:measurement(tota_tr_t32, total_war_winnability_post1945__normative_reading_drop, theater_ratio, 32, 0.34).
narrative_ontology:measurement(tota_tr_t48, total_war_winnability_post1945__normative_reading_drop, theater_ratio, 48, 0.38).
narrative_ontology:measurement(tota_tr_t64, total_war_winnability_post1945__normative_reading_drop, theater_ratio, 64, 0.43).
narrative_ontology:measurement(tota_tr_t80, total_war_winnability_post1945__normative_reading_drop, theater_ratio, 80, 0.45).

% Extraction over time
narrative_ontology:measurement(tota_be_t0, total_war_winnability_post1945__normative_reading_drop, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(tota_be_t16, total_war_winnability_post1945__normative_reading_drop, base_extractiveness, 16, 0.33).
narrative_ontology:measurement(tota_be_t32, total_war_winnability_post1945__normative_reading_drop, base_extractiveness, 32, 0.35).
narrative_ontology:measurement(tota_be_t48, total_war_winnability_post1945__normative_reading_drop, base_extractiveness, 48, 0.36).
narrative_ontology:measurement(tota_be_t64, total_war_winnability_post1945__normative_reading_drop, base_extractiveness, 64, 0.38).
narrative_ontology:measurement(tota_be_t80, total_war_winnability_post1945__normative_reading_drop, base_extractiveness, 80, 0.4).

% Suppression requirement over time
narrative_ontology:measurement(tota_su_t0, total_war_winnability_post1945__normative_reading_drop, suppression_requirement, 0, 0.15).
narrative_ontology:measurement(tota_su_t16, total_war_winnability_post1945__normative_reading_drop, suppression_requirement, 16, 0.22).
narrative_ontology:measurement(tota_su_t32, total_war_winnability_post1945__normative_reading_drop, suppression_requirement, 32, 0.3).
narrative_ontology:measurement(tota_su_t48, total_war_winnability_post1945__normative_reading_drop, suppression_requirement, 48, 0.4).
narrative_ontology:measurement(tota_su_t64, total_war_winnability_post1945__normative_reading_drop, suppression_requirement, 64, 0.48).
narrative_ontology:measurement(tota_su_t80, total_war_winnability_post1945__normative_reading_drop, suppression_requirement, 80, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(total_war_winnability_post1945__normative_reading_drop, enforcement_mechanism).
narrative_ontology:affects_constraint(total_war_winnability_post1945__normative_reading_drop, total_war_winnability_post1945__structural_contraction_reading).
narrative_ontology:affects_constraint(total_war_winnability_post1945__normative_reading_drop, total_war_winnability_post1945__strategic_culture_drift).

% DUAL FORMULATION NOTE:
% The kernel total_war_winnability_post1945 decomposes into readings that share a referent (the post-1945 standing arrangement) but differ in mechanism. This reading assigns autonomous causal force to legal-normative illegitimation; the structural reading assigns it to capability contraction; the strategic-culture reading to ideational discourse shift. They are linked as a family because evidence for one is routinely cited as evidence for another, while their epsilon values differ by reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: one_country_two_systems_framework__balanced_coexistence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-04-29
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_one_country_two_systems_framework__balanced_coexistence_reading, []).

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
    narrative_ontology:cs_kernel_id/2,
    narrative_ontology:cs_reading_relation/3,
    narrative_ontology:cs_axiom/3,
    narrative_ontology:cs_axiom_status/2,
    narrative_ontology:cs_axiom_grounding/3,
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: one_country_two_systems_framework__balanced_coexistence_reading
 *   human_readable: One Country, Two Systems: Balanced Coexistence Reading
 *   domain: constitutional/political/sovereignty
 *
 * SUMMARY:
 *   The One Country, Two Systems framework is a constitutional settlement
 *   that affirms PRC sovereignty over Hong Kong while preserving a separate
 *   legal, economic, and administrative system. This story treats the
 *   framework as a negotiated division of competences: central authorities
 *   control foreign affairs and defense and claim final constitutional
 *   authority; Hong Kong institutions exercise local autonomy; boundary
 *   disputes are resolved through a mixture of Basic Law adjudication,
 *   central interpretation, and political bargaining. The authored metrics
 *   describe the operating record from 1997 to 2024, including the tightening
 *   after 2020, without converting the normative reading into a claim that
 *   the balance has held.
 *
 * KEY AGENTS:
 *   - prc_central_authorities: sovereign agenda-setter and beneficiary (institutional/arbitrage) â holds final legal authority and national-security competence
 *   - hksar_government: local administrator (organized/constrained) â exercises delegated autonomy and enforces central legislation
 *   - hong_kong_business_establishment: beneficiary (organized/mobile) â gains from separate legal system and mainland access
 *   - hong_kong_civil_society: payer (organized/constrained) â bears civic-space restrictions and retains limited leverage
 *   - pro_democracy_residents: payer (powerless/constrained) â bear electoral exclusion and prosecution risk
 *   - joint_declaration_signatories: excluded observer (institutional/constrained) â treaty parties without enforcement access
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(one_country_two_systems_framework__balanced_coexistence_reading, 0.66).
domain_priors:suppression_score(one_country_two_systems_framework__balanced_coexistence_reading, 0.78).
domain_priors:theater_ratio(one_country_two_systems_framework__balanced_coexistence_reading, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(one_country_two_systems_framework__balanced_coexistence_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(one_country_two_systems_framework__balanced_coexistence_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(one_country_two_systems_framework__balanced_coexistence_reading, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(one_country_two_systems_framework__balanced_coexistence_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(one_country_two_systems_framework__balanced_coexistence_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(one_country_two_systems_framework__balanced_coexistence_reading, tangled_rope).
narrative_ontology:human_readable(one_country_two_systems_framework__balanced_coexistence_reading, "One Country, Two Systems: Balanced Coexistence Reading").
narrative_ontology:topic_domain(one_country_two_systems_framework__balanced_coexistence_reading, "constitutional/political/sovereignty").

domain_priors:requires_active_enforcement(one_country_two_systems_framework__balanced_coexistence_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(one_country_two_systems_framework__balanced_coexistence_reading, '5ffaa1eb-3c1b-44bb-819d-9fccb6a6d7bc').
narrative_ontology:cs_kernel_codification('5ffaa1eb-3c1b-44bb-819d-9fccb6a6d7bc', fixed_text).
narrative_ontology:cs_authority_grounding('5ffaa1eb-3c1b-44bb-819d-9fccb6a6d7bc', distributed).
narrative_ontology:cs_reading_relation('5ffaa1eb-3c1b-44bb-819d-9fccb6a6d7bc', one_country_two_systems_framework__sovereignty_primacy_reading, coexists_with).
narrative_ontology:cs_reading_relation('5ffaa1eb-3c1b-44bb-819d-9fccb6a6d7bc', one_country_two_systems_framework__autonomy_primacy_reading, coexists_with).
narrative_ontology:cs_axiom('5ffaa1eb-3c1b-44bb-819d-9fccb6a6d7bc', foundational, sovereignty_and_autonomy_are_mutually_limiting).
narrative_ontology:cs_axiom_status(sovereignty_and_autonomy_are_mutually_limiting, holdable).
narrative_ontology:cs_axiom_grounding('5ffaa1eb-3c1b-44bb-819d-9fccb6a6d7bc', sovereignty_and_autonomy_are_mutually_limiting, conventional).
narrative_ontology:cs_axiom('5ffaa1eb-3c1b-44bb-819d-9fccb6a6d7bc', secondary, legal_supremacy_yields_to_negotiated_accommodation).
narrative_ontology:cs_axiom_status(legal_supremacy_yields_to_negotiated_accommodation, holdable).
narrative_ontology:cs_axiom_grounding('5ffaa1eb-3c1b-44bb-819d-9fccb6a6d7bc', legal_supremacy_yields_to_negotiated_accommodation, conventional).
narrative_ontology:cs_created_at('5ffaa1eb-3c1b-44bb-819d-9fccb6a6d7bc', '').
narrative_ontology:cs_kernel_id(one_country_two_systems_framework__balanced_coexistence_reading, one_country_two_systems_framework).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(one_country_two_systems_framework__balanced_coexistence_reading, prc_central_authorities).
narrative_ontology:constraint_beneficiary(one_country_two_systems_framework__balanced_coexistence_reading, hong_kong_business_establishment).
narrative_ontology:constraint_victim(one_country_two_systems_framework__balanced_coexistence_reading, hong_kong_civil_society).
narrative_ontology:constraint_victim(one_country_two_systems_framework__balanced_coexistence_reading, pro_democracy_residents).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Constitutes the sovereign authority under the Basic Law, controls constitutional interpretation, foreign affairs, and defense, and has imposed national security legislation. It can alter the framework's operating terms, though doing so carries international legitimacy and economic costs.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__balanced_coexistence_reading, prc_central_authorities, agenda_setter,
    institutional, civilizational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(one_country_two_systems_framework__balanced_coexistence_reading, prc_central_authorities, beneficiary).

% Administers Hong Kong's local government and autonomous institutions, enforces central and local legislation, and depends on central authorization for its authority. It presents the framework as a functioning division of competences while operating inside narrowing political boundaries.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__balanced_coexistence_reading, hksar_government, agenda_setter,
    organized, biographical, constrained, local).

% Gains from Hong Kong's separate common-law system, property protections, low-tax regime, and access to mainland and international markets. It can relocate capital and personnel, which gives it leverage to press for stability without necessarily pressing for political liberalization.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__balanced_coexistence_reading, hong_kong_business_establishment, beneficiary,
    organized, generational, mobile, global).

% Bears the narrowing of civic space, media closures, and legal restrictions on advocacy and assembly. It retains some international and economic leverage but no formal veto over central interpretations or security legislation.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__balanced_coexistence_reading, hong_kong_civil_society, payer,
    organized, biographical, constrained, local).

% Sought universal suffrage and stronger autonomy protections; after the 2020 national security law and electoral changes, opposition candidates face vetting and many activists face prosecution. They can emigrate, comply, or continue at personal risk.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__balanced_coexistence_reading, pro_democracy_residents, payer,
    powerless, biographical, constrained, local).

% The United Kingdom and Portugal are parties to the Joint Declaration but have no enforcement mechanism inside Hong Kong governance. Their objections are diplomatic and analytical; they would argue for treaty accountability but are structurally outside the operational constraint.
narrative_ontology:constraint_stakeholder(one_country_two_systems_framework__balanced_coexistence_reading, joint_declaration_signatories, excluded,
    institutional, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(one_country_two_systems_framework__balanced_coexistence_reading, prc_central_authorities).
narrative_ontology:fixing_cost_class(one_country_two_systems_framework__balanced_coexistence_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single constitutional framework within which a capitalist, common-law region can operate under PRC sovereignty: it coordinates border control, currency, property rights, international agreements, and the division between central and local competences.
% TRANSFER_FUNCTION: Moves political authority and legal finality from Hong Kong's autonomous institutions and civil society toward the central authorities and aligned local governing elites; it also moves economic access and capital between Hong Kong and the mainland.
% ABSENT_VOICES: Joint Declaration signatories and international observers have no operational seat, and pro-democracy voters excluded from candidate vetting would object to the narrowing of electoral choice; they are kept outside the negotiation or represented only diplomatically.
% DISAPPEARANCE_RATIONALE: If the framework vanished overnight, Hong Kong's currency, legal system, border, property regime, international agreements, and residents' status would all require renegotiation; mainland authorities would have to decide whether to integrate directly or construct a new autonomy arrangement. The world would rearrange, not stay unchanged.
% FOUNDING_PROBLEM: How to reunify a sovereign territory while preserving the distinct legal and economic system of a former colony, maintaining international confidence, and providing a workable division of authority between the central government and local institutions.
% FOUNDING_PROBLEM_CORROBORATION: PRC and HKSAR authorities attest that the founding problem remains live and is solved by sovereignty plus local autonomy. Hong Kong civil society, the UK government as a Joint Declaration signatory, and independent legal scholars attest that the autonomy half has been eroded and that the original problem has shifted; no party outside the beneficiary set attests that the balance is intact.
narrative_ontology:disappearance_verdict(one_country_two_systems_framework__balanced_coexistence_reading, world_rearranges).
narrative_ontology:founding_problem_status(one_country_two_systems_framework__balanced_coexistence_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(one_country_two_systems_framework__balanced_coexistence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(one_country_two_systems_framework__balanced_coexistence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(one_country_two_systems_framework__balanced_coexistence_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(one_country_two_systems_framework__balanced_coexistence_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(one_country_two_systems_framework__balanced_coexistence_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(one_country_two_systems_framework__balanced_coexistence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claim is tangled_rope because the framework coordinates genuine legal pluralism and cross-boundary governance while also extracting political compliance from local actors. The metrics are authored independently of the claim: extractiveness 0.66, suppression 0.78, theater ratio 0.50. The temporal series uses a single seven-point grid (0, 5, 10, 15, 20, 23, 27) so no metric is sampled on a different grid; the 2020 and 2024 points capture the national security legislation and Article 23 enactment.
 *
 * PERSPECTIVAL GAP:
 *   From the central-authority seat the framework is a sovereign delegation that coordinates a distinct region and protects national security; from the civil-society and pro-democracy seats the same structure is an enforced limit on political participation. The business seat experiences it as a stable legal environment with exit options. The engine computes per-seat divergence from power, exit, and role; the story does not assert a single perspective.
 *
 * DIRECTIONALITY LOGIC:
 *   Central authorities are the agenda-setter and receipt seat: they control interpretation and security legislation, so their directionality sits near the beneficiary end despite bearing international legitimacy costs. The business establishment is a beneficiary with mobile exit. Civil society and pro-democracy residents are targets: they bear suppression and have constrained exit, so their directionality sits near the target end. The HKSAR government is intermediate: it administers the framework and depends on central authorization, so it is constrained rather than fully beneficiary. Joint Declaration signatories are outside the operational constraint and have only diplomatic or analytical exit.
 *
 * MANDATROPHY ANALYSIS:
 *   The framework's autonomy mandate has not disappeared, but its function has shifted: the coordination of a separate legal system persists, while the political function of autonomous self-government has been narrowed. This is why the story is authored as tangled_rope rather than pure rope (the coordination is real) or pure snare (the sovereignty settlement and economic integration are genuine). The contest over whether the founding problem is live or dead is recorded in six_questions rather than resolved by the metrics.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among readings of the one_country_two_systems_framework kernel located: in the ultimate locus of sovereignty, in the enforceability of autonomy, or in the mechanism for resolving competence disputes?',
    'Compare the legal record of NPCSC interpretations, the imposition of the National Security Law, electoral reform, and Article 23 legislation against negotiated outcomes; determine whether final authority is exercised unilaterally or through accommodation.',
    'If unilateral legal supremacy dominates, this balanced reading''s extraction rises toward the sovereignty-primacy reading; if negotiated outcomes constrain central authority, it moves toward the autonomy-primacy reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint is the balanced_coexistence_reading; sibling readings locate final authority differently.').

omega_variable(
    negotiation_substance,
    'Is political accommodation between sovereignty and autonomy substantive bargaining or ex post legitimation of centrally determined outcomes?',
    'Track whether central authorities modify proposed legislation or electoral rules in response to Hong Kong actors, and whether Hong Kong courts can invalidate central acts.',
    'If ratification dominates, theater_ratio and extractiveness should be read higher; if genuine negotiation is established, the coordination component is larger.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(negotiation_substance, empirical, 'Whether negotiated accommodation is real or performative.').

omega_variable(
    civil_society_bargaining_power,
    'Does Hong Kong civil society retain bargaining power through economic or international leverage, or has that leverage collapsed?',
    'Measure capital and skilled-labor emigration, international legal and diplomatic action, protest capacity, and whether economic disruption changes central policy.',
    'If leverage is gone, directionality for civil society and pro-democracy residents moves to full-target; if retained, it stays nearer symmetric.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(civil_society_bargaining_power, empirical, 'Whether civil society''s bargaining position survives the post-2020 tightening.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(one_country_two_systems_framework__balanced_coexistence_reading, 0, 27).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(octs_balanced_tr_t0, one_country_two_systems_framework__balanced_coexistence_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(octs_balanced_tr_t5, one_country_two_systems_framework__balanced_coexistence_reading, theater_ratio, 5, 0.24).
narrative_ontology:measurement(octs_balanced_tr_t10, one_country_two_systems_framework__balanced_coexistence_reading, theater_ratio, 10, 0.28).
narrative_ontology:measurement(octs_balanced_tr_t15, one_country_two_systems_framework__balanced_coexistence_reading, theater_ratio, 15, 0.33).
narrative_ontology:measurement(octs_balanced_tr_t20, one_country_two_systems_framework__balanced_coexistence_reading, theater_ratio, 20, 0.37).
narrative_ontology:measurement(octs_balanced_tr_t23, one_country_two_systems_framework__balanced_coexistence_reading, theater_ratio, 23, 0.45).
narrative_ontology:measurement(octs_balanced_tr_t27, one_country_two_systems_framework__balanced_coexistence_reading, theater_ratio, 27, 0.5).

% Extraction over time
narrative_ontology:measurement(octs_balanced_be_t0, one_country_two_systems_framework__balanced_coexistence_reading, base_extractiveness, 0, 0.32).
narrative_ontology:measurement(octs_balanced_be_t5, one_country_two_systems_framework__balanced_coexistence_reading, base_extractiveness, 5, 0.38).
narrative_ontology:measurement(octs_balanced_be_t10, one_country_two_systems_framework__balanced_coexistence_reading, base_extractiveness, 10, 0.43).
narrative_ontology:measurement(octs_balanced_be_t15, one_country_two_systems_framework__balanced_coexistence_reading, base_extractiveness, 15, 0.48).
narrative_ontology:measurement(octs_balanced_be_t20, one_country_two_systems_framework__balanced_coexistence_reading, base_extractiveness, 20, 0.54).
narrative_ontology:measurement(octs_balanced_be_t23, one_country_two_systems_framework__balanced_coexistence_reading, base_extractiveness, 23, 0.62).
narrative_ontology:measurement(octs_balanced_be_t27, one_country_two_systems_framework__balanced_coexistence_reading, base_extractiveness, 27, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(octs_balanced_su_t0, one_country_two_systems_framework__balanced_coexistence_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(octs_balanced_su_t5, one_country_two_systems_framework__balanced_coexistence_reading, suppression_requirement, 5, 0.34).
narrative_ontology:measurement(octs_balanced_su_t10, one_country_two_systems_framework__balanced_coexistence_reading, suppression_requirement, 10, 0.38).
narrative_ontology:measurement(octs_balanced_su_t15, one_country_two_systems_framework__balanced_coexistence_reading, suppression_requirement, 15, 0.44).
narrative_ontology:measurement(octs_balanced_su_t20, one_country_two_systems_framework__balanced_coexistence_reading, suppression_requirement, 20, 0.52).
narrative_ontology:measurement(octs_balanced_su_t23, one_country_two_systems_framework__balanced_coexistence_reading, suppression_requirement, 23, 0.7).
narrative_ontology:measurement(octs_balanced_su_t27, one_country_two_systems_framework__balanced_coexistence_reading, suppression_requirement, 27, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(one_country_two_systems_framework__balanced_coexistence_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(one_country_two_systems_framework__balanced_coexistence_reading, one_country_two_systems_framework__sovereignty_primacy_reading).
narrative_ontology:affects_constraint(one_country_two_systems_framework__balanced_coexistence_reading, one_country_two_systems_framework__autonomy_primacy_reading).

% DUAL FORMULATION NOTE:
% The One Country, Two Systems kernel decomposes into three readings of one constitutional commitment: sovereignty primacy, balanced coexistence, and autonomy primacy. They share the same referent, the standing Hong Kong arrangement, but author different extraction because each reading locates final authority and enforceability differently. This balanced story is linked to both siblings; the network edge records family membership, not agreement.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

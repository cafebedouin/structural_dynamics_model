% ============================================================================
% CONSTRAINT STORY: fifth_republic_constitution__cohabitation_equilibrium_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_fifth_republic_constitution__cohabitation_equilibrium_reading, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:stakeholder_non_agent/2,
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
 *   constraint_id: fifth_republic_constitution__cohabitation_equilibrium_reading
 *   human_readable: Fifth Republic Dual Executive: Negotiated Authority Allocation (Cohabitation Equilibrium Reading)
 *   domain: constitutional/political
 *
 * SUMMARY:
 *   The Fifth Republic's dual executive read as an equilibrium. The 1958 text
 *   gives the president arbitration (Article 5), defense and foreign policy
 *   (Articles 15, 21), and appointment of the prime minister (Article 8); it
 *   gives the government the conduct of national policy (Article 20) and
 *   makes it responsible to the Assembly (Article 49). This reading treats
 *   those provisions as a negotiated allocation between two independently
 *   elected poles rather than as presidential sovereignty or pure
 *   parliamentary government. The allocation was exercised in the
 *   cohabitations of 1986-88, 1993-95, and 1997-2002, thinned by the 2000
 *   quinquennat and the 2001 calendar inversion, and re-exercised in a
 *   different form after the 2024 dissolution and hung Assembly. The
 *   constraint coordinates continuity of the state while extracting from the
 *   mandates of both camps and from policy coherence.
 *
 * KEY AGENTS:
 *   - president_of_the_republic: beneficiary of the defense/foreign domain and arbitration seat (institutional/constrained) - collects in one domain, pays in another
 *   - prime_minister_and_government: agenda setter in domestic policy and blame-bearer (institutional/constrained)
 *   - assemblee_nationale_majority: beneficiary of domestic implementation, agenda setter via censure (organized/constrained)
 *   - presidential_camp_minority_in_assembly: excluded from the negotiated allocation (organized/constrained)
 *   - conseil_constitutionnel: analytical observer of competence boundaries (institutional/analytical)
 *   - dual_mandate_electorate: payer of accountability ambiguity and beneficiary of dual representation (organized/constrained)
 *   - policy_coherence: non-agent payer (powerless/trapped)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(fifth_republic_constitution__cohabitation_equilibrium_reading, 0.52).
domain_priors:suppression_score(fifth_republic_constitution__cohabitation_equilibrium_reading, 0.3).
domain_priors:theater_ratio(fifth_republic_constitution__cohabitation_equilibrium_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(fifth_republic_constitution__cohabitation_equilibrium_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(fifth_republic_constitution__cohabitation_equilibrium_reading, suppression_requirement, 0.3).
narrative_ontology:constraint_metric(fifth_republic_constitution__cohabitation_equilibrium_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(fifth_republic_constitution__cohabitation_equilibrium_reading, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(fifth_republic_constitution__cohabitation_equilibrium_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(fifth_republic_constitution__cohabitation_equilibrium_reading, tangled_rope).
narrative_ontology:human_readable(fifth_republic_constitution__cohabitation_equilibrium_reading, "Fifth Republic Dual Executive: Negotiated Authority Allocation (Cohabitation Equilibrium Reading)").
narrative_ontology:topic_domain(fifth_republic_constitution__cohabitation_equilibrium_reading, "constitutional/political").

domain_priors:requires_active_enforcement(fifth_republic_constitution__cohabitation_equilibrium_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(fifth_republic_constitution__cohabitation_equilibrium_reading, 'bb580e87-97ed-483c-b1e0-0498e3fe9493').
narrative_ontology:cs_kernel_codification('bb580e87-97ed-483c-b1e0-0498e3fe9493', fixed_text).
narrative_ontology:cs_authority_grounding('bb580e87-97ed-483c-b1e0-0498e3fe9493', practice).
narrative_ontology:cs_interpretation_layer_present('bb580e87-97ed-483c-b1e0-0498e3fe9493').
narrative_ontology:cs_reading_relation('bb580e87-97ed-483c-b1e0-0498e3fe9493', fifth_republic_constitution__hyper_presidential_reading, forecloses).
narrative_ontology:cs_reading_relation('bb580e87-97ed-483c-b1e0-0498e3fe9493', fifth_republic_constitution__parliamentary_constraint_reading, coexists_with).
narrative_ontology:cs_axiom('bb580e87-97ed-483c-b1e0-0498e3fe9493', foundational, executive_authority_is_dual_and_negotiated).
narrative_ontology:cs_axiom_status(executive_authority_is_dual_and_negotiated, holdable).
narrative_ontology:cs_axiom_grounding('bb580e87-97ed-483c-b1e0-0498e3fe9493', executive_authority_is_dual_and_negotiated, conventional).
narrative_ontology:cs_axiom('bb580e87-97ed-483c-b1e0-0498e3fe9493', secondary, cohabitation_preserves_constitutional_stability).
narrative_ontology:cs_axiom_status(cohabitation_preserves_constitutional_stability, holdable).
narrative_ontology:cs_axiom_grounding('bb580e87-97ed-483c-b1e0-0498e3fe9493', cohabitation_preserves_constitutional_stability, empirically_contingent).
narrative_ontology:cs_reference_frame('bb580e87-97ed-483c-b1e0-0498e3fe9493', dual_executive_balance).
narrative_ontology:cs_drift_state('bb580e87-97ed-483c-b1e0-0498e3fe9493', post_calendar_inversion_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('bb580e87-97ed-483c-b1e0-0498e3fe9493', '').
narrative_ontology:cs_kernel_id(fifth_republic_constitution__cohabitation_equilibrium_reading, fifth_republic_constitution).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(fifth_republic_constitution__cohabitation_equilibrium_reading, president_of_the_republic).
narrative_ontology:constraint_beneficiary(fifth_republic_constitution__cohabitation_equilibrium_reading, prime_minister_and_government).
narrative_ontology:constraint_beneficiary(fifth_republic_constitution__cohabitation_equilibrium_reading, assemblee_nationale_majority).
narrative_ontology:constraint_victim(fifth_republic_constitution__cohabitation_equilibrium_reading, dual_mandate_electorate).
narrative_ontology:constraint_victim(fifth_republic_constitution__cohabitation_equilibrium_reading, policy_coherence).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(fifth_republic_constitution__cohabitation_equilibrium_reading, dual_mandate_electorate).
narrative_ontology:constraint_victim(fifth_republic_constitution__cohabitation_equilibrium_reading, prime_minister_and_government).
narrative_ontology:constraint_vindicates(fifth_republic_constitution__cohabitation_equilibrium_reading, parliamentary_responsibility_doctrine).
narrative_ontology:constraint_vindicates(fifth_republic_constitution__cohabitation_equilibrium_reading, presidential_arbitration_duty).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the defense and foreign-policy domain by convention, presides over the Council of Ministers and defense councils, appoints the prime minister (who must survive the Assembly), may dissolve the Assembly once a year, and may refer laws to the Constitutional Council. Under divided government he signs ordinances and budgets drafted by an opposing government while negotiating the boundaries of his domain; he avoids responsibility for domestic policy but loses domestic initiative.
narrative_ontology:constraint_stakeholder(fifth_republic_constitution__cohabitation_equilibrium_reading, president_of_the_republic, beneficiary,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(fifth_republic_constitution__cohabitation_equilibrium_reading, president_of_the_republic, agenda_setter).

% Conducts the nation's policy under Article 20, commands the administration and the budget, drives the Assembly's agenda in practice, and answers to the Assembly majority. Works under a president who retains defense and diplomacy and who may criticize, outlast, or dismiss him. Bears the blame for domestic outcomes and survives only while the Assembly tolerates him.
narrative_ontology:constraint_stakeholder(fifth_republic_constitution__cohabitation_equilibrium_reading, prime_minister_and_government, agenda_setter,
    institutional, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(fifth_republic_constitution__cohabitation_equilibrium_reading, prime_minister_and_government, payer).

% Won a legislative mandate the president does not share. Supports the government, can censure it, and can be dissolved. Secures its domestic program but has little purchase on defense or diplomacy, and risks dissolution if it pushes into the president's domain.
narrative_ontology:constraint_stakeholder(fifth_republic_constitution__cohabitation_equilibrium_reading, assemblee_nationale_majority, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(fifth_republic_constitution__cohabitation_equilibrium_reading, assemblee_nationale_majority, agenda_setter).

% Holds the presidency but not the Assembly. Would contest the government's domestic program and the president's concessions; is outvoted, though its deputies can still refer laws to the Constitutional Council and can wait for the next election or a dissolution.
narrative_ontology:constraint_stakeholder(fifth_republic_constitution__cohabitation_equilibrium_reading, presidential_camp_minority_in_assembly, excluded,
    organized, biographical, constrained, national).

% Adjudicates competence and procedure disputes between the executives and the Assembly and reviews organic and ordinary laws before promulgation. Draws the legal boundaries within which the negotiated allocation operates, but does not allocate political authority.
narrative_ontology:constraint_stakeholder(fifth_republic_constitution__cohabitation_equilibrium_reading, conseil_constitutionnel, observer,
    institutional, generational, analytical, national).

% Voted a president of one camp and an Assembly majority of another. Receives dual representation and mutual checks, and pays for it with blurred responsibility: each camp blames the other, and the same voter is represented by two opposing mandates. Exits only through the next election.
narrative_ontology:constraint_stakeholder(fifth_republic_constitution__cohabitation_equilibrium_reading, dual_mandate_electorate, payer,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(fifth_republic_constitution__cohabitation_equilibrium_reading, dual_mandate_electorate, beneficiary).

% The abstract good of a single authoritative policy voice. Pays when the two executives speak differently on European, economic, or diplomatic questions and when responsibility for outcomes cannot be assigned. Cannot exit, organize, or be compensated.
narrative_ontology:constraint_stakeholder(fifth_republic_constitution__cohabitation_equilibrium_reading, policy_coherence, payer,
    powerless, immediate, trapped, national).
narrative_ontology:stakeholder_non_agent(fifth_republic_constitution__cohabitation_equilibrium_reading, policy_coherence).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(fifth_republic_constitution__cohabitation_equilibrium_reading, diffuse).
narrative_ontology:fixing_cost_class(fifth_republic_constitution__cohabitation_equilibrium_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the problem of governing with two independently elected executives: it allocates policy domains (domestic government to the prime minister and Assembly majority; defense and diplomacy to the president), provides procedures for disagreement (councils, signature, censure, dissolution, Constitutional Council review), and keeps the state running when the two poles are opposed.
% TRANSFER_FUNCTION: Moves authority, blame, and electoral credit: domestic agenda, administration, and budget to the government and Assembly majority; defense, diplomacy, and emergency powers to the president; and it distributes responsibility for outcomes between them. Citizens transfer compliance and receive policy.
% ABSENT_VOICES: The presidential camp's deputies in the Assembly, whose mandate is outvoted in the domestic domain, and the Assembly majority's voters, whose mandate is outvoted in defense and diplomacy. Both would contest the allocation and both are excluded from the negotiation, which runs between the two executives.
% DISAPPEARANCE_RATIONALE: If the negotiated allocation vanished overnight, the regime would reorganize around one pole: either presidential government directing domestic policy, or parliamentary government in which the prime minister and Assembly majority also control defense and diplomacy. Government formation, budgetary procedure, and defense decision-making would all be rearranged.
% FOUNDING_PROBLEM: The Fourth Republic's ministerial instability and the risk of presidential autocracy: the 1958 constitution was meant to give France a stable executive without a monarch.
% FOUNDING_PROBLEM_CORROBORATION: Constitutional-law doctrine, Constitutional Council decisions, and the record of three cohabitations (1986-88, 1993-95, 1997-2002) and the 2024 hung Assembly attest the problem from outside the benefiting offices. The 2000-2002 reforms were themselves premised on the problem's persistence, since the quinquennat and the calendar inversion were justified by the incoherence of divided executive government. Presidents' and prime ministers' memoirs also attest it, but those are self-interested accounts.
narrative_ontology:disappearance_verdict(fifth_republic_constitution__cohabitation_equilibrium_reading, world_rearranges).
narrative_ontology:founding_problem_status(fifth_republic_constitution__cohabitation_equilibrium_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(fifth_republic_constitution__cohabitation_equilibrium_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(fifth_republic_constitution__cohabitation_equilibrium_reading, 'none', 1).
narrative_ontology:epsilon_provenance(fifth_republic_constitution__cohabitation_equilibrium_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(fifth_republic_constitution__cohabitation_equilibrium_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(fifth_republic_constitution__cohabitation_equilibrium_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(fifth_republic_constitution__cohabitation_equilibrium_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.52) because the arrangement frustrates both mandates without expropriating either actor: the Assembly majority governs domestic policy, the president keeps defense and diplomacy, and the costs land on coherence and on accountability. Suppression is low (0.30) because exits are real: censure, dissolution, resignation, elections, and constitutional revision. Theater is moderate (0.40): when the camps align, arbitration and negotiation are largely ratification; when they are divided, the negotiation is substantive. Accessibility collapse is low (0.38) because alternative regimes (presidential or parliamentary supremacy) remain conceivable and are actively proposed; resistance is 0.55 because each executive contests the other's encroachments. The claimed type is tangled_rope: a genuine coordination function plus asymmetric extraction, actively enforced. The claim is authored independently of the metrics. The temporal series (one shared grid, 0 = 1986 to 40 = 2026) is oscillatory rather than monotone: extraction is high during cohabitation, low after the 2002 inversion, and rising again with divided government after 2022-2024; theater moves inversely, peaking when government is aligned and the dual executive is a formality.
 *
 * PERSPECTIVAL GAP:
 *   From the president's seat the arrangement is a legitimate arbitration that protects state continuity and keeps an unaccountable domain out of partisan hands. From the government's seat it is a double subordination: to an Assembly that can censure and to a president who can criticize, appoint, and dissolve. From the Assembly majority's seat the same structure looks like an unaccountable presidential reserve in foreign and defense policy. From the electorate's seat it looks like two mandates that cancel, with blame hard to place. The engine computes these seats from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The president, the government, and the Assembly majority are beneficiaries in distinct domains (foreign/defense; domestic administration; domestic legislation) and stand near the beneficiary end. The dual-mandate electorate and policy coherence are the payers and stand near the target end: the electorate carries the accountability ambiguity, and coherence carries the cost of two voices. The government is also a secondary payer because it absorbs blame for outcomes it does not fully control, but it is declared a beneficiary because its domestic authority is real and durable while the Assembly tolerates it. No override is used: the derivation from beneficiary/victim declarations plus exit options captures these relations, and an override keyed to the institutional power atom would blur the president, government, and Constitutional Council together.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is live: Fourth Republic instability and presidential autocracy are both still possible failures, and the equilibrium trades them against each other. The arrangement is not a piton: it is not maintained theatrically while its function atrophies. It is exercised when government is divided, was thinned by the 2000-2002 reforms, and reappeared after 2022-2024. It is not a pure snare either: the coordination it provides (a government that can govern, a president who can be checked, an Assembly that can be dissolved) is real, and the extraction is moderate and reciprocal rather than one-directional. The receipt is domain-partitioned, which is why gain_flow is authored as diffuse rather than assigned to one seat; full removal is prohibitive because each executive can veto the loss of its domain, while partial fixes (the electoral calendar) proved cheap.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which structural element of the Fifth Republic text controls the executive allocation: Article 5''s presidential arbitration, Article 20''s governmental policy authority, or the electoral configuration that decides whether they align?',
    'Compare the operational record of aligned government (2002-2024), cohabitation (1986-88, 1993-95, 1997-2002), and hung-Assembly government (2024-) against Constitutional Council jurisprudence on Articles 5, 8, 12, 20, and 49.',
    'If Article 20 controls, the parliamentary_constraint_reading is accurate; if Article 5 controls, the hyper_presidential_reading is; if the electoral configuration decides, this equilibrium reading is. The classification of this constraint changes accordingly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'This story is one reading (cohabitation_equilibrium_reading) of the fifth_republic_constitution kernel; sibling readings differ on which structural element controls.').

omega_variable(
    cohabitation_probability_after_calendar_inversion,
    'Did the 2000 quinquennat and the 2001 electoral-calendar inversion eliminate cohabitation, or only lower its probability?',
    'Model the probability of an Assembly majority opposed to the president under the synchronized five-year cycle and observe whether divided government recurs; the 2024 hung Assembly is a nearby case without formal cohabitation.',
    'If eliminated, this reading becomes historical and the hyper-presidential reading governs current practice; if only lowered, the equilibrium reading describes the latent structure that reactivates under divided government.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cohabitation_probability_after_calendar_inversion, empirical, 'Whether the negotiated allocation is a durable structural feature or a pre-2002 arrangement.').

omega_variable(
    domaine_reserve_textual_or_conventional,
    'Is the president''s foreign and defense authority textual or conventional?',
    'Read Articles 5, 15, 20, and 21 against the record of cohabitation disputes over summit representation, ordinance signatures, and defense decisions, plus Constitutional Council decisions.',
    'If textual, the domain split is hard extraction from the Assembly majority''s mandate; if conventional, it is negotiable and the equilibrium is more symmetric than the metrics suggest.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(domaine_reserve_textual_or_conventional, empirical, 'Whether the foreign/domestic split is a structural allocation or a political convention.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(fifth_republic_constitution__cohabitation_equilibrium_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fift_tr_t0, fifth_republic_constitution__cohabitation_equilibrium_reading, theater_ratio, 0, 0.28).
narrative_ontology:measurement(fift_tr_t6, fifth_republic_constitution__cohabitation_equilibrium_reading, theater_ratio, 6, 0.42).
narrative_ontology:measurement(fift_tr_t12, fifth_republic_constitution__cohabitation_equilibrium_reading, theater_ratio, 12, 0.32).
narrative_ontology:measurement(fift_tr_t18, fifth_republic_constitution__cohabitation_equilibrium_reading, theater_ratio, 18, 0.44).
narrative_ontology:measurement(fift_tr_t24, fifth_republic_constitution__cohabitation_equilibrium_reading, theater_ratio, 24, 0.46).
narrative_ontology:measurement(fift_tr_t30, fifth_republic_constitution__cohabitation_equilibrium_reading, theater_ratio, 30, 0.46).
narrative_ontology:measurement(fift_tr_t36, fifth_republic_constitution__cohabitation_equilibrium_reading, theater_ratio, 36, 0.42).
narrative_ontology:measurement(fift_tr_t40, fifth_republic_constitution__cohabitation_equilibrium_reading, theater_ratio, 40, 0.4).

% Extraction over time
narrative_ontology:measurement(fift_be_t0, fifth_republic_constitution__cohabitation_equilibrium_reading, base_extractiveness, 0, 0.56).
narrative_ontology:measurement(fift_be_t6, fifth_republic_constitution__cohabitation_equilibrium_reading, base_extractiveness, 6, 0.4).
narrative_ontology:measurement(fift_be_t12, fifth_republic_constitution__cohabitation_equilibrium_reading, base_extractiveness, 12, 0.58).
narrative_ontology:measurement(fift_be_t18, fifth_republic_constitution__cohabitation_equilibrium_reading, base_extractiveness, 18, 0.4).
narrative_ontology:measurement(fift_be_t24, fifth_republic_constitution__cohabitation_equilibrium_reading, base_extractiveness, 24, 0.4).
narrative_ontology:measurement(fift_be_t30, fifth_republic_constitution__cohabitation_equilibrium_reading, base_extractiveness, 30, 0.42).
narrative_ontology:measurement(fift_be_t36, fifth_republic_constitution__cohabitation_equilibrium_reading, base_extractiveness, 36, 0.5).
narrative_ontology:measurement(fift_be_t40, fifth_republic_constitution__cohabitation_equilibrium_reading, base_extractiveness, 40, 0.52).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(fifth_republic_constitution__cohabitation_equilibrium_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(fifth_republic_constitution__cohabitation_equilibrium_reading, enforcement_mechanism).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

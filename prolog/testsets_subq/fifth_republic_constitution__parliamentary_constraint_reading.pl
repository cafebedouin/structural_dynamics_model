% ============================================================================
% CONSTRAINT STORY: fifth_republic_constitution__parliamentary_constraint_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_fifth_republic_constitution__parliamentary_constraint_reading, []).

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
 *   constraint_id: fifth_republic_constitution__parliamentary_constraint_reading
 *   human_readable: Assembly Authorization Requirement on Executive Policy (Fifth Republic, parliamentary-constraint reading)
 *   domain: political/constitutional
 *
 * SUMMARY:
 *   The Fifth Republic makes the government's policy authority conditional on
 *   the National Assembly: Article 20 has the government determine and
 *   conduct national policy, Article 34 reserves the core of legislation to
 *   Parliament, and Articles 49-50 make the government responsible to the
 *   Assembly, which can refuse confidence or adopt a censure motion. This
 *   story is the parliamentary-constraint reading of that settlement: the
 *   president is a coordinated executive whose program is implemented only
 *   through legislative authorization, and the Assembly's confidence is the
 *   rule of recognition of executive authority. The constraint described is
 *   the authorization requirement itself, not the whole constitutional order:
 *   the executive must assemble a working majority for statutes and budgets,
 *   and a majority can withdraw support. On this reading the 2024 censure of
 *   the Barnier government - the first successful censure since 1962 - is the
 *   constraint operating as written, not an anomaly. The reading's own claim
 *   is democratic coordination; the authored metrics record the asymmetric
 *   costs the executive bears and the active enforcement the arrangement
 *   requires, and the engine, not the author, computes whether that asymmetry
 *   is extraction.
 *
 * KEY AGENTS:
 *   - KEY AGENTS (by structural relationship):
 *   - - president_of_the_republic: constrained executive (powerful/constrained) - his program pays for blocked authorization, though he retains dissolution and appointment
 *   - - prime_minister_and_government: primary target (organized/constrained) - bears censure and resignation directly
 *   - - national_assembly_majority: primary beneficiary (institutional/mobile) - holds the confidence keys and the budget
 *   - - parliamentary_opposition: beneficiary with electoral risk (organized/constrained) - censure leverage against dissolution exposure
 *   - - senate: co-legislative beneficiary (institutional/mobile) - blocking power insulated from confidence
 *   - - constitutional_council: arbiter (institutional/analytical) - enforces the statute/regulation boundary and confidence procedure
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(fifth_republic_constitution__parliamentary_constraint_reading, 0.22).
domain_priors:suppression_score(fifth_republic_constitution__parliamentary_constraint_reading, 0.24).
domain_priors:theater_ratio(fifth_republic_constitution__parliamentary_constraint_reading, 0.18).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(fifth_republic_constitution__parliamentary_constraint_reading, extractiveness, 0.22).
narrative_ontology:constraint_metric(fifth_republic_constitution__parliamentary_constraint_reading, suppression_requirement, 0.24).
narrative_ontology:constraint_metric(fifth_republic_constitution__parliamentary_constraint_reading, theater_ratio, 0.18).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(fifth_republic_constitution__parliamentary_constraint_reading, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(fifth_republic_constitution__parliamentary_constraint_reading, resistance, 0.46).

% --- Constraint claim ---
narrative_ontology:constraint_claim(fifth_republic_constitution__parliamentary_constraint_reading, tangled_rope).
narrative_ontology:human_readable(fifth_republic_constitution__parliamentary_constraint_reading, "Assembly Authorization Requirement on Executive Policy (Fifth Republic, parliamentary-constraint reading)").
narrative_ontology:topic_domain(fifth_republic_constitution__parliamentary_constraint_reading, "political/constitutional").

domain_priors:requires_active_enforcement(fifth_republic_constitution__parliamentary_constraint_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(fifth_republic_constitution__parliamentary_constraint_reading, 'a2706839-baa7-48bf-b45f-df291ad346a5').
narrative_ontology:cs_kernel_codification('a2706839-baa7-48bf-b45f-df291ad346a5', fixed_text).
narrative_ontology:cs_authority_grounding('a2706839-baa7-48bf-b45f-df291ad346a5', practice).
narrative_ontology:cs_interpretation_layer_present('a2706839-baa7-48bf-b45f-df291ad346a5').
narrative_ontology:cs_reading_relation('a2706839-baa7-48bf-b45f-df291ad346a5', fifth_republic_constitution__hyper_presidential_reading, coexists_with).
narrative_ontology:cs_reading_relation('a2706839-baa7-48bf-b45f-df291ad346a5', fifth_republic_constitution__cohabitation_equilibrium_reading, influences).
narrative_ontology:cs_axiom('a2706839-baa7-48bf-b45f-df291ad346a5', foundational, assembly_confidence_conditions_executive_authority).
narrative_ontology:cs_axiom_status(assembly_confidence_conditions_executive_authority, holdable).
narrative_ontology:cs_axiom_grounding('a2706839-baa7-48bf-b45f-df291ad346a5', assembly_confidence_conditions_executive_authority, conventional).
narrative_ontology:cs_axiom('a2706839-baa7-48bf-b45f-df291ad346a5', foundational, presidential_mandate_confers_no_policy_authorization).
narrative_ontology:cs_axiom_status(presidential_mandate_confers_no_policy_authorization, holdable).
narrative_ontology:cs_axiom_grounding('a2706839-baa7-48bf-b45f-df291ad346a5', presidential_mandate_confers_no_policy_authorization, conventional).
narrative_ontology:cs_reference_frame('a2706839-baa7-48bf-b45f-df291ad346a5', government_responsibility_to_assembly).
narrative_ontology:cs_drift_state('a2706839-baa7-48bf-b45f-df291ad346a5', post_2024_censure_era, gap(revival_pressure, substantial, true)).
narrative_ontology:cs_created_at('a2706839-baa7-48bf-b45f-df291ad346a5', '').
narrative_ontology:cs_kernel_id(fifth_republic_constitution__parliamentary_constraint_reading, fifth_republic_constitution).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(fifth_republic_constitution__parliamentary_constraint_reading, national_assembly_majority).
narrative_ontology:constraint_beneficiary(fifth_republic_constitution__parliamentary_constraint_reading, parliamentary_opposition).
narrative_ontology:constraint_beneficiary(fifth_republic_constitution__parliamentary_constraint_reading, senate).
narrative_ontology:constraint_victim(fifth_republic_constitution__parliamentary_constraint_reading, president_of_the_republic).
narrative_ontology:constraint_victim(fifth_republic_constitution__parliamentary_constraint_reading, prime_minister_and_government).
narrative_ontology:constraint_vindicates(fifth_republic_constitution__parliamentary_constraint_reading, government_responsibility_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Appoints the prime minister and presides over the Council of Ministers, but the government he appoints must survive the Assembly: his program becomes law only if a majority authorizes statutes and budgets. He can dissolve the Assembly once a year, call a referendum on a narrow set of matters, and invoke emergency powers, but each counter is itself constitutionally bounded and politically costly. When the Assembly withholds confidence or blocks legislation, the defeat is his program's, even though the censure is formally aimed at the government.
narrative_ontology:constraint_stakeholder(fifth_republic_constitution__parliamentary_constraint_reading, president_of_the_republic, payer,
    powerful, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(fifth_republic_constitution__parliamentary_constraint_reading, president_of_the_republic, agenda_setter).

% Determines and conducts national policy under Article 20, sets much of the legislative agenda, and commands the administration. It holds office only while the Assembly tolerates it: the Assembly can refuse confidence or adopt a censure motion, after which the prime minister tenders resignation. It can engage its responsibility on a bill under Article 49-3, which passes the bill unless a censure motion carries - a gamble the 2024 budget did not survive.
narrative_ontology:constraint_stakeholder(fifth_republic_constitution__parliamentary_constraint_reading, prime_minister_and_government, payer,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(fifth_republic_constitution__parliamentary_constraint_reading, prime_minister_and_government, agenda_setter).

% Holds the confidence of the government and can withdraw it. Controls the budget, the legislative calendar, and the survival of the prime minister. It extracts policy concessions in exchange for authorization and is itself exposed to dissolution, so its power is shared with the executive's counter-power. In a hung chamber a majority is a coalition assembled bill by bill rather than an electoral fact.
narrative_ontology:constraint_stakeholder(fifth_republic_constitution__parliamentary_constraint_reading, national_assembly_majority, beneficiary,
    institutional, biographical, mobile, national).

% Can file censure motions, refer legislation to the Constitutional Council, and extract concessions when the government lacks a stable majority. Its leverage is real but conditional: censuring can trigger a dissolution that returns a worse chamber, so it must weigh extraction against electoral risk.
narrative_ontology:constraint_stakeholder(fifth_republic_constitution__parliamentary_constraint_reading, parliamentary_opposition, beneficiary,
    organized, biographical, constrained, national).

% Co-legislates with the Assembly and cannot be dissolved. Its indirect election gives it electoral security the Assembly does not have, so it can block or delay with relative impunity, extracting amendments and bargains from governments that need its consent. In a hung parliament its bargaining position rises because the Assembly alone cannot finalize the legislative program.
narrative_ontology:constraint_stakeholder(fifth_republic_constitution__parliamentary_constraint_reading, senate, beneficiary,
    institutional, generational, mobile, national).

% Arbitrates the boundary between statute and regulation (Articles 34 and 37), rules on the procedure of confidence and censure, and reviews budgets and ordinary laws when referred. Its 1985 domain decision and its rulings during the 2024-25 budget crisis determine what the government can do without authorization. It is appointed rather than elected, and its rulings bind only while the other seats accept them.
narrative_ontology:constraint_stakeholder(fifth_republic_constitution__parliamentary_constraint_reading, constitutional_council, agenda_setter,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(fifth_republic_constitution__parliamentary_constraint_reading, national_assembly_majority).
narrative_ontology:fixing_cost_class(fifth_republic_constitution__parliamentary_constraint_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a rule of recognition for who may legitimately bind the state to law and budget: the government must retain an Assembly majority, and the majority gets policy concessions in exchange for authorization. It solves the collective-action problem of committing a divided polity to policy without dissolving into ministerial instability.
% TRANSFER_FUNCTION: Moves authorization power over legislation and the budget from the executive to the Assembly majority (and, in hung parliaments, to whichever coalition can be assembled), while imposing the cost of blocked or censured programs on the president and government; the executive's counter-transfer is the dissolution threat and the procedural arsenal (49-3, vote bloquÃ©, ordonnances).
% ABSENT_VOICES: The electorate as a body has no seat in the confidence relation: it is admitted only at elections and after a dissolution, even though blocked budgets and censured governments land on it. Organized interests that bear the consequences of legislative blockage (unions, local governments, administrative agencies that must implement whatever survives) also have no formal voice. Where the Senate is not subject to confidence, territorial interests can veto a program the Assembly majority was elected to enact without being accountable to the same electorate.
% DISAPPEARANCE_RATIONALE: If the Assembly's confidence power vanished overnight, the government would hold office at the president's pleasure, the procedural arsenal would become the primary mode of legislation, and the president's national mandate would be the only rule of recognition. Ministers, the prime minister's office, the Assembly's committee structure, and the budget process would all reorganize around presidential appointment; the accountability function would vanish even if the 1958 experience of instability did not return.
% FOUNDING_PROBLEM: The Fourth Republic's ministerial instability: governments fell on confidence votes, no stable majority could sustain a legislative program, and the executive could not commit the state to policy. The drafters of 1958 wrote Article 20 (the government conducts policy), Article 49 (confidence and censure), and Article 50 (resignation on censure) to make the government responsible to Parliament while stabilizing it, pairing the confidence relation with dissolution and presidential arbitration.
% FOUNDING_PROBLEM_CORROBORATION: The executive seats attest the founding problem is solved - over sixty years of rare censure - and argue that refreshing the confidence requirement would reopen instability. The Assembly majority, the opposition, and constitutional-law scholarship outside the executive attest that the accountability half of the problem remains live, and the 2024 censure plus the subsequent budget failures are evidence outside the executive's account. No seat observes without interest: the beneficiaries have an incentive to declare the problem live, the payers to declare it dead.
narrative_ontology:disappearance_verdict(fifth_republic_constitution__parliamentary_constraint_reading, world_rearranges).
narrative_ontology:founding_problem_status(fifth_republic_constitution__parliamentary_constraint_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(fifth_republic_constitution__parliamentary_constraint_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(fifth_republic_constitution__parliamentary_constraint_reading, 'none', 1).
narrative_ontology:epsilon_provenance(fifth_republic_constitution__parliamentary_constraint_reading, 0.22, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(fifth_republic_constitution__parliamentary_constraint_reading_tests).
:- end_tests(fifth_republic_constitution__parliamentary_constraint_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is low (0.22) because the constraint allocates authority rather than expropriating material goods: the executive's losses are programmatic and reversible, there are no rents, and the reciprocities (censure against dissolution, authorization against legitimacy) run both ways. Suppression is low (0.24) because censure and dissolution are legal instruments with legitimated procedures, not coercion; the suppression that exists is mutual - the government suppresses Assembly deliberation through 49-3, the vote bloquÃ©, and ordonnances, while the Assembly suppresses the executive's program by blocking and censuring. Theater is low (0.18): the machinery terminated governments in 1962 and 2024 and forced resignations at other points, though long stretches of unified majority made investiture and censure ritual. Accessibility collapse is moderate-low (0.38) because the executive retains alternative routes - 49-3, ordonnances under Article 38, referendum, dissolution, and the Council's domain rulings - which narrow but do not eliminate its options. Resistance is moderate (0.46): presidential practice, governments' procedural weapons, and constant constitutional referral resist the constraint's full operation. The temporal series oscillates rather than drifting monotonically, on one shared grid: under unified majorities the constraint is dormant (high theater, low extraction), under cohabitation and hung parliaments it is operative (low theater, higher extraction), and the post-2024 point records a revival. The oscillation is not noise - each censure episode resets executive expectations and refreshes the constraint's credibility - and the base properties are measured at the final, revived phase.
 *
 * PERSPECTIVAL GAP:
 *   From the president's seat the authorization requirement is both an obstacle and the source of his government's legitimacy: his mandate is national, but the majority that authorizes it may differ from the one that elected him. From the prime minister's seat the confidence relation is the condition of office itself. From the Assembly majority's seat the same relation is a set of keys: it decides who governs and what passes. From the opposition's seat it is leverage with a price attached (dissolution). From the Senate's seat it is a co-legislative veto insulated from the confidence risk that binds the Assembly. From the Council's seat it is a jurisdictional allocation to be enforced. The engine computes per-seat classifications from these structural positions; the same constitution is a coordination device for some seats and a constraint for others.
 *
 * DIRECTIONALITY LOGIC:
 *   The declared beneficiaries are the legislative seats: the Assembly majority (authorization power), the opposition (censure leverage), and the Senate (blocking power). The declared targets are the executive seats: the president and the government, whose policy depends on authorization and whose tenure is censurable. A pure victim declaration would place the president near the target end (d near 1.0), but he retains appointment and dissolution powers that damp his position, so the powerful atom is overridden to d = 0.60. The Assembly majority sits near the beneficiary end with a mobile exit; the opposition is a beneficiary with a constrained exit, so its d sits higher than the majority's; the Senate is closest to the beneficiary pole because its indirect election insulates it from the risk the Assembly bears. The Constitutional Council is neither beneficiary nor target and runs on the analytical fallback.
 *
 * MANDATROPHY ANALYSIS:
 *   The 1958 mandate was executive stability after the Fourth Republic. It has succeeded well enough that the original problem looks dead, which is exactly the condition in which a constraint can become a piton: parliamentary form maintained theatrically under presidential government. The parliamentary reading resists that conclusion by showing the mechanism still bites when the majority is divided (2024), while a presidentialist reading would treat those episodes as noise. The classification is not settled by the metrics: a low-epsilon tangled rope and a low-theater piton differ in whether the confidence relation still determines who governs. Evidence that it does: the Barnier censure, prime-ministerial changes forced by the Assembly's tolerance, repeated budget failures. Evidence that it does not: the president's freedom to choose prime ministers, routine use of Article 49-3, and six decades between successful censures. This story records the structure; the omega variables carry the unresolved part.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'Which reading of the fifth_republic_constitution kernel is operative: the parliamentary constraint, the hyper-presidential mandate, or the cohabitation equilibrium?',
    'Compare the compiled stories'' structural data across the sibling readings and observe which beneficiary/victim set tracks actual crisis behavior (the 2024 censure, prime-ministerial appointment contests, budget failures).',
    'Under the hyper-presidential reading the executive leaves the victim set and the Assembly becomes a supplicant, inverting directionality; under the cohabitation reading the executive splits into president-aligned and prime-minister-aligned factions with negotiated d values.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Kernel under-determination across readings of the Fifth Republic''s executive-legislative relation.').

omega_variable(
    confidence_binding_versus_ritual,
    'Is the Assembly''s confidence power a binding authorization requirement or a conventional ritual made inert by unified majorities?',
    'Track whether governments fall on confidence or censure, whether presidents can appoint prime ministers unacceptable to the Assembly, and whether blocked budgets force concessions; two successful censures (1962, 2024) in sixty-eight years is the base rate to explain.',
    'If binding, the constraint is a genuine coordination mechanism with the executive as payer; if ritual, it is an inertial piton of parliamentary form under presidential government, with high theater and near-floor extractiveness.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(confidence_binding_versus_ritual, empirical, 'Whether the confidence requirement actually determines who governs and what policy passes.').

omega_variable(
    article_49_3_direction,
    'Does the government''s use of Article 49-3 suppress the Assembly''s authorization power or shift the burden of a censure vote onto the Assembly?',
    'Compare deliberation on bills passed with and without 49-3, and count censure outcomes after 49-3 engagements (one censure in 2024 against many uses).',
    'If suppression, the suppression metric is higher and the constraint is partly extractive toward the Assembly, inverting the payer direction; if burden-shifting, suppression stays low and the constraint remains a coordination device with the government as payer.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(article_49_3_direction, conceptual, 'Whether the procedural arsenal is suppression or constitutional burden-shifting.').

omega_variable(
    senate_constraint_decomposition,
    'Is the Senate''s blocking power part of this authorization constraint or a separate bicameral constraint with its own extractiveness?',
    'Apply the epsilon-invariance test: if including the Senate''s role shifts measured extraction materially, decompose into a separate story linked through affects_constraints.',
    'If separate, the Senate leaves this story''s beneficiary set and the constraint narrows to the confidence relation between government and Assembly.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(senate_constraint_decomposition, conceptual, 'Whether bicameral authorization is one constraint or two.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(fifth_republic_constitution__parliamentary_constraint_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fift_tr_t0, fifth_republic_constitution__parliamentary_constraint_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(fift_tr_t6, fifth_republic_constitution__parliamentary_constraint_reading, theater_ratio, 6, 0.32).
narrative_ontology:measurement(fift_tr_t12, fifth_republic_constitution__parliamentary_constraint_reading, theater_ratio, 12, 0.22).
narrative_ontology:measurement(fift_tr_t18, fifth_republic_constitution__parliamentary_constraint_reading, theater_ratio, 18, 0.18).
narrative_ontology:measurement(fift_tr_t24, fifth_republic_constitution__parliamentary_constraint_reading, theater_ratio, 24, 0.34).
narrative_ontology:measurement(fift_tr_t30, fifth_republic_constitution__parliamentary_constraint_reading, theater_ratio, 30, 0.18).

% Extraction over time
narrative_ontology:measurement(fift_be_t0, fifth_republic_constitution__parliamentary_constraint_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(fift_be_t6, fifth_republic_constitution__parliamentary_constraint_reading, base_extractiveness, 6, 0.16).
narrative_ontology:measurement(fift_be_t12, fifth_republic_constitution__parliamentary_constraint_reading, base_extractiveness, 12, 0.24).
narrative_ontology:measurement(fift_be_t18, fifth_republic_constitution__parliamentary_constraint_reading, base_extractiveness, 18, 0.28).
narrative_ontology:measurement(fift_be_t24, fifth_republic_constitution__parliamentary_constraint_reading, base_extractiveness, 24, 0.14).
narrative_ontology:measurement(fift_be_t30, fifth_republic_constitution__parliamentary_constraint_reading, base_extractiveness, 30, 0.22).

% Suppression requirement over time
narrative_ontology:measurement(fift_su_t0, fifth_republic_constitution__parliamentary_constraint_reading, suppression_requirement, 0, 0.14).
narrative_ontology:measurement(fift_su_t6, fifth_republic_constitution__parliamentary_constraint_reading, suppression_requirement, 6, 0.24).
narrative_ontology:measurement(fift_su_t12, fifth_republic_constitution__parliamentary_constraint_reading, suppression_requirement, 12, 0.3).
narrative_ontology:measurement(fift_su_t18, fifth_republic_constitution__parliamentary_constraint_reading, suppression_requirement, 18, 0.26).
narrative_ontology:measurement(fift_su_t24, fifth_republic_constitution__parliamentary_constraint_reading, suppression_requirement, 24, 0.36).
narrative_ontology:measurement(fift_su_t30, fifth_republic_constitution__parliamentary_constraint_reading, suppression_requirement, 30, 0.24).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(fifth_republic_constitution__parliamentary_constraint_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(fifth_republic_constitution__parliamentary_constraint_reading, fifth_republic_constitution__hyper_presidential_reading).
narrative_ontology:affects_constraint(fifth_republic_constitution__parliamentary_constraint_reading, fifth_republic_constitution__cohabitation_equilibrium_reading).

% DUAL FORMULATION NOTE:
% This story is one member of the fifth_republic_constitution constraint family: the same 1958 text and practice is decomposed into three readings because the extractiveness measured from each reading differs (per the epsilon-invariance principle, a concept whose epsilon changes with the observable is not one constraint). The parliamentary reading measures the authorization requirement from the Assembly's confidence; the hyper-presidential reading measures the president's mandate; the cohabitation reading measures negotiated allocation. Cross-reading comparison should treat the three epsilon values as reading-indexed over a shared referent, not as measurements of one quantity.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(fifth_republic_constitution__parliamentary_constraint_reading, powerful, 0.6).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

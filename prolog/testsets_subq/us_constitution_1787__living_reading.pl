% ============================================================================
% CONSTRAINT STORY: us_constitution_1787__living_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_us_constitution_1787__living_reading, []).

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
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: us_constitution_1787__living_reading
 *   human_readable: Constitutional Meaning as Evolving Aspirational Framework (living reading)
 *   domain: legal/constitutional/political
 *
 * SUMMARY:
 *   The Constitution is treated as an aspirational framework: its text states
 *   commitments (a more perfect union, due process, equal protection) whose
 *   meaning is elaborated as the political community's own commitments
 *   change, with the judiciary announcing what the current meaning is.
 *   Interpretive authority rests on present practice rather than
 *   ratification-era intent, and the recognized rights set expands over time
 *   (privacy, dignity, marriage, speech) through cases rather than through
 *   Article V. The reading's defense is that a 1787 text cannot govern a
 *   society it never imagined without either breaking or becoming an
 *   oligarchy of the dead. Its acknowledged hazard is that the 'evolving
 *   norms' being tracked are discerned by a small credentialed class, which
 *   is where the extraction question concentrates. The constraint is claimed
 *   as tangled_rope and the metrics are authored independently of that claim.
 *
 * KEY AGENTS:
 *   - constitutional_judiciary: agenda setter (institutional / identity_locked) â holds final authority over meaning; the seat to which interpretive gains accrue
 *   - legal_academic_class: beneficiary (organized / mobile) â supplies the theory, trains the bar, collects the prestige
 *   - rights_advocacy_organizations: beneficiary and payer (organized / constrained) â win only when the Court ratifies
 *   - commercial_litigants: beneficiary (powerful / arbitrage) â the same method, better funded
 *   - ordinary_litigants: primary target (powerless / trapped) â bear access and enforcement costs
 *   - democratic_legislatures: target (organized / constrained) â their enactments are the object reviewed
 *   - non_lawyer_public: excluded (powerless / constrained) â nominally sovereign, absent from the conversation
 *   - constitutional_historians: analytical observer (analytical / analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(us_constitution_1787__living_reading, 0.46).
domain_priors:suppression_score(us_constitution_1787__living_reading, 0.55).
domain_priors:theater_ratio(us_constitution_1787__living_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(us_constitution_1787__living_reading, extractiveness, 0.46).
narrative_ontology:constraint_metric(us_constitution_1787__living_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(us_constitution_1787__living_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(us_constitution_1787__living_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(us_constitution_1787__living_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(us_constitution_1787__living_reading, tangled_rope).
narrative_ontology:human_readable(us_constitution_1787__living_reading, "Constitutional Meaning as Evolving Aspirational Framework (living reading)").
narrative_ontology:topic_domain(us_constitution_1787__living_reading, "legal/constitutional/political").

domain_priors:requires_active_enforcement(us_constitution_1787__living_reading).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(us_constitution_1787__living_reading, legal_academic_class).
narrative_ontology:constraint_beneficiary(us_constitution_1787__living_reading, rights_advocacy_organizations).
narrative_ontology:constraint_beneficiary(us_constitution_1787__living_reading, commercial_litigants).
narrative_ontology:constraint_victim(us_constitution_1787__living_reading, ordinary_litigants).
narrative_ontology:constraint_victim(us_constitution_1787__living_reading, democratic_legislatures).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(us_constitution_1787__living_reading, rights_advocacy_organizations).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds final say over what the Constitution means. Nine lifetime appointees decide which claims are recognized, which enactments fall, and how far the text's abstractions reach. Their authority to strike legislation is self-declared and has no explicit textual warrant; it is sustained by the other branches' acquiescence and by the deference of the bar. Leaving is not possible: appointment is for life and the seat is fused with professional identity.
narrative_ontology:constraint_stakeholder(us_constitution_1787__living_reading, constitutional_judiciary, agenda_setter,
    institutional, generational, identity_locked, national).

% Constitutional scholars, law professors, and appellate practitioners produce the interpretive theories the judiciary draws on, train the lawyers who staff the system, and rotate through government and the bench. They collect the returns of interpretive authority (expertise, prestige, mobility) while bearing few of its consequences. Their skills transfer easily to arbitration, corporate practice, or other jurisdictions.
narrative_ontology:constraint_stakeholder(us_constitution_1787__living_reading, legal_academic_class, beneficiary,
    organized, biographical, mobile, national).

% Litigate to expand the recognized rights set. They win only when the Court ratifies their theory, so they build doctrine incrementally and their funding is keyed to visible victories. They both collect from the arrangement (victories, donor support) and pay into it (their claims have no force until an unelected body agrees). Leaving constitutional litigation means leaving the only forum where minority claims can beat majorities.
narrative_ontology:constraint_stakeholder(us_constitution_1787__living_reading, rights_advocacy_organizations, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(us_constitution_1787__living_reading, rights_advocacy_organizations, payer).

% Well-funded firms and trade associations use the same discretionary method to secure outcomes favorable to their principals: limits on regulation, protection of property and contract, expanded speech for money. They can forum-shop, litigate for a decade, and hire the same academics who supply the theory. They can also win through legislation, arbitration, or by moving the activity elsewhere.
narrative_ontology:constraint_stakeholder(us_constitution_1787__living_reading, commercial_litigants, beneficiary,
    powerful, biographical, arbitrage, national).

% Individuals with constitutional claims but without counsel, time, or money. They bear the costs of the arrangement: years of delay, a right that exists only insofar as it can be enforced in court, and a forum whose docket is not built for them. Most never reach a courtroom, and the constitution governs them regardless.
narrative_ontology:constraint_stakeholder(us_constitution_1787__living_reading, ordinary_litigants, payer,
    powerless, biographical, trapped, national).

% Congress and the state legislatures enact the statutes that the judiciary reviews. They lose their enactments to a body they cannot remove, retaining only the blunt instruments of supermajoritarian amendment, jurisdiction regulation, and appointment timing. A single legislature cannot change the arrangement alone; it can only act by coordinating with others.
narrative_ontology:constraint_stakeholder(us_constitution_1787__living_reading, democratic_legislatures, payer,
    organized, generational, constrained, national).

% Has opinions about what the Constitution means and is governed by the answer, but has no standing in the interpretive conversation: no brief, no seat at argument, no share in the theory production the courts rely on. The only channels available are elections that operate on a decade's delay. They would object that the meaning of the document they live under is settled among a credentialed minority.
narrative_ontology:constraint_stakeholder(us_constitution_1787__living_reading, non_lawyer_public, excluded,
    powerless, generational, constrained, national).

% Reconstruct what the founding generation intended and what subsequent practice actually did. Their accounts are used by every interpretive position and they collect from none of them; they are neither paid by the arrangement nor subject to its rulings in any distinctive way. Their work survives whichever theory prevails.
narrative_ontology:constraint_stakeholder(us_constitution_1787__living_reading, constitutional_historians, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(us_constitution_1787__living_reading, constitutional_judiciary).
narrative_ontology:fixing_cost_class(us_constitution_1787__living_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single durable rule of recognition for a large plural polity: it fixes the structure of offices, the procedure for legal change, and a floor of rights that subordinate majorities cannot override, so that citizens, states, and firms can coordinate on what the law is without renegotiating it every time power changes hands.
% TRANSFER_FUNCTION: Moves final authority over the meaning of the fundamental law from electorates, legislatures, and state governments to the federal judiciary and the legal profession that staffs it; the material cost of that transfer lands on litigants who must buy access to the forum.
% ABSENT_VOICES: Non-lawyer citizens have no standing in the interpretive conversation, and the losing party in every constitutional case is absent from the reasoning that disposes of it. They would object that the meaning of the document they are governed by is settled among a credentialed minority. They appear here as the excluded seat non_lawyer_public; this is commentary on where dissent is located, not a correction to any classification.
% DISAPPEARANCE_RATIONALE: If the living reading's authority vanished overnight, the recognized rights set would contract to what the 1787 text and its formal amendments plainly provide. Several settled areas (marriage, privacy, dignity-based equal protection) would return to legislative determination within a term or two, the constitutional bar would reorganize around statutory and state-constitutional work, and amendment politics would intensify. The document would remain; the arrangements built on this reading would not.
% FOUNDING_PROBLEM: A fixed eighteenth-century text has to govern a society its authors could not have imagined. Apply it as written and the polity is ruled by the dead; discard it and the continuity and legitimacy of a written constitution are lost. The living reading was developed to occupy the middle: keep the text as an aspirational frame and let its meaning be elaborated by present institutions.
% FOUNDING_PROBLEM_CORROBORATION: Legal historians, comparative constitutional scholars, and critics from the fixed-meaning camps all corroborate that the problem is real: a 1787 text does govern a transformed society. They dispute the solution, not the problem. Attestation from the living reading's own judiciary and legal academy is discounted as beneficiary-side. No one outside the benefiting parties attests that this method solves the problem better than amendment-based alternatives; that gap is the honest state of the record.
narrative_ontology:disappearance_verdict(us_constitution_1787__living_reading, world_rearranges).
narrative_ontology:founding_problem_status(us_constitution_1787__living_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(us_constitution_1787__living_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(us_constitution_1787__living_reading, 'none', 1).
narrative_ontology:epsilon_provenance(us_constitution_1787__living_reading, 0.46, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(us_constitution_1787__living_reading_tests).
:- end_tests(us_constitution_1787__living_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.46: the arrangement supplies a load-bearing framework (predictable legal change, a rights floor, a channel for amendment) while concentrating interpretive authority in a professional class whose decisions bind the whole polity. Suppression is 0.55 and is structural rather than violent: exit from a constitution is unavailable, Article V's supermajorities make formal revision nearly unreachable, and judicial supremacy forecloses legislative interpretation except at the margins. Theater is 0.38: doctrine, argument, and opinion-writing are real work, but a substantial share of the activity legitimates conclusions reached on other grounds. Accessibility collapse is 0.45 because genuine alternatives remain live (formal amendment, jurisdiction regulation, competing interpretive theories, state constitutionalism), and resistance is 0.60 because an organized political movement is explicitly dedicated to displacing the method. The series run on one shared six-point grid so every metric is authored at every examined moment; the trajectory records high extraction at the founding (slavery, restricted suffrage), a rise through the antebellum and segregation eras, a fall during the mid-century rights expansion, and a rise after 1980 as the expansion consensus broke and the method's authority was contested.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute divergently. The judiciary holds the pen: from that chair the arrangement is coordination maintained in good faith under hard constraints. The legal academic class collects the returns of interpretive authority with almost none of its costs. Ordinary litigants experience the same structure as a gate they cannot pay to pass. Legislatures experience it as a veto over their enactments. The public is nominally sovereign over the document yet has no seat at the interpretive table. The engine computes each seat's type from power and exit; the divergence is the measurement, not an error.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries declared: legal_academic_class (collects the material and status returns of interpretive authority), rights_advocacy_organizations (their claims are realized only through this channel, and they collect the victories), commercial_litigants (same method, better funded, favorable outcomes). Victims declared: ordinary_litigants (bear access, delay, and enforcement costs) and democratic_legislatures (their enactments are the object reviewed). The judiciary is the agenda setter, and it is named as gain_flow because the authority the arrangement extracts demonstrably lands in that seat, even though it does not hold the beneficiary role in the 'collects without running it' sense. The legal academic class is the wider recipient of the same rents. The non-lawyer public is excluded rather than coordinated.
 *
 * MANDATROPHY ANALYSIS:
 *   Mandatrophy would be the case where the mandate (adaptive meaning) is dead but the institution (judicial supremacy) persists. Two positions are defensible. Under the living reading the mandate is live: the mismatch between a 1787 text and a transformed society is not going away. Under its critics the mandate has been displaced: adaptation is accomplished by ordinary legislation and administrative action, and judicial updating is a residual claim by an institution whose distinctive function is gone. The classification does not adjudicate this. The metrics record the structure (coordination plus concentrated authority) and the omega on elite capture records the open question. Because the constraint genuinely coordinates (a rights floor and a stable rule of recognition), calling it pure extraction would be wrong; because the authority is concentrated and unelected, calling it pure coordination would also be wrong.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_us_constitution_1787,
    'Where is the disagreement between this reading and its sibling readings structurally located?',
    'Compare the readings'' structural declarations. Each locates authority differently (present practice, ratification-era intent, textual command plus amendment), while all three accept the same document as canonical. The disagreement is at the locus of interpretive authority, not in the text.',
    'If the disagreement were located in the text itself the readings would be separate constraints with different referents. Because it is located in authority, they share one kernel and one referent and differ in who is declared the authoritative interpreter.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location_us_constitution_1787, conceptual, 'Committer structure: this is one reading of a kernel; the sibling readings relocate authority over the same text.').

omega_variable(
    elite_capture_of_evolving_norms,
    'Does the ''evolving norms'' channel track popular commitments, or the preferences of the professional class that operates it?',
    'Compare constitutional outcomes over the interval against the measured preferences of the legal elite, elected majorities, and the mass public. Where they diverge, attribute the outcome to whichever body''s preference it matches.',
    'If captured, the coordination story is largely cover and the constraint moves toward pure extraction. If it tracks public commitments, the tangled reading holds and the measured extraction is mostly the cost of the coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(elite_capture_of_evolving_norms, empirical, 'Whether evolving meaning tracks the polity or the profession.').

omega_variable(
    aspirational_text_binding_force,
    'Is the aspirational framework a real constraint on interpretation, or a vocabulary that licenses whatever the interpreter prefers?',
    'Test whether outcomes are predictable from the text''s aspirational commitments plus precedent, or only from the interpreter''s ideological priors and appointing coalition.',
    'If the text binds weakly, suppression and accessibility collapse are the operative structure and the coordination function is thin. If it binds, the coordination function is genuine and the extraction is the price of centralized interpretation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(aspirational_text_binding_force, conceptual, 'Whether the aspirational frame constrains or merely licenses.').

omega_variable(
    hermeneutic_versus_institutional_decomposition,
    'Is the evolving-meaning dynamic a natural feature of language (word meaning changes unavoidably) or a constructed institutional choice (a policy of judicial supremacy)?',
    'Separate the hermeneutic fact (semantic drift is unavoidable) from the institutional fact (who is entitled to say what the drifted meaning is). The first is measurable by linguistics and legal history; the second only by institutional analysis.',
    'If treated as one constraint, epsilon changes depending on which is measured. Decomposed, the first is a mountain-like limit and the second a constructed arrangement with beneficiaries and victims.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(hermeneutic_versus_institutional_decomposition, conceptual, 'Whether this is one constraint or two: semantic drift versus authority allocation.').

omega_variable(
    countermajoritarian_cost_valence,
    'Should the invalidation of legislation by an unelected court count as extraction from the polity, or as the price of protecting rights the majority would otherwise take?',
    'Not resolvable by data. It depends on whether one treats majority rule or individual rights as prior. Empirical work can only characterize the distribution of outcomes, not their valence.',
    'If invalidation is protection, the effective extraction is lower than the raw structural measure and the victims list should shrink to those who bear the cost of access. If it is extraction, the victims list as authored stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(countermajoritarian_cost_valence, preference, 'Value question: whether judicial review''s cost is protection or extraction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(us_constitution_1787__living_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(us_c_tr_t0, us_constitution_1787__living_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(us_c_tr_t6, us_constitution_1787__living_reading, theater_ratio, 6, 0.2).
narrative_ontology:measurement(us_c_tr_t12, us_constitution_1787__living_reading, theater_ratio, 12, 0.28).
narrative_ontology:measurement(us_c_tr_t18, us_constitution_1787__living_reading, theater_ratio, 18, 0.32).
narrative_ontology:measurement(us_c_tr_t24, us_constitution_1787__living_reading, theater_ratio, 24, 0.34).
narrative_ontology:measurement(us_c_tr_t30, us_constitution_1787__living_reading, theater_ratio, 30, 0.38).

% Extraction over time
narrative_ontology:measurement(us_c_be_t0, us_constitution_1787__living_reading, base_extractiveness, 0, 0.62).
narrative_ontology:measurement(us_c_be_t6, us_constitution_1787__living_reading, base_extractiveness, 6, 0.68).
narrative_ontology:measurement(us_c_be_t12, us_constitution_1787__living_reading, base_extractiveness, 12, 0.58).
narrative_ontology:measurement(us_c_be_t18, us_constitution_1787__living_reading, base_extractiveness, 18, 0.5).
narrative_ontology:measurement(us_c_be_t24, us_constitution_1787__living_reading, base_extractiveness, 24, 0.34).
narrative_ontology:measurement(us_c_be_t30, us_constitution_1787__living_reading, base_extractiveness, 30, 0.46).

% Suppression requirement over time
narrative_ontology:measurement(us_c_su_t0, us_constitution_1787__living_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(us_c_su_t6, us_constitution_1787__living_reading, suppression_requirement, 6, 0.45).
narrative_ontology:measurement(us_c_su_t12, us_constitution_1787__living_reading, suppression_requirement, 12, 0.55).
narrative_ontology:measurement(us_c_su_t18, us_constitution_1787__living_reading, suppression_requirement, 18, 0.5).
narrative_ontology:measurement(us_c_su_t24, us_constitution_1787__living_reading, suppression_requirement, 24, 0.45).
narrative_ontology:measurement(us_c_su_t30, us_constitution_1787__living_reading, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(us_constitution_1787__living_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(us_constitution_1787__living_reading, us_constitution_1787__originalist_reading).
narrative_ontology:affects_constraint(us_constitution_1787__living_reading, us_constitution_1787__positivist_reading).

% DUAL FORMULATION NOTE:
% Constraint family us_constitution_1787: one kernel, three readings. This story instantiates the living reading; the siblings instantiate fixed-meaning readings over the same text. Epsilon differs across the family because each reading assesses a different arrangement of interpretive authority, not a different document.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

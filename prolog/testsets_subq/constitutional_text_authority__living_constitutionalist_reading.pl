% ============================================================================
% CONSTRAINT STORY: constitutional_text_authority__living_constitutionalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_constitutional_text_authority__living_constitutionalist_reading, []).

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
 *   constraint_id: constitutional_text_authority__living_constitutionalist_reading
 *   human_readable: Living Constitutional Interpretation of Textual Authority
 *   domain: legal/constitutional theory
 *
 * SUMMARY:
 *   The living constitutionalist reading holds that the Constitution's
 *   meaning is not frozen at ratification: the text's great guarantees take
 *   their content from the polity's evolving moral understanding, so that
 *   authority derives from contemporary principles applied to the founders'
 *   enduring commitments. This story models that reading alone, as one
 *   instantiation of the constitutional_text_authority kernel (siblings:
 *   originalist_reading, positivist_reading). Structurally the reading is a
 *   hybrid: it performs a real coordination service (a fixed text governing
 *   changed circumstances without perpetual amendment) while concentrating
 *   interpretive authority in a professional judiciary whose constructions
 *   bind legislatures, states, and dissenting jurists. The claimed type
 *   (tangled_rope) and the authored metrics are independent judgments; the
 *   engine, not this story, decides the seat-level classification.
 *
 * KEY AGENTS:
 *   - appellate_judiciary: primary agenda-setter (institutional/constrained) â construes the text and holds final interpretive authority
 *   - rights_claimants: primary beneficiary (moderate/constrained) â receive enforceable protection when the reading reaches their claim
 *   - originalist_dissenters: payer and rival reading's holders (organized/constrained) â bound by constructions they reject in method
 *   - state_legislatures: payer (organized/constrained) â enactments invalidated by expanded guarantees
 *   - legal_academy: beneficiary (organized/mobile) â supplies doctrine, can migrate between readings
 *   - popular_constitutional_movements: excluded (organized/trapped) â press claims that courts often do not hear
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(constitutional_text_authority__living_constitutionalist_reading, 0.42).
domain_priors:suppression_score(constitutional_text_authority__living_constitutionalist_reading, 0.55).
domain_priors:theater_ratio(constitutional_text_authority__living_constitutionalist_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(constitutional_text_authority__living_constitutionalist_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(constitutional_text_authority__living_constitutionalist_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(constitutional_text_authority__living_constitutionalist_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(constitutional_text_authority__living_constitutionalist_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(constitutional_text_authority__living_constitutionalist_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(constitutional_text_authority__living_constitutionalist_reading, tangled_rope).
narrative_ontology:human_readable(constitutional_text_authority__living_constitutionalist_reading, "Living Constitutional Interpretation of Textual Authority").
narrative_ontology:topic_domain(constitutional_text_authority__living_constitutionalist_reading, "legal/constitutional theory").

domain_priors:requires_active_enforcement(constitutional_text_authority__living_constitutionalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(constitutional_text_authority__living_constitutionalist_reading, '4d2b4da7-6868-4cad-96bc-86f5436578aa').
narrative_ontology:cs_kernel_codification('4d2b4da7-6868-4cad-96bc-86f5436578aa', fixed_text).
narrative_ontology:cs_authority_grounding('4d2b4da7-6868-4cad-96bc-86f5436578aa', practice).
narrative_ontology:cs_interpretation_layer_present('4d2b4da7-6868-4cad-96bc-86f5436578aa').
narrative_ontology:cs_reading_relation('4d2b4da7-6868-4cad-96bc-86f5436578aa', constitutional_text_authority__originalist_reading, coexists_with).
narrative_ontology:cs_reading_relation('4d2b4da7-6868-4cad-96bc-86f5436578aa', constitutional_text_authority__positivist_reading, influences).
narrative_ontology:cs_axiom('4d2b4da7-6868-4cad-96bc-86f5436578aa', foundational, evolving_meaning_of_great_guarantees).
narrative_ontology:cs_axiom_status(evolving_meaning_of_great_guarantees, holdable).
narrative_ontology:cs_axiom_grounding('4d2b4da7-6868-4cad-96bc-86f5436578aa', evolving_meaning_of_great_guarantees, deontological).
narrative_ontology:cs_axiom('4d2b4da7-6868-4cad-96bc-86f5436578aa', secondary, judicial_adaptation_preserves_constitutional_legitimacy).
narrative_ontology:cs_axiom_status(judicial_adaptation_preserves_constitutional_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('4d2b4da7-6868-4cad-96bc-86f5436578aa', judicial_adaptation_preserves_constitutional_legitimacy, instrumental).
narrative_ontology:cs_reference_frame('4d2b4da7-6868-4cad-96bc-86f5436578aa', evolving_moral_consensus_framework).
narrative_ontology:cs_drift_state('4d2b4da7-6868-4cad-96bc-86f5436578aa', contemporary_originalist_mobilization, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('4d2b4da7-6868-4cad-96bc-86f5436578aa', '').
narrative_ontology:cs_kernel_id(constitutional_text_authority__living_constitutionalist_reading, constitutional_text_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(constitutional_text_authority__living_constitutionalist_reading, appellate_judiciary).
narrative_ontology:constraint_beneficiary(constitutional_text_authority__living_constitutionalist_reading, rights_claimants).
narrative_ontology:constraint_victim(constitutional_text_authority__living_constitutionalist_reading, originalist_dissenters).
narrative_ontology:constraint_victim(constitutional_text_authority__living_constitutionalist_reading, state_legislatures).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(constitutional_text_authority__living_constitutionalist_reading, legal_academy).
narrative_ontology:constraint_vindicates(constitutional_text_authority__living_constitutionalist_reading, unenumerated_rights_doctrine).
narrative_ontology:constraint_vindicates(constitutional_text_authority__living_constitutionalist_reading, evolving_meaning_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the final word in cases and controversies over what the Constitution requires. Decides whether the text's open clauses reach circumstances the founding generation never faced, and writes opinions that must justify each result in the text's own language. Its authority depends on the other branches and the public continuing to accept its judgments; individual justices can retire, but the institution cannot step outside the role.
narrative_ontology:constraint_stakeholder(constitutional_text_authority__living_constitutionalist_reading, appellate_judiciary, agenda_setter,
    institutional, generational, constrained, national).

% Bring cases asserting that a guarantee, read against present moral understanding, protects an interest the text's drafters did not name. When the court agrees they receive enforceable protection against the state; when it does not they receive a final answer that closes the question for years. Their prospects depend on how the court reads the moment's values, and they have no forum that bypasses it.
narrative_ontology:constraint_stakeholder(constitutional_text_authority__living_constitutionalist_reading, rights_claimants, beneficiary,
    moderate, biographical, constrained, national).

% Argue that the Constitution's meaning was settled at ratification and that judges who update it are imposing their own values. They hold seats on the same bench and in the academy, win or lose cases, and must obey judgments they regard as illegitimate in method. Their route to changing the rule is appointment politics and public argument, both slow and uncertain; they cannot leave the system they contest.
narrative_ontology:constraint_stakeholder(constitutional_text_authority__living_constitutionalist_reading, originalist_dissenters, payer,
    organized, generational, constrained, national).

% Enact policy as the Constitution allows. When a guarantee is read to expand, their statutes and ballot measures are invalidated and their future choices are bounded by doctrine they had no hand in writing. Their formal remedy is amendment, which requires supermajorities across institutions that rarely align, or the hope that the court changes composition.
narrative_ontology:constraint_stakeholder(constitutional_text_authority__living_constitutionalist_reading, state_legislatures, payer,
    organized, generational, constrained, regional).

% Supplies the theories, histories, and frameworks that judges adopt and debate. The living reading created a central research agenda for constitutional law; individual scholars move among theories as evidence and fashion change, and the profession's standing does not depend on which reading prevails.
narrative_ontology:constraint_stakeholder(constitutional_text_authority__living_constitutionalist_reading, legal_academy, beneficiary,
    organized, generational, mobile, national).

% Press constitutional claims through protest, elections, and public argument rather than through the bar. When courts treat their claims as unavailable or decline review, their constitutional voice never reaches the doctrine-setting conversation. They can influence appointments over generations but rarely the meaning of the text in a given case.
narrative_ontology:constraint_stakeholder(constitutional_text_authority__living_constitutionalist_reading, popular_constitutional_movements, excluded,
    organized, generational, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(constitutional_text_authority__living_constitutionalist_reading, appellate_judiciary).
narrative_ontology:fixing_cost_class(constitutional_text_authority__living_constitutionalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared method for settling what a fixed constitutional text requires under changed circumstances, so that branches, states, and citizens can coordinate on one meaning without perpetual amendment, and so that constitutional legitimacy survives the divergence between founding-era expectations and present conditions.
% TRANSFER_FUNCTION: Moves interpretive authority over constitutional meaning from legislatures, states, and the ratifying public to courts and the professional interpreters who supply their doctrine; distributes enforceable protections to claimants who prevail; and places the costs of overridden enactments on the states and on jurists whose reading loses.
% ABSENT_VOICES: The ratifying public and the states are absent from the interpretive conversation except through the near-unreachable amendment route; popular constitutional movements are absent whenever courts find their claims non-justiciable or refuse review; future generations, in whose name the reading claims to speak, cannot be present at all.
% DISAPPEARANCE_RATIONALE: Overnight disappearance would strand a century of doctrines resting on evolving meaning (substantive due process descendants, equal protection expansions, incorporation), return large policy domains to state legislatures, and shift constitutional dispute into electoral and amendment channels. The bench, the bar, organized litigants, and the party agenda would all reorganize around a different authority.
% FOUNDING_PROBLEM: A fixed text must govern a society whose moral understanding and circumstances change faster than the amendment process can respond: how does constitutional order remain binding and legitimate across generations that no longer share the founders' assumptions?
% FOUNDING_PROBLEM_CORROBORATION: Judges of every reading attest the need to apply the text to novel circumstances; historians and constitutional scholars outside the judiciary document the amendment-rate asymmetry (twenty-seven amendments in two centuries against thousands of judicial constructions); originalist scholars corroborate that the problem is live while disputing this reading's solution. No one outside the judiciary attests that the living reading's specific method is uniquely required.
narrative_ontology:disappearance_verdict(constitutional_text_authority__living_constitutionalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(constitutional_text_authority__living_constitutionalist_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(constitutional_text_authority__living_constitutionalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-07',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(constitutional_text_authority__living_constitutionalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(constitutional_text_authority__living_constitutionalist_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(constitutional_text_authority__living_constitutionalist_reading_tests).
:- end_tests(constitutional_text_authority__living_constitutionalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.42: interpretive authority over constitutional meaning is exercised by an institution that does not bear the policy costs, and the reach of unenumerated-rights doctrine and the rate of invalidation grew substantially across the series (0.20 at the founding era, peaking at 0.46 in the rights-expansion era, 0.42 today under repudiation pressure). Suppression (0.55) is moderate-high and raw: it is not scaled by scope in the engine, and it reflects the structural fact that non-judicial interpreters have no exit from judicial supremacy except the supermajoritarian amendment route. Theater rises toward 0.38 as the ritual of textual justification increasingly accompanies value-based outcomes; it dipped at the New Deal crisis when the mismatch between claim and function became publicly untenable. Resistance is 0.62 because the reading faces an organized, generational rival movement contesting both its method and its legitimacy. All three temporal series share one time grid (0, 10, 20, 30, 40, 50, 60) so that no metric's end-state is back-filled into earlier rows; each value is an independent judgment at that point.
 *
 * PERSPECTIVAL GAP:
 *   From the bench the same practice reads as fidelity to the text's purposes and preservation of constitutional legitimacy; from an originalist seat it reads as displacement of enacted meaning by judicial preference; from a state legislature it reads as policy expropriation; from a prevailing claimant it reads as protection. These are seat-relative experiences of one structure, computed by the engine from declared powers, exits, and roles rather than asserted here.
 *
 * DIRECTIONALITY LOGIC:
 *   The appellate judiciary sits near the beneficiary end (low d): it exercises interpretive authority and accrues institutional standing, even though it administers the constraint. Rights claimants also sit beneficiary-side: the reading's central promise is enforceable protection for interests the text does not name. Originalist dissenters and state legislatures sit nearer the target end (high d): they are bound by constructions they did not author and cannot exit, though the dissenters' organized power and the states' policy resources modulate how much of the extraction actually reaches them. Exit modulation matters: the academy is mobile (low d, it can switch readings), while popular movements are trapped outside the conversation (high d).
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (fixed text, changing society) is still live, so by that test the reading's mandate has not obviously outlived its function. The mandatrophic risk sits one layer down: judicial supremacy over meaning could persist after the coordination need it serves could be met by other arrangements (legislative interpretation, popular amendment, state-level variation). Because the beneficiaries (judiciary, prevailing claimants) are concentrated and the payers diffuse, the equilibrium is stable even where the coordination justification thins. That is exactly what the countermajoritarian_extraction omega leaves open rather than settling.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This constraint is one reading of the constitutional_text_authority kernel; how much of its classification rests on the living reading''s premise rather than on facts shared by the sibling readings?',
    'Compare this story with the originalist_reading and positivist_reading siblings over the same referent; the structural elements that differ (source of meaning, beneficiary set, exit options of non-judicial interpreters) locate the disagreement.',
    'If the extractive structure is shared across readings, it belongs to the kernel (judicial authority over the text) rather than to the living reading; if unique to living interpretation, the reading itself bears it.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Kernel-reading under-determination: the disagreement is located at the source of constitutional meaning (contemporary values vs. ratification history vs. formal enactment).').

omega_variable(
    countermajoritarian_extraction,
    'Is updating constitutional meaning by contemporary values a coordination service that protects long-term commitments, or extraction of policy authority from electoral majorities?',
    'Compare outcomes across jurisdictions and eras: whether living-reading outcomes track durable public opinion or move against it; count amendment attempts blocked and policies invalidated.',
    'If a coordination service, extraction is low and the constraint sits closer to rope; if extraction, the countermajoritarian structure dominates the classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(countermajoritarian_extraction, empirical, 'Whether judicial updating coordinates or extracts.').

omega_variable(
    value_baseline_indeterminacy,
    'Which contemporary values count as authoritative: elite professional consensus, durable majority opinion, or mobilized minority claims?',
    'Track decisions against measured public opinion and against professional consensus over time; the cases where they diverge identify the operative baseline.',
    'Determines whether the reading''s beneficiary set is rights claimants broadly or the professional class that supplies the values.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(value_baseline_indeterminacy, conceptual, 'The ''contemporary values'' baseline is unspecified and shifts the beneficiary structure.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(constitutional_text_authority__living_constitutionalist_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cons_tr_t0, constitutional_text_authority__living_constitutionalist_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(cons_tr_t10, constitutional_text_authority__living_constitutionalist_reading, theater_ratio, 10, 0.14).
narrative_ontology:measurement(cons_tr_t20, constitutional_text_authority__living_constitutionalist_reading, theater_ratio, 20, 0.22).
narrative_ontology:measurement(cons_tr_t30, constitutional_text_authority__living_constitutionalist_reading, theater_ratio, 30, 0.34).
narrative_ontology:measurement(cons_tr_t40, constitutional_text_authority__living_constitutionalist_reading, theater_ratio, 40, 0.26).
narrative_ontology:measurement(cons_tr_t50, constitutional_text_authority__living_constitutionalist_reading, theater_ratio, 50, 0.3).
narrative_ontology:measurement(cons_tr_t60, constitutional_text_authority__living_constitutionalist_reading, theater_ratio, 60, 0.38).

% Extraction over time
narrative_ontology:measurement(cons_be_t0, constitutional_text_authority__living_constitutionalist_reading, base_extractiveness, 0, 0.2).
narrative_ontology:measurement(cons_be_t10, constitutional_text_authority__living_constitutionalist_reading, base_extractiveness, 10, 0.24).
narrative_ontology:measurement(cons_be_t20, constitutional_text_authority__living_constitutionalist_reading, base_extractiveness, 20, 0.31).
narrative_ontology:measurement(cons_be_t30, constitutional_text_authority__living_constitutionalist_reading, base_extractiveness, 30, 0.37).
narrative_ontology:measurement(cons_be_t40, constitutional_text_authority__living_constitutionalist_reading, base_extractiveness, 40, 0.33).
narrative_ontology:measurement(cons_be_t50, constitutional_text_authority__living_constitutionalist_reading, base_extractiveness, 50, 0.46).
narrative_ontology:measurement(cons_be_t60, constitutional_text_authority__living_constitutionalist_reading, base_extractiveness, 60, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(cons_su_t0, constitutional_text_authority__living_constitutionalist_reading, suppression_requirement, 0, 0.15).
narrative_ontology:measurement(cons_su_t10, constitutional_text_authority__living_constitutionalist_reading, suppression_requirement, 10, 0.22).
narrative_ontology:measurement(cons_su_t20, constitutional_text_authority__living_constitutionalist_reading, suppression_requirement, 20, 0.3).
narrative_ontology:measurement(cons_su_t30, constitutional_text_authority__living_constitutionalist_reading, suppression_requirement, 30, 0.36).
narrative_ontology:measurement(cons_su_t40, constitutional_text_authority__living_constitutionalist_reading, suppression_requirement, 40, 0.42).
narrative_ontology:measurement(cons_su_t50, constitutional_text_authority__living_constitutionalist_reading, suppression_requirement, 50, 0.48).
narrative_ontology:measurement(cons_su_t60, constitutional_text_authority__living_constitutionalist_reading, suppression_requirement, 60, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(constitutional_text_authority__living_constitutionalist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(constitutional_text_authority__living_constitutionalist_reading, constitutional_text_authority__originalist_reading).
narrative_ontology:affects_constraint(constitutional_text_authority__living_constitutionalist_reading, constitutional_text_authority__positivist_reading).

% DUAL FORMULATION NOTE:
% The constitutional_text_authority kernel decomposes into three readings linked as a family: originalist_reading, living_constitutionalist_reading, and positivist_reading. They share the referent (the authority of the constitutional text) but instantiate different constraints with different epsilon values and different beneficiary structures. Edges record that a shift in one reading's legitimacy conditions propagates to the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: npt_treaty_text__withdrawal_threshold_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_npt_treaty_text__withdrawal_threshold_reading, []).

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
 *   constraint_id: npt_treaty_text__withdrawal_threshold_reading
 *   human_readable: NPT Article X Withdrawal Threshold: Exit-Price Calibration
 *   domain: international_law/arms_control/treaty_interpretation
 *
 * SUMMARY:
 *   Article X of the NPT gives each party the right to withdraw if it
 *   'decides that extraordinary events ... have jeopardized the supreme
 *   interests of its country', on three months' notice to the other parties
 *   and to the Security Council. The text does not say who judges whether the
 *   events are extraordinary or the interests supreme. One reading treats the
 *   clause as a calibrated threshold: withdrawal should be substantiated and
 *   reviewed, because an unconstrained exit empties the regime (regime
 *   stability priority). Another treats it as a self-judging sovereign
 *   determination: the state decides, the notice is the only formality, and
 *   any higher bar is a trap (sovereignty preservation priority). The 2003
 *   DPRK notice was never adjudicated, so both readings cite the same event.
 *   This story is one reading of the npt_treaty_text kernel (the
 *   withdrawal_threshold_reading); the nws_reading and nnws_reading locate
 *   the same text's contest elsewhere. The authored metrics describe the
 *   ambiguity's actual operation rather than the text's promise: extraction
 *   is moderate, enforcement is real, and a substantial share of activity is
 *   performative review-conference maintenance.
 *
 * KEY AGENTS:
 *   - nuclear_weapon_states: Agenda setter and beneficiary (institutional/arbitrage) - administer the interpretation, retain the arsenals
 *   - non_nuclear_weapon_states_parties: Primary target (organized/constrained) - bear restraint and safeguards
 *   - threshold_states: Beneficiary (organized/constrained) - collect option value from exit-option credibility
 *   - dprk_withdrawing_state: Beneficiary of the precedent (organized/constrained) - exited in 2003, never adjudicated
 *   - un_security_council: Authority seat (institutional/mobile) - receives notices, has never adjudicated one
 *   - iaea_secretariat: Observer (institutional/constrained) - verification continuity it cannot decide
 *   - non_party_nuclear_states: Excluded (powerful/mobile) - outside the text, inside the consequences
 *   - disarmed_assurance_dependent_states: Target (moderate/constrained) - depend on assurances the ambiguity makes contingent
 *   - disarmament_coalition_ngos: Excluded (organized/constrained) - advocate a conditional threshold without a vote
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(npt_treaty_text__withdrawal_threshold_reading, 0.48).
domain_priors:suppression_score(npt_treaty_text__withdrawal_threshold_reading, 0.45).
domain_priors:theater_ratio(npt_treaty_text__withdrawal_threshold_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(npt_treaty_text__withdrawal_threshold_reading, extractiveness, 0.48).
narrative_ontology:constraint_metric(npt_treaty_text__withdrawal_threshold_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(npt_treaty_text__withdrawal_threshold_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(npt_treaty_text__withdrawal_threshold_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(npt_treaty_text__withdrawal_threshold_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(npt_treaty_text__withdrawal_threshold_reading, tangled_rope).
narrative_ontology:human_readable(npt_treaty_text__withdrawal_threshold_reading, "NPT Article X Withdrawal Threshold: Exit-Price Calibration").
narrative_ontology:topic_domain(npt_treaty_text__withdrawal_threshold_reading, "international_law/arms_control/treaty_interpretation").

domain_priors:requires_active_enforcement(npt_treaty_text__withdrawal_threshold_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(npt_treaty_text__withdrawal_threshold_reading, '0440c9f6-75e3-40e5-a381-4ac3357a7cd9').
narrative_ontology:cs_kernel_codification('0440c9f6-75e3-40e5-a381-4ac3357a7cd9', fixed_text).
narrative_ontology:cs_authority_grounding('0440c9f6-75e3-40e5-a381-4ac3357a7cd9', distributed).
narrative_ontology:cs_reading_relation('0440c9f6-75e3-40e5-a381-4ac3357a7cd9', npt_treaty_text__nws_reading, influences).
narrative_ontology:cs_reading_relation('0440c9f6-75e3-40e5-a381-4ac3357a7cd9', npt_treaty_text__nnws_reading, coexists_with).
narrative_ontology:cs_axiom('0440c9f6-75e3-40e5-a381-4ac3357a7cd9', foundational, article_x_threshold_is_legally_cognizable).
narrative_ontology:cs_axiom_status(article_x_threshold_is_legally_cognizable, holdable).
narrative_ontology:cs_axiom_grounding('0440c9f6-75e3-40e5-a381-4ac3357a7cd9', article_x_threshold_is_legally_cognizable, conventional).
narrative_ontology:cs_axiom('0440c9f6-75e3-40e5-a381-4ac3357a7cd9', secondary, exit_option_credibility_sustains_the_bargain).
narrative_ontology:cs_axiom_status(exit_option_credibility_sustains_the_bargain, holdable).
narrative_ontology:cs_axiom_grounding('0440c9f6-75e3-40e5-a381-4ac3357a7cd9', exit_option_credibility_sustains_the_bargain, instrumental).
narrative_ontology:cs_reference_frame('0440c9f6-75e3-40e5-a381-4ac3357a7cd9', conditional_exit_framework).
narrative_ontology:cs_drift_state('0440c9f6-75e3-40e5-a381-4ac3357a7cd9', post_dprk_withdrawal, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('0440c9f6-75e3-40e5-a381-4ac3357a7cd9', '').
narrative_ontology:cs_kernel_id(npt_treaty_text__withdrawal_threshold_reading, npt_treaty_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(npt_treaty_text__withdrawal_threshold_reading, nuclear_weapon_states).
narrative_ontology:constraint_beneficiary(npt_treaty_text__withdrawal_threshold_reading, threshold_states).
narrative_ontology:constraint_beneficiary(npt_treaty_text__withdrawal_threshold_reading, dprk_withdrawing_state).
narrative_ontology:constraint_victim(npt_treaty_text__withdrawal_threshold_reading, non_nuclear_weapon_states_parties).
narrative_ontology:constraint_victim(npt_treaty_text__withdrawal_threshold_reading, disarmed_assurance_dependent_states).
narrative_ontology:constraint_vindicates(npt_treaty_text__withdrawal_threshold_reading, unilateral_withdrawal_determination).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The five recognized nuclear-armed parties, who hold permanent Security Council seats and include the treaty's depositaries. They argue that a withdrawal notice should be judged against the treaty's object and purpose and reviewed by other parties before it takes effect, while never having faced such a review themselves. They keep their arsenals under the same text that others may invoke Article X to leave, and the exit price they defend determines how much disarmament pressure reaches them.
narrative_ontology:constraint_stakeholder(npt_treaty_text__withdrawal_threshold_reading, nuclear_weapon_states, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(npt_treaty_text__withdrawal_threshold_reading, nuclear_weapon_states, beneficiary).

% The majority of parties. They forgo nuclear weapons, accept safeguards, and watch a state that left keep a program while nuclear-armed parties remain inside. Whether the exit price is high or low decides whether their restraint is reciprocal or one-sided. Leaving would forfeit assurances and invite sanctions; staying accepts the ambiguity, so they press the threshold question at every review conference.
narrative_ontology:constraint_stakeholder(npt_treaty_text__withdrawal_threshold_reading, non_nuclear_weapon_states_parties, payer,
    organized, generational, constrained, global).

% Iran, and the latent-capability states around Japan and South Korea. None intends to leave today, but the credibility of the exit option is a bargaining asset: a threshold too high removes their leverage, a threshold too low invites a race next door. They collect concessions from the regime and from their rivals simply by keeping the option alive, without ever running the treaty machinery.
narrative_ontology:constraint_stakeholder(npt_treaty_text__withdrawal_threshold_reading, threshold_states, beneficiary,
    organized, biographical, constrained, regional).

% Announced withdrawal in 2003 and was never formally told whether the notice was valid. It kept its program, absorbed years of sanctions, and now serves as the precedent both readings cite: the high-threshold side says its exit should not have taken effect, the low-threshold side says it did and the regime survived. It bears sanctions while holding the option value the ambiguity creates.
narrative_ontology:constraint_stakeholder(npt_treaty_text__withdrawal_threshold_reading, dprk_withdrawing_state, beneficiary,
    organized, biographical, constrained, regional).

% Receives Article X notices and has never adjudicated one. Its permanent members include the depositaries and the states most invested in the stability reading. It can convene, issue a statement, or do nothing; doing nothing leaves the threshold where practice put it, which is itself a decision about the threshold.
narrative_ontology:constraint_stakeholder(npt_treaty_text__withdrawal_threshold_reading, un_security_council, agenda_setter,
    institutional, generational, mobile, global).

% Verifies safeguards and ends them when a state leaves. It reports to its Board and to the Council but has no authority over whether a withdrawal is valid. Its continuity of access depends on a legal question it cannot answer, and its records are the main factual trace of what actually happened.
narrative_ontology:constraint_stakeholder(npt_treaty_text__withdrawal_threshold_reading, iaea_secretariat, observer,
    institutional, biographical, constrained, global).

% India, Pakistan, and Israel never joined and are not bound by Article X. They read whether the exit price is high or low as a signal of how durable the non-proliferation norm is, and their own restraint or expansion responds to what the parties do. They have no seat in the interpretation but every reason to hold a view.
narrative_ontology:constraint_stakeholder(npt_treaty_text__withdrawal_threshold_reading, non_party_nuclear_states, excluded,
    powerful, generational, mobile, global).

% States that gave up weapons or inherited Soviet arsenals under security assurances, such as Ukraine, Kazakhstan, and South Africa. The exit option that protects threshold states is not available to them in the same way; their security rests on assurances that the withdrawal ambiguity makes contingent. They carry the cost of a regime whose exit clause protects those who never disarmed.
narrative_ontology:constraint_stakeholder(npt_treaty_text__withdrawal_threshold_reading, disarmed_assurance_dependent_states, payer,
    moderate, generational, constrained, regional).

% Civil-society coalitions that attend the review conferences and argue that any withdrawal threshold should be tied to disarmament progress. They have no vote and no seat where the threshold is applied, but they document the costs and keep the question from closing.
narrative_ontology:constraint_stakeholder(npt_treaty_text__withdrawal_threshold_reading, disarmament_coalition_ngos, excluded,
    organized, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(npt_treaty_text__withdrawal_threshold_reading, nuclear_weapon_states).
narrative_ontology:fixing_cost_class(npt_treaty_text__withdrawal_threshold_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides shared assurance that non-acquisition is verified and that membership is voluntary: states join a restraint regime because they can leave, and other states can trust restraint because they can verify it.
% TRANSFER_FUNCTION: Moves restraint from non-nuclear parties, who forgo weapons and accept safeguards, to nuclear-armed parties, who keep their arsenals while the exit option disciplines demands for disarmament; the same ambiguity also moves bargaining leverage to states that can credibly leave.
% ABSENT_VOICES: Non-party nuclear states and disarmed states that gave up programs are absent from the threshold debate; the latter would argue that exit-option credibility is hollow for those who already disarmed, and that what they received was assurances, not a withdrawal right. Civil-society coalitions attend but have no vote.
% DISAPPEARANCE_RATIONALE: If Article X vanished, membership would become irrevocable. States that condition membership on an exit right would renegotiate or stay out, and the regime would become a different instrument with different membership. The verification architecture would survive, but the voluntary-membership premise would not.
% FOUNDING_PROBLEM: A prohibition regime of indefinite duration has to reconcile two things: states will not join if they cannot leave, and the regime is empty if they can leave at will. Article X was written to hold both.
% FOUNDING_PROBLEM_CORROBORATION: The DPRK notice attests the problem from practice; the IAEA attests that safeguards ended on notice with no adjudication of validity; states at the review conferences attest it from both directions. No authority has ever ruled on the threshold, so which reading is correct is corroborated by no one with the power to decide it.
narrative_ontology:disappearance_verdict(npt_treaty_text__withdrawal_threshold_reading, world_rearranges).
narrative_ontology:founding_problem_status(npt_treaty_text__withdrawal_threshold_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(npt_treaty_text__withdrawal_threshold_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(npt_treaty_text__withdrawal_threshold_reading, 'none', 1).
narrative_ontology:epsilon_provenance(npt_treaty_text__withdrawal_threshold_reading, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(npt_treaty_text__withdrawal_threshold_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(npt_treaty_text__withdrawal_threshold_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(npt_treaty_text__withdrawal_threshold_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type is tangled_rope: the arrangement solves a real coordination problem (a verifiable non-acquisition norm with a safety valve that makes membership voluntary) while extracting from the compliant majority through the same clause. Extractiveness 0.48: the ambiguity transfers restraint from non-nuclear parties to the beneficiaries without reciprocal movement. Suppression 0.45: the cost of exit is enforced by sanctions and by the loss of assurances rather than by the text itself. Theater 0.40: the review process debates a threshold it has no mechanism to set. Accessibility collapse 0.50: states can exit, but no comparable security architecture receives them. Resistance 0.55: non-nuclear parties, threshold states, and civil society contest the threshold from different directions. The measurement series share one time grid (0, 6, 12, 18, 24, 30) so no metric is sampled at a point another metric lacks, and the series end at the authored scalars.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the clause is a stability device to be read narrowly; from the compliant majority's seat it is the only leverage they have, read broadly in principle and resented in practice; from the threshold states' seat both readings are instruments and the ambiguity itself is the asset. The engine computes these divergences from power, exit, and the beneficiary/victim declarations; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Nuclear-armed states sit near the beneficiary end: they administer the interpretation, hold the weapons the regime protects, and bear no exit cost. Threshold states also sit toward the beneficiary end but with constrained exit: they collect option value without running anything. Compliant non-nuclear parties and disarmed assurance-dependent states sit toward the target end: they bear restraint, and their exit is either costly or effectively unavailable. The withdrawing state is a beneficiary of the low-threshold precedent while bearing sanctions, which is why its seat is analytically dual but is declared a beneficiary here. The Security Council and the IAEA sit at the authority and observer seats with no extraction either way.
 *
 * MANDATROPHY ANALYSIS:
 *   Calling this a rope would mistake a genuine coordination function for the whole structure: the verification norm is real, but the exit-price ambiguity is not a neutral coordination device, since it distributes option value to the armed and the threshold states while the compliant majority carries the restraint. Calling it a snare would mistake the structure for pure extraction: the regime does coordinate assurance, most states do stay, and the exit option is a real reason they joined. Tangled rope records both, since coordination and asymmetric extraction run through the same clause. The genealogy question matters: if the founding problem were dead, the persistence of the debate would be theater and the piton reading would be right; the DPRK precedent and the hedging states attest it is live.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'Which reading of the npt_treaty_text kernel is this, and what would a sibling reading change structurally?',
    'Compare against the sibling reading files (nws_reading, nnws_reading) authored against the same kernel; each locates the disagreement in a different structural element.',
    'A sibling relocates epsilon: the nws_reading assesses obligation asymmetry, the nnws_reading the conditionality of restraint, and this reading the exit-price calibration. Classifications are not comparable across readings without this mapping.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Kernel-reading identity and the structural delta to sibling readings.').

omega_variable(
    threshold_location_under_determination,
    'Where does the Article X threshold actually sit: a high, substantiated bar (regime stability priority) or a low, self-judging sovereign determination (sovereignty preservation priority)?',
    'Travaux preparatoires, review-conference records, depositary correspondence, and any Security Council or ICJ determination on a notice of withdrawal.',
    'If the high threshold is correct, the withdrawing state''s exit was unlawful and the extraction falls on it; if the low threshold is correct, the extraction falls on the compliant majority and the stability claim is aspirational.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(threshold_location_under_determination, conceptual, 'The location of the withdrawal threshold in the text and practice.').

omega_variable(
    dprk_withdrawal_validity,
    'Was the 2003 notice of withdrawal legally effective, and what did the IAEA and the Security Council actually decide?',
    'Examine the IAEA Board resolutions, the 1993-94 crisis correspondence, the 2003 notice, and the Security Council statements of 2006 and 2009 that never ruled on validity.',
    'If the withdrawal is treated as effective, practice has settled the threshold low regardless of the text; if the notice is treated as defective, the high-threshold reading gains the precedent.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(dprk_withdrawal_validity, empirical, 'The legal status of the DPRK withdrawal and the institutional response to it.').

omega_variable(
    regime_stability_vs_sovereignty_weighting,
    'Which value should the threshold serve when they conflict: regime stability or sovereign exit?',
    'Normative deliberation among the parties; no empirical measurement settles it.',
    'Determines whether the ambiguity is a coordination defect to be repaired or a deliberate safety valve to be preserved.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(regime_stability_vs_sovereignty_weighting, preference, 'The value weighting between stability and sovereignty in the threshold.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(npt_treaty_text__withdrawal_threshold_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(npt__tr_t0, npt_treaty_text__withdrawal_threshold_reading, theater_ratio, 0, 0.25).
narrative_ontology:measurement(npt__tr_t6, npt_treaty_text__withdrawal_threshold_reading, theater_ratio, 6, 0.28).
narrative_ontology:measurement(npt__tr_t12, npt_treaty_text__withdrawal_threshold_reading, theater_ratio, 12, 0.3).
narrative_ontology:measurement(npt__tr_t18, npt_treaty_text__withdrawal_threshold_reading, theater_ratio, 18, 0.33).
narrative_ontology:measurement(npt__tr_t24, npt_treaty_text__withdrawal_threshold_reading, theater_ratio, 24, 0.36).
narrative_ontology:measurement(npt__tr_t30, npt_treaty_text__withdrawal_threshold_reading, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(npt__be_t0, npt_treaty_text__withdrawal_threshold_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(npt__be_t6, npt_treaty_text__withdrawal_threshold_reading, base_extractiveness, 6, 0.42).
narrative_ontology:measurement(npt__be_t12, npt_treaty_text__withdrawal_threshold_reading, base_extractiveness, 12, 0.43).
narrative_ontology:measurement(npt__be_t18, npt_treaty_text__withdrawal_threshold_reading, base_extractiveness, 18, 0.45).
narrative_ontology:measurement(npt__be_t24, npt_treaty_text__withdrawal_threshold_reading, base_extractiveness, 24, 0.46).
narrative_ontology:measurement(npt__be_t30, npt_treaty_text__withdrawal_threshold_reading, base_extractiveness, 30, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(npt__su_t0, npt_treaty_text__withdrawal_threshold_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(npt__su_t6, npt_treaty_text__withdrawal_threshold_reading, suppression_requirement, 6, 0.32).
narrative_ontology:measurement(npt__su_t12, npt_treaty_text__withdrawal_threshold_reading, suppression_requirement, 12, 0.35).
narrative_ontology:measurement(npt__su_t18, npt_treaty_text__withdrawal_threshold_reading, suppression_requirement, 18, 0.38).
narrative_ontology:measurement(npt__su_t24, npt_treaty_text__withdrawal_threshold_reading, suppression_requirement, 24, 0.42).
narrative_ontology:measurement(npt__su_t30, npt_treaty_text__withdrawal_threshold_reading, suppression_requirement, 30, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(npt_treaty_text__withdrawal_threshold_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(npt_treaty_text__withdrawal_threshold_reading, nws_reading).
narrative_ontology:affects_constraint(npt_treaty_text__withdrawal_threshold_reading, nnws_reading).

% DUAL FORMULATION NOTE:
% The npt_treaty_text kernel decomposes into readings that share a text but not a structural referent: the nws_reading assesses the obligation asymmetry, the nnws_reading the conditionality of restraint, and this reading the exit-price calibration. Each is epsilon-invariant on its own referent; cross-reading comparison should join on the kernel id rather than average epsilon.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: fourteenth_amendment_equal_protection__formal_equality_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_fourteenth_amendment_equal_protection__formal_equality_reading, []).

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
 *   constraint_id: fourteenth_amendment_equal_protection__formal_equality_reading
 *   human_readable: Fourteenth Amendment Equal Protection - Formal Equality (Anticlassification) Reading
 *   domain: constitutional_law/civil_rights
 *
 * SUMMARY:
 *   The Equal Protection Clause is a kernel: a single persisting commitment
 *   that different parties read differently. This story instantiates the
 *   formal equality (anticlassification) reading. On this reading the Clause
 *   forbids the state from classifying persons by race or status unless it
 *   can show compelling justification and narrow tailoring, and the standard
 *   is symmetrical - a benign racial line is as suspect as an invidious one.
 *   The reading's structural signature is that state corrective action enters
 *   the payer set: the state that tries to remedy racial exclusion must
 *   justify the very classification the remedy requires. The unclassified
 *   baseline is treated as pre-constitutional background the Clause does not
 *   disturb, so incumbents of the existing distribution and litigants who
 *   challenge race-conscious programs collect, while the intended
 *   beneficiaries of correction and the corrective agencies pay. The reading
 *   is not a caricature: it does real coordination work, supplying an
 *   administrable rule that exposes official racial sorting to judicial
 *   review and protects everyone from caste legislation. The metrics measure
 *   that hybrid - genuine coordination with asymmetric distributional
 *   effects. The measurement grid indexes years from Brown v. Board (t=0,
 *   1954) to the present (t=70, 2024).
 *
 * KEY AGENTS:
 *   - supreme_court: authoritative interpreter and agenda setter (institutional/generational/constrained) - sets the scrutiny standard every other seat lives under
 *   - state_corrective_actors: legislatures, agencies, districts and universities designing race-conscious remedies (institutional/generational/constrained) - pay in litigation, injunctions and invalidation
 *   - remedy_eligible_racial_minorities: intended beneficiaries of remedial programs (powerless/biographical/constrained) - pay as each channel closes
 *   - racial_majority_incumbents: holders of what the baseline allocates (organized/biographical/mobile) - collect from the doctrine's refusal to disturb the distribution
 *   - anticlassification_litigants: challengers of race-conscious programs (moderate/biographical/mobile) - collect in judgments and dignitary vindication
 *   - disparate_impact_claimants: those alleging unequal effects of neutral practices (powerless/biographical/trapped) - excluded; without intent their account never enters the constitutional conversation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(fourteenth_amendment_equal_protection__formal_equality_reading, 0.58).
domain_priors:suppression_score(fourteenth_amendment_equal_protection__formal_equality_reading, 0.5).
domain_priors:theater_ratio(fourteenth_amendment_equal_protection__formal_equality_reading, 0.33).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(fourteenth_amendment_equal_protection__formal_equality_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(fourteenth_amendment_equal_protection__formal_equality_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(fourteenth_amendment_equal_protection__formal_equality_reading, theater_ratio, 0.33).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(fourteenth_amendment_equal_protection__formal_equality_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(fourteenth_amendment_equal_protection__formal_equality_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(fourteenth_amendment_equal_protection__formal_equality_reading, tangled_rope).
narrative_ontology:human_readable(fourteenth_amendment_equal_protection__formal_equality_reading, "Fourteenth Amendment Equal Protection - Formal Equality (Anticlassification) Reading").
narrative_ontology:topic_domain(fourteenth_amendment_equal_protection__formal_equality_reading, "constitutional_law/civil_rights").

domain_priors:requires_active_enforcement(fourteenth_amendment_equal_protection__formal_equality_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(fourteenth_amendment_equal_protection__formal_equality_reading, 'bf1b3502-265b-4900-8a6c-b306ecfbdeb0').
narrative_ontology:cs_kernel_codification('bf1b3502-265b-4900-8a6c-b306ecfbdeb0', fixed_text).
narrative_ontology:cs_authority_grounding('bf1b3502-265b-4900-8a6c-b306ecfbdeb0', lineage).
narrative_ontology:cs_interpretation_layer_present('bf1b3502-265b-4900-8a6c-b306ecfbdeb0').
narrative_ontology:cs_reading_relation('bf1b3502-265b-4900-8a6c-b306ecfbdeb0', fourteenth_amendment_equal_protection__anti_caste_reading, influences).
narrative_ontology:cs_axiom('bf1b3502-265b-4900-8a6c-b306ecfbdeb0', foundational, anticlassification_principle).
narrative_ontology:cs_axiom_status(anticlassification_principle, holdable).
narrative_ontology:cs_axiom_grounding('bf1b3502-265b-4900-8a6c-b306ecfbdeb0', anticlassification_principle, deontological).
narrative_ontology:cs_axiom('bf1b3502-265b-4900-8a6c-b306ecfbdeb0', foundational, benign_classifications_equally_suspect).
narrative_ontology:cs_axiom_status(benign_classifications_equally_suspect, holdable).
narrative_ontology:cs_axiom_grounding('bf1b3502-265b-4900-8a6c-b306ecfbdeb0', benign_classifications_equally_suspect, deontological).
narrative_ontology:cs_axiom('bf1b3502-265b-4900-8a6c-b306ecfbdeb0', secondary, baseline_distribution_constitutionally_neutral).
narrative_ontology:cs_axiom_status(baseline_distribution_constitutionally_neutral, holdable).
narrative_ontology:cs_axiom_grounding('bf1b3502-265b-4900-8a6c-b306ecfbdeb0', baseline_distribution_constitutionally_neutral, conventional).
narrative_ontology:cs_axiom('bf1b3502-265b-4900-8a6c-b306ecfbdeb0', secondary, remedial_racial_classification_permitted).
narrative_ontology:cs_axiom_status(remedial_racial_classification_permitted, overridden).
narrative_ontology:cs_axiom_grounding('bf1b3502-265b-4900-8a6c-b306ecfbdeb0', remedial_racial_classification_permitted, instrumental).
narrative_ontology:cs_reference_frame('bf1b3502-265b-4900-8a6c-b306ecfbdeb0', strict_symmetry_anticlassification).
narrative_ontology:cs_drift_state('bf1b3502-265b-4900-8a6c-b306ecfbdeb0', contemporary_remedial_retrenchment, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('bf1b3502-265b-4900-8a6c-b306ecfbdeb0', '').
narrative_ontology:cs_kernel_id(fourteenth_amendment_equal_protection__formal_equality_reading, fourteenth_amendment_equal_protection).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(fourteenth_amendment_equal_protection__formal_equality_reading, racial_majority_incumbents).
narrative_ontology:constraint_beneficiary(fourteenth_amendment_equal_protection__formal_equality_reading, anticlassification_litigants).
narrative_ontology:constraint_victim(fourteenth_amendment_equal_protection__formal_equality_reading, remedy_eligible_racial_minorities).
narrative_ontology:constraint_victim(fourteenth_amendment_equal_protection__formal_equality_reading, state_corrective_actors).
narrative_ontology:constraint_vindicates(fourteenth_amendment_equal_protection__formal_equality_reading, anticlassification_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Authoritatively interprets the Equal Protection Clause and sets the scrutiny standard every other seat must live under. Under this reading it applies the same strict scrutiny to all racial classifications, benign or invidious, and treats the existing distribution as the baseline it will not disturb. It is bound by the fixed text, by its own precedent, and by the need for a rule lower courts can administer.
narrative_ontology:constraint_stakeholder(fourteenth_amendment_equal_protection__formal_equality_reading, supreme_court, agenda_setter,
    institutional, generational, constrained, national).

% Legislatures, agencies, school districts and universities that design race-conscious remedies - contracting set-asides, desegregation plans, admissions policies. Each racial line must be defended under strict scrutiny with a compelling interest and narrow tailoring. Litigation cost, injunctions and invalidation fall on them, and the safe course is to abstain from race-conscious measures altogether. They also enforce the anticlassification rule against other state actors.
narrative_ontology:constraint_stakeholder(fourteenth_amendment_equal_protection__formal_equality_reading, state_corrective_actors, payer,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(fourteenth_amendment_equal_protection__formal_equality_reading, state_corrective_actors, agenda_setter).

% The intended beneficiaries of remedial programs now subject to strict scrutiny. Each invalidated program removes an access channel they had no part in designing and little standing to defend. Their individual discrimination claims must show intentional treatment, not the downstream effects of a segregated baseline, so the remedy is often the only channel and it is closing.
narrative_ontology:constraint_stakeholder(fourteenth_amendment_equal_protection__formal_equality_reading, remedy_eligible_racial_minorities, payer,
    powerless, biographical, constrained, national).

% Hold the positions, contracts and admissions slots the existing distribution allocates. The doctrine's refusal to disturb the baseline preserves those holdings, and each race-conscious program struck down returns slots to a competition in which they start from inherited advantage. They need not run the constraint to collect from it; organized litigation groups press their claims.
narrative_ontology:constraint_stakeholder(fourteenth_amendment_equal_protection__formal_equality_reading, racial_majority_incumbents, beneficiary,
    organized, biographical, mobile, national).

% Bring challenges to race-conscious programs, arguing that official racial sorting is a dignitary injury regardless of purpose. They collect favorable judgments and the vindication of a principle they hold to be individual rather than group-based. Their claims are strongest where the racial line is explicit, and weakest where the state's unequal treatment is facially neutral.
narrative_ontology:constraint_stakeholder(fourteenth_amendment_equal_protection__formal_equality_reading, anticlassification_litigants, beneficiary,
    moderate, biographical, mobile, national).

% Allege that neutral state practices - hiring tests, policing patterns, sentencing, zoning - produce racially unequal effects. Without proof of discriminatory intent their constitutional claims fail at the threshold, so their account of how the inequality was produced never enters the conversation. Statutory avenues remain, but they are not constitutional ones, and the constitutional gate is the one that governs state conduct.
narrative_ontology:constraint_stakeholder(fourteenth_amendment_equal_protection__formal_equality_reading, disparate_impact_claimants, excluded,
    powerless, biographical, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(fourteenth_amendment_equal_protection__formal_equality_reading, racial_majority_incumbents).
narrative_ontology:fixing_cost_class(fourteenth_amendment_equal_protection__formal_equality_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one administrable rule for judicial review of every state classification: the government must show a compelling interest and narrow tailoring, and courts apply the same standard regardless of whose ox is gored. This makes official racial sorting visible, reviewable and costly, and it protects every group from being legally sorted by the state.
% TRANSFER_FUNCTION: Moves remedial capacity and its downstream goods - admissions slots, contracts, employment, school assignment - away from the intended beneficiaries of correction and toward whoever the unclassified distribution already favors. It also moves litigation cost onto the state and onto challengers, and shifts the burden of proof onto whoever alleges discrimination.
% ABSENT_VOICES: Those whose inequality was produced without an explicit classification: residents of districts segregated by boundary, subjects of facially neutral policing and sentencing, inheritors of redlined wealth. They would object that the reading protects them from the label but not from the condition. They sit in the legal system as an excluded seat: without proof of intent their constitutional account is not heard.
% DISAPPEARANCE_RATIONALE: If the anticlassification rule vanished overnight, states would resume explicit racial sorting - segregated schools and housing, race-restricted voting, statutory differential treatment - and the litigation industry, administrative review machinery, compliance offices and remedial programs built around it would reorganize. The doctrine is not a natural fact: the same text supported a segregationist reading until 1954.
% FOUNDING_PROBLEM: Reconstruction-era state racial caste: Black Codes, exclusion from juries and public accommodations, and statutes that made race and prior servitude legal disabilities.
% FOUNDING_PROBLEM_CORROBORATION: No beneficiary attests the genealogy independently. Outside the beneficiary set: Reconstruction legislative history (the Civil Rights Act of 1866 debates, the Thirty-Ninth Congress) is read by legal historians in both directions - an anticlassification strand and an anti-subordination strand - so it corroborates the founding problem but not its status. Civil rights organizations and anti-caste scholars attest the problem is live in structural form; the Court attests it has become the problem of continued racial sorting. Empirical work on segregation and wealth transmission supports the live-problem reading; no independent source attests the problem is fully dead except the litigation coalition that benefits from the doctrine.
narrative_ontology:disappearance_verdict(fourteenth_amendment_equal_protection__formal_equality_reading, world_rearranges).
narrative_ontology:founding_problem_status(fourteenth_amendment_equal_protection__formal_equality_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(fourteenth_amendment_equal_protection__formal_equality_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(fourteenth_amendment_equal_protection__formal_equality_reading, 'none', 1).
narrative_ontology:epsilon_provenance(fourteenth_amendment_equal_protection__formal_equality_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(fourteenth_amendment_equal_protection__formal_equality_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(fourteenth_amendment_equal_protection__formal_equality_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(fourteenth_amendment_equal_protection__formal_equality_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. Structurally I judge this a tangled rope: it solves a real coordination problem (one rule for reviewing state classifications, protection against caste legislation, predictability for administrators) while producing asymmetric extraction through the same structure (the baseline is protected, corrective capacity is drained, costs fall on the intended beneficiaries of correction). Extractiveness rises from 0.30 at t=0 to 0.58 at t=70 because the anticlassification core was progressively extended to benign classifications (Bakke 1978, Richmond 1989, Adarand 1995, SFFA 2023) while the intent requirement (Washington v. Davis 1976, McCleskey 1987) closed the door on structural claims - both moves shift cost onto the same seats. Suppression is 0.50: this is foreclosure rather than violence - without intent, claims fail at the threshold, and an invidious classification is easy to state and hard to prove. Theater is 0.33: announced symmetry is real for invidious classifications but application is uneven, since strict scrutiny is often fatal for benign programs and surprisingly lenient for policing and sentencing, so a share of doctrinal activity is performance. Accessibility collapse is 0.45 because alternatives remain live (the anti-caste reading, the statutory Title VII regime, political remedies), and resistance is 0.55 because the reading is openly contested by civil rights institutions and the sibling reading. All three series share one grid (0, 14, 28, 42, 56, 70) so no metric is sampled on a different time base. Fixing cost is prohibitive in the structural sense: a single Court majority can flip doctrine cheaply in either direction, but the baseline-protective core has survived both liberal and conservative majorities, and full replacement of this reading would require constitutional amendment or a generation of doctrinal reconstruction.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is the point of the story. From the supreme_court seat the constraint is a principle of neutral administration; from the state_corrective_actors seat it is a liability regime that punishes attempts to repair; from the remedy_eligible seat it is a gate that keeps closing; from the incumbent seat it is a shield requiring no action to collect; from the anticlassification litigant seat it is an opening for claims; from the disparate-impact seat it is a wall. The engine computes per-seat classifications from power, exit and directionality. The authored claim (tangled_rope) is what I believe is structurally true at the constraint level, not what each seat experiences.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: racial_majority_incumbents (the undisturbed baseline is the source of their holdings) and anticlassification_litigants (they win judgments and the dignity of the principle). Payers: remedy_eligible_racial_minorities (lose access to remedial channels) and state_corrective_actors - the structural delta, since corrective action is itself a target of strict scrutiny, so the state pays in litigation and invalidation. Disparate-impact claimants are excluded rather than paying through the doctrine: they are outside the constitutional conversation. Exit options modulate the derivation - incumbents and litigants are mobile, corrective agencies are constrained (they must act under strict scrutiny if they act at all), and remedy-eligible claimants are constrained because the remedy is the only channel and leaving is not available to them.
 *
 * MANDATROPHY ANALYSIS:
 *   Does the doctrine's mandate still fit its function? The founding problem was explicit state racial caste; the intent requirement plus anticlassification symmetry mean the doctrine now addresses the form of classification rather than the structure of subordination. I author contested status against a world_rearranges verdict, so no zombie flag is asserted. But the analysis matters: if the founding problem is dead in its explicit-caste form and the structure persists because it benefits incumbents, the constraint drifts toward the piton or snare cell; if the problem is live in structural form, the doctrine is misidentifying it. That unresolved question is what the baseline_naturalization omega records, and it is the difference between a tangled rope and a snare.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest_formal_equality,
    'This constraint is one reading - the formal equality reading - of the Equal Protection kernel. What would the sibling anti-caste reading change structurally?',
    'Generate the anti_caste_reading as a separate constraint story and compare: its beneficiary and victim sets reverse (state corrective action becomes a beneficiary rather than a payer), its baseline treatment makes the existing distribution part of the constitutional problem, and its extractiveness for the standing arrangement is higher.',
    'If the anti-caste reading is structurally correct, this reading''s low extraction from the baseline is a false naturalization and its type shifts toward snare at the payer seats; if the formal reading is correct, the sibling''s higher extractiveness reflects a misreading of the clause.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest_formal_equality, conceptual, 'Committer-axis omega: the two readings differ on whether the unclassified baseline counts as state action.').

omega_variable(
    baseline_naturalization,
    'Is the unclassified distribution the doctrine protects a neutral fact, or itself the residue of prior state racial classification?',
    'Historical and empirical tracing of the baseline: redlining, restrictive covenants, school district boundaries, and intergenerational wealth transmission. If the baseline is state-produced, the doctrine protects an unconstitutional status quo.',
    'If the baseline is state-produced, effective extraction rises sharply and the constraint looks like a snare at the payer seat; if the baseline is genuinely independent of state action, the anticlassification rule is close to pure coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(baseline_naturalization, empirical, 'Whether the protected baseline is natural or state-constructed.').

omega_variable(
    remedial_exception_scope,
    'Does formal equality permit any race-conscious state corrective action, and if so how much?',
    'Doctrinal analysis of the compelling-interest and narrow-tailoring cases from Bakke through SFFA, plus comparative evidence from jurisdictions that apply a different remedial doctrine to the same text.',
    'A wide remedial exception moves this reading toward the anti-caste sibling and lowers the victim-seat extraction; a narrow one consolidates the reading as anticlassification without corrective capacity.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(remedial_exception_scope, conceptual, 'How much race-conscious remedy survives strict scrutiny under this reading.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(fourteenth_amendment_equal_protection__formal_equality_reading, 0, 70).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(four_tr_t0, fourteenth_amendment_equal_protection__formal_equality_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(four_tr_t14, fourteenth_amendment_equal_protection__formal_equality_reading, theater_ratio, 14, 0.12).
narrative_ontology:measurement(four_tr_t28, fourteenth_amendment_equal_protection__formal_equality_reading, theater_ratio, 28, 0.2).
narrative_ontology:measurement(four_tr_t42, fourteenth_amendment_equal_protection__formal_equality_reading, theater_ratio, 42, 0.27).
narrative_ontology:measurement(four_tr_t56, fourteenth_amendment_equal_protection__formal_equality_reading, theater_ratio, 56, 0.3).
narrative_ontology:measurement(four_tr_t70, fourteenth_amendment_equal_protection__formal_equality_reading, theater_ratio, 70, 0.33).

% Extraction over time
narrative_ontology:measurement(four_be_t0, fourteenth_amendment_equal_protection__formal_equality_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(four_be_t14, fourteenth_amendment_equal_protection__formal_equality_reading, base_extractiveness, 14, 0.36).
narrative_ontology:measurement(four_be_t28, fourteenth_amendment_equal_protection__formal_equality_reading, base_extractiveness, 28, 0.45).
narrative_ontology:measurement(four_be_t42, fourteenth_amendment_equal_protection__formal_equality_reading, base_extractiveness, 42, 0.52).
narrative_ontology:measurement(four_be_t56, fourteenth_amendment_equal_protection__formal_equality_reading, base_extractiveness, 56, 0.55).
narrative_ontology:measurement(four_be_t70, fourteenth_amendment_equal_protection__formal_equality_reading, base_extractiveness, 70, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(four_su_t0, fourteenth_amendment_equal_protection__formal_equality_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(four_su_t14, fourteenth_amendment_equal_protection__formal_equality_reading, suppression_requirement, 14, 0.35).
narrative_ontology:measurement(four_su_t28, fourteenth_amendment_equal_protection__formal_equality_reading, suppression_requirement, 28, 0.42).
narrative_ontology:measurement(four_su_t42, fourteenth_amendment_equal_protection__formal_equality_reading, suppression_requirement, 42, 0.5).
narrative_ontology:measurement(four_su_t56, fourteenth_amendment_equal_protection__formal_equality_reading, suppression_requirement, 56, 0.52).
narrative_ontology:measurement(four_su_t70, fourteenth_amendment_equal_protection__formal_equality_reading, suppression_requirement, 70, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(fourteenth_amendment_equal_protection__formal_equality_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(fourteenth_amendment_equal_protection__formal_equality_reading, fourteenth_amendment_equal_protection__anti_caste_reading).

% DUAL FORMULATION NOTE:
% The Equal Protection Clause decomposes into two live readings of one kernel. This story is the formal equality reading; the anti-caste reading is a sibling with reversed beneficiary/victim structure (state corrective action is a beneficiary there, a payer here), a different baseline treatment, and a higher extractiveness for the standing arrangement. They are linked because authority and evidence for one is routinely cited for the other, and because doctrinal moves under this reading directly constrain the remedial space the sibling depends on.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

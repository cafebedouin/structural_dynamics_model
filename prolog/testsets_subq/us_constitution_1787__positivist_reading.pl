% ============================================================================
% CONSTRAINT STORY: us_constitution_1787__positivist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_us_constitution_1787__positivist_reading, []).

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
 *   constraint_id: us_constitution_1787__positivist_reading
 *   human_readable: United States Constitution (1787), positivist reading: enacted text plus democratic amendment
 *   domain: law/constitutional/political
 *
 * SUMMARY:
 *   The United States Constitution is a contested kernel: one persisting
 *   commitment, the 1787 text, read differently by different parties. This
 *   story instantiates the positivist reading, on which constitutional
 *   meaning is what the enacted text says, the only legitimate change is a
 *   democratic amendment under Article V, and judicial interpretation is
 *   constrained to the text's linguistic content. On that reading the
 *   arrangement is a coordination achievement: a single written referent for
 *   the highest law, a published procedure for changing it, and courts bound
 *   by the document. The structural facts the reading must confront are that
 *   Article V's thresholds (two-thirds of both chambers, three-fourths of the
 *   states) have produced 27 amendments in 239 years, only one since 1971 (a
 *   pay provision proposed in 1789 and ratified in 1992), that the equal
 *   suffrage of states in the Senate cannot be amended without each state's
 *   consent, and that judicial interpretation has become the most
 *   consequential part of the document while amendment has become the least
 *   used. The arrangement still coordinates a continental federation and
 *   secures rights, but its extraction is real and accrues to identifiable
 *   seats: the ratifying veto geometry and the states it over-weights, while
 *   the interpretive institution fills the space amendment cannot. The
 *   claimed type (tangled_rope) and the metrics are authored independently:
 *   the metrics describe the extraction, and the engine measures the
 *   divergence.
 *
 * KEY AGENTS:
 *   - supreme_court: agenda-setter (institutional/constrained) - holds final say over the text's meaning; bound by the text in its own account, decisive in effect
 *   - congress: agenda-setter (institutional/constrained) - first Article V gate; legislates under enumerated powers
 *   - small_state_legislatures: beneficiary (organized/arbitrage) - hold the ratification veto; equal Senate suffrage is unamendable without consent
 *   - national_majority_coalitions: payer (organized/trapped) - can win elections but not amendments
 *   - unrepresented_territories: payer and excluded voice (powerless/trapped) - bound by the text with no vote in its amendment
 *   - constitutional_law_scholars: analytical observer (analytical/analytical) - supply the era-level judgments
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(us_constitution_1787__positivist_reading, 0.48).
domain_priors:suppression_score(us_constitution_1787__positivist_reading, 0.55).
domain_priors:theater_ratio(us_constitution_1787__positivist_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(us_constitution_1787__positivist_reading, extractiveness, 0.48).
narrative_ontology:constraint_metric(us_constitution_1787__positivist_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(us_constitution_1787__positivist_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(us_constitution_1787__positivist_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(us_constitution_1787__positivist_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(us_constitution_1787__positivist_reading, tangled_rope).
narrative_ontology:human_readable(us_constitution_1787__positivist_reading, "United States Constitution (1787), positivist reading: enacted text plus democratic amendment").
narrative_ontology:topic_domain(us_constitution_1787__positivist_reading, "law/constitutional/political").

domain_priors:requires_active_enforcement(us_constitution_1787__positivist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(us_constitution_1787__positivist_reading, '75bf127f-8d0f-4502-9c22-2a0d249bb80e').
narrative_ontology:cs_kernel_codification('75bf127f-8d0f-4502-9c22-2a0d249bb80e', fixed_text).
narrative_ontology:cs_authority_grounding('75bf127f-8d0f-4502-9c22-2a0d249bb80e', lineage).
narrative_ontology:cs_interpretation_layer_present('75bf127f-8d0f-4502-9c22-2a0d249bb80e').
narrative_ontology:cs_reading_relation('75bf127f-8d0f-4502-9c22-2a0d249bb80e', us_constitution_1787__originalist_reading, coexists_with).
narrative_ontology:cs_reading_relation('75bf127f-8d0f-4502-9c22-2a0d249bb80e', us_constitution_1787__living_reading, influences).
narrative_ontology:cs_axiom('75bf127f-8d0f-4502-9c22-2a0d249bb80e', foundational, enacted_text_exhausts_constitutional_meaning).
narrative_ontology:cs_axiom_status(enacted_text_exhausts_constitutional_meaning, holdable).
narrative_ontology:cs_axiom_grounding('75bf127f-8d0f-4502-9c22-2a0d249bb80e', enacted_text_exhausts_constitutional_meaning, conventional).
narrative_ontology:cs_axiom('75bf127f-8d0f-4502-9c22-2a0d249bb80e', foundational, democratic_amendment_is_the_only_legitimate_change_mechanism).
narrative_ontology:cs_axiom_status(democratic_amendment_is_the_only_legitimate_change_mechanism, holdable).
narrative_ontology:cs_axiom_grounding('75bf127f-8d0f-4502-9c22-2a0d249bb80e', democratic_amendment_is_the_only_legitimate_change_mechanism, deontological).
narrative_ontology:cs_reference_frame('75bf127f-8d0f-4502-9c22-2a0d249bb80e', enacted_text_plus_amendment_framework).
narrative_ontology:cs_drift_state('75bf127f-8d0f-4502-9c22-2a0d249bb80e', contemporary_administrative_state, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('75bf127f-8d0f-4502-9c22-2a0d249bb80e', '').
narrative_ontology:cs_kernel_id(us_constitution_1787__positivist_reading, us_constitution_1787).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(us_constitution_1787__positivist_reading, small_state_legislatures).
narrative_ontology:constraint_victim(us_constitution_1787__positivist_reading, national_majority_coalitions).
narrative_ontology:constraint_victim(us_constitution_1787__positivist_reading, unrepresented_territories).
narrative_ontology:constraint_vindicates(us_constitution_1787__positivist_reading, judicial_review).
narrative_ontology:constraint_vindicates(us_constitution_1787__positivist_reading, article_v_supermajority_ratification).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the final say over what the text means in cases and controversies. Its own account is that it is confined to the document's linguistic content; structurally, when amendment is unavailable its readings are the only operative changes to the highest law, and it cannot exit a role constituted by the text it interprets. Its authority depends on the other seats continuing to treat its readings as the text's meaning.
narrative_ontology:constraint_stakeholder(us_constitution_1787__positivist_reading, supreme_court, agenda_setter,
    institutional, generational, constrained, national).

% Holds the first gate of Article V: two-thirds of both chambers must propose an amendment or call a convention, and it legislates under the enumerated powers and appropriates the enforcement of constitutional rights. Its members answer to voters, but the ratification threshold lets it avoid floor votes on popular changes by pointing to the impossibility of ratification, and one chamber is structured by state-based representation that no popular majority can discipline.
narrative_ontology:constraint_stakeholder(us_constitution_1787__positivist_reading, congress, agenda_setter,
    institutional, generational, constrained, national).

% Composed of the low-population states that Article V over-weights: 13 states can defeat any amendment and 38 are needed to pass one, and the equal suffrage of states in the Senate cannot be amended without each state's consent. They can trade ratification for concessions in ordinary legislation, and their structural position is preserved by every failed amendment; they hold the veto as an asset.
narrative_ontology:constraint_stakeholder(us_constitution_1787__positivist_reading, small_state_legislatures, beneficiary,
    organized, generational, arbitrage, national).

% Organized majorities favoring constitutional changes (campaign-finance limits, gun regulation, an equal rights amendment, statehood for DC) that can win elections and referenda but cannot clear the Article V thresholds. Their routes are ordinary legislation subject to later statutory repeal, or persuading the Supreme Court to read the change into the text; repeated failure leaves them bound by a document they cannot amend.
narrative_ontology:constraint_stakeholder(us_constitution_1787__positivist_reading, national_majority_coalitions, payer,
    organized, biographical, trapped, national).

% Live under the Constitution's full authority, including Congress's power to overrule local law, without voting representation in Congress and with no seat in the state legislatures that ratify amendments. They bear the order's authority with no channel for consent, and exit is not available: their status is set by the same body in which they have no vote.
narrative_ontology:constraint_stakeholder(us_constitution_1787__positivist_reading, unrepresented_territories, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(us_constitution_1787__positivist_reading, unrepresented_territories, excluded).

% Document the amendment rate's collapse, argue over whether the text can be read without choosing among the readings, and supply the era-level judgments used in this story. They neither collect the gains nor bear the costs, but their assessments shape how the other seats understand the arrangement.
narrative_ontology:constraint_stakeholder(us_constitution_1787__positivist_reading, constitutional_law_scholars, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(us_constitution_1787__positivist_reading, small_state_legislatures).
narrative_ontology:fixing_cost_class(us_constitution_1787__positivist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a single written referent for the highest law, a peaceful procedure for changing it, and a division of authority among federal branches and states that lets a continental federation legislate, adjudicate, defend itself, and resolve disputes without recurring armed conflict among its members.
% TRANSFER_FUNCTION: Moves governing authority from the states and the people to the institutions the text constitutes (Congress, President, courts, states as ratifiers), and moves final say over the highest law to the judiciary as the amendment channel closes; Article V transfers a veto over change to supermajority coalitions and to three-fourths of the states.
% ABSENT_VOICES: Residents of territories without voting representation in Congress (Puerto Rico, the other territories, DC's delegate) have no seat in the amendment process; native nations are addressed by the text through the commerce and treaty clauses without consent in its amendment; future generations are bound by a document they cannot consent to. They would object that the text binds them without a channel for their voice.
% DISAPPEARANCE_RATIONALE: The federal and state legal orders, the branches of government, office-holding, and the rights the text secures are constituted by the arrangement; if it vanished overnight, everything from the courts' authority to the amendment procedure would have to be rebuilt.
% FOUNDING_PROBLEM: The Articles of Confederation could not coordinate commerce, finance, defense, or treaty enforcement among sovereign states, and had no executive and no arbiter of interstate disputes; the Constitution was built to establish a more perfect union with a common law, a revenue power, and a common authority above the states.
% FOUNDING_PROBLEM_CORROBORATION: Historians of the Confederation period, independent of any party that benefits from the arrangement, document the coordination failures the Constitution was meant to solve; the persistence of union-level coordination problems (defense, commerce, fiscal conflict) is attested by Congress, the Court, and critics across the political spectrum. Amendment-movement advocates attest a different reading: that the founding democratic purpose is now blocked by the procedure it created. No beneficiary seat attests that Article V works as designed for contested change.
narrative_ontology:disappearance_verdict(us_constitution_1787__positivist_reading, world_rearranges).
narrative_ontology:founding_problem_status(us_constitution_1787__positivist_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(us_constitution_1787__positivist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(us_constitution_1787__positivist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(us_constitution_1787__positivist_reading, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(us_constitution_1787__positivist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(us_constitution_1787__positivist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(us_constitution_1787__positivist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type is tangled_rope: the arrangement solves a genuine coordination problem (a common textual referent, a peaceful amendment procedure, enforceable rights, commerce, defense) and extracts through the same structure (Article V's thresholds entrench the 1787 allocation; judicial finality transfers change-making to unelected interpreters). Extractiveness is 0.48 at the interval end because the democratic correction channel is largely closed while the text-bound allocation persists; suppression is 0.55 because exits are foreclosed (secession was settled by force; amendment is the only formal route) and the order is enforced by courts and coercion; theater is 0.35 because amendment proposals have become largely performative (hundreds introduced, one ratified in the last half-century); accessibility_collapse is 0.60 because once a reader understands the supermajority and state-ratification geometry, most policy alternatives collapse into persuading the Supreme Court; resistance is 0.42 from amendment movements, court-reform proposals, and territorial-status claims. The measurement series shares one 40-year grid from ratification (t=0, 1787) to the contemporary period (t=240). Extractiveness declines as the amended text extended rights and suffrage, bumps up with the post-Reconstruction retrenchment, and turns upward after the amendment channel closes; theater rises as the amendment mechanism became symbolic; suppression_requirement traces the enforcement-capacity ratchet from a weak federal state to judicial review, Reconstruction enforcement, and the administrative state. Era values are judgment estimates, flagged in the omega on measurement uncertainty.
 *
 * PERSPECTIVAL GAP:
 *   From the Supreme Court's seat the arrangement is text-bound interpretation: the Court is doing what the document requires. From the blocked-majority seat the same structure is a veto in which the only operative amendment mechanism is a life-tenured court. From the small-state legislature's seat Article V is federalism working as designed. From the territory's seat the text binds without any channel for voice. The engine computes these divergences from the same structural data; the claimed type does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries (small_state_legislatures) hold the ratification veto, and their equal Senate suffrage is unamendable without their consent; they sit near the beneficiary end (low d). Declared victims (national_majority_coalitions, unrepresented_territories) bear the costs: majorities that cannot amend are bound by a text they cannot change, and territories are governed with no vote in the amendment process; both sit near the target end (high d), with territories nearer because they are trapped and have no legislative route at all. The Supreme Court and Congress are agenda-setters: they administer the text, and the Court's position is structurally ambiguous (text-bound in its own account, final in effect). No directionality overrides are authored: the derivation from beneficiary/victim declarations plus exit options already distinguishes the seats, and an override keyed to a power atom would capture Congress and the Court together, which the story does not support.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (coordination among states, a common law of commerce and defense, protection against tyranny) remains live, so this is not a strict mandatrophy case: the arrangement still does what it was built to do. A partial atrophy is visible in the amendment mechanism: its democratic justification was that change would flow through the people's representatives, and that channel now carries almost no traffic while the interpretive channel carries nearly all of it. The mandate has not died; it has migrated to the branch the positivist reading was meant to constrain. That is why the story is claimed as tangled_rope rather than piton: the coordination function is active and the extraction is asymmetric, not merely inertial. Fixing the amendment geometry would itself require an amendment, which is why fixing_cost is authored as prohibitive.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_membership,
    'This story is one reading of kernel us_constitution_1787: what changes structurally under the sibling readings, and where is the disagreement located?',
    'Generate and compare the three readings as separate constraints on the same kernel: the originalist reading binds meaning to ratification-era intent; the living reading lets meaning evolve with society through judicial interpretation; this reading binds meaning to the enacted text and routes change through Article V.',
    'Under the living reading the amendment channel would be less central and judicial updating more legitimate, lowering extraction measured from amendment blockage but raising countermajoritarian extraction from judicial authority; under the originalist reading the 1787 settlement would bind more tightly and the closure of the amendment channel would bite harder.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_membership, conceptual, 'Committer structure: which kernel, which reading, and what the siblings would change.').

omega_variable(
    article_v_functional_availability,
    'Is Article V functionally available for contested constitutional change, or has it become a dead letter?',
    'Count amendment attempts that cleared one chamber or a state convention call against ratifications; compute the population share represented by the 13 states needed to block; compare the federal amendment rate with subnational amendment rates.',
    'If functionally unavailable, the positivist reading''s democratic mechanism is fictional and the arrangement is more extractive than the reading admits; if available for consensus changes, the extraction is lower.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(article_v_functional_availability, empirical, 'Whether the democratic correction mechanism actually works.').

omega_variable(
    judicial_finality_vs_textual_constraint,
    'Does a text-bound reading actually constrain the Supreme Court, or does final interpretive authority make the Court the de facto amendment mechanism?',
    'Compare constitutional holdings with the text''s plain meaning over time and measure how often the Court reverses prior readings of the text without an amendment.',
    'If the Court effectively amends, the positivist reading''s judicial constraint is inoperative and the arrangement shifts toward extraction by an interpretive institution; if the text measurably constrains, the reading''s coordination story holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(judicial_finality_vs_textual_constraint, conceptual, 'Whether text-bound interpretation survives judicial finality.').

omega_variable(
    era_measurement_uncertainty,
    'Are the era-level measurements (extractiveness, theater_ratio, suppression_requirement) reliable estimates or retrospective constructions?',
    'Independent coding of amendment activity, enforcement capacity, and extraction proxies by era, with inter-coder comparison.',
    'If unreliable, the shape of the drift trajectory is uncertain even where the endpoint values are stable.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(era_measurement_uncertainty, empirical, 'Uncertainty in the temporal series.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(us_constitution_1787__positivist_reading, 0, 240).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(us_c_tr_t0, us_constitution_1787__positivist_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(us_c_tr_t40, us_constitution_1787__positivist_reading, theater_ratio, 40, 0.1).
narrative_ontology:measurement(us_c_tr_t80, us_constitution_1787__positivist_reading, theater_ratio, 80, 0.14).
narrative_ontology:measurement(us_c_tr_t120, us_constitution_1787__positivist_reading, theater_ratio, 120, 0.18).
narrative_ontology:measurement(us_c_tr_t160, us_constitution_1787__positivist_reading, theater_ratio, 160, 0.24).
narrative_ontology:measurement(us_c_tr_t200, us_constitution_1787__positivist_reading, theater_ratio, 200, 0.3).
narrative_ontology:measurement(us_c_tr_t240, us_constitution_1787__positivist_reading, theater_ratio, 240, 0.35).

% Extraction over time
narrative_ontology:measurement(us_c_be_t0, us_constitution_1787__positivist_reading, base_extractiveness, 0, 0.64).
narrative_ontology:measurement(us_c_be_t40, us_constitution_1787__positivist_reading, base_extractiveness, 40, 0.58).
narrative_ontology:measurement(us_c_be_t80, us_constitution_1787__positivist_reading, base_extractiveness, 80, 0.5).
narrative_ontology:measurement(us_c_be_t120, us_constitution_1787__positivist_reading, base_extractiveness, 120, 0.52).
narrative_ontology:measurement(us_c_be_t160, us_constitution_1787__positivist_reading, base_extractiveness, 160, 0.45).
narrative_ontology:measurement(us_c_be_t200, us_constitution_1787__positivist_reading, base_extractiveness, 200, 0.42).
narrative_ontology:measurement(us_c_be_t240, us_constitution_1787__positivist_reading, base_extractiveness, 240, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(us_c_su_t0, us_constitution_1787__positivist_reading, suppression_requirement, 0, 0.25).
narrative_ontology:measurement(us_c_su_t40, us_constitution_1787__positivist_reading, suppression_requirement, 40, 0.32).
narrative_ontology:measurement(us_c_su_t80, us_constitution_1787__positivist_reading, suppression_requirement, 80, 0.45).
narrative_ontology:measurement(us_c_su_t120, us_constitution_1787__positivist_reading, suppression_requirement, 120, 0.5).
narrative_ontology:measurement(us_c_su_t160, us_constitution_1787__positivist_reading, suppression_requirement, 160, 0.52).
narrative_ontology:measurement(us_c_su_t200, us_constitution_1787__positivist_reading, suppression_requirement, 200, 0.54).
narrative_ontology:measurement(us_c_su_t240, us_constitution_1787__positivist_reading, suppression_requirement, 240, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(us_constitution_1787__positivist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(us_constitution_1787__positivist_reading, us_constitution_1787__originalist_reading).
narrative_ontology:affects_constraint(us_constitution_1787__positivist_reading, us_constitution_1787__living_reading).

% DUAL FORMULATION NOTE:
% Family decomposition: the 1787 constitutional kernel is modeled as three linked readings, each a separate constraint with its own epsilon, beneficiaries, and claimed type. This positivist reading is text-bound but not historically bound, which distinguishes its extraction profile from a historically fixed reading and from a socially evolving one; the stories link so contamination analysis can propagate between them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

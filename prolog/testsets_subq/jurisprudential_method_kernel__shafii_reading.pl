% ============================================================================
% CONSTRAINT STORY: jurisprudential_method_kernel__shafii_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jurisprudential_method_kernel__shafii_reading, []).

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
 *   constraint_id: jurisprudential_method_kernel__shafii_reading
 *   human_readable: Four-Source Derivation Hierarchy (Qur'an, Hadith, Ijma, Qiyas) with Hadith Transmission as Arbiter
 *   domain: legal/religious/institutional
 *
 * SUMMARY:
 *   This is one reading of the jurisprudential method kernel: the claim that
 *   legal knowledge is ordered as Qur'an, then the Sunna of the Prophet, then
 *   the consensus of the scholars, then analogical reasoning, with the
 *   transmitted report of the Prophet's words and deeds acting as the arbiter
 *   whenever it is established. The reading's characteristic move is
 *   procedural rather than substantive: it does not settle particular rulings
 *   but settles what counts as a reason for a ruling, and it assigns the
 *   authentication of reports to a specialized discipline with its own
 *   chains, biographies of narrators, and technical vocabulary. Under this
 *   reading a practice survives as law only if it can be documented, and a
 *   jurist's preference survives only as a last resort that must be grounded
 *   in a text.
 *
 * KEY AGENTS:
 *   - shafii_school_jurists: agenda setter and administrator (institutional/constrained) - codify, teach, and apply the four-tier order
 *   - hadith_transmitters_and_critics: primary beneficiary (organized/mobile) - their certification is the arbiter over every legal argument
 *   - abbasid_caliphal_administration: secondary beneficiary and patron (institutional/constrained) - gains one legal grammar across provinces
 *   - hanafi_ra_y_jurists: payer (powerful/constrained) - analogy and juristic preference demoted to a last resort under hadith review
 *   - medinese_practice_communities: payer (powerless/trapped) - customary practice discounted unless a report documents it
 *   - provincial_qadi_judiciary: enforcer bearing local friction (organized/constrained) - applies the method in court
 *   - mutazila_rationalist_theologians: excluded (organized/constrained) - their objection to solitary reports has no seat in the settlement
 *   - ordinary_muslim_litigants: incidental beneficiary and bearer of cost (powerless/constrained) - gain predictability, lose undocumented local remedies
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jurisprudential_method_kernel__shafii_reading, 0.55).
domain_priors:suppression_score(jurisprudential_method_kernel__shafii_reading, 0.6).
domain_priors:theater_ratio(jurisprudential_method_kernel__shafii_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jurisprudential_method_kernel__shafii_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(jurisprudential_method_kernel__shafii_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(jurisprudential_method_kernel__shafii_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jurisprudential_method_kernel__shafii_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(jurisprudential_method_kernel__shafii_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jurisprudential_method_kernel__shafii_reading, tangled_rope).
narrative_ontology:human_readable(jurisprudential_method_kernel__shafii_reading, "Four-Source Derivation Hierarchy (Qur'an, Hadith, Ijma, Qiyas) with Hadith Transmission as Arbiter").
narrative_ontology:topic_domain(jurisprudential_method_kernel__shafii_reading, "legal/religious/institutional").

domain_priors:requires_active_enforcement(jurisprudential_method_kernel__shafii_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jurisprudential_method_kernel__shafii_reading, '66951a73-d17f-4bcd-a40f-e420a00b7f5d').
narrative_ontology:cs_kernel_codification('66951a73-d17f-4bcd-a40f-e420a00b7f5d', fixed_text).
narrative_ontology:cs_authority_grounding('66951a73-d17f-4bcd-a40f-e420a00b7f5d', lineage).
narrative_ontology:cs_interpretation_layer_present('66951a73-d17f-4bcd-a40f-e420a00b7f5d').
narrative_ontology:cs_reading_relation('66951a73-d17f-4bcd-a40f-e420a00b7f5d', jurisprudential_method_kernel__hanafi_reading, influences).
narrative_ontology:cs_reading_relation('66951a73-d17f-4bcd-a40f-e420a00b7f5d', jurisprudential_method_kernel__maliki_reading, influences).
narrative_ontology:cs_reading_relation('66951a73-d17f-4bcd-a40f-e420a00b7f5d', jurisprudential_method_kernel__hanbali_reading, coexists_with).
narrative_ontology:cs_axiom('66951a73-d17f-4bcd-a40f-e420a00b7f5d', foundational, hadith_transmission_is_the_arbiter).
narrative_ontology:cs_axiom_status(hadith_transmission_is_the_arbiter, holdable).
narrative_ontology:cs_axiom_grounding('66951a73-d17f-4bcd-a40f-e420a00b7f5d', hadith_transmission_is_the_arbiter, conventional).
narrative_ontology:cs_axiom('66951a73-d17f-4bcd-a40f-e420a00b7f5d', foundational, istihsan_is_legislating_by_preference).
narrative_ontology:cs_axiom_status(istihsan_is_legislating_by_preference, holdable).
narrative_ontology:cs_axiom_grounding('66951a73-d17f-4bcd-a40f-e420a00b7f5d', istihsan_is_legislating_by_preference, deontological).
narrative_ontology:cs_reference_frame('66951a73-d17f-4bcd-a40f-e420a00b7f5d', four_source_derivation_hierarchy).
narrative_ontology:cs_drift_state('66951a73-d17f-4bcd-a40f-e420a00b7f5d', modern_madhhab_taqlid_order, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('66951a73-d17f-4bcd-a40f-e420a00b7f5d', '').
narrative_ontology:cs_kernel_id(jurisprudential_method_kernel__shafii_reading, jurisprudential_method_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jurisprudential_method_kernel__shafii_reading, hadith_transmitters_and_critics).
narrative_ontology:constraint_beneficiary(jurisprudential_method_kernel__shafii_reading, abbasid_caliphal_administration).
narrative_ontology:constraint_beneficiary(jurisprudential_method_kernel__shafii_reading, ordinary_muslim_litigants).
narrative_ontology:constraint_victim(jurisprudential_method_kernel__shafii_reading, hanafi_ra_y_jurists).
narrative_ontology:constraint_victim(jurisprudential_method_kernel__shafii_reading, medinese_practice_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(jurisprudential_method_kernel__shafii_reading, provincial_qadi_judiciary).
narrative_ontology:constraint_victim(jurisprudential_method_kernel__shafii_reading, ordinary_muslim_litigants).
narrative_ontology:constraint_vindicates(jurisprudential_method_kernel__shafii_reading, scriptural_evidence_primacy_over_juristic_preference).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Teach, codify, and apply the four-tier derivation order in mosques, madrasas, and courts. They administer the method that decides which evidence counts, and their standing rests on the school's continuity. They can adjust doctrine through commentary and fatwa, but they cannot abandon the hierarchy without ceasing to be jurists of this school; their horizon is the reproduction of the method across generations.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__shafii_reading, shafii_school_jurists, agenda_setter,
    institutional, generational, constrained, global).

% Certify which reports from the Prophet are sound by examining chains of transmission and the reliability of each narrator. Because the hierarchy makes their certification the arbiter over every other legal argument, their judgment gates every ruling. They collect prestige, patronage, and curriculum authority, and their skill is portable, so they can move between courts and regions.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__shafii_reading, hadith_transmitters_and_critics, beneficiary,
    organized, generational, mobile, global).

% Patronizes scholars and appoints judges, seeking one legal grammar across provinces it rules. A shared derivation method lowers the cost of adjudication and lets caliphal courts present themselves as defenders of the Prophet's Sunna. It bears the cost of managing rival schools and of being blamed when rulings are unpopular, and it cannot exit a legal order it underwrites.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__shafii_reading, abbasid_caliphal_administration, beneficiary,
    institutional, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(jurisprudential_method_kernel__shafii_reading, abbasid_caliphal_administration, agenda_setter).

% Trained in the use of analogy and juristic preference to extend revealed texts to new cases, they find their procedures demoted from sources in their own right to a fourth and last resort subject to hadith review. They can argue inside the new grammar, but abandoning their method abandons the jurisprudence their teachers built, and they cannot opt out of terminology the Risala made standard.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__shafii_reading, hanafi_ra_y_jurists, payer,
    powerful, biographical, constrained, regional).

% Settle disputes and transmit customs practiced continuously in their city. Under the hierarchy a practice counts as evidence only when a report documents it, so their customary knowledge is discounted unless scholarly criticism validates it. They have no access to the chains of transmission and no way to leave the city or the legal order their practice belongs to.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__shafii_reading, medinese_practice_communities, payer,
    powerless, biographical, trapped, local).

% Hear cases and issue judgments under the derivation order, reconciling written doctrine with the expectations of litigants who come to court with local notions of fairness. They enforce the method daily and absorb the friction when its rulings surprise the community, and their appointments depend on the administration that patronizes the schools.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__shafii_reading, provincial_qadi_judiciary, agenda_setter,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(jurisprudential_method_kernel__shafii_reading, provincial_qadi_judiciary, payer).

% Hold that reason and divine justice constrain what can be inferred from revelation, and dispute the probative force of solitary reports and anthropomorphic traditions. They can argue at court when their patrons are ascendant, but the settled hierarchy gives their objection no seat: its premises are excluded by the rule that the transmitted report arbitrates.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__shafii_reading, mutazila_rationalist_theologians, excluded,
    organized, biographical, constrained, regional).

% Bring disputes and questions to jurists and judges. They gain a procedure that can be explained and predicted, and they lose remedies that were local and habitual but undocumented in a report. Most have no part in the scholarly argument that decides how their case is governed.
narrative_ontology:constraint_stakeholder(jurisprudential_method_kernel__shafii_reading, ordinary_muslim_litigants, beneficiary,
    powerless, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(jurisprudential_method_kernel__shafii_reading, ordinary_muslim_litigants, payer).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jurisprudential_method_kernel__shafii_reading, hadith_transmitters_and_critics).
narrative_ontology:fixing_cost_class(jurisprudential_method_kernel__shafii_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one transmissible procedure for ranking legal evidence, so that jurists in different provinces answer the same question from the same revealed sources, and so that any ruling can be traced through named transmitters back to the Prophet.
% TRANSFER_FUNCTION: Moves interpretive authority away from regional practice, personal juristic preference, and local custom toward the custodians of hadith transmission and isnad criticism, and moves legitimacy toward the administration that patronizes a unified legal method.
% ABSENT_VOICES: Communities whose law was customary and unwritten, litigants without access to the scholarly chain, and theologians who denied probative force to solitary reports. They would contest the ranking itself, but they are outside the conversation in which the hierarchy is settled.
% DISAPPEARANCE_RATIONALE: Without the four-tier ranking, legal authority would default to whichever school's doctrine or ruler's decree held locally; hadith authentication would lose its status as arbiter, and the school system, the isnad sciences, and the madrasa curriculum would reorganize around regional practice or rationalist theology.
% FOUNDING_PROBLEM: By the late second century AH, jurists in Kufa, Medina, Mecca, Basra, and Syria derived law from overlapping but differently weighted sources and reached incompatible answers on the same question, with no agreed procedure for adjudicating between a well-attested report, a local practice, and a reasoned extension.
% FOUNDING_PROBLEM_CORROBORATION: The author of the Risala attests the founding problem, citing the disagreements of the jurists. Jurists of the schools that resisted the hierarchy attest that it was not settled by the ranking but relocated into hadith criticism. Historians of Islamic law reading the source record from outside the benefiting parties attest the process differently, as a consolidation of scholarly authority rather than a purely epistemic repair.
narrative_ontology:disappearance_verdict(jurisprudential_method_kernel__shafii_reading, world_rearranges).
narrative_ontology:founding_problem_status(jurisprudential_method_kernel__shafii_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jurisprudential_method_kernel__shafii_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jurisprudential_method_kernel__shafii_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jurisprudential_method_kernel__shafii_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jurisprudential_method_kernel__shafii_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(jurisprudential_method_kernel__shafii_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(jurisprudential_method_kernel__shafii_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the claimed type. Extractiveness (0.55) is moderate: the hierarchy does solve a real evidence-ranking problem, but the transfer of gatekeeping authority to a credentialed scholarly class is substantial. Suppression (0.60) is higher than extraction because persistence depended on courts, appointments, and curriculum control, not merely on the method's persuasiveness. Theater (0.30) is moderate-low: the derivation work is real, but a growing share of institutional activity after the third century reproduces school doctrine rather than performing fresh derivation. Accessibility collapse (0.45) and resistance (0.50) reflect that rival schools and rationalist theology remained available and continued to contest the ranking. The temporal series uses one shared grid of six time points for all three metrics; the suppression series tracks enforcement capacity rather than a static picture, rising through the period of state doctrinal testing and the growth of the madrasa, and it is authored only because enforcement is the dynamic this story traces.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural, not rhetorical. From the agenda-setter seat the arrangement is a disciplined method that protects revealed evidence from human whim, and the hadith critic appears as a servant of the text. From the payer seats the same arrangement appears as a transfer of jurisdiction to a specialized class whose certifications cannot be contested by the people whose law is being certified away. The engine computes this divergence from the declared roles, exit options, and power levels; the commentary does not adjudicate which perspective is correct.
 *
 * DIRECTIONALITY LOGIC:
 *   Hadith critics and the caliphal administration sit near the beneficiary end: they collect authority and legitimacy from the arbiter rule, and their exit is comparatively easy because their skills and offices are portable. Jurists who reasoned by analogy and preference, and communities whose law was customary, sit near the target end: they lose source status they once held and their exit is constrained or absent. Ordinary litigants sit near symmetric: they receive predictability and pay with the loss of undocumented local remedies. Qadis sit on both sides at once, enforcing the method while absorbing its costs.
 *
 * MANDATROPHY ANALYSIS:
 *   The hierarchy can be mislabeled in both directions. Read as pure extraction, it would be a snare in which the coordination story is mere cover; but the evidence-ranking function is real and the schools it standardized kept operating for centuries, so the coordination component must be named. Read as pure coordination, it would be a rope with no losers; but customary communities and preference-based jurists lost standing they formerly held, and persistence required enforcement. Tangled rope forces both to be recorded. If the method later atrophied into the reproduction of school manuals, the piton test would apply: an administrator able to change it, payers bearing diffuse costs, and no concentrated capturer. This reading declares substantial extraction rather than piton because a capturer with real gains is identifiable in the hadith discipline and the administration.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_position,
    'This constraint is one reading of the jurisprudential_method_kernel; what would a sibling reading change, and is the four-tier ranking the only defensible reading of the kernel?',
    'Generate and classify each sibling reading as its own epsilon-invariant constraint, then compare type and metric profiles within the constraint family.',
    'If the readings are merged into one constraint, epsilon averages across them and the contest disappears; kept separate, each reading''s extraction and beneficiary structure is measurable on its own.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_position, conceptual, 'Records that this is the shafii_reading of the kernel, with hanafi, maliki, and hanbali readings as siblings.').

omega_variable(
    hadith_authentication_reliability,
    'Does isnad criticism reliably establish that a report originates with the Prophet, or does it authenticate only the chain''s later transmission?',
    'Source-critical analysis of early transmission cross-checked against documentary and legal-historical evidence, together with the tradition''s own assessments of weak chains.',
    'If authentication is unreliable, the authority transferred to hadith critics is extraction dressed as coordination and effective extraction rises toward the target end; if reliable, a larger share of the constraint is genuine coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(hadith_authentication_reliability, empirical, 'Reliability of isnad-based authentication.').

omega_variable(
    enforcement_versus_persuasion,
    'Did the hierarchy persist mainly through state patronage and court enforcement, or through scholarly conviction and voluntary adoption?',
    'Compare periods when the state favored rival doctrines against periods of patronage for this method, and track whether it retained adherents without state support.',
    'If enforcement dominates, the suppression measure should be read higher and the constraint moves toward extraction; if conviction dominates, it stays closer to coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_versus_persuasion, empirical, 'Enforcement versus conviction as the persistence mechanism.').

omega_variable(
    qiyas_independence,
    'Is analogy a genuinely independent fourth source in this reading, or a formalized procedure for reading the first three?',
    'Examine whether analogical reasoning ever yields a ruling that cannot be reconstructed as textual inference or consensus, by comparing rulings in the school''s corpus against their underlying texts.',
    'If analogy is not independent, the complaint of jurists whose method was demoted loses part of its basis; if it is, the demotion is a real transfer of authority.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(qiyas_independence, conceptual, 'Independence of the fourth source.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jurisprudential_method_kernel__shafii_reading, 150, 400).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(juri_tr_t150, jurisprudential_method_kernel__shafii_reading, theater_ratio, 150, 0.1).
narrative_ontology:measurement(juri_tr_t200, jurisprudential_method_kernel__shafii_reading, theater_ratio, 200, 0.16).
narrative_ontology:measurement(juri_tr_t250, jurisprudential_method_kernel__shafii_reading, theater_ratio, 250, 0.22).
narrative_ontology:measurement(juri_tr_t300, jurisprudential_method_kernel__shafii_reading, theater_ratio, 300, 0.28).
narrative_ontology:measurement(juri_tr_t350, jurisprudential_method_kernel__shafii_reading, theater_ratio, 350, 0.3).
narrative_ontology:measurement(juri_tr_t400, jurisprudential_method_kernel__shafii_reading, theater_ratio, 400, 0.3).

% Extraction over time
narrative_ontology:measurement(juri_be_t150, jurisprudential_method_kernel__shafii_reading, base_extractiveness, 150, 0.28).
narrative_ontology:measurement(juri_be_t200, jurisprudential_method_kernel__shafii_reading, base_extractiveness, 200, 0.4).
narrative_ontology:measurement(juri_be_t250, jurisprudential_method_kernel__shafii_reading, base_extractiveness, 250, 0.48).
narrative_ontology:measurement(juri_be_t300, jurisprudential_method_kernel__shafii_reading, base_extractiveness, 300, 0.53).
narrative_ontology:measurement(juri_be_t350, jurisprudential_method_kernel__shafii_reading, base_extractiveness, 350, 0.52).
narrative_ontology:measurement(juri_be_t400, jurisprudential_method_kernel__shafii_reading, base_extractiveness, 400, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(juri_su_t150, jurisprudential_method_kernel__shafii_reading, suppression_requirement, 150, 0.3).
narrative_ontology:measurement(juri_su_t200, jurisprudential_method_kernel__shafii_reading, suppression_requirement, 200, 0.45).
narrative_ontology:measurement(juri_su_t250, jurisprudential_method_kernel__shafii_reading, suppression_requirement, 250, 0.52).
narrative_ontology:measurement(juri_su_t300, jurisprudential_method_kernel__shafii_reading, suppression_requirement, 300, 0.6).
narrative_ontology:measurement(juri_su_t350, jurisprudential_method_kernel__shafii_reading, suppression_requirement, 350, 0.58).
narrative_ontology:measurement(juri_su_t400, jurisprudential_method_kernel__shafii_reading, suppression_requirement, 400, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jurisprudential_method_kernel__shafii_reading, information_standard).
narrative_ontology:affects_constraint(jurisprudential_method_kernel__shafii_reading, jurisprudential_method_kernel__hanafi_reading).
narrative_ontology:affects_constraint(jurisprudential_method_kernel__shafii_reading, jurisprudential_method_kernel__maliki_reading).
narrative_ontology:affects_constraint(jurisprudential_method_kernel__shafii_reading, jurisprudential_method_kernel__hanbali_reading).

% DUAL FORMULATION NOTE:
% The four readings are one constraint family: each is a separate epsilon-invariant constraint generated from the same contested kernel, linked so that contamination or drift in one propagates to the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

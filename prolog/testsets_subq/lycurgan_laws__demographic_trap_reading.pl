% ============================================================================
% CONSTRAINT STORY: lycurgan_laws__demographic_trap_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_lycurgan_laws__demographic_trap_reading, []).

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
 *   constraint_id: lycurgan_laws__demographic_trap_reading
 *   human_readable: Lycurgan Constitutional Immutability (Demographic Trap Reading)
 *   domain: political/constitutional
 *
 * SUMMARY:
 *   Sparta's constitutional order was held unrevisable: the oath against
 *   changing the Lycurgan laws, the Delphic sanction, and the ephors'
 *   authority to interpret the Great Rhetra made revision nearly unthinkable.
 *   The citizen body was reproduced through the kleros, the syssitia with its
 *   property threshold, and the agoge. Inheritance concentrated land in fewer
 *   households; those who fell below the mess contribution became
 *   hypomeiones; the number of full Spartiates fell from roughly eight
 *   thousand in the fifth century to about one thousand by the third. This
 *   reading treats the immutability as the suppression mechanism of that
 *   decline: proposals to redistribute land or enfranchise the excluded were
 *   blocked, and the reformers were killed or exiled. The constraint is the
 *   standing arrangement, assessed from the demographic record rather than
 *   from the sacred narrative.
 *
 * KEY AGENTS:
 *   - ephorate: administrator and enforcer of the ancestral order (institutional/constrained)
 *   - spartan_kings: ritual and military office-holders checked by the ephors (powerful/constrained)
 *   - spartiate_landholding_houses: primary beneficiary of frozen land tenure (powerful/constrained)
 *   - spartiate_women_heiresses: property beneficiaries who also bear the reproduction burden (powerful/constrained)
 *   - hypomeiones_inferiors: disenfranchised descendants with no path back (powerless/trapped)
 *   - helot_population: coerced agricultural labor (powerless/trapped)
 *   - agoge_youth_cohorts: identity-locked trainees (powerless/identity_locked)
 *   - reformist_kings: would-be revisers who paid with their lives (powerful/trapped)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(lycurgan_laws__demographic_trap_reading, 0.71).
domain_priors:suppression_score(lycurgan_laws__demographic_trap_reading, 0.82).
domain_priors:theater_ratio(lycurgan_laws__demographic_trap_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(lycurgan_laws__demographic_trap_reading, extractiveness, 0.71).
narrative_ontology:constraint_metric(lycurgan_laws__demographic_trap_reading, suppression_requirement, 0.82).
narrative_ontology:constraint_metric(lycurgan_laws__demographic_trap_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(lycurgan_laws__demographic_trap_reading, accessibility_collapse, 0.72).
narrative_ontology:constraint_metric(lycurgan_laws__demographic_trap_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(lycurgan_laws__demographic_trap_reading, snare).
narrative_ontology:human_readable(lycurgan_laws__demographic_trap_reading, "Lycurgan Constitutional Immutability (Demographic Trap Reading)").
narrative_ontology:topic_domain(lycurgan_laws__demographic_trap_reading, "political/constitutional").

domain_priors:requires_active_enforcement(lycurgan_laws__demographic_trap_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(lycurgan_laws__demographic_trap_reading, '9f09edd4-fb2e-4370-b0ab-500af13412d5').
narrative_ontology:cs_kernel_codification('9f09edd4-fb2e-4370-b0ab-500af13412d5', fixed_text).
narrative_ontology:cs_authority_grounding('9f09edd4-fb2e-4370-b0ab-500af13412d5', extraction).
narrative_ontology:cs_interpretation_layer_present('9f09edd4-fb2e-4370-b0ab-500af13412d5').
narrative_ontology:cs_reading_relation('9f09edd4-fb2e-4370-b0ab-500af13412d5', lycurgan_laws__sacral_fidelity_reading, influences).
narrative_ontology:cs_reading_relation('9f09edd4-fb2e-4370-b0ab-500af13412d5', lycurgan_laws__adaptive_fiction_reading, coexists_with).
narrative_ontology:cs_axiom('9f09edd4-fb2e-4370-b0ab-500af13412d5', foundational, unrevisability_is_the_extraction_mechanism).
narrative_ontology:cs_axiom_status(unrevisability_is_the_extraction_mechanism, holdable).
narrative_ontology:cs_axiom_grounding('9f09edd4-fb2e-4370-b0ab-500af13412d5', unrevisability_is_the_extraction_mechanism, empirically_contingent).
narrative_ontology:cs_axiom('9f09edd4-fb2e-4370-b0ab-500af13412d5', foundational, kleros_concentration_drives_citizen_decline).
narrative_ontology:cs_axiom_status(kleros_concentration_drives_citizen_decline, holdable).
narrative_ontology:cs_axiom_grounding('9f09edd4-fb2e-4370-b0ab-500af13412d5', kleros_concentration_drives_citizen_decline, empirically_contingent).
narrative_ontology:cs_reference_frame('9f09edd4-fb2e-4370-b0ab-500af13412d5', unrevisable_lycurgan_order).
narrative_ontology:cs_drift_state('9f09edd4-fb2e-4370-b0ab-500af13412d5', hellenistic_oliganthropia_crisis, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('9f09edd4-fb2e-4370-b0ab-500af13412d5', '').
narrative_ontology:cs_kernel_id(lycurgan_laws__demographic_trap_reading, lycurgan_laws).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(lycurgan_laws__demographic_trap_reading, spartiate_landholding_houses).
narrative_ontology:constraint_beneficiary(lycurgan_laws__demographic_trap_reading, spartiate_women_heiresses).
narrative_ontology:constraint_beneficiary(lycurgan_laws__demographic_trap_reading, ephorate).
narrative_ontology:constraint_victim(lycurgan_laws__demographic_trap_reading, hypomeiones_inferiors).
narrative_ontology:constraint_victim(lycurgan_laws__demographic_trap_reading, helot_population).
narrative_ontology:constraint_victim(lycurgan_laws__demographic_trap_reading, agoge_youth_cohorts).
narrative_ontology:constraint_victim(lycurgan_laws__demographic_trap_reading, reformist_kings).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(lycurgan_laws__demographic_trap_reading, spartiate_women_heiresses).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The five annually elected ephors administer the ancestral order: they preside over the assembly, invoke the Rhetra's oracle clause, supervise the agoge and the syssitia, and prosecute kings. Their authority depends on the order remaining unchanged, since they are the seat that decides what counts as a violation. Office rotates, but exit from the order itself is not available to them.
narrative_ontology:constraint_stakeholder(lycurgan_laws__demographic_trap_reading, ephorate, agenda_setter,
    institutional, generational, constrained, regional).

% The two hereditary kings lead armies, sit in the gerousia, and hold ritual offices, but the ephors can fine, depose, or prosecute them. They live inside the order and their standing depends on it; the kings who tried to revise it were killed or driven into exile.
narrative_ontology:constraint_stakeholder(lycurgan_laws__demographic_trap_reading, spartan_kings, agenda_setter,
    powerful, generational, constrained, regional).

% The wealthiest Spartiate households accumulate kleroi through inheritance and marriage alliances; their estates are worked by helots, and their members sit in the common messes without contribution pressure. The unrevisability of the laws protects the existing distribution of land, and they have the most to lose from any redistribution.
narrative_ontology:constraint_stakeholder(lycurgan_laws__demographic_trap_reading, spartiate_landholding_houses, beneficiary,
    powerful, generational, constrained, regional).

% Through epiklerate and partible inheritance, women of the wealthiest houses come to control a large share of Spartan land. They are honored and unusually free for Greek women, but their position is inside the order: their marriages and children determine which households stay full citizens, and the concentration of property in their hands reduces the number of viable male households.
narrative_ontology:constraint_stakeholder(lycurgan_laws__demographic_trap_reading, spartiate_women_heiresses, beneficiary,
    powerful, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(lycurgan_laws__demographic_trap_reading, spartiate_women_heiresses, payer).

% Free descendants of Spartiates who could not meet the syssitia contribution or who lost citizenship. They are excluded from the assembly and the agoge's honors, with no legal path back. They work, plot, and are watched; Kinadon's conspiracy drew on them.
narrative_ontology:constraint_stakeholder(lycurgan_laws__demographic_trap_reading, hypomeiones_inferiors, payer,
    powerless, biographical, trapped, local).

% Agricultural serfs bound to the land, the majority of the population, whose labor feeds the syssitia and the army. The krypteia terrorizes them; they have no legal standing and no assembly voice, and their revolts, including the uprising after the 464 BC earthquake and the Messenian wars, are the order's permanent security problem.
narrative_ontology:constraint_stakeholder(lycurgan_laws__demographic_trap_reading, helot_population, payer,
    powerless, generational, trapped, regional).

% Boys taken from their families at seven and trained in the communal barracks, enduring hunger, ritual theft, and beating. Completion makes them homoioi; failure makes them hypomeiones. Their identity is fused with the training, and the shrinking citizen body means fewer boys enter each cohort.
narrative_ontology:constraint_stakeholder(lycurgan_laws__demographic_trap_reading, agoge_youth_cohorts, payer,
    powerless, immediate, identity_locked, local).

% Agis IV and Cleomenes III, hereditary kings who proposed debt cancellation, land redistribution, and enfranchisement of the excluded. They were blocked by the ephorate; Agis was executed and Cleomenes went into exile and died. Their fate marks the practical cost of revision.
narrative_ontology:constraint_stakeholder(lycurgan_laws__demographic_trap_reading, reformist_kings, payer,
    powerful, biographical, trapped, regional).
narrative_ontology:stakeholder_secondary_role(lycurgan_laws__demographic_trap_reading, reformist_kings, agenda_setter).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(lycurgan_laws__demographic_trap_reading, spartiate_landholding_houses).
narrative_ontology:fixing_cost_class(lycurgan_laws__demographic_trap_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a solidary hoplite citizen body of equals after the Messenian conquest: common messes, shared training, and a fixed allocation of land coordinate military mobilization and keep a large subject population in check.
% TRANSFER_FUNCTION: Moves agricultural surplus from helot labor to Spartiate households; moves status from individuals into the common messes by requiring contributions; and moves land, through inheritance, from many households to fewer.
% ABSENT_VOICES: Helots and hypomeiones would object and have no voice: the krypteia and exclusion from the assembly keep them out. Women manage large estates but do not sit in the assembly. Perioikoi serve but do not decide. The excluded would argue for enfranchisement and land redistribution, which the reform kings attempted on their behalf and failed to achieve.
% DISAPPEARANCE_RATIONALE: Without the oath and the immutability, the kleros distribution and the syssitia threshold become revisable: the programs of Agis and Cleomenes (debt cancellation, redistribution, enfranchisement) would have reorganized the citizen body, the army, and the agricultural base. Nothing in the arrangement was a natural fact; the property distribution it froze was maintained by the ephorate and the sacred sanction.
% FOUNDING_PROBLEM: After the Messenian conquest, how to keep a subject population of helots in check while fielding a citizen army, without the stasis and private wealth that had damaged other poleis.
% FOUNDING_PROBLEM_CORROBORATION: The ephorate and the landholding houses attest the problem is still live, citing the helot threat and ancestral necessity. Outside the benefiting set, Aristotle (Politics 2.9) attests the order's internal failures, Polybius (6.48-49) attests the demographic decline and its causes, and the reform kings' program attests that a substantial body within Sparta judged the order no longer served the founding problem. No one outside the benefiting parties attests that the immutability was beneficial.
narrative_ontology:disappearance_verdict(lycurgan_laws__demographic_trap_reading, world_rearranges).
narrative_ontology:founding_problem_status(lycurgan_laws__demographic_trap_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(lycurgan_laws__demographic_trap_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(lycurgan_laws__demographic_trap_reading, 'none', 1).
narrative_ontology:epsilon_provenance(lycurgan_laws__demographic_trap_reading, 0.71, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(lycurgan_laws__demographic_trap_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(lycurgan_laws__demographic_trap_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(lycurgan_laws__demographic_trap_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as this reading sees the standing arrangement. Extractiveness is 0.71: the order transfers helot agricultural surplus to Spartiate households, requires contributions for citizenship, and closes the citizenship boundary as land concentrates; extraction rises across the interval because the same fixed rules yield fewer beneficiaries over a larger subject population. Suppression is 0.82: the oath against revision, the Delphic sanction, ephoral enforcement of the Rhetra, the krypteia, the execution of Agis, and the exile of Cleomenes. Theater is 0.45: the agoge and syssitia remain functionally real, but the claim that the order is unchanged and ancestral becomes increasingly performative as the system that claims to produce homoioi produces fewer of them. Accessibility collapse is 0.72: there is no legal revision path; the oracle clause lets the elders dissolve the assembly; reform requires kings or ephors to break their own authority. Resistance is 0.58: Kinadon's conspiracy, the 464 BC helot revolt, the reform kings, and the property interests of great houses all strain the order. Measurements share one six-point grid over a normalized three-century span from the classical peak to the eve of annexation; the final point is the eve of dissolution, not the post-dissolution state. Boltzmann coordination_type is identity_coordination because the constraint's primary function is boundary maintenance of homoioi membership, which the demographic collapse undermines.
 *
 * PERSPECTIVAL GAP:
 *   The same fixed order computes differently by seat. From the ephorate and the landholding houses it is legitimate ancestral coordination; from the hypomeiones and helots it is coercion and extraction; from the agoge cohorts it is identity-constituting; from the reform kings it is a trap they died trying to open. The engine computes each seat's type from power, exit, and role rather than from this prose.
 *
 * DIRECTIONALITY LOGIC:
 *   Landholding houses and the ephorate are beneficiaries: the frozen order protects their property and authority, and their exit is constrained, so their d sits near the beneficiary end. Women heiresses are beneficiaries in property but bear the reproduction burden, placing them nearer symmetric. Hypomeiones, helots, agoge cohorts, and reformist kings are targets: they bear the order's costs, and their exits (trapped, identity_locked) push d toward the target end. No overrides are authored because the beneficiary/victim declarations plus exit options already differentiate the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading avoids mislabeling coordination as extraction by granting the order's real coordination function (military solidarity, helot control, a functioning agoge) and locating the extraction in the immutability that prevents adaptation. It avoids the opposite error by refusing to read the sacred form as pure mountain: the order was defended by force and by killing reformers. If no seat captured the gains, the constraint would be piton-like inertia; the concentration of land and ephoral authority are the evidence that seats did capture. The demographic collapse distinguishes a genuine commitment device from a trap: a commitment that cannot be revised when its own reproduction fails is a suppression mechanism.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_immutability,
    'This is one reading of the lycurgan_laws kernel: is the immutability a sacred ordinance (sacral_fidelity_reading), a noble lie masking covert adaptation (adaptive_fiction_reading), or a suppression mechanism that blocked adaptation (demographic_trap_reading)?',
    'Re-read the same evidence (the Rhetra, the oath narrative in Plutarch, the ephoral interpretations, the reform era) for signs of covert adaptation, rigid enforcement, or sacral adherence.',
    'The sibling readings change the structural elements: sacral fidelity raises naturalness and lowers extractiveness; adaptive fiction lowers suppression and raises theater; this reading keeps suppression high and casts immutability as the extraction mechanism.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location_immutability, conceptual, 'Kernel reading contest over the nature of Lycurgan immutability.').

omega_variable(
    land_concentration_causality,
    'Did kleros concentration through inheritance and the syssitia threshold drive the Spartiate decline, or did war losses, the 464 BC earthquake, and helot pressure dominate?',
    'Demographic modeling from ancient estimates; archaeological survey of Laconian settlement and kleros sizes; comparative study of partible inheritance and epiklerate.',
    'If property concentration is primary, the immutability''s economic function is the extraction core; if external shocks dominate, the trap reading''s causal claim weakens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(land_concentration_causality, empirical, 'Causal weighting of the demographic collapse.').

omega_variable(
    capturer_vs_inertia,
    'Did the frozen order concentrate gains in identifiable seats (landholding houses, ephorate), or did no one benefit enough to maintain it, making it inertial rather than extractive?',
    'Reconstruct the distribution of kleroi and the ephorate''s powers across the fifth to third centuries.',
    'If a capturer exists, the snare reading is supported; if not, the constraint is piton-like and the immutability is better read as decayed ritual.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(capturer_vs_inertia, empirical, 'Whether the immutability served a capturer or was merely inertial.').

omega_variable(
    suppression_internalized_vs_enforced,
    'Was adherence to the immutability internalized sacral belief or externally enforced coercion?',
    'Compare the fate of reformers: if belief held, reform would be unthinkable; if coercion held, the killing and exile of reformers reveals the enforcement.',
    'If internalized, effective suppression is higher than the structural measure suggests; if enforced, the theater ratio rises as belief erodes.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_internalized_vs_enforced, empirical, 'Structural versus internalized suppression mechanism.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(lycurgan_laws__demographic_trap_reading, 0, 300).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(lycu_tr_t0, lycurgan_laws__demographic_trap_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(lycu_tr_t60, lycurgan_laws__demographic_trap_reading, theater_ratio, 60, 0.18).
narrative_ontology:measurement(lycu_tr_t120, lycurgan_laws__demographic_trap_reading, theater_ratio, 120, 0.26).
narrative_ontology:measurement(lycu_tr_t180, lycurgan_laws__demographic_trap_reading, theater_ratio, 180, 0.35).
narrative_ontology:measurement(lycu_tr_t240, lycurgan_laws__demographic_trap_reading, theater_ratio, 240, 0.44).
narrative_ontology:measurement(lycu_tr_t300, lycurgan_laws__demographic_trap_reading, theater_ratio, 300, 0.45).

% Extraction over time
narrative_ontology:measurement(lycu_be_t0, lycurgan_laws__demographic_trap_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(lycu_be_t60, lycurgan_laws__demographic_trap_reading, base_extractiveness, 60, 0.46).
narrative_ontology:measurement(lycu_be_t120, lycurgan_laws__demographic_trap_reading, base_extractiveness, 120, 0.53).
narrative_ontology:measurement(lycu_be_t180, lycurgan_laws__demographic_trap_reading, base_extractiveness, 180, 0.59).
narrative_ontology:measurement(lycu_be_t240, lycurgan_laws__demographic_trap_reading, base_extractiveness, 240, 0.65).
narrative_ontology:measurement(lycu_be_t300, lycurgan_laws__demographic_trap_reading, base_extractiveness, 300, 0.71).

% Suppression requirement over time
narrative_ontology:measurement(lycu_su_t0, lycurgan_laws__demographic_trap_reading, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(lycu_su_t60, lycurgan_laws__demographic_trap_reading, suppression_requirement, 60, 0.48).
narrative_ontology:measurement(lycu_su_t120, lycurgan_laws__demographic_trap_reading, suppression_requirement, 120, 0.6).
narrative_ontology:measurement(lycu_su_t180, lycurgan_laws__demographic_trap_reading, suppression_requirement, 180, 0.7).
narrative_ontology:measurement(lycu_su_t240, lycurgan_laws__demographic_trap_reading, suppression_requirement, 240, 0.8).
narrative_ontology:measurement(lycu_su_t300, lycurgan_laws__demographic_trap_reading, suppression_requirement, 300, 0.82).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(lycurgan_laws__demographic_trap_reading, identity_coordination).
narrative_ontology:affects_constraint(lycurgan_laws__demographic_trap_reading, lycurgan_laws__sacral_fidelity_reading).
narrative_ontology:affects_constraint(lycurgan_laws__demographic_trap_reading, lycurgan_laws__adaptive_fiction_reading).

% DUAL FORMULATION NOTE:
% The lycurgan_laws kernel decomposes into three readings of one fixed commitment: sacral fidelity (the ordinance as divine and binding), adaptive fiction (immutability as a noble lie over covert change), and demographic trap (immutability as the suppression mechanism behind citizen decline). They share the referent but author different epsilon: sacral fidelity reads the arrangement as low-extraction sacred coordination; adaptive fiction reads high theater and lower suppression; this reading reads high suppression and high extraction, with the demographic collapse as the terminal evidence.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

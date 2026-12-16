% ============================================================================
% CONSTRAINT STORY: animal_moral_status__abolitionist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_animal_moral_status__abolitionist_reading, []).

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
 *   constraint_id: animal_moral_status__abolitionist_reading
 *   human_readable: Animal Property Status as Rights Violation (Abolitionist Reading)
 *   domain: ethics/legal philosophy/animal studies
 *
 * SUMMARY:
 *   Animals are held as property across virtually every legal system, and the
 *   abolitionist reading identifies the property relation, not the infliction
 *   of suffering, as the wrong. On this reading the standing arrangement is
 *   not a flawed coordination mechanism that can be made humane; it is a
 *   totalizing use-relationship enforced by law and legitimized by welfare
 *   regulation. The reading assesses the same arrangement as its sibling
 *   readings but from the premise that sentience grounds personhood and that
 *   ownership is incompatible with personhood, so the extraction measured
 *   here is the use itself, not its cruelty. This story is one reading of the
 *   animal_moral_status kernel, generated Îµ-invariantly: it does not average
 *   over the other readings, and the committer structure is recorded in the
 *   omegas and in cs_structure.
 *
 * KEY AGENTS:
 *   - farmed_animals: Primary target (powerless/trapped) â killed and confined as property
 *   - research_animals: Primary target (powerless/trapped) â used and killed as experimental assets
 *   - companion_animals: Primary target (powerless/trapped) â owned dependents
 *   - animal_use_industries: Agenda setter and beneficiary (organized/arbitrage) â owns animals, writes standards, collects the margin
 *   - animal_product_consumers: Beneficiary (organized/mobile) â receives goods at prices that exclude animal costs
 *   - animal_welfare_regulators: Agenda setter (institutional/constrained) â administers standards that presuppose use
 *   - animal_abolitionist_advocates: Excluded voice and cost bearer (organized/constrained) â argues for personhood, faces enforcement
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(animal_moral_status__abolitionist_reading, 0.88).
domain_priors:suppression_score(animal_moral_status__abolitionist_reading, 0.82).
domain_priors:theater_ratio(animal_moral_status__abolitionist_reading, 0.58).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(animal_moral_status__abolitionist_reading, extractiveness, 0.88).
narrative_ontology:constraint_metric(animal_moral_status__abolitionist_reading, suppression_requirement, 0.82).
narrative_ontology:constraint_metric(animal_moral_status__abolitionist_reading, theater_ratio, 0.58).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(animal_moral_status__abolitionist_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(animal_moral_status__abolitionist_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(animal_moral_status__abolitionist_reading, snare).
narrative_ontology:human_readable(animal_moral_status__abolitionist_reading, "Animal Property Status as Rights Violation (Abolitionist Reading)").
narrative_ontology:topic_domain(animal_moral_status__abolitionist_reading, "ethics/legal philosophy/animal studies").

domain_priors:requires_active_enforcement(animal_moral_status__abolitionist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(animal_moral_status__abolitionist_reading, 'a38117d4-62a3-4797-b28a-d92956062f73').
narrative_ontology:cs_kernel_codification('a38117d4-62a3-4797-b28a-d92956062f73', formalized).
narrative_ontology:cs_authority_grounding('a38117d4-62a3-4797-b28a-d92956062f73', extraction).
narrative_ontology:cs_interpretation_layer_present('a38117d4-62a3-4797-b28a-d92956062f73').
narrative_ontology:cs_reading_relation('a38117d4-62a3-4797-b28a-d92956062f73', animal_moral_status__property_reading, forecloses).
narrative_ontology:cs_reading_relation('a38117d4-62a3-4797-b28a-d92956062f73', animal_moral_status__welfare_reading, influences).
narrative_ontology:cs_axiom('a38117d4-62a3-4797-b28a-d92956062f73', foundational, sentient_beings_are_rights_bearing_persons).
narrative_ontology:cs_axiom_status(sentient_beings_are_rights_bearing_persons, holdable).
narrative_ontology:cs_axiom_grounding('a38117d4-62a3-4797-b28a-d92956062f73', sentient_beings_are_rights_bearing_persons, deontological).
narrative_ontology:cs_axiom('a38117d4-62a3-4797-b28a-d92956062f73', foundational, property_status_is_itself_a_rights_violation).
narrative_ontology:cs_axiom_status(property_status_is_itself_a_rights_violation, holdable).
narrative_ontology:cs_axiom_grounding('a38117d4-62a3-4797-b28a-d92956062f73', property_status_is_itself_a_rights_violation, deontological).
narrative_ontology:cs_axiom('a38117d4-62a3-4797-b28a-d92956062f73', secondary, humane_treatment_cannot_legitimize_ownership).
narrative_ontology:cs_axiom_status(humane_treatment_cannot_legitimize_ownership, holdable).
narrative_ontology:cs_axiom_grounding('a38117d4-62a3-4797-b28a-d92956062f73', humane_treatment_cannot_legitimize_ownership, deontological).
narrative_ontology:cs_reference_frame('a38117d4-62a3-4797-b28a-d92956062f73', sentient_personhood_framework).
narrative_ontology:cs_drift_state('a38117d4-62a3-4797-b28a-d92956062f73', contemporary_welfare_regulation_era, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('a38117d4-62a3-4797-b28a-d92956062f73', '').
narrative_ontology:cs_kernel_id(animal_moral_status__abolitionist_reading, animal_moral_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(animal_moral_status__abolitionist_reading, animal_use_industries).
narrative_ontology:constraint_beneficiary(animal_moral_status__abolitionist_reading, animal_product_consumers).
narrative_ontology:constraint_victim(animal_moral_status__abolitionist_reading, farmed_animals).
narrative_ontology:constraint_victim(animal_moral_status__abolitionist_reading, research_animals).
narrative_ontology:constraint_victim(animal_moral_status__abolitionist_reading, companion_animals).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(animal_moral_status__abolitionist_reading, animal_abolitionist_advocates).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Bred into confinement as property: housed in sheds, feedlots, and ponds, and killed at a fraction of their natural lifespan. They have no standing to challenge their treatment, cannot exit, and cannot be represented by themselves in any forum. Their bodies, offspring, milk, and labor flow into the human food supply.
narrative_ontology:constraint_stakeholder(animal_moral_status__abolitionist_reading, farmed_animals, payer,
    powerless, immediate, trapped, global).

% Kept in laboratories as experimental assets for toxicology, pharmaceutical, and behavioral research. The legal regime permits pain of 'necessary' severity, judged by committees that weigh human benefit against animal cost. Exit is impossible: the animal is institutional property until killed at the study's end.
narrative_ontology:constraint_stakeholder(animal_moral_status__abolitionist_reading, research_animals, payer,
    powerless, immediate, trapped, national).

% Live in households as dependent property: cared for, but owned, transferable, and subject to the owner's decisions about confinement, breeding, and euthanasia. Their dependence is the whole structure of the relation, and shelter or abandonment are the only exits, both controlled by humans.
narrative_ontology:constraint_stakeholder(animal_moral_status__abolitionist_reading, companion_animals, payer,
    powerless, immediate, trapped, local).

% Operate the breeding, confinement, slaughter, dairy, and research-supply businesses that own animals as assets. They draft and litigate welfare standards, oppose personhood legislation, and collect the margin between animal cost and product price. They can shift jurisdictions and product lines when regulation tightens.
narrative_ontology:constraint_stakeholder(animal_moral_status__abolitionist_reading, animal_use_industries, agenda_setter,
    organized, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(animal_moral_status__abolitionist_reading, animal_use_industries, beneficiary).

% Eat, wear, and use animal-derived goods and medicines, receiving meat, dairy, leather, and tested products at prices that do not reflect the animals' costs. Most can exit consumption for most uses; they bear none of the confinement or killing.
narrative_ontology:constraint_stakeholder(animal_moral_status__abolitionist_reading, animal_product_consumers, beneficiary,
    organized, biographical, mobile, global).

% Administer the welfare statutes, inspection regimes, and ethics committees that set minimum standards for use. Their authority presupposes the property relation: they regulate how animals may be used, not whether. Their standards are negotiated with the industries they oversee.
narrative_ontology:constraint_stakeholder(animal_moral_status__abolitionist_reading, animal_welfare_regulators, agenda_setter,
    institutional, generational, constrained, national).

% Argue that property status is itself the wrong and that use cannot be humane. They are admitted to hearings as a minority voice but excluded from the bodies that write standards, and they bear surveillance, prosecution, and civil liability for undercover investigation. Their position is largely absent from the policy conversation.
narrative_ontology:constraint_stakeholder(animal_moral_status__abolitionist_reading, animal_abolitionist_advocates, excluded,
    organized, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(animal_moral_status__abolitionist_reading, animal_abolitionist_advocates, payer).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(animal_moral_status__abolitionist_reading, animal_use_industries).
narrative_ontology:fixing_cost_class(animal_moral_status__abolitionist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Feeds, clothes, medicates, and accompanies human populations by organizing the breeding, confinement, and killing of animals as resources; it also settles conflicts over who controls animals and manages human-animal proximity.
% TRANSFER_FUNCTION: Moves animal bodies, labor, offspring, milk, and lives from the animals to human industries and consumers; the property relation makes the transfer legally automatic and the welfare layer makes it morally presentable.
% ABSENT_VOICES: The animals themselves cannot speak in any forum that recognizes them, and no forum is designed to hear them; they are represented only by humans. Abolitionist advocates are admitted as a minority voice while the standards bodies are dominated by the industries and welfare organizations that presuppose use.
% DISAPPEARANCE_RATIONALE: If animal property status vanished overnight, the food system, pharmaceutical testing, pet keeping, and wildlife management would all reorganize within years: industries built on owning animal bodies would lose their legal supply, and courts would have to allocate standing to non-human claimants. The arrangement is not a natural fact about human-animal life but a legal structure with massive material dependence.
% FOUNDING_PROBLEM: Human societies needed to eat, heal, and live alongside animals, and conflicts over animals needed settling; the property relation made animals manageable resources and assigned responsibility for their care to identifiable owners.
% FOUNDING_PROBLEM_CORROBORATION: Animal-use industries and veterinary bodies attest that the problem (secure food and medicine, safe coexistence) is live and that ownership remains the workable mechanism. Abolitionist legal scholars, nutrition scientists, and the growth of plant- and cell-based production attest that the material problem can be met without ownership, shifting the status toward dead. No party inside the benefiting set attests that the founding problem is dead.
narrative_ontology:disappearance_verdict(animal_moral_status__abolitionist_reading, world_rearranges).
narrative_ontology:founding_problem_status(animal_moral_status__abolitionist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(animal_moral_status__abolitionist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(animal_moral_status__abolitionist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(animal_moral_status__abolitionist_reading, 0.88, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(animal_moral_status__abolitionist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(animal_moral_status__abolitionist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(animal_moral_status__abolitionist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is authored high (0.88) because the abolitionist reading measures the wrong at the level of the use-relationship itself: the animal loses its body, offspring, and life, and no welfare standard returns any of it. Suppression (0.82) is high because persistence depends on the property relation plus enforcement: animals cannot exit or sue, and humans acting on their behalf face prosecution, surveillance, and civil liability. Theater (0.58) is moderate-high because the welfare apparatus is real activity that mostly maintains the use-relationship's legitimacy rather than reducing the number of animals used. Accessibility collapse (0.60) is mid-range: for the animals alternatives are fully collapsed, but for humans alternative food and medicine systems exist and are growing, which is why the reading is not a mountain. Resistance (0.45) reflects real opposition from advocates and from the animals themselves, though it is weak against the property regime. The temporal series run on one shared time grid and track industrial intensification: extraction and suppression rise as the number of animals used and the enforcement machinery grow, and the theater ratio rises with the welfare layer that accompanies them.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge sharply. From the industries' and consumers' seats the arrangement delivers real goods (protein, medicine, companionship) at low cost, and the property relation appears as ordinary ownership. From the animals' seats the same arrangement is total: no exit, no voice, and no remainder after use. The welfare regulator's seat sits between: it administers a real reduction in suffering on some measures while its authority depends on the continuation of use. The engine computes these per-seat divergences from the declared power/exit/role data; the reading does not need to assert them.
 *
 * DIRECTIONALITY LOGIC:
 *   The animals are declared victims and carry powerless/trapped positions, which puts them at the full-target end: the constraint extracts everything and offers no exit. The industries and consumers are declared beneficiaries with organized power and mobile or arbitrage exits, which puts them at the beneficiary end: the constraint subsidizes them. The regulators are agenda setters without a declared beneficiary or victim position, so they sit intermediate: they sustain the regime but also impose real costs on the industries. The advocates are excluded cost bearers, constrained but not trapped, so they sit between: they pay for opposition without capturing anything.
 *
 * MANDATROPHY ANALYSIS:
 *   The welfare layer is the mandatrophy-prone component: it was built to reduce suffering and now also functions to make the use-relationship presentable. The classification keeps this distinct from the property relation itself: the property regime is actively enforced and benefits concentrated seats, while the welfare apparatus shows the theater signature of a function that has partly outlived its stated purpose. The reading does not claim the property relation is inert; it claims the welfare justification is.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the animal_moral_status kernel: where is the disagreement with the sibling readings structurally located?',
    'Compare the readings'' axioms. If a sibling accepts sentience-based moral standing but denies that property is per se wrong, the disagreement sits in the legal-status premise; if a sibling denies standing itself, it sits in the moral-status premise.',
    'If the disagreement is in the legal-status premise, the abolitionist reading shares moral ground with the welfare reading and differs only on remedy; if it is in the moral-status premise, no common ground exists and the readings are incommensurable.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the abolitionist reading''s disagreement with its sibling readings is located.').

omega_variable(
    property_status_contingent_or_structural,
    'Is animal property status a contingent legal arrangement that could be abolished while human-animal relations continue, or is it the structural mechanism that constitutes the victimization?',
    'Observe jurisdictions or institutions that strip some incidents of property status (habeas petitions, constitutional personhood, guardianship models) and see whether the use-relationship persists in modified form.',
    'If property status is contingent, the arrangement is coordination-bearing with correctable extraction; if structural, it is pure extraction and no welfare reform can change its character.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(property_status_contingent_or_structural, conceptual, 'Whether property status is contingent or structural determines the reading''s classification.').

omega_variable(
    welfare_layer_function,
    'Does the welfare apparatus primarily reduce animal suffering, or does it primarily legitimize continued use by making it presentable?',
    'Measure animals-used counts and suffering outcomes across jurisdictions with stronger versus weaker welfare standards; if use volume and total suffering are uncorrelated with welfare stringency, the legitimizing function dominates.',
    'Determines whether the theater ratio should be authored higher or lower, and whether the human beneficiaries'' gains include genuine mitigation rather than pure rent.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(welfare_layer_function, empirical, 'Whether welfare regulation mitigates suffering or legitimizes use.').

omega_variable(
    moral_personhood_basis,
    'Does sentience alone ground moral personhood sufficient to override property claims, or does personhood require capacities that animals lack?',
    'Philosophical argument combined with empirical work on animal cognition and with legal recognition in personhood litigation.',
    'If sentience suffices, the property relation is a rights violation; if not, the property reading is correct and the abolitionist reading is a category error.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(moral_personhood_basis, conceptual, 'The kernel question: what grounds moral personhood.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(animal_moral_status__abolitionist_reading, 1900, 2020).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(anim_tr_t1900, animal_moral_status__abolitionist_reading, theater_ratio, 1900, 0.2).
narrative_ontology:measurement(anim_tr_t1924, animal_moral_status__abolitionist_reading, theater_ratio, 1924, 0.26).
narrative_ontology:measurement(anim_tr_t1948, animal_moral_status__abolitionist_reading, theater_ratio, 1948, 0.34).
narrative_ontology:measurement(anim_tr_t1972, animal_moral_status__abolitionist_reading, theater_ratio, 1972, 0.44).
narrative_ontology:measurement(anim_tr_t1996, animal_moral_status__abolitionist_reading, theater_ratio, 1996, 0.52).
narrative_ontology:measurement(anim_tr_t2020, animal_moral_status__abolitionist_reading, theater_ratio, 2020, 0.58).

% Extraction over time
narrative_ontology:measurement(anim_be_t1900, animal_moral_status__abolitionist_reading, base_extractiveness, 1900, 0.76).
narrative_ontology:measurement(anim_be_t1924, animal_moral_status__abolitionist_reading, base_extractiveness, 1924, 0.78).
narrative_ontology:measurement(anim_be_t1948, animal_moral_status__abolitionist_reading, base_extractiveness, 1948, 0.81).
narrative_ontology:measurement(anim_be_t1972, animal_moral_status__abolitionist_reading, base_extractiveness, 1972, 0.84).
narrative_ontology:measurement(anim_be_t1996, animal_moral_status__abolitionist_reading, base_extractiveness, 1996, 0.86).
narrative_ontology:measurement(anim_be_t2020, animal_moral_status__abolitionist_reading, base_extractiveness, 2020, 0.88).

% Suppression requirement over time
narrative_ontology:measurement(anim_su_t1900, animal_moral_status__abolitionist_reading, suppression_requirement, 1900, 0.5).
narrative_ontology:measurement(anim_su_t1924, animal_moral_status__abolitionist_reading, suppression_requirement, 1924, 0.55).
narrative_ontology:measurement(anim_su_t1948, animal_moral_status__abolitionist_reading, suppression_requirement, 1948, 0.62).
narrative_ontology:measurement(anim_su_t1972, animal_moral_status__abolitionist_reading, suppression_requirement, 1972, 0.7).
narrative_ontology:measurement(anim_su_t1996, animal_moral_status__abolitionist_reading, suppression_requirement, 1996, 0.77).
narrative_ontology:measurement(anim_su_t2020, animal_moral_status__abolitionist_reading, suppression_requirement, 2020, 0.82).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(animal_moral_status__abolitionist_reading, resource_allocation).
narrative_ontology:affects_constraint(animal_moral_status__abolitionist_reading, animal_moral_status__property_reading).
narrative_ontology:affects_constraint(animal_moral_status__abolitionist_reading, animal_moral_status__welfare_reading).

% DUAL FORMULATION NOTE:
% Constraint family animal_moral_status. Each member is one reading of the same kernel and is Îµ-invariant on its own: the abolitionist reading assesses the standing use-arrangement from a personhood premise, and the sibling readings assess the same arrangement from different moral-status premises, which is why their Îµ values differ. The family is linked so that contamination or revision in one reading propagates to the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

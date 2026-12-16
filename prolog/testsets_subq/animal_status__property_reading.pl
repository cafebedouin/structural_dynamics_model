% ============================================================================
% CONSTRAINT STORY: animal_status__property_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_animal_status__property_reading, []).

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
 *   constraint_id: animal_status__property_reading
 *   human_readable: Animal Status as Property: Legal Objecthood Without Independent Standing
 *   domain: ethics/legal/political-economy
 *
 * SUMMARY:
 *   This story is one reading of the animal_status kernel: the property
 *   reading, in which animals are legal objects with no independent moral
 *   standing and human ownership is unrestricted except by welfare statutes.
 *   The constraint it instantiates is the standing legal arrangement by which
 *   animals are owned, transferred, and used, with cruelty statutes operating
 *   as human-directed limits on the manner of use. The referent for
 *   extractiveness is that standing arrangement, assessed by this reading's
 *   own lights: because the reading locates all moral interest on the human
 *   side, the arrangement extracts almost nothing from the parties it
 *   recognizes (about 0.05), and its costs fall on entities the reading does
 *   not count as parties. Sibling readings of the same kernel
 *   (welfare_reading, abolitionist_reading) share the referent but not the
 *   epsilon: the welfare reading treats animal sentience as a legally
 *   cognizable interest (moderate extraction), and the abolitionist reading
 *   treats the same arrangement as a rights-violating extraction from animals
 *   (high extraction). They are separate constraints in one family, linked
 *   through network.affects_constraints, not one constraint with a
 *   measurement parameter. The interval is a normalized three-decade window
 *   (t=0 is roughly the mid-1990s; t=30 is the present).
 *
 * KEY AGENTS:
 *   - livestock_and_production_operators: primary beneficiary and cost bearer (organized/constrained) - capture use value, absorb welfare compliance
 *   - companion_animal_households: beneficiary and cost bearer (moderate/mobile) - non-market benefit, genuinely easy exit
 *   - animal_welfare_regulators: agenda setter (institutional/constrained) - enforce cruelty statutes against owners
 *   - civil_courts: observer (institutional/analytical) - resolve human-to-human property disputes
 *   - animals_as_legal_objects: excluded non-agent seat (powerless/trapped) - owned, no standing
 *   - animal_advocacy_organizations: excluded (organized/constrained) - would object, lacks standing
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(animal_status__property_reading, 0.05).
domain_priors:suppression_score(animal_status__property_reading, 0.2).
domain_priors:theater_ratio(animal_status__property_reading, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(animal_status__property_reading, extractiveness, 0.05).
narrative_ontology:constraint_metric(animal_status__property_reading, suppression_requirement, 0.2).
narrative_ontology:constraint_metric(animal_status__property_reading, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(animal_status__property_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(animal_status__property_reading, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(animal_status__property_reading, rope).
narrative_ontology:human_readable(animal_status__property_reading, "Animal Status as Property: Legal Objecthood Without Independent Standing").
narrative_ontology:topic_domain(animal_status__property_reading, "ethics/legal/political-economy").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(animal_status__property_reading, '205a6ad7-65b8-4e9a-ba70-4be4c023d18c').
narrative_ontology:cs_kernel_codification('205a6ad7-65b8-4e9a-ba70-4be4c023d18c', formalized).
narrative_ontology:cs_authority_grounding('205a6ad7-65b8-4e9a-ba70-4be4c023d18c', practice).
narrative_ontology:cs_interpretation_layer_present('205a6ad7-65b8-4e9a-ba70-4be4c023d18c').
narrative_ontology:cs_reading_relation('205a6ad7-65b8-4e9a-ba70-4be4c023d18c', animal_status__welfare_reading, coexists_with).
narrative_ontology:cs_reading_relation('205a6ad7-65b8-4e9a-ba70-4be4c023d18c', animal_status__abolitionist_reading, forecloses).
narrative_ontology:cs_axiom('205a6ad7-65b8-4e9a-ba70-4be4c023d18c', foundational, animals_lack_independent_moral_standing).
narrative_ontology:cs_axiom_status(animals_lack_independent_moral_standing, holdable).
narrative_ontology:cs_axiom_grounding('205a6ad7-65b8-4e9a-ba70-4be4c023d18c', animals_lack_independent_moral_standing, deontological).
narrative_ontology:cs_axiom('205a6ad7-65b8-4e9a-ba70-4be4c023d18c', secondary, welfare_duties_are_human_directed).
narrative_ontology:cs_axiom_status(welfare_duties_are_human_directed, holdable).
narrative_ontology:cs_axiom_grounding('205a6ad7-65b8-4e9a-ba70-4be4c023d18c', welfare_duties_are_human_directed, conventional).
narrative_ontology:cs_axiom('205a6ad7-65b8-4e9a-ba70-4be4c023d18c', secondary, unrestricted_dominion_over_animals).
narrative_ontology:cs_axiom_status(unrestricted_dominion_over_animals, overridden).
narrative_ontology:cs_axiom_grounding('205a6ad7-65b8-4e9a-ba70-4be4c023d18c', unrestricted_dominion_over_animals, conventional).
narrative_ontology:cs_reference_frame('205a6ad7-65b8-4e9a-ba70-4be4c023d18c', animals_as_objects_of_property).
narrative_ontology:cs_drift_state('205a6ad7-65b8-4e9a-ba70-4be4c023d18c', contemporary_statutory_welfare_regime, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('205a6ad7-65b8-4e9a-ba70-4be4c023d18c', '').
narrative_ontology:cs_kernel_id(animal_status__property_reading, animal_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(animal_status__property_reading, livestock_and_production_operators).
narrative_ontology:constraint_beneficiary(animal_status__property_reading, companion_animal_households).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(animal_status__property_reading, livestock_and_production_operators).
narrative_ontology:constraint_victim(animal_status__property_reading, companion_animal_households).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold title to large numbers of animals used for food, fiber, and byproducts. Title gives them the right to possess, breed, move, sell, and slaughter, bounded by statutory minimums on housing, transport, and killing methods. They carry the compliance cost of those minimums and the inspection burden that comes with them. Leaving the activity means writing off specialized capital, so they mostly stay and absorb the rules rather than exit.
narrative_ontology:constraint_stakeholder(animal_status__property_reading, livestock_and_production_operators, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(animal_status__property_reading, livestock_and_production_operators, payer).

% Hold title to animals kept for companionship. They receive affection and take on daily care duties, plus vaccination, licensing, and anti-cruelty requirements. In a divorce or dispute the animal is distributed along with the rest of the property; the household can rehome, but the animal cannot leave with a claim of its own. Exit is genuinely available: they can simply choose not to keep animals.
narrative_ontology:constraint_stakeholder(animal_status__property_reading, companion_animal_households, beneficiary,
    moderate, biographical, mobile, local).
narrative_ontology:stakeholder_secondary_role(animal_status__property_reading, companion_animal_households, payer).

% Administer the cruelty statutes: write standards, license premises, inspect, seize, and prosecute. Their authority runs against owners, not for animals; the statutory mandate is written as a limit on human conduct, and an animal's condition enters the file as evidence of that conduct. Budget, statutory text, and political direction bound what they can actually enforce.
narrative_ontology:constraint_stakeholder(animal_status__property_reading, animal_welfare_regulators, agenda_setter,
    institutional, generational, constrained, national).

% Adjudicate disputes between humans over animals: title, sale, injury to a kept animal, liability when an animal damages a third party, and in some systems custody in family proceedings. They hear no testimony from animals and weigh an animal's interest only insofar as it bears on a human's duty or on property value.
narrative_ontology:constraint_stakeholder(animal_status__property_reading, civil_courts, observer,
    institutional, generational, analytical, national).

% Are the thing owned. They cannot bring or join a claim, hold property, or assert an interest a court must weigh on its own account. Their condition reaches the legal record through the owner's conduct and the regulator's findings. Whatever they would say is not part of the proceeding.
narrative_ontology:constraint_stakeholder(animal_status__property_reading, animals_as_legal_objects, excluded,
    powerless, biographical, trapped, local).
narrative_ontology:stakeholder_non_agent(animal_status__property_reading, animals_as_legal_objects).

% Argue that animals should hold rights, or at least interests courts must weigh. They lobby, publish, campaign around welfare standards, and litigate where they can, though standing is usually denied when they sue on an animal's behalf. They can move the statutory minimums but not the objecthood that makes those minimums the only route in.
narrative_ontology:constraint_stakeholder(animal_status__property_reading, animal_advocacy_organizations, excluded,
    organized, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(animal_status__property_reading, livestock_and_production_operators).
narrative_ontology:fixing_cost_class(animal_status__property_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Assigns control over animals that can be possessed, moved, used, and injured, so that humans do not compete over them; and sets a statutory floor on the manner of use so that owners do not impose unlimited costs on public sensibility, on neighbours, or on each other.
% TRANSFER_FUNCTION: Moves title and use value over animals to the humans who hold them, and moves the income from animal use to title holders; in the other direction it moves compliance costs onto owners as welfare duties, and moves compensation from owners to third parties when an animal damages person or property.
% ABSENT_VOICES: The animals. They are not parties and cannot be heard as themselves; their condition appears only through owners' accounts, regulators' findings, and advocates' claims made on their behalf. Advocacy organizations are the nearest human proxy and they lack standing in most systems.
% DISAPPEARANCE_RATIONALE: If animal property disappeared overnight, livestock and byproduct supply chains, companion households, veterinary practice, research protocols, and the welfare statutes that attach to ownership would all have to be rebuilt on some other allocation rule; the statutes that regulate use would lose their addressee. The allocation function is real even though its costs fall on entities this reading does not count.
% FOUNDING_PROBLEM: Animals are mobile, useful, possessable, and can be harmed. Without a rule assigning control, humans would compete for them, no one could invest in keeping them, and no one would be answerable for their treatment.
% FOUNDING_PROBLEM_CORROBORATION: Legal-historical scholarship outside the benefiting parties attests that animal rules descend from general possession and property doctrine rather than from any animal-specific policy, and veterinary and shelter practitioners attest the care-investment function. Animal-law scholars and advocacy organizations dispute the framing, arguing that ownership created the competition it claims to solve. The title-holding parties are the least reliable witnesses to the founding problem's status.
narrative_ontology:disappearance_verdict(animal_status__property_reading, world_rearranges).
narrative_ontology:founding_problem_status(animal_status__property_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(animal_status__property_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(animal_status__property_reading, 'none', 1).
narrative_ontology:epsilon_provenance(animal_status__property_reading, 0.05, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(animal_status__property_reading_tests).
:- end_tests(animal_status__property_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is near zero (0.05) by this reading's own accounting: the only measured transfers run among humans - welfare compliance costs from owners toward the public, compensation from owners to third parties - and these are small relative to the value of settled allocation. Suppression is low (0.20) because compliance is mostly voluntary and the human parties have alternatives, including the alternative of not keeping animals. Theater is moderate (0.22) and rising across the series: the allocation function is genuine, but cruelty statutes carry a large expressive share relative to enforcement capacity. Accessibility collapse (0.30) is low because other allocation regimes (guardianship, communal tenure, wild sovereignty) remain conceivable and exist somewhere. Resistance (0.30) comes from advocates pressing for standing and from owners resisting welfare tightening. The temporal series runs on one shared seven-point grid so every metric is authored at every examined time; the rising suppression series tracks the growth of welfare enforcement machinery over the interval, and the final points match the story-level scalars.
 *
 * PERSPECTIVAL GAP:
 *   From the title holder's seat the arrangement is a settled allocation that also carries obligations; from the regulator's seat it is a chronically under-resourced statutory mandate; from the advocate's seat it is a closed door; from the animal's position it is simply the wall. The same structure reads as coordination from one seat and as confinement from another. The engine computes that divergence from power and exit options, not from this prose.
 *
 * DIRECTIONALITY LOGIC:
 *   Title holders are the declared beneficiaries: the constraint grants them use rights, so their directionality sits near the beneficiary end. Companion households are beneficiaries too, but with less at stake and easier exit, so they sit nearer the middle. Regulators administer without collecting; courts neither collect nor pay. The animals, if counted as agents, would derive as full targets (powerless, trapped) - which is precisely why they are authored with agent set to false under this reading: they are not parties to the derivation at all. That exclusion, not any metric, is where this reading differs from its siblings.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question here is whether the arrangement is a functioning allocation, a vestigial formality, or an extraction dressed as allocation. This story's metrics place it at the coordination end: extraction sits at the coordination floor for resource allocation, theater is low, and the allocation function still operates. The vestigial hypothesis is not idle, though - welfare statutes could be expressive rather than functional, which is why the welfare_statute_functionality omega exists. The classification prevents two errors: reading near-zero epsilon as proof that no one bears costs (that number comes from the reading's frame, not from the arrangement's facts), and reading the abolitionist epsilon back into this reading (which would collapse three structurally distinct constraints into one).
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_location_standing_of_the_animal,
    'Where does the disagreement between the property, welfare, and abolitionist readings of animal_status actually sit?',
    'Structural comparison of the three readings'' party sets: the property reading counts no animal as a party, the welfare reading admits animal interests as a constraint on use, the abolitionist reading makes animals the primary rights-bearing party.',
    'If the disagreement were only about enforcement intensity, the readings would collapse into one constraint with different metrics. Because it is about who counts as a party, they are structurally distinct constraints with different epsilon for the same referent.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(reading_location_standing_of_the_animal, conceptual, 'Whether the kernel disagreement is about standing or about enforcement intensity.').

omega_variable(
    naturalness_of_object_status,
    'Is animals-as-legal-objects a structural feature of the moral order, or a constructed legal convention that benefits title holders?',
    'Comparative legal study of jurisdictions that have replaced property status with guardianship or sentience-based models, asking whether the allocation functions performed differ in kind or only in form.',
    'If constructed, the near-zero extractiveness measures this reading''s frame rather than the arrangement''s operation, and a false-summit critique of the objecthood claim applies.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(naturalness_of_object_status, conceptual, 'Whether objecthood is natural or constructed-and-benefiting.').

omega_variable(
    invisible_cost_bearers,
    'Do the arrangement''s costs fall on entities this reading excludes from the victim set?',
    'Independent welfare-science measures of animal morbidity under standard confinement, transport, and killing practices, compared against this reading''s zero animal victim count.',
    'If substantial, the same referent arrangement classifies as extraction under the abolitionist reading while remaining near-zero here; the divergence isolates the role of standing in classification rather than the role of facts.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(invisible_cost_bearers, empirical, 'Whether uncounted parties bear the arrangement''s costs.').

omega_variable(
    welfare_statute_functionality,
    'Do welfare statutes functionally constrain animal use, or are they largely expressive?',
    'Enforcement data: inspection rates, prosecution rates, and penalties relative to the value of the regulated activity.',
    'If largely expressive, the theater ratio rises and the ''except by welfare statutes'' clause is closer to performance than to a real limit on ownership.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(welfare_statute_functionality, empirical, 'Whether the welfare exception actually binds.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(animal_status__property_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(anim_tr_t0, animal_status__property_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(anim_tr_t5, animal_status__property_reading, theater_ratio, 5, 0.16).
narrative_ontology:measurement(anim_tr_t10, animal_status__property_reading, theater_ratio, 10, 0.17).
narrative_ontology:measurement(anim_tr_t15, animal_status__property_reading, theater_ratio, 15, 0.18).
narrative_ontology:measurement(anim_tr_t20, animal_status__property_reading, theater_ratio, 20, 0.2).
narrative_ontology:measurement(anim_tr_t25, animal_status__property_reading, theater_ratio, 25, 0.21).
narrative_ontology:measurement(anim_tr_t30, animal_status__property_reading, theater_ratio, 30, 0.22).

% Extraction over time
narrative_ontology:measurement(anim_be_t0, animal_status__property_reading, base_extractiveness, 0, 0.03).
narrative_ontology:measurement(anim_be_t5, animal_status__property_reading, base_extractiveness, 5, 0.03).
narrative_ontology:measurement(anim_be_t10, animal_status__property_reading, base_extractiveness, 10, 0.04).
narrative_ontology:measurement(anim_be_t15, animal_status__property_reading, base_extractiveness, 15, 0.04).
narrative_ontology:measurement(anim_be_t20, animal_status__property_reading, base_extractiveness, 20, 0.04).
narrative_ontology:measurement(anim_be_t25, animal_status__property_reading, base_extractiveness, 25, 0.05).
narrative_ontology:measurement(anim_be_t30, animal_status__property_reading, base_extractiveness, 30, 0.05).

% Suppression requirement over time
narrative_ontology:measurement(anim_su_t0, animal_status__property_reading, suppression_requirement, 0, 0.08).
narrative_ontology:measurement(anim_su_t5, animal_status__property_reading, suppression_requirement, 5, 0.1).
narrative_ontology:measurement(anim_su_t10, animal_status__property_reading, suppression_requirement, 10, 0.12).
narrative_ontology:measurement(anim_su_t15, animal_status__property_reading, suppression_requirement, 15, 0.14).
narrative_ontology:measurement(anim_su_t20, animal_status__property_reading, suppression_requirement, 20, 0.16).
narrative_ontology:measurement(anim_su_t25, animal_status__property_reading, suppression_requirement, 25, 0.18).
narrative_ontology:measurement(anim_su_t30, animal_status__property_reading, suppression_requirement, 30, 0.2).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(animal_status__property_reading, resource_allocation).
narrative_ontology:affects_constraint(animal_status__property_reading, animal_status__welfare_reading).
narrative_ontology:affects_constraint(animal_status__property_reading, animal_status__abolitionist_reading).

% DUAL FORMULATION NOTE:
% The animal_status kernel decomposes into three readings sharing one referent (the standing arrangement of animal use) but not one beneficiary/victim structure: the property reading counts only humans as parties, the welfare reading admits animal interests as constraints, and the abolitionist reading makes animals the primary victims. Because epsilon is reading-indexed, the three carry very different values for the same arrangement - they are separate constraints, not one constraint measured three ways.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

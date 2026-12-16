% ============================================================================
% CONSTRAINT STORY: animal_status_kernel__property_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_animal_status_kernel__property_reading, []).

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
 *   constraint_id: animal_status_kernel__property_reading
 *   human_readable: Animal Property Status â ownership-grounded moral considerability
 *   domain: moral_philosophy/animal_ethics/legal_theory
 *
 * SUMMARY:
 *   This constraint is the property reading of the animal status kernel: the
 *   standing arrangement in which animals are legal property and their moral
 *   considerability is carried by the ownership relation. Under it an
 *   animal's protection runs through its owner: a third party who injures the
 *   animal wrongs the owner, and anti-cruelty statutes are enforced largely
 *   as protections of property value rather than of an animal's own interest.
 *   The arrangement allocates custody, upkeep, liability, and decision rights
 *   over hundreds of millions of animals and coordinates a vast range of
 *   human activity (food, fiber, research, transport, companionship,
 *   veterinary care) around one legal form. Extractiveness here refers to
 *   that standing arrangement as it operates, not to any alternative a critic
 *   would prefer. The reading presents itself as a natural order (animals
 *   exist for human use); the framework records the presentation without
 *   accepting it: the arrangement requires active enforcement and produces
 *   identifiable cost-bearers, so it is not authored as a natural law.
 *
 * KEY AGENTS:
 *   - - animal_owners_of_record: Primary beneficiary and title-holder (powerful/mobile) â decision rights, protected interest, captures use value
 *   - - commercial_animal_industries: Primary agenda-setter and beneficiary (institutional/arbitrage) â shapes exemptions and enforcement, captures surplus
 *   - - companion_animal_households: Beneficiary (moderate/mobile) â ordinary title-holders receiving companionship, bearing care costs
 *   - - farmed_animal_workers: Payer (powerless/constrained) â occupational injury and strain, low leverage
 *   - - rural_communities_near_facilities: Payer (moderate/constrained) â environmental burden, limited leverage
 *   - - small_scale_keepers: Payer and secondary beneficiary (moderate/constrained) â compliance costs, consolidation pressure
 *   - - farmed_animals: Excluded (powerless/trapped) â the substrate of the arrangement, with no standing to be a party
 *   - - non_owner_advocates: Excluded (organized/mobile) â would speak for animals they do not own, lack standing
 *   - - anticruelty_enforcement_agencies: Agenda-setter, constrained (institutional/constrained) â enforce a largely property-protective statute within exemptions and budgets
 *   - - animal_law_scholars: Analytical observer (analytical/analytical) â see the whole structure and its alternatives
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(animal_status_kernel__property_reading, 0.85).
domain_priors:suppression_score(animal_status_kernel__property_reading, 0.8).
domain_priors:theater_ratio(animal_status_kernel__property_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(animal_status_kernel__property_reading, extractiveness, 0.85).
narrative_ontology:constraint_metric(animal_status_kernel__property_reading, suppression_requirement, 0.8).
narrative_ontology:constraint_metric(animal_status_kernel__property_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(animal_status_kernel__property_reading, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(animal_status_kernel__property_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(animal_status_kernel__property_reading, tangled_rope).
narrative_ontology:human_readable(animal_status_kernel__property_reading, "Animal Property Status â ownership-grounded moral considerability").
narrative_ontology:topic_domain(animal_status_kernel__property_reading, "moral_philosophy/animal_ethics/legal_theory").

domain_priors:requires_active_enforcement(animal_status_kernel__property_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(animal_status_kernel__property_reading, '61cefb9b-1d30-4c64-9c61-9273b4f39a65').
narrative_ontology:cs_kernel_codification('61cefb9b-1d30-4c64-9c61-9273b4f39a65', formalized).
narrative_ontology:cs_authority_grounding('61cefb9b-1d30-4c64-9c61-9273b4f39a65', lineage).
narrative_ontology:cs_interpretation_layer_present('61cefb9b-1d30-4c64-9c61-9273b4f39a65').
narrative_ontology:cs_reading_relation('61cefb9b-1d30-4c64-9c61-9273b4f39a65', animal_status_kernel__welfare_reading, coexists_with).
narrative_ontology:cs_reading_relation('61cefb9b-1d30-4c64-9c61-9273b4f39a65', animal_status_kernel__abolitionist_reading, forecloses).
narrative_ontology:cs_axiom('61cefb9b-1d30-4c64-9c61-9273b4f39a65', foundational, ownership_grounds_moral_considerability).
narrative_ontology:cs_axiom_status(ownership_grounds_moral_considerability, holdable).
narrative_ontology:cs_axiom_grounding('61cefb9b-1d30-4c64-9c61-9273b4f39a65', ownership_grounds_moral_considerability, conventional).
narrative_ontology:cs_axiom('61cefb9b-1d30-4c64-9c61-9273b4f39a65', foundational, economic_value_exhausts_animal_value).
narrative_ontology:cs_axiom_status(economic_value_exhausts_animal_value, holdable).
narrative_ontology:cs_axiom_grounding('61cefb9b-1d30-4c64-9c61-9273b4f39a65', economic_value_exhausts_animal_value, conventional).
narrative_ontology:cs_axiom('61cefb9b-1d30-4c64-9c61-9273b4f39a65', secondary, absolute_owner_discretion).
narrative_ontology:cs_axiom_status(absolute_owner_discretion, overridden).
narrative_ontology:cs_axiom_grounding('61cefb9b-1d30-4c64-9c61-9273b4f39a65', absolute_owner_discretion, conventional).
narrative_ontology:cs_reference_frame('61cefb9b-1d30-4c64-9c61-9273b4f39a65', ownership_grounds_considerability).
narrative_ontology:cs_drift_state('61cefb9b-1d30-4c64-9c61-9273b4f39a65', contemporary_welfare_statute_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('61cefb9b-1d30-4c64-9c61-9273b4f39a65', '').
narrative_ontology:cs_kernel_id(animal_status_kernel__property_reading, animal_status_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(animal_status_kernel__property_reading, animal_owners_of_record).
narrative_ontology:constraint_beneficiary(animal_status_kernel__property_reading, commercial_animal_industries).
narrative_ontology:constraint_beneficiary(animal_status_kernel__property_reading, companion_animal_households).
narrative_ontology:constraint_victim(animal_status_kernel__property_reading, farmed_animal_workers).
narrative_ontology:constraint_victim(animal_status_kernel__property_reading, rural_communities_near_facilities).
narrative_ontology:constraint_victim(animal_status_kernel__property_reading, small_scale_keepers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(animal_status_kernel__property_reading, small_scale_keepers).
narrative_ontology:constraint_vindicates(animal_status_kernel__property_reading, anticruelty_as_property_protection).
narrative_ontology:constraint_vindicates(animal_status_kernel__property_reading, economic_value_as_sole_measure).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold legal title to animals and with it the decision rights over use, breeding, transfer, labor, and killing. The law protects their interest against third parties who injure the animal, and anti-cruelty statutes are enforced largely as protection of their property. They can sell, give away, or abandon title; the animal cannot.
narrative_ontology:constraint_stakeholder(animal_status_kernel__property_reading, animal_owners_of_record, beneficiary,
    powerful, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(animal_status_kernel__property_reading, animal_owners_of_record, agenda_setter).

% Concentrated holders and processors in food, fiber, research, and entertainment. They shape the statutory exemptions, inspection regimes, and enforcement priorities that determine how far anti-cruelty law reaches, and they capture the surplus value of animal bodies and labor. Capital is mobile across jurisdictions; the animals are not.
narrative_ontology:constraint_stakeholder(animal_status_kernel__property_reading, commercial_animal_industries, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(animal_status_kernel__property_reading, commercial_animal_industries, beneficiary).

% Ordinary people holding title over animals kept for companionship. They receive affection, labor, and status, and they bear veterinary and care costs. The same title that protects them against a neighbor who harms their animal also lets them surrender, rehome, or euthanize it. The animal's protection depends on their continuing ownership.
narrative_ontology:constraint_stakeholder(animal_status_kernel__property_reading, companion_animal_households, beneficiary,
    moderate, biographical, mobile, local).

% Do the confinement, transport, and killing work that converts animals into products. They bear high injury rates, repetitive strain, respiratory exposure, low wages, and psychological strain, while the surplus goes to the holders of the animals and the processors. Leaving means losing income in regions where this is one of few employers.
narrative_ontology:constraint_stakeholder(animal_status_kernel__property_reading, farmed_animal_workers, payer,
    powerless, immediate, constrained, regional).

% Live with water and air impacts from concentrated animal operations. Their property values, health, and land use are shaped by a regime in which mass confinement is legally ordinary and complaints are processed as nuisance or trespass questions. Relocating is costly; their leverage over the operations is limited.
narrative_ontology:constraint_stakeholder(animal_status_kernel__property_reading, rural_communities_near_facilities, payer,
    moderate, generational, constrained, regional).

% Hold title to a few animals and both benefit from the ownership form and pay for it: compliance costs, liability exposure, and consolidation pressure from larger holders. Their title gives them the same rights in principle as the largest operator, while enforcement and market structure treat them very differently.
narrative_ontology:constraint_stakeholder(animal_status_kernel__property_reading, small_scale_keepers, payer,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(animal_status_kernel__property_reading, small_scale_keepers, beneficiary).

% Are the substrate of the arrangement: their bodies, labor, reproduction, and lives are what is allocated. They cannot be a party, have no voice in the forum that decides their use, and hold no recognized interest separate from their owner's. If the conversation admitted them they would be its strongest objector; under this arrangement they are not in it.
narrative_ontology:constraint_stakeholder(animal_status_kernel__property_reading, farmed_animals, excluded,
    powerless, immediate, trapped, local).

% Organizations and individuals who would speak for animals they do not own. They generally lack standing to sue on an animal's behalf, depend on an owner or a state cruelty statute to act, and are resisted by the holders whose conduct they challenge. They can move between jurisdictions and forums, but the animal's interest enters court only through someone else's title.
narrative_ontology:constraint_stakeholder(animal_status_kernel__property_reading, non_owner_advocates, excluded,
    organized, biographical, mobile, national).

% Investigate complaints, seize animals, and prosecute neglect. Their authority is bounded by statutory exemptions for farm animals in many jurisdictions, by owner property protections, by budgets, and by the need to place seized animals. They enforce a statute courts often read as protecting the owner's property as much as the animal.
narrative_ontology:constraint_stakeholder(animal_status_kernel__property_reading, anticruelty_enforcement_agencies, agenda_setter,
    institutional, immediate, constrained, local).

% Study and testify about the structure: how title functions, where anti-cruelty law is property-protective, and what alternatives (guardianship, legal personhood, state custody) have been tried. They hold no animals and set no rules; their position lets them see the whole arrangement and its alternatives at once.
narrative_ontology:constraint_stakeholder(animal_status_kernel__property_reading, animal_law_scholars, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(animal_status_kernel__property_reading, commercial_animal_industries).
narrative_ontology:fixing_cost_class(animal_status_kernel__property_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates custody, upkeep, and liability for animals living within human society: it answers who feeds, houses, insures, and pays for an animal, who is liable when the animal causes harm, and who decides on care, transfer, and death. It also creates a single legal party who can be sued or prosecuted in connection with the animal.
% TRANSFER_FUNCTION: Moves animal bodies, labor, and products (meat, milk, eggs, fiber, research data, companionship) from animals to title-holders and downstream industries, and routes any legal protection of the animal through the owner: a third party who injures the animal owes the owner, not the animal.
% ABSENT_VOICES: The animals themselves cannot be parties, cannot testify, and are owed no reasons under this reading; non-owner advocates who would speak for them lack standing except through an owner or a state cruelty statute; farm workers and affected communities have little voice relative to the holders. The excluded seats in the stakeholder list record where those voices sit.
% DISAPPEARANCE_RATIONALE: Ownership is the load-bearing structure of food production, veterinary practice, companion custody, research, and liability. If it vanished overnight, millions of animals would be left without an assigned caretaker, livestock and research systems would halt, and courts would face disputes with no party of record. The world would reorganize rather than continue unchanged.
% FOUNDING_PROBLEM: How to assign responsibility for animals living among humans: who bears upkeep costs, who is liable for harm the animal causes, who decides on care and killing, and how to avoid a commons in which no one is responsible for an animal's welfare.
% FOUNDING_PROBLEM_CORROBORATION: Owners and the industries that hold animals attest the problem is still live, pointing to strays, neglect, hoarding, and liability disputes. Legal historians and animal-law scholars outside the beneficiary set testify that the property form solved the responsibility problem by making the animal's welfare derivative of one owner's interest, and that it could be solved otherwise (guardianship, legal personhood, state custody), as some jurisdictions have begun to try. No one attests the founding problem from the animal's own seat: the animals cannot be heard in the forum that assigns them.
narrative_ontology:disappearance_verdict(animal_status_kernel__property_reading, world_rearranges).
narrative_ontology:founding_problem_status(animal_status_kernel__property_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(animal_status_kernel__property_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(animal_status_kernel__property_reading, 'none', 1).
narrative_ontology:epsilon_provenance(animal_status_kernel__property_reading, 0.85, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(animal_status_kernel__property_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(animal_status_kernel__property_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(animal_status_kernel__property_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.85 at interval end) because no countervailing moral constraint on use exists in this reading: the animal's body, labor, reproduction, and life sit within the owner's disposal, and anti-cruelty law adds only a narrow limit that courts frequently read as protecting the owner's property. Suppression is 0.80: animals have no exit, standing rules route their interests through owners, farm animals are statutorily exempt in many jurisdictions, and enforcement is discretionary and budget-bounded. The theater ratio is 0.45 and rising: welfare administration, inspection, and labeling expand while the scale of use expands faster, so a growing share of the machinery manages appearances relative to the lives actually governed. Accessibility collapse is 0.65 (alternatives such as sanctuaries, guardianship statutes, or personhood litigation exist but are institutionally hard to reach), and resistance is 0.55 (advocacy, litigation, welfare science, and alternative food markets are real but weak relative to the holders). The temporal series share one grid (0, 6, 12, 18, 24, 30) so every tracked metric is authored at every examined point: extraction rises with industrialization and consolidation, theater rises as welfare administration matures, and suppression rises as the statutory apparatus of exemptions and enforcement priorities hardens. The drift is monotonic, not cyclical. Claim and metrics are authored independently: tangled_rope is claimed from the structural read (a genuine custody-and-liability function plus asymmetric extraction plus active enforcement), not tuned to the numbers.
 *
 * PERSPECTIVAL GAP:
 *   The same legal form reads as protection from the owner's seat and as total exposure from the animal's. The owner experiences a stewardship relation with rights, responsibilities, and a protected sphere; the industry experiences a regulated production system with compliance costs and mobile capital; the worker experiences a livelihood with bodily cost and little leverage; the community experiences an externality. The animal experiences no seat at all, because the protection is a relation between the animal and third parties mediated by the owner, not a claim the animal holds. The engine computes per-seat classifications from the structural data; the excluded seat produces none, and that absence is this reading's central structural fact.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries get low directionality: owners, industries, and companion households are subsidized by the arrangement, and owners' mobile exit (they can transfer title at will) pushes them toward the beneficiary end. Payers get higher directionality: workers, neighboring communities, and small keepers bear costs with constrained exit. The excluded seats (farmed animals, non-owner advocates) do not feed the derivation: excluding animals from the victim set is a property of this reading, recorded in the victim_set_admission omega rather than smuggled into the directionality math. If animals were admitted to the victim set, a trapped, powerless agent would derive near the full-target end and the extraction profile would look very different; that counterfactual is exactly what the sibling readings of this kernel measure.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (assigning responsibility for animals among humans) is still partly served: stray, neglected, and disputed animals still need an assigned caretaker, and title supplies one. But the mandate has drifted: the claim that ownership grounds considerability is contested while the administrative function persists. Classifying as tangled_rope blocks two mislabels. Reading the custody function as pure extraction would ignore that the arrangement does solve a real allocation problem. Reading it as pure coordination would ignore that the surplus runs one way and that the arrangement must be actively enforced. Note also the false-summit risk: the reading presents itself as natural order, but a natural-law claim carrying these declared beneficiaries would be a false summit, since a genuine natural law does not concentrate gains in identifiable holders.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Is the disagreement among this kernel''s readings located at the grounding of moral considerability (ownership vs sentience vs personhood), at the victim-set boundary, or at the permitted-use rule?',
    'Compare the constraint structures emitted by each reading over the same referent: if victim sets and directionality values differ, the disagreement is at standing; if only use conditions differ, it is at permitted treatment.',
    'If the disagreement is primarily at the victim-set boundary, then classifying this reading by its metrics alone understates the structural distance between readings, because excluded parties never feed directionality.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the property reading structurally diverges from its siblings.').

omega_variable(
    considerability_grounding,
    'Does moral considerability attach to sentience, to ownership, or to personhood?',
    'Not empirically resolvable: it turns on which property grounds moral status. Empirical work on animal cognition can inform the sentience premise but cannot settle the normative step.',
    'If sentience grounds considerability, this reading''s exclusion of animals from the victim set is an artifact of property law rather than a fact about animals, and the constraint should be read as substantially more extractive than the property frame presents.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(considerability_grounding, conceptual, 'The grounding question that separates the kernel''s three readings.').

omega_variable(
    anticruelty_statute_function,
    'Do anti-cruelty statutes protect animals'' interests or owners'' property value?',
    'Case-law coding of outcomes where the animal''s interest and the owner''s interest diverge: neglect prosecutions, farm exemptions, and damages awards when a third party injures the animal.',
    'If the statutes are purely property-protective, the theater ratio is higher than authored and the reading''s claim that considerability derives from ownership is descriptively complete; if they protect animal interests independently, the welfare reading is already partly operative inside the same legal system.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(anticruelty_statute_function, empirical, 'Whether the cruelty statute layer is property-protective or animal-protective.').

omega_variable(
    victim_set_admission,
    'Is the exclusion of animals from the victim set a structural fact of the arrangement or an artifact of this reading''s normative premises?',
    'Author the sibling readings over the same referent and compare their victim sets; the difference isolates what the reading''s premises contribute from what the arrangement does.',
    'If the exclusion is an artifact, the directionality values derived for the human seats understate the extraction concentrated on the excluded class, and this constraint''s classification should be read as a lower bound on extractiveness.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_set_admission, conceptual, 'Whether the animal''s absence from the victim set is structure or reading.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(animal_status_kernel__property_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(anim_tr_t0, animal_status_kernel__property_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(anim_tr_t6, animal_status_kernel__property_reading, theater_ratio, 6, 0.15).
narrative_ontology:measurement(anim_tr_t12, animal_status_kernel__property_reading, theater_ratio, 12, 0.22).
narrative_ontology:measurement(anim_tr_t18, animal_status_kernel__property_reading, theater_ratio, 18, 0.3).
narrative_ontology:measurement(anim_tr_t24, animal_status_kernel__property_reading, theater_ratio, 24, 0.38).
narrative_ontology:measurement(anim_tr_t30, animal_status_kernel__property_reading, theater_ratio, 30, 0.45).

% Extraction over time
narrative_ontology:measurement(anim_be_t0, animal_status_kernel__property_reading, base_extractiveness, 0, 0.62).
narrative_ontology:measurement(anim_be_t6, animal_status_kernel__property_reading, base_extractiveness, 6, 0.68).
narrative_ontology:measurement(anim_be_t12, animal_status_kernel__property_reading, base_extractiveness, 12, 0.74).
narrative_ontology:measurement(anim_be_t18, animal_status_kernel__property_reading, base_extractiveness, 18, 0.79).
narrative_ontology:measurement(anim_be_t24, animal_status_kernel__property_reading, base_extractiveness, 24, 0.82).
narrative_ontology:measurement(anim_be_t30, animal_status_kernel__property_reading, base_extractiveness, 30, 0.85).

% Suppression requirement over time
narrative_ontology:measurement(anim_su_t0, animal_status_kernel__property_reading, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(anim_su_t6, animal_status_kernel__property_reading, suppression_requirement, 6, 0.64).
narrative_ontology:measurement(anim_su_t12, animal_status_kernel__property_reading, suppression_requirement, 12, 0.7).
narrative_ontology:measurement(anim_su_t18, animal_status_kernel__property_reading, suppression_requirement, 18, 0.74).
narrative_ontology:measurement(anim_su_t24, animal_status_kernel__property_reading, suppression_requirement, 24, 0.78).
narrative_ontology:measurement(anim_su_t30, animal_status_kernel__property_reading, suppression_requirement, 30, 0.8).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(animal_status_kernel__property_reading, resource_allocation).
narrative_ontology:affects_constraint(animal_status_kernel__property_reading, animal_status_kernel__welfare_reading).
narrative_ontology:affects_constraint(animal_status_kernel__property_reading, animal_status_kernel__abolitionist_reading).

% DUAL FORMULATION NOTE:
% animal_status_kernel decomposes into three readings over one referent (the standing arrangement of animal use under law), each with its own extractiveness, victim set, and stakeholders. This property reading grounds considerability in ownership and admits animals to no victim set; the welfare reading grounds it in sentience and constrains use while retaining property; the abolitionist reading grounds it in personhood and rejects property itself. The readings are linked here rather than merged, because changing the observable from ownership to sentience or personhood changes extractiveness and would otherwise violate Îµ-invariance.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

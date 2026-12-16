% ============================================================================
% CONSTRAINT STORY: animal_status__abolitionist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_animal_status__abolitionist_reading, []).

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
 *   constraint_id: animal_status__abolitionist_reading
 *   human_readable: Animal Moral Status Boundary (Abolitionist Reading)
 *   domain: ethics/legal_philosophy/political_economy
 *
 * SUMMARY:
 *   This story models the standing arrangement governing human use of animals
 *   (industrial farming, research, hunting, entertainment, breeding) as the
 *   abolitionist reading sees it: animals are rights-holders whose inherent
 *   value precludes every instrumental use, so each use category is a wrong
 *   done to an identifiable victim rather than a welfare problem to be
 *   managed. The arrangement is a legal-moral status system enforced through
 *   property law, welfare statutes, and administrative agencies. Its
 *   beneficiaries are the industries and institutions that convert animal
 *   bodies into revenue and knowledge, plus the consumers who receive cheap
 *   protein. Its victims are the animals, who are confined, dosed, bred, and
 *   killed without standing to contest. Welfare regulation is read not as
 *   mitigation but as legitimation: it establishes that use is acceptable so
 *   long as suffering is administered, raising the theater ratio while the
 *   underlying transfer continues. For Îµ, the referent is the standing
 *   arrangement, not the reading's endorsed alternative: the reading's
 *   preferred world (no instrumental use) would have Îµ near zero, but the
 *   arrangement under contest is assessed at 0.92.
 *
 * KEY AGENTS:
 *   - animals_used_instrumentally: primary target (powerless/trapped) - bear every instrumental use; no standing to contest
 *   - animal_agriculture_industry: institutional beneficiary and administrator (institutional/mobile) - converts animal bodies into revenue and lobbies the rules
 *   - research_institutions: beneficiary (institutional/constrained) - receive data and funding from animal models
 *   - human_consumers: beneficiary (organized/constrained) - receive cheap protein and familiar goods
 *   - welfare_regulators: agenda setter (institutional/mobile) - set and enforce the welfare standards that keep use lawful
 *   - animal_welfare_organizations: agenda setter and secondary beneficiary (organized/mobile) - administer improvement within the use framework
 *   - slaughterhouse_workers: payer (moderate/constrained) - bear injury and strain for wages
 *   - abolitionist_advocates: excluded (organized/constrained) - hold the position the policy conversation does not admit
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(animal_status__abolitionist_reading, 0.92).
domain_priors:suppression_score(animal_status__abolitionist_reading, 0.85).
domain_priors:theater_ratio(animal_status__abolitionist_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(animal_status__abolitionist_reading, extractiveness, 0.92).
narrative_ontology:constraint_metric(animal_status__abolitionist_reading, suppression_requirement, 0.85).
narrative_ontology:constraint_metric(animal_status__abolitionist_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(animal_status__abolitionist_reading, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(animal_status__abolitionist_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(animal_status__abolitionist_reading, snare).
narrative_ontology:human_readable(animal_status__abolitionist_reading, "Animal Moral Status Boundary (Abolitionist Reading)").
narrative_ontology:topic_domain(animal_status__abolitionist_reading, "ethics/legal_philosophy/political_economy").

domain_priors:requires_active_enforcement(animal_status__abolitionist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(animal_status__abolitionist_reading, '984f23f6-a603-477d-bade-fcb871c72088').
narrative_ontology:cs_kernel_codification('984f23f6-a603-477d-bade-fcb871c72088', formalized).
narrative_ontology:cs_authority_grounding('984f23f6-a603-477d-bade-fcb871c72088', distributed).
narrative_ontology:cs_reading_relation('984f23f6-a603-477d-bade-fcb871c72088', animal_status__welfare_reading, coexists_with).
narrative_ontology:cs_reading_relation('984f23f6-a603-477d-bade-fcb871c72088', animal_status__property_reading, forecloses).
narrative_ontology:cs_axiom('984f23f6-a603-477d-bade-fcb871c72088', foundational, inherent_value_precludes_instrumental_use).
narrative_ontology:cs_axiom_status(inherent_value_precludes_instrumental_use, holdable).
narrative_ontology:cs_axiom_grounding('984f23f6-a603-477d-bade-fcb871c72088', inherent_value_precludes_instrumental_use, deontological).
narrative_ontology:cs_axiom('984f23f6-a603-477d-bade-fcb871c72088', secondary, welfare_reform_legitimates_instrumental_use).
narrative_ontology:cs_axiom_status(welfare_reform_legitimates_instrumental_use, holdable).
narrative_ontology:cs_axiom_grounding('984f23f6-a603-477d-bade-fcb871c72088', welfare_reform_legitimates_instrumental_use, empirically_contingent).
narrative_ontology:cs_reference_frame('984f23f6-a603-477d-bade-fcb871c72088', animals_as_rights_holders).
narrative_ontology:cs_drift_state('984f23f6-a603-477d-bade-fcb871c72088', contemporary_industrial_animal_use, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('984f23f6-a603-477d-bade-fcb871c72088', '').
narrative_ontology:cs_kernel_id(animal_status__abolitionist_reading, animal_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(animal_status__abolitionist_reading, animal_agriculture_industry).
narrative_ontology:constraint_beneficiary(animal_status__abolitionist_reading, human_consumers).
narrative_ontology:constraint_beneficiary(animal_status__abolitionist_reading, research_institutions).
narrative_ontology:constraint_victim(animal_status__abolitionist_reading, animals_used_instrumentally).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(animal_status__abolitionist_reading, animal_welfare_organizations).
narrative_ontology:constraint_victim(animal_status__abolitionist_reading, slaughterhouse_workers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Bred, confined, fed, dosed, transported, and killed across farming, research, entertainment, and commercial breeding. They cannot consent, cannot contest, and hold no standing in court; their interests reach the legal system only through human representatives or welfare statutes. Nothing flows to them that their keepers do not choose to give, and every exit is closed by walls, gates, lethality, and the property status that makes their confinement lawful.
narrative_ontology:constraint_stakeholder(animal_status__abolitionist_reading, animals_used_instrumentally, payer,
    powerless, immediate, trapped, global).

% Owns and operates breeding, feeding, slaughter, and processing, and lobbies legislatures on welfare and labeling rules. Revenue flows to it from the sale of animal products, and it bears the capital cost of facilities. It can shift jurisdictions, product lines, or species, so its position is mobile relative to the animals' and the workers'.
narrative_ontology:constraint_stakeholder(animal_status__abolitionist_reading, animal_agriculture_industry, agenda_setter,
    institutional, generational, mobile, global).

% Buy meat, dairy, eggs, leather, and medicines, receiving dense protein and culturally familiar food at prices that do not include the animals' costs. Their choices are shaped by what the retail system stocks, by subsidies, and by habit. They could exit individual products, but the food environment makes exit effortful.
narrative_ontology:constraint_stakeholder(animal_status__abolitionist_reading, human_consumers, beneficiary,
    organized, biographical, constrained, global).

% Use animals as models in drug development, toxicology, and basic science, and receive grants, publications, and regulatory approval predicated on the data. Many are legally required to test on animals before human trials. They could exit use category by category, but the regulatory pathway constrains them.
narrative_ontology:constraint_stakeholder(animal_status__abolitionist_reading, research_institutions, beneficiary,
    institutional, generational, constrained, national).

% Legislatures, agriculture ministries, and agencies that set minimum standards for housing, transport, and slaughter, inspect compliance, and define which creatures count as protected animals (often excluding farmed birds and fish). They hold the authority to change the rules, and their work is justified as preventing unnecessary suffering while keeping use lawful.
narrative_ontology:constraint_stakeholder(animal_status__abolitionist_reading, welfare_regulators, agenda_setter,
    institutional, generational, mobile, national).

% Lobby, negotiate, and sometimes help enforce welfare standards alongside regulators and industry. They gain members, funding, and institutional standing from donors concerned about animals, and their strategy is to reduce suffering within the existing use framework rather than to end it.
narrative_ontology:constraint_stakeholder(animal_status__abolitionist_reading, animal_welfare_organizations, agenda_setter,
    organized, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(animal_status__abolitionist_reading, animal_welfare_organizations, beneficiary).

% Kill, cut, and pack animals for wages, often immigrant and rural workers, exposed to high injury rates and psychological strain. They receive wages and are constrained by local labor markets; exit means losing income where few alternatives exist.
narrative_ontology:constraint_stakeholder(animal_status__abolitionist_reading, slaughterhouse_workers, payer,
    moderate, biographical, constrained, regional).

% Argue that all instrumental use is wrongful and that welfare reform legitimates it. They are outside the regulatory negotiating table, and policy debate is structured around welfare terms they reject. They can keep speaking or leave the movement, but their position is not admitted as a policy option.
narrative_ontology:constraint_stakeholder(animal_status__abolitionist_reading, abolitionist_advocates, excluded,
    organized, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(animal_status__abolitionist_reading, animal_agriculture_industry).
narrative_ontology:fixing_cost_class(animal_status__abolitionist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a predictable rule-set for human-animal interaction: who may keep, use, kill, or care for an animal, who is liable when an animal is harmed, and how food and research systems that depend on animals can operate without constant private conflict. It also channels real human needs for protein, labor, and companionship through institutions rather than ad hoc force.
% TRANSFER_FUNCTION: Moves animal bodies, labor, reproductive capacity, and suffered experience from animals to humans: meat, dairy, eggs, leather, wool, research data, labor, and companionship. Money moves from consumers and public funders to agribusiness and research institutions, and the animals receive nothing their keepers do not decide to give.
% ABSENT_VOICES: The animals themselves, who cannot speak in court, legislature, or market and have no standing to contest their use; abolitionist advocates, whose position is kept off the regulatory table by the welfare framing; and workers, whose injuries are rarely counted in the welfare calculus. Their objection would be to the whole arrangement, not to its conditions.
% DISAPPEARANCE_RATIONALE: Animal use is load-bearing across food, medicine, apparel, entertainment, and rural economies. If the status arrangement vanished overnight, livestock industries and research pipelines would stop, prices and diets would shift abruptly, millions of jobs would change, and the legal boundary of the moral community would move. What would not change is animals' capacity to suffer; what would rearrange is everything humans built on their use.
% FOUNDING_PROBLEM: How should humans treat beings that can suffer and have interests but cannot speak, consent, or participate in institutions? The arrangement was built to answer that question with a stable status rule rather than case-by-case sentiment.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting parties by animal-behavior and sentience researchers, by courts in a handful of jurisdictions that have recognized animals as subjects of rights or habeas applicants (Argentina, Colombia, India, and some US petitions), by independent moral philosophers across schools, and by veterinary and public-health bodies documenting both animal and worker harms. Industry and consumer attestations exist but come from the benefiting set.
narrative_ontology:disappearance_verdict(animal_status__abolitionist_reading, world_rearranges).
narrative_ontology:founding_problem_status(animal_status__abolitionist_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(animal_status__abolitionist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(animal_status__abolitionist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(animal_status__abolitionist_reading, 0.92, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(animal_status__abolitionist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(animal_status__abolitionist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(animal_status__abolitionist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored from the abolitionist reading's assessment of the standing arrangement, independently of the claimed type. Extractiveness is high (0.92) because the reading counts every instrumental use as a wrong to a rights-holder: no use category is exempt, and a killed animal forfeits all future experience. Suppression is high (0.85) because the arrangement does not rest on animals' consent or preference; it rests on confinement, lethal control, property law, and denial of standing to contest. Theater is moderate-high (0.55) because the welfare apparatus performs real care, yet its regulatory output is compatible with the use continuing, and the reading treats that output as legitimation. Accessibility collapse is 0.65: alternatives to animal use exist in principle (plant proteins, non-animal research models) but are marginalized by subsidy, infrastructure, and habit. Resistance is 0.5: abolitionist advocacy resists, and industry resists change. The claimed type is snare, the reading's core structural claim that the coordination story (food, medicine, welfare) is cover for a transfer that would not survive open exit and full standing. The engine may compute a different per-seat type because real human coordination exists in the arrangement; that divergence is the measurement, not an error. The interval (1990-2020) tracks industrial consolidation and the parallel growth of welfare regulation, and all three metrics share one six-point grid: extractiveness rises with volume and consolidation, theater rises with welfare machinery, and suppression_requirement rises with the legal apparatus protecting animal enterprises (animal-enterprise statutes, ag-gag laws, standing denials), which is why that series is authored at all. Values are the reading's assessments, not audited statistics.
 *
 * PERSPECTIVAL GAP:
 *   From the agribusiness and research seats the arrangement is a working supply chain with real outputs; from the consumers' seat it is cheap food; from the regulator's seat it is a managed welfare problem. From the animals' seat it is total: no exit, no standing, and no time horizon beyond the immediate. The engine computes these seats separately; the same facts read as coordination at one seat and as wrong at another.
 *
 * DIRECTIONALITY LOGIC:
 *   The animals are the structural targets: they bear the costs and have no exit (trapped), so their d sits near 1.0 and their effective extraction is amplified. Agribusiness, research institutions, and consumers are beneficiaries (d near 0): they receive the products and profits. Consumers are partial, bearing some cost through prices and constrained choice, so their d sits above pure beneficiary. Workers bear costs without being the reading's designated victim class, so their d is intermediate. Welfare regulators and welfare organizations are agenda setters whose authority is constituted by regulating the use, so their d is low but not zero. Abolitionist advocates are excluded rather than benefited: they bear the costs of a status order they reject, so their d is high even though they are not the transfer's primary target.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the welfare apparatus has outlived its function and become theater that sustains use. The reading claims yes; the empirical omega records that this is open. If welfare reform measurably reduces suffering, part of the arrangement is genuine coordination and the type moves toward tangled rope; if it only raises consumption and legitimacy, snare is confirmed. The framework records the reading's claim and the evidence that could overturn it rather than settling the question by declaration.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the animal_status kernel''s disagreement actually sit: at the moral-status boundary (who counts), at the permitted-use boundary (whether any instrumental use is allowed), or at the legal-standing boundary (who can hold rights)?',
    'Compare readings structurally: the property reading denies independent standing; the welfare reading grants standing that constrains but does not prohibit; this reading grants rights-holder status that precludes use. The disagreement is located at the permitted-use boundary, downstream of a shared sentience premise, with the legal-standing question following from it.',
    'If the disagreement is really about moral status, this reading''s case rests on sentience sufficiency; if it is about permitted use, it rests on whether rights are absolute. Sibling readings would reclassify if the boundary moved.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the kernel disagreement this reading instantiates.').

omega_variable(
    welfare_reform_causal_direction,
    'Do welfare reforms reduce animal suffering and build toward abolition, or do they legitimate continued use and entrench it?',
    'Longitudinal data on animal numbers and consumption across jurisdictions with differing welfare regimes, plus natural experiments where standards tightened; track whether reforms produce transition or steady-state legitimation.',
    'If welfare reform entrenches use, this reading''s rejection of reform is vindicated and the theater ratio is high. If it reduces suffering and moves toward abolition, the reading''s strategy is costly and the welfare reading gains.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(welfare_reform_causal_direction, empirical, 'Whether welfare reform mitigates or legitimates.').

omega_variable(
    coordination_vs_extraction_boundary,
    'Is the coordination that animal use provides (food, medicine, livelihoods) achievable at scale without animal use, or does some of it constitute irreducible coordination?',
    'Nutritional adequacy studies of plant-based and cultivated alternatives, progress on non-animal research models, and evaluation of transition costs for producers and workers.',
    'If human needs are satisfiable without animal use, the arrangement is pure extraction dressed as coordination; if some use is irreducibly coordinating, the type is tangled rope and part of the measured extraction is coordination cost.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_vs_extraction_boundary, empirical, 'Whether the coordination function is separable from animal use.').

omega_variable(
    moral_status_basis,
    'What grounds animal rights-holder status: sentience alone, inherent value independent of sentience, or relational/ecological standing? Which animals are included?',
    'Philosophical analysis combined with evidence on invertebrate and fish sentience; the boundary determines the victim set.',
    'A sentience-based boundary includes fishes and possibly invertebrates, expanding the victim set; an inherent-value basis may include all living beings; a narrower basis shrinks it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(moral_status_basis, conceptual, 'The basis and extension of the moral status boundary.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(animal_status__abolitionist_reading, 1990, 2020).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(anim_tr_t1990, animal_status__abolitionist_reading, theater_ratio, 1990, 0.28).
narrative_ontology:measurement(anim_tr_t1996, animal_status__abolitionist_reading, theater_ratio, 1996, 0.33).
narrative_ontology:measurement(anim_tr_t2002, animal_status__abolitionist_reading, theater_ratio, 2002, 0.39).
narrative_ontology:measurement(anim_tr_t2008, animal_status__abolitionist_reading, theater_ratio, 2008, 0.45).
narrative_ontology:measurement(anim_tr_t2014, animal_status__abolitionist_reading, theater_ratio, 2014, 0.51).
narrative_ontology:measurement(anim_tr_t2020, animal_status__abolitionist_reading, theater_ratio, 2020, 0.55).

% Extraction over time
narrative_ontology:measurement(anim_be_t1990, animal_status__abolitionist_reading, base_extractiveness, 1990, 0.78).
narrative_ontology:measurement(anim_be_t1996, animal_status__abolitionist_reading, base_extractiveness, 1996, 0.82).
narrative_ontology:measurement(anim_be_t2002, animal_status__abolitionist_reading, base_extractiveness, 2002, 0.85).
narrative_ontology:measurement(anim_be_t2008, animal_status__abolitionist_reading, base_extractiveness, 2008, 0.88).
narrative_ontology:measurement(anim_be_t2014, animal_status__abolitionist_reading, base_extractiveness, 2014, 0.9).
narrative_ontology:measurement(anim_be_t2020, animal_status__abolitionist_reading, base_extractiveness, 2020, 0.92).

% Suppression requirement over time
narrative_ontology:measurement(anim_su_t1990, animal_status__abolitionist_reading, suppression_requirement, 1990, 0.72).
narrative_ontology:measurement(anim_su_t1996, animal_status__abolitionist_reading, suppression_requirement, 1996, 0.75).
narrative_ontology:measurement(anim_su_t2002, animal_status__abolitionist_reading, suppression_requirement, 2002, 0.78).
narrative_ontology:measurement(anim_su_t2008, animal_status__abolitionist_reading, suppression_requirement, 2008, 0.81).
narrative_ontology:measurement(anim_su_t2014, animal_status__abolitionist_reading, suppression_requirement, 2014, 0.83).
narrative_ontology:measurement(anim_su_t2020, animal_status__abolitionist_reading, suppression_requirement, 2020, 0.85).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(animal_status__abolitionist_reading, identity_coordination).
narrative_ontology:affects_constraint(animal_status__abolitionist_reading, animal_status__welfare_reading).
narrative_ontology:affects_constraint(animal_status__abolitionist_reading, animal_status__property_reading).

% DUAL FORMULATION NOTE:
% The animal_status kernel decomposes into three readings of one status boundary: property (animals as legal objects), welfare (sentient beings whose interests constrain use), and abolition (rights-holders precluding use). Each reading has a different Îµ over the same referent (the standing arrangement) and a different victim set, so they are authored as separate constraints linked here rather than as one story with a parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: animal_status_kernel__abolitionist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_animal_status_kernel__abolitionist_reading, []).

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
 *   constraint_id: animal_status_kernel__abolitionist_reading
 *   human_readable: Animal Property Status Regime
 *   domain: moral_philosophy/animal_ethics/legal_theory
 *
 * SUMMARY:
 *   This story is one reading of the animal status kernel, which decomposes
 *   into three linked constraints: the property reading (animals are property
 *   and moral considerability derives from ownership), the welfare reading
 *   (animals are sentient property whose use is acceptable if suffering is
 *   regulated), and this abolitionist reading (animals are moral persons with
 *   a basic right not to be property; property status is itself the
 *   injustice; all use is categorically impermissible regardless of welfare
 *   conditions). The kernel is a contested commitment about the moral and
 *   legal status of animals, and each reading instantiates a different
 *   constraint with its own epsilon. Per the epsilon-invariance principle
 *   this file generates only the abolitionist reading: it does not average
 *   over the siblings or describe the contest inside its metrics. The epsilon
 *   referent is the standing arrangement under contest, the property regime
 *   over animals, assessed by the abolitionist reading's own lights; that is
 *   why extractiveness is high, since the reading holds that any use violates
 *   rights and welfare conditions cannot cure it. It is not assessed against
 *   the rights-respecting arrangement the reading would put in place, which
 *   would make epsilon trivially near zero for every advocacy reading. The
 *   readings differ substantially in epsilon: the property reading treats the
 *   arrangement as beneficial order with negligible cost to owners, the
 *   welfare reading as moderate and remediable by regulation, the
 *   abolitionist reading as near-total extraction from animals.
 *
 * KEY AGENTS:
 *   - farmed_animals: bears the arrangement (powerless/trapped)
 *   - laboratory_animals: bears the arrangement (powerless/trapped)
 *   - companion_animals: bears the arrangement inside a household (powerless/identity_locked)
 *   - captive_wildlife_and_entertainment_animals: bears the arrangement (powerless/trapped)
 *   - animal_agriculture_industry: collects bodies and products (institutional/constrained)
 *   - biomedical_research_institutions: collects research animals (institutional/constrained)
 *   - food_consumers: collects cheap products, dispersed (moderate/mobile)
 *   - pet_breeding_and_sales_industry: collects the companion-animal market (organized/mobile)
 *   - state_legal_order: administers title and statute (institutional/arbitrage)
 *   - welfare_regulatory_apparatus: administers conditions of use (institutional/constrained)
 *   - abolitionist_advocates: excluded from the regulatory frame (organized/constrained)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(animal_status_kernel__abolitionist_reading, 0.92).
domain_priors:suppression_score(animal_status_kernel__abolitionist_reading, 0.88).
domain_priors:theater_ratio(animal_status_kernel__abolitionist_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(animal_status_kernel__abolitionist_reading, extractiveness, 0.92).
narrative_ontology:constraint_metric(animal_status_kernel__abolitionist_reading, suppression_requirement, 0.88).
narrative_ontology:constraint_metric(animal_status_kernel__abolitionist_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(animal_status_kernel__abolitionist_reading, accessibility_collapse, 0.72).
narrative_ontology:constraint_metric(animal_status_kernel__abolitionist_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(animal_status_kernel__abolitionist_reading, snare).
narrative_ontology:human_readable(animal_status_kernel__abolitionist_reading, "Animal Property Status Regime").
narrative_ontology:topic_domain(animal_status_kernel__abolitionist_reading, "moral_philosophy/animal_ethics/legal_theory").

domain_priors:requires_active_enforcement(animal_status_kernel__abolitionist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(animal_status_kernel__abolitionist_reading, 'a60ee3ef-5acb-471f-8ae2-51cd12be58bd').
narrative_ontology:cs_kernel_codification('a60ee3ef-5acb-471f-8ae2-51cd12be58bd', formalized).
narrative_ontology:cs_authority_grounding('a60ee3ef-5acb-471f-8ae2-51cd12be58bd', extraction).
narrative_ontology:cs_interpretation_layer_present('a60ee3ef-5acb-471f-8ae2-51cd12be58bd').
narrative_ontology:cs_reading_relation('a60ee3ef-5acb-471f-8ae2-51cd12be58bd', animal_status_kernel__property_reading, forecloses).
narrative_ontology:cs_reading_relation('a60ee3ef-5acb-471f-8ae2-51cd12be58bd', animal_status_kernel__welfare_reading, coexists_with).
narrative_ontology:cs_axiom('a60ee3ef-5acb-471f-8ae2-51cd12be58bd', foundational, animal_property_status_is_intrinsically_wrong).
narrative_ontology:cs_axiom_status(animal_property_status_is_intrinsically_wrong, holdable).
narrative_ontology:cs_axiom_grounding('a60ee3ef-5acb-471f-8ae2-51cd12be58bd', animal_property_status_is_intrinsically_wrong, deontological).
narrative_ontology:cs_axiom('a60ee3ef-5acb-471f-8ae2-51cd12be58bd', foundational, all_instrumental_use_is_categorically_impermissible).
narrative_ontology:cs_axiom_status(all_instrumental_use_is_categorically_impermissible, holdable).
narrative_ontology:cs_axiom_grounding('a60ee3ef-5acb-471f-8ae2-51cd12be58bd', all_instrumental_use_is_categorically_impermissible, deontological).
narrative_ontology:cs_reference_frame('a60ee3ef-5acb-471f-8ae2-51cd12be58bd', animal_personhood_not_property).
narrative_ontology:cs_drift_state('a60ee3ef-5acb-471f-8ae2-51cd12be58bd', contemporary_legal_order, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('a60ee3ef-5acb-471f-8ae2-51cd12be58bd', '').
narrative_ontology:cs_kernel_id(animal_status_kernel__abolitionist_reading, animal_status_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(animal_status_kernel__abolitionist_reading, animal_agriculture_industry).
narrative_ontology:constraint_beneficiary(animal_status_kernel__abolitionist_reading, biomedical_research_institutions).
narrative_ontology:constraint_beneficiary(animal_status_kernel__abolitionist_reading, food_consumers).
narrative_ontology:constraint_beneficiary(animal_status_kernel__abolitionist_reading, pet_breeding_and_sales_industry).
narrative_ontology:constraint_victim(animal_status_kernel__abolitionist_reading, farmed_animals).
narrative_ontology:constraint_victim(animal_status_kernel__abolitionist_reading, laboratory_animals).
narrative_ontology:constraint_victim(animal_status_kernel__abolitionist_reading, companion_animals).
narrative_ontology:constraint_victim(animal_status_kernel__abolitionist_reading, captive_wildlife_and_entertainment_animals).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Legislatures, courts, and agencies define animals as property: they assign ownership, enforce title against third parties, decide which uses are lawful, and write the welfare statutes that set conditions on that ownership. From where they stand the property classification is a settled legal category that statute or constitutional decision could alter, and they face organized pressure both from the industries that use animals and from advocates seeking to change their status.
narrative_ontology:constraint_stakeholder(animal_status_kernel__abolitionist_reading, state_legal_order, agenda_setter,
    institutional, generational, arbitrage, national).

% Inspects farms, slaughterhouses, laboratories, and pet facilities against welfare standards, licenses operators, and certifies humane labels. Its authority and budget derive from the same statutes that make animals property, and its standards are written as conditions on permitted use rather than challenges to ownership. Its interpretive work absorbs demands for change into revised husbandry requirements.
narrative_ontology:constraint_stakeholder(animal_status_kernel__abolitionist_reading, welfare_regulatory_apparatus, agenda_setter,
    institutional, generational, constrained, national).

% Breeds, confines, feeds, transports, and slaughters animals at industrial scale while holding title to them throughout. Ownership gives it control over the animals' lives and secures its capital against third-party claims, and it receives the bodies and products. It lobbies against changes to property status and funds animal-science research that shapes welfare standards. Its assets and supply chains are bound to continuation of the regime, so exit would mean losing its business model.
narrative_ontology:constraint_stakeholder(animal_status_kernel__abolitionist_reading, animal_agriculture_industry, beneficiary,
    institutional, generational, constrained, global).

% Hold laboratory animals as property for research, teaching, and drug development. Ownership authorizes them to breed, confine, and kill animals under approved protocols, and their findings support claims about human health. Replacement technologies exist but are unevenly available, so their position depends partly on continued access to animals as owned instruments.
narrative_ontology:constraint_stakeholder(animal_status_kernel__abolitionist_reading, biomedical_research_institutions, beneficiary,
    institutional, generational, constrained, global).

% Eat animal products whose availability and low price depend on the property regime and the industry built on it. Individually they have little say over how animals are treated; collectively their demand shapes markets. They can leave the arrangement by changing what they buy, though the surrounding food environment makes that easier or harder depending on where they live.
narrative_ontology:constraint_stakeholder(animal_status_kernel__abolitionist_reading, food_consumers, beneficiary,
    moderate, biographical, mobile, global).

% Breeds and sells companion animals whose status as property lets them be transferred, priced, and registered. The ownership framing supports the market in live animals as goods, and the industry can shift toward services or adoption models where regulation or demand changes.
narrative_ontology:constraint_stakeholder(animal_status_kernel__abolitionist_reading, pet_breeding_and_sales_industry, beneficiary,
    organized, biographical, mobile, national).

% Are bred into confinement, fed, transported, and killed while legally owned throughout their lives. They can resist individually but cannot leave, and their bodies and offspring pass as property from one holder to another. Their situation is the same whether the holder's practice is certified as humane or not, since certification changes conditions of use rather than ownership.
narrative_ontology:constraint_stakeholder(animal_status_kernel__abolitionist_reading, farmed_animals, payer,
    powerless, immediate, trapped, global).

% Are confined and manipulated in laboratories under protocols approved by institutional committees. Ownership authorizes the procedures and the killing that ends them; the animals have no standing to contest a protocol, and the approval process weighs human benefit against animal suffering rather than against the animals' interest in their own lives.
narrative_ontology:constraint_stakeholder(animal_status_kernel__abolitionist_reading, laboratory_animals, payer,
    powerless, biographical, trapped, global).

% Live in households that own them, often with affection and care, and are bred, purchased, transferred, or abandoned according to owners' choices. Their social world is the household holding title, and their identity is formed inside that relationship. Exit would mean abandonment, which the same ownership system permits, so the relationship is at once the source of their care and the structure of their dependence.
narrative_ontology:constraint_stakeholder(animal_status_kernel__abolitionist_reading, companion_animals, payer,
    powerless, biographical, identity_locked, local).

% Are held as property in zoos, aquaria, circuses, racing, and wildlife display, where ownership determines where they live, whether they are moved, and when they are killed. Custody often rests with states or private institutions, and the animals' needs are weighed as management considerations rather than as claims they hold.
narrative_ontology:constraint_stakeholder(animal_status_kernel__abolitionist_reading, captive_wildlife_and_entertainment_animals, payer,
    powerless, biographical, trapped, national).

% Argue that animals are moral persons with a right not to be property and that use is impermissible regardless of welfare. They hold organizations, journals, and legal strategies, including personhood litigation and habeas petitions. Their central claim is that the regulatory conversation is framed around conditions of use; they are heard but rarely seated where welfare standards and agricultural policy are drafted.
narrative_ontology:constraint_stakeholder(animal_status_kernel__abolitionist_reading, abolitionist_advocates, excluded,
    organized, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(animal_status_kernel__abolitionist_reading, animal_agriculture_industry).
narrative_ontology:fixing_cost_class(animal_status_kernel__abolitionist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: The property regime supplies a legal grammar for human dealings with animals: it allocates ownership and custody, assigns liability when animals cause harm, governs transfer and inheritance, and coordinates the food, fiber, labor, and research systems that depend on animal bodies. It also coordinates what counts as responsible care, from farm husbandry standards to veterinary practice.
% TRANSFER_FUNCTION: Moves animals' bodies, milk, eggs, offspring, labor, and lives from the animals to human holders, and moves the value realized from those bodies from producers to processors, retailers, and consumers. In the other direction it moves the costs of confinement, injury, and killing onto the animals themselves, while moving care and protection to the animals humans keep as companions.
% ABSENT_VOICES: The animals, who bear the arrangement and cannot speak, vote, hold standing, or consent; their interests are represented only through human proxies. Abolitionist advocates, who reject the legitimacy of the property relation itself, are heard but not seated where welfare standards and agricultural policy are formulated. Also absent from that conversation are smallholder farmers and communities whose livelihoods depend on livestock and who would be parties to any transition plan.
% DISAPPEARANCE_RATIONALE: Ownership of animals underwrites the food, research, breeding, and entertainment systems named here: title, liability, transfer, and slaughter authority would all lose their legal basis. Farms, laboratories, breeders, and slaughterhouses would have to be redesigned or closed; humans would need new rules for custody, liability, and caregiving; and animals would hold standing in their own right. The property institution is not a natural fact, and the arrangements built on it would visibly reorganize.
% FOUNDING_PROBLEM: For most of human history, communities needed settled rules for who controlled animals, who answered for harms they caused, and how their products were shared, in conditions where animal labor and animal food were entangled with human survival.
% FOUNDING_PROBLEM_CORROBORATION: Animal-use industries and their scientific bodies attest that the problem is still live, citing protein supply, research models, and rural livelihoods. Outside those benefiting parties, agricultural economists, nutrition researchers (major dietetic bodies have documented adequate plant-based diets across life stages), legal historians who trace the property form to customary livestock disputes rather than contemporary necessity, and abolitionist theorists attest that the survival problem is now separable from the property relation, so the arrangement persists for institutional and economic reasons rather than because the founding problem requires it.
narrative_ontology:disappearance_verdict(animal_status_kernel__abolitionist_reading, world_rearranges).
narrative_ontology:founding_problem_status(animal_status_kernel__abolitionist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(animal_status_kernel__abolitionist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(animal_status_kernel__abolitionist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(animal_status_kernel__abolitionist_reading, 0.92, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(animal_status_kernel__abolitionist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(animal_status_kernel__abolitionist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(animal_status_kernel__abolitionist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.92 because the arrangement governs animals' whole lives: they are bred, confined, used, and killed under title. Suppression is 0.88 because persistence rests on physical and legal force over animals (fences, cages, slaughter authority, standing rules) and on channeling human alternatives into welfare reform rather than status change. Theater is 0.55: the welfare-compliance apparatus produces real changes in conditions while its certification activity increasingly substitutes for the protective purpose it announces. Accessibility collapse is 0.72: once the property relation is understood, the animals have no exit inside it, though human alternatives (plant-based food systems, non-animal research methods, guardianship models) are not fully collapsed. Resistance is 0.58: animals resist individually, advocates resist collectively, and industries resist change, while the regulatory apparatus absorbs the resistance it can. The measurement series share one grid (0, 10, 20, 30, 40, 50) so every metric is authored at every point: extractiveness rose with industrial confinement and has fallen only slightly as welfare standards shaved conditions without touching property; theater rises monotonically with the growth of the certification apparatus; suppression requirement rises with the enforcement and inspection capacity built to administer the regime. The claim (snare) and the metrics are authored independently: the claim is my structural judgment that the property form is not required by the human coordination problems it claims to solve, while the metrics describe the arrangement's operation.
 *
 * PERSPECTIVAL GAP:
 *   The agenda-setter seats see a settled legal category that is administered, inspected, and improved: from the state and the welfare apparatus the arrangement is a functioning system of custody, liability, and care. The beneficiary seats see food, research models, and companions at low cost. The payer seats experience the same structure as complete control over their lives, with no standing and no voice. The engine computes per-seat types from the structural data, and the divergence is expected: one arrangement is custody from one seat and captivity from another. Abolitionist advocates sit outside the regulatory frame with the claim that the whole frame is illegitimate.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: animal agriculture, biomedical institutions, consumers, and the pet trade collect animals' bodies, products, and companions, so the derivation places them near the beneficiary end. Victims: farmed, laboratory, companion, and captive wildlife animals are declared in the victim set, and with trapped or identity-locked exits they sit near the full-target end. Companion animals are identity_locked because dependence is constituted inside the household relation, so exit is not a live option, and the same ownership system that cares for them permits abandonment. Consumers have mobile exit, which places them nearer the beneficiary end than industries whose assets are bound to the regime. The state and the welfare apparatus are agenda setters, not beneficiaries: they administer but do not collect animal bodies. No directionality override is declared, because the beneficiary/victim declarations plus exit options already carry the asymmetry.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (settled human rules for animals under conditions of survival dependence) has outlived its necessity in the abolitionist reading's assessment, yet the arrangement persists. The six-questions mismatch check reads founding_problem_status contested against disappearance_verdict world_rearranges, which is not the dead-plus-rearranges capture signature. The classification question is whether the property regime is a genuine coordination structure that also extracts (tangled rope) or a cover story over extraction (snare). This file claims snare because the specific function of the property relation (title, transfer, kill authority) is not required by the human coordination problems it claims to solve (liability, food safety, custody), which guardianship and personhood-plus-trustee models can address; the coordination_or_cover omega holds this open. Calling it rope would mislabel coercion as mutual benefit; calling it piton would miss that concentrated industries do profit and actively defend it. The welfare apparatus is the mechanism that prevents the mandate from being declared dead: it converts status challenges into husbandry revisions. Coalition power among the victims is weak in the ordinary sense, since animals cannot organize or speak; the only coalition channels are human advocacy, consumer exit, and litigation.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_locus_disagreement,
    'Where is the disagreement among the readings of the animal status kernel located: in moral status (who counts), in the permissibility of the property relation, or in strategy?',
    'Compare the three declared readings structurally: the property reading grounds considerability in ownership, the welfare reading grounds it in sentience while retaining property, and the abolitionist reading grounds it in personhood and treats property as intrinsically wrong. Locate the disagreement at the status boundary or at the instrument of regulation.',
    'If the disagreement is at the status boundary, the property and abolitionist readings foreclose one another and the welfare reading is a middle position; if it is about instruments, all three coexist and can be sequenced. This determines whether welfare reform is read as transition or as absorption.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(reading_locus_disagreement, conceptual, 'Structural location of the disagreement among the kernel''s three readings.').

omega_variable(
    coordination_or_cover,
    'Is the animal property regime a genuine coordination structure that also extracts, or is the coordination story cover for extraction?',
    'Counterfactual institutional analysis: identify which human coordination problems (liability, food safety, custody, disease control) actually require property in sentient beings and which can be solved by guardianship or personhood-plus-trustee models; compare jurisdictions that have extended personhood or limited property status.',
    'If coordination persists without property, the regime is a snare; if property is load-bearing for coordination, it is a tangled rope and part of the measured extractiveness is coordination cost.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_or_cover, conceptual, 'Whether animal property is coordination-plus-extraction or a cover story.').

omega_variable(
    welfare_reform_delay_or_advance,
    'Do welfare reforms within the property regime delay abolition by legitimating continued use, or advance it by raising the moral status of animals and building institutional capacity?',
    'Longitudinal comparison of jurisdictions with strong welfare regulation against those with weak regulation, measuring per-capita use, public attitudes toward property status, and personhood litigation; natural experiments from bans on specific practices such as gestation crates and fur farming.',
    'If welfare reforms delay abolition, the welfare reading functions as an interpretive layer absorbing drift and the property regime''s measured theater ratio is higher; if they advance it, the welfare reading influences abolition positively and the interpretation layer is a genuine transition path.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(welfare_reform_delay_or_advance, empirical, 'Whether incremental welfare reform delays or advances property abolition.').

omega_variable(
    personhood_gradability,
    'Is moral personhood binary, a threshold that once crossed forbids property status, or gradable, with duties scaling to cognitive capacity?',
    'Philosophical analysis of borderline cases (fish, cephalopods, insects) plus legal precedent from human personhood boundaries; test whether a graded framework can avoid re-admitting property-like instruments under another name.',
    'A binary reading supports categorical abolition; a graded reading could reconcile with welfare protections and admit limited use, which would lower the abolitionist reading''s extractiveness estimate.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(personhood_gradability, preference, 'Whether personhood is a threshold or a gradient.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(animal_status_kernel__abolitionist_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(animal_status_abolition_tr_t0, animal_status_kernel__abolitionist_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(animal_status_abolition_tr_t10, animal_status_kernel__abolitionist_reading, theater_ratio, 10, 0.22).
narrative_ontology:measurement(animal_status_abolition_tr_t20, animal_status_kernel__abolitionist_reading, theater_ratio, 20, 0.34).
narrative_ontology:measurement(animal_status_abolition_tr_t30, animal_status_kernel__abolitionist_reading, theater_ratio, 30, 0.44).
narrative_ontology:measurement(animal_status_abolition_tr_t40, animal_status_kernel__abolitionist_reading, theater_ratio, 40, 0.51).
narrative_ontology:measurement(animal_status_abolition_tr_t50, animal_status_kernel__abolitionist_reading, theater_ratio, 50, 0.55).

% Extraction over time
narrative_ontology:measurement(animal_status_abolition_be_t0, animal_status_kernel__abolitionist_reading, base_extractiveness, 0, 0.86).
narrative_ontology:measurement(animal_status_abolition_be_t10, animal_status_kernel__abolitionist_reading, base_extractiveness, 10, 0.89).
narrative_ontology:measurement(animal_status_abolition_be_t20, animal_status_kernel__abolitionist_reading, base_extractiveness, 20, 0.93).
narrative_ontology:measurement(animal_status_abolition_be_t30, animal_status_kernel__abolitionist_reading, base_extractiveness, 30, 0.95).
narrative_ontology:measurement(animal_status_abolition_be_t40, animal_status_kernel__abolitionist_reading, base_extractiveness, 40, 0.93).
narrative_ontology:measurement(animal_status_abolition_be_t50, animal_status_kernel__abolitionist_reading, base_extractiveness, 50, 0.92).

% Suppression requirement over time
narrative_ontology:measurement(animal_status_abolition_su_t0, animal_status_kernel__abolitionist_reading, suppression_requirement, 0, 0.7).
narrative_ontology:measurement(animal_status_abolition_su_t10, animal_status_kernel__abolitionist_reading, suppression_requirement, 10, 0.76).
narrative_ontology:measurement(animal_status_abolition_su_t20, animal_status_kernel__abolitionist_reading, suppression_requirement, 20, 0.82).
narrative_ontology:measurement(animal_status_abolition_su_t30, animal_status_kernel__abolitionist_reading, suppression_requirement, 30, 0.86).
narrative_ontology:measurement(animal_status_abolition_su_t40, animal_status_kernel__abolitionist_reading, suppression_requirement, 40, 0.87).
narrative_ontology:measurement(animal_status_abolition_su_t50, animal_status_kernel__abolitionist_reading, suppression_requirement, 50, 0.88).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(animal_status_kernel__abolitionist_reading, resource_allocation).
narrative_ontology:affects_constraint(animal_status_kernel__abolitionist_reading, animal_status_kernel__property_reading).
narrative_ontology:affects_constraint(animal_status_kernel__abolitionist_reading, animal_status_kernel__welfare_reading).

% DUAL FORMULATION NOTE:
% Animal status decomposes into three readings of one kernel: property (considerability from ownership), welfare (sentient property regulated for suffering), abolition (personhood; property itself is the wrong). Each story authors its own epsilon over the same standing arrangement; this file is the abolitionist reading and links to its siblings so family and contamination analysis can propagate. The readings are not measurement variants of one constraint: their epsilon values, victim sets, and claimed types differ.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

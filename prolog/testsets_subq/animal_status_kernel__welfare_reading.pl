% ============================================================================
% CONSTRAINT STORY: animal_status_kernel__welfare_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_animal_status_kernel__welfare_reading, []).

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
 *   constraint_id: animal_status_kernel__welfare_reading
 *   human_readable: Animal Welfare Regulation Within Retained Property Status
 *   domain: moral philosophy/animal ethics/legal theory
 *
 * SUMMARY:
 *   This file is the welfare reading of the animal status kernel: animals are
 *   sentient beings whose suffering is morally relevant, use is acceptable if
 *   regulated to minimize pain, and property status is retained but
 *   constrained by welfare obligations. The standing arrangement under
 *   contest is the property-plus-welfare regime: anti-cruelty statutes,
 *   species-specific codes, ethics review for research, and continued legal
 *   use of animals in food, research, and entertainment. Extractiveness is
 *   assessed for that standing arrangement by this reading's own lights, not
 *   for the abolitionist alternative this reading rejects. Read from inside
 *   the reading, the arrangement is simultaneously a genuine coordination
 *   achievement and a continuing transfer: it establishes an enforceable
 *   floor of treatment while preserving the terms of confinement and killing
 *   the floor does not touch. Sibling readings of the same kernel are the
 *   property_reading (ownership is the source of moral considerability;
 *   economic value is the only relevant value) and the abolitionist_reading
 *   (property status is itself the injustice and all use is categorically
 *   impermissible). The three are linked as a kernel family; this file
 *   instantiates only the welfare reading.
 *
 * KEY AGENTS:
 *   - farmed_animals: primary target (powerless/trapped) - bears confinement, handling, and killing; partial inclusion in the moral community via capacity to suffer
 *   - research_animals: secondary target (powerless/trapped) - bears procedures under ethics review
 *   - animal_product_industry: primary beneficiary (organized/mobile) - holds the legal license to use and sell animals
 *   - animal_product_consumers: beneficiary (moderate/mobile) - receives cheap products and moral reassurance
 *   - welfare_regulatory_agencies: agenda setter (institutional/constrained) - writes and enforces the codes
 *   - animal_welfare_scientists: agenda setter (moderate/mobile) - supplies the evidentiary standard
 *   - small_scale_producers: partial target (moderate/constrained) - bears compliance cost without setting terms
 *   - abolitionist_advocates: excluded voice (moderate/mobile) - contests the framework itself
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(animal_status_kernel__welfare_reading, 0.55).
domain_priors:suppression_score(animal_status_kernel__welfare_reading, 0.6).
domain_priors:theater_ratio(animal_status_kernel__welfare_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(animal_status_kernel__welfare_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(animal_status_kernel__welfare_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(animal_status_kernel__welfare_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(animal_status_kernel__welfare_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(animal_status_kernel__welfare_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(animal_status_kernel__welfare_reading, tangled_rope).
narrative_ontology:human_readable(animal_status_kernel__welfare_reading, "Animal Welfare Regulation Within Retained Property Status").
narrative_ontology:topic_domain(animal_status_kernel__welfare_reading, "moral philosophy/animal ethics/legal theory").

domain_priors:requires_active_enforcement(animal_status_kernel__welfare_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(animal_status_kernel__welfare_reading, '45be2679-9835-46df-b286-99c1cc9d3f73').
narrative_ontology:cs_kernel_codification('45be2679-9835-46df-b286-99c1cc9d3f73', formalized).
narrative_ontology:cs_authority_grounding('45be2679-9835-46df-b286-99c1cc9d3f73', expertise).
narrative_ontology:cs_interpretation_layer_present('45be2679-9835-46df-b286-99c1cc9d3f73').
narrative_ontology:cs_reading_relation('45be2679-9835-46df-b286-99c1cc9d3f73', animal_status_kernel__property_reading, coexists_with).
narrative_ontology:cs_reading_relation('45be2679-9835-46df-b286-99c1cc9d3f73', animal_status_kernel__abolitionist_reading, influences).
narrative_ontology:cs_axiom('45be2679-9835-46df-b286-99c1cc9d3f73', foundational, sentience_grounds_moral_considerability).
narrative_ontology:cs_axiom_status(sentience_grounds_moral_considerability, holdable).
narrative_ontology:cs_axiom_grounding('45be2679-9835-46df-b286-99c1cc9d3f73', sentience_grounds_moral_considerability, empirically_contingent).
narrative_ontology:cs_axiom('45be2679-9835-46df-b286-99c1cc9d3f73', foundational, regulated_use_discharges_moral_obligation).
narrative_ontology:cs_axiom_status(regulated_use_discharges_moral_obligation, holdable).
narrative_ontology:cs_axiom_grounding('45be2679-9835-46df-b286-99c1cc9d3f73', regulated_use_discharges_moral_obligation, instrumental).
narrative_ontology:cs_reference_frame('45be2679-9835-46df-b286-99c1cc9d3f73', sentience_based_welfare_standard).
narrative_ontology:cs_drift_state('45be2679-9835-46df-b286-99c1cc9d3f73', contemporary_industrial_agriculture, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('45be2679-9835-46df-b286-99c1cc9d3f73', '').
narrative_ontology:cs_kernel_id(animal_status_kernel__welfare_reading, animal_status_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(animal_status_kernel__welfare_reading, animal_product_industry).
narrative_ontology:constraint_beneficiary(animal_status_kernel__welfare_reading, animal_product_consumers).
narrative_ontology:constraint_victim(animal_status_kernel__welfare_reading, farmed_animals).
narrative_ontology:constraint_victim(animal_status_kernel__welfare_reading, research_animals).
narrative_ontology:constraint_victim(animal_status_kernel__welfare_reading, small_scale_producers).
narrative_ontology:constraint_vindicates(animal_status_kernel__welfare_reading, animal_sentience_moral_relevance).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Are bred, confined, transported, and killed for food. Welfare codes may reduce some pain during their lives but leave the terms of their confinement and the fact of their killing in place. They cannot leave, consent, bargain, or appear in the proceedings that set the standards governing them.
narrative_ontology:constraint_stakeholder(animal_status_kernel__welfare_reading, farmed_animals, payer,
    powerless, immediate, trapped, global).

% Are used in laboratories under ethics review, housing standards, and pain-category limits. The review process regulates procedures and numbers but treats the research purpose itself as a justification. They bear the procedures and cannot contest the purpose for which they are used.
narrative_ontology:constraint_stakeholder(animal_status_kernel__welfare_reading, research_animals, payer,
    powerless, immediate, trapped, national).

% Raises, confines, transports, and slaughters animals at industrial scale. It holds the legal license to use animals as property, absorbs the compliance cost of welfare codes, and shapes those codes through lobbying and standard-setting participation. It can relocate facilities and shift product lines across jurisdictions more easily than animals or small producers can move.
narrative_ontology:constraint_stakeholder(animal_status_kernel__welfare_reading, animal_product_industry, beneficiary,
    organized, generational, mobile, global).

% Buy and eat animal products at low prices and receive the moral reassurance of welfare labels. They bear a small share of the cost through prices and taxes, and they can change purchases or diets without legal penalty, though the available food infrastructure shapes how easy that is.
narrative_ontology:constraint_stakeholder(animal_status_kernel__welfare_reading, animal_product_consumers, beneficiary,
    moderate, biographical, mobile, national).

% Write and enforce species-specific welfare codes, license premises, and inspect a fraction of facilities. They depend on industry cooperation for access and on legislative funding for capacity, so their standards must remain workable for the regulated sectors. They cannot readily abandon the role: the statutory duty is theirs.
narrative_ontology:constraint_stakeholder(animal_status_kernel__welfare_reading, welfare_regulatory_agencies, agenda_setter,
    institutional, generational, constrained, national).

% Translate findings on nociception, stress physiology, and behavior into measurable welfare indicators that regulators and industry adopt. Their authority rests on evidentiary credibility, and their recommendations are only as strong as the enforcement machinery willing to adopt them. They can publish outside the process but cannot set standards without it.
narrative_ontology:constraint_stakeholder(animal_status_kernel__welfare_reading, animal_welfare_scientists, agenda_setter,
    moderate, biographical, mobile, continental).

% Must meet the same welfare codes as larger firms without the capital to redesign housing at scale. Compliance costs fall proportionally harder on them, and the resulting consolidation pushes the sector toward fewer, larger operations. They can comply, sell, or exit, but they cannot set the terms.
narrative_ontology:constraint_stakeholder(animal_status_kernel__welfare_reading, small_scale_producers, payer,
    moderate, biographical, constrained, national).

% Argue that regulated use is a legitimizing device rather than a remedy, and that animals should not be property at all. They publish and protest but are not seated in the standard-setting process, which consults industry and welfare science. They can speak freely but cannot bring their central demand into the regulatory conversation.
narrative_ontology:constraint_stakeholder(animal_status_kernel__welfare_reading, abolitionist_advocates, excluded,
    moderate, generational, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(animal_status_kernel__welfare_reading, animal_product_industry).
narrative_ontology:fixing_cost_class(animal_status_kernel__welfare_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Sets a shared, inspectable floor on how sentient animals may be treated during human use, converting a diffuse moral disagreement into measurable standards (space, handling, stunning, pain categories) that producers, researchers, and regulators can coordinate around while markets continue to function.
% TRANSFER_FUNCTION: Moves the cost of moral adjustment onto animals (who bear the remaining suffering and the loss of life), compliance cost onto producers (concentrated in smaller operations), and moral reassurance plus cheap protein onto consumers, while preserving the industry's license to use animals as property.
% ABSENT_VOICES: Animals cannot speak in their own proceedings. Abolitionist advocates are outside the standard-setting table. Fish, invertebrates, and animals in unregulated sectors fall outside the welfare codes' scope, and the people who would bear the transition costs of ending use (workers, consumers, small producers) are represented only indirectly. What would be said if they were present: that the terms of confinement and the fact of killing are not being negotiated at all.
% DISAPPEARANCE_RATIONALE: If the welfare obligations vanished overnight while property status remained, confinement practices, housing standards, transport and slaughter requirements would revert to whatever the market allowed; welfare labels would lose their meaning; regulators, producers, and consumers would all have to reorganize their arrangements. The animals' situation would change immediately.
% FOUNDING_PROBLEM: Animal use caused suffering that moral opinion could not address because animals were pure property with no legal standing; there was no shared standard for what counted as necessary or humane treatment.
% FOUNDING_PROBLEM_CORROBORATION: Welfare scientists and veterinary bodies attest that the problem is still live, citing continuing routine suffering under standard practices. Abolitionist scholars attest that the arrangement has shifted function: welfare reform now legitimizes continued use ('new welfarism'). Industry attests the welfare regime now fully addresses the problem. No party outside the beneficiaries resolves the dispute; the status is contested because the evidence is.
narrative_ontology:disappearance_verdict(animal_status_kernel__welfare_reading, world_rearranges).
narrative_ontology:founding_problem_status(animal_status_kernel__welfare_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(animal_status_kernel__welfare_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(animal_status_kernel__welfare_reading, 'none', 1).
narrative_ontology:epsilon_provenance(animal_status_kernel__welfare_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(animal_status_kernel__welfare_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(animal_status_kernel__welfare_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(animal_status_kernel__welfare_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.55): welfare codes impose real costs and reduce some suffering, but the use continues and the animal bears the remainder. Suppression is 0.60 because property status plus confinement leaves the governed with no exit at all, and standards are backed by inspection and licensing rather than consent. Theater is 0.45: standard-practice exemptions, low inspection coverage, and the gap between code and practice mean a large share of welfare activity maintains the legitimacy of use rather than reducing suffering. Resistance is 0.55 because industry resists further constraint and abolitionists resist the framework as such. Accessibility collapse is 0.50: alternatives (plant-based, cultivated, abolition) exist and are known but are constrained by price, infrastructure, and law. The measurement series shares one time grid so each metric is authored at every examined point; suppression_requirement rises because the enforcement apparatus was built up over the interval, not because the underlying coercion was new.
 *
 * PERSPECTIVAL GAP:
 *   From the industry and consumer seats the arrangement looks like coordination: a shared standard that lets a moral problem be managed while business continues. From the farmed-animal seat the same structure is the total governance of a life with no exit and no voice. From the regulator's seat it is a constrained mandate: standards must remain workable for the regulated. The engine computes per-seat types from power, exit, and role; the divergence is structural, not an artifact of framing.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the industry (legal license to use and sell) and consumers (cheap products and moral reassurance), so both sit near the beneficiary end (low d). Farmed and research animals are the structural targets: they bear the costs, are trapped, and cannot exit, which puts them near the full-target end (d near 1). Small producers are partial targets: they bear compliance costs without controlling the standard, but they sell into the same market. Welfare scientists and regulators sit near symmetric: they are inside the arrangement, credentialed by it, and constrained by it. Abolitionist advocates bear little direct cost and receive little benefit; their position is outside the conversation rather than inside the transfer. gain_flow names the industry rather than consumers because the extraction is the continued legal license to use and sell animals, which accrues to the operating sector; consumers receive products and reassurance as beneficiaries without capturing the license.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether welfare regulation still serves its founding function (reducing suffering) or has outlived it and become a legitimizing device. The classification does not decide that: it records that the arrangement has a real coordination function (standards do reduce some suffering) and a real asymmetric transfer (use continues, animals bear it). If the coordination function atrophied while the code machinery kept expanding, the theater and extraction series would show it and the constraint would drift toward an inertial arrangement. If the welfare standard genuinely constrains, the extraction stays bounded. The 'new welfarism' critique is exactly the claim that the mandate is dead while the world depends on the arrangement, which is why founding_problem_status is contested. Fixing cost is authored prohibitive: tightening enforcement is comparatively cheap, but replacing the welfare framework with a rights framework would require reorganizing a sector that supplies most protein demand and employs many people; the cost to whoever could fix it exceeds what they would capture.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_contest_location,
    'Where is the disagreement between this reading and its siblings located, and what would a sibling reading change structurally?',
    'Compare this file with animal_status_kernel__property_reading and animal_status_kernel__abolitionist_reading once all three readings are generated: the divergence shows up in the victim set (none / partial via suffering / full personhood), in extractiveness, and in whether property status is treated as a constraint or as the wrong itself.',
    'If the abolitionist reading is correct that property status is the operative injury, this reading''s moderate extractiveness understates the transfer because it measures suffering averted rather than consent absent. If the property reading is correct, this reading overstates moral considerability. The welfare reading''s epsilon stays fixed either way: it is a property of this reading of the standing arrangement.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_contest_location, conceptual, 'Committer-structure omega: this is one reading of animal_status_kernel, and the disagreement is located at the moral-status premise and the victim-set boundary.').

omega_variable(
    suffering_capacity_boundary,
    'Which animals count as sentient for the purposes of welfare protection (fish, cephalopods, decapods, insects), and where is the line?',
    'Sentience science: nociception plus integrated processing plus behavioral indicators, converging across independent research groups and across jurisdictions that extend protection (e.g. cephalopod and decapod inclusion in some animal welfare acts).',
    'If the boundary is wider than current codes assume, the victim set is larger and the constraint''s extractiveness is understated; if narrower, some of the welfare apparatus protects beings incapable of suffering.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suffering_capacity_boundary, empirical, 'Where the sentience boundary falls, and therefore how large the partially-included victim set is.').

omega_variable(
    welfare_reform_vs_legitimation,
    'Does welfare regulation net-reduce suffering, or does it mainly make continued use acceptable (''new welfarism'')?',
    'Comparative data pairing suffering indicators with consumption volume over time: if per-animal suffering falls while total animals used rises, the net effect is ambiguous and the legitimization hypothesis gains support; if both fall, the reform hypothesis gains support.',
    'If legitimization dominates, the constraint computes nearer to pure extraction from animals and the coordination function is mostly cover. If reform dominates, it computes nearer to genuine coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(welfare_reform_vs_legitimation, conceptual, 'Whether welfare reform reduces suffering or legitimizes use.').

omega_variable(
    enforcement_gap,
    'How much of the welfare standard is enforceable in practice versus exempted as standard practice or under-inspected?',
    'Audit of species codes'' exemptions, inspection frequency and funding, and non-compliance findings; comparison across jurisdictions with different enforcement capacity.',
    'A large gap would justify a higher theater ratio and would show that the measure of extractiveness reflects written standards rather than operative ones.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_gap, empirical, 'The distance between the written welfare standard and the enforced one.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(animal_status_kernel__welfare_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(anim_tr_t0, animal_status_kernel__welfare_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(anim_tr_t10, animal_status_kernel__welfare_reading, theater_ratio, 10, 0.2).
narrative_ontology:measurement(anim_tr_t20, animal_status_kernel__welfare_reading, theater_ratio, 20, 0.26).
narrative_ontology:measurement(anim_tr_t30, animal_status_kernel__welfare_reading, theater_ratio, 30, 0.32).
narrative_ontology:measurement(anim_tr_t40, animal_status_kernel__welfare_reading, theater_ratio, 40, 0.38).
narrative_ontology:measurement(anim_tr_t50, animal_status_kernel__welfare_reading, theater_ratio, 50, 0.42).
narrative_ontology:measurement(anim_tr_t60, animal_status_kernel__welfare_reading, theater_ratio, 60, 0.45).

% Extraction over time
narrative_ontology:measurement(anim_be_t0, animal_status_kernel__welfare_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(anim_be_t10, animal_status_kernel__welfare_reading, base_extractiveness, 10, 0.45).
narrative_ontology:measurement(anim_be_t20, animal_status_kernel__welfare_reading, base_extractiveness, 20, 0.49).
narrative_ontology:measurement(anim_be_t30, animal_status_kernel__welfare_reading, base_extractiveness, 30, 0.53).
narrative_ontology:measurement(anim_be_t40, animal_status_kernel__welfare_reading, base_extractiveness, 40, 0.55).
narrative_ontology:measurement(anim_be_t50, animal_status_kernel__welfare_reading, base_extractiveness, 50, 0.55).
narrative_ontology:measurement(anim_be_t60, animal_status_kernel__welfare_reading, base_extractiveness, 60, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(anim_su_t0, animal_status_kernel__welfare_reading, suppression_requirement, 0, 0.25).
narrative_ontology:measurement(anim_su_t10, animal_status_kernel__welfare_reading, suppression_requirement, 10, 0.33).
narrative_ontology:measurement(anim_su_t20, animal_status_kernel__welfare_reading, suppression_requirement, 20, 0.41).
narrative_ontology:measurement(anim_su_t30, animal_status_kernel__welfare_reading, suppression_requirement, 30, 0.48).
narrative_ontology:measurement(anim_su_t40, animal_status_kernel__welfare_reading, suppression_requirement, 40, 0.55).
narrative_ontology:measurement(anim_su_t50, animal_status_kernel__welfare_reading, suppression_requirement, 50, 0.58).
narrative_ontology:measurement(anim_su_t60, animal_status_kernel__welfare_reading, suppression_requirement, 60, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(animal_status_kernel__welfare_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(animal_status_kernel__welfare_reading, animal_status_kernel__property_reading).
narrative_ontology:affects_constraint(animal_status_kernel__welfare_reading, animal_status_kernel__abolitionist_reading).

% DUAL FORMULATION NOTE:
% animal_status_kernel decomposes into three readings of one persisting commitment about animals' moral status: property_reading, welfare_reading, abolitionist_reading. They share a kernel but differ in extractiveness, victim set, and beneficiary structure, so they are separate constraints linked as a family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

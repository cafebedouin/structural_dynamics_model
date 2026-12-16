% ============================================================================
% CONSTRAINT STORY: second_amendment_scope__individual_right_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_second_amendment_scope__individual_right_reading, []).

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
 *   constraint_id: second_amendment_scope__individual_right_reading
 *   human_readable: Second Amendment Individual Right to Arms (Individual-Right Reading)
 *   domain: constitutional_law/rights_jurisprudence
 *
 * SUMMARY:
 *   This is one reading of the second_amendment_scope kernel: the Second
 *   Amendment secures a pre-existing individual right to keep and bear arms
 *   for self-defense, unconnected to militia service, applied against the
 *   federal government and incorporated against the states, and enforced by a
 *   historical-tradition method that presumptively invalidates modern
 *   regulation. Per the epsilon-invariance principle the reading is authored
 *   as a clean constraint with its own extractiveness, its own beneficiary
 *   and victim sets, and its own type. The sibling readings are separate
 *   constraints, not perspectives folded into this one:
 *   collective_right_reading places the right in the states and treats
 *   individuals as outside the protected class; civic_right_reading keeps an
 *   individual right but conditions it on civic militia participation. The
 *   three share the referent (the Second Amendment's operation) and differ in
 *   beneficiary set, which is exactly why they are three stories rather than
 *   one with a measurement parameter. This reading's extractiveness is
 *   assessed over the standing arrangement under contest (constitutional
 *   protection of unconditioned individual ownership), not over the
 *   regulatory regime its critics would prefer.
 *
 * KEY AGENTS:
 *   - individual_firearms_owners: primary beneficiary (organized/biographical) - hold the right against licensing and carry restrictions
 *   - firearms_industry: beneficiary (organized/generational) - gains markets and liability protection from the constraint
 *   - gun_violence_survivors: primary payer (powerless/trapped) - bear the physical costs the right forecloses from legislative balancing
 *   - state_and_local_legislatures: payer and residual administrator (institutional/constrained) - their regulatory authority is the object the constraint limits
 *   - federal_judiciary: agenda setter (institutional/analytical) - selects the historical analogues that fix the right's scope
 *   - public_health_researchers: excluded (moderate/analytical) - their empirical evidence is structurally excluded by the historical-tradition test
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(second_amendment_scope__individual_right_reading, 0.58).
domain_priors:suppression_score(second_amendment_scope__individual_right_reading, 0.5).
domain_priors:theater_ratio(second_amendment_scope__individual_right_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(second_amendment_scope__individual_right_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(second_amendment_scope__individual_right_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(second_amendment_scope__individual_right_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(second_amendment_scope__individual_right_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(second_amendment_scope__individual_right_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(second_amendment_scope__individual_right_reading, tangled_rope).
narrative_ontology:human_readable(second_amendment_scope__individual_right_reading, "Second Amendment Individual Right to Arms (Individual-Right Reading)").
narrative_ontology:topic_domain(second_amendment_scope__individual_right_reading, "constitutional_law/rights_jurisprudence").

domain_priors:requires_active_enforcement(second_amendment_scope__individual_right_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(second_amendment_scope__individual_right_reading, '91644730-7950-4c1f-a715-71017943002f').
narrative_ontology:cs_kernel_codification('91644730-7950-4c1f-a715-71017943002f', fixed_text).
narrative_ontology:cs_authority_grounding('91644730-7950-4c1f-a715-71017943002f', lineage).
narrative_ontology:cs_interpretation_layer_present('91644730-7950-4c1f-a715-71017943002f').
narrative_ontology:cs_reading_relation('91644730-7950-4c1f-a715-71017943002f', second_amendment_scope__collective_right_reading, forecloses).
narrative_ontology:cs_reading_relation('91644730-7950-4c1f-a715-71017943002f', second_amendment_scope__civic_right_reading, influences).
narrative_ontology:cs_axiom('91644730-7950-4c1f-a715-71017943002f', foundational, self_defense_is_a_preexisting_individual_right).
narrative_ontology:cs_axiom_status(self_defense_is_a_preexisting_individual_right, holdable).
narrative_ontology:cs_axiom_grounding('91644730-7950-4c1f-a715-71017943002f', self_defense_is_a_preexisting_individual_right, deontological).
narrative_ontology:cs_axiom('91644730-7950-4c1f-a715-71017943002f', foundational, militia_service_is_not_a_precondition_of_the_arms_right).
narrative_ontology:cs_axiom_status(militia_service_is_not_a_precondition_of_the_arms_right, holdable).
narrative_ontology:cs_axiom_grounding('91644730-7950-4c1f-a715-71017943002f', militia_service_is_not_a_precondition_of_the_arms_right, empirically_contingent).
narrative_ontology:cs_reference_frame('91644730-7950-4c1f-a715-71017943002f', pre_existing_individual_self_defense_right).
narrative_ontology:cs_drift_state('91644730-7950-4c1f-a715-71017943002f', post_historical_tradition_method, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('91644730-7950-4c1f-a715-71017943002f', '').
narrative_ontology:cs_kernel_id(second_amendment_scope__individual_right_reading, second_amendment_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(second_amendment_scope__individual_right_reading, individual_firearms_owners).
narrative_ontology:constraint_beneficiary(second_amendment_scope__individual_right_reading, firearms_industry).
narrative_ontology:constraint_victim(second_amendment_scope__individual_right_reading, gun_violence_survivors).
narrative_ontology:constraint_victim(second_amendment_scope__individual_right_reading, state_and_local_legislatures).
narrative_ontology:constraint_vindicates(second_amendment_scope__individual_right_reading, individual_self_defense_right_doctrine).
narrative_ontology:constraint_vindicates(second_amendment_scope__individual_right_reading, original_public_meaning_methodology).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the right this reading secures: they may keep and bear arms for self-defense without showing militia membership. Roughly a third of US adults own firearms, and the protection they receive is against licensing, storage, and carry rules that the courts now measure against founding-era tradition. What flows to them is legal protection and the practical capability of armed self-defense; what it costs them is the price of arms and the residual burdens that survive (background checks, prohibited-person rules). Because the right is federal and incorporated, it travels with them across state lines.
narrative_ontology:constraint_stakeholder(second_amendment_scope__individual_right_reading, individual_firearms_owners, beneficiary,
    organized, biographical, mobile, national).

% Manufactures and sells the arms and ammunition that the protected market demands. Benefits from expanded markets, from statutory liability shields, and from the regulatory forbearance the right imposes on the agencies that would otherwise inspect and restrict it; funds much of the litigation that built the doctrine. Manufacturers can relocate or diversify, but the domestic civilian market is where the returns are, so the constraint's durability is worth real money to them.
narrative_ontology:constraint_stakeholder(second_amendment_scope__individual_right_reading, firearms_industry, beneficiary,
    organized, generational, mobile, national).

% Bear the physical and family costs of an armed population: injury, bereavement, medical debt, and chronic fear in the neighborhoods with the highest firearm death rates. They cannot exit the consequences of the right. Their interests enter the constitutional analysis, if at all, through the legislature, because the governing test asks about history and tradition rather than public safety. Suicide decedents and homicide victims are the extreme case of this seat: they are silent by construction.
narrative_ontology:constraint_stakeholder(second_amendment_scope__individual_right_reading, gun_violence_survivors, payer,
    powerless, biographical, trapped, local).

% Enact the licensing, storage, carry, and disarmament rules that the right constrains. Their regulatory authority is the thing the constraint limits: each law must be defended as consistent with founding-era tradition, and it falls when a court finds no historical analogue. They cannot exit the constitutional order; they can litigate, pursue amendment, or experiment in whatever space the courts leave. They also administer the residual regulations that survive, which makes them both a bearer of the constraint and an agent of what remains of the regime.
narrative_ontology:constraint_stakeholder(second_amendment_scope__individual_right_reading, state_and_local_legislatures, payer,
    institutional, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(second_amendment_scope__individual_right_reading, state_and_local_legislatures, agenda_setter).

% Interprets and enforces the right. It decides which regulations survive, selects the historical materials that count as analogues, and thereby fixes the effective scope of the constraint for everyone else. Its members are unelected and their exposure to the consequences is analytical rather than personal: they read briefs and histories rather than bear the gains or the costs, which is exactly why their seat can see the structure the other seats feel.
narrative_ontology:constraint_stakeholder(second_amendment_scope__individual_right_reading, federal_judiciary, agenda_setter,
    institutional, generational, analytical, national).

% Study firearm injury and death and would argue that the empirical consequences should weigh in the constitutional analysis. Under the historical-tradition method their evidence is structurally excluded from the doctrinal inquiry: it is admissible in a legislature but not in the constitutional balance. They can analyze the constraint from outside but cannot influence its scope from where they sit.
narrative_ontology:constraint_stakeholder(second_amendment_scope__individual_right_reading, public_health_researchers, excluded,
    moderate, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(second_amendment_scope__individual_right_reading, individual_firearms_owners).
narrative_ontology:fixing_cost_class(second_amendment_scope__individual_right_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles what the government may do about private arms possession, giving courts a decision rule, individuals a legal claim, and legislators a boundary. It coordinates on one authoritative text and a shared interpretive method, and it historically served the security-of-a-free-state purpose that the militia system once organized.
% TRANSFER_FUNCTION: Transfers regulatory authority from legislatures to courts; transfers the incidence of the costs of an armed population (injury, death, medical and household expense) from those who own and sell arms toward those who are exposed to them; transfers liability exposure away from manufacturers and dealers.
% ABSENT_VOICES: People killed by firearms cannot testify; public health researchers are excluded by the governing test; the militia members whose civic obligation was the amendment's original core have no seat in this reading; non-owning residents of high-violence neighborhoods are largely unrepresented in the litigation, which is driven by owners and advocacy organizations.
% DISAPPEARANCE_RATIONALE: If the right vanished overnight, a large body of federal and state restrictions would spring back into force, thousands of pending cases would resolve against current right-holders, the civilian firearms market would contract and restructure, and the United States would move toward the regulatory profile of other developed nations. The parties would rearrange immediately; the underlying facts about armed self-defense would not.
% FOUNDING_PROBLEM: The amendment was framed around the security of a free state through a well-regulated militia; this reading holds that the core it secures is the pre-existing individual right of self-defense, of which militia service was one historical application rather than a condition.
% FOUNDING_PROBLEM_CORROBORATION: The Supreme Court majority and firearms-rights historians attest the self-defense genealogy; academic historians of the founding era and several state legislatures attest the militia-security genealogy; the firearms industry and advocacy organizations are beneficiary-side attestors and cannot corroborate independently. No source outside the benefiting parties attests that the modern broad unconditioned right was the settled founding understanding.
narrative_ontology:disappearance_verdict(second_amendment_scope__individual_right_reading, world_rearranges).
narrative_ontology:founding_problem_status(second_amendment_scope__individual_right_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(second_amendment_scope__individual_right_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(second_amendment_scope__individual_right_reading, 'none', 1).
narrative_ontology:epsilon_provenance(second_amendment_scope__individual_right_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(second_amendment_scope__individual_right_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(second_amendment_scope__individual_right_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(second_amendment_scope__individual_right_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate-high (0.58 at the end of the interval) rather than near zero because the constraint's benefits are concentrated in owners and the industry while its costs fall on an unorganized and largely silent seat; it is not higher because the arrangement does coordinate a real governance problem and does not require coercion to be obeyed. Suppression sits at the midpoint: compliance is normative and judicial rather than police-enforced, but the constraint does foreclose legislative alternatives and the state has no exit. Theater is substantial (0.45): the militia clause that organizes the text describes an institution that no longer exists in its founding form, and the historical-analogue inquiry has become increasingly performative as the governing test moves further from the founding era's world. Accessibility collapse is moderate (0.55): the doctrinal path to the sibling readings is largely closed inside the courts while many regulatory alternatives persist outside them. Resistance is high (0.60) from states, advocates, and the dissenting readings. The temporal series runs on one shared grid so every metric is authored at every point: extractiveness climbs steadily as the right's coverage and the strictness of its enforcement expand, suppression requirement rises with the enforcement machinery the courts have built, and the theater ratio peaks in the twentieth century when the militia clause governed a world that no longer contained a militia, dips with the historical work of the 2008 decision, and rises again under a test that consults tradition rather than consequences.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently and do. From the judiciary and owner seats the arrangement reads as a genuine coordination on a constitutional rule with real protection; from the survivor seat the same structure reads as an enforced transfer of risk with no avenue for voice; from the legislative seat it reads as a loss of authority that must nonetheless be administered. The authored claim does not adjudicate this divergence - the engine computes per-seat classifications from the structural data and the divergence is the measurement.
 *
 * DIRECTIONALITY LOGIC:
 *   Owners and the industry are beneficiaries with mobile or arbitrage-grade exits on the beneficiary side, so their directionality sits near the beneficiary end and their effective extraction is damped toward subsidy. Survivors are victims with trapped exits and low power, which pushes them near the full-target end: the constraint's costs land on them with no exit and no voice. State legislatures are victims with constrained exits but institutional power, so they sit high on the target axis without the amplification that powerlessness adds for the survivor seat. The judiciary is not in the beneficiary or victim lists and falls back to the power-atom default: it shapes the constraint without collecting from it or paying for it. No explicit overrides are needed; the declared structural data already separates these seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The obvious mislabelings are 'rope' (a settled constitutional rule everyone obeys) and 'mountain' (a natural right that would hold regardless of enforcement). Both hide structure. Rope hides the asymmetric incidence: the seats that pay are not the seats that are consulted. Mountain hides the enforcement: the right's scope moves with judicial composition and litigation capacity. Tangled rope keeps both visible - a real coordination function and a real transfer through the same structure, held in place by active judicial enforcement. The genealogy question is the other mandatrophy check: if the militia-security problem is dead while the arrangement expands, the mismatch between a dead founding problem and a world that would rearrange is the flag, and the corroboration field records that the self-defense genealogy is attested mainly by the reading's own beneficiaries.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_selection,
    'Which reading of the second_amendment_scope kernel does the founding text actually support: individual_right_reading, civic_right_reading, or collective_right_reading?',
    'Contested historical-linguistic analysis of founding-era usage and state ratifying conventions; no decisive empirical adjudication is available, and the courts currently instantiate this reading by fiat of interpretive authority rather than by consensus evidence.',
    'Adopting a sibling reading would replace the beneficiary set entirely (all individuals versus militia participants versus states) and invert the directionality of the state regulator seats; it would also change the constraint''s extractiveness, since coverage would narrow sharply.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_selection, conceptual, 'Kernel-level ambiguity across the three declared readings of the Second Amendment.').

omega_variable(
    natural_right_vs_modern_construction,
    'Is the unconditioned individual right a pre-existing natural right that the amendment merely secures, or a construct of late twentieth-century originalist jurisprudence?',
    'Comparative founding-era source analysis including the state constitutional provisions and the 1791 legislative record; counterfactual test of whether an 1791 court would have enforced this right against either the federal government or a state.',
    'If constructed, the reading''s claim of naturalness is a false summit and its extractiveness stands as measured; if genuinely pre-political, the constraint is closer to a natural limit with low extraction and the victim seats would be bearing the costs of a structural fact rather than of a contestable construct.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_right_vs_modern_construction, empirical, 'Whether this reading reports a pre-existing right or produces one.').

omega_variable(
    beneficiary_concentration,
    'Do the right''s benefits diffuse across all individuals, or concentrate in firearms owners and the firearms industry?',
    'Measure the incidence of regulatory forbearance across ownership strata and the industry''s revenue and liability effects; ownership is already concentrated, with a minority of adults holding most of the stock.',
    'Concentration supports the extractive reading (the coordination story covers a transfer); diffusion would support a near-rope classification with low effective extraction at most seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_concentration, empirical, 'Whether the protected class is really everyone or a subset that captures the gains.').

omega_variable(
    public_safety_cost_attribution,
    'How much of United States firearm mortality is attributable to this constraint''s scope rather than to other factors, and how would that change under a narrower reading?',
    'Cross-national comparison with countries of similar gun prevalence but different regulation, plus natural experiments across states before and after the doctrine tightened; attribution requires modeling, not a single observational study.',
    'A large attributable share raises the effective extraction at the victim seats and pushes the story toward the snare end; a small share keeps it in the tangled-rope range and weakens the case that the coordination story is cover.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(public_safety_cost_attribution, empirical, 'The causal contribution of the right''s scope to firearm death and injury.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(second_amendment_scope__individual_right_reading, 0, 235).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(seco_tr_t0, second_amendment_scope__individual_right_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(seco_tr_t50, second_amendment_scope__individual_right_reading, theater_ratio, 50, 0.15).
narrative_ontology:measurement(seco_tr_t100, second_amendment_scope__individual_right_reading, theater_ratio, 100, 0.25).
narrative_ontology:measurement(seco_tr_t150, second_amendment_scope__individual_right_reading, theater_ratio, 150, 0.35).
narrative_ontology:measurement(seco_tr_t190, second_amendment_scope__individual_right_reading, theater_ratio, 190, 0.4).
narrative_ontology:measurement(seco_tr_t217, second_amendment_scope__individual_right_reading, theater_ratio, 217, 0.35).
narrative_ontology:measurement(seco_tr_t235, second_amendment_scope__individual_right_reading, theater_ratio, 235, 0.45).

% Extraction over time
narrative_ontology:measurement(seco_be_t0, second_amendment_scope__individual_right_reading, base_extractiveness, 0, 0.15).
narrative_ontology:measurement(seco_be_t50, second_amendment_scope__individual_right_reading, base_extractiveness, 50, 0.18).
narrative_ontology:measurement(seco_be_t100, second_amendment_scope__individual_right_reading, base_extractiveness, 100, 0.22).
narrative_ontology:measurement(seco_be_t150, second_amendment_scope__individual_right_reading, base_extractiveness, 150, 0.28).
narrative_ontology:measurement(seco_be_t190, second_amendment_scope__individual_right_reading, base_extractiveness, 190, 0.35).
narrative_ontology:measurement(seco_be_t217, second_amendment_scope__individual_right_reading, base_extractiveness, 217, 0.45).
narrative_ontology:measurement(seco_be_t235, second_amendment_scope__individual_right_reading, base_extractiveness, 235, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(seco_su_t0, second_amendment_scope__individual_right_reading, suppression_requirement, 0, 0.08).
narrative_ontology:measurement(seco_su_t50, second_amendment_scope__individual_right_reading, suppression_requirement, 50, 0.1).
narrative_ontology:measurement(seco_su_t100, second_amendment_scope__individual_right_reading, suppression_requirement, 100, 0.14).
narrative_ontology:measurement(seco_su_t150, second_amendment_scope__individual_right_reading, suppression_requirement, 150, 0.2).
narrative_ontology:measurement(seco_su_t190, second_amendment_scope__individual_right_reading, suppression_requirement, 190, 0.28).
narrative_ontology:measurement(seco_su_t217, second_amendment_scope__individual_right_reading, suppression_requirement, 217, 0.36).
narrative_ontology:measurement(seco_su_t235, second_amendment_scope__individual_right_reading, suppression_requirement, 235, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(second_amendment_scope__individual_right_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(second_amendment_scope__individual_right_reading, second_amendment_scope__collective_right_reading).
narrative_ontology:affects_constraint(second_amendment_scope__individual_right_reading, second_amendment_scope__civic_right_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the second_amendment_scope kernel: one fixed text generates three structurally distinct constraints with different beneficiary sets and therefore different extractiveness. This story treats every individual as a beneficiary and the state regulator as constrained; the collective reading treats the states as right-holders and individuals as outside the protected class; the civic reading conditions the individual right on militia participation and narrows the beneficiary set accordingly. This reading's extractiveness is assessed over the standing arrangement under contest, from this reading's own lights - broad coverage, strict scrutiny, active judicial enforcement - not over the regulatory regime its critics would substitute.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

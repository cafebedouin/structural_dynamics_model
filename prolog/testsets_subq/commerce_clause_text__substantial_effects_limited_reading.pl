% ============================================================================
% CONSTRAINT STORY: commerce_clause_text__substantial_effects_limited_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_commerce_clause_text__substantial_effects_limited_reading, []).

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
 *   constraint_id: commerce_clause_text__substantial_effects_limited_reading
 *   human_readable: Substantial-Effects Commerce Power with Jurisdictional Nexus and Non-Pretext Limits
 *   domain: legal/constitutional/federalism
 *
 * SUMMARY:
 *   The Commerce Clause grants Congress power to regulate commerce among the
 *   several states. This constraint is one reading of that text: the
 *   substantial-effects-limited reading. It holds that federal power reaches
 *   intrastate activity whose aggregate effect on interstate commerce is
 *   substantial, but only when the activity is genuinely economic, only when
 *   the statute carries a jurisdictional element tying the regulated conduct
 *   to interstate commerce, and only when the regulation is not a
 *   police-power pretext dressed as commerce regulation. The reading
 *   coordinates a real problem: a national market needs one rule-maker, and a
 *   categorical boundary keeps the federal government out of ordinary local
 *   police matters. It also extracts: whoever is classified as economic is
 *   federalized, whoever is classified as non-economic stays with the states,
 *   and the classification itself is the cost-bearing mechanism. The
 *   structural asymmetry is that the institution administering the boundary
 *   (the Court) is not the institution collecting its benefits (Congress and
 *   the agencies), while the costs fall on parties whose activity sits near
 *   the boundary or is aggregated across it. Claim and metrics are authored
 *   independently: tangled rope is claimed because the coordination function
 *   is genuine and the extraction is real, and the metrics describe what the
 *   doctrine does rather than what it says about itself.
 *
 * KEY AGENTS:
 *   - supreme_court_interpretive_authority: Boundary administrator (institutional/identity_locked) â sets and applies the three-part test; collects nothing, pays nothing, cannot decline the interpretive role.
 *   - federal_regulatory_authority: Primary beneficiary (institutional/constrained) â Congress and agencies collect the expanded regulatory reach over intrastate activity.
 *   - national_market_participants: Coordination beneficiary (organized/mobile) â receives uniform national rules and predictable enforcement; can relocate.
 *   - intrastate_economic_actors: Primary target (moderate/constrained) â production aggregated into interstate commerce and federally regulated; exit only by litigation or abandoning the activity.
 *   - state_police_power_sovereigns: Institutional target (institutional/constrained) â loses police-power control over the same activity; cannot withdraw from the constitutional order.
 *   - medical_cannabis_patients: Bound target (powerless/trapped) â locally produced, locally consumed activity swept into the national market; no exit short of abandoning treatment.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(commerce_clause_text__substantial_effects_limited_reading, 0.55).
domain_priors:suppression_score(commerce_clause_text__substantial_effects_limited_reading, 0.6).
domain_priors:theater_ratio(commerce_clause_text__substantial_effects_limited_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(commerce_clause_text__substantial_effects_limited_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(commerce_clause_text__substantial_effects_limited_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(commerce_clause_text__substantial_effects_limited_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(commerce_clause_text__substantial_effects_limited_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(commerce_clause_text__substantial_effects_limited_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(commerce_clause_text__substantial_effects_limited_reading, tangled_rope).
narrative_ontology:human_readable(commerce_clause_text__substantial_effects_limited_reading, "Substantial-Effects Commerce Power with Jurisdictional Nexus and Non-Pretext Limits").
narrative_ontology:topic_domain(commerce_clause_text__substantial_effects_limited_reading, "legal/constitutional/federalism").

domain_priors:requires_active_enforcement(commerce_clause_text__substantial_effects_limited_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(commerce_clause_text__substantial_effects_limited_reading, 'e015df3b-acb3-401e-a96a-dc50b56ca9f9').
narrative_ontology:cs_kernel_codification('e015df3b-acb3-401e-a96a-dc50b56ca9f9', fixed_text).
narrative_ontology:cs_authority_grounding('e015df3b-acb3-401e-a96a-dc50b56ca9f9', lineage).
narrative_ontology:cs_interpretation_layer_present('e015df3b-acb3-401e-a96a-dc50b56ca9f9').
narrative_ontology:cs_reading_relation('e015df3b-acb3-401e-a96a-dc50b56ca9f9', commerce_clause_text__expansive_federal_reading, coexists_with).
narrative_ontology:cs_reading_relation('e015df3b-acb3-401e-a96a-dc50b56ca9f9', commerce_clause_text__originalist_narrow_reading, influences).
narrative_ontology:cs_axiom('e015df3b-acb3-401e-a96a-dc50b56ca9f9', foundational, economic_character_required_for_aggregation).
narrative_ontology:cs_axiom_status(economic_character_required_for_aggregation, holdable).
narrative_ontology:cs_axiom_grounding('e015df3b-acb3-401e-a96a-dc50b56ca9f9', economic_character_required_for_aggregation, conventional).
narrative_ontology:cs_axiom('e015df3b-acb3-401e-a96a-dc50b56ca9f9', foundational, jurisdictional_element_confines_statute).
narrative_ontology:cs_axiom_status(jurisdictional_element_confines_statute, holdable).
narrative_ontology:cs_axiom_grounding('e015df3b-acb3-401e-a96a-dc50b56ca9f9', jurisdictional_element_confines_statute, conventional).
narrative_ontology:cs_axiom('e015df3b-acb3-401e-a96a-dc50b56ca9f9', secondary, police_power_pretext_is_justiciable).
narrative_ontology:cs_axiom_status(police_power_pretext_is_justiciable, holdable).
narrative_ontology:cs_axiom_grounding('e015df3b-acb3-401e-a96a-dc50b56ca9f9', police_power_pretext_is_justiciable, deontological).
narrative_ontology:cs_reference_frame('e015df3b-acb3-401e-a96a-dc50b56ca9f9', categorical_economic_activity_with_nexus_reference).
narrative_ontology:cs_drift_state('e015df3b-acb3-401e-a96a-dc50b56ca9f9', contemporary_post_retrenchment_doctrine, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('e015df3b-acb3-401e-a96a-dc50b56ca9f9', '').
narrative_ontology:cs_kernel_id(commerce_clause_text__substantial_effects_limited_reading, commerce_clause_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(commerce_clause_text__substantial_effects_limited_reading, federal_regulatory_authority).
narrative_ontology:constraint_beneficiary(commerce_clause_text__substantial_effects_limited_reading, national_market_participants).
narrative_ontology:constraint_victim(commerce_clause_text__substantial_effects_limited_reading, intrastate_economic_actors).
narrative_ontology:constraint_victim(commerce_clause_text__substantial_effects_limited_reading, state_police_power_sovereigns).
narrative_ontology:constraint_victim(commerce_clause_text__substantial_effects_limited_reading, medical_cannabis_patients).
narrative_ontology:constraint_vindicates(commerce_clause_text__substantial_effects_limited_reading, dual_sovereignty_federalism).
narrative_ontology:constraint_vindicates(commerce_clause_text__substantial_effects_limited_reading, economic_activity_as_commerce_trigger).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Is the final expositor of the Commerce Clause and therefore of which intrastate activity falls inside federal power. It administers the three-part boundary: economic character, a jurisdictional element in the statute, and the absence of a police-power pretext. It collects nothing from the regulated parties; what flows to it is authority, and what flows from it is the rule every other seat must live under. It cannot decline to decide a commerce question, and its legitimacy depends on the doctrine appearing coherent rather than oscillating with the composition of the bench.
narrative_ontology:constraint_stakeholder(commerce_clause_text__substantial_effects_limited_reading, supreme_court_interpretive_authority, agenda_setter,
    institutional, generational, identity_locked, national).

% Congress and the agencies that enforce its statutes. Once activity is classified as economic, aggregation hands them reach over conduct wholly inside a state; they do not administer the doctrinal boundary but they collect its practical benefit, a national regulatory power that would otherwise stop at the state line. They cannot opt out of judicial review, and when a statute is struck they respond by drafting jurisdictional elements and economic-character findings into the next one.
narrative_ontology:constraint_stakeholder(commerce_clause_text__substantial_effects_limited_reading, federal_regulatory_authority, beneficiary,
    institutional, generational, constrained, national).

% Firms, workers, and investors whose operations cross state lines. They receive one set of rules, one regulator, and predictable enforcement instead of fifty regimes, and they can relocate or restructure, which is why their exit is mobile. They also bear compliance costs and can be swept in by the same aggregation when their local suppliers or franchisees are treated as part of their market.
narrative_ontology:constraint_stakeholder(commerce_clause_text__substantial_effects_limited_reading, national_market_participants, beneficiary,
    organized, biographical, mobile, national).

% Farmers, home producers, and small businesses whose entire activity stays inside one state. Their production is aggregated with everyone else's and, because it is classified as economic, becomes interstate commerce for regulatory purposes; they face federal quotas, licenses, and prohibitions they cannot escape locally. Their exit is constrained: they can litigate, restructure, or leave the activity, and litigation is the only route that does not cost them the activity itself.
narrative_ontology:constraint_stakeholder(commerce_clause_text__substantial_effects_limited_reading, intrastate_economic_actors, payer,
    moderate, biographical, constrained, local).

% The states as sovereigns. Their police power over health, safety, and morals is displaced whenever federal regulation classifies the same activity as economic commerce; they may regulate alongside the federal government but cannot protect activity the federal government prohibits. They cannot withdraw from the constitutional order, so their objection travels through litigation and amicus participation rather than exit.
narrative_ontology:constraint_stakeholder(commerce_clause_text__substantial_effects_limited_reading, state_police_power_sovereigns, payer,
    institutional, generational, constrained, regional).

% Individuals whose medical condition makes locally produced and locally consumed marijuana part of their treatment. Their activity is aggregated into the national market for controlled substances and regulated as commerce even though they never buy or sell across state lines. Their exit is trapped: they can abandon the treatment, and they have no litigation resources of their own, so their interests reach the Court through advocates and state law.
narrative_ontology:constraint_stakeholder(commerce_clause_text__substantial_effects_limited_reading, medical_cannabis_patients, payer,
    powerless, immediate, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(commerce_clause_text__substantial_effects_limited_reading, federal_regulatory_authority).
narrative_ontology:fixing_cost_class(commerce_clause_text__substantial_effects_limited_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates regulatory authority between the federal government and the states by a single rule: genuinely economic activity that substantially affects interstate commerce is regulated nationally, while non-economic local activity stays with the states' police power. This gives market participants one rule-set and one regulator for conduct crossing state lines, and gives courts a justiciable boundary instead of open-ended federal reach.
% TRANSFER_FUNCTION: Moves regulatory authority, and the compliance costs that follow it, from state governments and intrastate actors to Congress and federal agencies whenever activity is classified as economic; and moves the cost of classification uncertainty onto the parties whose activity sits near the economic/non-economic boundary.
% ABSENT_VOICES: Those who would object but are not at the table: intrastate actors whose activity is aggregated into markets they never entered; states whose health and land-use laws are displaced; and the originalist dissenters who would deny aggregation altogether. The dissenters are in the record; the aggregated smallholder and the displaced state law usually are not parties, and their objection reaches the Court only through amicus briefs and dissents.
% DISAPPEARANCE_RATIONALE: If the Commerce Clause and its substantial-effects doctrine vanished overnight, the constitutional basis of a large share of federal regulation (securities, labor, environmental, drug, and civil-rights statutes) would disappear with it, and the activity would fall to the states or require a different enumerated power. Market participants would face fifty regimes, federal agencies would lose authority over intrastate production, and states would regain police power over the same conduct.
% FOUNDING_PROBLEM: Under the Articles of Confederation, state legislatures imposed tariffs and competing commercial regulations on one another, fragmenting the national economy while Congress had no commercial power. The Commerce Clause was adopted to give Congress a single authority over commerce among the states.
% FOUNDING_PROBLEM_CORROBORATION: Federalist No. 42 and the Articles-era record attest the founding problem itself. Its present scope is disputed from outside the benefiting set: state attorneys general and originalist scholars attest that the aggregation doctrine exceeds the founding design, while national market participants and federal regulators attest that the integrated market the clause was meant to serve still requires national rules. No source outside the federal beneficiary set attests that the current scope is what the founding problem requires.
narrative_ontology:disappearance_verdict(commerce_clause_text__substantial_effects_limited_reading, world_rearranges).
narrative_ontology:founding_problem_status(commerce_clause_text__substantial_effects_limited_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(commerce_clause_text__substantial_effects_limited_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(commerce_clause_text__substantial_effects_limited_reading, 'none', 1).
narrative_ontology:epsilon_provenance(commerce_clause_text__substantial_effects_limited_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(commerce_clause_text__substantial_effects_limited_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(commerce_clause_text__substantial_effects_limited_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(commerce_clause_text__substantial_effects_limited_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The metrics describe the doctrine's operation, not its self-description. Extractiveness 0.55: the constraint converts local activity into federal jurisdiction whenever it is classified as economic, and the conversion is one-directional; the doctrine returns some non-economic activity to the states, but the category is set by the same institution that benefits from a broad reading. Suppression 0.60: persistence is enforced by courts and agencies rather than by participant preference; states cannot opt out, individuals cannot contract around federal classification, and the criminal law backs the classification. Theater 0.45: the categorical inquiry performs determinacy while outcomes have repeatedly tracked other considerations (homegrown consumption classified as economic against inactivity classified as non-economic), yet the test does decide cases, so theater is real but not dominant. Accessibility collapse 0.55: rival readings stay articulated in dissents and scholarship, but for any party before a court the operative rule collapses the alternatives. Resistance 0.55: states, regulated parties, and dissenting justices mount genuine resistance without displacing the doctrine. The temporal series run on one shared grid (0, 10, 30, 50, 70, 90) so no metric is sampled at a point another metric lacks; the grid marks the New Deal consolidation, mid-century expansion, the peak of plenary aggregation, the retrenchment after the 1990s cases, and the contemporary settlement.
 *
 * PERSPECTIVAL GAP:
 *   The same three-part test reads differently from each seat. From the Court's seat it is a coherent allocation of authority that the Court is duty-bound to administer. From the federal regulator's seat it is jurisdictional opportunity: economic character is the door to national regulation. From the market participant's seat it is uniformity and lower transaction costs. From the state sovereign's seat it is displacement: police power over health and morals yields when the same activity is classified as commerce. From the intrastate producer's seat it is aggregation: conduct wholly inside one state is treated as part of a national market. From the patient's seat it is prohibition reached through a market abstraction the patient never entered. The engine computes these per-seat classifications from the structural data; the authored claim does not adjudicate which perspective is correct.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: federal_regulatory_authority (institutional, constrained) collects expanded reach; national_market_participants (organized, mobile) collect uniformity. Both should derive toward the beneficiary end. Victims: intrastate_economic_actors (moderate, constrained), state_police_power_sovereigns (institutional, constrained), and medical_cannabis_patients (powerless, trapped) bear the transfer; all three hold payer roles, and their exit options push them toward the target end, with the trapped patient nearest full-target. The Court is an agenda_setter, not a beneficiary or victim: its identity-locked exit reflects that it cannot decline the interpretive role, but it collects nothing from the regulated parties, so it should not derive as a target. No directionality overrides are authored: the beneficiary/victim declarations plus exit options already differentiate the seats, and an override keyed to a power atom would incorrectly apply to multiple agents that share the institutional atom while holding opposite roles. The gain flow names federal_regulatory_authority because the authority extracted from intrastate actors and states accrues to the federal government's regulatory power; market participants benefit from uniformity but do not receive the extraction.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (Articles-era commercial fragmentation) is old, but the doctrine has not atrophied into a piton: it still allocates real authority, still meets real resistance, and no seat both administers and profits enough to explain persistence by inertia alone. The mandatrophy risk here is subtler: the categorical test could outlive its coordinating function and persist as boundary theater while federal reach expands under the economic label. The theater series rises from 0.25 to 0.50 at the retrenchment point and settles at 0.45, consistent with a doctrine whose form does more work than its function at the margins without becoming pure performance. The live question is the economic-category-determinacy omega: if the category is not administrable, the constraint slides toward snare; if it tracks genuine economic integration, it remains a tangled rope with extraction at the edges.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    economic_category_determinacy,
    'Is the economic/non-economic distinction judicially administrable, or does it collapse into outcome-driven classification that cannot be applied consistently?',
    'Systematic comparison of case outcomes against ex ante classification predictions (homegrown medical consumption classified as economic versus inactivity classified as non-economic), plus coding of lower-court applications of the category.',
    'If the category is not administrable, the coordination story is cover for extraction and the constraint slides toward snare; if it is administrable, the categorical limit is a genuine allocation device and extraction is bounded to true boundary cases.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(economic_category_determinacy, empirical, 'Whether the economic-activity category does real work or is assigned after the outcome is known.').

omega_variable(
    kernel_reading_displacement,
    'What would change structurally if a sibling reading of the commerce_clause_text kernel displaced this one?',
    'Compare the readings'' structural atoms and beneficiary/victim sets: under the expansive federal reading the non-economic exclusion and the nexus filter disappear and the victim set narrows; under the originalist narrow reading aggregation disappears and state sovereigns move from payer to beneficiary. Adoption of a sibling is observable in the test the Court applies.',
    'The operative reading determines where the extraction falls: on intrastate actors as a category (this reading), on a narrower set of market participants (expansive), or on federal authority itself (narrow).',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_displacement, conceptual, 'The kernel contest: which reading of the commerce text is operative fixes the whole beneficiary structure.').

omega_variable(
    nexus_element_efficacy,
    'Does the jurisdictional nexus requirement actually confine federal statutes, or is it a drafting formality Congress can satisfy in any statute it cares about?',
    'Count statutes held invalid for lack of a jurisdictional element against statutes containing boilerplate nexus language, and examine whether courts treat the element as a filter or as a rubber stamp.',
    'If the nexus is a formality, the substantial-effects limit reduces to the economic-category test alone and effective extraction rises; if it is a real filter, this reading genuinely limits federal power.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(nexus_element_efficacy, empirical, 'Whether the nexus element constrains federal statutes or merely decorates them.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(commerce_clause_text__substantial_effects_limited_reading, 0, 90).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comm_tr_t0, commerce_clause_text__substantial_effects_limited_reading, theater_ratio, 0, 0.25).
narrative_ontology:measurement(comm_tr_t10, commerce_clause_text__substantial_effects_limited_reading, theater_ratio, 10, 0.3).
narrative_ontology:measurement(comm_tr_t30, commerce_clause_text__substantial_effects_limited_reading, theater_ratio, 30, 0.35).
narrative_ontology:measurement(comm_tr_t50, commerce_clause_text__substantial_effects_limited_reading, theater_ratio, 50, 0.4).
narrative_ontology:measurement(comm_tr_t70, commerce_clause_text__substantial_effects_limited_reading, theater_ratio, 70, 0.5).
narrative_ontology:measurement(comm_tr_t90, commerce_clause_text__substantial_effects_limited_reading, theater_ratio, 90, 0.45).

% Extraction over time
narrative_ontology:measurement(comm_be_t0, commerce_clause_text__substantial_effects_limited_reading, base_extractiveness, 0, 0.45).
narrative_ontology:measurement(comm_be_t10, commerce_clause_text__substantial_effects_limited_reading, base_extractiveness, 10, 0.5).
narrative_ontology:measurement(comm_be_t30, commerce_clause_text__substantial_effects_limited_reading, base_extractiveness, 30, 0.55).
narrative_ontology:measurement(comm_be_t50, commerce_clause_text__substantial_effects_limited_reading, base_extractiveness, 50, 0.58).
narrative_ontology:measurement(comm_be_t70, commerce_clause_text__substantial_effects_limited_reading, base_extractiveness, 70, 0.5).
narrative_ontology:measurement(comm_be_t90, commerce_clause_text__substantial_effects_limited_reading, base_extractiveness, 90, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(comm_su_t0, commerce_clause_text__substantial_effects_limited_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(comm_su_t10, commerce_clause_text__substantial_effects_limited_reading, suppression_requirement, 10, 0.6).
narrative_ontology:measurement(comm_su_t30, commerce_clause_text__substantial_effects_limited_reading, suppression_requirement, 30, 0.65).
narrative_ontology:measurement(comm_su_t50, commerce_clause_text__substantial_effects_limited_reading, suppression_requirement, 50, 0.7).
narrative_ontology:measurement(comm_su_t70, commerce_clause_text__substantial_effects_limited_reading, suppression_requirement, 70, 0.55).
narrative_ontology:measurement(comm_su_t90, commerce_clause_text__substantial_effects_limited_reading, suppression_requirement, 90, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(commerce_clause_text__substantial_effects_limited_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(commerce_clause_text__substantial_effects_limited_reading, commerce_clause_text__expansive_federal_reading).
narrative_ontology:affects_constraint(commerce_clause_text__substantial_effects_limited_reading, commerce_clause_text__originalist_narrow_reading).

% DUAL FORMULATION NOTE:
% The commerce_clause_text kernel decomposes into three readings that share a referent (the scope of the commerce power over intrastate activity) and differ in epsilons and beneficiary structures. This reading sits between the expansive reading (no categorical limit or nexus filter) and the originalist narrow reading (no aggregation at all); the three are linked as a constraint family, and the contest itself is recorded in the kernel_reading_displacement omega rather than folded into this constraint's classification.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

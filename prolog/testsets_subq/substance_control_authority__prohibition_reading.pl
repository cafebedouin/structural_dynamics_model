% ============================================================================
% CONSTRAINT STORY: substance_control_authority__prohibition_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_substance_control_authority__prohibition_reading, []).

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
 *   constraint_id: substance_control_authority__prohibition_reading
 *   human_readable: State Authority to Criminalize Substance Use and Possession (Prohibition Reading)
 *   domain: public_health/criminal_justice/political_economy
 *
 * SUMMARY:
 *   The prohibition reading of substance control authority holds that the
 *   state may criminalize the use and possession of controlled substances to
 *   protect third parties from drug-related crime and social disorder. This
 *   story instantiates only that reading of the substance_control_authority
 *   kernel; the sibling harm-reduction and legalization readings are separate
 *   constraints (linked in network.affects_constraints), not alternatives
 *   folded into this one. Epsilon is assessed for the standing arrangement
 *   under contest as it actually operates - arrest, prosecution,
 *   incarceration, forfeiture, collateral consequences, and the illicit
 *   market they generate - by this reading's own lights, not for the
 *   arrangement the reading would endorse. The protective claim is real
 *   enough to constitute a coordination function (state mediation of a
 *   hazardous commodity, impaired-driving response, violence response), and
 *   the authored metrics also describe asymmetric extraction: users are the
 *   primary bearers of coercion, the victim set is partly created by the
 *   criminalization itself, enforcement costs are large, application is
 *   racially disparate, and incarceration is the primary mechanism rather
 *   than treatment or deterrence. The claimed type is authored independently
 *   of the metrics; whether the coordination half is genuine or cover is
 *   recorded as an omega, not resolved here.
 *
 * KEY AGENTS:
 *   - state_legislatures_and_control_agencies: Primary agenda setter (institutional/constrained) - writes schedules and penalties, administers enforcement.
 *   - carceral_and_enforcement_establishment: Primary beneficiary (institutional/arbitrage) - collects budgets, prison labor, forfeiture; administers enforcement.
 *   - legal_substance_incumbents: Beneficiary (organized/arbitrage) - shielded from controlled-substance competition.
 *   - non_using_third_parties: Claimed beneficiary (moderate/mobile) - receives diffuse, contested protection; also pays taxes.
 *   - illicit_supply_networks: Incidental beneficiary (organized/mobile) - captures scarcity rents; also enforcement target.
 *   - criminalized_substance_users: Primary target (powerless/trapped) - bears arrest, conviction, incarceration.
 *   - overpoliced_racialized_communities: Target (moderate/constrained) - bears concentrated enforcement.
 *   - families_of_incarcerated_persons: Target (powerless/constrained) - bears secondary costs.
 *   - harm_reduction_and_lived_experience_advocates: Excluded (moderate/mobile) - barred from scheduling decisions.
 *   - public_health_epidemiologists: Analytical observer (analytical/analytical) - measures outcomes across regimes.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(substance_control_authority__prohibition_reading, 0.72).
domain_priors:suppression_score(substance_control_authority__prohibition_reading, 0.88).
domain_priors:theater_ratio(substance_control_authority__prohibition_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(substance_control_authority__prohibition_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(substance_control_authority__prohibition_reading, suppression_requirement, 0.88).
narrative_ontology:constraint_metric(substance_control_authority__prohibition_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(substance_control_authority__prohibition_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(substance_control_authority__prohibition_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(substance_control_authority__prohibition_reading, tangled_rope).
narrative_ontology:human_readable(substance_control_authority__prohibition_reading, "State Authority to Criminalize Substance Use and Possession (Prohibition Reading)").
narrative_ontology:topic_domain(substance_control_authority__prohibition_reading, "public_health/criminal_justice/political_economy").

domain_priors:requires_active_enforcement(substance_control_authority__prohibition_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(substance_control_authority__prohibition_reading, 'e14cbe89-9941-4772-8cb7-e50e441b22f5').
narrative_ontology:cs_kernel_codification('e14cbe89-9941-4772-8cb7-e50e441b22f5', formalized).
narrative_ontology:cs_authority_grounding('e14cbe89-9941-4772-8cb7-e50e441b22f5', lineage).
narrative_ontology:cs_interpretation_layer_present('e14cbe89-9941-4772-8cb7-e50e441b22f5').
narrative_ontology:cs_reading_relation('e14cbe89-9941-4772-8cb7-e50e441b22f5', substance_control_authority__harm_reduction_reading, coexists_with).
narrative_ontology:cs_reading_relation('e14cbe89-9941-4772-8cb7-e50e441b22f5', substance_control_authority__legalization_reading, forecloses).
narrative_ontology:cs_axiom('e14cbe89-9941-4772-8cb7-e50e441b22f5', foundational, third_party_protection_justifies_criminal_penalty).
narrative_ontology:cs_axiom_status(third_party_protection_justifies_criminal_penalty, holdable).
narrative_ontology:cs_axiom_grounding('e14cbe89-9941-4772-8cb7-e50e441b22f5', third_party_protection_justifies_criminal_penalty, deontological).
narrative_ontology:cs_axiom('e14cbe89-9941-4772-8cb7-e50e441b22f5', foundational, penal_deterrence_effectively_reduces_substance_harm).
narrative_ontology:cs_axiom_status(penal_deterrence_effectively_reduces_substance_harm, holdable).
narrative_ontology:cs_axiom_grounding('e14cbe89-9941-4772-8cb7-e50e441b22f5', penal_deterrence_effectively_reduces_substance_harm, empirically_contingent).
narrative_ontology:cs_reference_frame('e14cbe89-9941-4772-8cb7-e50e441b22f5', protective_police_power_framework).
narrative_ontology:cs_drift_state('e14cbe89-9941-4772-8cb7-e50e441b22f5', contemporary_overdose_crisis, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('e14cbe89-9941-4772-8cb7-e50e441b22f5', '').
narrative_ontology:cs_kernel_id(substance_control_authority__prohibition_reading, substance_control_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(substance_control_authority__prohibition_reading, carceral_and_enforcement_establishment).
narrative_ontology:constraint_beneficiary(substance_control_authority__prohibition_reading, legal_substance_incumbents).
narrative_ontology:constraint_beneficiary(substance_control_authority__prohibition_reading, non_using_third_parties).
narrative_ontology:constraint_beneficiary(substance_control_authority__prohibition_reading, illicit_supply_networks).
narrative_ontology:constraint_victim(substance_control_authority__prohibition_reading, criminalized_substance_users).
narrative_ontology:constraint_victim(substance_control_authority__prohibition_reading, overpoliced_racialized_communities).
narrative_ontology:constraint_victim(substance_control_authority__prohibition_reading, families_of_incarcerated_persons).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(substance_control_authority__prohibition_reading, non_using_third_parties).
narrative_ontology:constraint_vindicates(substance_control_authority__prohibition_reading, state_police_power_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Writes the schedules, penalties, and enforcement mandates; health and drug-control agencies administer them and prosecutors apply them. Bound by international treaty commitments, constitutional limits, and the budgetary dependence of the enforcement apparatus they oversee. Setting the rules is their function; leaving the regime is not an option available to them.
narrative_ontology:constraint_stakeholder(substance_control_authority__prohibition_reading, state_legislatures_and_control_agencies, agenda_setter,
    institutional, generational, constrained, national).

% Police agencies, prosecutors, corrections departments, prison operators and their suppliers, forfeiture funds, and the unions and contractors attached to them. Receives the budgets, the labor of incarcerated people, seized assets, and the employment base that criminalization creates. Can shift capital and personnel across security functions; does not bear the penalties it administers.
narrative_ontology:constraint_stakeholder(substance_control_authority__prohibition_reading, carceral_and_enforcement_establishment, beneficiary,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(substance_control_authority__prohibition_reading, carceral_and_enforcement_establishment, agenda_setter).

% Alcohol, tobacco, and licensed pharmaceutical producers whose markets are shielded from controlled-substance competition. Benefit from the scarcity premium prohibition maintains and from a licensing architecture that keeps rivals outside. Can move capital across jurisdictions as laws change.
narrative_ontology:constraint_stakeholder(substance_control_authority__prohibition_reading, legal_substance_incumbents, beneficiary,
    organized, biographical, arbitrage, global).

% Households, road users, and businesses that would bear the externalities of open markets and impaired use. Receive a diffuse, hard-to-attribute protection from order policing and interdiction, and also pay for the enforcement apparatus as taxpayers. Can move away from the neighborhoods where markets concentrate, which is why the protection they receive is so uneven.
narrative_ontology:constraint_stakeholder(substance_control_authority__prohibition_reading, non_using_third_parties, beneficiary,
    moderate, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(substance_control_authority__prohibition_reading, non_using_third_parties, payer).

% Traffickers, distributors, and street sellers who capture the scarcity premium enforcement creates: the higher the seizure rate, the higher the price. Also the regime's principal enforcement target, bearing its violence and incarceration risk. Can relocate supply chains across jurisdictions.
narrative_ontology:constraint_stakeholder(substance_control_authority__prohibition_reading, illicit_supply_networks, beneficiary,
    organized, immediate, mobile, global).

% People who use controlled substances, from casual consumers to people with severe dependency. Bear arrest, prosecution, conviction, incarceration, supervision, fines, forfeiture, loss of housing and employment, family separation, and medical stigma. Many are held by dependency, poverty, and criminal records; simply exiting is unavailable to those with the least resources.
narrative_ontology:constraint_stakeholder(substance_control_authority__prohibition_reading, criminalized_substance_users, payer,
    powerless, biographical, trapped, local).

% Minority and low-income neighborhoods where enforcement is concentrated far beyond measured use prevalence. Bear stops, searches, arrest, conviction, and the collateral consequences that fall on the whole community: missing parents, records that lock out employment, and the fiscal and social costs of high incarceration rates. Have collective political voice but not the power to change schedules or policing.
narrative_ontology:constraint_stakeholder(substance_control_authority__prohibition_reading, overpoliced_racialized_communities, payer,
    moderate, generational, constrained, local).

% Partners, children, and parents of incarcerated or supervised people. Bear lost income, visitation costs, custody disruption, and the intergenerational transmission of the criminal record. Have no formal seat in the proceedings and limited means to contest them.
narrative_ontology:constraint_stakeholder(substance_control_authority__prohibition_reading, families_of_incarcerated_persons, payer,
    powerless, biographical, constrained, local).

% Practitioners running syringe services and naloxone distribution, proponents of supervised consumption, and people with lived experience who would testify to the costs of criminalization. Routinely excluded from scheduling decisions and often constrained by the same statutes they contest. Can operate in jurisdictions that permit them.
narrative_ontology:constraint_stakeholder(substance_control_authority__prohibition_reading, harm_reduction_and_lived_experience_advocates, excluded,
    moderate, biographical, mobile, national).

% Measure overdose deaths, treatment access, and the differential outcomes of legal regimes across jurisdictions. Neither collect nor pay the extraction; their data feeds every seat's argument and could, in principle, adjudicate the deterrence question.
narrative_ontology:constraint_stakeholder(substance_control_authority__prohibition_reading, public_health_epidemiologists, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(substance_control_authority__prohibition_reading, carceral_and_enforcement_establishment).
narrative_ontology:fixing_cost_class(substance_control_authority__prohibition_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Manages collectively the production and trade of hazardous psychoactive substances: sets one legal standard for what is available and to whom, provides a public-safety response to the violence and disorder of unregulated markets, routes some users toward courts and treatment, and signals a shared norm against incapacitation. Protects non-users from impaired use and open markets to the extent enforcement works.
% TRANSFER_FUNCTION: Moves liberty, labor, fines, and forfeited assets from users and their communities to carceral and enforcement institutions, and moves protection (disputed) to non-users. Also moves scarcity rents to illicit suppliers and licenses revenue to legal substance incumbents by suppressing competitors.
% ABSENT_VOICES: Incarcerated people and current users are excluded from the legislatures that criminalize them (and are often disenfranchised); harm-reduction practitioners and people with lived experience are excluded from scheduling decisions; pain patients and the communities bearing concentrated enforcement have no seat in the process. They would object that the penalties fall on the conduct of consenting adults while the claimed third-party protection is unattributed and unevaluated.
% DISAPPEARANCE_RATIONALE: Overnight disappearance would release a large share of jail and prison populations, remove a major revenue and employment stream from policing and corrections, and hand the market within weeks to legal or unregulated suppliers. Public health systems would have to absorb the shift; treaty obligations and international supply chains would reorganize. Enforcement violence and criminal records would fall immediately; open use and market-transition violence would likely rise in the short run. The world the regime describes would not survive, though third-party harms might rearrange in ways the regime predicts only partially.
% FOUNDING_PROBLEM: The late-19th and early-20th-century narcotics and alcohol trade was unregulated, adulterated, and addictive: patent medicines dosed infants with opium, open sale fed dependency, and states had no common standard for a global commodity trade.
% FOUNDING_PROBLEM_CORROBORATION: The enforcement establishment attests the problem is live (overdose deaths, open-air markets) and cites it to justify continued criminalization. Public health agencies, harm-reduction organizations, and epidemiologists attest that the remaining problem is substantially shaped by the regime itself (supply potency shifts after interdiction, barriers to treatment, contaminated supply, stigma) and that the historical unregulated-market problem is dead. Historians of drug regulation document the original context from outside the benefiting parties. No single seat's genealogy is dispositive.
narrative_ontology:disappearance_verdict(substance_control_authority__prohibition_reading, world_rearranges).
narrative_ontology:founding_problem_status(substance_control_authority__prohibition_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(substance_control_authority__prohibition_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(substance_control_authority__prohibition_reading, 'none', 1).
narrative_ontology:epsilon_provenance(substance_control_authority__prohibition_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(substance_control_authority__prohibition_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(substance_control_authority__prohibition_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(substance_control_authority__prohibition_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.72: the regime takes liberty, labor, assets, and civic standing from a large population while delivering a contested and diffuse protective benefit; high but below the ceiling because supply mediation and some impaired-driving and violence functions are real. Suppression 0.88: criminalization is coercion by definition - arrest, prosecution, imprisonment, supervision, forfeiture, backed by armed force; few constraints score higher. Theater 0.45: a substantial share of enforcement volume (possession arrests, pretext stops, asset forfeiture) does not serve the protective justification, though the function is not merely theatrical. Accessibility collapse 0.55: alternatives (legal supply, treatment, harm reduction) exist and are actively blocked rather than physically impossible. Resistance 0.6: organized reform, legalization, harm-reduction, and civil-disobedience movements plus judicial pushback. The temporal series share one grid, 1971 (war-on-drugs declaration era) to 2024: extractiveness rises through the carceral buildout and plateaus after 2010 as cannabis legalization and decriminalization spread while the incarcerated stock remains historically high; suppression_requirement is tracked because this story's narrative is specifically an enforcement-capacity story (buildout, then partial decay), not a static enforcement picture; theater rises as the protective justification decouples from enforcement volume.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge sharply. From the agenda-setter seat the arrangement computes as protective coordination: written schedules, a real public-safety problem, legal process. From the user seat the same structure is extraction in its purest form: the conduct is consensual, the harm is self-directed, and the penalty is a large part of the harm. From the carceral establishment it is a revenue and employment stream. From non-using third parties it is a diffuse benefit they cannot attribute and a tax bill they can. The engine computes these divergences from the structural data; this story does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries derive toward the low-d end: the carceral and enforcement establishment collects budgets, prison labor, forfeiture, and careers; legal substance incumbents collect competitor suppression; non-using third parties collect diffuse protection (low but not zero, since they also pay for enforcement); illicit supply networks collect the scarcity premium. Targets derive toward the high-d end: users are powerless and trapped by dependency, poverty, and criminal records and sit near full-target; overpoliced racialized communities are constrained and bear concentrated enforcement; families of incarcerated persons are constrained and bear secondary costs. Excluded advocates and the analytical observer have no extraction relationship and fall to the engine's fallback. No directionality overrides are declared because the beneficiary/victim declarations and exit options already carry the structural distinctions.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the protective mandate still does real work or has atrophied into carceral maintenance. The founding problem is contested: overdose deaths attest a live problem, while the specific historical problem of unregulated patent narcotics is dead. If the protective function were shown to be mostly cover, the constraint would be a snare rather than a tangled rope; if enforcement had degraded into theatrical maintenance with no concentrated beneficiary, it would be a piton. The piton route is blocked by the concentrated carceral beneficiary, which is why the authored claim is tangled_rope; the snare route stays open under the coordination-vs-cover omega. Fixing cost is prohibitive for full removal: the machinery spans policing, courts, prisons, treaties, and employment, its beneficiaries are concentrated and mobilized, and its costs are diffuse - marginal decriminalization is far cheaper, which is why reform proceeds at the margin rather than by removal.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_prohibition_identity,
    'This constraint is the prohibition reading of the substance_control_authority kernel. What would the sibling readings change structurally, and where is the disagreement located?',
    'Author and compare substance_control_authority__harm_reduction_reading and substance_control_authority__legalization_reading on the same kernel: the readings differ on the legal status of use (crime vs accepted condition vs lawful commerce) and therefore on the composition of the victim set (users punished vs served vs consumers).',
    'Under harm reduction, users leave the victim set and suppression falls sharply; under legalization, supply moves from illicit to regulated and carceral beneficiaries lose their revenue base. The disagreement is located at the legal-status-of-use axiom, not at the pharmacological facts.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_prohibition_identity, conceptual, 'Committer structure: this story is one reading of a kernel; siblings are other constraints.').

omega_variable(
    coordination_function_vs_social_control,
    'Is third-party protection a genuine coordination function or a cover story for carceral extraction and social control?',
    'Compare jurisdictions that decriminalized or legalized (Portugal, Oregon Measure 110, US cannabis states) on impaired-driving, youth initiation, overdose, and market-violence indicators against enforcement intensity; audit whether enforcement resources track harm indicators or arrest convenience.',
    'If the protective function is mostly cover, the constraint is a snare rather than a tangled rope and the beneficiaries'' coordination claim collapses.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_function_vs_social_control, empirical, 'Whether the coordination and extraction components are both genuine.').

omega_variable(
    deterrence_of_third_party_harm,
    'Does criminalizing possession deter third-party harms (impaired driving, market violence, youth access) beyond what supply regulation and treatment would achieve?',
    'Natural experiments across decriminalization and legalization jurisdictions; econometric studies linking enforcement intensity to overdose, violence, and initiation outcomes.',
    'Bears directly on the foundational empirically-contingent axiom: if deterrence of third-party harm fails, the protective justification fails and the constraint''s classification should move toward snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(deterrence_of_third_party_harm, empirical, 'Whether the protective premise is empirically supported.').

omega_variable(
    racial_disparity_source,
    'How much of the racial disparity in arrests, charges, and sentences is explained by behavioral differences in use versus enforcement targeting, policing geography, and structural disadvantage?',
    'Self-report prevalence data (roughly equal use across racial groups) compared with arrest and incarceration data; audit of stop, search, and charging patterns controlling for location and offense type.',
    'If targeting dominates, the extraction borne by overpoliced communities is offense-independent, raising their directionality toward the full-target end and strengthening the snare case. If behavior dominates, the disparity is downstream of use rather than of the constraint.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(racial_disparity_source, empirical, 'Source of racial disparity in enforcement.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(substance_control_authority__prohibition_reading, 1971, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(subs_tr_t1971, substance_control_authority__prohibition_reading, theater_ratio, 1971, 0.2).
narrative_ontology:measurement(subs_tr_t1980, substance_control_authority__prohibition_reading, theater_ratio, 1980, 0.28).
narrative_ontology:measurement(subs_tr_t1990, substance_control_authority__prohibition_reading, theater_ratio, 1990, 0.35).
narrative_ontology:measurement(subs_tr_t2000, substance_control_authority__prohibition_reading, theater_ratio, 2000, 0.4).
narrative_ontology:measurement(subs_tr_t2010, substance_control_authority__prohibition_reading, theater_ratio, 2010, 0.44).
narrative_ontology:measurement(subs_tr_t2020, substance_control_authority__prohibition_reading, theater_ratio, 2020, 0.46).
narrative_ontology:measurement(subs_tr_t2024, substance_control_authority__prohibition_reading, theater_ratio, 2024, 0.45).

% Extraction over time
narrative_ontology:measurement(subs_be_t1971, substance_control_authority__prohibition_reading, base_extractiveness, 1971, 0.45).
narrative_ontology:measurement(subs_be_t1980, substance_control_authority__prohibition_reading, base_extractiveness, 1980, 0.55).
narrative_ontology:measurement(subs_be_t1990, substance_control_authority__prohibition_reading, base_extractiveness, 1990, 0.66).
narrative_ontology:measurement(subs_be_t2000, substance_control_authority__prohibition_reading, base_extractiveness, 2000, 0.72).
narrative_ontology:measurement(subs_be_t2010, substance_control_authority__prohibition_reading, base_extractiveness, 2010, 0.74).
narrative_ontology:measurement(subs_be_t2020, substance_control_authority__prohibition_reading, base_extractiveness, 2020, 0.73).
narrative_ontology:measurement(subs_be_t2024, substance_control_authority__prohibition_reading, base_extractiveness, 2024, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(subs_su_t1971, substance_control_authority__prohibition_reading, suppression_requirement, 1971, 0.55).
narrative_ontology:measurement(subs_su_t1980, substance_control_authority__prohibition_reading, suppression_requirement, 1980, 0.66).
narrative_ontology:measurement(subs_su_t1990, substance_control_authority__prohibition_reading, suppression_requirement, 1990, 0.8).
narrative_ontology:measurement(subs_su_t2000, substance_control_authority__prohibition_reading, suppression_requirement, 2000, 0.86).
narrative_ontology:measurement(subs_su_t2010, substance_control_authority__prohibition_reading, suppression_requirement, 2010, 0.9).
narrative_ontology:measurement(subs_su_t2020, substance_control_authority__prohibition_reading, suppression_requirement, 2020, 0.89).
narrative_ontology:measurement(subs_su_t2024, substance_control_authority__prohibition_reading, suppression_requirement, 2024, 0.88).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(substance_control_authority__prohibition_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(substance_control_authority__prohibition_reading, substance_control_authority__harm_reduction_reading).
narrative_ontology:affects_constraint(substance_control_authority__prohibition_reading, substance_control_authority__legalization_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the substance_control_authority kernel: this prohibition reading is the incumbent, most institutionally entrenched member; the harm-reduction and legalization readings are alternative members whose epsilon values differ because the referent arrangement differs (criminalization vs accepted use vs legal commerce). They agree on pharmacology and disagree on legal status.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

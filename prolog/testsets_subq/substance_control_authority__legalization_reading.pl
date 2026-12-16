% ============================================================================
% CONSTRAINT STORY: substance_control_authority__legalization_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_substance_control_authority__legalization_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: substance_control_authority__legalization_reading
 *   human_readable: Legalized Drug Market Regulation with Quality and Access Controls
 *   domain: public_health/criminal_justice/political_economy
 *
 * SUMMARY:
 *   This is the legalization reading of the substance_control_authority
 *   kernel: the state's proper relationship to drug markets is commercial
 *   regulation through licensed supply with testing, age controls, taxation
 *   and access rules, displacing criminal prohibition. Structurally the
 *   arrangement is a tangled rope: it solves a real coordination problem
 *   (safe, minor-excluding supply with product liability that black markets
 *   cannot provide) while extracting through excise taxes, licensing barriers
 *   and continued criminal enforcement of the residual unlicensed market. The
 *   reading's premise that it eliminates illicit markets is empirically
 *   underdetermined (see omegas), and its heaviest payer seats are not the
 *   users it champions but the sellers it licenses out and the users it
 *   prices out.
 *
 * KEY AGENTS:
 *   - state_regulatory_agencies: agenda setter (institutional/arbitrage) - administers licensing, testing and market rules; funded by the market it polices
 *   - state_treasury: beneficiary (institutional/mobile) - collects excise and license revenue
 *   - licensed_operators: beneficiary (powerful/mobile) - hold protected market access
 *   - recreational_and_medical_consumers: beneficiary + payer (moderate/constrained) - receive quality controls, pay taxes and price premiums
 *   - low_income_and_dependent_users: payer (powerless/constrained) - bear price barriers and residual criminalization
 *   - unlicensed_market_participants: payer (powerless/trapped) - remain the enforcement target
 *   - communities_historically_policed: payer (organized/constrained) - carry enforcement concentration without the revenue
 *   - minors_and_third_parties: beneficiary (powerless/constrained) - protected by testing and age controls, exposed to promotion
 *   - public_health_and_harm_reduction_advocates: excluded (moderate/constrained) - want health authority rather than commerce authority
 *   - independent_policy_evaluators: observer (analytical/analytical) - measure displacement and harms
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(substance_control_authority__legalization_reading, 0.55).
domain_priors:suppression_score(substance_control_authority__legalization_reading, 0.42).
domain_priors:theater_ratio(substance_control_authority__legalization_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(substance_control_authority__legalization_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(substance_control_authority__legalization_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(substance_control_authority__legalization_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(substance_control_authority__legalization_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(substance_control_authority__legalization_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(substance_control_authority__legalization_reading, tangled_rope).
narrative_ontology:human_readable(substance_control_authority__legalization_reading, "Legalized Drug Market Regulation with Quality and Access Controls").
narrative_ontology:topic_domain(substance_control_authority__legalization_reading, "public_health/criminal_justice/political_economy").

domain_priors:requires_active_enforcement(substance_control_authority__legalization_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(substance_control_authority__legalization_reading, '84085165-8da9-47ec-b5a7-1729d02eb3c5').
narrative_ontology:cs_kernel_codification('84085165-8da9-47ec-b5a7-1729d02eb3c5', formalized).
narrative_ontology:cs_authority_grounding('84085165-8da9-47ec-b5a7-1729d02eb3c5', expertise).
narrative_ontology:cs_interpretation_layer_present('84085165-8da9-47ec-b5a7-1729d02eb3c5').
narrative_ontology:cs_reading_relation('84085165-8da9-47ec-b5a7-1729d02eb3c5', substance_control_authority__prohibition_reading, forecloses).
narrative_ontology:cs_reading_relation('84085165-8da9-47ec-b5a7-1729d02eb3c5', substance_control_authority__harm_reduction_reading, influences).
narrative_ontology:cs_axiom('84085165-8da9-47ec-b5a7-1729d02eb3c5', foundational, supply_control_through_legal_commerce).
narrative_ontology:cs_axiom_status(supply_control_through_legal_commerce, holdable).
narrative_ontology:cs_axiom_grounding('84085165-8da9-47ec-b5a7-1729d02eb3c5', supply_control_through_legal_commerce, instrumental).
narrative_ontology:cs_axiom('84085165-8da9-47ec-b5a7-1729d02eb3c5', secondary, consumer_safety_duty_requires_licensed_supply).
narrative_ontology:cs_axiom_status(consumer_safety_duty_requires_licensed_supply, holdable).
narrative_ontology:cs_axiom_grounding('84085165-8da9-47ec-b5a7-1729d02eb3c5', consumer_safety_duty_requires_licensed_supply, deontological).
narrative_ontology:cs_created_at('84085165-8da9-47ec-b5a7-1729d02eb3c5', '').
narrative_ontology:cs_kernel_id(substance_control_authority__legalization_reading, substance_control_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(substance_control_authority__legalization_reading, licensed_operators).
narrative_ontology:constraint_beneficiary(substance_control_authority__legalization_reading, recreational_and_medical_consumers).
narrative_ontology:constraint_beneficiary(substance_control_authority__legalization_reading, state_treasury).
narrative_ontology:constraint_beneficiary(substance_control_authority__legalization_reading, minors_and_third_parties).
narrative_ontology:constraint_victim(substance_control_authority__legalization_reading, low_income_and_dependent_users).
narrative_ontology:constraint_victim(substance_control_authority__legalization_reading, unlicensed_market_participants).
narrative_ontology:constraint_victim(substance_control_authority__legalization_reading, communities_historically_policed).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(substance_control_authority__legalization_reading, recreational_and_medical_consumers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the licensing scheme, product testing, age verification, marketing rules and excise collection. Its budget is funded substantially by fees and receipts from the market it polices, which ties its institutional interest to market growth more than to use reduction. It can rewrite the rules but cannot exit the revenue relationship without losing its own funding base.
narrative_ontology:constraint_stakeholder(substance_control_authority__legalization_reading, state_regulatory_agencies, agenda_setter,
    institutional, generational, arbitrage, national).

% Collects excise taxes and license fees from every legal sale. The revenue is large and creates a fiscal constituency for the market's expansion; if legal sales shrink into illicit channels, the treasury is a direct loser. It does not carry the health costs of use, which fall on users and on health systems.
narrative_ontology:constraint_stakeholder(substance_control_authority__legalization_reading, state_treasury, beneficiary,
    institutional, generational, mobile, national).

% Hold licenses granting protected access to the legal market. They capture the price premium that legality, testing and exclusivity support, though excise taxes compress margins and competition among licensees erodes the premium. They can move to other jurisdictions or lines of business; their lobbying favors marketing latitude and opposes new license issuance.
narrative_ontology:constraint_stakeholder(substance_control_authority__legalization_reading, licensed_operators, beneficiary,
    powerful, biographical, mobile, national).

% Buy tested, labeled products and face no criminal liability for simple possession. They pay excise taxes and the compliance costs of the licensed chain, still face possession limits, impaired-driving enforcement and workplace exclusion, and their only alternative to paying is the illicit market the state actively suppresses.
narrative_ontology:constraint_stakeholder(substance_control_authority__legalization_reading, recreational_and_medical_consumers, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(substance_control_authority__legalization_reading, recreational_and_medical_consumers, payer).

% Price floors and sparse retail locations hit them hardest; heavy users pay the most tax; public consumption and over-limit possession still run through the criminal system; treatment funded from excise receipts is scarce relative to need. Exit requires money or scarce treatment capacity, so most stay inside both the market and the residual penal system.
narrative_ontology:constraint_stakeholder(substance_control_authority__legalization_reading, low_income_and_dependent_users, payer,
    powerless, immediate, constrained, local).

% Sell outside the licensing system and remain the primary enforcement target even as consumers are decriminalized. License capital and prior-conviction exclusions keep them out of the legal market; they bear the arrests, seizures and forfeitures that protect licensed operators' exclusivity.
narrative_ontology:constraint_stakeholder(substance_control_authority__legalization_reading, unlicensed_market_participants, payer,
    powerless, immediate, trapped, local).

% Carried the arrests and incarceration of the prior regime. Legalization reduces possession arrests, but licensing capital requirements and small equity provisions mean revenue flows elsewhere, while enforcement of the residual illicit market stays concentrated in their neighborhoods. Exit would mean moving or securing capital they largely do not have.
narrative_ontology:constraint_stakeholder(substance_control_authority__legalization_reading, communities_historically_policed, payer,
    organized, generational, constrained, regional).

% Protected by age verification, potency limits, testing and impaired-driving enforcement from an unregulated supply that could not exclude them. Also exposed to commercial promotion and household use; they have no voice in the licensing rules and depend entirely on the regulators.
narrative_ontology:constraint_stakeholder(substance_control_authority__legalization_reading, minors_and_third_parties, beneficiary,
    powerless, generational, constrained, national).

% Would direct the authority toward health-ministry control, treatment funding and marketing restrictions. They testify as commenters but are outvoted by revenue and industry interests in licensing design; their constituents (dependent users) reach the table mainly through them, and they hold no formal decision power.
narrative_ontology:constraint_stakeholder(substance_control_authority__legalization_reading, public_health_and_harm_reduction_advocates, excluded,
    moderate, generational, constrained, national).

% Study whether legal regulation displaces illicit supply, reduces poisoning deaths, and increases use. They collect no revenue from the arrangement but depend on regulators' data transparency, and their findings re-enter the same legislative process they observe.
narrative_ontology:constraint_stakeholder(substance_control_authority__legalization_reading, independent_policy_evaluators, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(substance_control_authority__legalization_reading, state_treasury).
narrative_ontology:fixing_cost_class(substance_control_authority__legalization_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a legal, tested, age-gated supply chain and licensed point-of-sale network: product purity and potency are verified, minors are excluded at retail, payment and product-liability disputes run through ordinary commerce, and users no longer need the black market for basic access. Quality assurance and minor exclusion are genuine collective-action problems that unregulated sellers cannot solve.
% TRANSFER_FUNCTION: Moves money from consumers to licensed operators and to the state treasury (excise taxes, license fees), and moves enforcement attention from users onto unlicensed sellers. It also transfers risk: poisoning and market violence shift from consumers onto regulators and licensed supply chains.
% ABSENT_VOICES: Unlicensed sellers, who are criminalized and can speak only as defendants; dependent and low-income users priced out of legal retail; historically policed communities whose objections to license siting and revenue allocation are heard in processes that do not bind; harm-reduction advocates who wanted health rather than commerce authority. They are present in court dockets, prisons, public-comment logs and treatment waitlists rather than at the licensing table.
% DISAPPEARANCE_RATIONALE: If the legal market authority vanished overnight, consumers would return to unregulated supply within weeks, poisoning deaths and market violence would rise, excise revenue would disappear, licensed businesses would collapse, and enforcement would revert to policing users. The coordination function is real even where the extraction is.
% FOUNDING_PROBLEM: Criminal prohibition produced the harms it promised to prevent: violent and unaccountable black markets, unknown potency and purity in the supply, a mass criminal system aimed at users and low-income communities, and no mechanism at all to exclude minors or ensure product safety.
% FOUNDING_PROBLEM_CORROBORATION: Toxicology and seizure data from outside the licensed industry attest that illicit supply remains lethal; public-health researchers attest lower contamination in regulated products while disputing whether total use rises; unlicensed sellers and dependent users attest the black market persists; the regulator attests success. The reading's own beneficiaries are its weakest witnesses to whether the founding problem is solved.
narrative_ontology:disappearance_verdict(substance_control_authority__legalization_reading, world_rearranges).
narrative_ontology:founding_problem_status(substance_control_authority__legalization_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(substance_control_authority__legalization_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(substance_control_authority__legalization_reading, 'none', 1).
narrative_ontology:epsilon_provenance(substance_control_authority__legalization_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(substance_control_authority__legalization_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(substance_control_authority__legalization_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(substance_control_authority__legalization_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   claimed_type is tangled_rope because both structural properties are present: a genuine coordination function (quality assurance, minor exclusion, product liability) that would be missed under a snare claim, and asymmetric extraction (excise taxes, licensing capital requirements, enforcement of unlicensed sellers) that would be missed under a rope claim. extractiveness 0.55 reflects real transfers and real exclusion but far less coercion than prohibition; suppression 0.42 reflects continued enforcement against unlicensed supply rather than against users; theater 0.38 reflects a real testing regime alongside public-health rhetoric that justifies revenue-forward licensing design; accessibility_collapse 0.45 reflects a legal channel that is not the only channel; resistance 0.40 reflects resistance from unlicensed sellers, priced-out users and public-health advocates. The three metric series share one six-point grid (t=0,6,12,18,24,30) so no metric is silently backfilled at a time point where it was not authored. rising extractiveness and suppression track the maturing of commercial and fiscal dependence on the market over the interval.
 *
 * PERSPECTIVAL GAP:
 *   The agenda-setter seat experiences the arrangement as a public-health and revenue success it administers; the treasury and licensed operators experience it as a growing receipt; consumers experience it as safer but costlier access; unlicensed sellers and dependent users experience it as a tightened penal and price regime. The engine computes these divergences from the declared power/exit/role structure rather than from the authored claim.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (licensed operators, treasury, consumers, third parties) sit toward the beneficiary end, modualted by exit: operators with mobile exit near full beneficiary; consumers with constrained exit nearer symmetric because they also pay. Victims (low-income users, unlicensed sellers, historically policed communities) sit toward the target end: powerless and constrained or trapped agents receive the highest effective extraction. The excluded advocates are not targets of extraction but have no channel to change it.
 *
 * MANDATROPHY ANALYSIS:
 *   The risk is mislabeling in both directions: calling it a pure snare would erase the real quality-control coordination and would predict that nothing rearranges if it vanished, which is false; calling it a pure rope would erase licensing rents and residual criminalization. The tangled_rope claim records both, and the omegas keep the two open empirical questions (displacement completeness, use-volume increase) from being settled by assertion. The R5 mismatch check is deliberately neutral here: founding_problem_status is contested, so no capture flag is forced, though the treasury and licensed industry are the parties most invested in the founding problem being declared solved.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    market_displacement_completeness,
    'Has legal supply actually displaced the illicit market, or has it added a parallel legal market alongside a persistent illicit one?',
    'Price and tax differential analysis, seizure and wastewater epidemiology, and surveys of where heavy users actually buy.',
    'If displacement is incomplete, the ''illegal markets eliminated'' premise of this reading fails, extraction from unlicensed sellers is permanent rather than transitional, and the coordination story is weaker at the payer seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(market_displacement_completeness, empirical, 'Whether legalization eliminates or merely parallels the illicit market.').

omega_variable(
    use_volume_increase,
    'Does commercial legalization increase total use and use-related harms enough to offset reductions in poisoning and market violence?',
    'Long-term prevalence and harm data from comparable jurisdictions; alcohol and tobacco commercial-regulation analogues.',
    'If use rises substantially, the third-party protection claim weakens and effective extraction from users and dependents rises above what the base metrics capture.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(use_volume_increase, empirical, 'Whether commercial access increases use and harms.').

omega_variable(
    regulatory_capture_vs_public_health,
    'Is the regulatory authority genuinely health-protective, or captured by the commercial interests it licenses?',
    'Comparative analysis of agency funding sources, licensing-board composition and marketing-rule strength across jurisdictions.',
    'Capture would move the arrangement from coordination-plus-extraction toward extraction with a public-health cover story, raising extractiveness and shrinking the coordination component at the payer seats.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(regulatory_capture_vs_public_health, conceptual, 'Whether the regulator serves health or industry.').

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the substance_control_authority kernel: is the disagreement between readings located in the state''s role (police vs. regulate), in the acceptable level of use, or in who bears the residual risk?',
    'Comparative classification of the three declared readings on the same kernel; differences in their computed seat types locate the disagreement.',
    'If the readings diverge mainly on suppression and user-victim sets, the kernel contest is about coercion; if they diverge on beneficiary structure, it is about who captures. Sibling readings would change this story''s reading_relations and axioms, not its epsilon.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the kernel disagreement between readings is structurally located.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(substance_control_authority__legalization_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(subs_tr_t0, substance_control_authority__legalization_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(subs_tr_t6, substance_control_authority__legalization_reading, theater_ratio, 6, 0.24).
narrative_ontology:measurement(subs_tr_t12, substance_control_authority__legalization_reading, theater_ratio, 12, 0.28).
narrative_ontology:measurement(subs_tr_t18, substance_control_authority__legalization_reading, theater_ratio, 18, 0.31).
narrative_ontology:measurement(subs_tr_t24, substance_control_authority__legalization_reading, theater_ratio, 24, 0.35).
narrative_ontology:measurement(subs_tr_t30, substance_control_authority__legalization_reading, theater_ratio, 30, 0.38).

% Extraction over time
narrative_ontology:measurement(subs_be_t0, substance_control_authority__legalization_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(subs_be_t6, substance_control_authority__legalization_reading, base_extractiveness, 6, 0.44).
narrative_ontology:measurement(subs_be_t12, substance_control_authority__legalization_reading, base_extractiveness, 12, 0.47).
narrative_ontology:measurement(subs_be_t18, substance_control_authority__legalization_reading, base_extractiveness, 18, 0.5).
narrative_ontology:measurement(subs_be_t24, substance_control_authority__legalization_reading, base_extractiveness, 24, 0.53).
narrative_ontology:measurement(subs_be_t30, substance_control_authority__legalization_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(subs_su_t0, substance_control_authority__legalization_reading, suppression_requirement, 0, 0.26).
narrative_ontology:measurement(subs_su_t6, substance_control_authority__legalization_reading, suppression_requirement, 6, 0.3).
narrative_ontology:measurement(subs_su_t12, substance_control_authority__legalization_reading, suppression_requirement, 12, 0.33).
narrative_ontology:measurement(subs_su_t18, substance_control_authority__legalization_reading, suppression_requirement, 18, 0.36).
narrative_ontology:measurement(subs_su_t24, substance_control_authority__legalization_reading, suppression_requirement, 24, 0.39).
narrative_ontology:measurement(subs_su_t30, substance_control_authority__legalization_reading, suppression_requirement, 30, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(substance_control_authority__legalization_reading, resource_allocation).
narrative_ontology:affects_constraint(substance_control_authority__legalization_reading, substance_control_authority__prohibition_reading).
narrative_ontology:affects_constraint(substance_control_authority__legalization_reading, substance_control_authority__harm_reduction_reading).

% DUAL FORMULATION NOTE:
% The three readings of the substance_control_authority kernel form a constraint family: same kernel, different beneficiary/victim structures and different epsilon. Legalization and prohibition are the poles; harm reduction sits between them, accepting use without building commercial markets. Each is classified as its own reading (epsilon-invariance), never averaged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

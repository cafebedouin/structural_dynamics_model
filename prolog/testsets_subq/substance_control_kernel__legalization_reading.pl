% ============================================================================
% CONSTRAINT STORY: substance_control_kernel__legalization_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_substance_control_kernel__legalization_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: substance_control_kernel__legalization_reading
 *   human_readable: Legalized, Taxed, and Licensed Substance Market with Externality-Based State Intervention
 *   domain: public_health/criminal_justice/political_economy
 *
 * SUMMARY:
 *   This story models the legalization reading of the substance-control
 *   kernel: the position that substance use is an individual liberty
 *   interest, that the state may intervene only to prevent third-party harm,
 *   and that taxation is the appropriate instrument for capturing externality
 *   costs. The constraint it instantiates is the legalized, taxed, and
 *   licensed market regime, not the prohibitionist arrangement the reading
 *   opposes: this reading constitutes the regime as a coordination device
 *   (tested supply, courts instead of market violence, age control) with a
 *   fiscal apparatus attached. The expected structural delta relative to the
 *   sibling readings holds: users leave the victim set, third parties enter
 *   it via externalities, the legal industry becomes a beneficiary, the state
 *   becomes a revenue collector, and the illicit market persists in gray
 *   areas rather than collapsing. Claim and metrics are authored
 *   independently: the story claims tangled_rope (a genuine coordination
 *   function and asymmetric extraction in the same structure) while the
 *   metrics describe moderate extraction and moderate suppression rather than
 *   a pure snare, and the reading's own self-account would claim plain rope.
 *
 * KEY AGENTS:
 *   - state_tax_and_regulatory_authority: agenda setter and revenue collector (institutional/arbitrage) â sets rates and licenses, receives excise
 *   - licensed_substance_industry: primary beneficiary (organized/constrained) â license-protected margins
 *   - adult_consumers: beneficiary and payer (moderate/mobile) â legal access at taxed prices
 *   - dependent_heavy_users: primary payer (powerless/trapped) â regressive charge, residual enforcement
 *   - third_parties_exposed: payer (powerless/constrained) â residual externalities
 *   - illicit_market_participants: payer (powerless/constrained) â enforcement target
 *   - justice_involved_excluded: excluded seat (powerless/trapped) â barred by prior convictions
 *   - treatment_and_recovery_providers: beneficiary (organized/constrained) â receipt-funded services
 *   - public_health_and_addiction_researchers: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(substance_control_kernel__legalization_reading, 0.55).
domain_priors:suppression_score(substance_control_kernel__legalization_reading, 0.45).
domain_priors:theater_ratio(substance_control_kernel__legalization_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(substance_control_kernel__legalization_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(substance_control_kernel__legalization_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(substance_control_kernel__legalization_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(substance_control_kernel__legalization_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(substance_control_kernel__legalization_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(substance_control_kernel__legalization_reading, tangled_rope).
narrative_ontology:human_readable(substance_control_kernel__legalization_reading, "Legalized, Taxed, and Licensed Substance Market with Externality-Based State Intervention").
narrative_ontology:topic_domain(substance_control_kernel__legalization_reading, "public_health/criminal_justice/political_economy").

domain_priors:requires_active_enforcement(substance_control_kernel__legalization_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(substance_control_kernel__legalization_reading, '55b9d6b5-cd1a-48ae-aa7a-43622245593a').
narrative_ontology:cs_kernel_codification('55b9d6b5-cd1a-48ae-aa7a-43622245593a', formalized).
narrative_ontology:cs_authority_grounding('55b9d6b5-cd1a-48ae-aa7a-43622245593a', practice).
narrative_ontology:cs_interpretation_layer_present('55b9d6b5-cd1a-48ae-aa7a-43622245593a').
narrative_ontology:cs_reading_relation('55b9d6b5-cd1a-48ae-aa7a-43622245593a', substance_control_kernel__prohibition_reading, forecloses).
narrative_ontology:cs_reading_relation('55b9d6b5-cd1a-48ae-aa7a-43622245593a', substance_control_kernel__harm_reduction_reading, influences).
narrative_ontology:cs_axiom('55b9d6b5-cd1a-48ae-aa7a-43622245593a', foundational, substance_use_is_a_liberty_interest_not_a_crime).
narrative_ontology:cs_axiom_status(substance_use_is_a_liberty_interest_not_a_crime, holdable).
narrative_ontology:cs_axiom_grounding('55b9d6b5-cd1a-48ae-aa7a-43622245593a', substance_use_is_a_liberty_interest_not_a_crime, deontological).
narrative_ontology:cs_axiom('55b9d6b5-cd1a-48ae-aa7a-43622245593a', foundational, state_intervention_limited_to_priced_third_party_harm).
narrative_ontology:cs_axiom_status(state_intervention_limited_to_priced_third_party_harm, holdable).
narrative_ontology:cs_axiom_grounding('55b9d6b5-cd1a-48ae-aa7a-43622245593a', state_intervention_limited_to_priced_third_party_harm, instrumental).
narrative_ontology:cs_axiom('55b9d6b5-cd1a-48ae-aa7a-43622245593a', secondary, legal_supply_automatically_displaces_illicit_supply).
narrative_ontology:cs_axiom_status(legal_supply_automatically_displaces_illicit_supply, overridden).
narrative_ontology:cs_axiom_grounding('55b9d6b5-cd1a-48ae-aa7a-43622245593a', legal_supply_automatically_displaces_illicit_supply, empirically_contingent).
narrative_ontology:cs_reference_frame('55b9d6b5-cd1a-48ae-aa7a-43622245593a', liberty_bounded_by_third_party_harm).
narrative_ontology:cs_drift_state('55b9d6b5-cd1a-48ae-aa7a-43622245593a', contemporary_taxed_market_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('55b9d6b5-cd1a-48ae-aa7a-43622245593a', '').
narrative_ontology:cs_kernel_id(substance_control_kernel__legalization_reading, substance_control_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(substance_control_kernel__legalization_reading, state_tax_and_regulatory_authority).
narrative_ontology:constraint_beneficiary(substance_control_kernel__legalization_reading, licensed_substance_industry).
narrative_ontology:constraint_beneficiary(substance_control_kernel__legalization_reading, adult_consumers).
narrative_ontology:constraint_beneficiary(substance_control_kernel__legalization_reading, treatment_and_recovery_providers).
narrative_ontology:constraint_victim(substance_control_kernel__legalization_reading, dependent_heavy_users).
narrative_ontology:constraint_victim(substance_control_kernel__legalization_reading, third_parties_exposed).
narrative_ontology:constraint_victim(substance_control_kernel__legalization_reading, illicit_market_participants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(substance_control_kernel__legalization_reading, adult_consumers).
narrative_ontology:constraint_vindicates(substance_control_kernel__legalization_reading, harm_principle).
narrative_ontology:constraint_vindicates(substance_control_kernel__legalization_reading, externality_pricing_model).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets excise and sales tax rates, license caps and fees, age limits, potency rules, where consumption is permitted, and the impairment thresholds that trigger driving penalties; directs enforcement against unlicensed sale and funds treatment out of the receipts. Its stated reason for the charge is that it prices the costs users impose on others, and it also depends on the receipts: the tax base grows with the market and budget commitments to treatment and administration are built on it. It can restructure the regime when revenue or industry stability is at stake.
narrative_ontology:constraint_stakeholder(substance_control_kernel__legalization_reading, state_tax_and_regulatory_authority, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(substance_control_kernel__legalization_reading, state_tax_and_regulatory_authority, beneficiary).

% Holds production, distribution, and retail licenses. Gets courts, banking access, marketing channels, and protection from untaxed competitors, and pays license fees and excise that it passes through into prices. Its position rests on continued licensing: a license is a scarce asset whose value depends on the regime's limits on entry. It lobbies against tax increases, potency caps, and new licenses because each reduces its margin.
narrative_ontology:constraint_stakeholder(substance_control_kernel__legalization_reading, licensed_substance_industry, beneficiary,
    organized, generational, constrained, national).

% Buys labeled, tested product without arrest risk for possession or use, and can choose products, brands, and jurisdictions. Pays excise-inclusive prices and follows age, place, and impairment rules; the same purchase is lawful at home and penalized behind the wheel or in a park. Can stop, substitute, or travel, which makes its position the most reversible in the story.
narrative_ontology:constraint_stakeholder(substance_control_kernel__legalization_reading, adult_consumers, beneficiary,
    moderate, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(substance_control_kernel__legalization_reading, adult_consumers, payer).

% Consumes most of the taxed volume, pays the charge on every purchase, and cannot easily cut consumption when the price rises. Is still subject to impaired-driving, public-consumption, and child-welfare enforcement, and often waits for treatment slots even where receipts fund them. Prior convictions, housing rules, and health costs cluster here more than in any other consumer group.
narrative_ontology:constraint_stakeholder(substance_control_kernel__legalization_reading, dependent_heavy_users, payer,
    powerless, biographical, trapped, national).

% Shares roads, households, and workplaces with users. Bears impaired-driving risk, secondhand smoke, and the household costs of someone else's dependence, while also receiving the protection the regime funds: patrols, age checks, treatment referrals. Has no seat where rates and licenses are set, and speaks mostly through advocacy, clinicians, and local ordinances.
narrative_ontology:constraint_stakeholder(substance_control_kernel__legalization_reading, third_parties_exposed, payer,
    powerless, biographical, constrained, local).

% Sells untaxed product, usually below licensed prices, and bears the enforcement the regime directs at them; a prior conviction often disqualifies them from the licenses that would let them join the legal market. Their share persists where taxes are high, licenses scarce, and enforcement uneven, so they compete with the same industry whose customers they share.
narrative_ontology:constraint_stakeholder(substance_control_kernel__legalization_reading, illicit_market_participants, payer,
    powerless, biographical, constrained, regional).

% Has a record from the era the regime now calls unjust, and is barred from licenses, industry jobs, and sometimes housing, while others buy legally. Would argue for expungement, record sealing, and equity licenses in the room where rates and caps are set, and is rarely in that room; the equity programs that exist are small and slow.
narrative_ontology:constraint_stakeholder(substance_control_kernel__legalization_reading, justice_involved_excluded, excluded,
    powerless, biographical, trapped, national).

% Delivers treatment and recovery services under contracts funded by the receipts. Its budget expands with the tax base and with enforcement referrals, which ties it to the regime's fiscal health even where it opposes the industry's growth. Competes for grants with other providers and answers to the same agencies it would criticize.
narrative_ontology:constraint_stakeholder(substance_control_kernel__legalization_reading, treatment_and_recovery_providers, beneficiary,
    organized, biographical, constrained, national).

% Measures consumption, dependence, youth initiation, and external costs, and tests whether the charge tracks them; testifies in legislatures and publishes. Part of its funding comes through the receipts it evaluates, which shapes which questions get studied and which do not.
narrative_ontology:constraint_stakeholder(substance_control_kernel__legalization_reading, public_health_and_addiction_researchers, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(substance_control_kernel__legalization_reading, state_tax_and_regulatory_authority).
narrative_ontology:fixing_cost_class(substance_control_kernel__legalization_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a legal, tested, age-controlled supply chain for psychoactive substances, with courts and contracts replacing private violence in the trade, standard potency and labeling, and a fiscal charge on consumption that funds treatment and enforcement. The state's claimed function is to price the externalities users impose on third parties and to protect non-users from impaired driving, secondhand exposure, and household harm.
% TRANSFER_FUNCTION: Moves money from consumers (concentrated on heavy users) to the treasury as excise and sales tax and to licensed firms as price and license-protected margin; moves enforcement risk onto unlicensed sellers; moves part of the revenue back out as treatment funding and administrative salaries.
% ABSENT_VOICES: People with prior drug convictions are largely absent from the licensing and rate-setting conversation and are often barred from the legal industry; unlicensed sellers cannot speak without self-incrimination; minors exposed to adult use in households have no formal seat; heavy dependent users are spoken for by industry, public health, and the state but seldom present themselves. Their absence is why the regime's apparent unanimity about its public-health framing should be read with care.
% DISAPPEARANCE_RATIONALE: If the taxed, licensed regime vanished overnight, the legal supply chain and its testing would disappear, the illicit market would absorb demand within weeks, excise revenue and the treatment funding it supports would vanish, licensed firms would collapse, and enforcement would revert to criminalization of users. Third-party protection such as impairment enforcement and age limits would have to be rebuilt under a different arrangement.
% FOUNDING_PROBLEM: Twentieth-century prohibition-and-drug-war enforcement criminalized users without suppressing supply: it produced unregulated potency, violence around illicit markets, mass incarceration, and no measurable reduction in use, while claiming to protect the public from substance harm.
% FOUNDING_PROBLEM_CORROBORATION: Criminological and public-health research outside the benefiting industry attests the criminalization harms (incarceration rates, market violence data, potency variability in illicit supply), and treasury and industry data attest that the fiscal function has become central. Prohibitionists and some clinicians attest that the original problem was substance harm itself and is unsolved, citing dependence, youth initiation, and impaired-driving data. Legalization's own proponents concede illicit-market and equity failures, which weakens any claim that the founding problem is fully dead.
narrative_ontology:disappearance_verdict(substance_control_kernel__legalization_reading, world_rearranges).
narrative_ontology:founding_problem_status(substance_control_kernel__legalization_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(substance_control_kernel__legalization_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(substance_control_kernel__legalization_reading, 'none', 1).
narrative_ontology:epsilon_provenance(substance_control_kernel__legalization_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(substance_control_kernel__legalization_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(substance_control_kernel__legalization_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(substance_control_kernel__legalization_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are judgments about the legalized-taxed regime, not about prohibition. Extractiveness 0.55: the tax wedge, license-protected margins, and enforcement burden are substantial, but the consumer still receives a real service (tested supply, courts, no arrest). Suppression 0.45: the coercive apparatus is smaller than prohibition's but still includes imprisonment for unlicensed sale, driving penalties, and child-welfare intervention. Theater 0.40: the public-health rationale is genuine but increasingly serves revenue and industry stability, with small equity programs standing in for redistribution. Accessibility collapse 0.40: home cultivation, gray markets, other jurisdictions, and other substances remain available. Resistance 0.50: the illicit market, industry lobbyists, tax opponents, and local-option bans all push back. The measurement series share one grid (0,5,10,15,20,25,30) so every metric is authored at every point: extractiveness rises as taxes and license values accumulate, theater rises as the fiscal rationale displaces the harm rationale, and suppression declines as enforcement shifts from users to sellers and normalizes. Each series' final value equals its base property. Receipt surface: the treasury is named as gain_flow because the excise is demonstrably captured there (the industry captures license rents separately), and fixing_cost is prohibitive because whoever could remove the regime would lose revenue and supply coordination at once, while the payers cannot remove it at all.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter and industry seats the regime is working coordination: safe supply, tax revenue, fewer arrests. From the dependent-user and illicit-seller seats the same structure is a price and a police apparatus. From the third-party seat it is partial protection with residual harm, and from the excluded seat it is a benefit distributed to everyone but the people criminalized to build it. The engine computes these divergences from the structural data; the authored claim does not decide them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (industry, treasury, adult consumers, treatment providers) sit toward the beneficiary end, d low; victims (dependent heavy users, third parties, illicit sellers) sit toward the target end, d high, amplified by trapped or constrained exit. Adult consumers are declared beneficiaries but pay the charge, so their seat should land near symmetric. No explicit directionality overrides are declared: the beneficiary/victim declarations plus exit options already distinguish the seats, and an override would only restate them.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading's founding problem (criminalization without supply suppression) is contested rather than dead: arrests for use have fallen, but the illicit market persists and prior convictions keep excluding the people most harmed. The classification does not collapse the regime into a snare, because the legal supply chain performs a real coordination function that would have to be replaced if it disappeared; nor into a rope, because the treasury and the licensed industry collect from the structure while dependent users and third parties pay. Whether the harm-principle mandate has been outlived by the revenue mandate is exactly the contested question, so no mandatrophy resolution is asserted: the (founding_problem_status=contested, disappearance_verdict=world_rearranges) pair is authored deliberately so the mismatch consumer does not fire a capture flag on a contested case.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_structure,
    'This story instantiates one reading (legalization_reading) of the substance_control_kernel; what would the sibling readings (prohibition_reading, harm_reduction_reading) change structurally if substituted?',
    'Compare the three readings'' constraint stories side by side: they differ in who occupies the victim set (users vs. third parties vs. the user''s health condition), in the beneficiary set (legal industry and treasury vs. enforcement apparatus vs. clinical system), and in authority grounding (liberty vs. moral order vs. clinical expertise).',
    'Substituting the prohibition reading would move users from beneficiary to victim seats and make the enforcement apparatus the beneficiary; substituting harm reduction would move the primary seat from the fiscal regulator to the clinical system.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_committer_structure, conceptual, 'Committer structure: this is the legalization reading of the substance control kernel.').

omega_variable(
    dependent_user_victim_status,
    'Is a heavy dependent user a voluntary consumer paying an externality price, or a victim of the fiscal regime that taxes their dependence?',
    'Incidence analysis of excise by consumption level combined with treatment-access data: if dependent users pay a disproportionate share while treatment remains scarce, the payer framing dominates; if receipts fund accessible treatment, the consumer framing holds better.',
    'If victim, the reading''s claim that users exit the victim set holds only for non-dependent users, and the powerless seats move further toward the target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(dependent_user_victim_status, conceptual, 'Whether dependent users are consumers or victims under the legalization reading.').

omega_variable(
    externality_pricing_completeness,
    'Do excise rates actually track external costs (impaired driving, secondhand exposure, household harm, healthcare), or does revenue drive the rate?',
    'Compare cost-of-illness and externality estimates to effective tax rates across jurisdictions, and examine whether rates rise when revenue is needed or when external-cost estimates change.',
    'If rates decouple from external cost, the harm-principle justification is a cover for revenue collection and the extraction component grows; if they track, the coordination half dominates.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(externality_pricing_completeness, empirical, 'Whether taxation prices externalities or maximizes revenue.').

omega_variable(
    illicit_market_persistence,
    'Does legal supply displace the illicit market, or does the untaxed market persist and expand with each tax increase?',
    'Track the illicit share of consumption across jurisdictions as a function of tax rate, license density, and enforcement intensity.',
    'Persistent illicit supply means the regime''s suppression continues to fall on unlicensed sellers (a powerless payer seat) and that the promised coordination is partial.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(illicit_market_persistence, empirical, 'Whether legalization actually displaces the black market.').

omega_variable(
    authority_grounding_underdetermination,
    'Is the regime''s authority grounded in administrative practice, or in the fiscal collection that practice sustains?',
    'Examine whether regulatory decisions track external-cost evidence or revenue and industry stability when the two conflict.',
    'If collection dominates, cs_structure.authority_grounding should be ''extraction'' and the reading''s harm-principle self-account is partly ideological; if practice dominates, the administrative interpretation layer is the operative authority.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authority_grounding_underdetermination, conceptual, 'Framing under-determination between practice and extraction as the authority grounding.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(substance_control_kernel__legalization_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(subs_tr_t0, substance_control_kernel__legalization_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement_basis(subs_tr_t0, observed).
narrative_ontology:measurement(subs_tr_t5, substance_control_kernel__legalization_reading, theater_ratio, 5, 0.24).
narrative_ontology:measurement_basis(subs_tr_t5, observed).
narrative_ontology:measurement(subs_tr_t10, substance_control_kernel__legalization_reading, theater_ratio, 10, 0.28).
narrative_ontology:measurement_basis(subs_tr_t10, observed).
narrative_ontology:measurement(subs_tr_t15, substance_control_kernel__legalization_reading, theater_ratio, 15, 0.32).
narrative_ontology:measurement_basis(subs_tr_t15, observed).
narrative_ontology:measurement(subs_tr_t20, substance_control_kernel__legalization_reading, theater_ratio, 20, 0.35).
narrative_ontology:measurement_basis(subs_tr_t20, projected).
narrative_ontology:measurement(subs_tr_t25, substance_control_kernel__legalization_reading, theater_ratio, 25, 0.38).
narrative_ontology:measurement_basis(subs_tr_t25, projected).
narrative_ontology:measurement(subs_tr_t30, substance_control_kernel__legalization_reading, theater_ratio, 30, 0.4).
narrative_ontology:measurement_basis(subs_tr_t30, projected).

% Extraction over time
narrative_ontology:measurement(subs_be_t0, substance_control_kernel__legalization_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement_basis(subs_be_t0, observed).
narrative_ontology:measurement(subs_be_t5, substance_control_kernel__legalization_reading, base_extractiveness, 5, 0.36).
narrative_ontology:measurement_basis(subs_be_t5, observed).
narrative_ontology:measurement(subs_be_t10, substance_control_kernel__legalization_reading, base_extractiveness, 10, 0.42).
narrative_ontology:measurement_basis(subs_be_t10, observed).
narrative_ontology:measurement(subs_be_t15, substance_control_kernel__legalization_reading, base_extractiveness, 15, 0.47).
narrative_ontology:measurement_basis(subs_be_t15, observed).
narrative_ontology:measurement(subs_be_t20, substance_control_kernel__legalization_reading, base_extractiveness, 20, 0.5).
narrative_ontology:measurement_basis(subs_be_t20, projected).
narrative_ontology:measurement(subs_be_t25, substance_control_kernel__legalization_reading, base_extractiveness, 25, 0.53).
narrative_ontology:measurement_basis(subs_be_t25, projected).
narrative_ontology:measurement(subs_be_t30, substance_control_kernel__legalization_reading, base_extractiveness, 30, 0.55).
narrative_ontology:measurement_basis(subs_be_t30, projected).

% Suppression requirement over time
narrative_ontology:measurement(subs_su_t0, substance_control_kernel__legalization_reading, suppression_requirement, 0, 0.6).
narrative_ontology:measurement_basis(subs_su_t0, observed).
narrative_ontology:measurement(subs_su_t5, substance_control_kernel__legalization_reading, suppression_requirement, 5, 0.57).
narrative_ontology:measurement_basis(subs_su_t5, observed).
narrative_ontology:measurement(subs_su_t10, substance_control_kernel__legalization_reading, suppression_requirement, 10, 0.54).
narrative_ontology:measurement_basis(subs_su_t10, observed).
narrative_ontology:measurement(subs_su_t15, substance_control_kernel__legalization_reading, suppression_requirement, 15, 0.51).
narrative_ontology:measurement_basis(subs_su_t15, observed).
narrative_ontology:measurement(subs_su_t20, substance_control_kernel__legalization_reading, suppression_requirement, 20, 0.49).
narrative_ontology:measurement_basis(subs_su_t20, projected).
narrative_ontology:measurement(subs_su_t25, substance_control_kernel__legalization_reading, suppression_requirement, 25, 0.47).
narrative_ontology:measurement_basis(subs_su_t25, projected).
narrative_ontology:measurement(subs_su_t30, substance_control_kernel__legalization_reading, suppression_requirement, 30, 0.45).
narrative_ontology:measurement_basis(subs_su_t30, projected).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(substance_control_kernel__legalization_reading, resource_allocation).
narrative_ontology:affects_constraint(substance_control_kernel__legalization_reading, substance_control_kernel__prohibition_reading).
narrative_ontology:affects_constraint(substance_control_kernel__legalization_reading, substance_control_kernel__harm_reduction_reading).

% DUAL FORMULATION NOTE:
% This constraint is one member of the substance_control_kernel family. The prohibition and harm-reduction readings instantiate structurally different constraints from the same kernel; they are linked here rather than merged because their epsilon values, victim sets, and beneficiary sets differ by construction (epsilon-invariance).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

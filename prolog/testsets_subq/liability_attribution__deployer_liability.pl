% ============================================================================
% CONSTRAINT STORY: liability_attribution__deployer_liability
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_liability_attribution__deployer_liability, []).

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
 *   constraint_id: liability_attribution__deployer_liability
 *   human_readable: Deployer-Primary Liability Attribution for AI Systems
 *   domain: technology_governance/legal/regulatory
 *
 * SUMMARY:
 *   This constraint is the attribution rule that assigns primary liability
 *   for AI-related harm to the deployer - the organization that chooses to
 *   put a system into service, controls the deployment context, and holds
 *   decision authority over whether and how it operates. It is administered
 *   through statutory duties, insurance underwriting, and ordinary tort
 *   adjudication, and it is grounded in the claim that liability should
 *   follow control because control is where the information and the power to
 *   prevent harm sit. The coordination function is real: injured parties get
 *   a reachable, insured, jurisdictionally present defendant, and the cost of
 *   the deployment decision lands on the party that makes it. The structural
 *   asymmetry is equally real: the party that builds the model is discharged
 *   by disclosure, so upstream opacity becomes downstream diligence burden,
 *   and the deployer answers for behavior it did not design and cannot
 *   inspect.
 *
 * KEY AGENTS:
 *   - deployers: primary liability bearer (organized/constrained) - pays diligence, insurance, and damages
 *   - under_resourced_deployers: secondary liability bearer (moderate/trapped) - same exposure, no leverage
 *   - foundation_model_providers: upstream beneficiary (powerful/mobile) - collects license revenue, shielded from downstream harm
 *   - injured_third_parties: intended beneficiary and residual bearer (powerless/trapped) - gains a defendant, keeps the injury
 *   - ai_liability_insurers: beneficiary and de facto standard-setter (organized/mobile)
 *   - market_surveillance_authorities: administrator (institutional/analytical)
 *   - future_harm_cohorts: excluded (powerless/trapped) - represented by argument only
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(liability_attribution__deployer_liability, 0.62).
domain_priors:suppression_score(liability_attribution__deployer_liability, 0.45).
domain_priors:theater_ratio(liability_attribution__deployer_liability, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(liability_attribution__deployer_liability, extractiveness, 0.62).
narrative_ontology:constraint_metric(liability_attribution__deployer_liability, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(liability_attribution__deployer_liability, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(liability_attribution__deployer_liability, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(liability_attribution__deployer_liability, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(liability_attribution__deployer_liability, tangled_rope).
narrative_ontology:human_readable(liability_attribution__deployer_liability, "Deployer-Primary Liability Attribution for AI Systems").
narrative_ontology:topic_domain(liability_attribution__deployer_liability, "technology_governance/legal/regulatory").

domain_priors:requires_active_enforcement(liability_attribution__deployer_liability).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(liability_attribution__deployer_liability, 'b36a2091-3867-4d58-b6cd-dc56a1a3fc55').
narrative_ontology:cs_kernel_codification('b36a2091-3867-4d58-b6cd-dc56a1a3fc55', formalized).
narrative_ontology:cs_authority_grounding('b36a2091-3867-4d58-b6cd-dc56a1a3fc55', practice).
narrative_ontology:cs_interpretation_layer_present('b36a2091-3867-4d58-b6cd-dc56a1a3fc55').
narrative_ontology:cs_reading_relation('b36a2091-3867-4d58-b6cd-dc56a1a3fc55', liability_attribution__developer_liability, influences).
narrative_ontology:cs_reading_relation('b36a2091-3867-4d58-b6cd-dc56a1a3fc55', liability_attribution__shared_liability, coexists_with).
narrative_ontology:cs_axiom('b36a2091-3867-4d58-b6cd-dc56a1a3fc55', foundational, deployment_control_grounds_primary_liability).
narrative_ontology:cs_axiom_status(deployment_control_grounds_primary_liability, holdable).
narrative_ontology:cs_axiom_grounding('b36a2091-3867-4d58-b6cd-dc56a1a3fc55', deployment_control_grounds_primary_liability, instrumental).
narrative_ontology:cs_axiom('b36a2091-3867-4d58-b6cd-dc56a1a3fc55', foundational, provider_disclosure_discharges_upstream_duty).
narrative_ontology:cs_axiom_status(provider_disclosure_discharges_upstream_duty, holdable).
narrative_ontology:cs_axiom_grounding('b36a2091-3867-4d58-b6cd-dc56a1a3fc55', provider_disclosure_discharges_upstream_duty, conventional).
narrative_ontology:cs_reference_frame('b36a2091-3867-4d58-b6cd-dc56a1a3fc55', deployment_control_attribution).
narrative_ontology:cs_drift_state('b36a2091-3867-4d58-b6cd-dc56a1a3fc55', contemporary_frontier_model_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('b36a2091-3867-4d58-b6cd-dc56a1a3fc55', '').
narrative_ontology:cs_kernel_id(liability_attribution__deployer_liability, liability_attribution).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(liability_attribution__deployer_liability, foundation_model_providers).
narrative_ontology:constraint_beneficiary(liability_attribution__deployer_liability, injured_third_parties).
narrative_ontology:constraint_beneficiary(liability_attribution__deployer_liability, ai_liability_insurers).
narrative_ontology:constraint_victim(liability_attribution__deployer_liability, deployers).
narrative_ontology:constraint_victim(liability_attribution__deployer_liability, under_resourced_deployers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(liability_attribution__deployer_liability, injured_third_parties).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Organizations that put AI systems into service in their own operations or products - hospitals, banks, employers, agencies. Under this attribution rule they answer first for harm the system causes: they carry the insurance, run the diligence, produce the documentation, and negotiate the indemnities, even though the model's behavior is set upstream. They can exit only by not deploying, and not deploying is increasingly not a competitive option.
narrative_ontology:constraint_stakeholder(liability_attribution__deployer_liability, deployers, payer,
    organized, biographical, constrained, national).

% Small firms, public hospitals, and municipal agencies deploying off-the-shelf systems. They hold the same liability as large deployers with none of the leverage: no in-house model evaluation, no ability to negotiate indemnity caps, no self-insurance. For them the diligence obligation is mostly a documentation cost, and a single incident can end the organization.
narrative_ontology:constraint_stakeholder(liability_attribution__deployer_liability, under_resourced_deployers, payer,
    moderate, biographical, trapped, local).

% Developers and licensors of the underlying models. They ship capability under terms that disclaim downstream use, satisfy their obligations through documentation and disclosure, and keep license revenue regardless of what happens at deployment. Harm that surfaces in a deployment is answered there, not here. They can move model releases, staff, and revenue across jurisdictions.
narrative_ontology:constraint_stakeholder(liability_attribution__deployer_liability, foundation_model_providers, beneficiary,
    powerful, generational, mobile, global).

% People harmed by automated decisions - denied care, mis-scored credit, wrongful termination, unsafe recommendations. The rule gives them a defendant that holds the deployment records and sits in their jurisdiction, which is more than they had before. They still carry the injury itself, the burden of proving what an opaque system did, and years of litigation. They cannot exit the system that decided about them.
narrative_ontology:constraint_stakeholder(liability_attribution__deployer_liability, injured_third_parties, beneficiary,
    powerless, biographical, trapped, local).
narrative_ontology:stakeholder_secondary_role(liability_attribution__deployer_liability, injured_third_parties, payer).

% Underwriters who price deployment risk and, in doing so, set the de facto standard of care: audits, documentation, and exclusions a deployer must accept to be covered at all. They collect premiums from the liability-bearing seat, can withdraw from a line of business, and often move faster than the statutory rule. What diligence means in practice is frequently what underwriting says it means.
narrative_ontology:constraint_stakeholder(liability_attribution__deployer_liability, ai_liability_insurers, beneficiary,
    organized, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(liability_attribution__deployer_liability, ai_liability_insurers, agenda_setter).

% Regulators who administer the attribution rule: they request documentation, investigate incidents, and penalize the deployer. Their mandate is written around the deployer as the addressable party, and their capacity is small relative to the number of deployed systems. They take no share of the gains and cannot exit the regime they enforce.
narrative_ontology:constraint_stakeholder(liability_attribution__deployer_liability, market_surveillance_authorities, agenda_setter,
    institutional, generational, analytical, national).

% People who will be harmed after the current round of contracts, insurance terms, and liability caps has settled. They have no standing in the negotiations that fix the standard of care, no seat at the audits, and no claim on parties whose exposure was already priced in. Their interests are represented only by argument, never by a party that bears their cost.
narrative_ontology:constraint_stakeholder(liability_attribution__deployer_liability, future_harm_cohorts, excluded,
    powerless, generational, trapped, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(liability_attribution__deployer_liability, foundation_model_providers).
narrative_ontology:fixing_cost_class(liability_attribution__deployer_liability, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates the cost of AI-related harm to the party that chose the deployment context, holds the operational records, and can change the use - so that injured parties have a reachable defendant and the decision to deploy is made by someone who bears its downside.
% TRANSFER_FUNCTION: Moves the cost of harm and of risk management (insurance premiums, audits, documentation, indemnities) from upstream model providers and from injured third parties onto deployers; deployers recover part of it through prices and part through contractual indemnity, which upstream caps in practice.
% ABSENT_VOICES: Future harm cohorts, people in jurisdictions with no such regime, and the upstream engineering staff who know a model's failure modes but hold no liability seat: they would argue that the standard of care is being written by insurers and by the deployer's ability to pay rather than by what the system does. They are absent from the audits and from the contract table.
% DISAPPEARANCE_RATIONALE: If the deployer-primary rule vanished overnight, deployment contracts, insurance lines, audit markets, and regulator mandates would all reprice within a year: upstream providers would become the default defendant and would restructure licenses and indemnities in response, deployers would deploy more and document less, and injured parties would face a distant and far better lawyered counterparty. The arrangements built on this attribution - underwriting, diligence, market surveillance - exist because it is there.
% FOUNDING_PROBLEM: Automated systems caused harms that no legal seat clearly owned: the injured person could not prove a defect inside a black box, the developer was remote and contractually insulated, and the operator of the system was the only party with records and with presence in the victim's jurisdiction.
% FOUNDING_PROBLEM_CORROBORATION: Attested outside the benefiting parties by deployer industry associations, market surveillance authorities' enforcement records, and academic liability scholars, who all agree the accountability gap for opaque systems persists. No upstream provider attests that the problem is solved - providers attest that it is solved downstream, which is the contested claim itself.
narrative_ontology:disappearance_verdict(liability_attribution__deployer_liability, world_rearranges).
narrative_ontology:founding_problem_status(liability_attribution__deployer_liability, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(liability_attribution__deployer_liability, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(liability_attribution__deployer_liability, 'none', 1).
narrative_ontology:epsilon_provenance(liability_attribution__deployer_liability, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(liability_attribution__deployer_liability_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(liability_attribution__deployer_liability, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(liability_attribution__deployer_liability_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.62 because the liability seat is separated from the capability seat: the deployer answers for behavior it did not design while the provider's duty is discharged by documentation. Suppression is 0.45 - not the coercion of a classic snare, but real: a deployer cannot exit the regime while competing, since insurance and procurement require compliance, and the standard is set by authorities and underwriters it does not control. Theater is 0.55: most diligence output is documentation that cannot penetrate model opacity, produced because the regime asks for it rather than because it changes behavior. Accessibility collapse is 0.40 - the upstream seat is contested and several attributions remain live, so alternatives have not closed. Resistance is 0.55: deployer associations, insurers, and some regulators contest the allocation while the injured-party bar pushes the other way. The interval spans twelve years ending in the enforcement era; every metric is authored on the single shared grid (0, 2, 4, 6, 8, 10, 12), with post-eight points marked projected, and the terminal values equal the base_properties scalars. Claim and metrics are independent: the claim is tangled_rope because a genuine coordination function is present, and the metrics describe how much extraction rides on it - neither was tuned to the other.
 *
 * PERSPECTIVAL GAP:
 *   From the deployer seat the rule is an unfunded mandate: it must exercise diligence over an artifact whose behavior is set elsewhere, and is then first in line for the cost. From the provider seat the same rule is a correct allocation to the party that chose the use context and captures its commercial benefit. From the injured party seat it is an improvement in reachability and a disappointment in depth: the defendant holds the records but not the model. From the regulator seat it is the only administrable handle - a system has no address, a deployer does. From the insurer seat it is a priceable risk with a documentation trail. The engine computes these seats separately from declared power and exit options; the divergence is expected, not noise.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary/victim declarations drive the derivation. deployers and under_resourced_deployers are declared victims: they bear the transfer with constrained or trapped exit, so they sit at the target end - the smaller deployers nearer full target because trapped. foundation_model_providers are declared beneficiaries: they collect license revenue, are shielded from downstream harm, and their mobile exit keeps them near the beneficiary end. injured_third_parties are declared beneficiaries of the rule, but trapped exit and residual injury push them toward symmetric. ai_liability_insurers are beneficiaries that also set standards, so they sit below the target line without reaching the beneficiary extreme. No explicit override is authored: the per-atom override surface cannot separate two agents that share a power atom, and the declarations plus exit options already distinguish these seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate is 'liability follows control'. It was formed when the party deploying a system was also the party integrating and understanding it, so control implied oversight. With foundation models the remaining control is over use, not over behavior: the deployer can choose where and whether to deploy, and cannot inspect what it deploys. The oversight half of the mandate has atrophied; the administrative half - someone reachable must answer - has not. That is why the story is neither pure coordination nor pure extraction: the reachability function is genuine and would be missed, and the risk transfer to the deployer is genuine and is captured upstream. The receipt surface records that the gains accrue to foundation_model_providers and that fixing the attribution is prohibitive - it requires coordinated statutory change across jurisdictions against incumbents comfortable with the present allocation. The classification blocks two mislabels: reading the rule as a pure snare would ignore the real coordination it performs for injured parties; reading it as a pure rope would ignore that the upstream seat is shielded by contract rather than by structure.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_locus,
    'Where is the disagreement among the liability_attribution readings located - in the seat that bears primary liability, or in which party holds the information needed to discharge it?',
    'Structural comparison of the readings'' declared beneficiary/victim sets and exit options: if the readings assign the same informational position to different seats they genuinely compete; if they assign different informational positions they answer different questions and the kernel decomposes.',
    'If the disagreement is informational rather than about the liability seat, this story''s epsilon is not comparable with the siblings'' and the family should be read as separate constraints linked by network edges.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_locus, conceptual, 'Whether the kernel readings contest the liability seat or the holding of information.').

omega_variable(
    sibling_developer_liability_delta,
    'What would the developer_liability reading change structurally if it were adopted instead?',
    'Re-author the stakeholder directions with the upstream provider as primary target: provider directionality rises toward the target end, deployer directionality falls toward beneficiary, and the injured party''s defendant becomes remote but deep-pocketed.',
    'Adoption would raise the upstream seat''s effective extraction and lower the deployer''s; the injured party''s recovery shifts from a nearby insured party to a distant, well-resourced one.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sibling_developer_liability_delta, conceptual, 'Structural delta if primary liability moved to developers.').

omega_variable(
    sibling_shared_liability_delta,
    'What would the shared_liability reading change structurally if it were adopted instead?',
    'Apportionment by causal contribution and control would give every value-chain seat a non-zero directionality; compare the resulting per-seat classification with this story''s concentrated one.',
    'If the deployer''s control is nominal, apportionment computes as the more accurate structure and this reading''s concentration looks like risk transfer; if control is real, concentration is the correct incentive design.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sibling_shared_liability_delta, conceptual, 'Structural delta if liability were apportioned along the value chain.').

omega_variable(
    control_comprehension_gap,
    'Does the deployer actually hold the comprehension needed to exercise the control that justifies its primary liability?',
    'Audit data on whether deployer diligence changes system behavior - red-team findings acted on, deployment decisions reversed, incidents prevented - versus documentation produced and filed.',
    'If comprehension is absent, the diligence obligation is theater, extractiveness rises toward the snare range, and the attribution is a risk transfer rather than an incentive alignment.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(control_comprehension_gap, empirical, 'Whether deployment control includes understanding of the system.').

omega_variable(
    provider_shield_justification,
    'Is the upstream shield a correct allocation (providers cannot foresee deployment contexts) or a contractual achievement (providers can price indemnities and dictate terms)?',
    'Compare provider indemnity practice across jurisdictions and contract types: if shields vary with bargaining power rather than with foreseeability, they are contractual rather than structural.',
    'If contractual, the beneficiary seat is a capture seat and the coordination function is smaller than the extraction; if structural, the shield is part of the coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(provider_shield_justification, empirical, 'Whether the provider shield reflects structure or contract power.').

omega_variable(
    insurer_as_private_regulator,
    'Do insurer underwriting standards, rather than the statutory rule, become the operative standard of care?',
    'Compare underwriting questionnaires and exclusions with statutory deployer duties over the interval; where insurance demands more than the statute, the private standard governs practice.',
    'If insurers govern, the theater ratio is higher than it appears (the public rule is performed while the private rule operates) and authority is better read as practice-grounded than as statutory allocation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(insurer_as_private_regulator, empirical, 'Whether the de facto liability standard is set by underwriters.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(liability_attribution__deployer_liability, 0, 12).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(liability_attribution_deployer_tr_t0, liability_attribution__deployer_liability, theater_ratio, 0, 0.14).
narrative_ontology:measurement_basis(liability_attribution_deployer_tr_t0, observed).
narrative_ontology:measurement(liability_attribution_deployer_tr_t2, liability_attribution__deployer_liability, theater_ratio, 2, 0.2).
narrative_ontology:measurement_basis(liability_attribution_deployer_tr_t2, observed).
narrative_ontology:measurement(liability_attribution_deployer_tr_t4, liability_attribution__deployer_liability, theater_ratio, 4, 0.27).
narrative_ontology:measurement_basis(liability_attribution_deployer_tr_t4, observed).
narrative_ontology:measurement(liability_attribution_deployer_tr_t6, liability_attribution__deployer_liability, theater_ratio, 6, 0.35).
narrative_ontology:measurement_basis(liability_attribution_deployer_tr_t6, observed).
narrative_ontology:measurement(liability_attribution_deployer_tr_t8, liability_attribution__deployer_liability, theater_ratio, 8, 0.43).
narrative_ontology:measurement_basis(liability_attribution_deployer_tr_t8, observed).
narrative_ontology:measurement(liability_attribution_deployer_tr_t10, liability_attribution__deployer_liability, theater_ratio, 10, 0.5).
narrative_ontology:measurement_basis(liability_attribution_deployer_tr_t10, projected).
narrative_ontology:measurement(liability_attribution_deployer_tr_t12, liability_attribution__deployer_liability, theater_ratio, 12, 0.55).
narrative_ontology:measurement_basis(liability_attribution_deployer_tr_t12, projected).

% Extraction over time
narrative_ontology:measurement(liability_attribution_deployer_be_t0, liability_attribution__deployer_liability, base_extractiveness, 0, 0.34).
narrative_ontology:measurement_basis(liability_attribution_deployer_be_t0, observed).
narrative_ontology:measurement(liability_attribution_deployer_be_t2, liability_attribution__deployer_liability, base_extractiveness, 2, 0.41).
narrative_ontology:measurement_basis(liability_attribution_deployer_be_t2, observed).
narrative_ontology:measurement(liability_attribution_deployer_be_t4, liability_attribution__deployer_liability, base_extractiveness, 4, 0.47).
narrative_ontology:measurement_basis(liability_attribution_deployer_be_t4, observed).
narrative_ontology:measurement(liability_attribution_deployer_be_t6, liability_attribution__deployer_liability, base_extractiveness, 6, 0.53).
narrative_ontology:measurement_basis(liability_attribution_deployer_be_t6, observed).
narrative_ontology:measurement(liability_attribution_deployer_be_t8, liability_attribution__deployer_liability, base_extractiveness, 8, 0.57).
narrative_ontology:measurement_basis(liability_attribution_deployer_be_t8, observed).
narrative_ontology:measurement(liability_attribution_deployer_be_t10, liability_attribution__deployer_liability, base_extractiveness, 10, 0.6).
narrative_ontology:measurement_basis(liability_attribution_deployer_be_t10, projected).
narrative_ontology:measurement(liability_attribution_deployer_be_t12, liability_attribution__deployer_liability, base_extractiveness, 12, 0.62).
narrative_ontology:measurement_basis(liability_attribution_deployer_be_t12, projected).

% Suppression requirement over time
narrative_ontology:measurement(liability_attribution_deployer_su_t0, liability_attribution__deployer_liability, suppression_requirement, 0, 0.1).
narrative_ontology:measurement_basis(liability_attribution_deployer_su_t0, observed).
narrative_ontology:measurement(liability_attribution_deployer_su_t2, liability_attribution__deployer_liability, suppression_requirement, 2, 0.14).
narrative_ontology:measurement_basis(liability_attribution_deployer_su_t2, observed).
narrative_ontology:measurement(liability_attribution_deployer_su_t4, liability_attribution__deployer_liability, suppression_requirement, 4, 0.19).
narrative_ontology:measurement_basis(liability_attribution_deployer_su_t4, observed).
narrative_ontology:measurement(liability_attribution_deployer_su_t6, liability_attribution__deployer_liability, suppression_requirement, 6, 0.26).
narrative_ontology:measurement_basis(liability_attribution_deployer_su_t6, observed).
narrative_ontology:measurement(liability_attribution_deployer_su_t8, liability_attribution__deployer_liability, suppression_requirement, 8, 0.32).
narrative_ontology:measurement_basis(liability_attribution_deployer_su_t8, observed).
narrative_ontology:measurement(liability_attribution_deployer_su_t10, liability_attribution__deployer_liability, suppression_requirement, 10, 0.39).
narrative_ontology:measurement_basis(liability_attribution_deployer_su_t10, projected).
narrative_ontology:measurement(liability_attribution_deployer_su_t12, liability_attribution__deployer_liability, suppression_requirement, 12, 0.45).
narrative_ontology:measurement_basis(liability_attribution_deployer_su_t12, projected).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(liability_attribution__deployer_liability, enforcement_mechanism).
narrative_ontology:affects_constraint(liability_attribution__deployer_liability, liability_attribution__developer_liability).
narrative_ontology:affects_constraint(liability_attribution__deployer_liability, liability_attribution__shared_liability).

% DUAL FORMULATION NOTE:
% The liability_attribution kernel decomposes into three readings - deployer_liability (this file), developer_liability, and shared_liability - because the same label covers structurally distinct attribution rules with different epsilon values and different beneficiary/victim sets. Each story is authored independently over the arrangement it describes; cross-reading epsilon comparison requires re-reading each file, never averaging.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

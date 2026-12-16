% ============================================================================
% CONSTRAINT STORY: software_source_status__utilitarian_hybrid_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_software_source_status__utilitarian_hybrid_reading, []).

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
 *   constraint_id: software_source_status__utilitarian_hybrid_reading
 *   human_readable: Mixed Source-Availability Licensing Regime (Utilitarian Hybrid Reading)
 *   domain: software_engineering/political_economy/intellectual_property
 *
 * SUMMARY:
 *   Software licensing regimes determine whether source code is available or
 *   restricted, and the mixed regime of copyright, patent, contract, and
 *   standard-form licenses is the standing arrangement this story is about.
 *   This constraint is one reading of the software_source_status kernel: the
 *   utilitarian hybrid reading, which holds that licensing terms should be
 *   judged by aggregate welfare, that neither open nor proprietary form is
 *   categorically privileged, that infrastructure and interoperability needs
 *   favor open terms, that specialized tools with high development cost may
 *   justify proprietary terms, and that mixed ecosystems are acceptable where
 *   they outperform either pure model. The reading sees genuine coordination
 *   in the regime and also real asymmetric transfer: license and subscription
 *   rents flow to vendors whose customers face switching costs, and unpaid
 *   maintenance labor flows from individual maintainers to the organizations
 *   that depend on their code. The claimed type is tangled rope, and the
 *   metrics are authored independently of that claim. The interval spans
 *   thirty years from the consolidation of standard-form licenses to
 *   contemporary platform consolidation.
 *
 * KEY AGENTS:
 *   - proprietary_platform_vendors: beneficiary (institutional/arbitrage) - collect license and platform rents from locked-in users
 *   - cloud_service_providers: beneficiary (institutional/arbitrage) - earn the operating margin of open-source infrastructure without bearing proportional maintenance cost
 *   - locked_in_end_users: payer (organized/constrained) - bear subscription rents, data-format lock-in, and restricted modification
 *   - small_maintainers: payer (powerless/identity_locked) - bear uncompensated security and maintenance labor for critical libraries
 *   - downstream_software_firms: payer (moderate/constrained) - pay proprietary license costs and license-compliance overhead
 *   - open_source_foundations: agenda setter (institutional/mobile) - steward licenses and projects, funded substantially by the companies that earn most ecosystem value
 *   - legislatures_and_courts: agenda setter (institutional/mobile) - set copyright, patent, and antitrust parameters and adjudicate disputes
 *   - low_resource_users: excluded (powerless/trapped) - priced out of proprietary tools and unrepresented in license-policy debates
 *   - empirical_software_researchers: analytical observer (analytical/analytical) - measure welfare effects across licensing models
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(software_source_status__utilitarian_hybrid_reading, 0.52).
domain_priors:suppression_score(software_source_status__utilitarian_hybrid_reading, 0.58).
domain_priors:theater_ratio(software_source_status__utilitarian_hybrid_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(software_source_status__utilitarian_hybrid_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(software_source_status__utilitarian_hybrid_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(software_source_status__utilitarian_hybrid_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(software_source_status__utilitarian_hybrid_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(software_source_status__utilitarian_hybrid_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(software_source_status__utilitarian_hybrid_reading, tangled_rope).
narrative_ontology:human_readable(software_source_status__utilitarian_hybrid_reading, "Mixed Source-Availability Licensing Regime (Utilitarian Hybrid Reading)").
narrative_ontology:topic_domain(software_source_status__utilitarian_hybrid_reading, "software_engineering/political_economy/intellectual_property").

domain_priors:requires_active_enforcement(software_source_status__utilitarian_hybrid_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(software_source_status__utilitarian_hybrid_reading, '1d7c2e64-c171-4f9c-98bf-8de4f385ee46').
narrative_ontology:cs_kernel_codification('1d7c2e64-c171-4f9c-98bf-8de4f385ee46', formalized).
narrative_ontology:cs_authority_grounding('1d7c2e64-c171-4f9c-98bf-8de4f385ee46', distributed).
narrative_ontology:cs_reading_relation('1d7c2e64-c171-4f9c-98bf-8de4f385ee46', software_source_status__freedom_imperative_reading, coexists_with).
narrative_ontology:cs_reading_relation('1d7c2e64-c171-4f9c-98bf-8de4f385ee46', software_source_status__pragmatic_development_reading, influences).
narrative_ontology:cs_reading_relation('1d7c2e64-c171-4f9c-98bf-8de4f385ee46', software_source_status__property_rights_reading, coexists_with).
narrative_ontology:cs_axiom('1d7c2e64-c171-4f9c-98bf-8de4f385ee46', foundational, aggregate_welfare_is_licensing_criterion).
narrative_ontology:cs_axiom_status(aggregate_welfare_is_licensing_criterion, holdable).
narrative_ontology:cs_axiom_grounding('1d7c2e64-c171-4f9c-98bf-8de4f385ee46', aggregate_welfare_is_licensing_criterion, instrumental).
narrative_ontology:cs_axiom('1d7c2e64-c171-4f9c-98bf-8de4f385ee46', secondary, source_status_context_dependent).
narrative_ontology:cs_axiom_status(source_status_context_dependent, holdable).
narrative_ontology:cs_axiom_grounding('1d7c2e64-c171-4f9c-98bf-8de4f385ee46', source_status_context_dependent, empirically_contingent).
narrative_ontology:cs_axiom('1d7c2e64-c171-4f9c-98bf-8de4f385ee46', secondary, unconditional_openness_maximizes_welfare).
narrative_ontology:cs_axiom_status(unconditional_openness_maximizes_welfare, overridden).
narrative_ontology:cs_axiom_grounding('1d7c2e64-c171-4f9c-98bf-8de4f385ee46', unconditional_openness_maximizes_welfare, empirically_contingent).
narrative_ontology:cs_reference_frame('1d7c2e64-c171-4f9c-98bf-8de4f385ee46', welfare_calibrated_license_pluralism).
narrative_ontology:cs_drift_state('1d7c2e64-c171-4f9c-98bf-8de4f385ee46', contemporary_platform_consolidation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('1d7c2e64-c171-4f9c-98bf-8de4f385ee46', '').
narrative_ontology:cs_kernel_id(software_source_status__utilitarian_hybrid_reading, software_source_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(software_source_status__utilitarian_hybrid_reading, proprietary_platform_vendors).
narrative_ontology:constraint_beneficiary(software_source_status__utilitarian_hybrid_reading, cloud_service_providers).
narrative_ontology:constraint_victim(software_source_status__utilitarian_hybrid_reading, locked_in_end_users).
narrative_ontology:constraint_victim(software_source_status__utilitarian_hybrid_reading, small_maintainers).
narrative_ontology:constraint_victim(software_source_status__utilitarian_hybrid_reading, downstream_software_firms).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sells subscriptions and licenses for closed-source software and sets the terms under which customers may use, inspect, or modify it. Controls interoperability boundaries and file formats that make switching costly. Consumes open-source components without paying the maintainers of those components. Can relicense, dual-license, or open parts of its stack when markets shift, so its own position is mobile while its customers' is not. Collects the license and platform revenue.
narrative_ontology:constraint_stakeholder(software_source_status__utilitarian_hybrid_reading, proprietary_platform_vendors, beneficiary,
    institutional, generational, arbitrage, global).

% Runs hosted services on top of open-source infrastructure, often under licenses that permit commercial hosting without contributing code back. Earns the operating margin of services built on components maintained elsewhere. Can switch projects, fork, or sponsor selectively, which gives it most of the bargaining power in its relationships with foundations and maintainers. Benefits from open terms without bearing proportional maintenance cost.
narrative_ontology:constraint_stakeholder(software_source_status__utilitarian_hybrid_reading, cloud_service_providers, beneficiary,
    institutional, generational, arbitrage, global).

% Pay subscriptions and license fees for software whose source they cannot inspect or change. Depend on proprietary file formats, workplace mandates, and compatibility with colleagues, so moving is possible only at real cost in money and time. Get polished products and support in return. Bear the price of the rents and of interoperability limits, and have little individual voice in the terms.
narrative_ontology:constraint_stakeholder(software_source_status__utilitarian_hybrid_reading, locked_in_end_users, payer,
    organized, biographical, constrained, global).

% Maintain critical open-source libraries that large companies, hospitals, and governments depend on. Work without pay or with small grants, absorb security reports and hostile demands, and are often the only person who understands the code. Cannot leave without stranding dependents, and stewardship is part of how they understand their professional identity. Bear the costs of the security and stability that others rely on.
narrative_ontology:constraint_stakeholder(software_source_status__utilitarian_hybrid_reading, small_maintainers, payer,
    powerless, biographical, identity_locked, global).

% Build products that combine proprietary and open-source components. Pay license fees to vendors and spend engineering time on license compliance, audits, and compatibility. Small enough to have little negotiating power over terms, large enough to face legal exposure. Can sometimes substitute open components for proprietary ones, but migration cost is real.
narrative_ontology:constraint_stakeholder(software_source_status__utilitarian_hybrid_reading, downstream_software_firms, payer,
    moderate, biographical, constrained, global).

% Steward licenses, trademarks, and project governance for open-source communities. Run security initiatives and accept corporate donations, which gives funding members influence over priorities. Can change project policy and license administration, but depend on the same companies that earn most of the ecosystem's value.
narrative_ontology:constraint_stakeholder(software_source_status__utilitarian_hybrid_reading, open_source_foundations, agenda_setter,
    institutional, generational, mobile, global).

% Set the statutory background: copyright scope, patent eligibility, anticircumvention rules, antitrust standards, and contract enforceability. Hear disputes among vendors, foundations, and users, and can impose remedies that reshape licensing terms. Heavily lobbied by rights-holders, with limited direct exposure to day-to-day effects.
narrative_ontology:constraint_stakeholder(software_source_status__utilitarian_hybrid_reading, legislatures_and_courts, agenda_setter,
    institutional, generational, mobile, national).

% Would use software but cannot afford proprietary licenses and lack the expertise to assemble open alternatives. Need modification and local-language support that neither model reliably provides. Not represented in license-policy debates, which are conducted by vendors, foundations, and lawyers. Have no realistic exit to a different regime.
narrative_ontology:constraint_stakeholder(software_source_status__utilitarian_hybrid_reading, low_resource_users, excluded,
    powerless, biographical, trapped, global).

% Measure the effects of licensing regimes on investment, quality, security, and adoption using project data, natural experiments from relicensing events, and econometric analysis. Have no direct stake in the rents but depend on data access from vendors and foundations. Their findings are the main external check on the welfare claims made by all sides.
narrative_ontology:constraint_stakeholder(software_source_status__utilitarian_hybrid_reading, empirical_software_researchers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(software_source_status__utilitarian_hybrid_reading, proprietary_platform_vendors).
narrative_ontology:fixing_cost_class(software_source_status__utilitarian_hybrid_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: The licensing regime defines who may copy, modify, distribute, and run software. It solves the public-goods problem of code production: developers can recover investment, firms can share a common pool of components under clear terms, and interoperability expectations are stabilized across an ecosystem of proprietary and open producers.
% TRANSFER_FUNCTION: Moves money and labor: subscription and license fees from users to vendors; unpaid maintenance and security labor from individual maintainers to the organizations that depend on their code; patent-license royalties from implementers to rights-holders.
% ABSENT_VOICES: Users with no procurement power (low-resource users, disabled users needing modification rights), maintainers of critical libraries, and future users of abandoned code are not represented in license-policy debates, which are dominated by vendors, foundations, and lawyers. Would-be competitors blocked by interoperability limits also go unvoiced.
% DISAPPEARANCE_RATIONALE: Without license terms there is no legal mechanism distinguishing open from closed source: copyleft obligations vanish, proprietary distribution loses its statutory footing, and investment shifts toward secrecy, trade secrets, and hosted services. The software economy would reorganize around possession and contract rather than source status.
% FOUNDING_PROBLEM: Software is non-rival and cheap to copy. Without an allocation of rights and obligations, producers underinvest and shared infrastructure fragments, while users face vendor control over their machines and data.
% FOUNDING_PROBLEM_CORROBORATION: Independent empirical software economists (Lerner, Tirole, von Hippel) and government security agencies (CISA, NIST supply-chain reports), plus the documented xz-utils and Log4j incidents, attest from outside the benefiting parties that both the investment problem and the maintenance-underfunding problem remain live. Vendors attest the investment problem; maintainers and security agencies attest the maintenance problem. The freedom-imperative community contests the framing itself.
narrative_ontology:disappearance_verdict(software_source_status__utilitarian_hybrid_reading, world_rearranges).
narrative_ontology:founding_problem_status(software_source_status__utilitarian_hybrid_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(software_source_status__utilitarian_hybrid_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(software_source_status__utilitarian_hybrid_reading, 'none', 1).
narrative_ontology:epsilon_provenance(software_source_status__utilitarian_hybrid_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(software_source_status__utilitarian_hybrid_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(software_source_status__utilitarian_hybrid_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(software_source_status__utilitarian_hybrid_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.52: the standing mixed regime transfers substantial value through license rents and unpaid maintenance, but the open alternative is real and widely used, so the transfer is not totalizing. Suppression 0.58: enforcement runs through copyright law, anticircumvention rules, contract, and platform gatekeeping; open licenses are legal, so pressure operates through lock-in and interoperability limits rather than prohibition. Theater ratio 0.42: license headers, compliance audits, and 'open' branding do substantial performative work relative to the security and maintenance the regime claims to fund. Accessibility collapse 0.40: public domain, permissive, and copyleft alternatives remain genuinely available; switching costs and compatibility barriers explain the remainder. Resistance 0.55: free-software advocates, right-to-repair movements, antitrust enforcers, and strained maintainers all push back. The temporal series run on one shared grid (0, 6, 12, 18, 24, 30) so every metric is authored at every examined point. The suppression_requirement series is included because the interval tracks a real enforcement-capacity change: anticircumvention law, app-store gatekeeping, patent assertion, and license-compliance tooling hardened over the period, so rising suppression is a narrative fact rather than a static enforcement picture.
 *
 * PERSPECTIVAL GAP:
 *   From the vendor seat the regime is coordination plus legitimate reward for investment. From the maintainer seat it is uncompensated obligation. From the locked-in user seat it is a rent relationship. From the excluded seat it is an inaccessible one. The engine computes per-seat classifications from the declared roles, power, and exit options rather than from this prose.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (proprietary vendors, cloud hosts) have arbitrage-grade exits and collect the transfers, so they sit near the beneficiary end. The listed victims are payers with constrained or identity-locked exits, so they sit near the target end. Maintainers are the most trapped: dependents would break and their stewardship identity is fused with the work. Users are organized but constrained by switching costs and data gravity. Foundations and legislatures are agenda setters that neither collect the rents nor bear the maintenance burden directly, so their directionality is intermediate.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem of the regime is the public-goods problem of software production: non-rival code is underinvested without rights and fragmented without shared terms. That problem is live, not dead: maintenance and security of critical infrastructure remain underfunded while the value is earned elsewhere. Because the founding problem is live, the mixed regime is coordination-with-asymmetric-transfer rather than an atrophied institution, and the welfare case for optimization is exactly the case that the function remains real while the distribution is misaligned. Fixing the distribution would require international legal coordination and would face organized opposition from the seats that collect the rents; the cost to fix exceeds what any single administrator bears, which is why fixing_cost is prohibitive.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_utilitarian_hybrid,
    'This constraint is one reading of the software_source_status kernel. What would the sibling readings change structurally, and where is the disagreement located?',
    'Compare against the sibling stories linked in network.affects_constraints. Each instantiates a different constraint over the same commitment: freedom_imperative_reading assigns a categorical victim set (users of proprietary software); property_rights_reading assigns a categorical beneficiary set (creators); pragmatic_development_reading centers developer quality. Resolution would come from a shared welfare accounting applied across all four.',
    'If a categorical reading is correct, this story''s context-dependent victim set collapses into a universal one and extractiveness shifts substantially (up for the freedom reading, down for the property reading). If this reading is correct, the categorical readings are special cases of context.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_utilitarian_hybrid, conceptual, 'One reading of the software_source_status kernel; sibling readings instantiate different constraints over the same commitment.').

omega_variable(
    welfare_aggregation_weights,
    'How should aggregate welfare weight users, vendors, maintainers, downstream firms, and future persons, and does the weighting change which licensing model is justified in a given context?',
    'Specify distributional weights normatively, then run sensitivity analysis over empirical estimates of price, quality, security, and maintenance effects.',
    'With user-weighted welfare, open terms dominate more contexts; with producer-weighted welfare, proprietary terms survive in more contexts. Which contexts count as coordination and which as capture moves with the weights.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(welfare_aggregation_weights, preference, 'Welfare aggregation across affected populations is underdetermined.').

omega_variable(
    openness_causal_effect,
    'Does source availability causally improve security, quality, and longevity, or is the correlation explained by which developers choose open models?',
    'Paired comparisons of open and closed implementations of the same function, vulnerability-disclosure data, and natural experiments from relicensing events.',
    'If causal, the welfare case for open terms extends to safety-critical and infrastructure code; if selection-driven, the case for proprietary terms in specialized tools strengthens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(openness_causal_effect, empirical, 'Causal effect of source availability on software quality and security.').

omega_variable(
    maintainer_labor_accounting,
    'How much uncompensated maintenance and security labor does the regime absorb, and which seats receive its value?',
    'Dependency-graph and time-use accounting, foundation grant records, and incident forensics from security failures in critical libraries.',
    'If large, the standing arrangement''s extractiveness is higher than the license-fee measure suggests, and the mixed regime''s welfare accounting must include an unpaid-labor transfer.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(maintainer_labor_accounting, empirical, 'Unmeasured maintenance labor transferred from maintainers to dependents.').

omega_variable(
    infrastructure_versus_specialized_tool_boundary,
    'Where is the line between infrastructure, where open terms are said to dominate, and specialized tools, where proprietary terms may be justified?',
    'Empirical study of substitution patterns and of cases where proprietary tools were replaced by open ones or the reverse.',
    'A wide infrastructure category favors open terms broadly; a narrow one leaves more room for proprietary justification and lowers the reading''s expected extractiveness.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(infrastructure_versus_specialized_tool_boundary, conceptual, 'The context boundary that determines which licensing model serves welfare.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(software_source_status__utilitarian_hybrid_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(soft_tr_t0, software_source_status__utilitarian_hybrid_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(soft_tr_t6, software_source_status__utilitarian_hybrid_reading, theater_ratio, 6, 0.26).
narrative_ontology:measurement(soft_tr_t12, software_source_status__utilitarian_hybrid_reading, theater_ratio, 12, 0.31).
narrative_ontology:measurement(soft_tr_t18, software_source_status__utilitarian_hybrid_reading, theater_ratio, 18, 0.36).
narrative_ontology:measurement(soft_tr_t24, software_source_status__utilitarian_hybrid_reading, theater_ratio, 24, 0.39).
narrative_ontology:measurement(soft_tr_t30, software_source_status__utilitarian_hybrid_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(soft_be_t0, software_source_status__utilitarian_hybrid_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(soft_be_t6, software_source_status__utilitarian_hybrid_reading, base_extractiveness, 6, 0.45).
narrative_ontology:measurement(soft_be_t12, software_source_status__utilitarian_hybrid_reading, base_extractiveness, 12, 0.48).
narrative_ontology:measurement(soft_be_t18, software_source_status__utilitarian_hybrid_reading, base_extractiveness, 18, 0.5).
narrative_ontology:measurement(soft_be_t24, software_source_status__utilitarian_hybrid_reading, base_extractiveness, 24, 0.51).
narrative_ontology:measurement(soft_be_t30, software_source_status__utilitarian_hybrid_reading, base_extractiveness, 30, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(soft_su_t0, software_source_status__utilitarian_hybrid_reading, suppression_requirement, 0, 0.44).
narrative_ontology:measurement(soft_su_t6, software_source_status__utilitarian_hybrid_reading, suppression_requirement, 6, 0.48).
narrative_ontology:measurement(soft_su_t12, software_source_status__utilitarian_hybrid_reading, suppression_requirement, 12, 0.51).
narrative_ontology:measurement(soft_su_t18, software_source_status__utilitarian_hybrid_reading, suppression_requirement, 18, 0.54).
narrative_ontology:measurement(soft_su_t24, software_source_status__utilitarian_hybrid_reading, suppression_requirement, 24, 0.56).
narrative_ontology:measurement(soft_su_t30, software_source_status__utilitarian_hybrid_reading, suppression_requirement, 30, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(software_source_status__utilitarian_hybrid_reading, resource_allocation).
narrative_ontology:affects_constraint(software_source_status__utilitarian_hybrid_reading, freedom_imperative_reading).
narrative_ontology:affects_constraint(software_source_status__utilitarian_hybrid_reading, pragmatic_development_reading).
narrative_ontology:affects_constraint(software_source_status__utilitarian_hybrid_reading, property_rights_reading).

% DUAL FORMULATION NOTE:
% The software_source_status kernel decomposes into four readings, each a separate constraint over the same commitment. This is the utilitarian hybrid reading. The freedom imperative reading assigns a categorical victim set and reads the same regime as pure injustice; the property rights reading assigns a categorical beneficiary set and reads it as legitimate entitlement; the pragmatic development reading judges it by engineering quality rather than welfare. Each has its own extractiveness, beneficiary/victim structure, and claimed type; they are linked here as a family rather than averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

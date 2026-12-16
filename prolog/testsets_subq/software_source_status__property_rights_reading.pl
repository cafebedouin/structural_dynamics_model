% ============================================================================
% CONSTRAINT STORY: software_source_status__property_rights_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_software_source_status__property_rights_reading, []).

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
 *   constraint_id: software_source_status__property_rights_reading
 *   human_readable: Software Copyright and Proprietary License Exclusion Right
 *   domain: software engineering / political economy of technology / intellectual property
 *
 * SUMMARY:
 *   Source code is authored as an intangible asset and transacted under a
 *   statutory exclusion right plus layered license terms. This story models
 *   the standing arrangement through which access to and modification of
 *   source code is granted or withheld: copyright establishes the owner, and
 *   licenses (proprietary EULA, negotiated enterprise terms, and copyleft
 *   licenses alike) define what anyone else may do. The arrangement addresses
 *   a real coordination problem, since software is copied at near-zero
 *   marginal cost and collaborative development needs a rule for who owns
 *   what and who may transact over it. It also concentrates returns with
 *   rights holders and shifts compliance costs onto users, independent
 *   developers, maintainers, and integrators. The claimed type is tangled
 *   rope: a genuine coordination function that cannot be delivered without an
 *   exclusion right that extracts from the people it coordinates. The metrics
 *   are authored independently of that claim.
 *
 * KEY AGENTS:
 *   - commercial_software_vendors: Primary beneficiary (powerful/mobile) â collect license revenue and hold the exclusion right
 *   - proprietary_platform_operators: Beneficiary (institutional/mobile) â set channel terms layered on copyright
 *   - software_users: Primary target (powerless/constrained) â accept terms, bear restrictions, hold no drafting seat
 *   - independent_developers: Mixed seat (moderate/constrained) â pay compliance costs while depending on the regime for their own licenses
 *   - downstream_integrators: Target with organizational capacity (organized/constrained) â inherit and pass on obligations
 *   - open_source_maintainers: Mixed seat (moderate/constrained) â rely on copyright for license force, absorb compliance labor
 *   - copyright_courts_and_legislatures: Agenda setter (institutional/analytical) â enforce and delimit the right
 *   - free_software_advocates: Excluded voice (organized/constrained) â contest the reading publicly and build alternatives
 *   - ip_scholars: Analytical observer (analytical/analytical) â study the justification without bearing the costs
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(software_source_status__property_rights_reading, 0.58).
domain_priors:suppression_score(software_source_status__property_rights_reading, 0.5).
domain_priors:theater_ratio(software_source_status__property_rights_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(software_source_status__property_rights_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(software_source_status__property_rights_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(software_source_status__property_rights_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(software_source_status__property_rights_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(software_source_status__property_rights_reading, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(software_source_status__property_rights_reading, tangled_rope).
narrative_ontology:human_readable(software_source_status__property_rights_reading, "Software Copyright and Proprietary License Exclusion Right").
narrative_ontology:topic_domain(software_source_status__property_rights_reading, "software engineering / political economy of technology / intellectual property").

domain_priors:requires_active_enforcement(software_source_status__property_rights_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(software_source_status__property_rights_reading, '4ac99322-d52e-4362-85fb-5b626c808f8a').
narrative_ontology:cs_kernel_codification('4ac99322-d52e-4362-85fb-5b626c808f8a', fixed_text).
narrative_ontology:cs_authority_grounding('4ac99322-d52e-4362-85fb-5b626c808f8a', lineage).
narrative_ontology:cs_interpretation_layer_present('4ac99322-d52e-4362-85fb-5b626c808f8a').
narrative_ontology:cs_reading_relation('4ac99322-d52e-4362-85fb-5b626c808f8a', software_source_status__freedom_imperative_reading, coexists_with).
narrative_ontology:cs_reading_relation('4ac99322-d52e-4362-85fb-5b626c808f8a', software_source_status__pragmatic_development_reading, influences).
narrative_ontology:cs_reading_relation('4ac99322-d52e-4362-85fb-5b626c808f8a', software_source_status__utilitarian_hybrid_reading, coexists_with).
narrative_ontology:cs_axiom('4ac99322-d52e-4362-85fb-5b626c808f8a', foundational, authorship_grounds_exclusive_control).
narrative_ontology:cs_axiom_status(authorship_grounds_exclusive_control, holdable).
narrative_ontology:cs_axiom_grounding('4ac99322-d52e-4362-85fb-5b626c808f8a', authorship_grounds_exclusive_control, deontological).
narrative_ontology:cs_axiom('4ac99322-d52e-4362-85fb-5b626c808f8a', foundational, user_entitlements_are_contractual_only).
narrative_ontology:cs_axiom_status(user_entitlements_are_contractual_only, holdable).
narrative_ontology:cs_axiom_grounding('4ac99322-d52e-4362-85fb-5b626c808f8a', user_entitlements_are_contractual_only, conventional).
narrative_ontology:cs_reference_frame('4ac99322-d52e-4362-85fb-5b626c808f8a', source_as_owned_asset).
narrative_ontology:cs_drift_state('4ac99322-d52e-4362-85fb-5b626c808f8a', contemporary_open_source_ubiquity, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('4ac99322-d52e-4362-85fb-5b626c808f8a', '').
narrative_ontology:cs_kernel_id(software_source_status__property_rights_reading, software_source_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(software_source_status__property_rights_reading, commercial_software_vendors).
narrative_ontology:constraint_beneficiary(software_source_status__property_rights_reading, proprietary_platform_operators).
narrative_ontology:constraint_victim(software_source_status__property_rights_reading, software_users).
narrative_ontology:constraint_victim(software_source_status__property_rights_reading, independent_developers).
narrative_ontology:constraint_victim(software_source_status__property_rights_reading, downstream_integrators).
narrative_ontology:constraint_victim(software_source_status__property_rights_reading, open_source_maintainers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(software_source_status__property_rights_reading, open_source_maintainers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold copyright in large codebases and license them under negotiated or clickwrap terms. They collect license and subscription revenue and can enter or leave markets, but their product lines depend on the exclusion right remaining enforceable. They litigate against licensees who exceed the grant and treat the right as the legal object they sell.
narrative_ontology:constraint_stakeholder(software_source_status__property_rights_reading, commercial_software_vendors, beneficiary,
    powerful, generational, mobile, global).

% Run the distribution channels and SDKs through which proprietary and third-party software reaches users. Their developer agreements layer contractual restrictions on top of copyright, they take a commission on licensed distribution, and they can change terms unilaterally for developers who depend on the channel.
narrative_ontology:constraint_stakeholder(software_source_status__property_rights_reading, proprietary_platform_operators, beneficiary,
    institutional, generational, mobile, global).

% Accept clickwrap terms as a condition of using software, often without reading them. They carry license fees and restrictions on reverse engineering, transfer, and modification. Their practical exit is to stop using the software, which for embedded, workplace, or file-format-dependent tools means losing access to their own data and workflows. They hold no seat when terms are drafted or amended.
narrative_ontology:constraint_stakeholder(software_source_status__property_rights_reading, software_users, payer,
    powerless, biographical, constrained, global).

% Build on APIs, SDKs, and libraries whose licenses govern what they may do with their own code. They absorb compliance costs (audits, attribution, copyleft boundaries) and choose between paying for proprietary dependencies and rebuilding them. They may publish under their own licenses, but those licenses have force only because the ownership regime exists.
narrative_ontology:constraint_stakeholder(software_source_status__property_rights_reading, independent_developers, payer,
    moderate, biographical, constrained, global).

% Embed purchased and licensed components into products for clients. They inherit indemnity clauses, audit rights, and use restrictions from upstream vendors and pass them further downstream. They negotiate at scale but cannot step out of the license stack; exit would mean abandoning product lines.
narrative_ontology:constraint_stakeholder(software_source_status__property_rights_reading, downstream_integrators, payer,
    organized, generational, constrained, national).

% Release code under licenses whose legal force rests on copyright. They receive attribution and standing from the ownership regime, but absorb compliance labor, face relicensing and contributor disputes, and see their work folded into proprietary products wherever the license permits. Their alternative is to stop publishing.
narrative_ontology:constraint_stakeholder(software_source_status__property_rights_reading, open_source_maintainers, payer,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(software_source_status__property_rights_reading, open_source_maintainers, beneficiary).

% Enact and interpret the statutory grant, define the scope of the exclusion right, and adjudicate infringement and license disputes. They both enforce the right and set its limits through fair use, exhaustion, and preemption doctrine. Their dockets are dominated by claims brought by rights holders.
narrative_ontology:constraint_stakeholder(software_source_status__property_rights_reading, copyright_courts_and_legislatures, agenda_setter,
    institutional, generational, analytical, national).

% Argue in public debate and standards bodies that source access should not be withholdable, and build alternative commons where their position can be lived out. They hold no drafting authority over the terms governing most deployed software and cannot avoid proprietary infrastructure in devices, firmware, and employment.
narrative_ontology:constraint_stakeholder(software_source_status__property_rights_reading, free_software_advocates, excluded,
    organized, generational, constrained, global).

% Analyze the incentive, natural-right, and welfare justifications for software copyright alongside the empirical evidence for each. They shape doctrine indirectly through testimony and citation but bear none of the license costs they study.
narrative_ontology:constraint_stakeholder(software_source_status__property_rights_reading, ip_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(software_source_status__property_rights_reading, commercial_software_vendors).
narrative_ontology:fixing_cost_class(software_source_status__property_rights_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establish authorship provenance and a transferable bundle of rights over source code, so that a firm can invest in development knowing who may use, modify, or redistribute the artifact, and so that collaborators, employers, and downstream integrators can transact over it without renegotiating every use.
% TRANSFER_FUNCTION: Move license fees, royalties, and control rights from users, independent developers, and integrators to rights holders; move compliance obligations and audit exposure downward to licensees; and move code from the commons into proprietary products wherever the license permits.
% ABSENT_VOICES: End users as a class are never party to license negotiation and hold no seat when terms are drafted or amended; maintainers whose code is absorbed into proprietary products are absent from the licensing conversation; dependents of orphaned works and future users cannot speak at all. Free software advocates speak in public debate but are excluded from the drafting table.
% DISAPPEARANCE_RATIONALE: If copyright and license enforcement over software vanished overnight, the commercial software market would reorganize within months: vendors would shift toward services, secrecy, and hardware bundling; copyleft licenses would lose their legal force, since they operate only as copyright licenses; integration contracts would renegotiate around trade secrecy. Both the beneficiaries and the licensing instruments of the beneficiaries' critics depend on the arrangement.
% FOUNDING_PROBLEM: Software can be copied and modified at near-zero marginal cost, and developers needed a legal mechanism to recoup investment, control quality, and settle who owns a collaboratively produced artifact.
% FOUNDING_PROBLEM_CORROBORATION: Rights holders and their trade associations attest that the problem is live, citing investment that depends on exclusivity. Corroborating sources outside the beneficiary set point the other way: open source ecosystems show large-scale software production without exclusivity, empirical work on developer motivation finds recoupment is only one driver, and competition authorities and free software advocates attest that the problem is substantially solved or transformed by other models.
narrative_ontology:disappearance_verdict(software_source_status__property_rights_reading, world_rearranges).
narrative_ontology:founding_problem_status(software_source_status__property_rights_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(software_source_status__property_rights_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(software_source_status__property_rights_reading, 'none', 1).
narrative_ontology:epsilon_provenance(software_source_status__property_rights_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(software_source_status__property_rights_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(software_source_status__property_rights_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(software_source_status__property_rights_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Interval units are years, spanning roughly three decades of the commercial software licensing regime. Extractiveness is 0.58: license fees and control rights flow to owners largely decoupled from the marginal cost of distributing code, though maintenance, compatibility, and support are real services bundled with the rent. Suppression is 0.50: coercion is real but partial, since the exclusion right is backed by courts, audit clauses, and anti-circumvention law, yet a legal alternative commons exists and is widely used. Theater is 0.32: clickwrap terms go largely unread and most enforcement is threat rather than litigation, but the underlying exclusion is genuinely enforced when challenged. Accessibility collapse is 0.42: alternatives are visible and usable, though switching costs in data, interoperability, and employment are real. Resistance is 0.52: an organized movement contests the reading and jurisdictions periodically narrow it, but no serious coalition proposes abolishing software copyright. All three temporal series share one six-point grid, so no metric's end-state is substituted at earlier time points.
 *
 * PERSPECTIVAL GAP:
 *   From the rights-holder seat the same structure reads as a coordination institution that underwrites investment and makes licensing possible. From the user seat it reads as enforced restriction with no negotiating seat. From the integrator seat it reads as an inherited stack of obligations passed down a chain. The seats diverge because their exit options diverge: vendors are mobile across markets, users are constrained with no seat, and integrators are constrained but organized enough to negotiate. The engine computes these per-seat classifications from the structural data; the property reading does not adjudicate them in advance.
 *
 * DIRECTIONALITY LOGIC:
 *   Commercial vendors and platform operators collect license revenue and control terms, so they sit near the beneficiary end (low d) with the ability to move between markets. Users, powerless with constrained exit and no drafting seat, sit nearest the full-target end. Independent developers and maintainers are mixed: they pay compliance costs but their own licenses are enforceable only through the same regime, so their d sits closer to the middle than users'. Integrators are targets with organizational capacity to pass obligations downstream. Courts administer the right without collecting or paying, with analytical exit. Free software advocates are an excluded voice: they can build alternatives but cannot exit the surrounding infrastructure.
 *
 * MANDATROPHY ANALYSIS:
 *   A pure-extraction reading would ignore that the exclusion right solves a real problem: without an ownership rule, collaborative code has no transactable identity and investment has no legal object. A pure-coordination reading would ignore that the right is used to suppress alternatives, restrict modification, and collect returns decoupled from service cost. The tangled-rope classification keeps both facts in view: the coordination is genuine and the extraction rides the same structure. The founding problem is marked contested rather than dead because production without exclusivity is demonstrated at scale while the investment argument is still attested by holders. That contested status paired with a world_rearranges verdict is not a zombie signal, since the arrangement is depended on by beneficiaries and by the licensing instruments of their critics alike.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_localization,
    'This story instantiates the property_rights_reading of the software_source_status kernel. Where exactly does the disagreement with the sibling readings lie structurally, and what would each sibling change?',
    'Cross-reading comparison of the compiled family: align the four stories on the shared referent (the standing arrangement governing source access) and diff their extractiveness, beneficiary and victim sets, and stakeholder directionality rather than their prose.',
    'The property reading locates the disagreement in the normative status of the owner''s exclusion right and in the user relationship (contract versus governance). The freedom reading relocates it to the moral status of restriction itself, the pragmatic reading to the empirical superiority of open development, and the utilitarian hybrid to context-dependent welfare comparison. If the four stories converge structurally, the kernel is not genuinely contested at this layer; expected divergence localizes the contest to the exclusion right, not to the factual description of licensing practice.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_localization, conceptual, 'Committer structure: which reading this is, and what the sibling readings would change.').

omega_variable(
    exclusion_coordination_separability,
    'Is the coordination function of software copyright (provenance, transferable rights, investment security) separable from the exclusion right that produces extraction?',
    'Natural experiments where exclusion is narrowed while provenance is retained: EU interoperability exceptions, fair-use rulings of the kind in Google v. Oracle, and open source ecosystems that preserve attribution and licensing without owner-controlled access.',
    'If separable, the exclusion right is extraction riding on a genuine coordination function and most of the extractiveness is rent; if inseparable, a substantial share is the price of the coordination and the utilitarian hybrid reading gains relative support.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(exclusion_coordination_separability, empirical, 'Whether exclusion is structurally required by the coordination function.').

omega_variable(
    natural_right_vs_instrumental_grant,
    'Is the creator''s right to restrict access and modification a pre-legal entitlement or an instrumental statutory grant whose limits are internal to the grant?',
    'Jurisprudential analysis comparing natural-right and moral-rights traditions (continental author''s rights) with utilitarian copyright (the US constitutional clause), including how each treats user exceptions: as derogations from a right, or as the boundary of the grant.',
    'If a pre-legal entitlement, user exceptions are revocable derogations and license terms may legitimately narrow them further; if an instrumental grant, exceptions are constitutive and attempts to contract around them are ultra vires. This fixes the reading''s axiom status and feeds the axiom-overriding drift analysis.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_right_vs_instrumental_grant, preference, 'Whether the exclusion right is natural or instrumental.').

omega_variable(
    contract_overlay_of_statutory_exceptions,
    'Do license terms legitimately bind users beyond the copyright grant itself (anti-reverse-engineering, anti-circumvention, audit clauses), or do they privatize exceptions the statute reserved to users?',
    'Case law on copyright preemption and misuse, comparative enforceability of clickwrap versus negotiated licenses, and empirical study of how often the terms are actually enforced.',
    'If terms can waive statutory exceptions, the effective right is broader than the kernel text and the reading''s extractiveness is understated by a statutory-only measure; if not, the grant is the true boundary and the suppression metric should track enforcement rather than contract text.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(contract_overlay_of_statutory_exceptions, empirical, 'Whether contract terms extend the exclusion right beyond the statutory grant.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(software_source_status__property_rights_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(soft_tr_t0, software_source_status__property_rights_reading, theater_ratio, 0, 0.16).
narrative_ontology:measurement(soft_tr_t6, software_source_status__property_rights_reading, theater_ratio, 6, 0.19).
narrative_ontology:measurement(soft_tr_t12, software_source_status__property_rights_reading, theater_ratio, 12, 0.23).
narrative_ontology:measurement(soft_tr_t18, software_source_status__property_rights_reading, theater_ratio, 18, 0.26).
narrative_ontology:measurement(soft_tr_t24, software_source_status__property_rights_reading, theater_ratio, 24, 0.29).
narrative_ontology:measurement(soft_tr_t30, software_source_status__property_rights_reading, theater_ratio, 30, 0.32).

% Extraction over time
narrative_ontology:measurement(soft_be_t0, software_source_status__property_rights_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(soft_be_t6, software_source_status__property_rights_reading, base_extractiveness, 6, 0.46).
narrative_ontology:measurement(soft_be_t12, software_source_status__property_rights_reading, base_extractiveness, 12, 0.5).
narrative_ontology:measurement(soft_be_t18, software_source_status__property_rights_reading, base_extractiveness, 18, 0.53).
narrative_ontology:measurement(soft_be_t24, software_source_status__property_rights_reading, base_extractiveness, 24, 0.56).
narrative_ontology:measurement(soft_be_t30, software_source_status__property_rights_reading, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(soft_su_t0, software_source_status__property_rights_reading, suppression_requirement, 0, 0.34).
narrative_ontology:measurement(soft_su_t6, software_source_status__property_rights_reading, suppression_requirement, 6, 0.38).
narrative_ontology:measurement(soft_su_t12, software_source_status__property_rights_reading, suppression_requirement, 12, 0.42).
narrative_ontology:measurement(soft_su_t18, software_source_status__property_rights_reading, suppression_requirement, 18, 0.45).
narrative_ontology:measurement(soft_su_t24, software_source_status__property_rights_reading, suppression_requirement, 24, 0.48).
narrative_ontology:measurement(soft_su_t30, software_source_status__property_rights_reading, suppression_requirement, 30, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(software_source_status__property_rights_reading, resource_allocation).
narrative_ontology:affects_constraint(software_source_status__property_rights_reading, software_source_status__freedom_imperative_reading).
narrative_ontology:affects_constraint(software_source_status__property_rights_reading, software_source_status__pragmatic_development_reading).
narrative_ontology:affects_constraint(software_source_status__property_rights_reading, software_source_status__utilitarian_hybrid_reading).

% DUAL FORMULATION NOTE:
% The kernel 'software source status' decomposes into four structurally distinct constraints that share a referent (the standing arrangement governing access to source code) but differ in reading-indexed premise, extractiveness, and beneficiary/victim structure. This file is the property_rights_reading. Siblings are linked here and in their own network blocks so contamination analysis can propagate across the family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

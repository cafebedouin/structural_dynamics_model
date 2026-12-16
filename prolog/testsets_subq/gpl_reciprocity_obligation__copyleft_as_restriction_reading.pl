% ============================================================================
% CONSTRAINT STORY: gpl_reciprocity_obligation__copyleft_as_restriction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gpl_reciprocity_obligation__copyleft_as_restriction_reading, []).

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
 *   constraint_id: gpl_reciprocity_obligation__copyleft_as_restriction_reading
 *   human_readable: GPL Reciprocity Obligation (Restriction Reading)
 *   domain: software_licensing/intellectual_property
 *
 * SUMMARY:
 *   The GPL reciprocity obligation is the condition attached to distributing
 *   copyleft code: a distributor of a derivative work must make its source
 *   available under the same terms. This story instantiates one reading of
 *   that kernel, the restriction reading. On this reading the obligation's
 *   operative content is a conditional restraint on adopters' business models
 *   rather than a protection of end users or of the commons as such: it
 *   determines which products can be built around shared code and on what
 *   terms. The reading does not deny that a commons exists; it denies that
 *   the commons's contributors are its beneficiaries. Vendors who can
 *   separate their proprietary layer from the copyleft-covered base capture
 *   the integrated product's value, service operators escape the obligation
 *   entirely because no copy is distributed, and the parties who actually
 *   bear the burden are the contributors who supply the code and the small
 *   adopters who cannot afford the legal engineering that separation
 *   requires. The metrics are authored for the standing arrangement as this
 *   reading sees it, not for the arrangement the reading would prefer.
 *
 * KEY AGENTS:
 *   - license_steward: agenda setter (institutional/constrained) - publishes and interprets the canonical text; sells no software
 *   - compliance_enforcement_orgs: agenda setter (organized/constrained) - enforces on behalf of contributing copyright holders
 *   - proprietary_integrators: beneficiary (organized/constrained) - captures the integrated product's value while releasing only copyleft-covered source
 *   - network_service_operators: beneficiary (organized/mobile) - escape the obligation because no copy is distributed
 *   - downstream_users: beneficiary (moderate/constrained) - hold nominal source rights they rarely exercise
 *   - upstream_commons_contributors: payer (powerless/constrained) - supply the commons without enforceable reciprocity
 *   - small_commercial_adopters: payer (moderate/constrained) - cannot afford the architectural separation large vendors use
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gpl_reciprocity_obligation__copyleft_as_restriction_reading, 0.58).
domain_priors:suppression_score(gpl_reciprocity_obligation__copyleft_as_restriction_reading, 0.42).
domain_priors:theater_ratio(gpl_reciprocity_obligation__copyleft_as_restriction_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gpl_reciprocity_obligation__copyleft_as_restriction_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(gpl_reciprocity_obligation__copyleft_as_restriction_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(gpl_reciprocity_obligation__copyleft_as_restriction_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gpl_reciprocity_obligation__copyleft_as_restriction_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(gpl_reciprocity_obligation__copyleft_as_restriction_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gpl_reciprocity_obligation__copyleft_as_restriction_reading, tangled_rope).
narrative_ontology:human_readable(gpl_reciprocity_obligation__copyleft_as_restriction_reading, "GPL Reciprocity Obligation (Restriction Reading)").
narrative_ontology:topic_domain(gpl_reciprocity_obligation__copyleft_as_restriction_reading, "software_licensing/intellectual_property").

domain_priors:requires_active_enforcement(gpl_reciprocity_obligation__copyleft_as_restriction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gpl_reciprocity_obligation__copyleft_as_restriction_reading, '20e6ec26-254e-4db3-ae15-1ada289b0814').
narrative_ontology:cs_kernel_codification('20e6ec26-254e-4db3-ae15-1ada289b0814', formalized).
narrative_ontology:cs_authority_grounding('20e6ec26-254e-4db3-ae15-1ada289b0814', distributed).
narrative_ontology:cs_reading_relation('20e6ec26-254e-4db3-ae15-1ada289b0814', gpl_reciprocity_obligation__copyleft_as_freedom_reading, coexists_with).
narrative_ontology:cs_reading_relation('20e6ec26-254e-4db3-ae15-1ada289b0814', gpl_reciprocity_obligation__copyleft_as_commons_reading, influences).
narrative_ontology:cs_axiom('20e6ec26-254e-4db3-ae15-1ada289b0814', foundational, copyleft_operates_as_conditional_restraint).
narrative_ontology:cs_axiom_status(copyleft_operates_as_conditional_restraint, holdable).
narrative_ontology:cs_axiom_grounding('20e6ec26-254e-4db3-ae15-1ada289b0814', copyleft_operates_as_conditional_restraint, conventional).
narrative_ontology:cs_axiom('20e6ec26-254e-4db3-ae15-1ada289b0814', foundational, reciprocity_incidence_is_asymmetric).
narrative_ontology:cs_axiom_status(reciprocity_incidence_is_asymmetric, holdable).
narrative_ontology:cs_axiom_grounding('20e6ec26-254e-4db3-ae15-1ada289b0814', reciprocity_incidence_is_asymmetric, empirically_contingent).
narrative_ontology:cs_reference_frame('20e6ec26-254e-4db3-ae15-1ada289b0814', conditional_permission_bargain).
narrative_ontology:cs_drift_state('20e6ec26-254e-4db3-ae15-1ada289b0814', architectural_separation_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('20e6ec26-254e-4db3-ae15-1ada289b0814', '').
narrative_ontology:cs_kernel_id(gpl_reciprocity_obligation__copyleft_as_restriction_reading, gpl_reciprocity_obligation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gpl_reciprocity_obligation__copyleft_as_restriction_reading, proprietary_integrators).
narrative_ontology:constraint_beneficiary(gpl_reciprocity_obligation__copyleft_as_restriction_reading, downstream_users).
narrative_ontology:constraint_beneficiary(gpl_reciprocity_obligation__copyleft_as_restriction_reading, network_service_operators).
narrative_ontology:constraint_victim(gpl_reciprocity_obligation__copyleft_as_restriction_reading, upstream_commons_contributors).
narrative_ontology:constraint_victim(gpl_reciprocity_obligation__copyleft_as_restriction_reading, small_commercial_adopters).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(gpl_reciprocity_obligation__copyleft_as_restriction_reading, small_commercial_adopters).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Publishes and interprets the canonical license text, holds copyrights in substantial copyleft code, and coordinates compliance action through its legal staff. It decides what counts as a derivative work, when to pursue a violator, and whether to revise the license. It sells no software; its standing rests on being able to speak for the license's meaning, so it is bound to the text it has already published.
narrative_ontology:constraint_stakeholder(gpl_reciprocity_obligation__copyleft_as_restriction_reading, license_steward, agenda_setter,
    institutional, generational, constrained, global).

% Enforces the license on behalf of contributing copyright holders: audits companies, negotiates compliance, and litigates when negotiation fails. It carries the enforcement burden that individual contributors cannot, and it chooses which violations matter with far fewer resources than the firms it investigates. Its leverage comes from the threat of license termination, not from ownership of the code.
narrative_ontology:constraint_stakeholder(gpl_reciprocity_obligation__copyleft_as_restriction_reading, compliance_enforcement_orgs, agenda_setter,
    organized, generational, constrained, global).

% Ship products built on copyleft base layers (kernel, toolchain, drivers) while keeping the value-added layer proprietary behind process, module, or service boundaries. They release the source of the copyleft-covered portions, publish notices and scripts, and treat compliance as a legal-engineering cost. The commons is an input they do not have to produce, and the integrated product's margin stays theirs.
narrative_ontology:constraint_stakeholder(gpl_reciprocity_obligation__copyleft_as_restriction_reading, proprietary_integrators, beneficiary,
    organized, biographical, constrained, global).

% Run copyleft code as a service without distributing copies, so the obligation never triggers. They take from the commons and return nothing unless they choose to, and they can move to another codebase cheaply if a license closes the gap. Service-closing terms exist specifically to reach them, and they avoid that code.
narrative_ontology:constraint_stakeholder(gpl_reciprocity_obligation__copyleft_as_restriction_reading, network_service_operators, beneficiary,
    organized, biographical, mobile, global).

% Receive the software and a nominal right to its source, modification, and redistribution. In practice they rarely exercise it: devices lock bootloaders, source drops are partial, and few have the skill to rebuild what they run. They are the license's stated justification and the least active party in its operation.
narrative_ontology:constraint_stakeholder(gpl_reciprocity_obligation__copyleft_as_restriction_reading, downstream_users, beneficiary,
    moderate, biographical, constrained, global).

% Write and maintain the code that the license requires be passed downstream. They receive attribution and whatever patches the integrator chooses to send, but they cannot compel more than source release, cannot fund litigation, and cannot relicense their own work without every co-contributor's consent. Leaving means abandoning the code and the community; staying means watching it become an input to products whose value they do not share.
narrative_ontology:constraint_stakeholder(gpl_reciprocity_obligation__copyleft_as_restriction_reading, upstream_commons_contributors, payer,
    powerless, generational, constrained, global).

% Link copyleft libraries directly into their own products, so the obligation reaches their own code. They cannot afford the architectural separation and legal review that larger firms use, so they either publish their derivative source or rebuild on permissive alternatives. The commons is genuinely useful to them and the obligation is genuinely expensive relative to their resources.
narrative_ontology:constraint_stakeholder(gpl_reciprocity_obligation__copyleft_as_restriction_reading, small_commercial_adopters, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(gpl_reciprocity_obligation__copyleft_as_restriction_reading, small_commercial_adopters, beneficiary).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(gpl_reciprocity_obligation__copyleft_as_restriction_reading, proprietary_integrators).
narrative_ontology:fixing_cost_class(gpl_reciprocity_obligation__copyleft_as_restriction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Standardizes the terms on which unrelated projects and companies can share and combine source code without bilateral negotiation, and gives contributors a reason to publish by making downstream derivatives available on the same terms.
% TRANSFER_FUNCTION: Moves source code and maintenance labor from contributors into commercial products, and moves a narrow source-release obligation back toward the commons. Value flows from contributors to the vendors who assemble, certify, and sell the integrated product; the return flow is the copyleft-covered source, not the product's margin.
% ABSENT_VOICES: Device owners who cannot exercise the source rights they nominally hold because of bootloader locks and anti-circumvention rules; contributors from small or non-lawyer communities who are never consulted about enforcement priorities; users of services built on copyleft code who never see the license. They would object to the gap between the license's stated purpose and its reachable effects, and none of them holds a seat in the conversation.
% DISAPPEARANCE_RATIONALE: The copyleft commons underwrites the kernel, toolchains, and embedded base layers of a large share of commercial software. If the obligation vanished overnight, integrators would no longer have to release derivative source: some would re-close their stacks, many contributors would lose the assurance that motivated their work, and the balance of investment between commons and proprietary layers would shift within a product cycle. The compliance industry and the service operators' exemption would both disappear as organizing facts.
% FOUNDING_PROBLEM: Contributed software was being taken into proprietary products and never returned. The license made sharing conditional: you may use and build on the code, but if you distribute a derivative, its source stays available on the same terms.
% FOUNDING_PROBLEM_CORROBORATION: The steward and many contributors attest the problem is still live, citing enclosure of upstream code in appliances and services, but they are the license's own advocates. Corroboration from outside that set is mixed: independent legal scholars document the distribution trigger's limits, database vendors moving to service-restrictive terms attest that copyleft did not reach the commercial form, enforcement litigation over the kernel attests that the obligation binds imperfectly, and integrators' own compliance programs attest that it binds at all.
narrative_ontology:disappearance_verdict(gpl_reciprocity_obligation__copyleft_as_restriction_reading, world_rearranges).
narrative_ontology:founding_problem_status(gpl_reciprocity_obligation__copyleft_as_restriction_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gpl_reciprocity_obligation__copyleft_as_restriction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gpl_reciprocity_obligation__copyleft_as_restriction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gpl_reciprocity_obligation__copyleft_as_restriction_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gpl_reciprocity_obligation__copyleft_as_restriction_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(gpl_reciprocity_obligation__copyleft_as_restriction_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(gpl_reciprocity_obligation__copyleft_as_restriction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.58: the obligation imposes real, unpaid costs (source disclosure, license inheritance, compliance engineering) on every adopter, and the source release does not return the product's value to the commons. Suppression is 0.42: alternatives exist (permissive licenses, clean-room rewrites, non-adoption), so the constraint is not coercive in the classic sense, but once a product depends on copyleft code the termination remedy is severe and the exit is a rewrite. Theater is 0.40 at the end of the interval and rising: compliance activity is increasingly procedural (notices, partial source drops, audit tooling) while the reciprocity the license's public justification promises is delivered only in the narrow derivative-work sense. Accessibility collapse is 0.55: for a derivative work the possibility of proprietary licensing collapses completely, which is the license's design, while the initial choice of stack still has alternatives. Resistance is 0.55: firms avoid copyleft, move away from it, and contributors push for permissive terms. The interval is an abstract index over the license's operational history from the early GPLv2 commons to the platform and service era; the measurement series share one time grid so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the steward's seat the obligation is a legitimate condition that protects the commons. From the integrator's seat it is a manageable compliance cost that leaves the proprietary layer intact. From the contributor's seat it is an unenforceable promise: the only thing owed back is source for the copyleft-covered portion, and enforcement depends on an organization the contributor does not control. From the small adopter's seat it is a hard constraint that can force the release of their whole product. From the service operator's seat it is simply absent. The engine computes these per-seat classifications from the declared power, exit options, and roles; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Proprietary integrators are declared beneficiaries because they collect the integrated product's value while satisfying the obligation only for copyleft-covered portions; their exit is constrained because they depend on the commons for base layers. Upstream contributors and small adopters are declared victims because the burden lands on them without a corresponding claim on the value: contributors cannot fund enforcement or relicense, and small adopters cannot afford the separation that lets large vendors comply cheaply. The two payer seats do not form a coalition: contributors want stronger reciprocity, small adopters want weaker reach, and their interests diverge even though both bear the burden. Downstream users are beneficiaries in a narrow sense (source rights they rarely exercise). Service operators sit at the beneficiary end because the distribution trigger does not reach them. The steward and the enforcement organizations are agenda setters: they administer and litigate the obligation without selling the software, and their standing depends on the license's credibility.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the obligation is coordination with incidental extraction, a hybrid of the two, or extraction wearing a coordination story. The reading's answer is the hybrid: the reciprocity function is real (the commons persists and companies do release source), but its incidence is asymmetric in ways the license's narrative does not acknowledge. The drift state records that practice has moved away from the reference frame, the reciprocity bargain, toward architectural separation and service delivery, without the steward acknowledging the movement; the AGPL's existence acknowledges only the service gap, not the separation gap. If the commons reading were right, the extraction would be incidental; if this reading is right, it is structural. The omegas name the evidence that would distinguish them: distribution trigger scope, compliance regressivity, and net fork enablement.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_location_beneficiary_assignment,
    'Is the disagreement among the kernel''s readings located in what the license does, or in who is assigned its benefits and burdens?',
    'Hold the described mechanism fixed (conditional source release on distribution) and compare each reading''s beneficiary and victim declarations and epsilon over the same arrangement; divergence in directionality rather than function indicates a distributional dispute.',
    'If the readings agree on mechanism and differ only on incidence, the kernel is a distributional contest and each reading''s classification turns on the directionality derivation; this reading''s epsilon stays high for contributors while the freedom reading''s epsilon for users stays low.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_location_beneficiary_assignment, conceptual, 'Locates sibling disagreement in beneficiary assignment rather than license mechanism.').

omega_variable(
    distribution_trigger_scope,
    'Does the reciprocity obligation reach network service provision, or only distribution of copies?',
    'Judicial interpretation of the distribution trigger plus observed adoption of service-closing terms (AGPL, SSPL) wherever service delivery is the commercial form.',
    'If service use is inside the obligation, extraction rises sharply for service operators and the beneficiary set narrows to vendors with genuine architectural separation; if outside, service operators remain structural free riders and the license''s reciprocity narrative is narrower than its reach.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(distribution_trigger_scope, empirical, 'Whether service use triggers the source-release obligation.').

omega_variable(
    compliance_burden_regressivity,
    'Is compliance cost proportional to firm size, or does it fall more heavily on small adopters than on large integrators?',
    'Compliance expenditure (counsel, engineering, audit tooling) as a share of revenue across firm sizes, compared with the architectural options available to each.',
    'If regressive, the burden concentrates on the small-adopter seat and the hybrid reading strengthens; if proportional, the cost is a uniform price of using the commons and the asymmetric-incidence claim weakens toward a coordination reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(compliance_burden_regressivity, empirical, 'Whether compliance cost falls disproportionately on smaller adopters.').

omega_variable(
    proprietary_fork_enablement,
    'Does the obligation, as enforced, enable proprietary integration more than it prevents it?',
    'Compare shipped products with proprietary layers over copyleft base layers against the counterfactual products that would have shipped fully proprietary without the license; the counterfactual is the unresolved part.',
    'If enablement dominates prevention, this reading''s claim strengthens and the commons reading''s enclosure-prevention claim weakens; if prevention dominates, this reading''s epsilon should be revised downward toward the freedom reading''s.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(proprietary_fork_enablement, empirical, 'Net effect of the obligation on proprietary integration.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gpl_reciprocity_obligation__copyleft_as_restriction_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gpl__tr_t0, gpl_reciprocity_obligation__copyleft_as_restriction_reading, theater_ratio, 0, 0.16).
narrative_ontology:measurement(gpl__tr_t5, gpl_reciprocity_obligation__copyleft_as_restriction_reading, theater_ratio, 5, 0.19).
narrative_ontology:measurement(gpl__tr_t10, gpl_reciprocity_obligation__copyleft_as_restriction_reading, theater_ratio, 10, 0.24).
narrative_ontology:measurement(gpl__tr_t15, gpl_reciprocity_obligation__copyleft_as_restriction_reading, theater_ratio, 15, 0.29).
narrative_ontology:measurement(gpl__tr_t20, gpl_reciprocity_obligation__copyleft_as_restriction_reading, theater_ratio, 20, 0.33).
narrative_ontology:measurement(gpl__tr_t25, gpl_reciprocity_obligation__copyleft_as_restriction_reading, theater_ratio, 25, 0.37).
narrative_ontology:measurement(gpl__tr_t30, gpl_reciprocity_obligation__copyleft_as_restriction_reading, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(gpl__be_t0, gpl_reciprocity_obligation__copyleft_as_restriction_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(gpl__be_t5, gpl_reciprocity_obligation__copyleft_as_restriction_reading, base_extractiveness, 5, 0.44).
narrative_ontology:measurement(gpl__be_t10, gpl_reciprocity_obligation__copyleft_as_restriction_reading, base_extractiveness, 10, 0.48).
narrative_ontology:measurement(gpl__be_t15, gpl_reciprocity_obligation__copyleft_as_restriction_reading, base_extractiveness, 15, 0.51).
narrative_ontology:measurement(gpl__be_t20, gpl_reciprocity_obligation__copyleft_as_restriction_reading, base_extractiveness, 20, 0.54).
narrative_ontology:measurement(gpl__be_t25, gpl_reciprocity_obligation__copyleft_as_restriction_reading, base_extractiveness, 25, 0.56).
narrative_ontology:measurement(gpl__be_t30, gpl_reciprocity_obligation__copyleft_as_restriction_reading, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(gpl__su_t0, gpl_reciprocity_obligation__copyleft_as_restriction_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(gpl__su_t5, gpl_reciprocity_obligation__copyleft_as_restriction_reading, suppression_requirement, 5, 0.32).
narrative_ontology:measurement(gpl__su_t10, gpl_reciprocity_obligation__copyleft_as_restriction_reading, suppression_requirement, 10, 0.35).
narrative_ontology:measurement(gpl__su_t15, gpl_reciprocity_obligation__copyleft_as_restriction_reading, suppression_requirement, 15, 0.38).
narrative_ontology:measurement(gpl__su_t20, gpl_reciprocity_obligation__copyleft_as_restriction_reading, suppression_requirement, 20, 0.4).
narrative_ontology:measurement(gpl__su_t25, gpl_reciprocity_obligation__copyleft_as_restriction_reading, suppression_requirement, 25, 0.41).
narrative_ontology:measurement(gpl__su_t30, gpl_reciprocity_obligation__copyleft_as_restriction_reading, suppression_requirement, 30, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gpl_reciprocity_obligation__copyleft_as_restriction_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(gpl_reciprocity_obligation__copyleft_as_restriction_reading, gpl_reciprocity_obligation__copyleft_as_freedom_reading).
narrative_ontology:affects_constraint(gpl_reciprocity_obligation__copyleft_as_restriction_reading, gpl_reciprocity_obligation__copyleft_as_commons_reading).

% DUAL FORMULATION NOTE:
% The GPL reciprocity obligation is one kernel with three structurally distinct readings. This reading (restriction) assigns the benefit to proprietary integrators and the burden to commons contributors and small adopters, with epsilon authored over the standing arrangement; the freedom reading assigns the benefit to downstream users, and the commons reading to the commons itself. They share the license text but not their epsilon, beneficiary sets, or classifications, so they are three constraints linked as a family rather than one constraint with a framing parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

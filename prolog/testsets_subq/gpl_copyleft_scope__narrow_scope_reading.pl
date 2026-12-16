% ============================================================================
% CONSTRAINT STORY: gpl_copyleft_scope__narrow_scope_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gpl_copyleft_scope__narrow_scope_reading, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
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
 *   constraint_id: gpl_copyleft_scope__narrow_scope_reading
 *   human_readable: GPL Section 2(b) Narrow Derivative-Work Scope
 *   domain: software_licensing/intellectual_property/open_source_governance
 *
 * SUMMARY:
 *   The GPL's reciprocal-license rule is a single persisting commitment read
 *   differently by different communities. This story is the narrow-scope
 *   reading: Section 2(b)'s 'derivative work under copyright law' reaches
 *   only works that are themselves derivative under traditional copyright
 *   doctrine, so aggregation, plugin architectures, and most dynamic linking
 *   do not trigger copyleft. The sibling strong-copyleft reading treats any
 *   combined or dynamically linked work as GPL-licensed and would author a
 *   higher epsilon with platform vendors as targets; the sibling
 *   enforcement-vacuum reading treats both as licensed plurality whose
 *   operative force depends on who enforces. The interval is thirty-five
 *   years from GPLv2's release, and all measurements share one time grid.
 *
 * KEY AGENTS:
 *   - fsf_license_stewards: agenda setter (institutional/constrained) - publishes and interprets the license text
 *   - software_freedom_conservancy: agenda setter (organized/constrained) - litigates compliance but avoids the linking boundary
 *   - commercial_integrators: beneficiary (powerful/mobile) - embed GPL components in proprietary products
 *   - proprietary_platform_vendors: beneficiary (powerful/mobile) - rely on dynamic linkage staying outside copyleft
 *   - downstream_users: beneficiary (organized/constrained) - receive mixed products without negotiating terms
 *   - copyleft_contributors: dual beneficiary/payer (moderate/constrained) - contribute expecting reciprocity
 *   - linux_kernel_maintainers: agenda setter (organized/constrained) - their enforcement choices set practice
 *   - embedded_device_manufacturers: beneficiary (organized/mobile) - ship GPL firmware with closed surroundings
 *   - device_end_users: excluded (powerless/trapped) - own locked devices but have no seat
 *   - courts_and_copyright_scholars: observer (institutional/analytical) - interpret the statutory boundary
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gpl_copyleft_scope__narrow_scope_reading, 0.42).
domain_priors:suppression_score(gpl_copyleft_scope__narrow_scope_reading, 0.15).
domain_priors:theater_ratio(gpl_copyleft_scope__narrow_scope_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gpl_copyleft_scope__narrow_scope_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(gpl_copyleft_scope__narrow_scope_reading, suppression_requirement, 0.15).
narrative_ontology:constraint_metric(gpl_copyleft_scope__narrow_scope_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gpl_copyleft_scope__narrow_scope_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(gpl_copyleft_scope__narrow_scope_reading, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gpl_copyleft_scope__narrow_scope_reading, rope).
narrative_ontology:human_readable(gpl_copyleft_scope__narrow_scope_reading, "GPL Section 2(b) Narrow Derivative-Work Scope").
narrative_ontology:topic_domain(gpl_copyleft_scope__narrow_scope_reading, "software_licensing/intellectual_property/open_source_governance").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gpl_copyleft_scope__narrow_scope_reading, 'eae3f741-2f77-4a4f-9e8d-55ad13c94525').
narrative_ontology:cs_kernel_codification('eae3f741-2f77-4a4f-9e8d-55ad13c94525', fixed_text).
narrative_ontology:cs_authority_grounding('eae3f741-2f77-4a4f-9e8d-55ad13c94525', distributed).
narrative_ontology:cs_reading_relation('eae3f741-2f77-4a4f-9e8d-55ad13c94525', gpl_copyleft_scope__strong_copyleft_reading, forecloses).
narrative_ontology:cs_reading_relation('eae3f741-2f77-4a4f-9e8d-55ad13c94525', gpl_copyleft_scope__enforcement_vacuum_reading, influences).
narrative_ontology:cs_axiom('eae3f741-2f77-4a4f-9e8d-55ad13c94525', foundational, derivative_work_requires_copyright_derivation).
narrative_ontology:cs_axiom_status(derivative_work_requires_copyright_derivation, holdable).
narrative_ontology:cs_axiom_grounding('eae3f741-2f77-4a4f-9e8d-55ad13c94525', derivative_work_requires_copyright_derivation, conventional).
narrative_ontology:cs_axiom('eae3f741-2f77-4a4f-9e8d-55ad13c94525', secondary, dynamic_linking_is_mere_aggregation).
narrative_ontology:cs_axiom_status(dynamic_linking_is_mere_aggregation, holdable).
narrative_ontology:cs_axiom_grounding('eae3f741-2f77-4a4f-9e8d-55ad13c94525', dynamic_linking_is_mere_aggregation, conventional).
narrative_ontology:cs_reference_frame('eae3f741-2f77-4a4f-9e8d-55ad13c94525', statutory_derivative_work_boundary).
narrative_ontology:cs_drift_state('eae3f741-2f77-4a4f-9e8d-55ad13c94525', contemporary_modular_software, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('eae3f741-2f77-4a4f-9e8d-55ad13c94525', '').
narrative_ontology:cs_kernel_id(gpl_copyleft_scope__narrow_scope_reading, gpl_copyleft_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gpl_copyleft_scope__narrow_scope_reading, commercial_integrators).
narrative_ontology:constraint_beneficiary(gpl_copyleft_scope__narrow_scope_reading, proprietary_platform_vendors).
narrative_ontology:constraint_beneficiary(gpl_copyleft_scope__narrow_scope_reading, downstream_users).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(gpl_copyleft_scope__narrow_scope_reading, copyleft_contributors).
narrative_ontology:constraint_beneficiary(gpl_copyleft_scope__narrow_scope_reading, embedded_device_manufacturers).
narrative_ontology:constraint_victim(gpl_copyleft_scope__narrow_scope_reading, copyleft_contributors).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Publishes the GPL text and the canonical interpretations around it, including the position that linking creates a derivative work. Pursues compliance through education, license drafting, and occasional legal action. Under the narrow reading its interpretation is largely unenforced by courts, and it can bind neither existing licensors nor independent projects; its main lever is issuing new license versions.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__narrow_scope_reading, fsf_license_stewards, agenda_setter,
    institutional, generational, constrained, global).

% Litigates and audits GPL compliance on behalf of small developers and projects. Its cases target clear copying and distribution failures rather than the dynamic-linking boundary, because that boundary is legally uncertain and expensive to litigate; it can choose which violations to pursue but cannot create precedent by itself.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__narrow_scope_reading, software_freedom_conservancy, agenda_setter,
    organized, biographical, constrained, national).

% Embed GPL components in commercial products while keeping their differentiating layers proprietary. They satisfy the obligations that attach to direct derivatives, such as notices and source for the GPL parts, and rely on the narrow boundary to avoid releasing surrounding code. Switching to permissive components or developing in-house are real but costly alternatives.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__narrow_scope_reading, commercial_integrators, beneficiary,
    powerful, biographical, mobile, global).

% Ship binary drivers, plugins, and firmware that interact with GPL kernels or libraries at arm's length. They argue that separate processes and dynamic linkage are not derivative works; if the boundary moved, their product architectures would need redesign or relicensing. Their size gives them legal resources that individual developers lack.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__narrow_scope_reading, proprietary_platform_vendors, beneficiary,
    powerful, biographical, mobile, global).

% Use devices and software that mix GPL and proprietary components. They get working products and, where available, open drivers and shared infrastructure, but they cannot inspect or modify the closed layers. Their practical choice is to use the product or leave it; they do not negotiate license terms.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__narrow_scope_reading, downstream_users, beneficiary,
    organized, biographical, constrained, global).

% Write and release code under the GPL expecting that modifications and derivative works will stay free. They gain wide reuse and a shared commons, yet under the narrow reading their code can sit inside proprietary products without reciprocal release of the surrounding layers. Leaving the license is possible but abandons the reciprocity they were seeking.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__narrow_scope_reading, copyleft_contributors, beneficiary,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(gpl_copyleft_scope__narrow_scope_reading, copyleft_contributors, payer).

% Administer a GPLv2 codebase whose size makes the linking boundary operationally decisive. They have publicly tolerated some binary modules and hold views that differ from the FSF's on what counts as a derivative work. Their enforcement choices, not a court ruling, determine whether the narrow reading holds in practice.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__narrow_scope_reading, linux_kernel_maintainers, agenda_setter,
    organized, generational, constrained, global).

% Ship GPL firmware in consumer and industrial devices. They release source for the GPL components they modify while keeping surrounding firmware closed under the narrow boundary. Their costs are compliance overhead and occasional audits; their benefit is access to a large embedded codebase.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__narrow_scope_reading, embedded_device_manufacturers, beneficiary,
    organized, biographical, mobile, global).

% Own devices running GPL-derived firmware but are not party to the license debate, and often cannot exercise source rights because the device is locked. They would have something to say about modification and repair, but they have no seat in the licensing conversation.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__narrow_scope_reading, device_end_users, excluded,
    powerless, biographical, trapped, local).

% Interpret the Copyright Act's derivative-work definition and compare the GPL's text with statutory doctrine. Courts have rarely addressed linking, so scholars carry much of the interpretive weight; their analysis can shift the boundary without either the FSF or vendors controlling it.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__narrow_scope_reading, courts_and_copyright_scholars, observer,
    institutional, generational, analytical, national).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes one standardized reciprocal-license vocabulary so independently authored code can be combined, reused, and redistributed without per-transaction negotiation, and fixes a predictable line between derivative and aggregate works so mixed GPL and proprietary codebases can be assembled and shipped.
% TRANSFER_FUNCTION: Moves source code and derivative-work obligations from parties who directly modify GPL code into the commons, while leaving independently authored proprietary layers with their originators; the value of GPL components also flows into commercial products and to their users.
% ABSENT_VOICES: Device end-users who cannot exercise source rights over locked firmware, contributors in projects without enforcement capacity, and future maintainers who inherit a boundary they did not negotiate. Strong-copyleft advocates are present in the debate but are structurally outvoted in practice by the enforcement vacuum.
% DISAPPEARANCE_RATIONALE: If the narrow reading vanished overnight and all linking triggered copyleft, proprietary platform vendors would restructure or reduce their use of GPL components, distributions would re-audit their stacks, and a wave of relicensing would follow; the software supply chain is organized around the current boundary.
% FOUNDING_PROBLEM: Early free software needed a legal mechanism that kept improvements to shared code in the commons without forbidding commercial use or requiring every downstream use to be licensed; copyleft was designed to use copyright against enclosure.
% FOUNDING_PROBLEM_CORROBORATION: The FSF attests the problem is still live and that linking should be covered; Linux kernel maintainers, independent copyright scholars, and the sparse court record attest that the derivative-work line follows traditional doctrine; no court has ruled on dynamic linking, so the practice of the projects themselves is the strongest corroboration outside the benefiting parties.
narrative_ontology:disappearance_verdict(gpl_copyleft_scope__narrow_scope_reading, world_rearranges).
narrative_ontology:founding_problem_status(gpl_copyleft_scope__narrow_scope_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gpl_copyleft_scope__narrow_scope_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gpl_copyleft_scope__narrow_scope_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gpl_copyleft_scope__narrow_scope_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gpl_copyleft_scope__narrow_scope_reading_tests).
:- end_tests(gpl_copyleft_scope__narrow_scope_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness is moderate (0.42) rather than near-zero: even under the narrow reading the GPL forces source disclosure and GPL licensing for direct derivative works, so this is not a permissive license. Suppression is low (0.15) because exit is genuinely available through other licenses, other components, or in-house development, and no party is coerced into using GPL code. Theater is moderate (0.28): notices, SPDX tags, and compliance audits are real activities, but most address distribution formalities rather than the linking boundary that determines scope. Accessibility collapse (0.35) and resistance (0.30) reflect live alternatives and active copyleft advocacy. The measurement series rises over the interval as commercial dependence on GPL components grew and compliance programs expanded.
 *
 * PERSPECTIVAL GAP:
 *   From commercial integrators and platform vendors the same rule looks like a well-functioning standard that makes high-quality components usable without destroying product differentiation. From copyleft contributors it looks like a broken reciprocity: their code travels into proprietary products without the surrounding layers returning. From the FSF it looks like an unenforced interpretation of a license it authored. From device end-users it looks like a locked product they cannot repair. The engine computes per-seat divergence from the structural data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Commercial integrators, platform vendors, and downstream users are declared beneficiaries, so their directionality sits toward the beneficiary end and their effective extraction is damped. Copyleft contributors are dual-positioned: they benefit from wide adoption and the commons, yet bear the defeated expectation of reciprocal release, which is why they carry a secondary payer role and why their directionality should not collapse to the beneficiary end. The FSF and courts are not in the beneficiary or victim arrays; their directionality comes from power and exit structure. Device end-users are excluded and trapped, nearest the target end.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification would be mislabeled if this story treated the GPL as pure extraction because commercial firms capture value, or as pure coordination because the license is voluntary. The structural data show a real coordination function (standardized reciprocal terms enabling mixed codebases) with a genuine asymmetry at the boundary; the beneficiary/victim ambiguity omega keeps the question open rather than resolving it by metric choice. The R5 mismatch check reads founding_problem_status 'contested' against disappearance_verdict 'world_rearranges', so no dead-origin zombie flag is asserted.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Is this constraint the narrow-scope reading of the GPL copyleft-scope kernel, and where does the disagreement with its sibling readings sit?',
    'Compare this story''s structural data with the strong_copyleft_reading and enforcement_vacuum_reading stories; the disagreement is located at the derivative-work boundary for dynamic linking, plugin architectures, and aggregation.',
    'If the strong reading were adopted, the same code-coupling patterns would count as derivative works, raising extractiveness and making platform vendors targets rather than beneficiaries; if the enforcement-vacuum reading were adopted, the operative constraint would depend on which community has enforcement capacity in a given ecosystem.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-reading provenance: one reading of gpl_copyleft_scope with siblings named and the disagreement located.').

omega_variable(
    dynamic_linking_derivative_status,
    'Does dynamic linking or a plugin architecture create a derivative work under copyright law?',
    'A court ruling applying GPL Section 2(b) to a specific linking pattern, or statutory clarification of the derivative-work definition for software.',
    'If linking is derivative, this reading collapses toward the strong copyleft reading and the beneficiary/target structure inverts for platform vendors; if not, the narrow reading is confirmed.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(dynamic_linking_derivative_status, empirical, 'Whether dynamic linking falls inside the derivative-work boundary.').

omega_variable(
    enforcement_capacity_dependence,
    'Does the operative constraint depend on which interpretive community has enforcement capacity in a given ecosystem?',
    'Compare compliance outcomes between FSF-aligned projects and industry-dominated ecosystems, and count enforcement actions aimed at linking patterns.',
    'If enforcement capacity determines outcomes, the enforcement-vacuum reading better describes practice and this reading is one licensed interpretation among others.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_capacity_dependence, empirical, 'Whether actual copyleft scope is set by enforcement capacity rather than doctrine.').

omega_variable(
    beneficiary_victim_ambiguity,
    'Are copyleft contributors net beneficiaries of the narrow boundary or its cost-bearers?',
    'Track contributor retention and project adoption under narrow versus strong enforcement regimes, and survey contributor expectations about reciprocal release.',
    'If contributors are net beneficiaries, the constraint is closer to pure coordination; if they bear asymmetric costs, the same metrics describe a tangled rope or snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_victim_ambiguity, conceptual, 'Whether the narrow boundary is coordination or asymmetric extraction for copyleft contributors.').

omega_variable(
    license_text_version_scope,
    'Is this constraint about GPLv2 Section 2(b) specifically or the broader copyleft family?',
    'Fix the license version and text: GPLv2 Section 2(b) speaks of ''derivative work under copyright law'', while GPLv3 uses ''based on the Program'' and adds installation and anti-tivoization terms.',
    'Different texts may yield different boundaries for linking and different stakeholder sets; this story stays valid for GPLv2-style wording.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(license_text_version_scope, empirical, 'License-version scope of the derivative-work boundary.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gpl_copyleft_scope__narrow_scope_reading, 0, 35).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gpl__tr_t0, gpl_copyleft_scope__narrow_scope_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(gpl__tr_t7, gpl_copyleft_scope__narrow_scope_reading, theater_ratio, 7, 0.14).
narrative_ontology:measurement(gpl__tr_t14, gpl_copyleft_scope__narrow_scope_reading, theater_ratio, 14, 0.18).
narrative_ontology:measurement(gpl__tr_t21, gpl_copyleft_scope__narrow_scope_reading, theater_ratio, 21, 0.22).
narrative_ontology:measurement(gpl__tr_t28, gpl_copyleft_scope__narrow_scope_reading, theater_ratio, 28, 0.26).
narrative_ontology:measurement(gpl__tr_t35, gpl_copyleft_scope__narrow_scope_reading, theater_ratio, 35, 0.28).

% Extraction over time
narrative_ontology:measurement(gpl__be_t0, gpl_copyleft_scope__narrow_scope_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(gpl__be_t7, gpl_copyleft_scope__narrow_scope_reading, base_extractiveness, 7, 0.33).
narrative_ontology:measurement(gpl__be_t14, gpl_copyleft_scope__narrow_scope_reading, base_extractiveness, 14, 0.36).
narrative_ontology:measurement(gpl__be_t21, gpl_copyleft_scope__narrow_scope_reading, base_extractiveness, 21, 0.39).
narrative_ontology:measurement(gpl__be_t28, gpl_copyleft_scope__narrow_scope_reading, base_extractiveness, 28, 0.41).
narrative_ontology:measurement(gpl__be_t35, gpl_copyleft_scope__narrow_scope_reading, base_extractiveness, 35, 0.42).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(gpl_copyleft_scope__narrow_scope_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gpl_copyleft_scope__narrow_scope_reading, information_standard).
narrative_ontology:affects_constraint(gpl_copyleft_scope__narrow_scope_reading, gpl_copyleft_scope__strong_copyleft_reading).
narrative_ontology:affects_constraint(gpl_copyleft_scope__narrow_scope_reading, gpl_copyleft_scope__enforcement_vacuum_reading).

% DUAL FORMULATION NOTE:
% The GPL copyleft-scope kernel decomposes into three readings: narrow scope (this story, moderate epsilon), strong copyleft (higher epsilon, linking as derivative), and enforcement vacuum (effective constraint set by enforcement capacity). The readings share the same license text but differ in the derivative-work boundary and in which community's enforcement determines practice; they are linked rather than merged because their epsilon values and beneficiary structures differ.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

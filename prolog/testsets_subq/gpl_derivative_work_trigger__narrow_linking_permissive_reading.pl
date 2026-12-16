% ============================================================================
% CONSTRAINT STORY: gpl_derivative_work_trigger__narrow_linking_permissive_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gpl_derivative_work_trigger__narrow_linking_permissive_reading, []).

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
 *   constraint_id: gpl_derivative_work_trigger__narrow_linking_permissive_reading
 *   human_readable: GPL Derivative-Work Trigger under the Narrow Linking Reading (linking as mere aggregation)
 *   domain: legal/software-licensing
 *
 * SUMMARY:
 *   This constraint is the narrow linking reading of the GPL derivative-work
 *   trigger: combining a GPL-licensed component with proprietary code by
 *   linking (static or dynamic) is mere aggregation, so copyleft obligations
 *   attach only when a party modifies the GPL code itself. In operation the
 *   arrangement is a wall around proprietary modules. Vendors can embed GPL
 *   components in products whose own source stays closed, publishing
 *   corresponding source for the GPL portions alone. Users of those modules
 *   get no source-availability guarantee for the parts they actually depend
 *   on, and the FSF's propagation goal is structurally frustrated. The
 *   claimed type is tangled_rope: the boundary performs a real coordination
 *   function (a predictable rule for combining independently developed
 *   software) and simultaneously moves commons labor into proprietary
 *   products without reciprocity, while requiring copyright enforcement to
 *   hold.
 *
 * KEY AGENTS:
 *   - fsf_copyleft_stewards: agenda setter (institutional/constrained) â administers the license whose propagation goal the boundary frustrates
 *   - proprietary_module_vendors: primary beneficiary (powerful/mobile) â captures commons labor without reciprocal disclosure
 *   - embedded_device_manufacturers: beneficiary (institutional/constrained) â depends on the wall for closed firmware stacks
 *   - gpl_component_authors: payer (moderate/constrained) â commons labor enters proprietary products without reciprocity
 *   - proprietary_module_users: payer (powerless/trapped) â lose source availability for the modules they depend on
 *   - appellate_courts: analytical observer (institutional/analytical) â could convert this reading into an enforceable rule
 *   - open_source_compliance_officers: analytical observer (organized/analytical) â operate the boundary as an administrative rule
 *   - end_user_freedom_advocates: excluded (organized/constrained) â would object but has no standing
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gpl_derivative_work_trigger__narrow_linking_permissive_reading, 0.55).
domain_priors:suppression_score(gpl_derivative_work_trigger__narrow_linking_permissive_reading, 0.45).
domain_priors:theater_ratio(gpl_derivative_work_trigger__narrow_linking_permissive_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gpl_derivative_work_trigger__narrow_linking_permissive_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(gpl_derivative_work_trigger__narrow_linking_permissive_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(gpl_derivative_work_trigger__narrow_linking_permissive_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gpl_derivative_work_trigger__narrow_linking_permissive_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(gpl_derivative_work_trigger__narrow_linking_permissive_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gpl_derivative_work_trigger__narrow_linking_permissive_reading, tangled_rope).
narrative_ontology:human_readable(gpl_derivative_work_trigger__narrow_linking_permissive_reading, "GPL Derivative-Work Trigger under the Narrow Linking Reading (linking as mere aggregation)").
narrative_ontology:topic_domain(gpl_derivative_work_trigger__narrow_linking_permissive_reading, "legal/software-licensing").

domain_priors:requires_active_enforcement(gpl_derivative_work_trigger__narrow_linking_permissive_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gpl_derivative_work_trigger__narrow_linking_permissive_reading, '85fa8376-5c20-4f17-8278-6bc5d599456e').
narrative_ontology:cs_kernel_codification('85fa8376-5c20-4f17-8278-6bc5d599456e', fixed_text).
narrative_ontology:cs_authority_grounding('85fa8376-5c20-4f17-8278-6bc5d599456e', practice).
narrative_ontology:cs_interpretation_layer_present('85fa8376-5c20-4f17-8278-6bc5d599456e').
narrative_ontology:cs_reading_relation('85fa8376-5c20-4f17-8278-6bc5d599456e', gpl_derivative_work_trigger__broad_copyleft_reading, forecloses).
narrative_ontology:cs_reading_relation('85fa8376-5c20-4f17-8278-6bc5d599456e', gpl_derivative_work_trigger__interface_boundary_reading, influences).
narrative_ontology:cs_axiom('85fa8376-5c20-4f17-8278-6bc5d599456e', foundational, linking_is_mere_aggregation).
narrative_ontology:cs_axiom_status(linking_is_mere_aggregation, holdable).
narrative_ontology:cs_axiom_grounding('85fa8376-5c20-4f17-8278-6bc5d599456e', linking_is_mere_aggregation, conventional).
narrative_ontology:cs_axiom('85fa8376-5c20-4f17-8278-6bc5d599456e', foundational, copyleft_trigger_requires_modification_of_gpl_code).
narrative_ontology:cs_axiom_status(copyleft_trigger_requires_modification_of_gpl_code, holdable).
narrative_ontology:cs_axiom_grounding('85fa8376-5c20-4f17-8278-6bc5d599456e', copyleft_trigger_requires_modification_of_gpl_code, conventional).
narrative_ontology:cs_axiom('85fa8376-5c20-4f17-8278-6bc5d599456e', secondary, source_availability_limited_to_gpl_components).
narrative_ontology:cs_axiom_status(source_availability_limited_to_gpl_components, holdable).
narrative_ontology:cs_axiom_grounding('85fa8376-5c20-4f17-8278-6bc5d599456e', source_availability_limited_to_gpl_components, instrumental).
narrative_ontology:cs_reference_frame('85fa8376-5c20-4f17-8278-6bc5d599456e', mere_aggregation_boundary).
narrative_ontology:cs_drift_state('85fa8376-5c20-4f17-8278-6bc5d599456e', contemporary_embedded_and_service_era, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('85fa8376-5c20-4f17-8278-6bc5d599456e', '').
narrative_ontology:cs_kernel_id(gpl_derivative_work_trigger__narrow_linking_permissive_reading, gpl_derivative_work_trigger).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gpl_derivative_work_trigger__narrow_linking_permissive_reading, proprietary_module_vendors).
narrative_ontology:constraint_beneficiary(gpl_derivative_work_trigger__narrow_linking_permissive_reading, embedded_device_manufacturers).
narrative_ontology:constraint_victim(gpl_derivative_work_trigger__narrow_linking_permissive_reading, gpl_component_authors).
narrative_ontology:constraint_victim(gpl_derivative_work_trigger__narrow_linking_permissive_reading, proprietary_module_users).
narrative_ontology:constraint_vindicates(gpl_derivative_work_trigger__narrow_linking_permissive_reading, mere_aggregation_doctrine).
narrative_ontology:constraint_vindicates(gpl_derivative_work_trigger__narrow_linking_permissive_reading, copyright_limited_to_derivative_works).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Authors and publishes the license text, issues interpretive guidance, and pursues compliance against violators. Under this reading its propagation goal is structurally frustrated: the boundary it administers lets proprietary modules combine with GPL code without disclosure, so the source freedom it intends to spread stops at the link. It can reinterpret or revise the license (as GPLv3 did) but cannot unilaterally bind courts, vendors, or the installed base.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__narrow_linking_permissive_reading, fsf_copyleft_stewards, agenda_setter,
    institutional, generational, constrained, global).

% Ship products containing GPL components alongside closed modules. Under the aggregation boundary they obtain the use of commons labor without publishing their own source, and their compliance cost is confined to the GPL portions they distribute. They could relicense or reimplement, but the boundary is cheaper, and they fund compliance programs that keep it stable and predictable.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__narrow_linking_permissive_reading, proprietary_module_vendors, beneficiary,
    powerful, biographical, mobile, global).

% Build firmware and device stacks from a GPL kernel plus proprietary drivers and applications. The wall lets them ship devices whose source obligations stop at the kernel boundary; they bear real compliance cost (publishing GPL source, notices, written offers) and depend on the boundary holding, since full disclosure of the proprietary stack would be commercially ruinous.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__narrow_linking_permissive_reading, embedded_device_manufacturers, beneficiary,
    institutional, generational, constrained, global).

% Write and maintain the GPL code that vendors aggregate. Under this reading their work enters proprietary products without reciprocal source, and their only leverage is the modification trigger, which does not reach an aggregating distributor. They can move to a permissive license (surrendering copyleft) or accept the boundary; enforcement is expensive and rarely puts them in the negotiation.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__narrow_linking_permissive_reading, gpl_component_authors, payer,
    moderate, biographical, constrained, global).

% Own and depend on devices whose proprietary modules ship without source. Under the aggregation boundary they receive no source-availability guarantee for the parts most likely to be abandoned, insecure, or unrepairable; they cannot inspect or modify those modules, and their exit is to buy a different device, which usually has the same structure.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__narrow_linking_permissive_reading, proprietary_module_users, payer,
    powerless, biographical, trapped, global).

% Audit distributions, produce SBOMs and source offers, and negotiate with vendors. They treat the boundary as the operational rule and advise both sides; their work is where performative compliance shows up, since a program can be process-complete and functionally thin.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__narrow_linking_permissive_reading, open_source_compliance_officers, observer,
    organized, biographical, analytical, national).

% Adjudicate copyright claims that would fix the boundary. They have no license-administration role but can convert a reading into an enforceable rule; the record on derivative-work scope in software is thin, so the boundary remains largely unadjudicated and is settled in practice instead.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__narrow_linking_permissive_reading, appellate_courts, observer,
    institutional, generational, analytical, national).

% Argue that users should receive source for the software running on their devices. They have no standing in license enforcement and are not part of vendor-steward negotiations; their objection that the wall turns a reciprocal commons into a free input and denies users repair and audit is structurally absent from the conversation that sets the boundary.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__narrow_linking_permissive_reading, end_user_freedom_advocates, excluded,
    organized, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(gpl_derivative_work_trigger__narrow_linking_permissive_reading, proprietary_module_vendors).
narrative_ontology:fixing_cost_class(gpl_derivative_work_trigger__narrow_linking_permissive_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, predictable legal boundary for combining independently developed software: a common code commons with stated terms about what flows back, reducing per-transaction negotiation and enabling GPL components and proprietary modules to interoperate under known rules.
% TRANSFER_FUNCTION: Moves source-code labor from GPL component authors into proprietary products without reciprocal publication, and moves the source-availability guarantee away from users of those products; vendors convert unpaid commons labor into proprietary product value while publishing only the GPL portions.
% ABSENT_VOICES: Users of the proprietary modules, who bear the loss of source availability, have no practical seat in license interpretation; copyleft advocates arguing for broad propagation are excluded from the enforcement decisions that define the boundary. They would object that the wall converts a reciprocal commons into a free input and leaves them unable to audit or repair what they own.
% DISAPPEARANCE_RATIONALE: If the boundary vanished, proprietary vendors' product strategies (embedded stacks, module distribution, closed firmware) would have to be rebuilt around relicensing or full disclosure; the compliance industry and the license's interpretive apparatus would lose their central function; device economics and the open-core business model would reorganize. The arrangements of many parties depend on the boundary existing in some form.
% FOUNDING_PROBLEM: Copyright law gave no clear answer for combined works: developers wanted to share code while keeping some downstream uses proprietary, and integrators needed to know when combining components created a derivative work and triggered disclosure.
% FOUNDING_PROBLEM_CORROBORATION: The FSF attests the problem is live but reads it as propagation (source must flow to the combined work); proprietary vendors and many legal commentators attest it was solved by the aggregation boundary. Independent legal scholarship, settlement terms from enforcement actions, and vendor compliance filings corroborate that the boundary remains genuinely undecided. No single source outside the benefiting parties confirms either status.
narrative_ontology:disappearance_verdict(gpl_derivative_work_trigger__narrow_linking_permissive_reading, world_rearranges).
narrative_ontology:founding_problem_status(gpl_derivative_work_trigger__narrow_linking_permissive_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gpl_derivative_work_trigger__narrow_linking_permissive_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gpl_derivative_work_trigger__narrow_linking_permissive_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gpl_derivative_work_trigger__narrow_linking_permissive_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gpl_derivative_work_trigger__narrow_linking_permissive_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(gpl_derivative_work_trigger__narrow_linking_permissive_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(gpl_derivative_work_trigger__narrow_linking_permissive_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.55: the arrangement produces genuine coordination while transferring the value of GPL labor to vendors who do not reciprocate, and withdrawing source availability from the people who use the resulting modules. Suppression is 0.45 rather than higher because the boundary mostly runs by voluntary compliance and because alternatives (permissive components, reimplementation, commercial licensing) exist, though at real cost. Theater is 0.30: the legal work is substantive, but a visible share of compliance activity is process-complete and functionally thin (notices, source offers for unchanged kernel trees, programs whose output is never audited). Accessibility collapse is 0.40 and resistance 0.55, reflecting that copyleft advocates actively contest the boundary while practical alternatives remain. The temporal series share one time grid across all three metrics: extractiveness rises as embedded and mobile deployment matured, theater falls as compliance became real work rather than rhetoric, and enforcement capacity rose then plateaued as the compliance industry professionalized. Claim and metrics are authored independently; the engine's per-seat computation, not this claim, adjudicates the type.
 *
 * PERSPECTIVAL GAP:
 *   From the vendor seat the boundary is straightforward coordination: a clear rule that lets teams combine components without open-ending their product. From the commons-authors seat the same structure is extraction: their code is used, their license's reciprocity does not travel with it, and the only enforcement lever is modification they do not control. From the user seat the constraint is close to pure loss of source availability with no compensating participation. The engine computes these divergences from the structural data; the authored claim does not settle them.
 *
 * DIRECTIONALITY LOGIC:
 *   Proprietary module vendors and embedded device manufacturers are the beneficiaries of the boundary: they take GPL code in and publish little back, and their exit is comparatively mobile (they could relicense or reimplement). GPL component authors are targets of the arrangement even though they are not its administrators: their work is aggregated away without reciprocity, and their exit is constrained by adoption economics. Proprietary module users are the most trapped targets: they bear the loss of source for the software on their devices and cannot practically exit the device ecosystem. The FSF sits as agenda setter with a mixed position: it sets the terms but its own goal is defeated by the boundary's operation, which is why the steward seat should not compute as a pure beneficiary.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was uncertainty about when combining components creates a derivative work. This reading holds that the aggregation boundary resolves it, which would make the propagation machinery largely vestigial for linked deployments. The FSF's continuing enforcement and interpretive activity testifies that the mandate is not considered dead by its steward, while vendor practice treats the boundary as settled. The contested status is thus honest rather than a declaration of mandatrophy: the apparatus persists and is actively maintained, but its propagation function does not reach the deployments where most GPL code now runs.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_divergence_location,
    'This constraint is one reading (narrow_linking_permissive_reading) of kernel gpl_derivative_work_trigger; where exactly do the readings diverge structurally?',
    'Structured comparison against siblings broad_copyleft_reading and interface_boundary_reading: is the disagreement in the statutory scope of derivative work, in the normative goal of copyleft, or in the factual question of how tightly linked modules interact?',
    'If the divergence is statutory scope, the kernel is legal-interpretive and resolvable by evidence about coupling and statutory meaning; if normative, the readings are preference positions that facts cannot settle and the classification should reflect a values split rather than an empirical one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_divergence_location, conceptual, 'Where the three readings of the GPL derivative-work kernel actually diverge').

omega_variable(
    aggregation_boundary_stability,
    'Does the aggregation boundary survive plugin architectures, loadable kernel modules, containers, and service delivery?',
    'Technical analysis of inter-module coupling at each boundary type, combined with the court record on derivative-work scope in software.',
    'If the boundary is unstable under tight coupling, the wall is porous and the measured extractiveness of the arrangement should rise; if stable, the reading''s coordination claim is stronger.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(aggregation_boundary_stability, empirical, 'Whether mere aggregation remains a coherent boundary under modern coupling').

omega_variable(
    source_loss_quantification,
    'How much source availability do users actually lose under the narrow reading?',
    'Audit of shipped devices: what fraction of running code has corresponding source available, and how much of the missing fraction is the proprietary modules users most depend on.',
    'If the proprietary portion is small or peripheral, the user-facing harm is small and the arrangement is closer to rope at that seat; if large, the payer classification dominates.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(source_loss_quantification, empirical, 'Measuring the source-availability gap borne by users of proprietary modules').

omega_variable(
    enforcement_asymmetry,
    'Is the boundary enforced symmetrically across vendors, or mainly against small actors?',
    'Survey of compliance actions, settlements, and termination notices by size of target, plus comparison with the resources of the license steward.',
    'If enforcement concentrates on the powerless, the arrangement is snare-like at those seats regardless of the claimed coordination function; if symmetric, the tangled-rope reading holds across seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_asymmetry, empirical, 'Whether the boundary''s enforcement falls evenly or on the weakest parties').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gpl_derivative_work_trigger__narrow_linking_permissive_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gpl__tr_t0, gpl_derivative_work_trigger__narrow_linking_permissive_reading, theater_ratio, 0, 0.45).
narrative_ontology:measurement(gpl__tr_t5, gpl_derivative_work_trigger__narrow_linking_permissive_reading, theater_ratio, 5, 0.4).
narrative_ontology:measurement(gpl__tr_t10, gpl_derivative_work_trigger__narrow_linking_permissive_reading, theater_ratio, 10, 0.35).
narrative_ontology:measurement(gpl__tr_t15, gpl_derivative_work_trigger__narrow_linking_permissive_reading, theater_ratio, 15, 0.32).
narrative_ontology:measurement(gpl__tr_t20, gpl_derivative_work_trigger__narrow_linking_permissive_reading, theater_ratio, 20, 0.3).
narrative_ontology:measurement(gpl__tr_t25, gpl_derivative_work_trigger__narrow_linking_permissive_reading, theater_ratio, 25, 0.3).
narrative_ontology:measurement(gpl__tr_t30, gpl_derivative_work_trigger__narrow_linking_permissive_reading, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(gpl__be_t0, gpl_derivative_work_trigger__narrow_linking_permissive_reading, base_extractiveness, 0, 0.32).
narrative_ontology:measurement(gpl__be_t5, gpl_derivative_work_trigger__narrow_linking_permissive_reading, base_extractiveness, 5, 0.4).
narrative_ontology:measurement(gpl__be_t10, gpl_derivative_work_trigger__narrow_linking_permissive_reading, base_extractiveness, 10, 0.46).
narrative_ontology:measurement(gpl__be_t15, gpl_derivative_work_trigger__narrow_linking_permissive_reading, base_extractiveness, 15, 0.5).
narrative_ontology:measurement(gpl__be_t20, gpl_derivative_work_trigger__narrow_linking_permissive_reading, base_extractiveness, 20, 0.53).
narrative_ontology:measurement(gpl__be_t25, gpl_derivative_work_trigger__narrow_linking_permissive_reading, base_extractiveness, 25, 0.54).
narrative_ontology:measurement(gpl__be_t30, gpl_derivative_work_trigger__narrow_linking_permissive_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(gpl__su_t0, gpl_derivative_work_trigger__narrow_linking_permissive_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(gpl__su_t5, gpl_derivative_work_trigger__narrow_linking_permissive_reading, suppression_requirement, 5, 0.28).
narrative_ontology:measurement(gpl__su_t10, gpl_derivative_work_trigger__narrow_linking_permissive_reading, suppression_requirement, 10, 0.35).
narrative_ontology:measurement(gpl__su_t15, gpl_derivative_work_trigger__narrow_linking_permissive_reading, suppression_requirement, 15, 0.42).
narrative_ontology:measurement(gpl__su_t20, gpl_derivative_work_trigger__narrow_linking_permissive_reading, suppression_requirement, 20, 0.46).
narrative_ontology:measurement(gpl__su_t25, gpl_derivative_work_trigger__narrow_linking_permissive_reading, suppression_requirement, 25, 0.48).
narrative_ontology:measurement(gpl__su_t30, gpl_derivative_work_trigger__narrow_linking_permissive_reading, suppression_requirement, 30, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gpl_derivative_work_trigger__narrow_linking_permissive_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(gpl_derivative_work_trigger__narrow_linking_permissive_reading, gpl_derivative_work_trigger__broad_copyleft_reading).
narrative_ontology:affects_constraint(gpl_derivative_work_trigger__narrow_linking_permissive_reading, gpl_derivative_work_trigger__interface_boundary_reading).

% DUAL FORMULATION NOTE:
% The kernel gpl_derivative_work_trigger decomposes into three readings: broad_copyleft (linking creates a derivative work), interface_boundary (clean API boundaries are non-derivative even under tight coupling), and narrow_linking_permissive (linking is aggregation; only modification triggers). Each is a separate constraint with its own epsilon, beneficiary/victim structure, and type; the family shares the kernel text but not the constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

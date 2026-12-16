% ============================================================================
% CONSTRAINT STORY: gpl_derivative_work_trigger__interface_boundary_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gpl_derivative_work_trigger__interface_boundary_reading, []).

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
 *   constraint_id: gpl_derivative_work_trigger__interface_boundary_reading
 *   human_readable: GPL Derivative-Work Trigger: Interface-Boundary Reading
 *   domain: legal/software-licensing
 *
 * SUMMARY:
 *   This story is one reading of the contested kernel
 *   gpl_derivative_work_trigger. The GPL says a 'work based on the Program'
 *   must be licensed as a whole to anyone who receives it, but does not say
 *   where one work ends and another begins; the readings instantiate
 *   structurally different constraints from the same text. THIS reading
 *   (interface_boundary_reading) holds that a documented, stable, semantic
 *   API boundary separates works even when the two sides are tightly coupled
 *   at runtime, so aggregation across that boundary is not derivation. The
 *   sibling readings are broad_copyleft_reading (linking, even dynamic,
 *   creates a derivative work, so the whole linked product must be
 *   source-disclosed) and narrow_linking_permissive_reading (linking is
 *   aggregation, not derivation; only modifications to GPL code trigger
 *   obligations). Their epsilon values differ by design: the broad reading's
 *   disclosure obligation reaches the entire linked product (high
 *   extraction), the narrow reading reaches almost nothing beyond direct
 *   modification (low extraction), and this reading sits between them with a
 *   boundary test that must be administered case by case. The structure
 *   authored here is a scaffold: modular mixing is licensed under conditions
 *   meant to preserve the user's ability to replace the free half (relinking,
 *   reverse engineering for debugging, license-version upgrade), i.e., under
 *   a sunset whose enforcement is the open question recorded in the omegas.
 *   Per the epsilon-invariance principle, the kernel contest is documented in
 *   omegas and in commentary.kernel_context, not folded into the metrics.
 *
 * KEY AGENTS:
 *   - ecosystem_integrators: primary beneficiary (organized/mobile) â commercial vendors whose proprietary components compose with GPL code behind public interfaces
 *   - copyleft_project_maintainers: beneficiary (moderate/constrained) â stewards of the GPL components whose adoption depends on integrability
 *   - users_expecting_full_source: target (powerless/constrained) â end users who receive a binary in which only the GPL half is inspectable
 *   - copyleft_committed_contributors: target (powerless/identity_locked) â authors whose reciprocal expectation is not returned across the boundary
 *   - free_software_foundation: agenda setter (institutional/constrained) â publishes and defends the license text and its interpretive guidance
 *   - gpl_compliance_officers: agenda setter (moderate/constrained) â operationalize the boundary through scanning, SBOMs, and counsel
 *   - courts_and_copyright_regulators: analytical observer (institutional/analytical) â adjudicate the work boundary when disputes reach them
 *   - linker_toolchain_developers: excluded (moderate/constrained) â implement the technical boundary but have no seat in its legal interpretation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gpl_derivative_work_trigger__interface_boundary_reading, 0.45).
domain_priors:suppression_score(gpl_derivative_work_trigger__interface_boundary_reading, 0.42).
domain_priors:theater_ratio(gpl_derivative_work_trigger__interface_boundary_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gpl_derivative_work_trigger__interface_boundary_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(gpl_derivative_work_trigger__interface_boundary_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(gpl_derivative_work_trigger__interface_boundary_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gpl_derivative_work_trigger__interface_boundary_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(gpl_derivative_work_trigger__interface_boundary_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gpl_derivative_work_trigger__interface_boundary_reading, scaffold).
narrative_ontology:human_readable(gpl_derivative_work_trigger__interface_boundary_reading, "GPL Derivative-Work Trigger: Interface-Boundary Reading").
narrative_ontology:topic_domain(gpl_derivative_work_trigger__interface_boundary_reading, "legal/software-licensing").

domain_priors:requires_active_enforcement(gpl_derivative_work_trigger__interface_boundary_reading).
narrative_ontology:has_sunset_clause(gpl_derivative_work_trigger__interface_boundary_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gpl_derivative_work_trigger__interface_boundary_reading, '60ecc751-565d-48a8-a109-1ddbfdec91c0').
narrative_ontology:cs_kernel_codification('60ecc751-565d-48a8-a109-1ddbfdec91c0', fixed_text).
narrative_ontology:cs_authority_grounding('60ecc751-565d-48a8-a109-1ddbfdec91c0', practice).
narrative_ontology:cs_interpretation_layer_present('60ecc751-565d-48a8-a109-1ddbfdec91c0').
narrative_ontology:cs_reading_relation('60ecc751-565d-48a8-a109-1ddbfdec91c0', gpl_derivative_work_trigger__broad_copyleft_reading, forecloses).
narrative_ontology:cs_reading_relation('60ecc751-565d-48a8-a109-1ddbfdec91c0', gpl_derivative_work_trigger__narrow_linking_permissive_reading, influences).
narrative_ontology:cs_axiom('60ecc751-565d-48a8-a109-1ddbfdec91c0', foundational, interface_boundary_defines_work_identity).
narrative_ontology:cs_axiom_status(interface_boundary_defines_work_identity, holdable).
narrative_ontology:cs_axiom_grounding('60ecc751-565d-48a8-a109-1ddbfdec91c0', interface_boundary_defines_work_identity, conventional).
narrative_ontology:cs_axiom('60ecc751-565d-48a8-a109-1ddbfdec91c0', foundational, reciprocity_follows_distributed_expression).
narrative_ontology:cs_axiom_status(reciprocity_follows_distributed_expression, holdable).
narrative_ontology:cs_axiom_grounding('60ecc751-565d-48a8-a109-1ddbfdec91c0', reciprocity_follows_distributed_expression, deontological).
narrative_ontology:cs_reference_frame('60ecc751-565d-48a8-a109-1ddbfdec91c0', interface_boundary_separates_works).
narrative_ontology:cs_drift_state('60ecc751-565d-48a8-a109-1ddbfdec91c0', contemporary_modular_stack_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('60ecc751-565d-48a8-a109-1ddbfdec91c0', '').
narrative_ontology:cs_kernel_id(gpl_derivative_work_trigger__interface_boundary_reading, gpl_derivative_work_trigger).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gpl_derivative_work_trigger__interface_boundary_reading, ecosystem_integrators).
narrative_ontology:constraint_beneficiary(gpl_derivative_work_trigger__interface_boundary_reading, copyleft_project_maintainers).
narrative_ontology:constraint_victim(gpl_derivative_work_trigger__interface_boundary_reading, users_expecting_full_source).
narrative_ontology:constraint_victim(gpl_derivative_work_trigger__interface_boundary_reading, copyleft_committed_contributors).
narrative_ontology:constraint_vindicates(gpl_derivative_work_trigger__interface_boundary_reading, interface_boundary_separation_doctrine).
narrative_ontology:constraint_vindicates(gpl_derivative_work_trigger__interface_boundary_reading, modular_interoperability_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Commercial vendors that ship proprietary components alongside GPL code behind documented interfaces: appliance and device makers, database and platform vendors, plugin ecosystems. They receive the use of community-written code without disclosing their own corresponding source. Exit is real for them: they can re-architect, choose permissive substitutes, dual-license, or buy out copyright. They litigate and lobby for this reading but do not administer the license.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__interface_boundary_reading, ecosystem_integrators, beneficiary,
    organized, generational, mobile, global).

% Stewards of the GPL libraries and applications that gain ubiquitous adoption when integration is permitted. They receive relevance, contributions, and users; they lose leverage over how their work appears downstream, since the boundary lets proprietary layers ride on top. Their exit is constrained: new code can be relicensed, but the existing commons is irrevocably under the old terms.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__interface_boundary_reading, copyleft_project_maintainers, beneficiary,
    moderate, generational, constrained, global).

% People who run mixed-license products believing that what they received corresponds to source they can inspect, rebuild, and modify. Under this reading they get the GPL half's source and a binary for the rest. Exit is constrained: a fully free alternative often does not exist in the category (firmware, drivers, appliances), and switching costs are personal.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__interface_boundary_reading, users_expecting_full_source, payer,
    powerless, biographical, constrained, global).

% Developers who contributed under the reciprocal expectation that distributed derivatives stay free. Under this reading their code can appear inside proprietary products whenever the interface is clean, so the reciprocity they contributed for is not returned. Their commitment is constitutive of their professional identity; walking away from copyleft is not a live option, so they argue, litigate, and push new license versions instead.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__interface_boundary_reading, copyleft_committed_contributors, payer,
    powerless, generational, identity_locked, global).

% Publishes and defends the license text, holds copyright in much GNU code, and issues the interpretive guidance that defines what counts as a separate program. It cannot revoke the installed base of already-released code; it can only steer new versions and enforcement. It is a party to the boundary debate, not a neutral arbiter.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__interface_boundary_reading, free_software_foundation, agenda_setter,
    institutional, generational, constrained, global).

% Lawyers, engineers, and tooling vendors who decide boundaries in practice: scanning dependencies, generating SBOMs, reviewing linking configurations, and writing the checklists that product teams follow. They administer the arrangement operationally without owning it, and their professional horizon is a product cycle, not a license generation.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__interface_boundary_reading, gpl_compliance_officers, agenda_setter,
    moderate, biographical, constrained, global).

% Hear derivative-work disputes when they are not settled. They take technical testimony, apply copyright doctrine, and can impose remedies. They see the whole structure only in the cases that reach them, and their time horizon is the docket.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__interface_boundary_reading, courts_and_copyright_regulators, observer,
    institutional, generational, analytical, national).

% Maintain the linkers, loaders, and symbol-visibility machinery that determine what a boundary technically is. They are not consulted when the legal test is formulated and have no formal voice in license interpretation, though their design choices (interposition, symbol export, static versus dynamic resolution) decide the facts the test is applied to.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__interface_boundary_reading, linker_toolchain_developers, excluded,
    moderate, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(gpl_derivative_work_trigger__interface_boundary_reading, ecosystem_integrators).
narrative_ontology:fixing_cost_class(gpl_derivative_work_trigger__interface_boundary_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a predictable boundary at which independently developed programs may compose: a documented, stable interface lets a proprietary component and a GPL component interact without either side's licensing obligations being determined by the other's internals. This lowers the transaction cost of mixing licenses and keeps a shared commons reusable by commercial adopters.
% TRANSFER_FUNCTION: Moves the value of the GPL commons into proprietary products: integrators receive the use of community-written code without disclosing their own corresponding source, maintainers receive adoption but lose reciprocal leverage over downstream works, and users receive a working binary in which only part of the stack is inspectable.
% ABSENT_VOICES: End users of mixed-license products, who cannot audit or modify the proprietary half and are not represented in license-interpretation disputes; future downstream users; contributors without legal counsel. The toolchain maintainers who actually implement the boundary are also absent from the legal conversation.
% DISAPPEARANCE_RATIONALE: If this reading vanished overnight and the broad reading governed, every vendor embedding a GPL component behind an interface would face full corresponding-source obligations: appliance firmware, database extensions, plugin ecosystems, and mixed-license stacks would need re-architecture or relicensing within a release cycle. If the narrow reading governed instead, the boundary analysis that compliance programs are built around would lose its object. Either way the software economy rearranges; the reading is load-bearing for modular mixed licensing.
% FOUNDING_PROBLEM: Prevent enclosure of the software commons: ensure that works distributed to users which incorporate free code carry source and the same freedoms forward, so a vendor cannot take community code proprietary and deny users the ability to inspect and modify what they run.
% FOUNDING_PROBLEM_CORROBORATION: The FSF and many copyleft contributors attest the problem is live, pointing to modular integration as a route to enclosure. Ecosystem integrators and their counsel attest the problem is solved for the interface case and that a broad reading would suppress the adoption the commons depends on. Independent legal scholarship and the courts that have heard linking disputes attest the boundary remains unresolved. No beneficiary attests that this reading leaves users with full corresponding source; the anti-enclosure corroboration comes from outside the beneficiary set.
narrative_ontology:disappearance_verdict(gpl_derivative_work_trigger__interface_boundary_reading, world_rearranges).
narrative_ontology:founding_problem_status(gpl_derivative_work_trigger__interface_boundary_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gpl_derivative_work_trigger__interface_boundary_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gpl_derivative_work_trigger__interface_boundary_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gpl_derivative_work_trigger__interface_boundary_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gpl_derivative_work_trigger__interface_boundary_reading_tests).
:- end_tests(gpl_derivative_work_trigger__interface_boundary_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.45 at t=35): the reading does transfer real value from the commons to integrators, but it also keeps the commons embedded in more products than a strict reading would, so it is not pure extraction. Suppression is slightly below extraction (0.42) because the mechanism is legal-technical rather than coercive: nobody is jailed; the cost is the practical unavailability of complete source and the burden of architecture. Theater is high for its type (0.45) because a large share of boundary work is ritual: license scanners, SBOM attestations, and compliance checklists do not decide whether a work is derivative; they document that someone looked. Accessibility collapse is low (0.35): permissive alternatives, clean-room reimplementation, dual licensing, and re-architecture are all real alternatives, so the constraint does not foreclose exit. Resistance is real (0.55): the FSF and copyleft contributors actively dispute this reading. The scaffold claim rests on the sunset: the arrangement is justified as transitional modular mixing that preserves the user's ability to replace the free half, and has_sunset_clause is true because the relinking conditions and the 'or any later version' upgrade path are exactly sunset machinery. Whether that machinery is enforced is the open question. Temporal measurements run on one shared grid: extraction and theater rise monotonically as modular architectures spread and compliance becomes an industry; the suppression requirement rises more slowly because enforcement capacity grows but normalization grows with it.
 *
 * PERSPECTIVAL GAP:
 *   From the integrator's seat the constraint looks like coordination: an interface is a public technical fact, reusing a library through it is not copying expression, and the arrangement lets commercial and free software compose. From the user's seat the same arrangement looks like a source-withholding device: the product they run is one behaving artifact, half of which they cannot inspect, and the boundary that legally separates the halves is invisible to them. From the contributor's seat it looks like a broken reciprocal promise. The engine computes per-seat classifications from power, exit, and role; the authored claim does not adjudicate between these seats.
 *
 * DIRECTIONALITY LOGIC:
 *   ecosystem_integrators are the structural beneficiaries of this reading: they collect use of the commons without reciprocal disclosure, and their exit is mobile (they can re-architect, dual-license, or choose permissive substitutes), so d sits near the beneficiary end. copyleft_project_maintainers also benefit through adoption but have constrained exit, so their d is nearer the middle. users_expecting_full_source and copyleft_committed_contributors are the targets: they bear the cost of the boundary and cannot move to a fully free alternative in most product categories; the contributors are identity-locked, which pushes their effective d toward the full-target end. The FSF and compliance officers administer the boundary without collecting rents in the same sense; courts are analytical. No directionality overrides are authored: the beneficiary/victim declarations plus exit options already distinguish the seats, and an override keyed to a shared power atom would smear across agents that are structurally different.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this reading is genuine coordination with low extraction, extraction dressed as technical neutrality, transitional support with an unenforced sunset, or an atrophied boundary test maintained theatrically. It is not clean coordination: the interoperability function is real, but the extraction is asymmetric and lands on users and contributors who get no share of the benefit. It is not pure extraction: integrators do add value and the interface is a genuine technical fact, not a fiction. The scaffold claim is the honest middle: the arrangement is justified as transitional (mixed licensing while free replacements mature) and carries sunset machinery (relinkability, version upgrade, termination-and-cure), but the sunset is not enforced. The cost-asymmetry test: the administrators (courts, FSF, compliance programs) could clarify the test at moderate cost, but each has reasons to leave it ambiguous, and the theater ratio of 0.45 reflects how much boundary work is documentation rather than adjudication. If the sunset is formal only, the correct type is tangled_rope, not scaffold; omega scaffold_sunset_termination holds that open. The classification prevents mislabeling in both directions: without the scaffold reading, genuine interoperability benefit would be dismissed as extraction; without the extraction reading, a proprietary capture would be naturalized as technical necessity.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where exactly does this reading locate the disagreement with its siblings, and what would a sibling reading change structurally?',
    'Compare against the sibling stories in the gpl_derivative_work_trigger family: broad_copyleft_reading and narrow_linking_permissive_reading. Each differs on the criterion of work-separation (technical mode of connection vs expressive boundary vs modification-only).',
    'If the boundary criterion is not legally cognizable, this reading collapses into the broad reading (boundary irrelevant) or the narrow reading (boundary irrelevant because all linking is aggregation), changing the victim set from mixed-product users to all downstream users (broad) or nearly none (narrow).',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint is one reading of the kernel gpl_derivative_work_trigger, instantiating interface_boundary_reading; siblings differ on the work-separation criterion.').

omega_variable(
    boundary_determinacy,
    'What makes an API boundary ''clean'' for the purpose of separating works: documentation, semantic independence, stability, or the replaceability of either side?',
    'Case-by-case adjudication plus technical testimony: examine whether either side can be substituted without altering the other''s expression, and whether the interface is expressive or merely functional.',
    'If no principled criterion can be stated, the reading is a scaffold without a load-bearing test, the theater ratio is understated, and courts will resolve cases by settlement rather than doctrine.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(boundary_determinacy, conceptual, 'Whether ''clean boundary'' can be specified as an operational legal test.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression felt by copyleft contributors structural or internalized?',
    'Post-exit suppression trajectory: if contributors who move to permissive or proprietary work still experience the reciprocity breach as a constraint on their work, the suppression is partially internalized (identity fusion), not merely structural.',
    'If internalized, effective suppression and the identity lock are higher than the structural license terms suggest, and the contributor seat should be read as fully identity-locked rather than merely constrained.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural vs internalized suppression for copyleft-committed contributors.').

omega_variable(
    scaffold_sunset_termination,
    'Does the interface exception''s sunset condition ever terminate the arrangement, or is modular mixed licensing permanent?',
    'Track enforcement of replaceability and relinking conditions in mixed-license distributions across license versions and jurisdictions; observe whether any regime requires the free half to remain user-replaceable in distributed products.',
    'If the sunset never arrives, the scaffold is really a durable mixed-licensing regime (rope or tangled rope), and the has_sunset_clause declaration is formal rather than functional.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(scaffold_sunset_termination, conceptual, 'Whether the transitional justification of the interface exception is ever consummated.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gpl_derivative_work_trigger__interface_boundary_reading, 0, 35).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gpl_interface_boundary_tr_t0, gpl_derivative_work_trigger__interface_boundary_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(gpl_interface_boundary_tr_t7, gpl_derivative_work_trigger__interface_boundary_reading, theater_ratio, 7, 0.24).
narrative_ontology:measurement(gpl_interface_boundary_tr_t14, gpl_derivative_work_trigger__interface_boundary_reading, theater_ratio, 14, 0.3).
narrative_ontology:measurement(gpl_interface_boundary_tr_t21, gpl_derivative_work_trigger__interface_boundary_reading, theater_ratio, 21, 0.36).
narrative_ontology:measurement(gpl_interface_boundary_tr_t28, gpl_derivative_work_trigger__interface_boundary_reading, theater_ratio, 28, 0.41).
narrative_ontology:measurement(gpl_interface_boundary_tr_t35, gpl_derivative_work_trigger__interface_boundary_reading, theater_ratio, 35, 0.45).

% Extraction over time
narrative_ontology:measurement(gpl_interface_boundary_be_t0, gpl_derivative_work_trigger__interface_boundary_reading, base_extractiveness, 0, 0.22).
narrative_ontology:measurement(gpl_interface_boundary_be_t7, gpl_derivative_work_trigger__interface_boundary_reading, base_extractiveness, 7, 0.28).
narrative_ontology:measurement(gpl_interface_boundary_be_t14, gpl_derivative_work_trigger__interface_boundary_reading, base_extractiveness, 14, 0.34).
narrative_ontology:measurement(gpl_interface_boundary_be_t21, gpl_derivative_work_trigger__interface_boundary_reading, base_extractiveness, 21, 0.39).
narrative_ontology:measurement(gpl_interface_boundary_be_t28, gpl_derivative_work_trigger__interface_boundary_reading, base_extractiveness, 28, 0.42).
narrative_ontology:measurement(gpl_interface_boundary_be_t35, gpl_derivative_work_trigger__interface_boundary_reading, base_extractiveness, 35, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(gpl_interface_boundary_su_t0, gpl_derivative_work_trigger__interface_boundary_reading, suppression_requirement, 0, 0.26).
narrative_ontology:measurement(gpl_interface_boundary_su_t7, gpl_derivative_work_trigger__interface_boundary_reading, suppression_requirement, 7, 0.3).
narrative_ontology:measurement(gpl_interface_boundary_su_t14, gpl_derivative_work_trigger__interface_boundary_reading, suppression_requirement, 14, 0.34).
narrative_ontology:measurement(gpl_interface_boundary_su_t21, gpl_derivative_work_trigger__interface_boundary_reading, suppression_requirement, 21, 0.36).
narrative_ontology:measurement(gpl_interface_boundary_su_t28, gpl_derivative_work_trigger__interface_boundary_reading, suppression_requirement, 28, 0.39).
narrative_ontology:measurement(gpl_interface_boundary_su_t35, gpl_derivative_work_trigger__interface_boundary_reading, suppression_requirement, 35, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gpl_derivative_work_trigger__interface_boundary_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(gpl_derivative_work_trigger__interface_boundary_reading, gpl_derivative_work_trigger__broad_copyleft_reading).
narrative_ontology:affects_constraint(gpl_derivative_work_trigger__interface_boundary_reading, gpl_derivative_work_trigger__narrow_linking_permissive_reading).

% DUAL FORMULATION NOTE:
% The GPL derivative-work trigger is one kernel, not one constraint. Its readings have different epsilon: broad_copyleft_reading (high, reaches the whole linked product), interface_boundary_reading (intermediate, reaches across the boundary only when the boundary is not clean), narrow_linking_permissive_reading (low, reaches only modifications). They are linked as a family; their metrics must not be averaged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

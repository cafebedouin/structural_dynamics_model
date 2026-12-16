% ============================================================================
% CONSTRAINT STORY: gpl_derivative_work_trigger__broad_copyleft_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gpl_derivative_work_trigger__broad_copyleft_reading, []).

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
 *   constraint_id: gpl_derivative_work_trigger__broad_copyleft_reading
 *   human_readable: GPL Derivative-Work Trigger, Broad Copyleft Reading (linking, including dynamic linking, creates a derivative work)
 *   domain: software_licensing/copyright/open_source_governance
 *
 * SUMMARY:
 *   This constraint is the broad copyleft reading of the GPL derivative-work
 *   trigger: the position that linking a program against GPL-licensed code,
 *   including dynamic linking at runtime where no GPL code is copied into the
 *   binary but the two share an address space, function calls and data
 *   structures, produces a derivative work, so the distributor must license
 *   the combined work under the GPL and provide corresponding source. It is
 *   ONE reading of a contested kernel: the siblings place the boundary at a
 *   clean API (interface_boundary_reading) or deny that linking is derivation
 *   at all (narrow_linking_permissive_reading). The reading's structural
 *   shape is a tangled rope: a genuine coordination function (a reciprocity
 *   norm keeping a shared codebase from being privatized) carried by
 *   asymmetric cost imposition on parties that link (full source disclosure
 *   or costly avoidance), held in place by active copyright enforcement
 *   rather than by participant preference. The claim/metric separation is
 *   deliberate: the stewards describe the constraint as pure
 *   commons-building, and the metrics here are authored from the structure,
 *   not from that self-description.
 *
 * KEY AGENTS:
 *   - copyleft_stewards: agenda setter (institutional/identity_locked) â publishes and enforces the boundary; mission fused with the license
 *   - proprietary_linkers: primary target (powerful/constrained) â bears the disclosure obligation or the cost of avoidance
 *   - device_hardware_vendors: dual seat (institutional/constrained) â takes the kernel as beneficiary, pays as distributor
 *   - gpl_upstream_developers: beneficiary (organized/constrained) â receives reciprocity, rarely enforces
 *   - commercial_gpl_vendors: beneficiary (institutional/mobile) â monetizes the commons, often prefers a narrower boundary
 *   - downstream_source_recipients: beneficiary (powerless/mobile) â receives source, cannot compel it
 *   - license_compliance_vendors: beneficiary (organized/mobile) â revenue scales with boundary breadth
 *   - proprietary_product_users: excluded (powerless/constrained) â affected, never in the conversation
 *   - adjudicating_courts: analytical observer (institutional/analytical) â the only seat that can convert a reading into a holding
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gpl_derivative_work_trigger__broad_copyleft_reading, 0.58).
domain_priors:suppression_score(gpl_derivative_work_trigger__broad_copyleft_reading, 0.5).
domain_priors:theater_ratio(gpl_derivative_work_trigger__broad_copyleft_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gpl_derivative_work_trigger__broad_copyleft_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(gpl_derivative_work_trigger__broad_copyleft_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(gpl_derivative_work_trigger__broad_copyleft_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gpl_derivative_work_trigger__broad_copyleft_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(gpl_derivative_work_trigger__broad_copyleft_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gpl_derivative_work_trigger__broad_copyleft_reading, tangled_rope).
narrative_ontology:human_readable(gpl_derivative_work_trigger__broad_copyleft_reading, "GPL Derivative-Work Trigger, Broad Copyleft Reading (linking, including dynamic linking, creates a derivative work)").
narrative_ontology:topic_domain(gpl_derivative_work_trigger__broad_copyleft_reading, "software_licensing/copyright/open_source_governance").

domain_priors:requires_active_enforcement(gpl_derivative_work_trigger__broad_copyleft_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gpl_derivative_work_trigger__broad_copyleft_reading, 'bb757a4e-cf93-4fe0-a42a-e48a0e277ebc').
narrative_ontology:cs_kernel_codification('bb757a4e-cf93-4fe0-a42a-e48a0e277ebc', fixed_text).
narrative_ontology:cs_authority_grounding('bb757a4e-cf93-4fe0-a42a-e48a0e277ebc', lineage).
narrative_ontology:cs_interpretation_layer_present('bb757a4e-cf93-4fe0-a42a-e48a0e277ebc').
narrative_ontology:cs_reading_relation('bb757a4e-cf93-4fe0-a42a-e48a0e277ebc', gpl_derivative_work_trigger__narrow_linking_permissive_reading, forecloses).
narrative_ontology:cs_reading_relation('bb757a4e-cf93-4fe0-a42a-e48a0e277ebc', gpl_derivative_work_trigger__interface_boundary_reading, coexists_with).
narrative_ontology:cs_axiom('bb757a4e-cf93-4fe0-a42a-e48a0e277ebc', foundational, functional_integration_defines_derivative_work).
narrative_ontology:cs_axiom_status(functional_integration_defines_derivative_work, holdable).
narrative_ontology:cs_axiom_grounding('bb757a4e-cf93-4fe0-a42a-e48a0e277ebc', functional_integration_defines_derivative_work, conventional).
narrative_ontology:cs_axiom('bb757a4e-cf93-4fe0-a42a-e48a0e277ebc', foundational, users_entitled_to_corresponding_source).
narrative_ontology:cs_axiom_status(users_entitled_to_corresponding_source, holdable).
narrative_ontology:cs_axiom_grounding('bb757a4e-cf93-4fe0-a42a-e48a0e277ebc', users_entitled_to_corresponding_source, deontological).
narrative_ontology:cs_reference_frame('bb757a4e-cf93-4fe0-a42a-e48a0e277ebc', linked_program_as_single_work).
narrative_ontology:cs_drift_state('bb757a4e-cf93-4fe0-a42a-e48a0e277ebc', contemporary_permissive_license_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('bb757a4e-cf93-4fe0-a42a-e48a0e277ebc', '').
narrative_ontology:cs_kernel_id(gpl_derivative_work_trigger__broad_copyleft_reading, gpl_derivative_work_trigger).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gpl_derivative_work_trigger__broad_copyleft_reading, gpl_upstream_developers).
narrative_ontology:constraint_beneficiary(gpl_derivative_work_trigger__broad_copyleft_reading, commercial_gpl_vendors).
narrative_ontology:constraint_beneficiary(gpl_derivative_work_trigger__broad_copyleft_reading, downstream_source_recipients).
narrative_ontology:constraint_beneficiary(gpl_derivative_work_trigger__broad_copyleft_reading, license_compliance_vendors).
narrative_ontology:constraint_victim(gpl_derivative_work_trigger__broad_copyleft_reading, proprietary_linkers).
narrative_ontology:constraint_victim(gpl_derivative_work_trigger__broad_copyleft_reading, device_hardware_vendors).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(gpl_derivative_work_trigger__broad_copyleft_reading, device_hardware_vendors).
narrative_ontology:constraint_vindicates(gpl_derivative_work_trigger__broad_copyleft_reading, copyleft_reciprocity_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Free-software foundations (the FSF and the Software Freedom Conservancy) hold copyright in substantial GPL code and publish the interpretive guidance that locates the derivative-work boundary. They draft the license text, run the compliance and litigation programs, and their institutional mission is fused with the copyleft project, so they cannot exit the boundary question without ceasing to be what they are. They bear enforcement costs (legal fees, donor relations) and hold no commercial claim on the source that disclosure produces.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__broad_copyleft_reading, copyleft_stewards, agenda_setter,
    institutional, generational, identity_locked, global).

% Write and maintain GPL libraries and applications, and receive back improvements that downstream distributors are obliged to publish. Most never enforce their own copyrights and rely on stewards and on distributors' compliance programs. Leaving the copyleft commons for permissive licensing is always possible, but it forfeits the reciprocity their code depends on, so exit is real yet costly.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__broad_copyleft_reading, gpl_upstream_developers, beneficiary,
    organized, biographical, constrained, global).

% Distributors, integrators and support businesses built on GPL code (Linux distributions, embedded consultancies). They take the commons at no license cost and sell integration, hardening and support rather than the code itself. Their exit is genuinely mobile: product lines can be relicensed or moved to permissive stacks, which is why they often favor a narrower boundary even while depending on copyleft.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__broad_copyleft_reading, commercial_gpl_vendors, beneficiary,
    institutional, biographical, mobile, global).

% Users, researchers and downstream developers who receive corresponding source when a distributor complies. They capture the broad reading's benefit with no seat at the table: they can inspect, modify and re-use the code, and can switch software freely, but they cannot compel any disclosure except through a rights holder's enforcement.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__broad_copyleft_reading, downstream_source_recipients, beneficiary,
    powerless, biographical, mobile, global).

% Audit tooling firms, open-source program offices and copyleft lawyers who sell detection, remediation and compliance programs. Their revenue rises with the breadth of the trigger: the more linking counts, the more shipped code needs auditing. They do not enforce the license themselves and can pivot to permissive-stack compliance work, so their stake in the boundary is commercial rather than structural.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__broad_copyleft_reading, license_compliance_vendors, beneficiary,
    organized, biographical, mobile, global).

% Closed-source vendors whose products link GPL libraries: a router firmware running the Linux kernel with closed modules, an appliance calling a GPL database driver. Under the broad reading, distributing the linked binary obliges them to license their own modules under the GPL and publish their source. They can avoid this by re-architecting, buying a commercial license, or changing dependencies, but each path costs real engineering time against a shipping product, so exit is constrained rather than open.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__broad_copyleft_reading, proprietary_linkers, payer,
    powerful, biographical, constrained, global).

% Consumer-electronics and industrial manufacturers whose firmware is built on the GPL kernel. They take the kernel for free, then bear multi-year source-provision and written-offer obligations for devices already in customers' hands. Many want a narrow boundary for their own modules while relying on copyleft to keep kernel improvements shared with competitors, and their exit is constrained by the sunk cost of a shipped product line.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__broad_copyleft_reading, device_hardware_vendors, payer,
    institutional, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(gpl_derivative_work_trigger__broad_copyleft_reading, device_hardware_vendors, beneficiary).

% Buy and use the linked products. They never appear in the licensing dispute, though its outcome decides what they can repair, extend or keep after the vendor stops supporting a device. When vendors avoid GPL code to escape the broad reading, these users get fewer features or abandoned hardware; when vendors comply, users gain source they rarely know how to exercise.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__broad_copyleft_reading, proprietary_product_users, excluded,
    powerless, biographical, constrained, global).

% Apply copyright and contract law to the license when a dispute is actually litigated. They are the only seat that can convert a reading into a holding, yet no court has ruled on whether linking creates a derivative work: the German VMware action settled, and US cases have resolved on other grounds. They see the full statutory structure but only through the record the parties bring.
narrative_ontology:constraint_stakeholder(gpl_derivative_work_trigger__broad_copyleft_reading, adjudicating_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(gpl_derivative_work_trigger__broad_copyleft_reading, diffuse).
narrative_ontology:fixing_cost_class(gpl_derivative_work_trigger__broad_copyleft_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared software commons by making the license's reciprocity condition follow the code: anyone who distributes a work built from GPL code must pass on the same freedoms, so contributors can invest in a common codebase without a downstream distributor privatizing it.
% TRANSFER_FUNCTION: Moves source code, and the value embedded in it, from distributors of derivative works into the commons: a vendor that links GPL code must release the corresponding source of the combined work, which flows to downstream recipients, competitors and future contributors. In the other direction the vendor receives the right to use and build on the GPL codebase.
% ABSENT_VOICES: Users of the proprietary products that result from vendor avoidance, and developers in mixed codebases whose permissively licensed code is swept into a copyleft work without their deliberation. They are absent because the license conversation happens between rights holders: users have standing only as licensees, and permissive developers have no seat at all.
% DISAPPEARANCE_RATIONALE: If the derivative-work trigger vanished overnight, GPL code could be absorbed into proprietary products without reciprocity: the compliance industry would collapse, the stewards' leverage would evaporate, embedded vendors would stop publishing source, and the open-source economy would consolidate around permissive licensing and corporate stewardship. Most products would look identical to users; the production system behind them would reorganize.
% FOUNDING_PROBLEM: Collectively produced software needed a mechanism that prevents downstream distributors from privatizing the commons: a reciprocity obligation binding whoever distributes derivative works to keep them free.
% FOUNDING_PROBLEM_CORROBORATION: The FSF and the copyleft stewards attest the problem is live, citing unreciprocated absorption of GPL code into proprietary products and pointing to enforcement actions (the SFC's Vizio and Neo4j matters). Permissive-license advocates (Apache Foundation, corporate open-source programs) and several open-source economists attest that permissive licensing solves the same production problem without the boundary cost. No court has adjudicated the linking question itself, so the boundary's status is corroborated only by settlements, by the German Hellwig v. VMware action over the Linux kernel (settled 2019), and by the FSF's own FAQ.
narrative_ontology:disappearance_verdict(gpl_derivative_work_trigger__broad_copyleft_reading, world_rearranges).
narrative_ontology:founding_problem_status(gpl_derivative_work_trigger__broad_copyleft_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gpl_derivative_work_trigger__broad_copyleft_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gpl_derivative_work_trigger__broad_copyleft_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gpl_derivative_work_trigger__broad_copyleft_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gpl_derivative_work_trigger__broad_copyleft_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(gpl_derivative_work_trigger__broad_copyleft_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(gpl_derivative_work_trigger__broad_copyleft_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.58) is authored for the broad reading specifically: when the trigger fires the cost is not a fee but the whole value of the linked proprietary module, which must be GPL-licensed and published. It is not higher because the trigger is legally unadjudicated and compliance is uneven; not lower because the reading's bite is total on the works it reaches. Suppression (0.50) is the copyright-law backing of the license: the alternative of using GPL code without reciprocity is closed by injunction, while alternatives in software generally (permissive stacks, clean-room reimplementation, commercial licenses) stay open, so it sits at the midpoint rather than near the top. Theater (0.35) reflects the compliance apparatus: written offers never fulfilled, About-box notices, source drops of unmodified upstream tarballs while the shipped binary stays closed. Accessibility collapse (0.50) and resistance (0.60) are the contested-boundary signature: vendors actively resist (proprietary drivers, linking-exception lobbying, permissive-license migration), which is what a constraint whose scope is disputed looks like. Claimed type is tangled_rope rather than rope even though the stewards describe pure commons-building: the same structure that coordinates contributors imposes a one-directional cost on linkers and requires active enforcement to hold. The narrow reading is the one that computes cleanly as rope; the broad reading cannot, because it extracts from a class of agents that receives nothing from the link. Boltzmann coordination type is authored as identity_coordination (boundary maintenance: which code is 'in' the commons), though a case exists for enforcement_mechanism given the litigation backing; the choice reflects the dominant function, since the license's work is done by its definition of the boundary and enforcement only realizes it.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence here is structural, not attitudinal. From the stewards' seat the constraint is a reciprocity norm that costs nothing to anyone who does not try to privatize the commons; from the proprietary linker's seat the same rule is a forced transfer of private development to competitors, triggered by an act (linking) that copies no GPL code. The steward can leave the boundary unresolved indefinitely because ambiguity favors the broad claim; the linker cannot, because shipping a product puts the question on the table every release. Downstream recipients see only a benefit and hold no enforcement power; hardware vendors sit on both sides at once; courts see only the record the parties bring. One object, five different experiences of cost and benefit.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiaries are the seats that receive without bearing the trigger: upstream GPL developers get reciprocity, commercial GPL vendors get a free codebase, downstream recipients get source, compliance vendors get audit revenue. The victims are the seats the obligation lands on: proprietary linkers (full disclosure or costly avoidance) and hardware vendors (multi-year source obligations on shipped devices). The stewards are agenda setters, not beneficiaries in the rent sense (they hold no commercial claim on the disclosed code) and not targets, but their mission is fused with the boundary. Courts are observers with analytical exit. The same vendor can appear on both sides: hardware vendors take the kernel as beneficiaries and pay as distributors, which is why one seat carries a secondary role rather than being forced into a single column.
 *
 * MANDATROPHY ANALYSIS:
 *   Is the mandate dead? The founding problem (a commons that can be privatized downstream) is not gone, and the reciprocity apparatus still returns source to the commons. What has atrophied is the boundary's determinacy: no court has ruled on linking, enforcement is selective (audits routinely find violations in shipped products while formal actions are few), and much of compliance is documentary. That justifies a substantial theater component without reducing the constraint to a piton, since vendors demonstrably restructure products around it. On the receipt surface: gain_flow is diffuse because the disclosed source enters a commons where competitors, downstream users and the paying vendor itself can draw, no named seat captures the extraction, and compliance vendors capture only fees. fixing_cost is prohibitive because resolving the boundary requires an adjudicated case or a new license version plus mass re-licensing, and the cost falls on whoever litigates while the benefit is diffuse. The cost cell that pairs diffuse receipt with prohibitive fixing is the piton cell, and this story does not reach it: the constraint is enforced and architecturally consequential. The cell describes cost structure, not classification; the divergence is a finding, not an error.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    derivative_work_boundary_under_determination,
    'Where is the GPL derivative-work boundary located: at functional integration (this reading), at a clean API boundary, or only at modification of GPL code?',
    'An adjudicated holding applying 17 U.S.C. 106(2) to a linked work in a GPL enforcement action, or a future license version codifying a linking rule; current evidence is settlements, the German VMware action (settled 2019), and the FSF FAQ.',
    'Adoption of either sibling reading collapses the extractiveness of the linking case toward zero and reclassifies this constraint toward rope; retention of this reading keeps the compliance cost on linkers and the tangled_rope structure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(derivative_work_boundary_under_determination, conceptual, 'This story is one reading of kernel gpl_derivative_work_trigger; the sibling readings place the boundary elsewhere.').

omega_variable(
    dynamic_linking_statutory_basis,
    'Does a module that shares no code with a GPL program but exchanges function calls and data structures in one address space at runtime constitute a derivative work under copyright law?',
    'Appellate adjudication or legislative clarification, plus comparative evidence from jurisdictions with actual holdings.',
    'If dynamic linking is held non-derivative, this reading survives only as a contract claim under the license, with much lower effective reach and a different classification for every seat that links dynamically.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(dynamic_linking_statutory_basis, empirical, 'Whether the broad reading has a statutory basis for the dynamic-linking case.').

omega_variable(
    enforcement_selectivity,
    'Is enforcement so selective that the constraint operates as a compliance tax on visible vendors rather than as a general rule?',
    'Systematic audit data comparing detected violations in shipped products against the number of formal enforcement actions, across vendors and jurisdictions.',
    'High selectivity would push the constraint toward piton in practice (theatrical maintenance) while the formal rule stays broad, lowering effective extractiveness relative to the authored base.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_selectivity, empirical, 'Whether the broad reading is really enforced or mostly administered.').

omega_variable(
    arms_length_concession,
    'Does the FSF''s own arm''s-length doctrine (communication via pipes, sockets, command-line arguments or fork/exec creates separate programs) already concede an interface boundary inside the broad reading?',
    'Textual comparison of the FSF FAQ position against the interface_boundary_reading''s test on a boundary case where tightly coupled modules communicate only at arm''s length.',
    'If the concession is substantial, this reading''s extractiveness is lower than authored and the broad and interface readings are not cleanly separable, weakening the claimed distinction between them.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(arms_length_concession, conceptual, 'Whether the broad reading already contains a narrow form of the interface reading.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gpl_derivative_work_trigger__broad_copyleft_reading, 0, 34).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gpl__tr_t0, gpl_derivative_work_trigger__broad_copyleft_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(gpl__tr_t7, gpl_derivative_work_trigger__broad_copyleft_reading, theater_ratio, 7, 0.16).
narrative_ontology:measurement(gpl__tr_t14, gpl_derivative_work_trigger__broad_copyleft_reading, theater_ratio, 14, 0.22).
narrative_ontology:measurement(gpl__tr_t21, gpl_derivative_work_trigger__broad_copyleft_reading, theater_ratio, 21, 0.27).
narrative_ontology:measurement(gpl__tr_t28, gpl_derivative_work_trigger__broad_copyleft_reading, theater_ratio, 28, 0.31).
narrative_ontology:measurement(gpl__tr_t34, gpl_derivative_work_trigger__broad_copyleft_reading, theater_ratio, 34, 0.35).

% Extraction over time
narrative_ontology:measurement(gpl__be_t0, gpl_derivative_work_trigger__broad_copyleft_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(gpl__be_t7, gpl_derivative_work_trigger__broad_copyleft_reading, base_extractiveness, 7, 0.44).
narrative_ontology:measurement(gpl__be_t14, gpl_derivative_work_trigger__broad_copyleft_reading, base_extractiveness, 14, 0.48).
narrative_ontology:measurement(gpl__be_t21, gpl_derivative_work_trigger__broad_copyleft_reading, base_extractiveness, 21, 0.52).
narrative_ontology:measurement(gpl__be_t28, gpl_derivative_work_trigger__broad_copyleft_reading, base_extractiveness, 28, 0.55).
narrative_ontology:measurement(gpl__be_t34, gpl_derivative_work_trigger__broad_copyleft_reading, base_extractiveness, 34, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(gpl__su_t0, gpl_derivative_work_trigger__broad_copyleft_reading, suppression_requirement, 0, 0.25).
narrative_ontology:measurement(gpl__su_t7, gpl_derivative_work_trigger__broad_copyleft_reading, suppression_requirement, 7, 0.32).
narrative_ontology:measurement(gpl__su_t14, gpl_derivative_work_trigger__broad_copyleft_reading, suppression_requirement, 14, 0.38).
narrative_ontology:measurement(gpl__su_t21, gpl_derivative_work_trigger__broad_copyleft_reading, suppression_requirement, 21, 0.43).
narrative_ontology:measurement(gpl__su_t28, gpl_derivative_work_trigger__broad_copyleft_reading, suppression_requirement, 28, 0.47).
narrative_ontology:measurement(gpl__su_t34, gpl_derivative_work_trigger__broad_copyleft_reading, suppression_requirement, 34, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gpl_derivative_work_trigger__broad_copyleft_reading, identity_coordination).
narrative_ontology:affects_constraint(gpl_derivative_work_trigger__broad_copyleft_reading, gpl_derivative_work_trigger__narrow_linking_permissive_reading).
narrative_ontology:affects_constraint(gpl_derivative_work_trigger__broad_copyleft_reading, gpl_derivative_work_trigger__interface_boundary_reading).

% DUAL FORMULATION NOTE:
% Constraint family for kernel gpl_derivative_work_trigger: one kernel (the GPL's reference to derivative works under copyright law), three structurally distinct readings with different epsilon values. This broad reading is the most extractive of the three (full disclosure on linkers); the interface_boundary_reading is intermediate (boundary determined by architecture); the narrow_linking_permissive_reading is the least extractive (only modification triggers). They are separate constraints, not one constraint viewed from different angles: each has its own beneficiary/victim structure and its own seat classifications.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

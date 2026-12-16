% ============================================================================
% CONSTRAINT STORY: gpl_copyleft_scope__strong_copyleft_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gpl_copyleft_scope__strong_copyleft_reading, []).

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
 *   constraint_id: gpl_copyleft_scope__strong_copyleft_reading
 *   human_readable: GPL Section 2(b) Strong Copyleft Scope (all forms of code coupling)
 *   domain: software_licensing/intellectual_property/open_source_governance
 *
 * SUMMARY:
 *   GPL Section 2(b) conditions distribution of a 'work based on the Program'
 *   on the whole work being licensed under the GPL. This story is the strong
 *   copyleft reading of that clause: any combined or dynamically linked work
 *   counts as based on the Program, so the derivative-work boundary follows
 *   functional coupling rather than file boundaries or distribution
 *   mechanics. Under this reading a vendor that links a GPL library into a
 *   proprietary product must release the complete corresponding source of the
 *   combined work, and the free-software commons receives a structural
 *   guarantee that code built on shared foundations stays available. The
 *   reading is the FSF's own, contested by vendors and by traditional
 *   copyright doctrine, and it has never been definitively adopted by an
 *   appellate court for dynamic linking. Metrics are authored for the
 *   standing arrangement as this reading sees it: substantial extraction from
 *   integrators, moderate suppression through copyright remedies, and rising
 *   theater as compliance formalities replace substantive source review.
 *
 * KEY AGENTS:
 *   - fsf_and_gpl_stewards: Main agenda setter (institutional/constrained) â holds and interprets the license, collects standing and donations
 *   - copyleft_enforcement_orgs: Secondary agenda setter (organized/constrained) â litigates compliance on a thin donated budget
 *   - copyleft_project_maintainers: Beneficiary (organized/constrained) â receive returned improvements, cannot easily relicense
 *   - proprietary_software_vendors: Payer (powerful/constrained) â excluded from GPL components unless they release source
 *   - commercial_downstream_integrators: Payer (institutional/constrained) â ship GPL in devices, carry the compliance burden and litigation risk
 *   - independent_developers_building_on_gpl: Payer and incidental beneficiary (moderate/constrained) â lose the option to keep linked work proprietary
 *   - device_users: Beneficiary (moderate/constrained) â gain source rights, often cannot reinstall what they receive
 *   - unaffiliated_individual_contributors: Excluded (powerless/constrained) â contribute without enforcement capacity or interpretive voice
 *   - courts_and_legal_interpreters: Analytical observer (institutional/analytical) â have not adopted the strong reading for dynamic linking
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gpl_copyleft_scope__strong_copyleft_reading, 0.65).
domain_priors:suppression_score(gpl_copyleft_scope__strong_copyleft_reading, 0.5).
domain_priors:theater_ratio(gpl_copyleft_scope__strong_copyleft_reading, 0.46).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gpl_copyleft_scope__strong_copyleft_reading, extractiveness, 0.65).
narrative_ontology:constraint_metric(gpl_copyleft_scope__strong_copyleft_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(gpl_copyleft_scope__strong_copyleft_reading, theater_ratio, 0.46).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gpl_copyleft_scope__strong_copyleft_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(gpl_copyleft_scope__strong_copyleft_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gpl_copyleft_scope__strong_copyleft_reading, tangled_rope).
narrative_ontology:human_readable(gpl_copyleft_scope__strong_copyleft_reading, "GPL Section 2(b) Strong Copyleft Scope (all forms of code coupling)").
narrative_ontology:topic_domain(gpl_copyleft_scope__strong_copyleft_reading, "software_licensing/intellectual_property/open_source_governance").

domain_priors:requires_active_enforcement(gpl_copyleft_scope__strong_copyleft_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gpl_copyleft_scope__strong_copyleft_reading, '3d37fbfb-22cf-47ef-8a21-28eefde0ba8a').
narrative_ontology:cs_kernel_codification('3d37fbfb-22cf-47ef-8a21-28eefde0ba8a', fixed_text).
narrative_ontology:cs_authority_grounding('3d37fbfb-22cf-47ef-8a21-28eefde0ba8a', lineage).
narrative_ontology:cs_interpretation_layer_present('3d37fbfb-22cf-47ef-8a21-28eefde0ba8a').
narrative_ontology:cs_reading_relation('3d37fbfb-22cf-47ef-8a21-28eefde0ba8a', gpl_copyleft_scope__narrow_scope_reading, forecloses).
narrative_ontology:cs_reading_relation('3d37fbfb-22cf-47ef-8a21-28eefde0ba8a', gpl_copyleft_scope__enforcement_vacuum_reading, influences).
narrative_ontology:cs_axiom('3d37fbfb-22cf-47ef-8a21-28eefde0ba8a', foundational, copyleft_reaches_every_form_of_functional_coupling).
narrative_ontology:cs_axiom_status(copyleft_reaches_every_form_of_functional_coupling, holdable).
narrative_ontology:cs_axiom_grounding('3d37fbfb-22cf-47ef-8a21-28eefde0ba8a', copyleft_reaches_every_form_of_functional_coupling, conventional).
narrative_ontology:cs_axiom('3d37fbfb-22cf-47ef-8a21-28eefde0ba8a', secondary, licensee_entitled_to_complete_corresponding_source).
narrative_ontology:cs_axiom_status(licensee_entitled_to_complete_corresponding_source, holdable).
narrative_ontology:cs_axiom_grounding('3d37fbfb-22cf-47ef-8a21-28eefde0ba8a', licensee_entitled_to_complete_corresponding_source, deontological).
narrative_ontology:cs_reference_frame('3d37fbfb-22cf-47ef-8a21-28eefde0ba8a', full_reciprocity_combined_work_framework).
narrative_ontology:cs_drift_state('3d37fbfb-22cf-47ef-8a21-28eefde0ba8a', contemporary_network_service_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('3d37fbfb-22cf-47ef-8a21-28eefde0ba8a', '').
narrative_ontology:cs_kernel_id(gpl_copyleft_scope__strong_copyleft_reading, gpl_copyleft_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gpl_copyleft_scope__strong_copyleft_reading, fsf_and_gpl_stewards).
narrative_ontology:constraint_beneficiary(gpl_copyleft_scope__strong_copyleft_reading, copyleft_project_maintainers).
narrative_ontology:constraint_beneficiary(gpl_copyleft_scope__strong_copyleft_reading, device_users).
narrative_ontology:constraint_victim(gpl_copyleft_scope__strong_copyleft_reading, proprietary_software_vendors).
narrative_ontology:constraint_victim(gpl_copyleft_scope__strong_copyleft_reading, commercial_downstream_integrators).
narrative_ontology:constraint_victim(gpl_copyleft_scope__strong_copyleft_reading, independent_developers_building_on_gpl).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(gpl_copyleft_scope__strong_copyleft_reading, independent_developers_building_on_gpl).
narrative_ontology:constraint_vindicates(gpl_copyleft_scope__strong_copyleft_reading, software_freedom_user_rights_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds copyright in core GPL works, publishes and interprets the license text, and decides when to pursue compliance. Donations and institutional standing flow to it as copyleft persists; it could relicense its own code permissively but would forfeit its mission and donor base by doing so, so its own exit is narrow.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__strong_copyleft_reading, fsf_and_gpl_stewards, agenda_setter,
    institutional, generational, constrained, global).

% Brings compliance lawsuits on behalf of GPL developers and funds them from donated legal capacity. It must choose a few cases it can win cheaply, and a loss would weaken the interpretation for every project, so it proceeds conservatively and depends on volunteer copyright holders.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__strong_copyleft_reading, copyleft_enforcement_orgs, agenda_setter,
    organized, biographical, constrained, global).

% Maintain projects whose terms require improvements to return to the project rather than disappear into proprietary forks. They receive contributions and cannot easily relicense, because copyright is spread across many contributors who would each have to consent.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__strong_copyleft_reading, copyleft_project_maintainers, beneficiary,
    organized, generational, constrained, global).

% Cannot incorporate GPL code into their products without licensing the entire combined work under the GPL. They can avoid GPL components, fund clean-room replacements, or relicense their own code, but each path costs engineering time and forfeits mature libraries.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__strong_copyleft_reading, proprietary_software_vendors, payer,
    powerful, biographical, constrained, global).

% Ship GPL components inside devices and must deliver source, notices, and written offers, and are the usual defendants in compliance actions. Engineers often discover GPL code late in a product cycle, and remediation means releasing source or replacing the component under deadline.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__strong_copyleft_reading, commercial_downstream_integrators, payer,
    institutional, biographical, constrained, global).

% Use GPL libraries for convenience and then find their own distributed code must carry the same license. They gain the library and the surrounding commons but lose the option to keep their work proprietary, and replacing the dependency late is costly.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__strong_copyleft_reading, independent_developers_building_on_gpl, payer,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(gpl_copyleft_scope__strong_copyleft_reading, independent_developers_building_on_gpl, beneficiary).

% Hold a legal right to the source of software in devices they own, but many devices lock the hardware so the source cannot be reinstalled. Their practical choices are to buy different hardware or accept the locked device.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__strong_copyleft_reading, device_users, beneficiary,
    moderate, biographical, constrained, global).

% Send patches to GPL projects without holding enforcement capacity or a seat in license interpretation. They would object that enforcement is selective and that the freedom promised is not delivered to them as users, but they are not party to the licensing decisions.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__strong_copyleft_reading, unaffiliated_individual_contributors, excluded,
    powerless, biographical, constrained, global).

% Hear infringement claims and have not adopted the strong reading for dynamic linking in any definitive appellate ruling. They weigh testimony from vendors and stewards case by case and decide on the record before them.
narrative_ontology:constraint_stakeholder(gpl_copyleft_scope__strong_copyleft_reading, courts_and_legal_interpreters, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(gpl_copyleft_scope__strong_copyleft_reading, diffuse).
narrative_ontology:fixing_cost_class(gpl_copyleft_scope__strong_copyleft_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a reciprocal code commons: anyone who distributes a work built on GPL code must license the whole work under the same terms, so improvements to shared code stay available to everyone who depends on it. It addresses the public-good under-provision problem for software that can be copied at zero marginal cost.
% TRANSFER_FUNCTION: Moves source code and modification rights from distributors of combined works back into the commons; moves the cost of that disclosure onto vendors, integrators, and independent developers who link GPL code into their products.
% ABSENT_VOICES: End users of locked devices, unaffiliated contributors without enforcement capacity, and developers in ecosystems already GPL-encumbered. They would object that source availability without the practical ability to run and reinstall is incomplete, and that enforcement is selective; the GPLv2 text does not reach hardware locks and none of them holds a seat in license interpretation.
% DISAPPEARANCE_RATIONALE: If the strong reading vanished overnight, Linux, GCC, Samba, and thousands of projects would become effectively permissive; proprietary forks would multiply; dual-licensing businesses such as MySQL and Qt would lose their model; and the norm that improvements return to the commons would lose its legal backstop, though permissive-licensed collaboration would continue.
% FOUNDING_PROBLEM: In the 1980s and early 1990s, shared code was easily privatized: a company could take community-developed source, improve it, and ship binaries without returning anything, so the maintainable commons was under-provided.
% FOUNDING_PROBLEM_CORROBORATION: The FSF and copyleft maintainers attest the problem is live, citing proprietary forks and network services that never distribute. Outside the benefiting parties, corporate open-source leaders and permissive-license foundations attest it is substantially solved by market participation and that copyleft now mainly constrains integration; independent compliance audits (for example Black Duck/Synopsys scans) corroborate both widespread non-compliance and widespread voluntary contribution.
narrative_ontology:disappearance_verdict(gpl_copyleft_scope__strong_copyleft_reading, world_rearranges).
narrative_ontology:founding_problem_status(gpl_copyleft_scope__strong_copyleft_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gpl_copyleft_scope__strong_copyleft_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gpl_copyleft_scope__strong_copyleft_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gpl_copyleft_scope__strong_copyleft_reading, 0.65, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gpl_copyleft_scope__strong_copyleft_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(gpl_copyleft_scope__strong_copyleft_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(gpl_copyleft_scope__strong_copyleft_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.65 at interval end) is substantial because the strong reading reaches every functional coupling: a single linked dependency can force disclosure of an entire product's source. Suppression (0.50) is moderate rather than high because the constraint operates through copyright remedies, not police power, and because permissive alternatives (BSD, MIT, Apache) are widely available for new work; its force concentrates on codebases already dependent on GPL components, where exit means a rewrite. Theater ratio (0.46) rises across the interval: license notices, compliance audits, and written offers increasingly substitute for the substantive reciprocity the license promises, and many violations end in a source drop that few downstream users ever inspect. Accessibility collapse (0.45) reflects alternatives that exist but close late, once the dependency is embedded. Resistance (0.55) reflects active vendor pushback: clean-room reimplementation, litigation, and the long shift of new projects toward permissive licenses. All temporal series share one time grid (0, 5, 10, 15, 20, 25, 30) so every metric is authored at every examined point; the rising-then-falling suppression series records enforcement capacity peaking in the 2000s and thinning as permissive ecosystems and network services grew.
 *
 * PERSPECTIVAL GAP:
 *   From the steward's seat (FSF, enforcement organizations, maintainers) the arrangement is a reciprocal commons: whoever takes must give back, and the license is a voluntary commitment made by authors. From the integrator's seat the same structure arrives as an unbudgeted obligation discovered late in a product cycle, with damages exposure and no negotiated rate. From the end user's seat the promise is source without the practical ability to run it on locked hardware. The engine computes these divergences from the declared power and exit data; this story does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Copyleft stewards and maintainers are declared beneficiaries: the arrangement subsidizes them with returned improvements and institutional legitimacy, and their exits are constrained by their own mission and by distributed copyright. Proprietary vendors, device integrators, and independent developers are declared victims and payers: the arrangement extracts source disclosure or exclusion from them, with constrained exits because replacing an embedded GPL dependency is expensive. Device users are beneficiaries with constrained exits, sitting nearer the symmetric point: they gain legal source rights and lose practical control. Unaffiliated contributors are excluded rather than targeted: they bear the arrangement's costs as users but hold no interpretation or enforcement seat. No directionality overrides are declared: the override key is the power atom, and the two moderate-power seats (independent developers and device users) have opposite relationships to the constraint, so a per-atom override would corrupt one to fix the other.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was the privatization of shared code. It is contested, not dead: stewards attest it is live (proprietary forks, network-service capture), while outside voices attest that market participation and permissive licensing now sustain the commons without copyleft. The classification as tangled_rope rather than snare depends on the coordination side being real: the commons demonstrably produces and shares code, and participants are net beneficiaries. It is not rope because persistence is enforced by copyright against parties who did not negotiate the terms and who dispute the boundary. The drift record (rising theater, thinning enforcement capacity) is the mandatrophy signal to watch: if enforcement capacity keeps decaying while the license's nominal reach is unchanged, the arrangement moves toward a piton in which reciprocity is mostly performed rather than delivered.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_scope_disagreement,
    'This constraint is one reading (strong_copyleft_reading) of the gpl_copyleft_scope kernel. What would the narrow_scope_reading change structurally, and where is the disagreement located?',
    'A definitive appellate ruling on dynamic linking under GPL Section 2(b), or the FSF''s technical guidance being superseded by an industry-standard test for derivative works.',
    'Under the narrow reading, dynamic linking and plugin architectures would not trigger source-release obligations, shrinking the victim set to distributors of statically combined code and lowering extractiveness substantially; under the strong reading the victim set covers every linked work.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_scope_disagreement, conceptual, 'Kernel reading under-determination: strong copyleft versus narrow scope at the derivative-work boundary.').

omega_variable(
    enforcement_vacuum_operativeness,
    'Does the strong reading describe the operative constraint, or is the enforcement_vacuum_reading correct that both readings coexist in practice because no precedent settles the question?',
    'Audit of actual compliance outcomes (settlements, litigation, takedowns) across projects and jurisdictions, plus comparison of enforcement capacity between FSF-aligned projects and industry-dominated ecosystems.',
    'If the vacuum reading is operative, effective suppression is lower than the license''s nominal claim and measured extractiveness overstates what vendors actually pay; if the strong reading is operative in practice, the vacuum reading describes only the courts'' silence, not the parties'' behavior.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(enforcement_vacuum_operativeness, empirical, 'Whether the strong reading is operative or the enforcement vacuum lets both readings coexist.').

omega_variable(
    technical_coupling_boundary,
    'Which forms of code coupling (static linking, dynamic linking, plugins, containers, RPC, network service) constitute a derivative work under this reading?',
    'Technical and legal analysis per coupling form; empirical study of how the FSF and courts have treated each form.',
    'The scope of the victim set and measured extractiveness both scale with how much coupling is covered; a narrow technical boundary would collapse the reading into its sibling.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(technical_coupling_boundary, empirical, 'Where the technical derivative-work boundary sits across coupling forms.').

omega_variable(
    steward_benefit_ambiguity,
    'Do the FSF and enforcement organizations collect from the constraint, or do they bear its costs as stewards?',
    'Financial and capacity analysis of copyleft stewards: donation flows, legal spend, and the share of enforcement cost they carry relative to the commons they protect.',
    'If stewards are net payers rather than beneficiaries, the coordination side is carried by the commons at large rather than its institutions, and the directionality for the institutional seat shifts toward the target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(steward_benefit_ambiguity, empirical, 'Whether copyleft institutions are beneficiaries or cost bearers.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gpl_copyleft_scope__strong_copyleft_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gpl__tr_t0, gpl_copyleft_scope__strong_copyleft_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(gpl__tr_t5, gpl_copyleft_scope__strong_copyleft_reading, theater_ratio, 5, 0.22).
narrative_ontology:measurement(gpl__tr_t10, gpl_copyleft_scope__strong_copyleft_reading, theater_ratio, 10, 0.28).
narrative_ontology:measurement(gpl__tr_t15, gpl_copyleft_scope__strong_copyleft_reading, theater_ratio, 15, 0.33).
narrative_ontology:measurement(gpl__tr_t20, gpl_copyleft_scope__strong_copyleft_reading, theater_ratio, 20, 0.38).
narrative_ontology:measurement(gpl__tr_t25, gpl_copyleft_scope__strong_copyleft_reading, theater_ratio, 25, 0.43).
narrative_ontology:measurement(gpl__tr_t30, gpl_copyleft_scope__strong_copyleft_reading, theater_ratio, 30, 0.46).

% Extraction over time
narrative_ontology:measurement(gpl__be_t0, gpl_copyleft_scope__strong_copyleft_reading, base_extractiveness, 0, 0.48).
narrative_ontology:measurement(gpl__be_t5, gpl_copyleft_scope__strong_copyleft_reading, base_extractiveness, 5, 0.53).
narrative_ontology:measurement(gpl__be_t10, gpl_copyleft_scope__strong_copyleft_reading, base_extractiveness, 10, 0.57).
narrative_ontology:measurement(gpl__be_t15, gpl_copyleft_scope__strong_copyleft_reading, base_extractiveness, 15, 0.61).
narrative_ontology:measurement(gpl__be_t20, gpl_copyleft_scope__strong_copyleft_reading, base_extractiveness, 20, 0.64).
narrative_ontology:measurement(gpl__be_t25, gpl_copyleft_scope__strong_copyleft_reading, base_extractiveness, 25, 0.66).
narrative_ontology:measurement(gpl__be_t30, gpl_copyleft_scope__strong_copyleft_reading, base_extractiveness, 30, 0.65).

% Suppression requirement over time
narrative_ontology:measurement(gpl__su_t0, gpl_copyleft_scope__strong_copyleft_reading, suppression_requirement, 0, 0.42).
narrative_ontology:measurement(gpl__su_t5, gpl_copyleft_scope__strong_copyleft_reading, suppression_requirement, 5, 0.52).
narrative_ontology:measurement(gpl__su_t10, gpl_copyleft_scope__strong_copyleft_reading, suppression_requirement, 10, 0.58).
narrative_ontology:measurement(gpl__su_t15, gpl_copyleft_scope__strong_copyleft_reading, suppression_requirement, 15, 0.6).
narrative_ontology:measurement(gpl__su_t20, gpl_copyleft_scope__strong_copyleft_reading, suppression_requirement, 20, 0.57).
narrative_ontology:measurement(gpl__su_t25, gpl_copyleft_scope__strong_copyleft_reading, suppression_requirement, 25, 0.52).
narrative_ontology:measurement(gpl__su_t30, gpl_copyleft_scope__strong_copyleft_reading, suppression_requirement, 30, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gpl_copyleft_scope__strong_copyleft_reading, resource_allocation).
narrative_ontology:affects_constraint(gpl_copyleft_scope__strong_copyleft_reading, gpl_copyleft_scope__narrow_scope_reading).
narrative_ontology:affects_constraint(gpl_copyleft_scope__strong_copyleft_reading, gpl_copyleft_scope__enforcement_vacuum_reading).

% DUAL FORMULATION NOTE:
% The gpl_copyleft_scope kernel decomposes into three readings of the same Section 2(b) text: strong copyleft (all code coupling), narrow scope (traditional derivative-work doctrine), and enforcement vacuum (no definitive precedent, so context decides). Each reading is a separate constraint with its own epsilon; this story is the strong reading, where the derivative-work boundary is maximal and the victim set includes every distributor of a linked work.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

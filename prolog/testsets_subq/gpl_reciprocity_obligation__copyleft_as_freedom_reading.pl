% ============================================================================
% CONSTRAINT STORY: gpl_reciprocity_obligation__copyleft_as_freedom_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gpl_reciprocity_obligation__copyleft_as_freedom_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: gpl_reciprocity_obligation__copyleft_as_freedom_reading
 *   human_readable: GPL Reciprocity Obligation (Copyleft-as-Freedom Reading)
 *   domain: software_licensing/intellectual_property/open_source_governance
 *
 * SUMMARY:
 *   The GPL reciprocity obligation is the copyleft condition that derivative
 *   distributions of licensed code carry the same license. This story is one
 *   reading of the contested kernel gpl_reciprocity_obligation: the
 *   copyleft_as_freedom_reading, which holds that viral licensing preserves
 *   user freedoms by preventing proprietary capture. Sibling readings (the
 *   commons reading and the restriction reading) are separate constraints
 *   with their own epsilon and their own beneficiary structures, linked
 *   through network.affects_constraints rather than folded into this one. The
 *   interval spans the license's life from its first version to the present,
 *   over which the obligation moved from a small-community norm to the legal
 *   substrate of the Linux kernel and most embedded devices.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gpl_reciprocity_obligation__copyleft_as_freedom_reading, 0.38).
domain_priors:suppression_score(gpl_reciprocity_obligation__copyleft_as_freedom_reading, 0.62).
domain_priors:theater_ratio(gpl_reciprocity_obligation__copyleft_as_freedom_reading, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gpl_reciprocity_obligation__copyleft_as_freedom_reading, extractiveness, 0.38).
narrative_ontology:constraint_metric(gpl_reciprocity_obligation__copyleft_as_freedom_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(gpl_reciprocity_obligation__copyleft_as_freedom_reading, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gpl_reciprocity_obligation__copyleft_as_freedom_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(gpl_reciprocity_obligation__copyleft_as_freedom_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gpl_reciprocity_obligation__copyleft_as_freedom_reading, tangled_rope).
narrative_ontology:human_readable(gpl_reciprocity_obligation__copyleft_as_freedom_reading, "GPL Reciprocity Obligation (Copyleft-as-Freedom Reading)").
narrative_ontology:topic_domain(gpl_reciprocity_obligation__copyleft_as_freedom_reading, "software_licensing/intellectual_property/open_source_governance").

domain_priors:requires_active_enforcement(gpl_reciprocity_obligation__copyleft_as_freedom_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gpl_reciprocity_obligation__copyleft_as_freedom_reading, '8b718444-6134-4bee-ae2b-9c5b5fcdb952').
narrative_ontology:cs_kernel_codification('8b718444-6134-4bee-ae2b-9c5b5fcdb952', fixed_text).
narrative_ontology:cs_authority_grounding('8b718444-6134-4bee-ae2b-9c5b5fcdb952', lineage).
narrative_ontology:cs_interpretation_layer_present('8b718444-6134-4bee-ae2b-9c5b5fcdb952').
narrative_ontology:cs_reading_relation('8b718444-6134-4bee-ae2b-9c5b5fcdb952', gpl_reciprocity_obligation__copyleft_as_commons_reading, coexists_with).
narrative_ontology:cs_reading_relation('8b718444-6134-4bee-ae2b-9c5b5fcdb952', gpl_reciprocity_obligation__copyleft_as_restriction_reading, influences).
narrative_ontology:cs_axiom('8b718444-6134-4bee-ae2b-9c5b5fcdb952', foundational, proprietary_capture_is_freedom_violation).
narrative_ontology:cs_axiom_status(proprietary_capture_is_freedom_violation, holdable).
narrative_ontology:cs_axiom_grounding('8b718444-6134-4bee-ae2b-9c5b5fcdb952', proprietary_capture_is_freedom_violation, deontological).
narrative_ontology:cs_axiom('8b718444-6134-4bee-ae2b-9c5b5fcdb952', secondary, source_disclosure_alone_is_sufficient_for_freedom).
narrative_ontology:cs_axiom_status(source_disclosure_alone_is_sufficient_for_freedom, overridden).
narrative_ontology:cs_axiom_grounding('8b718444-6134-4bee-ae2b-9c5b5fcdb952', source_disclosure_alone_is_sufficient_for_freedom, empirically_contingent).
narrative_ontology:cs_reference_frame('8b718444-6134-4bee-ae2b-9c5b5fcdb952', user_freedom_preservation).
narrative_ontology:cs_drift_state('8b718444-6134-4bee-ae2b-9c5b5fcdb952', contemporary_locked_hardware_and_service_delivery, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('8b718444-6134-4bee-ae2b-9c5b5fcdb952', '').
narrative_ontology:cs_kernel_id(gpl_reciprocity_obligation__copyleft_as_freedom_reading, gpl_reciprocity_obligation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gpl_reciprocity_obligation__copyleft_as_freedom_reading, downstream_users).
narrative_ontology:constraint_beneficiary(gpl_reciprocity_obligation__copyleft_as_freedom_reading, free_software_contributors).
narrative_ontology:constraint_victim(gpl_reciprocity_obligation__copyleft_as_freedom_reading, proprietary_integrators).
narrative_ontology:constraint_victim(gpl_reciprocity_obligation__copyleft_as_freedom_reading, locked_device_owners).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(gpl_reciprocity_obligation__copyleft_as_freedom_reading, proprietary_integrators).
narrative_ontology:constraint_vindicates(gpl_reciprocity_obligation__copyleft_as_freedom_reading, software_freedom_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds copyrights over much of the GNU userland, drafts the license text (GPLv2, GPLv3), publishes interpretive guidance, and runs a compliance lab responding to violation reports. Its authority rests on stewardship of the text, not on jurisdiction: it can act only where it holds copyright, and it cannot revoke a license once granted. It has pushed the text toward end-user freedom (anti-Tivoization, the Affero variant) over the objections of vendors who preferred GPLv2, and it is bound by its own founding commitments in what it can draft.
narrative_ontology:constraint_stakeholder(gpl_reciprocity_obligation__copyleft_as_freedom_reading, fsf_license_stewards, agenda_setter,
    institutional, generational, constrained, global).

% Software Freedom Conservancy, gpl-violations.org and individual copyright holders negotiate with and sue distributors who ship GPL code without corresponding source. They must hold copyright or act for someone who does, and establishing that a product contains a derivative work is legally hard. Their leverage is settlement, publicity and community pressure rather than damages, and funders who dislike confrontational enforcement can withdraw support. They describe their aim as protecting end users' access to source rather than collecting payment.
narrative_ontology:constraint_stakeholder(gpl_reciprocity_obligation__copyleft_as_freedom_reading, copyleft_compliance_enforcers, agenda_setter,
    organized, biographical, constrained, global).

% Receive source code, the right to modify it, and the right to reinstall on compliant devices. Most never compile anything: the practical benefit is that the code stays inspectable, that a vendor cannot withdraw it, and that forks can exist. They can leave for proprietary platforms at any time, which is why the benefit has to be real rather than locked-in, and the platforms they use daily are largely built on the licensed code.
narrative_ontology:constraint_stakeholder(gpl_reciprocity_obligation__copyleft_as_freedom_reading, downstream_users, beneficiary,
    organized, biographical, mobile, global).

% Write and maintain code under the same license they receive it under. Contributions are effectively irrevocable: once merged, a contributor cannot withdraw the license, and cannot reuse their own work in a proprietary product without the other copyright holders' permission. They draw on the shared pool and on the norm that improvements return to it. Their alternative is contributing to permissively licensed projects, where the same work can be enclosed downstream.
narrative_ontology:constraint_stakeholder(gpl_reciprocity_obligation__copyleft_as_freedom_reading, free_software_contributors, beneficiary,
    moderate, biographical, constrained, global).

% Build licensed code into devices and products. On distribution they must supply corresponding source for the covered work and license their derivative on the same terms, which means giving up exclusivity over their modifications. They can avoid this only by not using the code (for an embedded device, replacing kernel and toolchain) or by buying a separate commercial license from a copyright holder who offers one. Non-compliance is common and enforcement sporadic, so the practical obligation is a mixture of compliance programs and legal risk. They also receive a substantial kernel and toolchain at no royalty, which is why their position is dual.
narrative_ontology:constraint_stakeholder(gpl_reciprocity_obligation__copyleft_as_freedom_reading, proprietary_integrators, payer,
    powerful, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(gpl_reciprocity_obligation__copyleft_as_freedom_reading, proprietary_integrators, beneficiary).

% Buy devices whose firmware contains licensed code but whose bootloaders refuse images not signed by the vendor. They can obtain the source and cannot run it. Under GPLv2, which the Linux kernel remains on, this is lawful; the stewards treat it as a failure of the freedom the license promises and wrote GPLv3's installation-information requirement in response, which most device makers avoided by keeping their kernel on GPLv2. Their recourse is to buy different hardware, and the hardware they own is local and expensive to replace.
narrative_ontology:constraint_stakeholder(gpl_reciprocity_obligation__copyleft_as_freedom_reading, locked_device_owners, payer,
    powerless, biographical, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(gpl_reciprocity_obligation__copyleft_as_freedom_reading, diffuse).
narrative_ontology:fixing_cost_class(gpl_reciprocity_obligation__copyleft_as_freedom_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes one shared permission structure so that code from many independent authors can be combined, distributed and modified without per-use negotiation, and so that the combined work stays available on the same terms to everyone downstream.
% TRANSFER_FUNCTION: Moves source code, modification rights and the associated engineering work from those who distribute derivative products into a non-excludable public pool, and moves reciprocal licensing obligations onto those distributors.
% ABSENT_VOICES: Owners of locked devices, whose freedom is nominally protected but practically undelivered, are not in the room when license versions are drafted; neither are users of network services, who receive no source under GPLv2 or v3. Developers who prefer permissive licensing, and vendors who would take a commercial exception, are minority voices in a drafting process run by the stewards.
% DISAPPEARANCE_RATIONALE: If the reciprocity obligation vanished overnight, the Linux kernel and much of the GNU userland could be enclosed by any distributor: source would stop being published for device firmware, downstream forks would become legally impossible, and the embedded industry would reorganize around proprietary firmware. Contributors who chose copyleft precisely to prevent that would change where they contribute. What would not change is the experience of users of permissively licensed software, or of users who never exercised source rights in the first place.
% FOUNDING_PROBLEM: In the 1980s, improvements to shared software could be privatized by any downstream distributor: a commons could be enclosed by a single proprietary release, and users who received binaries could not study, modify or share them.
% FOUNDING_PROBLEM_CORROBORATION: The stewards and compliance enforcers attest the problem is live, and their continued drafting and litigation is the evidence. Device makers and service providers attest by their behavior that enclosure pressure persists: locked bootloaders and service delivery without source. Permissive-license advocates attest from outside the beneficiary set that the problem is better solved by competitive markets, making the reciprocity cure worse than the disease. No independent adjudicator resolves the dispute.
narrative_ontology:disappearance_verdict(gpl_reciprocity_obligation__copyleft_as_freedom_reading, world_rearranges).
narrative_ontology:founding_problem_status(gpl_reciprocity_obligation__copyleft_as_freedom_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gpl_reciprocity_obligation__copyleft_as_freedom_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gpl_reciprocity_obligation__copyleft_as_freedom_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gpl_reciprocity_obligation__copyleft_as_freedom_reading, 0.38, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gpl_reciprocity_obligation__copyleft_as_freedom_reading_tests).
:- end_tests(gpl_reciprocity_obligation__copyleft_as_freedom_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.38: the obligation imposes real costs on those who build licensed code into products (source disclosure, loss of exclusivity, compliance engineering), but it is a condition on a voluntary grant that can be refused by not using the code, so it does not reach the levels of a debt or labor constraint. Suppression is 0.62: inside the derivative-work boundary the alternatives collapse completely, since there is no lawful path to a proprietary derivative without the copyright holder's separate permission; outside it, nothing is suppressed. Theater is 0.25: enforcement is sporadic and mostly negotiated, yet the compliance work is functional rather than performative. Accessibility collapse is 0.55: once the obligation is understood the proprietary-derivative path closes, but the do-not-use path stays open. Resistance is 0.45: non-compliance is common and permissive-license advocates actively contest the model. The claimed type is tangled_rope because both components are real: a genuine coordination function (a shared, negotiable code pool) and an asymmetric obligation borne by identifiable parties, held in place by copyright enforcement. Note the claim/metric independence: the reading's own framing would predict a pure rope in which everyone gains freedom, and I have not tuned the metrics to that framing. The receipt surface is diffuse because the disclosed source is non-excludable: it enters a pool from which users, contributors and even the integrators who disclosed it draw, so no seat captures it exclusively. Fixing cost is prohibitive for the dominant case, since replacing a Linux-class dependency in an embedded product is a rewrite of the stack.
 *
 * PERSPECTIVAL GAP:
 *   From the steward's seat the obligation is a liberty-granting rule: users gain four freedoms and nobody loses anything they legitimately held. From the integrator's seat the same rule is a forced disclosure obligation backed by copyright liability, and the integrator is simultaneously its payer and a substantial commercial recipient of free kernel work. From the locked device owner's seat the promised freedom never arrives: the source is available and the hardware refuses to run it. From the contributor's seat the rule is a guarantee that their work cannot be enclosed, paid for with the irrevocability of their own contribution. These seats are differentiated structurally (power, exit, scope) rather than by narrative assertion, so the engine can compute them independently.
 *
 * DIRECTIONALITY LOGIC:
 *   downstream_users and free_software_contributors are declared beneficiaries: collectively, the code pool and the rights over it flow toward them. proprietary_integrators and locked_device_owners are declared victims: the first bears compliance cost and non-exclusivity, the second bears lockout. Exit modulates the derived directionality. Integrators have constrained exit because the kernel is load-bearing for their products, so they sit nearer the target end than their power alone would suggest; a powerful-to-0.70 override corrects the derivation's default assumption that a powerful agent is necessarily a beneficiary, which would be wrong here: their power lowers compliance cost, it does not convert the obligation into a subsidy. Locked device owners are powerless and trapped, so they sit nearest the full-target end. The stewards and enforcers are agenda setters rather than beneficiaries: they administer the text and bear its enforcement costs, and their institutional interest in the obligation's survival is real but is not receipt of the extraction.
 *
 * MANDATROPHY ANALYSIS:
 *   The reciprocity mandate is not atrophied. Enforcement is active (compliance programs, litigation, negotiated settlements) and the coordination function is live: a kernel of this scope would not exist in its current form without the reciprocity norm. The receipt surface (diffuse gains, prohibitive fixing cost) describes an exit-cost asymmetry, not an absence of function; it does not by itself make this arrangement inert, because the administrator could not drop the obligation without losing the pool it administers, and the payers are hurt enough to keep litigating over it. What is drifting is delivery rather than function: the freedom the reading promises reaches the source layer reliably and end users unreliably, as locked bootloaders and network-service delivery show. That drift is recorded in drift_state and tracked by the tivoization_delivery_gap and network_service_scope omegas. Were delivery shown to be wholly severed, the reading would degrade toward an inert arrangement for end users while remaining functional for developers: a split verdict, not a single one.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where in the reciprocity obligation does the contested commitment actually sit: the commons it protects, the user freedoms it preserves, or the business models it constrains?',
    'Compare the three sibling readings (commons, freedom, restriction) on their epsilon values and their party sets, and interview license drafters and litigants about which justification actually drives enforcement decisions.',
    'If the kernel''s content is primarily commons-preservation, this reading''s user-freedom framing describes a downstream effect rather than the commitment itself, and its beneficiary set should be the developer commons rather than downstream users.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the kernel''s contested commitment across sibling readings.').

omega_variable(
    tivoization_delivery_gap,
    'Does source disclosure deliver meaningful freedom to end users when device hardware refuses to run modified software?',
    'Compare GPLv2-licensed device fleets on locked bootloaders against GPLv3 anti-Tivoization devices, measuring the fraction of owners actually able to exercise modification rights.',
    'If disclosure alone is insufficient, locked_device_owners remain net payers and the reading''s claim that users are the beneficiaries holds only for the source layer, not for end users.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(tivoization_delivery_gap, empirical, 'Whether source disclosure suffices for user freedom under hardware lockdown.').

omega_variable(
    network_service_scope,
    'Does the reciprocity obligation reach software delivered as a network service, or does service deployment escape it?',
    'Compare adoption of Affero-licensed components by service providers against GPL-licensed equivalents, and observe relicensing behavior when a product shifts from distribution to service.',
    'If services escape the obligation, downstream users of services obtain no source access and a large share of contemporary software use falls outside the constraint''s beneficiary structure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(network_service_scope, empirical, 'Whether network-service delivery escapes the reciprocity obligation.').

omega_variable(
    dual_license_capture,
    'Does the suppression of alternative licensing concentrate commercial gain in copyright holders who sell proprietary exceptions?',
    'Audit dual-licensed projects for the revenue share attributable to customers who buy an exception specifically to avoid the reciprocity obligation.',
    'If substantial, the extraction accrues to a concentrated seat rather than the commons, and the constraint''s receipt structure shifts from diffuse to captured.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(dual_license_capture, empirical, 'Whether copyleft''s suppression of alternative licensing creates concentrated commercial rents.').

omega_variable(
    extraction_or_permission,
    'Is the compliance burden on integrators extraction, or the price of a voluntary permission they could refuse?',
    'Measure how often integrators avoid licensed code when an equivalent permissive alternative exists versus accept it and comply, and compare rewrite cost against compliance cost.',
    'If the burden is the price of a refuseable permission, epsilon is lower than authored and the structural verdict shifts toward pure coordination; if integrators are locked in by infrastructure dependence, it shifts toward pure extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(extraction_or_permission, conceptual, 'Whether the integrator burden is extraction or a voluntary permission price.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gpl_reciprocity_obligation__copyleft_as_freedom_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gpl__tr_t0, gpl_reciprocity_obligation__copyleft_as_freedom_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(gpl__tr_t6, gpl_reciprocity_obligation__copyleft_as_freedom_reading, theater_ratio, 6, 0.12).
narrative_ontology:measurement(gpl__tr_t12, gpl_reciprocity_obligation__copyleft_as_freedom_reading, theater_ratio, 12, 0.15).
narrative_ontology:measurement(gpl__tr_t18, gpl_reciprocity_obligation__copyleft_as_freedom_reading, theater_ratio, 18, 0.19).
narrative_ontology:measurement(gpl__tr_t24, gpl_reciprocity_obligation__copyleft_as_freedom_reading, theater_ratio, 24, 0.22).
narrative_ontology:measurement(gpl__tr_t30, gpl_reciprocity_obligation__copyleft_as_freedom_reading, theater_ratio, 30, 0.25).

% Extraction over time
narrative_ontology:measurement(gpl__be_t0, gpl_reciprocity_obligation__copyleft_as_freedom_reading, base_extractiveness, 0, 0.15).
narrative_ontology:measurement(gpl__be_t6, gpl_reciprocity_obligation__copyleft_as_freedom_reading, base_extractiveness, 6, 0.2).
narrative_ontology:measurement(gpl__be_t12, gpl_reciprocity_obligation__copyleft_as_freedom_reading, base_extractiveness, 12, 0.25).
narrative_ontology:measurement(gpl__be_t18, gpl_reciprocity_obligation__copyleft_as_freedom_reading, base_extractiveness, 18, 0.3).
narrative_ontology:measurement(gpl__be_t24, gpl_reciprocity_obligation__copyleft_as_freedom_reading, base_extractiveness, 24, 0.34).
narrative_ontology:measurement(gpl__be_t30, gpl_reciprocity_obligation__copyleft_as_freedom_reading, base_extractiveness, 30, 0.38).

% Suppression requirement over time
narrative_ontology:measurement(gpl__su_t0, gpl_reciprocity_obligation__copyleft_as_freedom_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(gpl__su_t6, gpl_reciprocity_obligation__copyleft_as_freedom_reading, suppression_requirement, 6, 0.3).
narrative_ontology:measurement(gpl__su_t12, gpl_reciprocity_obligation__copyleft_as_freedom_reading, suppression_requirement, 12, 0.4).
narrative_ontology:measurement(gpl__su_t18, gpl_reciprocity_obligation__copyleft_as_freedom_reading, suppression_requirement, 18, 0.48).
narrative_ontology:measurement(gpl__su_t24, gpl_reciprocity_obligation__copyleft_as_freedom_reading, suppression_requirement, 24, 0.55).
narrative_ontology:measurement(gpl__su_t30, gpl_reciprocity_obligation__copyleft_as_freedom_reading, suppression_requirement, 30, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gpl_reciprocity_obligation__copyleft_as_freedom_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(gpl_reciprocity_obligation__copyleft_as_freedom_reading, gpl_reciprocity_obligation__copyleft_as_commons_reading).
narrative_ontology:affects_constraint(gpl_reciprocity_obligation__copyleft_as_freedom_reading, gpl_reciprocity_obligation__copyleft_as_restriction_reading).

% DUAL FORMULATION NOTE:
% Constraint family gpl_reciprocity_obligation: three readings of one kernel, each authored as a separate constraint with its own epsilon, victim set and stakeholder surface. The commons reading locates the kernel's content in anti-enclosure institutional technology, the freedom reading in user liberties, the restriction reading in business-model constraint. They are linked as peers rather than as upstream/downstream claims because they do not differ in empirical confidence, only in what they locate as the commitment's content.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(gpl_reciprocity_obligation__copyleft_as_freedom_reading, powerful, 0.7).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

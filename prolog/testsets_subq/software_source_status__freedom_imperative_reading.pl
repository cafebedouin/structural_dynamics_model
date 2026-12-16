% ============================================================================
% CONSTRAINT STORY: software_source_status__freedom_imperative_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_software_source_status__freedom_imperative_reading, []).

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
 *   constraint_id: software_source_status__freedom_imperative_reading
 *   human_readable: Proprietary Software Source Restriction (Freedom-Imperative Reading)
 *   domain: software engineering / intellectual property / political economy of technology
 *
 * SUMMARY:
 *   The standing arrangement under contest is proprietary software licensing:
 *   the source code of a program is withheld from the people who run it, and
 *   users receive only a restricted right to execute binaries under terms the
 *   vendor sets and may revise. This story instantiates the
 *   freedom-imperative reading of the software_source_status kernel. From
 *   this seat the license is not a neutral allocation of rights but a
 *   constraint that separates people from the code that structures their
 *   work, records, and devices: they cannot read it, repair it, continue it,
 *   or share it. The reading holds that software freedom is a fundamental
 *   ethical requirement and that proprietary software is an injustice, so
 *   source restriction is assessed as extraction against the user rather than
 *   as a legitimate condition of exchange. The metrics describe the
 *   arrangement's operation as this reading sees it; the claimed type records
 *   that a real coordination function (rights, liability, support, funding)
 *   and an asymmetric transfer run through the same structure.
 *
 * KEY AGENTS:
 *   - proprietary_software_vendors: agenda setter and primary beneficiary (institutional/arbitrage) - writes and enforces license terms, collects license and subscription revenue
 *   - users_of_proprietary_software: primary target (powerless/constrained) - receive binaries only; bear lock-in and unilateral terms
 *   - independent_software_developers: target (moderate/constrained) - build on terms they cannot negotiate
 *   - public_institutions_dependent_on_vendors: institutional target (institutional/constrained) - procure locked systems under long contracts
 *   - free_software_stewards: excluded counter-seat (organized/arbitrage) - maintain source-available alternatives, not party to the license conversation
 *   - regulators_and_courts: analytical observer (institutional/analytical) - interpret and enforce copyright, contract, and anti-circumvention law
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(software_source_status__freedom_imperative_reading, 0.76).
domain_priors:suppression_score(software_source_status__freedom_imperative_reading, 0.78).
domain_priors:theater_ratio(software_source_status__freedom_imperative_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(software_source_status__freedom_imperative_reading, extractiveness, 0.76).
narrative_ontology:constraint_metric(software_source_status__freedom_imperative_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(software_source_status__freedom_imperative_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(software_source_status__freedom_imperative_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(software_source_status__freedom_imperative_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(software_source_status__freedom_imperative_reading, tangled_rope).
narrative_ontology:human_readable(software_source_status__freedom_imperative_reading, "Proprietary Software Source Restriction (Freedom-Imperative Reading)").
narrative_ontology:topic_domain(software_source_status__freedom_imperative_reading, "software engineering / intellectual property / political economy of technology").

domain_priors:requires_active_enforcement(software_source_status__freedom_imperative_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(software_source_status__freedom_imperative_reading, 'caafb0c2-e19d-432e-963b-43f33662f28e').
narrative_ontology:cs_kernel_codification('caafb0c2-e19d-432e-963b-43f33662f28e', formalized).
narrative_ontology:cs_authority_grounding('caafb0c2-e19d-432e-963b-43f33662f28e', extraction).
narrative_ontology:cs_interpretation_layer_present('caafb0c2-e19d-432e-963b-43f33662f28e').
narrative_ontology:cs_reading_relation('caafb0c2-e19d-432e-963b-43f33662f28e', software_source_status__property_rights_reading, forecloses).
narrative_ontology:cs_reading_relation('caafb0c2-e19d-432e-963b-43f33662f28e', software_source_status__pragmatic_development_reading, influences).
narrative_ontology:cs_reading_relation('caafb0c2-e19d-432e-963b-43f33662f28e', software_source_status__utilitarian_hybrid_reading, coexists_with).
narrative_ontology:cs_axiom('caafb0c2-e19d-432e-963b-43f33662f28e', foundational, source_access_is_an_inalienable_user_right).
narrative_ontology:cs_axiom_status(source_access_is_an_inalienable_user_right, holdable).
narrative_ontology:cs_axiom_grounding('caafb0c2-e19d-432e-963b-43f33662f28e', source_access_is_an_inalienable_user_right, deontological).
narrative_ontology:cs_axiom('caafb0c2-e19d-432e-963b-43f33662f28e', foundational, proprietary_restriction_is_categorically_unjust).
narrative_ontology:cs_axiom_status(proprietary_restriction_is_categorically_unjust, holdable).
narrative_ontology:cs_axiom_grounding('caafb0c2-e19d-432e-963b-43f33662f28e', proprietary_restriction_is_categorically_unjust, deontological).
narrative_ontology:cs_reference_frame('caafb0c2-e19d-432e-963b-43f33662f28e', user_sovereignty_over_software).
narrative_ontology:cs_drift_state('caafb0c2-e19d-432e-963b-43f33662f28e', contemporary_platform_and_cloud_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('caafb0c2-e19d-432e-963b-43f33662f28e', '').
narrative_ontology:cs_kernel_id(software_source_status__freedom_imperative_reading, software_source_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(software_source_status__freedom_imperative_reading, proprietary_software_vendors).
narrative_ontology:constraint_victim(software_source_status__freedom_imperative_reading, users_of_proprietary_software).
narrative_ontology:constraint_victim(software_source_status__freedom_imperative_reading, independent_software_developers).
narrative_ontology:constraint_victim(software_source_status__freedom_imperative_reading, public_institutions_dependent_on_vendors).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Write and enforce the license terms: source is withheld, modification and redistribution are reserved, circumvention is forbidden. Justify the terms as protecting investment, allocating liability, and paying for support quality. Collect license and subscription revenue directly, control the roadmap and interoperability, and can change terms unilaterally at the next release.
narrative_ontology:constraint_stakeholder(software_source_status__freedom_imperative_reading, proprietary_software_vendors, agenda_setter,
    institutional, generational, arbitrage, global).

% Receive a binary and a take-it-or-leave-it license. Cannot read, repair, audit, or continue using the software independently of the vendor, and bear lock-in through data formats, workflows, and devices. Exit means abandoning accumulated data and habits, so most stay. Pay in money and in lost control.
narrative_ontology:constraint_stakeholder(software_source_status__freedom_imperative_reading, users_of_proprietary_software, payer,
    powerless, biographical, constrained, global).

% Build on top of proprietary platforms, SDKs, and APIs whose terms may change without notice, sometimes under NDA and patent grants. Gain distribution and tooling from the platform, but lose the ability to fork, port, or maintain their own work if the vendor withdraws. Can choose a free stack instead and lose market access.
narrative_ontology:constraint_stakeholder(software_source_status__freedom_imperative_reading, independent_software_developers, payer,
    moderate, biographical, constrained, global).

% Procure proprietary systems for administration, health, records, and defense under long contracts, certification regimes, and audit rules. Receive support and liability coverage from the vendor, but bear lock-in and escalating costs, and cannot verify the software they run on the public's behalf. Exit is constrained by procurement law, interoperability, and the absence of supported alternatives.
narrative_ontology:constraint_stakeholder(software_source_status__freedom_imperative_reading, public_institutions_dependent_on_vendors, payer,
    institutional, generational, constrained, national).

% Maintain and distribute source-available alternatives under licenses guaranteeing users the freedom to run, study, modify, and share. Argue that source access is a condition of user autonomy, not a vendor concession. Are not party to the proprietary license conversation, though they compete for the same users and are cited by vendors as evidence of openness.
narrative_ontology:constraint_stakeholder(software_source_status__freedom_imperative_reading, free_software_stewards, excluded,
    organized, generational, arbitrage, global).

% Interpret and enforce copyright, contract, and anti-circumvention law, and hear disputes over license terms. Neither collect license fees nor are bound by a single vendor's terms, but their rulings determine whether the restriction is enforceable at all.
narrative_ontology:constraint_stakeholder(software_source_status__freedom_imperative_reading, regulators_and_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(software_source_status__freedom_imperative_reading, proprietary_software_vendors).
narrative_ontology:fixing_cost_class(software_source_status__freedom_imperative_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates rights and obligations over a shared software artifact so that many parties can invest, distribute, support, and rely on it with predictable terms: who may run it, who may modify it, who bears liability, who maintains it.
% TRANSFER_FUNCTION: Moves control over source code, modification rights, and license fees from users and downstream developers to vendors, as the price of using the software.
% ABSENT_VOICES: Users never negotiate the license; terms arrive take-it-or-leave-it. Free-software stewards and would-be modifiers are structurally kept out of the source by copyright, contract, and technical protection measures. They would argue that restrictions on reading, running, and changing code are illegitimate, but the enforcement machinery is what makes their absence possible.
% DISAPPEARANCE_RATIONALE: If proprietary licensing vanished overnight, vendor funding and support models, liability arrangements, and public procurement would reorganize; source would become inspectable and forkable; maintenance would shift to different stewardship and funding institutions. Whether the rearrangement would be better is precisely what the kernel contest is about.
% FOUNDING_PROBLEM: Software production needed a way to coordinate investment, liability, and support across many contributors and customers, and a license is the legal instrument that defines who may do what with a work.
% FOUNDING_PROBLEM_CORROBORATION: Vendors attest the problem is live, citing investment and liability exposure. Free-software stewards and independent legal scholars attest that the coordination is achievable without source restriction, since free-software projects coordinate contributors, distribute liability, and receive support under non-proprietary terms. No party outside the benefiting set attests that proprietary restriction specifically is necessary.
narrative_ontology:disappearance_verdict(software_source_status__freedom_imperative_reading, world_rearranges).
narrative_ontology:founding_problem_status(software_source_status__freedom_imperative_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(software_source_status__freedom_imperative_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(software_source_status__freedom_imperative_reading, 'none', 1).
narrative_ontology:epsilon_provenance(software_source_status__freedom_imperative_reading, 0.76, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(software_source_status__freedom_imperative_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(software_source_status__freedom_imperative_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(software_source_status__freedom_imperative_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is high (0.76 at the end of the interval) because the license transfers control over modification and continuation, not merely a fee: users cannot inspect or repair software they depend on, and terms can change unilaterally. Suppression is higher (0.78) because the arrangement is maintained by legal enforcement (copyright, contract, anti-circumvention) and technical measures, not by users' preference. Theater is moderate (0.40): vendors perform openness through community editions, open APIs, and open-source contributions while retaining the source of the core product. Accessibility collapse is moderate (0.55) because free-software alternatives genuinely exist but are penalized by formats, hardware locks, and procurement. Resistance (0.60) is real: the free-software movement, repair advocates, and competition regulators contest the arrangement. All three tracked metrics share one six-point grid so no metric is silently backfilled at an unexamined time point; the final grid values are the base_properties values.
 *
 * PERSPECTIVAL GAP:
 *   From the vendor seat the arrangement is coordination it built and maintains: a license that funds development, allocates liability, and supports customers. From the user seat the same structure is a constraint on what may be done with a device one owns, backed by law and technical measures. The engine computes the per-seat divergence from the structural data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   The vendor seat is the structural beneficiary: it sets the terms, controls the source, and collects the revenue, so its directionality sits near the beneficiary end. Users are the structural targets: they pay in money and in lost control, and hold constrained exit because data, workflows, and hardware are bound to the vendor, so their d sits near the target end. Independent developers are targets with some platform benefit; public institutions are targets with institutional power but constrained exit. Free-software stewards are excluded rather than coordinated - their exclusion is part of what the enforcement maintains. Regulators sit analytical, neither collecting nor bound by a single vendor's terms.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the founding function (coordinating investment, liability, and support) still requires source restriction, or whether the restriction has outlived the function and is maintained for rent. The classification is tangled_rope rather than snare precisely because the coordination component is real; it is not piton because a concentrated beneficiary still captures the extraction and actively maintains the arrangement, so the cost-asymmetry test fails. If the coordination component were shown separable from restriction (see coordination_requires_restriction), the arrangement would move toward snare; if vendor capture decayed while the machinery persisted theatrically, it would move toward piton. The classification also prevents the reverse error: reading the real coordination function as if it justified the whole transfer.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the freedom-imperative reading of software_source_status diverge structurally from its sibling readings?',
    'Compare the constraints generated for each reading: the property-rights reading locates the disagreement in the legitimacy of the creator''s restriction, the pragmatic reading in development quality, the utilitarian hybrid in aggregate welfare, while this reading locates it in the moral status of the user''s relationship to the code.',
    'If the disagreement is deontological, as this reading holds, no amount of quality or welfare evidence adjudicates between readings; if it is empirical, the sibling readings'' evidence could displace this one.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the kernel contest for this reading.').

omega_variable(
    source_access_inalienability,
    'Can users validly waive source access by accepting a license, or is the right inalienable as this reading claims?',
    'Test whether the right is treated as waivable in analogous regimes (consumer protection, tenant rights, repair rights): if a right can be contracted away, the inalienability premise fails and the constraint becomes a consent-based allocation.',
    'If alienable, the extraction is voluntary exchange and the victim set shrinks to those who cannot meaningfully refuse; if inalienable, the license is void as to that right regardless of acceptance.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(source_access_inalienability, conceptual, 'Whether source access is a waivable term or an inalienable right.').

omega_variable(
    coordination_requires_restriction,
    'Is source restriction structurally necessary for the funding, liability, and support coordination the vendor seat performs, or is the coordination separable from the restriction?',
    'Compare free-software projects'' funding, support, and liability arrangements with proprietary vendors'', and examine whether proprietary restriction earns rents beyond its coordination services.',
    'If separable, the coordination component is cover for extraction and the arrangement trends toward snare; if inseparable, part of the measured extraction is the cost of real coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_requires_restriction, empirical, 'Whether the coordination function can be had without source restriction.').

omega_variable(
    institutional_user_complicity,
    'Are public institutions that procure proprietary systems victims of the constraint or complicit beneficiaries of it?',
    'Examine procurement records and contract terms: whether institutions capture support and liability coverage while bearing lock-in costs, and whether they could procure differently without legal penalty.',
    'If complicit, the institutional seat''s directionality moves toward the beneficiary end and the victim set narrows; if captured, the institutional seat is a target with constrained exit.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(institutional_user_complicity, empirical, 'Whether institutional users bear the constraint or share in it.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(software_source_status__freedom_imperative_reading, 1983, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(soft_tr_t1983, software_source_status__freedom_imperative_reading, theater_ratio, 1983, 0.15).
narrative_ontology:measurement(soft_tr_t1992, software_source_status__freedom_imperative_reading, theater_ratio, 1992, 0.2).
narrative_ontology:measurement(soft_tr_t2001, software_source_status__freedom_imperative_reading, theater_ratio, 2001, 0.25).
narrative_ontology:measurement(soft_tr_t2010, software_source_status__freedom_imperative_reading, theater_ratio, 2010, 0.3).
narrative_ontology:measurement(soft_tr_t2018, software_source_status__freedom_imperative_reading, theater_ratio, 2018, 0.35).
narrative_ontology:measurement(soft_tr_t2026, software_source_status__freedom_imperative_reading, theater_ratio, 2026, 0.4).

% Extraction over time
narrative_ontology:measurement(soft_be_t1983, software_source_status__freedom_imperative_reading, base_extractiveness, 1983, 0.5).
narrative_ontology:measurement(soft_be_t1992, software_source_status__freedom_imperative_reading, base_extractiveness, 1992, 0.56).
narrative_ontology:measurement(soft_be_t2001, software_source_status__freedom_imperative_reading, base_extractiveness, 2001, 0.62).
narrative_ontology:measurement(soft_be_t2010, software_source_status__freedom_imperative_reading, base_extractiveness, 2010, 0.67).
narrative_ontology:measurement(soft_be_t2018, software_source_status__freedom_imperative_reading, base_extractiveness, 2018, 0.72).
narrative_ontology:measurement(soft_be_t2026, software_source_status__freedom_imperative_reading, base_extractiveness, 2026, 0.76).

% Suppression requirement over time
narrative_ontology:measurement(soft_su_t1983, software_source_status__freedom_imperative_reading, suppression_requirement, 1983, 0.55).
narrative_ontology:measurement(soft_su_t1992, software_source_status__freedom_imperative_reading, suppression_requirement, 1992, 0.61).
narrative_ontology:measurement(soft_su_t2001, software_source_status__freedom_imperative_reading, suppression_requirement, 2001, 0.66).
narrative_ontology:measurement(soft_su_t2010, software_source_status__freedom_imperative_reading, suppression_requirement, 2010, 0.71).
narrative_ontology:measurement(soft_su_t2018, software_source_status__freedom_imperative_reading, suppression_requirement, 2018, 0.75).
narrative_ontology:measurement(soft_su_t2026, software_source_status__freedom_imperative_reading, suppression_requirement, 2026, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(software_source_status__freedom_imperative_reading, resource_allocation).
narrative_ontology:affects_constraint(software_source_status__freedom_imperative_reading, software_source_status__pragmatic_development_reading).
narrative_ontology:affects_constraint(software_source_status__freedom_imperative_reading, software_source_status__property_rights_reading).
narrative_ontology:affects_constraint(software_source_status__freedom_imperative_reading, software_source_status__utilitarian_hybrid_reading).

% DUAL FORMULATION NOTE:
% The software_source_status kernel decomposes into four readings of the same arrangement (who may read, run, modify, and share software). Each reading is a separate constraint with its own extractiveness: this one assesses source restriction as a denial of an inalienable user right, the property-rights reading assesses it as legitimate creator control, the pragmatic reading as a quality tradeoff, and the utilitarian hybrid as a context-dependent welfare calculation.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

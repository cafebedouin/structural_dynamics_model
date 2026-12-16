% ============================================================================
% CONSTRAINT STORY: software_source_status__pragmatic_development_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_software_source_status__pragmatic_development_reading, []).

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
 *   constraint_id: software_source_status__pragmatic_development_reading
 *   human_readable: Proprietary Source-Code Control Regime (pragmatic development reading)
 *   domain: software engineering / intellectual property / political economy
 *
 * SUMMARY:
 *   This constraint is the pragmatic-development reading of the
 *   software_source_status kernel. The standing arrangement under contest is
 *   the proprietary source-control regime: source withheld by default, access
 *   governed by copyright, contract, and technical protection measures, with
 *   open licensing available as a voluntary exception. From this seat the
 *   arrangement is not inherently illegitimate. Exclusion is what lets a
 *   non-rival good's development be funded, supported, and made somebody's
 *   accountable job, and permissive open licensing is a legitimate choice
 *   rather than a compromise. What the seat does measure is quality cost:
 *   restricted source narrows peer review, delays defect detection, and turns
 *   the codebase boundary into a rent boundary. Epsilon is therefore
 *   intermediate by construction, because the reading assesses the existing
 *   arrangement and not the open-development arrangement it favors. Committer
 *   note: this file is one reading of the kernel; the freedom-imperative,
 *   property-rights, and utilitarian-hybrid readings are separate constraints
 *   with their own epsilon, beneficiary sets, and types, linked here through
 *   network.affects_constraints.
 *
 * KEY AGENTS:
 *   - proprietary_software_vendors: agenda_setter (institutional/arbitrage) â hold source closed, set license terms, enforce
 *   - platform_consolidators: beneficiary (institutional/arbitrage) â capture the surplus of re-closed open code
 *   - software_users: payer (powerless/constrained) â bear price, lock-in, and security exposure
 *   - downstream_developers: payer (moderate/constrained) â integrate without inspection rights, carry patch burden
 *   - independent_security_researchers: payer (moderate/constrained) â audit blocked or legally hazardous
 *   - open_source_maintainers: excluded (moderate/constrained) â sustain the alternative without setting its terms
 *   - free_software_advocates: excluded (organized/constrained) â hold the freedom reading, not party to settlements
 *   - courts_and_legislatures: observer (institutional/analytical) â adjudicate copyright scope and exemptions
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(software_source_status__pragmatic_development_reading, 0.55).
domain_priors:suppression_score(software_source_status__pragmatic_development_reading, 0.72).
domain_priors:theater_ratio(software_source_status__pragmatic_development_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(software_source_status__pragmatic_development_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(software_source_status__pragmatic_development_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(software_source_status__pragmatic_development_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(software_source_status__pragmatic_development_reading, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(software_source_status__pragmatic_development_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(software_source_status__pragmatic_development_reading, tangled_rope).
narrative_ontology:human_readable(software_source_status__pragmatic_development_reading, "Proprietary Source-Code Control Regime (pragmatic development reading)").
narrative_ontology:topic_domain(software_source_status__pragmatic_development_reading, "software engineering / intellectual property / political economy").

domain_priors:requires_active_enforcement(software_source_status__pragmatic_development_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(software_source_status__pragmatic_development_reading, 'e1d2de05-7e69-40a8-8ef5-1660f8d4fad1').
narrative_ontology:cs_kernel_codification('e1d2de05-7e69-40a8-8ef5-1660f8d4fad1', formalized).
narrative_ontology:cs_authority_grounding('e1d2de05-7e69-40a8-8ef5-1660f8d4fad1', extraction).
narrative_ontology:cs_interpretation_layer_present('e1d2de05-7e69-40a8-8ef5-1660f8d4fad1').
narrative_ontology:cs_reading_relation('e1d2de05-7e69-40a8-8ef5-1660f8d4fad1', software_source_status__freedom_imperative_reading, influences).
narrative_ontology:cs_reading_relation('e1d2de05-7e69-40a8-8ef5-1660f8d4fad1', software_source_status__property_rights_reading, coexists_with).
narrative_ontology:cs_reading_relation('e1d2de05-7e69-40a8-8ef5-1660f8d4fad1', software_source_status__utilitarian_hybrid_reading, influences).
narrative_ontology:cs_axiom('e1d2de05-7e69-40a8-8ef5-1660f8d4fad1', foundational, openness_improves_defect_detection).
narrative_ontology:cs_axiom_status(openness_improves_defect_detection, holdable).
narrative_ontology:cs_axiom_grounding('e1d2de05-7e69-40a8-8ef5-1660f8d4fad1', openness_improves_defect_detection, empirically_contingent).
narrative_ontology:cs_axiom('e1d2de05-7e69-40a8-8ef5-1660f8d4fad1', foundational, proprietary_restriction_not_inherently_illegitimate).
narrative_ontology:cs_axiom_status(proprietary_restriction_not_inherently_illegitimate, holdable).
narrative_ontology:cs_axiom_grounding('e1d2de05-7e69-40a8-8ef5-1660f8d4fad1', proprietary_restriction_not_inherently_illegitimate, conventional).
narrative_ontology:cs_axiom('e1d2de05-7e69-40a8-8ef5-1660f8d4fad1', secondary, permissive_licensing_acceptable).
narrative_ontology:cs_axiom_status(permissive_licensing_acceptable, holdable).
narrative_ontology:cs_axiom_grounding('e1d2de05-7e69-40a8-8ef5-1660f8d4fad1', permissive_licensing_acceptable, instrumental).
narrative_ontology:cs_reference_frame('e1d2de05-7e69-40a8-8ef5-1660f8d4fad1', quality_benchmarked_source_policy).
narrative_ontology:cs_drift_state('e1d2de05-7e69-40a8-8ef5-1660f8d4fad1', contemporary_cloud_consolidation, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('e1d2de05-7e69-40a8-8ef5-1660f8d4fad1', '').
narrative_ontology:cs_kernel_id(software_source_status__pragmatic_development_reading, software_source_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(software_source_status__pragmatic_development_reading, proprietary_software_vendors).
narrative_ontology:constraint_beneficiary(software_source_status__pragmatic_development_reading, platform_consolidators).
narrative_ontology:constraint_victim(software_source_status__pragmatic_development_reading, software_users).
narrative_ontology:constraint_victim(software_source_status__pragmatic_development_reading, downstream_developers).
narrative_ontology:constraint_victim(software_source_status__pragmatic_development_reading, independent_security_researchers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold source closed by default and set the terms on which anyone else may read, modify, or redistribute it. Enforce through copyright, contract, and technical protection measures, and choose selectively when to open a component (usually to commoditize a complement) and when to re-close it. The code boundary is also the pricing boundary: support, warranty, and upgrade paths are sold downstream of it, and the vendor is the single accountable counterparty for defects.
narrative_ontology:constraint_stakeholder(software_source_status__pragmatic_development_reading, proprietary_software_vendors, agenda_setter,
    institutional, generational, arbitrage, global).

% Consume permissively licensed code as free upstream input, operate it as a managed service, and keep the service layer proprietary. They need source open enough upstream that they do not pay for it and closed enough at their own layer to defend margin. Permissive licensing is the hinge they rest on, which is why this reading's tolerance for permissive licenses has a distributional consequence the reading itself does not measure.
narrative_ontology:constraint_stakeholder(software_source_status__pragmatic_development_reading, platform_consolidators, beneficiary,
    institutional, generational, arbitrage, global).

% Buy or subscribe to software whose source they cannot inspect or change. They carry the price, the migration cost of switching, and the security exposure of defects that outside review could have found. Their leverage is aggregate exit, which is slow and individually irrational; the arrangement organizes them into a customer base rather than a negotiating party.
narrative_ontology:constraint_stakeholder(software_source_status__pragmatic_development_reading, software_users, payer,
    powerless, biographical, constrained, global).

% Integrate and maintain systems on code they are licensed to use but not to inspect or repair in the ways their own customers require. They absorb the patch burden when the vendor's release cycle does not match their deployment, and re-implementing around a closed component usually costs more than staying. Interoperability rights and reverse-engineering exemptions determine how much room they have.
narrative_ontology:constraint_stakeholder(software_source_status__pragmatic_development_reading, downstream_developers, payer,
    moderate, biographical, constrained, global).

% Can find defects only where they are permitted to look. License terms and anti-circumvention rules make auditing closed binaries legally hazardous, and coordinated disclosure puts them downstream of the vendor's timetable and publication veto. Some are employed by the vendors, which changes whose findings are publishable.
narrative_ontology:constraint_stakeholder(software_source_status__pragmatic_development_reading, independent_security_researchers, payer,
    moderate, biographical, constrained, global).

% Sustain the alternative this reading points to. They are cited as evidence that open development works while setting neither license policy nor anti-circumvention exemptions, and the permissive-license norm the consolidators depend on is largely made by parties who do not maintain the code. Their exit is nominal (anyone may fork) but socially and economically constrained.
narrative_ontology:constraint_stakeholder(software_source_status__pragmatic_development_reading, open_source_maintainers, excluded,
    moderate, biographical, constrained, global).

% Argue that source access is a matter of freedom rather than defect rates, and that a proprietary license is an injustice regardless of product quality. They are a live faction in the same debate but not a party to licensing settlements, and this reading treats their premise as unnecessary rather than refuted.
narrative_ontology:constraint_stakeholder(software_source_status__pragmatic_development_reading, free_software_advocates, excluded,
    organized, biographical, constrained, global).

% Adjudicate the scope of copyright in code, contract preemption, anti-circumvention exemptions, and interoperability rights. They hear from the other seats, though not equally, and their rulings set how tightly the code boundary can be enforced in each jurisdiction.
narrative_ontology:constraint_stakeholder(software_source_status__pragmatic_development_reading, courts_and_legislatures, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(software_source_status__pragmatic_development_reading, proprietary_software_vendors).
narrative_ontology:fixing_cost_class(software_source_status__pragmatic_development_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates the returns from a non-rival good so that someone can be paid to write, maintain, document, and support software, and assigns an accountable party to a codebase. It furnishes a single responsible counterparty for defects, upgrades, and liability, and a versioned boundary that makes warrantied products possible.
% TRANSFER_FUNCTION: Moves license fees, subscriptions, and support revenue from users and downstream integrators to vendors and platform consolidators; moves maintenance and patch burden in the opposite direction, from vendors to the integrators and users who depend on the closed component. Also moves the value of community-authored code from permissive upstreams into proprietary service layers.
% ABSENT_VOICES: Open-source maintainers and free-software advocates are excluded from the licensing and anti-circumvention forums where the boundary is drawn; users appear only as a customer base and independent researchers only as license-permitted visitors. The objecting voices would say that the code boundary is a rent boundary, and that the people keeping the alternative alive do not set its terms.
% DISAPPEARANCE_RATIONALE: If source control vanished overnight, vendors would lose both the pricing boundary and the liability shield, integrators could patch and interoperate freely, security review would widen sharply, and commercial software investment would reorganize around services, support, and hosted delivery within a few years. The reorganization would be large but not catastrophic: an enormous share of deployed software is already written under open and mixed licenses, which is why this reading treats the arrangement as modifiable rather than foundational.
% FOUNDING_PROBLEM: Software is expensive to write and nearly free to copy. Without enforceable exclusion, anyone could capture the product of a development investment, and under-investment in writing, documenting, and supporting code would follow.
% FOUNDING_PROBLEM_CORROBORATION: Proprietary vendors and their trade associations attest that the problem is live and that exclusion is load-bearing. Open-source maintainers, free-software advocates, and economic researchers outside the beneficiary set attest that it is substantially solved or displaced: support contracts, hosted services, dual licensing, brand, and hardware integration already fund large software efforts without source exclusion, and the same period saw open codebases become the majority of deployed infrastructure. The contest is empirical, not rhetorical: both sides can point to funded software.
narrative_ontology:disappearance_verdict(software_source_status__pragmatic_development_reading, world_rearranges).
narrative_ontology:founding_problem_status(software_source_status__pragmatic_development_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(software_source_status__pragmatic_development_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(software_source_status__pragmatic_development_reading, 'none', 1).
narrative_ontology:epsilon_provenance(software_source_status__pragmatic_development_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(software_source_status__pragmatic_development_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(software_source_status__pragmatic_development_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(software_source_status__pragmatic_development_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is authored at 0.55 rather than at either extreme because this reading grants the exclusion mechanism real work while measuring real surplus: the license premium is only partly tied to marginal service cost, and switching costs and interoperability barriers widen the gap. Suppression is higher (0.72) because persistence runs through active legal and technical enforcement, not through participant preference; anti-circumvention rules and contract terms are the operative machinery. Theater sits at 0.38 and rises across the interval: security review and quality assurance are genuine, but a growing share of enforcement activity defends the boundary itself rather than any user-facing function, and the open-source exception is increasingly performed as a compliance ritual while the service layer is re-closed. Accessibility collapse (0.48) and resistance (0.42) are middling because forks, reimplementation, and open alternatives genuinely exist and are genuinely costly. Fixing cost is authored as prohibitive because the exclusion is load-bearing for commercial funding of development, not because the legal change would be administratively hard. Measurements share one six-point grid so no metric is sampled at a time point where another is not, and the end-point values equal the base properties.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge structurally. From the vendor seat the arrangement is coordination it built and maintains: funding, warranty, and a name to blame. From the user and downstream-integrator seats the same structure reads as enforced extraction, because the price is set above what the service costs and the exit is a migration project. From the researcher seat it reads as a gate on evidence. From the maintainer seat it reads as an apparatus that cites their work as proof of concept while leaving them out of the room. The engine computes these divergences from the declared power and exit data; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Vendors sit near the beneficiary end: they hold the source, set the terms, and collect the transfer, with arbitrage-grade freedom to choose how open to be. Platform consolidators are beneficiaries with a twist: they profit from permissive openness upstream and proprietary closure at their own layer, which is why the permissive-license tolerance in this reading is not distributionally neutral. Users, downstream developers, and independent researchers are targets: they pay, they cannot inspect, and their exits are constrained by switching cost, integration cost, and legal risk respectively. Courts and legislatures sit analytical, neither collecting nor paying. Maintainers and free-software advocates are excluded rather than directed against, which is why they are recorded here as absence rather than as extraction.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification matters because both simpler readings are available and each would mislabel the arrangement. A pure-extraction read would treat the source boundary as cover for rents and miss the genuine allocation and liability functions that make funded software products possible. A pure-coordination read would treat the boundary as neutral infrastructure and miss that the price is partly decoupled from service cost and that enforcement is directed at preserving the boundary rather than at serving users. Tangled rope holds both at once and requires the enforcement flag, which is exactly the structural fact: this arrangement must be actively defended. The R5 interview is deliberately left contested rather than dead, because the funding problem is plausibly still live for commercial software while the quality justification for closure is plausibly obsolete; the mismatch consumer should not flag a zombie here without cross-checking the maintainer and consolidator seats.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'This story is one reading of kernel software_source_status. Would a sibling reading (freedom-imperative, property-rights, utilitarian-hybrid) change the structural classification of the same standing arrangement?',
    'Cross-reading comparison of the sibling constraint files: same referent, independently authored epsilon and beneficiary/victim sets. Where two readings differ only in evaluation of identical structural data, the difference is a reading effect; where they differ in the data, the kernel is structurally underdetermined.',
    'If the readings converge on structural data, the kernel is contested only evaluatively. If they diverge on beneficiary/victim sets, each reading is a genuinely distinct constraint and the family must be compared as such rather than averaged.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Kernel-reading under-determination: this is one of four declared readings of software_source_status.').

omega_variable(
    recoupment_versus_rent_in_source_control,
    'How much of what source closure captures is recoupment of development cost, and how much is rent from market power and switching costs?',
    'Compare margins and R&D intensity across software segments with high versus low source restriction; examine pricing of interoperability and of license renewals where switching costs differ; consult discovery material in copyright and antitrust litigation.',
    'If mostly recoupment, epsilon should sit low and the arrangement is near a rope for this seat. If mostly rent, epsilon should rise and the extraction component of the tangled-rope claim dominates the coordination component. This is the single largest lever on the classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(recoupment_versus_rent_in_source_control, empirical, 'Whether the source boundary prices investment or market power.').

omega_variable(
    peer_review_quality_attribution,
    'How much of open development''s measured quality advantage is attributable to source visibility itself, rather than to modularity, contributor selection, or the absence of a sales incentive?',
    'Compare defect-detection rates in settings that vary source visibility while holding team, process, and codebase roughly constant: staged disclosure programs, security embargoes, inner-source corporate programs, and dual-licensed products with open and closed editions.',
    'If source visibility carries little independent effect, this reading''s foundational axiom is weak and the case for openness rests on other mechanisms (reuse, forkability) that also bound the property reading. If it carries a large effect, the pragmatic case is strong and the extraction component of closure is correspondingly higher.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(peer_review_quality_attribution, empirical, 'Attribution of open development''s quality advantage to visibility.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(software_source_status__pragmatic_development_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(soft_tr_t0, software_source_status__pragmatic_development_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(soft_tr_t6, software_source_status__pragmatic_development_reading, theater_ratio, 6, 0.22).
narrative_ontology:measurement(soft_tr_t12, software_source_status__pragmatic_development_reading, theater_ratio, 12, 0.26).
narrative_ontology:measurement(soft_tr_t18, software_source_status__pragmatic_development_reading, theater_ratio, 18, 0.3).
narrative_ontology:measurement(soft_tr_t24, software_source_status__pragmatic_development_reading, theater_ratio, 24, 0.34).
narrative_ontology:measurement(soft_tr_t30, software_source_status__pragmatic_development_reading, theater_ratio, 30, 0.38).

% Extraction over time
narrative_ontology:measurement(soft_be_t0, software_source_status__pragmatic_development_reading, base_extractiveness, 0, 0.52).
narrative_ontology:measurement(soft_be_t6, software_source_status__pragmatic_development_reading, base_extractiveness, 6, 0.5).
narrative_ontology:measurement(soft_be_t12, software_source_status__pragmatic_development_reading, base_extractiveness, 12, 0.47).
narrative_ontology:measurement(soft_be_t18, software_source_status__pragmatic_development_reading, base_extractiveness, 18, 0.49).
narrative_ontology:measurement(soft_be_t24, software_source_status__pragmatic_development_reading, base_extractiveness, 24, 0.53).
narrative_ontology:measurement(soft_be_t30, software_source_status__pragmatic_development_reading, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(soft_su_t0, software_source_status__pragmatic_development_reading, suppression_requirement, 0, 0.58).
narrative_ontology:measurement(soft_su_t6, software_source_status__pragmatic_development_reading, suppression_requirement, 6, 0.64).
narrative_ontology:measurement(soft_su_t12, software_source_status__pragmatic_development_reading, suppression_requirement, 12, 0.72).
narrative_ontology:measurement(soft_su_t18, software_source_status__pragmatic_development_reading, suppression_requirement, 18, 0.76).
narrative_ontology:measurement(soft_su_t24, software_source_status__pragmatic_development_reading, suppression_requirement, 24, 0.74).
narrative_ontology:measurement(soft_su_t30, software_source_status__pragmatic_development_reading, suppression_requirement, 30, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(software_source_status__pragmatic_development_reading, resource_allocation).
narrative_ontology:affects_constraint(software_source_status__pragmatic_development_reading, software_source_status__freedom_imperative_reading).
narrative_ontology:affects_constraint(software_source_status__pragmatic_development_reading, software_source_status__property_rights_reading).
narrative_ontology:affects_constraint(software_source_status__pragmatic_development_reading, software_source_status__utilitarian_hybrid_reading).

% DUAL FORMULATION NOTE:
% Constraint family software_source_status, decomposed per the epsilon-invariance principle: one kernel, four readings, each emitted as its own story with its own epsilon rather than one story with a measurement parameter. This reading assesses the standing proprietary source-control arrangement instrumentally; a sibling assessing it deontically will report a different epsilon over the same referent, which is a difference of reading, not of structure.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

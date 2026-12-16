% ============================================================================
% CONSTRAINT STORY: fisa_702_statutory_text__foreign_target_strict_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-02-07
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_fisa_702_statutory_text__foreign_target_strict_reading, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: fisa_702_statutory_text__foreign_target_strict_reading
 *   human_readable: FISA Section 702 Foreign-Target Collection Authority (Strict Statutory Reading)
 *   domain: constitutional_law/national_security/surveillance_policy
 *
 * SUMMARY:
 *   Section 702 authorizes the Attorney General and the Director of National
 *   Intelligence to compel service providers to hand over communications of
 *   non-U.S. persons reasonably believed to be abroad, under targeting and
 *   minimization procedures approved by the Foreign Intelligence Surveillance
 *   Court. This story is the strict statutory reading of that kernel: the
 *   'foreign target' language is an exclusivity limit (both sender and
 *   primary investigative interest must be foreign), incidentally collected
 *   U.S. person data must be minimized in the sense of deletion and
 *   inaccessibility for domestic purposes, and FBI queries of the repository
 *   for domestic crime are categorically outside the authority. It is one of
 *   three linked readings of fisa_702_statutory_text: the incidental
 *   collection reading would permit retention and warrantless query for
 *   foreign-intelligence purposes, and the constitutional floor reading would
 *   hold that the Fourth Amendment requires a probable-cause warrant for U.S.
 *   person content regardless of what the statute says.
 *
 * KEY AGENTS:
 *   - nsa_collection_elements: Primary administrator and beneficiary (institutional/constrained) â conducts the collection and holds the repository
 *   - fbi_query_personnel: Secondary beneficiary (organized/constrained) â queries the repository; under this reading its domestic-purpose queries are ultra vires
 *   - foreign_targets_abroad: Primary target (powerless/trapped) â the intended objects of collection, warrantless and unrepresented
 *   - telecommunications_service_providers: Compelled intermediary (institutional/trapped) â bears the directives and the secrecy obligation
 *   - incidentally_collected_us_persons: Protected class under this reading (moderate/constrained) â the class minimization exists for; retains Fourth Amendment protections
 *   - fisa_court: Administrator and sole adjudicator (institutional/constrained)
 *   - congress: Authorizer under a sunset (institutional/mobile)
 *   - civil_liberties_litigants: Excluded voice (organized/constrained)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(fisa_702_statutory_text__foreign_target_strict_reading, 0.18).
domain_priors:suppression_score(fisa_702_statutory_text__foreign_target_strict_reading, 0.55).
domain_priors:theater_ratio(fisa_702_statutory_text__foreign_target_strict_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(fisa_702_statutory_text__foreign_target_strict_reading, extractiveness, 0.18).
narrative_ontology:constraint_metric(fisa_702_statutory_text__foreign_target_strict_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(fisa_702_statutory_text__foreign_target_strict_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(fisa_702_statutory_text__foreign_target_strict_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(fisa_702_statutory_text__foreign_target_strict_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(fisa_702_statutory_text__foreign_target_strict_reading, tangled_rope).
narrative_ontology:human_readable(fisa_702_statutory_text__foreign_target_strict_reading, "FISA Section 702 Foreign-Target Collection Authority (Strict Statutory Reading)").
narrative_ontology:topic_domain(fisa_702_statutory_text__foreign_target_strict_reading, "constitutional_law/national_security/surveillance_policy").

domain_priors:requires_active_enforcement(fisa_702_statutory_text__foreign_target_strict_reading).
narrative_ontology:has_sunset_clause(fisa_702_statutory_text__foreign_target_strict_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(fisa_702_statutory_text__foreign_target_strict_reading, 'a5dfbcb5-04df-4903-9d70-3cab518c99b4').
narrative_ontology:cs_kernel_codification('a5dfbcb5-04df-4903-9d70-3cab518c99b4', fixed_text).
narrative_ontology:cs_authority_grounding('a5dfbcb5-04df-4903-9d70-3cab518c99b4', lineage).
narrative_ontology:cs_interpretation_layer_present('a5dfbcb5-04df-4903-9d70-3cab518c99b4').
narrative_ontology:cs_reading_relation('a5dfbcb5-04df-4903-9d70-3cab518c99b4', fisa_702_statutory_text__incidental_collection_reading, forecloses).
narrative_ontology:cs_reading_relation('a5dfbcb5-04df-4903-9d70-3cab518c99b4', fisa_702_statutory_text__constitutional_floor_reading, influences).
narrative_ontology:cs_axiom('a5dfbcb5-04df-4903-9d70-3cab518c99b4', foundational, foreign_target_limit_is_exclusive).
narrative_ontology:cs_axiom_status(foreign_target_limit_is_exclusive, holdable).
narrative_ontology:cs_axiom_grounding('a5dfbcb5-04df-4903-9d70-3cab518c99b4', foreign_target_limit_is_exclusive, conventional).
narrative_ontology:cs_axiom('a5dfbcb5-04df-4903-9d70-3cab518c99b4', foundational, minimization_requires_deletion_not_access_restriction).
narrative_ontology:cs_axiom_status(minimization_requires_deletion_not_access_restriction, holdable).
narrative_ontology:cs_axiom_grounding('a5dfbcb5-04df-4903-9d70-3cab518c99b4', minimization_requires_deletion_not_access_restriction, deontological).
narrative_ontology:cs_reference_frame('a5dfbcb5-04df-4903-9d70-3cab518c99b4', foreign_target_exclusivity_and_deletion).
narrative_ontology:cs_drift_state('a5dfbcb5-04df-4903-9d70-3cab518c99b4', post_reauthorization_practice, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('a5dfbcb5-04df-4903-9d70-3cab518c99b4', '').
narrative_ontology:cs_kernel_id(fisa_702_statutory_text__foreign_target_strict_reading, fisa_702_statutory_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(fisa_702_statutory_text__foreign_target_strict_reading, nsa_collection_elements).
narrative_ontology:constraint_beneficiary(fisa_702_statutory_text__foreign_target_strict_reading, fbi_query_personnel).
narrative_ontology:constraint_beneficiary(fisa_702_statutory_text__foreign_target_strict_reading, incidentally_collected_us_persons).
narrative_ontology:constraint_victim(fisa_702_statutory_text__foreign_target_strict_reading, foreign_targets_abroad).
narrative_ontology:constraint_victim(fisa_702_statutory_text__foreign_target_strict_reading, telecommunications_service_providers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(fisa_702_statutory_text__foreign_target_strict_reading, telecommunications_service_providers).
narrative_ontology:constraint_vindicates(fisa_702_statutory_text__foreign_target_strict_reading, foreign_target_exclusivity_principle).
narrative_ontology:constraint_vindicates(fisa_702_statutory_text__foreign_target_strict_reading, minimization_as_deletion_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Selects the foreign-target selectors, receives the communications from compelled providers, stores them in the Section 702 repository, and applies the minimization procedures. Under this reading its authority runs only to communications where the sender and the primary investigative interest are non-U.S. persons abroad; anything else in the repository is there incidentally and must be purged rather than merely firewalled. It is judged by the intelligence it produces, so it has no internal incentive to shrink the repository.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__foreign_target_strict_reading, nsa_collection_elements, agenda_setter,
    institutional, generational, constrained, global).

% Query the repository by U.S. person identifier for investigative leads. Under this reading the repository is not a domestic investigative resource at all: queries tied to domestic crime, or run without a foreign-intelligence purpose, are outside the authority, and the query logs are the only record of whether that line was crossed. Queries are cheap, logged unevenly, and audited after the fact.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__foreign_target_strict_reading, fbi_query_personnel, agenda_setter,
    organized, biographical, constrained, national).

% Reviews and approves the targeting and minimization procedures, hears only the government ex parte, and issues orders binding the collection. Under this reading its task is to enforce the foreign-target limit and the deletion duty, not to license a broad retention regime; its opinions finding querying violations are the only record in the system showing that practice departed from the text.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__foreign_target_strict_reading, fisa_court, agenda_setter,
    institutional, generational, constrained, national).

% Receive directives compelling them to hand over communications and to keep the arrangement secret. Refusal carries contempt exposure; compliance carries compensation and immunity from customer suits. They cannot tell customers what was disclosed, and they bear the engineering and legal cost of compliance. Theirs is the only seat that sees both the directive and the traffic.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__foreign_target_strict_reading, telecommunications_service_providers, payer,
    institutional, biographical, trapped, global).
narrative_ontology:stakeholder_secondary_role(fisa_702_statutory_text__foreign_target_strict_reading, telecommunications_service_providers, beneficiary).

% Are the intended objects of collection: non-U.S. persons outside the United States whose communications are taken with no warrant, no notice, and no adversarial process. Under this reading their collection is the statute's legitimate scope, but they bear it in full; they cannot learn of it, cannot challenge it, and cannot change providers to escape it.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__foreign_target_strict_reading, foreign_targets_abroad, payer,
    powerless, biographical, trapped, global).

% Appear in the repository only because they communicated with a foreign target. Under this reading they are the class the minimization rules exist for: their content is to be deleted, not merely restricted behind an access control, and their identifiers are not to be queried for domestic purposes. They retain Fourth Amendment protections the statute does not purport to displace, but they cannot see what was retained and depend on the government's own logs.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__foreign_target_strict_reading, incidentally_collected_us_persons, beneficiary,
    moderate, biographical, constrained, national).

% Authorizes the authority under a sunset and can amend the text at reauthorization. Under this reading it wrote an exclusivity limit and a deletion duty; the reauthorization cycle is the only point at which the text can be made to match practice, and the intelligence committees' access to the classified record is the only basis for its judgment.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__foreign_target_strict_reading, congress, agenda_setter,
    institutional, generational, mobile, national).

% Would contest the retention and querying regime, but are shut out of the ex parte proceedings and cannot show standing without evidence of their own collection, which is secret. They may file as amici where the court permits and lobby at reauthorization, but they never see the record they are arguing about.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__foreign_target_strict_reading, civil_liberties_litigants, excluded,
    organized, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(fisa_702_statutory_text__foreign_target_strict_reading, nsa_collection_elements).
narrative_ontology:fixing_cost_class(fisa_702_statutory_text__foreign_target_strict_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes one lawful channel for foreign-intelligence collection against non-U.S. persons abroad: standardized directives to providers, a single court approving targeting and minimization, and a repository shared across agencies. It solves the problem that communications cross many providers and jurisdictions, so that piecemeal collection would require separate legal process for each hop.
% TRANSFER_FUNCTION: Moves communications content and metadata from foreign targets abroad, and from providers compelled to surrender them, into a government repository accessible to the intelligence agencies. Inside the government it moves access from the collecting agency to the querying agency; from the target's side it moves information with nothing returned.
% ABSENT_VOICES: The foreign targets abroad, who are never notified and have no standing or counsel, and the incidentally collected U.S. persons, who cannot demonstrate what was collected about them. In the court the government is the only party; civil liberties organizations appear only as amici where invited.
% DISAPPEARANCE_RATIONALE: If the statutory authority vanished overnight, the compelled-provider directives would lapse, the repository would lose its legal basis, the minimization duties that protect U.S. persons would go with it, and collection against non-U.S. persons abroad would shift to executive-order authorities with no judicial approval process at all. What depends on the text is the legal architecture, not the collection.
% FOUNDING_PROBLEM: After communications moved to internet backbone and to services hosted abroad, the pre-2008 FISA framework still tied collection to a single carrier and to probable-cause orders, so foreign-target collection kept dragging U.S. infrastructure into a warrant regime built for domestic telephone calls. Congress created a foreign-target-only authority with court-approved procedures to close that gap.
% FOUNDING_PROBLEM_CORROBORATION: The executive branch attests the problem is live and cites thwarted plots. The FISC's querying opinions, the Privacy and Civil Liberties Oversight Board's reports (independent of the agencies), and reauthorization testimony from outside the beneficiary agencies attest that the gap between the written limit and operational practice has grown, which contests whether the arrangement still solves the problem it was built for. No foreign target attests anything, because none can see the collection.
narrative_ontology:disappearance_verdict(fisa_702_statutory_text__foreign_target_strict_reading, world_rearranges).
narrative_ontology:founding_problem_status(fisa_702_statutory_text__foreign_target_strict_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(fisa_702_statutory_text__foreign_target_strict_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(fisa_702_statutory_text__foreign_target_strict_reading, 'none', 1).
narrative_ontology:epsilon_provenance(fisa_702_statutory_text__foreign_target_strict_reading, 0.18, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(fisa_702_statutory_text__foreign_target_strict_reading_tests).
:- end_tests(fisa_702_statutory_text__foreign_target_strict_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored low (0.18) because on this reading the U.S. person's exposure is bounded by deletion rather than by an access control, and the rights-holder keeps Fourth Amendment protection the statute does not purport to displace; the residual extraction falls on foreign targets abroad, collected without warrant or notice, and on providers compelled to assist. Suppression is moderate (0.55) because the mechanism is secrecy and compulsion rather than open coercion: the target cannot learn of the collection and the provider cannot disclose it. Theater is moderate (0.35): the minimization regime is part engineering and part procedural performance, and the querying record is where performance and function diverge. Accessibility collapse (0.60) is mid-range: for the foreign target alternatives are gone, while for the U.S. person this reading insists that alternatives (a warrant requirement) survive. Resistance (0.40) comes from civil liberties litigants and from the FISC's own querying findings. The claim (tangled_rope) and the metrics are authored independently; the engine computes each seat's type from the structural data. Gain accrues to nsa_collection_elements, the seat that holds and exploits the repository; fixing is prohibitive because the benefit of the arrangement is concentrated in the agencies while the cost of purging is borne immediately by them. The sunset clause is real but has functioned as a reauthorization lever rather than as a transition.
 *
 * PERSPECTIVAL GAP:
 *   From the agencies' seat the statute is a coordination framework that finally gives foreign-intelligence collection a lawful, court-supervised channel. From the foreign target's seat it is pure extraction: comprehensive collection with no notice, no standing, and no remedy. From the incidentally collected U.S. person's seat the same text is either a shield or a license depending on which reading controls, and the person cannot see enough to tell which is operating.
 *
 * DIRECTIONALITY LOGIC:
 *   The collecting and querying agencies are structural beneficiaries: the authority subsidizes them with access and lawful cover, so their d sits near the beneficiary end. Foreign targets abroad are full targets: they bear collection and receive nothing, so their d sits near the target end. Providers sit in the compelled-intermediary middle-high band: costs and immunity arrive together, and trapped exit pushes them toward the target side. Incidentally collected U.S. persons are declared beneficiaries under this reading because the deletion and no-domestic-query rules run to their benefit; a reading that treated the data as retainable would move them into the victim set and raise their d sharply. The FISC and Congress are agenda setters, not payers.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the retention-and-query regime is genuine coordination with an extraction side (tangled rope) or extraction wearing a coordination story (snare). On the strict reading the coordination function is real and separable: provider legal process, a single approving court, and standardized targeting solve a genuine collective-action problem, and the U.S. person protections are the part of the structure that actually protects. The querying practice is the part that resembles a snare inside a rope, which is precisely why the reading matters: it says the extraction is unauthorized rather than authorized-but-bounded. If the repository were in fact retained and queried for domestic crime, the same structure would be a snare from the U.S. person's seat, which is what the omegas are there to detect.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_structure,
    'How does this reading of the Section 702 kernel differ structurally from the incidental-collection and constitutional-floor readings?',
    'Compare the three readings as separate constraints side by side, each with its own victim set, querying rule, and epsilon.',
    'If the incidental collection reading governs, incidentally collected U.S. persons enter the victim set and extractiveness rises substantially; if the constitutional floor reading governs, the statute is displaced by a warrant requirement and the foreign-target limit becomes secondary.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_committer_structure, conceptual, 'This constraint is one reading (foreign_target_strict_reading) of the kernel fisa_702_statutory_text; the disagreement is located at the legal status of incidentally collected U.S. person data and the permitted purposes of database queries.').

omega_variable(
    minimization_access_vs_deletion,
    'Does the minimization requirement operate as deletion and segregation of incidentally collected U.S. person data, or as access restriction inside a retained repository?',
    'Inspect repository architecture and retention logs: whether purged content is recoverable, and whether retention is limited to access-controlled partitions.',
    'If minimization is access restriction rather than deletion, the U.S. person extraction this reading scores as near zero is real, and the reading''s low epsilon is wrong for the arrangement as implemented.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(minimization_access_vs_deletion, empirical, 'Whether minimization means deletion or merely firewalled access.').

omega_variable(
    query_purpose_classification,
    'Are FBI queries of the Section 702 repository in fact tied to foreign-intelligence purposes, or to domestic criminal investigation?',
    'Independent audit of query identifiers against the underlying case files, rather than the FBI''s own purpose labels.',
    'If a material share of queries serve domestic crime, the strict reading''s central prohibition is being violated at scale and effective extraction from U.S. persons is far above the base score.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(query_purpose_classification, empirical, 'Whether query purposes match the stated foreign-intelligence justification.').

omega_variable(
    foreignness_determination_accuracy,
    'How reliably does the collection-time determination establish that the sender is a non-U.S. person abroad?',
    'Sampled review of selector-level targeting determinations against nationality and location evidence.',
    'Misdetermination puts U.S. persons into the collection on the same footing as foreign targets, converting the foreign-target limit from a structural guarantee into a probabilistic filter.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(foreignness_determination_accuracy, empirical, 'Accuracy of the foreignness and abroad determinations that the exclusivity limit depends on.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(fisa_702_statutory_text__foreign_target_strict_reading, 2008, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fisa_tr_t2008, fisa_702_statutory_text__foreign_target_strict_reading, theater_ratio, 2008, 0.2).
narrative_ontology:measurement_basis(fisa_tr_t2008, observed).
narrative_ontology:measurement(fisa_tr_t2011, fisa_702_statutory_text__foreign_target_strict_reading, theater_ratio, 2011, 0.22).
narrative_ontology:measurement_basis(fisa_tr_t2011, observed).
narrative_ontology:measurement(fisa_tr_t2013, fisa_702_statutory_text__foreign_target_strict_reading, theater_ratio, 2013, 0.3).
narrative_ontology:measurement_basis(fisa_tr_t2013, observed).
narrative_ontology:measurement(fisa_tr_t2015, fisa_702_statutory_text__foreign_target_strict_reading, theater_ratio, 2015, 0.36).
narrative_ontology:measurement_basis(fisa_tr_t2015, observed).
narrative_ontology:measurement(fisa_tr_t2018, fisa_702_statutory_text__foreign_target_strict_reading, theater_ratio, 2018, 0.4).
narrative_ontology:measurement_basis(fisa_tr_t2018, observed).
narrative_ontology:measurement(fisa_tr_t2020, fisa_702_statutory_text__foreign_target_strict_reading, theater_ratio, 2020, 0.44).
narrative_ontology:measurement_basis(fisa_tr_t2020, observed).
narrative_ontology:measurement(fisa_tr_t2022, fisa_702_statutory_text__foreign_target_strict_reading, theater_ratio, 2022, 0.38).
narrative_ontology:measurement_basis(fisa_tr_t2022, observed).
narrative_ontology:measurement(fisa_tr_t2024, fisa_702_statutory_text__foreign_target_strict_reading, theater_ratio, 2024, 0.35).
narrative_ontology:measurement_basis(fisa_tr_t2024, observed).

% Extraction over time
narrative_ontology:measurement(fisa_be_t2008, fisa_702_statutory_text__foreign_target_strict_reading, base_extractiveness, 2008, 0.12).
narrative_ontology:measurement_basis(fisa_be_t2008, observed).
narrative_ontology:measurement(fisa_be_t2011, fisa_702_statutory_text__foreign_target_strict_reading, base_extractiveness, 2011, 0.14).
narrative_ontology:measurement_basis(fisa_be_t2011, observed).
narrative_ontology:measurement(fisa_be_t2013, fisa_702_statutory_text__foreign_target_strict_reading, base_extractiveness, 2013, 0.24).
narrative_ontology:measurement_basis(fisa_be_t2013, observed).
narrative_ontology:measurement(fisa_be_t2015, fisa_702_statutory_text__foreign_target_strict_reading, base_extractiveness, 2015, 0.22).
narrative_ontology:measurement_basis(fisa_be_t2015, observed).
narrative_ontology:measurement(fisa_be_t2018, fisa_702_statutory_text__foreign_target_strict_reading, base_extractiveness, 2018, 0.26).
narrative_ontology:measurement_basis(fisa_be_t2018, observed).
narrative_ontology:measurement(fisa_be_t2020, fisa_702_statutory_text__foreign_target_strict_reading, base_extractiveness, 2020, 0.3).
narrative_ontology:measurement_basis(fisa_be_t2020, observed).
narrative_ontology:measurement(fisa_be_t2022, fisa_702_statutory_text__foreign_target_strict_reading, base_extractiveness, 2022, 0.22).
narrative_ontology:measurement_basis(fisa_be_t2022, observed).
narrative_ontology:measurement(fisa_be_t2024, fisa_702_statutory_text__foreign_target_strict_reading, base_extractiveness, 2024, 0.18).
narrative_ontology:measurement_basis(fisa_be_t2024, observed).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(fisa_702_statutory_text__foreign_target_strict_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(fisa_702_statutory_text__foreign_target_strict_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(fisa_702_statutory_text__foreign_target_strict_reading, fisa_702_statutory_text__incidental_collection_reading).
narrative_ontology:affects_constraint(fisa_702_statutory_text__foreign_target_strict_reading, fisa_702_statutory_text__constitutional_floor_reading).

% DUAL FORMULATION NOTE:
% Constraint family of three readings of one kernel. This reading is the narrow one: foreign-target exclusivity plus deletion. Its epsilon is low because U.S. persons are outside the authorized scope; the incidental collection reading shares the same referent but scores extraction higher because it retains and queries the data; the constitutional floor reading treats the statute as irrelevant to the Fourth Amendment question. The readings are linked so contamination analysis can propagate between them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

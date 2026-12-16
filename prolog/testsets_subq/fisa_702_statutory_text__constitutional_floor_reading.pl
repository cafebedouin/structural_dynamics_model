% ============================================================================
% CONSTRAINT STORY: fisa_702_statutory_text__constitutional_floor_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_fisa_702_statutory_text__constitutional_floor_reading, []).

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
 *   constraint_id: fisa_702_statutory_text__constitutional_floor_reading
 *   human_readable: Section 702 Query Access to U.S. Person Communications Content (Constitutional-Floor Reading)
 *   domain: constitutional_law/national_security
 *
 * SUMMARY:
 *   Section 702 of FISA authorizes the government to compel U.S. service
 *   providers to produce communications directed at non-U.S. persons abroad;
 *   the material is stored and can be queried by NSA and FBI analysts against
 *   U.S. person identifiers. This story is one reading of that kernel:
 *   however the statute is construed, a query of stored content is a Fourth
 *   Amendment search, so individualized probable cause review must precede
 *   it, and neither the foreign/domestic distinction nor the lawfulness of
 *   the underlying collection bears on that requirement. The standing
 *   arrangement the reading is about is the warrantless query regime:
 *   administered ex parte by the FISC, enforced by directives and
 *   nondisclosure, consumed by the executive. The story is CLAIMED as tangled
 *   rope because the collection coordinates a real foreign-intelligence
 *   problem while the query channel extracts from persons who are not its
 *   targets. The metrics are authored independently of that claim and
 *   describe what this reading sees: modest base extraction, high
 *   suppression, moderate theater, real but ineffective resistance.
 *
 * KEY AGENTS:
 *   - executive_intelligence_agencies: agenda setter and beneficiary (institutional/constrained) - runs collection and queries, consumes the intelligence
 *   - foreign_intelligence_surveillance_court: authorizing seat (institutional/constrained) - ex parte review, defines the query standard
 *   - telecom_and_platform_providers: payer (organized/constrained) - compelled production, gagged, narrow litigation route
 *   - us_persons_in_collected_corpus: primary target (powerless/trapped) - searched without individualized review, no notice
 *   - criminal_defendants: payer (moderate/trapped) - face query-derived evidence, challenge depends on disclosure
 *   - civil_liberties_litigants: excluded voice (organized/constrained) - would contest but is not in the FISC room
 *   - privacy_and_civil_liberties_oversight_board: analytical observer (organized/analytical) - outside review and recommendation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(fisa_702_statutory_text__constitutional_floor_reading, 0.25).
domain_priors:suppression_score(fisa_702_statutory_text__constitutional_floor_reading, 0.82).
domain_priors:theater_ratio(fisa_702_statutory_text__constitutional_floor_reading, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(fisa_702_statutory_text__constitutional_floor_reading, extractiveness, 0.25).
narrative_ontology:constraint_metric(fisa_702_statutory_text__constitutional_floor_reading, suppression_requirement, 0.82).
narrative_ontology:constraint_metric(fisa_702_statutory_text__constitutional_floor_reading, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(fisa_702_statutory_text__constitutional_floor_reading, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(fisa_702_statutory_text__constitutional_floor_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(fisa_702_statutory_text__constitutional_floor_reading, tangled_rope).
narrative_ontology:human_readable(fisa_702_statutory_text__constitutional_floor_reading, "Section 702 Query Access to U.S. Person Communications Content (Constitutional-Floor Reading)").
narrative_ontology:topic_domain(fisa_702_statutory_text__constitutional_floor_reading, "constitutional_law/national_security").

domain_priors:requires_active_enforcement(fisa_702_statutory_text__constitutional_floor_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(fisa_702_statutory_text__constitutional_floor_reading, '88846397-34e9-4380-8709-fa8ccf0f31ba').
narrative_ontology:cs_kernel_codification('88846397-34e9-4380-8709-fa8ccf0f31ba', fixed_text).
narrative_ontology:cs_authority_grounding('88846397-34e9-4380-8709-fa8ccf0f31ba', lineage).
narrative_ontology:cs_interpretation_layer_present('88846397-34e9-4380-8709-fa8ccf0f31ba').
narrative_ontology:cs_reading_relation('88846397-34e9-4380-8709-fa8ccf0f31ba', fisa_702_statutory_text__incidental_collection_reading, forecloses).
narrative_ontology:cs_reading_relation('88846397-34e9-4380-8709-fa8ccf0f31ba', fisa_702_statutory_text__foreign_target_strict_reading, influences).
narrative_ontology:cs_axiom('88846397-34e9-4380-8709-fa8ccf0f31ba', foundational, stored_content_query_is_a_fourth_amendment_search).
narrative_ontology:cs_axiom_status(stored_content_query_is_a_fourth_amendment_search, holdable).
narrative_ontology:cs_axiom_grounding('88846397-34e9-4380-8709-fa8ccf0f31ba', stored_content_query_is_a_fourth_amendment_search, deontological).
narrative_ontology:cs_axiom('88846397-34e9-4380-8709-fa8ccf0f31ba', foundational, foreign_intelligence_purpose_does_not_suspend_warrant_clause).
narrative_ontology:cs_axiom_status(foreign_intelligence_purpose_does_not_suspend_warrant_clause, holdable).
narrative_ontology:cs_axiom_grounding('88846397-34e9-4380-8709-fa8ccf0f31ba', foreign_intelligence_purpose_does_not_suspend_warrant_clause, conventional).
narrative_ontology:cs_reference_frame('88846397-34e9-4380-8709-fa8ccf0f31ba', fourth_amendment_warrant_default).
narrative_ontology:cs_drift_state('88846397-34e9-4380-8709-fa8ccf0f31ba', post_carpenter_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('88846397-34e9-4380-8709-fa8ccf0f31ba', '').
narrative_ontology:cs_kernel_id(fisa_702_statutory_text__constitutional_floor_reading, fisa_702_statutory_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(fisa_702_statutory_text__constitutional_floor_reading, executive_intelligence_agencies).
narrative_ontology:constraint_victim(fisa_702_statutory_text__constitutional_floor_reading, us_persons_in_collected_corpus).
narrative_ontology:constraint_victim(fisa_702_statutory_text__constitutional_floor_reading, telecom_and_platform_providers).
narrative_ontology:constraint_victim(fisa_702_statutory_text__constitutional_floor_reading, criminal_defendants).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% NSA and FBI design the targeting and query procedures, certify them to the FISA Court, execute U.S. person queries against stored content, and consume the resulting intelligence and investigative leads. They argue a query is not a separate search because the collection was lawfully authorized and the data was held by third parties, and they hold the only complete record of how often queries occur. Leaving the arrangement would mean abandoning collection and query capacity they regard as irreplaceable.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__constitutional_floor_reading, executive_intelligence_agencies, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(fisa_702_statutory_text__constitutional_floor_reading, executive_intelligence_agencies, beneficiary).

% Reviews certifications and minimization procedures ex parte and issues the classified opinions that define what queries are allowed; its 2018 query opinion held that U.S. person queries need not be preceded by probable cause. It sees only the government's submissions, no adverse party appears before it, and its reasoning is largely classified. Its authority depends on the executive bringing it applications it can approve.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__constitutional_floor_reading, foreign_intelligence_surveillance_court, agenda_setter,
    institutional, generational, constrained, national).

% Are compelled by directive to produce communications and assist acquisition. They bear engineering and legal compliance costs, are bound by nondisclosure obligations that restrict what they may tell customers, and can contest directives only in a specialized court under procedural limits. Refusal means contempt; the communications of their users flow through them regardless of what they would choose.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__constitutional_floor_reading, telecom_and_platform_providers, payer,
    organized, biographical, constrained, national).

% Their communications with foreign targets, and in upstream collection their incidental traffic, sit in stored databases where analysts may search the content without any individualized probable cause. They get no notice that a query occurred, cannot learn what is held without government disclosure, and cannot route their communications around every provider under directive. The cost falls on them as a class regardless of wrongdoing.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__constitutional_floor_reading, us_persons_in_collected_corpus, payer,
    powerless, biographical, trapped, global).

% Face prosecution where query-derived information may have informed the investigation or the evidence. They can challenge a query only if the government discloses it through Rule 16 or CIPA, must show standing by proving collection of their own communications, and litigate against classified ex parte submissions their counsel cannot fully see. Their exposure is concrete; their exit depends on the court's disclosure rulings, not on their own choice.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__constitutional_floor_reading, criminal_defendants, payer,
    moderate, biographical, trapped, national).

% Privacy organizations, scholars, and defense amici who would contest the query standard but are not parties to the ex parte FISC proceedings. They litigate in ordinary courts, seek amicus appointments, and publish analyses. Standing is repeatedly denied for lack of proof of collection, and what they know comes from declassified documents rather than from the record of any query.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__constitutional_floor_reading, civil_liberties_litigants, excluded,
    organized, biographical, constrained, national).

% Reviews the program from outside the intelligence community, has accessed classified query practice, and has recommended that U.S. person queries require individualized probable cause or a higher approval standard. It advises but does not decide, and its reports are one of the few public windows into how queries are actually conducted.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__constitutional_floor_reading, privacy_and_civil_liberties_oversight_board, observer,
    organized, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(fisa_702_statutory_text__constitutional_floor_reading, executive_intelligence_agencies).
narrative_ontology:fixing_cost_class(fisa_702_statutory_text__constitutional_floor_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Compels U.S. service providers to produce communications directed at non-U.S. persons abroad, and makes the resulting material usable for foreign-intelligence and criminal investigations, through judicial authorization and minimization rather than per-target warrants.
% TRANSFER_FUNCTION: Moves communications content from providers and from U.S. persons who correspond with targets into executive databases, then moves query results into intelligence products and criminal cases. The benefit accrues to the agencies that search; the cost falls on the persons searched without individualized review.
% ABSENT_VOICES: The U.S. persons whose content is in the corpus cannot appear: the FISC is ex parte and classified, queries are not disclosed to them, and standing requires proof of collection they cannot obtain without the disclosure they are trying to compel. Civil liberties organizations appear only when the court appoints amici; foreign targets have no standing in U.S. courts at all.
% DISAPPEARANCE_RATIONALE: Overnight disappearance would end the provider directives, the query workflow, and the FISC certification process; thousands of U.S. person queries would stop, leads derived from them would vanish, and the executive would have to return to individualized warrants or abandon the queries. Providers would litigate their obligations immediately and Congress would face pressure to reconstruct a statutory basis.
% FOUNDING_PROBLEM: Foreign-intelligence collection aimed at non-U.S. persons abroad needed a lawful way to compel U.S. service providers to produce overseas-directed communications and to make the material usable, without the individualized probable cause showing required of domestic criminal warrants.
% FOUNDING_PROBLEM_CORROBORATION: The executive's certifications and Congress's statutory findings attest the intelligence problem. Outside the benefiting parties, the Privacy and Civil Liberties Oversight Board, the DOJ Inspector General (whose 2019 audit found FBI queries violating even internal rules), the FISC's own 2018 query opinion, and the amici in United States v. Moalin attest that warrantless searching of U.S. person content is a distinct practice the founding collection problem does not require. No corroborating source outside the executive attests that the query channel itself was the problem Section 702 was built to solve.
narrative_ontology:disappearance_verdict(fisa_702_statutory_text__constitutional_floor_reading, world_rearranges).
narrative_ontology:founding_problem_status(fisa_702_statutory_text__constitutional_floor_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(fisa_702_statutory_text__constitutional_floor_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(fisa_702_statutory_text__constitutional_floor_reading, 'none', 1).
narrative_ontology:epsilon_provenance(fisa_702_statutory_text__constitutional_floor_reading, 0.25, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(fisa_702_statutory_text__constitutional_floor_reading_tests).
:- end_tests(fisa_702_statutory_text__constitutional_floor_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   extractiveness 0.25: the incremental extraction is the difference between querying without individualized probable cause and querying with it; most of what Section 702 does is foreign-intelligence collection that coordinates a real problem, so the program's whole epsilon is not near 1. Under this reading the extraction can also be booked as executive compliance cost forgone (speed and secrecy), which is the smaller number; an omega records that booking the rights-deprivation instead would raise epsilon substantially, so 0.25 is the conservative value. suppression 0.82: no notice, classified proceedings, standing doctrine, and nondisclosure directives mean the person searched usually cannot contest the search. theater_ratio 0.50: minimization and FISC review do real work but the query opinions show that review never reaches probable cause, and the 2019 Inspector General audit found queries violating even the internal rules. accessibility_collapse 0.70: a person cannot route communications around every provider under directive, though the legal alternative of a warrant regime remains live in courts. resistance 0.55: litigants, some judges, the PCLOB, and the Inspector General press toward reform while the executive and the reauthorization coalition resist; the resistance is real but has not moved the query standard. Time grid: 0-16 spans 2008-2024, one unit per year; points at 0, 4, 8, 10, 12, 14, 16 are shared by all three series so no metric is backfilled from its end state. The theater ratio's final dip reflects the partial query-approval restrictions added in the 2024 reauthorization, and the extractiveness dip reflects the same, not a decline in underlying query capacity.
 *
 * PERSPECTIVAL GAP:
 *   From the executive seat, a query is a modest increment on a lawful collection program and the Fourth Amendment question is settled by third-party doctrine plus FISC authorization; the agency experiences coordination, not extraction. From the FISC seat the proceeding is adversarial in form only: it sees certifications, never the persons affected. From the payer seats the same structure is a search of private communications with no individualized showing, invisible and largely unchallengeable. The engine computes per-seat classification from the power and exit data; the authored claim does not adjudicate the divergence.
 *
 * DIRECTIONALITY LOGIC:
 *   executive_intelligence_agencies is the declared beneficiary: it consumes the intelligence and controls the procedures, so its directionality sits near the beneficiary end even though it is also the agenda setter. us_persons_in_collected_corpus, telecom_and_platform_providers, and criminal_defendants are declared victims and sit near the target end: the corpus is trapped by lack of notice and unavoidable network presence, providers are constrained (compelled and gagged but able to litigate in one court), and defendants are trapped in practice because their challenge depends on government disclosure. The FISC, the PCLOB, and civil liberties litigants are neither declared beneficiaries nor victims. No directionality override is authored: overrides are keyed by power atom, so an institutional override would hit the executive and the FISC at once and an organized override would hit providers and litigants at once, collapsing exactly the distinctions this story depends on. The derivation from beneficiary/victim declarations plus exit options already separates them.
 *
 * MANDATROPHY ANALYSIS:
 *   The question is whether the query channel still serves the mandate that created Section 702 or is an inertial extension of it. If the query channel were required by the intelligence function, the arrangement would be a rope; if it were pure rent-seeking riding a real collection program, it would be a snare. This reading claims tangled rope because both hold in one structure: the collection coordinates a genuine problem and the query channel extracts from U.S. persons who are not its targets. A piton reading is possible and is what the separability omega tests: if the FISC can issue individualized warrants cheaply, warrantless querying persists by institutional inertia rather than function and the type moves toward piton or snare. The classification is not tuned to any of those outcomes; the metrics are authored as they appear under this reading.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_disagreement_location,
    'Where is the disagreement among the readings of Section 702 located: in whether a query is a search, in whether foreign-intelligence purpose justifies a warrantless search, or in how far the statute''s targeting language limits collection?',
    'A controlling Fourth Amendment holding on database queries of lawfully acquired content, plus comparison of the FISC''s query opinions against magistrate-level probable cause practice.',
    'If queries are not searches, this reading''s warrant requirement never arises and the incidental_collection reading governs; if queries are searches, the next disagreement is whether foreign-intelligence purpose supplies an exception (incidental_collection) or not (this reading); the foreign_target_strict reading relocates the dispute to minimization rather than to the warrant.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_disagreement_location, conceptual, 'Location of the disagreement among readings of kernel fisa_702_statutory_text (this story: constitutional_floor_reading).').

omega_variable(
    sibling_reading_structural_delta,
    'What changes structurally if a sibling reading is instantiated instead of this one?',
    'Compare the compiled family stories: victim sets, exit options, and the pre-query standard each reading implies.',
    'This reading puts the pre-query standard at individualized probable cause and makes collection legality irrelevant; the foreign_target_strict reading keeps collection as the pivot and relies on minimization; the incidental_collection reading removes the pre-query barrier for foreign-intelligence purposes. The victim set shifts from all U.S. persons in the corpus (this reading) to incidentally collected persons (strict reading) to almost none (incidental reading).',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'Structural delta among the sibling readings of the Section 702 kernel.').

omega_variable(
    standing_without_notice,
    'Can a person establish injury-in-fact to challenge a query without notice from the government?',
    'Track how often query-derived material is disclosed under Rule 16 or CIPA, and whether courts accept probabilistic standing based on a person''s communications with a targeted individual.',
    'If standing is effectively unavailable, suppression is structural rather than contingent and the resistance metric overstates contestability; if standing is available, the arrangement must be defended in ordinary courts and the FISC''s monopoly on review weakens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(standing_without_notice, empirical, 'Whether exclusion from judicial review is structural or contingent.').

omega_variable(
    extraction_referent,
    'Should extractiveness be measured as the executive''s forgone speed and secrecy under a warrant, or as the deprivation of individualized review borne by U.S. persons?',
    'Separate the operational cost of a probable-cause process (query volume, approval latency) from the rights-deprivation (number of queries without individualized review, error rate from the 2019 Inspector General audit).',
    'The compliance-cost measure gives the authored epsilon of 0.25; the rights-deprivation measure would give a substantially higher epsilon and push the classification toward snare. The reading''s own premise supports the second measure, so the authored value is the conservative one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(extraction_referent, conceptual, 'What the extractiveness refers to under this reading.').

omega_variable(
    query_warrant_separability,
    'Is a warrant requirement for queries administratively separable from the collection program, or does individualized review destroy the query channel''s intelligence value?',
    'Compare FISC individualized-order throughput against U.S. person query volume, and examine whether the FBI''s queries are few enough to be warranted or numerous enough that a warrant regime would be prohibitive.',
    'If separable, the fixing cost falls toward cheap and the arrangement looks inertial (piton-like); if not separable, the coordination function and the extraction are bound together and the tangled rope claim strengthens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(query_warrant_separability, empirical, 'Whether a pre-query warrant regime is operationally feasible.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(fisa_702_statutory_text__constitutional_floor_reading, 0, 16).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fisa_702_constitutional_floor_tr_t0, fisa_702_statutory_text__constitutional_floor_reading, theater_ratio, 0, 0.3).
narrative_ontology:measurement_basis(fisa_702_constitutional_floor_tr_t0, observed).
narrative_ontology:measurement(fisa_702_constitutional_floor_tr_t4, fisa_702_statutory_text__constitutional_floor_reading, theater_ratio, 4, 0.34).
narrative_ontology:measurement_basis(fisa_702_constitutional_floor_tr_t4, observed).
narrative_ontology:measurement(fisa_702_constitutional_floor_tr_t8, fisa_702_statutory_text__constitutional_floor_reading, theater_ratio, 8, 0.4).
narrative_ontology:measurement_basis(fisa_702_constitutional_floor_tr_t8, observed).
narrative_ontology:measurement(fisa_702_constitutional_floor_tr_t10, fisa_702_statutory_text__constitutional_floor_reading, theater_ratio, 10, 0.43).
narrative_ontology:measurement_basis(fisa_702_constitutional_floor_tr_t10, observed).
narrative_ontology:measurement(fisa_702_constitutional_floor_tr_t12, fisa_702_statutory_text__constitutional_floor_reading, theater_ratio, 12, 0.47).
narrative_ontology:measurement_basis(fisa_702_constitutional_floor_tr_t12, observed).
narrative_ontology:measurement(fisa_702_constitutional_floor_tr_t14, fisa_702_statutory_text__constitutional_floor_reading, theater_ratio, 14, 0.53).
narrative_ontology:measurement_basis(fisa_702_constitutional_floor_tr_t14, observed).
narrative_ontology:measurement(fisa_702_constitutional_floor_tr_t16, fisa_702_statutory_text__constitutional_floor_reading, theater_ratio, 16, 0.5).
narrative_ontology:measurement_basis(fisa_702_constitutional_floor_tr_t16, observed).

% Extraction over time
narrative_ontology:measurement(fisa_702_constitutional_floor_be_t0, fisa_702_statutory_text__constitutional_floor_reading, base_extractiveness, 0, 0.13).
narrative_ontology:measurement_basis(fisa_702_constitutional_floor_be_t0, observed).
narrative_ontology:measurement(fisa_702_constitutional_floor_be_t4, fisa_702_statutory_text__constitutional_floor_reading, base_extractiveness, 4, 0.16).
narrative_ontology:measurement_basis(fisa_702_constitutional_floor_be_t4, observed).
narrative_ontology:measurement(fisa_702_constitutional_floor_be_t8, fisa_702_statutory_text__constitutional_floor_reading, base_extractiveness, 8, 0.19).
narrative_ontology:measurement_basis(fisa_702_constitutional_floor_be_t8, observed).
narrative_ontology:measurement(fisa_702_constitutional_floor_be_t10, fisa_702_statutory_text__constitutional_floor_reading, base_extractiveness, 10, 0.2).
narrative_ontology:measurement_basis(fisa_702_constitutional_floor_be_t10, observed).
narrative_ontology:measurement(fisa_702_constitutional_floor_be_t12, fisa_702_statutory_text__constitutional_floor_reading, base_extractiveness, 12, 0.22).
narrative_ontology:measurement_basis(fisa_702_constitutional_floor_be_t12, observed).
narrative_ontology:measurement(fisa_702_constitutional_floor_be_t14, fisa_702_statutory_text__constitutional_floor_reading, base_extractiveness, 14, 0.26).
narrative_ontology:measurement_basis(fisa_702_constitutional_floor_be_t14, observed).
narrative_ontology:measurement(fisa_702_constitutional_floor_be_t16, fisa_702_statutory_text__constitutional_floor_reading, base_extractiveness, 16, 0.25).
narrative_ontology:measurement_basis(fisa_702_constitutional_floor_be_t16, observed).

% Suppression requirement over time
narrative_ontology:measurement(fisa_702_constitutional_floor_su_t0, fisa_702_statutory_text__constitutional_floor_reading, suppression_requirement, 0, 0.7).
narrative_ontology:measurement_basis(fisa_702_constitutional_floor_su_t0, observed).
narrative_ontology:measurement(fisa_702_constitutional_floor_su_t4, fisa_702_statutory_text__constitutional_floor_reading, suppression_requirement, 4, 0.72).
narrative_ontology:measurement_basis(fisa_702_constitutional_floor_su_t4, observed).
narrative_ontology:measurement(fisa_702_constitutional_floor_su_t8, fisa_702_statutory_text__constitutional_floor_reading, suppression_requirement, 8, 0.77).
narrative_ontology:measurement_basis(fisa_702_constitutional_floor_su_t8, observed).
narrative_ontology:measurement(fisa_702_constitutional_floor_su_t10, fisa_702_statutory_text__constitutional_floor_reading, suppression_requirement, 10, 0.76).
narrative_ontology:measurement_basis(fisa_702_constitutional_floor_su_t10, observed).
narrative_ontology:measurement(fisa_702_constitutional_floor_su_t12, fisa_702_statutory_text__constitutional_floor_reading, suppression_requirement, 12, 0.79).
narrative_ontology:measurement_basis(fisa_702_constitutional_floor_su_t12, observed).
narrative_ontology:measurement(fisa_702_constitutional_floor_su_t14, fisa_702_statutory_text__constitutional_floor_reading, suppression_requirement, 14, 0.82).
narrative_ontology:measurement_basis(fisa_702_constitutional_floor_su_t14, observed).
narrative_ontology:measurement(fisa_702_constitutional_floor_su_t16, fisa_702_statutory_text__constitutional_floor_reading, suppression_requirement, 16, 0.82).
narrative_ontology:measurement_basis(fisa_702_constitutional_floor_su_t16, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(fisa_702_statutory_text__constitutional_floor_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(fisa_702_statutory_text__constitutional_floor_reading, fisa_702_statutory_text__incidental_collection_reading).
narrative_ontology:affects_constraint(fisa_702_statutory_text__constitutional_floor_reading, fisa_702_statutory_text__foreign_target_strict_reading).

% DUAL FORMULATION NOTE:
% The Section 702 kernel decomposes into three readings, each with its own epsilon and victim set: constitutional_floor_reading (queries are searches; warrant required; epsilon booked as executive compliance cost), foreign_target_strict_reading (statutory targeting limits plus minimization; epsilon from incidental collection), incidental_collection_reading (foreign-intelligence purpose justifies warrantless retention and query; lowest epsilon). They are linked because all three cite the same statutory text and each reading's legitimacy claim is used to defend or attack the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

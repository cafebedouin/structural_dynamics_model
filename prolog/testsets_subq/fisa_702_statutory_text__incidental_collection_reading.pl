% ============================================================================
% CONSTRAINT STORY: fisa_702_statutory_text__incidental_collection_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_fisa_702_statutory_text__incidental_collection_reading, []).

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
 *   constraint_id: fisa_702_statutory_text__incidental_collection_reading
 *   human_readable: FISA Section 702 Incidental Collection and Warrantless Query Authority (incidental-collection reading)
 *   domain: legal/national_security/surveillance
 *
 * SUMMARY:
 *   Section 702 of the Foreign Intelligence Surveillance Act authorizes the
 *   Attorney General and the Director of National Intelligence to compel
 *   electronic communication service providers to assist in targeting
 *   non-U.S. persons reasonably believed to be abroad, under certifications
 *   approved by the Foreign Intelligence Surveillance Court. Communications
 *   of U.S. persons are acquired incidentally when they communicate with
 *   targets. This constraint is the incidental-collection reading of the
 *   statutory text: it treats the statute as permitting retention of those
 *   communications and their warrantless query by U.S. person identifiers
 *   when the query is justified by a foreign intelligence purpose, with
 *   administrative minimization procedures rather than a probable-cause
 *   warrant governing access. The practical consequence is that a database
 *   built from foreign-targeting authority becomes available to domestic
 *   investigative units, and Fourth Amendment protection is displaced by ex
 *   parte administrative rules.
 *
 * KEY AGENTS:
 *   - nsa_signals_intelligence_collectors: collection administrator and beneficiary (institutional/arbitrage) â operates targeting directives and retains the resulting database
 *   - fbi_investigative_units: query beneficiary and secondary agenda setter (institutional/arbitrage) â accesses the database for domestic and national-security investigations without warrants
 *   - us_persons_incidentally_collected: primary target (powerless/trapped) â communications acquired and retained without notice
 *   - us_person_query_subjects: primary target (powerless/trapped) â identifiers queried without notice or adversarial process
 *   - telecommunications_providers: compelled intermediary (organized/constrained) â facilitates acquisition under gag orders
 *   - fisa_court: authorizing forum and agenda setter (institutional/constrained) â reviews certifications and minimization ex parte
 *   - privacy_advocacy_plaintiffs: excluded challenger (organized/constrained) â litigates against standing and secrecy barriers
 *   - congress_oversight_committees: oversight observer (institutional/mobile) â reauthorizes and reforms on sunset cycles
 *   - foreign_targets_abroad: nominal collection target (moderate/constrained) â has no standing in U.S. proceedings
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(fisa_702_statutory_text__incidental_collection_reading, 0.45).
domain_priors:suppression_score(fisa_702_statutory_text__incidental_collection_reading, 0.62).
domain_priors:theater_ratio(fisa_702_statutory_text__incidental_collection_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(fisa_702_statutory_text__incidental_collection_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(fisa_702_statutory_text__incidental_collection_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(fisa_702_statutory_text__incidental_collection_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(fisa_702_statutory_text__incidental_collection_reading, accessibility_collapse, 0.68).
narrative_ontology:constraint_metric(fisa_702_statutory_text__incidental_collection_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(fisa_702_statutory_text__incidental_collection_reading, tangled_rope).
narrative_ontology:human_readable(fisa_702_statutory_text__incidental_collection_reading, "FISA Section 702 Incidental Collection and Warrantless Query Authority (incidental-collection reading)").
narrative_ontology:topic_domain(fisa_702_statutory_text__incidental_collection_reading, "legal/national_security/surveillance").

domain_priors:requires_active_enforcement(fisa_702_statutory_text__incidental_collection_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(fisa_702_statutory_text__incidental_collection_reading, '36aa355f-9b50-4cc6-87f2-5659a4c83e3a').
narrative_ontology:cs_kernel_codification('36aa355f-9b50-4cc6-87f2-5659a4c83e3a', fixed_text).
narrative_ontology:cs_authority_grounding('36aa355f-9b50-4cc6-87f2-5659a4c83e3a', extraction).
narrative_ontology:cs_interpretation_layer_present('36aa355f-9b50-4cc6-87f2-5659a4c83e3a').
narrative_ontology:cs_reading_relation('36aa355f-9b50-4cc6-87f2-5659a4c83e3a', fisa_702_statutory_text__foreign_target_strict_reading, forecloses).
narrative_ontology:cs_reading_relation('36aa355f-9b50-4cc6-87f2-5659a4c83e3a', fisa_702_statutory_text__constitutional_floor_reading, coexists_with).
narrative_ontology:cs_axiom('36aa355f-9b50-4cc6-87f2-5659a4c83e3a', foundational, incidental_acquisition_is_lawful_incident_of_foreign_targeting).
narrative_ontology:cs_axiom_status(incidental_acquisition_is_lawful_incident_of_foreign_targeting, holdable).
narrative_ontology:cs_axiom_grounding('36aa355f-9b50-4cc6-87f2-5659a4c83e3a', incidental_acquisition_is_lawful_incident_of_foreign_targeting, conventional).
narrative_ontology:cs_axiom('36aa355f-9b50-4cc6-87f2-5659a4c83e3a', foundational, administrative_minimization_is_adequate_substitute_for_warrant).
narrative_ontology:cs_axiom_status(administrative_minimization_is_adequate_substitute_for_warrant, holdable).
narrative_ontology:cs_axiom_grounding('36aa355f-9b50-4cc6-87f2-5659a4c83e3a', administrative_minimization_is_adequate_substitute_for_warrant, instrumental).
narrative_ontology:cs_reference_frame('36aa355f-9b50-4cc6-87f2-5659a4c83e3a', foreign_targeting_with_administrative_minimization).
narrative_ontology:cs_drift_state('36aa355f-9b50-4cc6-87f2-5659a4c83e3a', post_fisc_compliance_opinions, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('36aa355f-9b50-4cc6-87f2-5659a4c83e3a', '').
narrative_ontology:cs_kernel_id(fisa_702_statutory_text__incidental_collection_reading, fisa_702_statutory_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(fisa_702_statutory_text__incidental_collection_reading, nsa_signals_intelligence_collectors).
narrative_ontology:constraint_beneficiary(fisa_702_statutory_text__incidental_collection_reading, fbi_investigative_units).
narrative_ontology:constraint_victim(fisa_702_statutory_text__incidental_collection_reading, us_persons_incidentally_collected).
narrative_ontology:constraint_victim(fisa_702_statutory_text__incidental_collection_reading, us_person_query_subjects).
narrative_ontology:constraint_victim(fisa_702_statutory_text__incidental_collection_reading, telecommunications_providers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Receives and operates the targeting directives that compel service providers to hand over communications of non-U.S. persons abroad. It retains incidentally acquired U.S. person communications in queryable databases under minimization procedures it helps draft, and sets technical retention periods and access controls. From its seat the arrangement is a lawful, certified intelligence authority, and it holds the data that other agencies query.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__incidental_collection_reading, nsa_signals_intelligence_collectors, agenda_setter,
    institutional, generational, arbitrage, global).

% Runs U.S. person identifiers against the 702 database in national-security and criminal investigations without a probable-cause warrant, relying on a foreign intelligence purpose or on evidence-gathering justifications. Receives the query results and can use them in investigations, prosecutions, and intelligence products. Faces internal approval and audit requirements that changed after FISC compliance findings, but no adversarial review before access.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__incidental_collection_reading, fbi_investigative_units, beneficiary,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(fisa_702_statutory_text__incidental_collection_reading, fbi_investigative_units, agenda_setter).

% Communicate with foreign targets â journalists, aid workers, business contacts, relatives abroad â and their communications are acquired and retained without notice. They cannot opt out of using communications infrastructure, cannot see what is held, and face standing and state-secrets barriers if they try to challenge retention. Their data remains queryable for years under the retention regime.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__incidental_collection_reading, us_persons_incidentally_collected, payer,
    powerless, biographical, trapped, national).

% Have their identifiers run against the 702 database in investigations that may be national-security or domestic-criminal. They are never notified of a query, cannot contest it in advance, and typically learn of it only through classified-cleared defense counsel or declassification. Query rules were tightened after the FISC found noncompliance, but access continues under revised procedures.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__incidental_collection_reading, us_person_query_subjects, payer,
    powerless, biographical, trapped, national).

% Are compelled to facilitate acquisition and to keep it secret under gag orders. Bear compliance costs, legal exposure, and reputational risk; can challenge directives before the FISC but face contempt for noncompliance. Their cooperation is the physical precondition of the database, and their exit is constrained rather than absent.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__incidental_collection_reading, telecommunications_providers, payer,
    organized, biographical, constrained, national).

% Reviews certifications and minimization procedures ex parte and in secret, approves targeting and query rules, and has issued opinions finding FBI query noncompliance. It can impose corrective procedures but cannot give affected U.S. persons a role in its proceedings, and its authority is bounded by the statute it interprets.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__incidental_collection_reading, fisa_court, agenda_setter,
    institutional, generational, constrained, national).

% Litigate and lobby against 702 and would contest this reading's core premise if admitted to the certification process. Face standing barriers, state-secrets privileges, and closed FISC proceedings; their practical leverage runs through Congress and public opinion rather than the court that authorizes collection.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__incidental_collection_reading, privacy_advocacy_plaintiffs, excluded,
    organized, generational, constrained, national).

% Receive classified briefings, reauthorize 702 on sunset cycles, and have periodically reformed query rules. Depend on executive-branch testimony and classified reporting; their leverage is the reauthorization clock rather than day-to-day administration.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__incidental_collection_reading, congress_oversight_committees, observer,
    institutional, generational, mobile, national).

% Are the nominal targets of 702 collection and have no standing or presence in U.S. proceedings. Their communications are the lawful object of collection; U.S. person communications are acquired only through contact with them. They would object to the collection itself but are outside the legal conversation entirely.
narrative_ontology:constraint_stakeholder(fisa_702_statutory_text__incidental_collection_reading, foreign_targets_abroad, excluded,
    moderate, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(fisa_702_statutory_text__incidental_collection_reading, fbi_investigative_units).
narrative_ontology:fixing_cost_class(fisa_702_statutory_text__incidental_collection_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Congressional authorization and FISC certification give the intelligence community a lawful channel to collect signals intelligence from non-U.S. persons abroad, while a single set of minimization rules governs how incidentally acquired U.S. person communications are handled across agencies.
% TRANSFER_FUNCTION: Moves communications content and metadata from global networks into government databases, then into investigative and intelligence products; U.S. persons in contact with targets and compelled service providers bear the costs, while the collection and query agencies receive the data access.
% ABSENT_VOICES: U.S. persons whose communications are retained or queried are never notified and cannot appear in the ex parte certification and minimization proceedings; foreign targets have no standing in U.S. courts; privacy advocates and criminal defendants are excluded from the process that authorizes access to their communications. Only the government and the FISC are in the room.
% DISAPPEARANCE_RATIONALE: If the 702 authority vanished overnight, the NSA would lose a primary foreign-intelligence collection channel, FBI warrantless query access would close, providers would be relieved of compelled assistance and gag orders, and already-retained U.S. person data would become a disposition problem. Intelligence and investigative units would fall back to other authorities and individualized warrants, and the annual FISC certification apparatus would cease. National-security practice would rearrange around alternative collection.
% FOUNDING_PROBLEM: The 2007-2008 warrantless-surveillance controversy left foreign-intelligence collection without clear statutory footing. Congress sought to authorize targeting of non-U.S. persons abroad while creating minimization protections for incidentally acquired U.S. person communications and FISC oversight.
% FOUNDING_PROBLEM_CORROBORATION: The executive branch attests the foreign-intelligence problem remains live. FISC compliance opinions and declassified query statistics corroborate that the minimization half of the bargain has been substantially displaced by domestic query access; privacy advocates and academic analysts outside the beneficiary set attest the contest. The agencies attest compliance, while the FISC â not a beneficiary â has found noncompliance.
narrative_ontology:disappearance_verdict(fisa_702_statutory_text__incidental_collection_reading, world_rearranges).
narrative_ontology:founding_problem_status(fisa_702_statutory_text__incidental_collection_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(fisa_702_statutory_text__incidental_collection_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(fisa_702_statutory_text__incidental_collection_reading, 'none', 1).
narrative_ontology:epsilon_provenance(fisa_702_statutory_text__incidental_collection_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(fisa_702_statutory_text__incidental_collection_reading_tests).
:- end_tests(fisa_702_statutory_text__incidental_collection_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored from the reading's own operation, not tuned to a predicted classification. Extractiveness is 0.45: the arrangement has a genuine coordination function (statutory foreign-intelligence collection with real signals-intelligence value) while converting incidentally acquired U.S. person communications into a queryable domestic database under administrative rather than judicial authorization. Suppression is 0.62 because the constraint operates through secrecy, classification, ex parte review, and standing barriers rather than visible coercion; the lack of exit is structural, not physical. Theater ratio is 0.42 because minimization procedures are real but partial: they constrain some handling while permitting the queries that produce the U.S. person exposure, and FISC opinions have found noncompliance with the very procedures that justify the regime. Accessibility collapse is 0.68: a U.S. person cannot exit the communications infrastructure, cannot see what is retained, and faces doctrinal barriers when challenging it. Resistance is 0.55: litigation, congressional reform pressure, and FISC compliance findings contest the arrangement without displacing it. The claimed type is tangled rope because both a genuine coordination function and asymmetric extraction are present and the arrangement requires active enforcement. The measurement series share a single time grid (0, 3, 6, 9, 12, 15) so every tracked metric is authored at every examined point; suppression_requirement rises with the hardening secrecy and compliance apparatus rather than being imputed from the scalar. gain_flow names the FBI query seat because the U.S. person-specific gain is realized at query; the NSA holds the underlying collection.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural. From the NSA seat the arrangement is a certified intelligence authority with real coordination value; from the FBI seat it is an investigative tool; from the U.S. person seats it is a no-notice, no-exit arrangement with no forum; from the provider seat it is compelled cooperation under gag; from the FISC seat it is a compliance problem it can partially correct but not adjudicate adversarially. The engine computes per-seat classifications from power, exit, and beneficiary/victim position; the aggregate claim of tangled rope does not decide any seat's perception.
 *
 * DIRECTIONALITY LOGIC:
 *   The collector and query seats sit near the beneficiary end: the constraint hands them data access at others' expense and they control its terms. U.S. persons in contact with targets and query subjects sit near the full-target end: their communications are acquired and queried, they cannot exit the communications infrastructure, and they have neither notice nor an adversarial process. Compelled providers sit intermediate: they are targets of compulsion but are organized, compensated, and able to litigate, so their derived directionality should be lower than the U.S. person seats'. The FISC and Congress are analytical seats that neither collect from nor pay into the arrangement in the same sense. Foreign targets abroad are the nominal objects of collection and are outside the U.S. legal conversation.
 *
 * MANDATROPHY ANALYSIS:
 *   Reading the constraint as pure extraction would erase the genuine foreign-intelligence coordination function and the statutory and FISC structure that distinguishes it from a rogue program; reading it as pure coordination would erase the no-notice, no-exit, warrantless-query condition of U.S. persons. Tangled rope preserves both, and the seat-level computation lets the U.S. person seat resolve toward extraction while the agency seats resolve toward coordination. The R5 mismatch check records founding_problem_status contested against disappearance_verdict world_rearranges: the arrangement is load-bearing even though the minimization compromise that justified it is contested.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_incidental_collection,
    'This constraint instantiates the incidental-collection reading of the FISA 702 statutory kernel; what would the sibling readings change structurally?',
    'Structural comparison of this reading against foreign_target_strict_reading and constitutional_floor_reading, holding the kernel text fixed.',
    'Under the strict reading the U.S. person victim set narrows to retention-only harms and domestic query access disappears; under the constitutional-floor reading the administrative minimization regime is displaced by a warrant requirement, reducing extractiveness while also reducing collection scope.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_incidental_collection, conceptual, 'Kernel provenance: one reading of fisa_702_statutory_text.').

omega_variable(
    query_purpose_boundary,
    'How often are U.S. person queries actually justified by a foreign intelligence purpose rather than a domestic criminal investigation, and how porous is the boundary?',
    'Declassified query statistics, FISC compliance opinions, and inspector-general audits that separate foreign-intelligence from domestic-criminal query justifications.',
    'If domestic use predominates, the coordination function is cover for extraction and the U.S. person seat moves toward a pure-extraction classification; if the foreign-intelligence purpose genuinely constrains queries, part of the measured extraction is the price of real coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(query_purpose_boundary, empirical, 'Whether foreign-intelligence purpose is a real constraint or a label.').

omega_variable(
    fourth_amendment_search_character,
    'Is a database query of U.S. person communications a Fourth Amendment search requiring a warrant, or does the foreign-intelligence exception plus minimization make it reasonable?',
    'Litigation testing query access under Carpenter v. United States and the foreign-intelligence exception, eventual appellate resolution, and comparison with statutory regimes that require warrants for database queries.',
    'If queries are searches, the warrantless access is constitutionally coercive rather than administratively voluntary; if not, the adequacy of the minimization regime is the whole question and the suppression measure is doing most of the classification work.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(fourth_amendment_search_character, conceptual, 'Whether warrantless U.S. person queries are constitutionally permissible.').

omega_variable(
    minimization_theater,
    'Do minimization procedures actually restrict retention and access, or do they mainly document after the fact that access was authorized?',
    'Audit of query approvals against minimization standards, comparison of query volumes before and after the 2024 reforms, and the FISC compliance opinions.',
    'If minimization is largely theatrical, the authored theater_ratio is understated and extractiveness is closer to raw retention; if it genuinely constrains, extraction is lower and the coordination story strengthens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(minimization_theater, empirical, 'Whether minimization is a functional constraint or compliance theater.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(fisa_702_statutory_text__incidental_collection_reading, 0, 15).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fisa_tr_t0, fisa_702_statutory_text__incidental_collection_reading, theater_ratio, 0, 0.25).
narrative_ontology:measurement(fisa_tr_t3, fisa_702_statutory_text__incidental_collection_reading, theater_ratio, 3, 0.28).
narrative_ontology:measurement(fisa_tr_t6, fisa_702_statutory_text__incidental_collection_reading, theater_ratio, 6, 0.32).
narrative_ontology:measurement(fisa_tr_t9, fisa_702_statutory_text__incidental_collection_reading, theater_ratio, 9, 0.36).
narrative_ontology:measurement(fisa_tr_t12, fisa_702_statutory_text__incidental_collection_reading, theater_ratio, 12, 0.39).
narrative_ontology:measurement(fisa_tr_t15, fisa_702_statutory_text__incidental_collection_reading, theater_ratio, 15, 0.42).

% Extraction over time
narrative_ontology:measurement(fisa_be_t0, fisa_702_statutory_text__incidental_collection_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(fisa_be_t3, fisa_702_statutory_text__incidental_collection_reading, base_extractiveness, 3, 0.32).
narrative_ontology:measurement(fisa_be_t6, fisa_702_statutory_text__incidental_collection_reading, base_extractiveness, 6, 0.36).
narrative_ontology:measurement(fisa_be_t9, fisa_702_statutory_text__incidental_collection_reading, base_extractiveness, 9, 0.4).
narrative_ontology:measurement(fisa_be_t12, fisa_702_statutory_text__incidental_collection_reading, base_extractiveness, 12, 0.43).
narrative_ontology:measurement(fisa_be_t15, fisa_702_statutory_text__incidental_collection_reading, base_extractiveness, 15, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(fisa_su_t0, fisa_702_statutory_text__incidental_collection_reading, suppression_requirement, 0, 0.45).
narrative_ontology:measurement(fisa_su_t3, fisa_702_statutory_text__incidental_collection_reading, suppression_requirement, 3, 0.49).
narrative_ontology:measurement(fisa_su_t6, fisa_702_statutory_text__incidental_collection_reading, suppression_requirement, 6, 0.53).
narrative_ontology:measurement(fisa_su_t9, fisa_702_statutory_text__incidental_collection_reading, suppression_requirement, 9, 0.56).
narrative_ontology:measurement(fisa_su_t12, fisa_702_statutory_text__incidental_collection_reading, suppression_requirement, 12, 0.59).
narrative_ontology:measurement(fisa_su_t15, fisa_702_statutory_text__incidental_collection_reading, suppression_requirement, 15, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(fisa_702_statutory_text__incidental_collection_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(fisa_702_statutory_text__incidental_collection_reading, fisa_702_statutory_text__foreign_target_strict_reading).
narrative_ontology:affects_constraint(fisa_702_statutory_text__incidental_collection_reading, fisa_702_statutory_text__constitutional_floor_reading).

% DUAL FORMULATION NOTE:
% All three constraints are readings of the same FISA 702 kernel text; this file instantiates the incidental-collection reading and links to its sibling readings for contamination-propagation and family analysis. See commentary.kernel_context for the reading-level distinctions.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

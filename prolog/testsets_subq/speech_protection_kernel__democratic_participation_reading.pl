% ============================================================================
% CONSTRAINT STORY: speech_protection_kernel__democratic_participation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_speech_protection_kernel__democratic_participation_reading, []).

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
 *   constraint_id: speech_protection_kernel__democratic_participation_reading
 *   human_readable: Speech Protection Doctrine with an Internal Political-Speech Hierarchy
 *   domain: constitutional_law/political_philosophy/communication_rights
 *
 * SUMMARY:
 *   The speech-protection kernel is the constitutional commitment that
 *   shields expression from the government that would otherwise regulate it.
 *   This file is one reading of that kernel: the democratic-participation
 *   reading, on which protection is strongest where expression is necessary
 *   for self-governance and correspondingly weaker elsewhere, so the doctrine
 *   contains an internal hierarchy with political speech at its apex. On this
 *   reading the constraint does two things at once. It coordinates a genuine
 *   problem, namely who decides what may be said and by what standard,
 *   without every dispute being settled by whoever holds office. And it
 *   allocates its protection unevenly, by how closely a speaker's expression
 *   resembles the state's own deliberative activity. The metrics describe
 *   that second fact without denying the first; the claimed type and the
 *   metrics are authored independently of each other.
 *
 * KEY AGENTS:
 *   - - constitutional_courts: agenda setter (institutional/constrained) â administers the hierarchy and absorbs drift through doctrine
 *   - - established_political_speakers: primary beneficiary (powerful/arbitrage) â collects the strongest presumption
 *   - - mainstream_news_organizations: beneficiary (institutional/mobile) â the speech the hierarchy was drawn around
 *   - - protest_movement_speakers: payer (organized/constrained) â bears the tier boundary at the moment of effectiveness
 *   - - commercial_and_artistic_speakers: payer (moderate/constrained) â carries the lower tier
 *   - - public_employees_and_whistleblowers: payer (powerless/trapped) â speech made inside the institution
 *   - - incarcerated_speakers: payer (powerless/trapped) â reasonableness administered by the restrictor
 *   - - platform_mediated_speakers: excluded (moderate/constrained) â outside the state-action scope
 *   - - comparative_constitutional_scholars: analytical observer (analytical/analytical) â describes the hierarchy from outside
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(speech_protection_kernel__democratic_participation_reading, 0.45).
domain_priors:suppression_score(speech_protection_kernel__democratic_participation_reading, 0.35).
domain_priors:theater_ratio(speech_protection_kernel__democratic_participation_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(speech_protection_kernel__democratic_participation_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(speech_protection_kernel__democratic_participation_reading, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(speech_protection_kernel__democratic_participation_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(speech_protection_kernel__democratic_participation_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(speech_protection_kernel__democratic_participation_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(speech_protection_kernel__democratic_participation_reading, tangled_rope).
narrative_ontology:human_readable(speech_protection_kernel__democratic_participation_reading, "Speech Protection Doctrine with an Internal Political-Speech Hierarchy").
narrative_ontology:topic_domain(speech_protection_kernel__democratic_participation_reading, "constitutional_law/political_philosophy/communication_rights").

domain_priors:requires_active_enforcement(speech_protection_kernel__democratic_participation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(speech_protection_kernel__democratic_participation_reading, 'd9779097-e61c-4b9b-8513-1b8cf77d082f').
narrative_ontology:cs_kernel_codification('d9779097-e61c-4b9b-8513-1b8cf77d082f', fixed_text).
narrative_ontology:cs_authority_grounding('d9779097-e61c-4b9b-8513-1b8cf77d082f', lineage).
narrative_ontology:cs_interpretation_layer_present('d9779097-e61c-4b9b-8513-1b8cf77d082f').
narrative_ontology:cs_reading_relation('d9779097-e61c-4b9b-8513-1b8cf77d082f', speech_protection_kernel__absolutist_reading, coexists_with).
narrative_ontology:cs_reading_relation('d9779097-e61c-4b9b-8513-1b8cf77d082f', speech_protection_kernel__harm_threshold_reading, influences).
narrative_ontology:cs_reading_relation('d9779097-e61c-4b9b-8513-1b8cf77d082f', speech_protection_kernel__marketplace_reading, coexists_with).
narrative_ontology:cs_reading_relation('d9779097-e61c-4b9b-8513-1b8cf77d082f', speech_protection_kernel__dignity_reading, influences).
narrative_ontology:cs_axiom('d9779097-e61c-4b9b-8513-1b8cf77d082f', foundational, self_governance_is_the_primary_warrant_for_speech_protection).
narrative_ontology:cs_axiom_status(self_governance_is_the_primary_warrant_for_speech_protection, holdable).
narrative_ontology:cs_axiom_grounding('d9779097-e61c-4b9b-8513-1b8cf77d082f', self_governance_is_the_primary_warrant_for_speech_protection, deontological).
narrative_ontology:cs_axiom('d9779097-e61c-4b9b-8513-1b8cf77d082f', foundational, protection_grade_tracks_contribution_to_self_governance).
narrative_ontology:cs_axiom_status(protection_grade_tracks_contribution_to_self_governance, holdable).
narrative_ontology:cs_axiom_grounding('d9779097-e61c-4b9b-8513-1b8cf77d082f', protection_grade_tracks_contribution_to_self_governance, instrumental).
narrative_ontology:cs_reference_frame('d9779097-e61c-4b9b-8513-1b8cf77d082f', political_speech_at_the_apex).
narrative_ontology:cs_drift_state('d9779097-e61c-4b9b-8513-1b8cf77d082f', platform_mediated_public_sphere, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('d9779097-e61c-4b9b-8513-1b8cf77d082f', '').
narrative_ontology:cs_kernel_id(speech_protection_kernel__democratic_participation_reading, speech_protection_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(speech_protection_kernel__democratic_participation_reading, established_political_speakers).
narrative_ontology:constraint_beneficiary(speech_protection_kernel__democratic_participation_reading, mainstream_news_organizations).
narrative_ontology:constraint_victim(speech_protection_kernel__democratic_participation_reading, protest_movement_speakers).
narrative_ontology:constraint_victim(speech_protection_kernel__democratic_participation_reading, commercial_and_artistic_speakers).
narrative_ontology:constraint_victim(speech_protection_kernel__democratic_participation_reading, public_employees_and_whistleblowers).
narrative_ontology:constraint_victim(speech_protection_kernel__democratic_participation_reading, incarcerated_speakers).
narrative_ontology:constraint_vindicates(speech_protection_kernel__democratic_participation_reading, democratic_self_governance_warrant).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Decide which expression counts as political and therefore presumptively protected, and which counts as conduct, commercial, governmental, or employee speech and is therefore balanceable. They enforce the hierarchy case by case, absorb the gap between the text and its application, and draw institutional authority from being its authoritative interpreter. They cannot exit the doctrine; they can only move it incrementally against precedent and against their own legitimacy.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__democratic_participation_reading, constitutional_courts, agenda_setter,
    institutional, generational, constrained, national).

% Parties, officeholders, and established advocacy organizations whose expression is the paradigm case of self-governance speech. They receive the strongest presumption against restriction, the readiest access to counsel and to courts, and the most favorable characterization when their speech is challenged. Exit is nearly irrelevant to them because the doctrine is already arranged around their activity; when one forum closes they can pay to open another.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__democratic_participation_reading, established_political_speakers, beneficiary,
    powerful, biographical, arbitrage, national).

% Press entities whose function is treated as structurally tied to self-governance. They collect the strongest protection in practice, along with editorial privileges, statutory shields, and the litigation capacity to use them. Their speech is rarely the speech for which the hierarchy must be argued; it is the speech the hierarchy was drawn around.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__democratic_participation_reading, mainstream_news_organizations, beneficiary,
    institutional, generational, mobile, national).

% Organized movements whose speech is the most likely to be characterized as conduct, incitement, trespass, or disruption, and therefore routed out of the protected tier. They bear permit regimes, time-place-manner restrictions, and the burden of litigating their own characterization while the event they are speaking at is still happening. They cannot exit the forum: protest is only meaningful where the government is.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__democratic_participation_reading, protest_movement_speakers, payer,
    organized, immediate, constrained, national).

% Advertisers, artists, and entertainment producers whose expression is protected at a lower tier and is routinely subject to compelled disclosure, zoning, licensing, and content rules that would be unthinkable for political speech. They carry the cost of the tier boundary and have every incentive to argue that their expression is political, which the doctrine resolves against them by characterization rather than by any finding of harm.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__democratic_participation_reading, commercial_and_artistic_speakers, payer,
    moderate, biographical, constrained, national).

% Speak from inside institutions that the doctrine treats as employers rather than as governments. Their speech is unprotected when made pursuant to official duties, and their exit options are their job and their career. The cost of their expression is borne personally and immediately; the protection they receive is largely theoretical.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__democratic_participation_reading, public_employees_and_whistleblowers, payer,
    powerless, biographical, trapped, local).

% Whose expression is subject to institutional review, mail inspection, and disciplinary control. The doctrine reaches them as a reasonableness standard administered by the very institution that restricts them. They bear the most complete suppression in the system with the least access to the courts that would review it.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__democratic_participation_reading, incarcerated_speakers, payer,
    powerless, biographical, trapped, local).

% Whose political communication now runs through private infrastructure that the doctrine's state-action requirement leaves outside its reach. They would argue that the effective forum for self-governance speech is no longer the one the hierarchy was built around, but they have no seat in a doctrinal conversation that only hears state actors. Their exclusion is maintained by no rule of the doctrine; it is maintained by the doctrine's scope.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__democratic_participation_reading, platform_mediated_speakers, excluded,
    moderate, biographical, constrained, global).

% Study the doctrine from outside its jurisdiction-bound operation, comparing how other systems allocate protection across speech categories, and produce the only accounts of the hierarchy that are not filed by a party to it. They neither collect from the doctrine nor pay its costs, but their descriptions feed back into how courts justify the hierarchy.
narrative_ontology:constraint_stakeholder(speech_protection_kernel__democratic_participation_reading, comparative_constitutional_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(speech_protection_kernel__democratic_participation_reading, established_political_speakers).
narrative_ontology:fixing_cost_class(speech_protection_kernel__democratic_participation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, publicly reasoned framework for deciding who may speak and on what terms, so that expressive conflicts are resolved by articulated doctrine rather than by whoever holds office. It lets speakers predict the legal footing of their expression and gives courts a common standard for adjudicating between expression and competing state interests.
% TRANSFER_FUNCTION: Moves the presumption of protection, and the litigation resources that make the presumption real, toward expression legible as self-governance, and moves the burden of justification onto expression that is not. It also transfers adjudicative authority over expression from legislatures to courts.
% ABSENT_VOICES: Platform-mediated speakers, who would argue that the effective forum for self-governance communication is private infrastructure the doctrine does not reach. Incarcerated speakers, whose objections are filtered through the institution that restricts them. Unorganized citizens who never litigate and therefore never appear in the record the doctrine builds from. They are absent not by any rule but by the doctrine's scope and by the cost of appearing.
% DISAPPEARANCE_RATIONALE: If the doctrine vanished overnight, legislatures would be free to regulate expression on any content basis they could assemble a majority for; the press's legal position, the protest permit system, the licensing regimes for broadcast and entertainment, and the entire expressive litigation bar would reorganize within a year. Whether the resulting world is better is contested, but it is not the same world.
% FOUNDING_PROBLEM: How to secure the communicative conditions of self-government against the state that must itself be constrained, without giving that state the final word on which speech counts as protected.
% FOUNDING_PROBLEM_CORROBORATION: Constitutional historians and comparative scholars outside the beneficiary set attest both that the founding problem persists and that the doctrine's protective yield is unevenly distributed. Courts attest the problem is live; press organizations attest it is solved for them; incarcerated and public-employee speakers attest it was never solved for them. No single party attests the whole, and the beneficiaries' own account is the least reliable source on the second claim.
narrative_ontology:disappearance_verdict(speech_protection_kernel__democratic_participation_reading, world_rearranges).
narrative_ontology:founding_problem_status(speech_protection_kernel__democratic_participation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(speech_protection_kernel__democratic_participation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(speech_protection_kernel__democratic_participation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(speech_protection_kernel__democratic_participation_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(speech_protection_kernel__democratic_participation_reading_tests).
:- end_tests(speech_protection_kernel__democratic_participation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.45: the doctrine is not a rent machine, but the tier boundary reliably directs protection toward speakers whose expression is legible as political, and that direction is worth something substantial to the speakers who receive it. Suppression is 0.35 rather than higher because the doctrine genuinely constrains the state within the political tier, and is not zero because the same doctrine licenses restriction one tier down: commercial disclosure and zoning, employee speech under official duties, prison regulations reviewed for reasonableness. Accessibility collapse is 0.35 because alternatives persist (other readings of the kernel, comparative models, statutory protection, private ordering) and are not closed off by the doctrine. Resistance is 0.45 because the doctrine is contested in every direction, by speakers who want more protection and by institutions that want less. Theater is 0.30 because the announced warrant (self-governance) and the operative categories (commercial, governmental, employee, prison) do not align cleanly, and some share of doctrinal activity maintains the alignment's appearance rather than its substance. The temporal series run on one shared seven-point grid: the interval indexes the modern doctrinal era in three-year units (0 is roughly the incorporation era, 30 the present), extractiveness dips across the mid-century expansion and rises afterward as the tier system hardened and the effective forum moved to private infrastructure, and the theater ratio rises slowly and monotonically. Both authors' final values equal the base_properties scalars.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently by construction. From the courts' position the hierarchy is a reasoned ordering that protects what matters most and permits regulation where the self-governance stake is thin. From the established political speaker's position it is a subsidy that arrives unrequested. From the protest speaker's position the same hierarchy is the mechanism that reclassifies their speech as conduct at the moment it becomes effective. From the platform speaker's position the whole apparatus is beside the point. The engine computes these divergences from the structural data; this commentary does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries receive protection without bearing its costs and sit near the beneficiary end: established political speakers and mainstream news organizations collect the strongest presumption plus the capacity to use it. Payers bear the tier boundary and sit near the target end: protest movement speakers, commercial and artistic speakers, public employees and whistleblowers, incarcerated speakers. No directionality overrides are declared. The override surface is keyed to power atom, and the atoms here are shared by seats with opposite structural positions: 'institutional' covers both the courts that administer the hierarchy and the press organizations that collect from it, so an override keyed to that atom would mis-set one of them. The derivation from beneficiary and victim declarations plus exit options already separates the seats, because their exit options differ (arbitrage and mobile against constrained and trapped).
 *
 * MANDATROPHY ANALYSIS:
 *   The reading guards against two mislabels. It is not pure extraction: the coordination function is real, the state is genuinely constrained in the political tier, and a silenced speaker can point to a shared standard the government must answer. It is not pure coordination either: the tier boundary does distributive work that the self-governance warrant does not by itself require, and the speakers who pay it are identifiable. Tangled rope is the structural claim that holds both facts at once. A piton reading would be correct if the courts kept announcing the warrant while the categories did all the operative work and nobody collected the difference; that is not the case, because the protection is real and its recipients are identifiable. The founding problem is marked contested rather than dead: the problem itself remains live by any measure, while the parties dispute whether the arrangement still addresses it or has become a system for distributing protection by political legibility.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    hierarchy_in_operation,
    'Does the political-speech hierarchy allocate protection by contribution to self-governance, or by the political power of the speaker?',
    'Systematic coding of outcomes across speech categories and speaker types with case strength held constant, compared against jurisdictions that protect expression without an explicit political-speech hierarchy.',
    'If protection tracks speaker power rather than self-governance function, this reading describes the doctrine''s stated warrant rather than its operation, and the authored extractiveness is an undercount.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(hierarchy_in_operation, empirical, 'Whether the hierarchy is functional or legitimating.').

omega_variable(
    kernel_reading_structural_delta,
    'What structurally distinguishes this reading from the absolutist, harm-threshold, marketplace, and dignity readings of the same kernel, and where is the disagreement located?',
    'Compare each reading''s treatment of a hard case, such as a restriction of political expression justified by listener harm: if all readings converge on the outcome and diverge only in justification, the disagreement is rhetorical rather than structural.',
    'If the readings converge on outcomes, the kernel decomposes by justification rather than by constraint, and the per-reading extractiveness values should collapse toward one another.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_structural_delta, conceptual, 'Kernel-reading locator: this is the democratic_participation_reading; the disagreement sits at the tier boundary and at what counts as political.').

omega_variable(
    state_action_boundary,
    'Does the self-governance warrant reach expression governed by private infrastructure, or does the state-action requirement leave the effective forum outside the constraint?',
    'Measure where political communication actually occurs and whether the doctrine''s protective force reaches it; compare jurisdictions that extend constitutional speech norms to private intermediaries.',
    'If the effective forum is private, the protected hierarchy governs the margins of political communication and the measured extraction falls hardest on speakers with the least bargaining power.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(state_action_boundary, conceptual, 'Whether the constraint''s scope matches the forum it exists to protect.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(speech_protection_kernel__democratic_participation_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(spee_tr_t0, speech_protection_kernel__democratic_participation_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(spee_tr_t5, speech_protection_kernel__democratic_participation_reading, theater_ratio, 5, 0.2).
narrative_ontology:measurement(spee_tr_t10, speech_protection_kernel__democratic_participation_reading, theater_ratio, 10, 0.24).
narrative_ontology:measurement(spee_tr_t15, speech_protection_kernel__democratic_participation_reading, theater_ratio, 15, 0.22).
narrative_ontology:measurement(spee_tr_t20, speech_protection_kernel__democratic_participation_reading, theater_ratio, 20, 0.26).
narrative_ontology:measurement(spee_tr_t25, speech_protection_kernel__democratic_participation_reading, theater_ratio, 25, 0.28).
narrative_ontology:measurement(spee_tr_t30, speech_protection_kernel__democratic_participation_reading, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(spee_be_t0, speech_protection_kernel__democratic_participation_reading, base_extractiveness, 0, 0.32).
narrative_ontology:measurement(spee_be_t5, speech_protection_kernel__democratic_participation_reading, base_extractiveness, 5, 0.38).
narrative_ontology:measurement(spee_be_t10, speech_protection_kernel__democratic_participation_reading, base_extractiveness, 10, 0.34).
narrative_ontology:measurement(spee_be_t15, speech_protection_kernel__democratic_participation_reading, base_extractiveness, 15, 0.29).
narrative_ontology:measurement(spee_be_t20, speech_protection_kernel__democratic_participation_reading, base_extractiveness, 20, 0.33).
narrative_ontology:measurement(spee_be_t25, speech_protection_kernel__democratic_participation_reading, base_extractiveness, 25, 0.41).
narrative_ontology:measurement(spee_be_t30, speech_protection_kernel__democratic_participation_reading, base_extractiveness, 30, 0.45).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(speech_protection_kernel__democratic_participation_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(speech_protection_kernel__democratic_participation_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(speech_protection_kernel__democratic_participation_reading, speech_protection_kernel__absolutist_reading).
narrative_ontology:affects_constraint(speech_protection_kernel__democratic_participation_reading, speech_protection_kernel__harm_threshold_reading).
narrative_ontology:affects_constraint(speech_protection_kernel__democratic_participation_reading, speech_protection_kernel__marketplace_reading).
narrative_ontology:affects_constraint(speech_protection_kernel__democratic_participation_reading, speech_protection_kernel__dignity_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the speech_protection_kernel per the epsilon-invariance principle: each reading is a structurally distinct constraint with its own extractiveness, beneficiary set, and failure mode, not one constraint viewed from several angles. Sibling ids follow the family naming convention (kernel_id__reading_id). This reading is upstream of the harm-threshold and dignity readings in the sense that its tier boundary defines the space in which their conditions operate.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: sacrifice_obligation_kernel__performance_only_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_sacrifice_obligation_kernel__performance_only_reading, []).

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
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
    domain_priors:emerges_naturally/1,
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
 *   constraint_id: sacrifice_obligation_kernel__performance_only_reading
 *   human_readable: Sacrificial Performance Requirement (study does not discharge the obligation)
 *   domain: religious/legal
 *
 * SUMMARY:
 *   A halakhic reading of the covenant's sacrificial obligation: the command
 *   is discharged only by the physical act, and study of the sacrificial
 *   laws, however extensive, is preparation that leaves the obligation
 *   intact. For roughly nineteen centuries the service has had no authorized
 *   place or functioning priesthood, so the obligation is held unperformed by
 *   the entire commanded people. It is administered by an interpretive
 *   institution that preserves the laws, adjudicates what counts as
 *   performance, maintains the priestly genealogies and purity rules, recites
 *   the service in liturgy, and mourns its loss. No agent collects from the
 *   arrangement: the cost falls on the commanded, and the only flow toward a
 *   seat is positional standing for the interpreters. The authored metrics
 *   describe the operating reality (high extractiveness, moderate
 *   suppression, a substantial share of activity that is preparatory rather
 *   than performative) while the claimed type states the reading's own
 *   structural claim: a fixed, unchangeable limit with no collector. The two
 *   are authored independently, and their divergence is the measurement this
 *   story contributes.
 *
 * KEY AGENTS:
 *   - commanded_jewish_people: Primary target (organized/identity_locked) - carry the unperformed obligation
 *   - rabbinic_interpretive_authorities: Agenda setter (institutional/constrained) - administer and transmit the law
 *   - kohanim_priestly_lineage: Hereditary bearers (moderate/trapped) - the office that would act, unable to act
 *   - temple_restoration_advocates: Excluded seat (powerless/trapped) - would perform, kept out
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(sacrifice_obligation_kernel__performance_only_reading, 0.8).
domain_priors:suppression_score(sacrifice_obligation_kernel__performance_only_reading, 0.55).
domain_priors:theater_ratio(sacrifice_obligation_kernel__performance_only_reading, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(sacrifice_obligation_kernel__performance_only_reading, extractiveness, 0.8).
narrative_ontology:constraint_metric(sacrifice_obligation_kernel__performance_only_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(sacrifice_obligation_kernel__performance_only_reading, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(sacrifice_obligation_kernel__performance_only_reading, accessibility_collapse, 0.75).
narrative_ontology:constraint_metric(sacrifice_obligation_kernel__performance_only_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(sacrifice_obligation_kernel__performance_only_reading, mountain).
narrative_ontology:human_readable(sacrifice_obligation_kernel__performance_only_reading, "Sacrificial Performance Requirement (study does not discharge the obligation)").
narrative_ontology:topic_domain(sacrifice_obligation_kernel__performance_only_reading, "religious/legal").

domain_priors:emerges_naturally(sacrifice_obligation_kernel__performance_only_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(sacrifice_obligation_kernel__performance_only_reading, 'a9c08cb1-2be3-43d2-823d-51ddd4eddc01').
narrative_ontology:cs_kernel_codification('a9c08cb1-2be3-43d2-823d-51ddd4eddc01', fixed_text).
narrative_ontology:cs_authority_grounding('a9c08cb1-2be3-43d2-823d-51ddd4eddc01', lineage).
narrative_ontology:cs_interpretation_layer_present('a9c08cb1-2be3-43d2-823d-51ddd4eddc01').
narrative_ontology:cs_reading_relation('a9c08cb1-2be3-43d2-823d-51ddd4eddc01', sacrifice_obligation_kernel__study_as_exercise_reading, forecloses).
narrative_ontology:cs_reading_relation('a9c08cb1-2be3-43d2-823d-51ddd4eddc01', sacrifice_obligation_kernel__messianic_suspension_reading, coexists_with).
narrative_ontology:cs_reading_relation('a9c08cb1-2be3-43d2-823d-51ddd4eddc01', sacrifice_obligation_kernel__symbolic_archive_reading, influences).
narrative_ontology:cs_axiom('a9c08cb1-2be3-43d2-823d-51ddd4eddc01', foundational, physical_performance_alone_discharges).
narrative_ontology:cs_axiom_status(physical_performance_alone_discharges, holdable).
narrative_ontology:cs_axiom_grounding('a9c08cb1-2be3-43d2-823d-51ddd4eddc01', physical_performance_alone_discharges, deontological).
narrative_ontology:cs_axiom('a9c08cb1-2be3-43d2-823d-51ddd4eddc01', foundational, obligation_persists_despite_impossibility).
narrative_ontology:cs_axiom_status(obligation_persists_despite_impossibility, holdable).
narrative_ontology:cs_axiom_grounding('a9c08cb1-2be3-43d2-823d-51ddd4eddc01', obligation_persists_despite_impossibility, theological).
narrative_ontology:cs_axiom('a9c08cb1-2be3-43d2-823d-51ddd4eddc01', secondary, study_preserves_readiness).
narrative_ontology:cs_axiom_status(study_preserves_readiness, holdable).
narrative_ontology:cs_axiom_grounding('a9c08cb1-2be3-43d2-823d-51ddd4eddc01', study_preserves_readiness, instrumental).
narrative_ontology:cs_reference_frame('a9c08cb1-2be3-43d2-823d-51ddd4eddc01', temple_performance_obligation).
narrative_ontology:cs_drift_state('a9c08cb1-2be3-43d2-823d-51ddd4eddc01', contemporary_post_destruction_era, gap(practice_drift, severe, true)).
narrative_ontology:cs_created_at('a9c08cb1-2be3-43d2-823d-51ddd4eddc01', '').
narrative_ontology:cs_kernel_id(sacrifice_obligation_kernel__performance_only_reading, sacrifice_obligation_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_victim(sacrifice_obligation_kernel__performance_only_reading, commanded_jewish_people).
narrative_ontology:constraint_victim(sacrifice_obligation_kernel__performance_only_reading, kohanim_priestly_lineage).
narrative_ontology:constraint_vindicates(sacrifice_obligation_kernel__performance_only_reading, performance_requirement_doctrine).
narrative_ontology:constraint_vindicates(sacrifice_obligation_kernel__performance_only_reading, commandment_immutability).
narrative_ontology:constraint_vindicates(sacrifice_obligation_kernel__performance_only_reading, temple_centralization_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Carries the obligation to bring the offerings as a standing duty of the covenant without the place, the altar, or a functioning priesthood that would let it be done. Daily life is organized by the laws surrounding the service: purity, festivals, fasts for its loss, and hours of study of the laws of the offerings. The duty is transmitted to children as binding, not as heritage. Remaining means living with a command that cannot be carried out; assimilation is available, but in the holder's own understanding it is not an exit from the obligation, it is a betrayal of it.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_kernel__performance_only_reading, commanded_jewish_people, payer,
    organized, generational, identity_locked, global).

% Holds and administers the legal tradition that defines the obligation: adjudicates what counts as performance, preserves and teaches the laws of the offerings, maintains the genealogical and purity rules that keep the priesthood qualified, and leads the liturgy in which the service is recited. Its standing rests on the continuity of the obligation, and its members live under it too. It cannot restore the service and does not claim it can; it decides what may and may not be done meanwhile, including restrictions on ascending the Temple Mount.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_kernel__performance_only_reading, rabbinic_interpretive_authorities, agenda_setter,
    institutional, generational, constrained, global).

% Inherits the priestly office whose central service is unavailable. Keeps the family record, observes the additional restrictions on marriage and contact with the dead, receives public honors such as being called first to the Torah and blessing the congregation, and remains qualified for duties it cannot perform. Some families preserve vestments and vessel traditions as preparation. The status brings distinction and cost together, and it cannot be exchanged or resigned.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_kernel__performance_only_reading, kohanim_priestly_lineage, payer,
    moderate, generational, trapped, global).
narrative_ontology:stakeholder_secondary_role(sacrifice_obligation_kernel__performance_only_reading, kohanim_priestly_lineage, excluded).

% Presses for the practical renewal of the service: studies the laws in order to perform, and some seek to ascend the Temple Mount, rebuild an altar, or train priests. Blocked politically by the authorities who govern the site and religiously by the same institutions that maintain the obligation, since many authorities forbid ascending the mount for purity reasons. Treated as marginal by the bodies that decide, though it argues its position follows from the obligation's own requirement of performance.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_kernel__performance_only_reading, temple_restoration_advocates, excluded,
    powerless, generational, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(sacrifice_obligation_kernel__performance_only_reading, diffuse).
narrative_ontology:fixing_cost_class(sacrifice_obligation_kernel__performance_only_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains one transmissible legal-religious order for a dispersed people without a cult, a sovereign, or a common territory: it fixes membership, calendar, curriculum, priestly qualification, and a shared expectation of restoration, so that the same obligation is held by communities across the world without a central performance site.
% TRANSFER_FUNCTION: Moves the community's time, attention, wealth, and ritual capacity into preserving an obligation that cannot be discharged, and moves interpretive authority to the scholars who define and transmit it. No material rent is received by any party: the commanded pay and no seat collects. The single flow toward a seat is positional standing for the interpretive institution, a by-product of administering the law rather than a share of the cost.
% ABSENT_VOICES: The temple_restoration_advocates are the excluded seat: they would argue that an obligation requiring performance makes preparation-for-performance the only honest response, and they are kept out of the conversation both by political authority over the site and by the halakhic authorities who forbid ascent. The kohanim, whose office would act, are absent from deliberation though present as bearers of status. No seat in the conversation argues that the obligation is dead.
% DISAPPEARANCE_RATIONALE: If the obligation vanished overnight, the liturgy would lose its petitions for restoration, the fasts and mourning practices would lose their object, the priesthood's hereditary status would become a ceremonial club, the interpretive institution would lose a central warrant, and much of the legal curriculum would turn antiquarian. Whether the community itself would dissolve is doubtful, since identity has other supports, but the practice would reorganize massively.
% FOUNDING_PROBLEM: A covenanted people needs an authorized service of atonement and worship at a chosen place, mediated by a priesthood, under a law that does not accept substitutes; since the cult's destruction the problem has been how the command remains binding when its performance is impossible.
% FOUNDING_PROBLEM_CORROBORATION: The interpretive authorities attest that the problem is live and the obligation undischarged. Outside them, historians of Judaism document the post-destruction consolidation of study and law around the unperformed service, and parallel communities (Samaritans, Karaites, Ethiopian Jews) maintain their own versions of the same expectation, which corroborates that the problem is structural rather than the invention of one institution. The symbolic-archive strand in modern Judaism attests that the problem is dead as a halakhic matter, and secularizing Jews attest it by exiting. No single outside witness resolves it.
narrative_ontology:disappearance_verdict(sacrifice_obligation_kernel__performance_only_reading, world_rearranges).
narrative_ontology:founding_problem_status(sacrifice_obligation_kernel__performance_only_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(sacrifice_obligation_kernel__performance_only_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(sacrifice_obligation_kernel__performance_only_reading, 'none', 1).
narrative_ontology:epsilon_provenance(sacrifice_obligation_kernel__performance_only_reading, 0.8, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(sacrifice_obligation_kernel__performance_only_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(sacrifice_obligation_kernel__performance_only_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(sacrifice_obligation_kernel__performance_only_reading, ExtMetricName, E),
    domain_priors:suppression_score(sacrifice_obligation_kernel__performance_only_reading, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(sacrifice_obligation_kernel__performance_only_reading),
    narrative_ontology:constraint_metric(sacrifice_obligation_kernel__performance_only_reading, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(sacrifice_obligation_kernel__performance_only_reading, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(sacrifice_obligation_kernel__performance_only_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.8: the obligation demands an act that cannot be done, for a whole life and across generations, and the surrounding observances (purity, mourning, study, liturgical recitation) are real costs borne with no offsetting receipt. Suppression 0.55: there is no coercion at the point of performance because performance is impossible; suppression operates through communal authority, internalized duty, and the absence of any alternative route to discharge, and it weakens in the modern period where exit is available. Theater ratio 0.5: half of the institutional activity is genuinely preparatory or transmissive (teaching the laws, preserving qualifications, adjudicating), and half is commemorative recitation of a service that cannot occur and does not change the obligation's status. Accessibility collapse 0.75: once the reading is understood, substitute routes collapse - no study, prayer, or ethical act is accepted as discharge - but exit from the obligation remains available, so the collapse is not total. Resistance 0.4: little resistance from the commanded, who mostly desire performance; real resistance from rival interpretations that accept study as a substitute, and from secular exit. The temporal series runs on one shared grid of seven points (years elapsed since the destruction) so each metric is authored at every examined point: extractiveness rises as the impossibility becomes permanent rather than provisional, and the theater ratio rises as the commemorative apparatus grows around an unperformed core. The identity_coordination declaration is not a cover story here: no seat profits, so there is no asymmetric extraction for identity language to excuse.
 *
 * PERSPECTIVAL GAP:
 *   From the commanded seat, the arrangement is a cost with no visible recipient: the obligation is absolute, the means are absent, and the authority that could authorize action forbids it. From the interpretive institution's seat, the same arrangement is a trust to be preserved: it holds the law in force, prevents unauthorized and potentially catastrophic action (ascent, sacrifice outside the place), and keeps communal identity continuous - its burden is responsibility without capacity. From the kohanim's seat, it is a hereditary dignity that cannot be exercised, mixing honor with disqualification. From the excluded advocates' seat, it is an authority that forbids what it requires. The engine computes these per-seat classifications from the declared roles, powers, and exits; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   No beneficiary is declared, because no agent collects the extraction: the cost of the unperformed obligation stays with those who bear it. Victims are the commanded people as a whole (d toward the target end: they pay, they are identity-locked, and exit is assimilation at the cost of the self) and the priestly lineage (trapped by heredity, so nearer the full-target end). The interpretive institution is neither beneficiary nor victim: it administers a law it also bears, and its directionality should land near the middle through the power-atom fallback - it is not declared a beneficiary because its standing is positional, derived from maintaining the obligation rather than from consuming what the commanded pay. The excluded advocates are powerless and trapped, so they sit at the target end too: they are penalized for acting on the reading's own premise. No overrides are declared because the beneficiary/victim structure plus exits already does the differentiating work, and the one seat whose d is genuinely mixed (the interpreters) is mixed in exactly that way.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate is the sacrificial service; its performability is gone while its bindingness is asserted. Mandatrophy here is unresolved and the reading resolves it in the direction of persistence: since the obligation is divine and cannot lapse, the institution keeps it in force indefinitely. The classification work this story does is to prevent two easy mislabels. Reading the arrangement as pure extraction would require an extractor, and there is none: the cost is borne and nobody receives it, which is why the claimed type is a fixed limit rather than a snare. Reading it as pure coordination would ignore that the coordination function it once served is not being served now: the commanded are coordinated around an act they cannot perform. The omega on fixed-limit versus maintained-arrangement records what would settle which description is better.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among the readings of this kernel actually lie: in whether study discharges the obligation, in whether the obligation is suspended or in force, or in whether the law remains halakhically binding at all?',
    'Close reading of the sources each reading treats as decisive (the performance verses and the laws of the temple service against the Talmudic statements that studying a sacrifice''s law counts as offering it), together with the question of which authority has standing to revise the obligation.',
    'If the disagreement is only about discharge, this reading and the study-as-exercise reading are direct contradictories; if it is about suspension, this reading and the messianic reading can be combined into one position; if it is about bindingness, the archive reading is a different kind of claim entirely and not a rival within halakha.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates the kernel contest among the four readings.').

omega_variable(
    mountain_or_maintenance,
    'Is the persistence of this obligation a fixed feature of reality (a command that would bind regardless of who transmits it), or an institutionally maintained arrangement whose commanded function has atrophied and is kept alive by study, liturgy, and interpretive authority?',
    'Compare communities that hold the same obligation with different institutions: Samaritan and Karaite communities maintain parallel sacrificial expectations under different authority structures. If the obligation''s shape is invariant across these, the fixed-limit description gains support; if it tracks each institution''s authority, the maintained-arrangement description does.',
    'Would move the claim between a fixed limit and an inertial maintenance pattern, and would decide whether ''emerges naturally'' is defensible or whether the arrangement is better described as a sustained commitment system.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(mountain_or_maintenance, conceptual, 'Whether the unperformed obligation is a fixed limit or an institutionally maintained one.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the measured suppression structural (no Temple, political control of the site, communal sanctions) or internalized (guilt, mourning, identity fused with the obligation)?',
    'Post-exit or post-lift trajectory: if suppression persists in people who have left the community, or in a counterfactual where access to the site were opened, the internalized component is large; if it drops sharply, it is mostly structural.',
    'If internalized, the effective suppression is higher than the structural measure suggests, and the constraint carries its own enforcement inside the commanded.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural vs. internalized suppression mechanism.').

omega_variable(
    extraction_without_beneficiary,
    'Can a constraint be highly extractive with no extracting agent, and should the cost of an unfulfillable divine command be measured as extraction at all?',
    'Compare with other no-beneficiary burdens (an unpayable debt to a dead creditor, a hereditary taboo). If their structural signatures match this one, no-beneficiary extraction is a real category and the high epsilon is the right measure; if not, epsilon here measures mere cost and the classification should weight persistence and impossibility differently.',
    'Affects whether the arrangement is read as imposingly costly or merely impossible, and hence whether the per-seat classifications on the commanded side land at the target end.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(extraction_without_beneficiary, conceptual, 'Whether no-beneficiary cost counts as extraction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(sacrifice_obligation_kernel__performance_only_reading, 0, 1900).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sacr_tr_t0, sacrifice_obligation_kernel__performance_only_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(sacr_tr_t300, sacrifice_obligation_kernel__performance_only_reading, theater_ratio, 300, 0.26).
narrative_ontology:measurement(sacr_tr_t600, sacrifice_obligation_kernel__performance_only_reading, theater_ratio, 600, 0.33).
narrative_ontology:measurement(sacr_tr_t900, sacrifice_obligation_kernel__performance_only_reading, theater_ratio, 900, 0.39).
narrative_ontology:measurement(sacr_tr_t1200, sacrifice_obligation_kernel__performance_only_reading, theater_ratio, 1200, 0.44).
narrative_ontology:measurement(sacr_tr_t1500, sacrifice_obligation_kernel__performance_only_reading, theater_ratio, 1500, 0.47).
narrative_ontology:measurement(sacr_tr_t1900, sacrifice_obligation_kernel__performance_only_reading, theater_ratio, 1900, 0.5).

% Extraction over time
narrative_ontology:measurement(sacr_be_t0, sacrifice_obligation_kernel__performance_only_reading, base_extractiveness, 0, 0.6).
narrative_ontology:measurement(sacr_be_t300, sacrifice_obligation_kernel__performance_only_reading, base_extractiveness, 300, 0.65).
narrative_ontology:measurement(sacr_be_t600, sacrifice_obligation_kernel__performance_only_reading, base_extractiveness, 600, 0.68).
narrative_ontology:measurement(sacr_be_t900, sacrifice_obligation_kernel__performance_only_reading, base_extractiveness, 900, 0.72).
narrative_ontology:measurement(sacr_be_t1200, sacrifice_obligation_kernel__performance_only_reading, base_extractiveness, 1200, 0.75).
narrative_ontology:measurement(sacr_be_t1500, sacrifice_obligation_kernel__performance_only_reading, base_extractiveness, 1500, 0.78).
narrative_ontology:measurement(sacr_be_t1900, sacrifice_obligation_kernel__performance_only_reading, base_extractiveness, 1900, 0.8).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(sacrifice_obligation_kernel__performance_only_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(sacrifice_obligation_kernel__performance_only_reading, identity_coordination).
narrative_ontology:affects_constraint(sacrifice_obligation_kernel__performance_only_reading, sacrifice_obligation_kernel__study_as_exercise_reading).
narrative_ontology:affects_constraint(sacrifice_obligation_kernel__performance_only_reading, sacrifice_obligation_kernel__messianic_suspension_reading).
narrative_ontology:affects_constraint(sacrifice_obligation_kernel__performance_only_reading, sacrifice_obligation_kernel__symbolic_archive_reading).

% DUAL FORMULATION NOTE:
% Family decomposition: sacrifice_obligation_kernel is one contested commitment read four ways. Each reading is a separate constraint with its own epsilon because the readings disagree about discharge, suspension, and bindingness. Edges are declared between all family members so contamination can propagate; no reading inherits another's metrics.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

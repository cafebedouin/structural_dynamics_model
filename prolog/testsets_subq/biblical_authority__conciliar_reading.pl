% ============================================================================
% CONSTRAINT STORY: biblical_authority__conciliar_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_biblical_authority__conciliar_reading, []).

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
 *   constraint_id: biblical_authority__conciliar_reading
 *   human_readable: Conciliar-Patristic Biblical Authority
 *   domain: theology/ecclesiology
 *
 * SUMMARY:
 *   Scripture is read inside a living tradition: the ecumenical councils and
 *   the consensus of the Fathers are the authoritative interpreters of the
 *   biblical text, and the tradition they transmit is understood as the
 *   church's ongoing life rather than as a decree issued by a single
 *   magisterial office. Authority is collegial - seated in the assembled
 *   episcopate and received by the faithful - and it is articulated across
 *   self-governing churches that must agree for a council to count as
 *   ecumenical. The structure genuinely coordinates a shared canon, creed,
 *   and worship across communities without a common sovereign, and it also
 *   concentrates interpretive authority in an episcopal college and a
 *   sacramental priesthood, with slow doctrinal adaptation as the cost borne
 *   by those who raise questions the consensus has not yet received.
 *
 * KEY AGENTS:
 *   - episcopal_collegiality: primary agenda-setter and beneficiary (institutional/constrained) - occupies the conciliar seats and collects the deference the tradition commands
 *   - autocephalous_churches: institutional agenda-setters (institutional/constrained) - self-governing bodies whose agreement constitutes ecumenical consensus
 *   - sacramental_priesthood: secondary beneficiary (moderate/constrained) - dispenses the mysteries and holds the quotidian face of the authority
 *   - lay_faithful: primary target and incidental beneficiary (powerless/constrained) - governed by councils in which they hold no seat
 *   - dissenting_theologians: primary target (moderate/constrained) - raise the questions the consensus has not received
 *   - women_in_ecclesial_communities: excluded voice and cost-bearer (organized/identity_locked) - inherit a patristic consensus produced in assemblies from which they were structurally absent
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(biblical_authority__conciliar_reading, 0.42).
domain_priors:suppression_score(biblical_authority__conciliar_reading, 0.36).
domain_priors:theater_ratio(biblical_authority__conciliar_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(biblical_authority__conciliar_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(biblical_authority__conciliar_reading, suppression_requirement, 0.36).
narrative_ontology:constraint_metric(biblical_authority__conciliar_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(biblical_authority__conciliar_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(biblical_authority__conciliar_reading, resistance, 0.38).

% --- Constraint claim ---
narrative_ontology:constraint_claim(biblical_authority__conciliar_reading, tangled_rope).
narrative_ontology:human_readable(biblical_authority__conciliar_reading, "Conciliar-Patristic Biblical Authority").
narrative_ontology:topic_domain(biblical_authority__conciliar_reading, "theology/ecclesiology").

domain_priors:requires_active_enforcement(biblical_authority__conciliar_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(biblical_authority__conciliar_reading, 'ef67bc30-0464-420c-bbf9-835ae8e8b506').
narrative_ontology:cs_kernel_codification('ef67bc30-0464-420c-bbf9-835ae8e8b506', fixed_text).
narrative_ontology:cs_authority_grounding('ef67bc30-0464-420c-bbf9-835ae8e8b506', lineage).
narrative_ontology:cs_interpretation_layer_present('ef67bc30-0464-420c-bbf9-835ae8e8b506').
narrative_ontology:cs_reading_relation('ef67bc30-0464-420c-bbf9-835ae8e8b506', biblical_authority__sola_scriptura_reading, coexists_with).
narrative_ontology:cs_reading_relation('ef67bc30-0464-420c-bbf9-835ae8e8b506', biblical_authority__tradition_scripture_reading, influences).
narrative_ontology:cs_axiom('ef67bc30-0464-420c-bbf9-835ae8e8b506', foundational, conciliar_reception_constitutes_authority).
narrative_ontology:cs_axiom_status(conciliar_reception_constitutes_authority, holdable).
narrative_ontology:cs_axiom_grounding('ef67bc30-0464-420c-bbf9-835ae8e8b506', conciliar_reception_constitutes_authority, theological).
narrative_ontology:cs_axiom('ef67bc30-0464-420c-bbf9-835ae8e8b506', foundational, no_single_see_possesses_interpretive_supremacy).
narrative_ontology:cs_axiom_status(no_single_see_possesses_interpretive_supremacy, holdable).
narrative_ontology:cs_axiom_grounding('ef67bc30-0464-420c-bbf9-835ae8e8b506', no_single_see_possesses_interpretive_supremacy, conventional).
narrative_ontology:cs_reference_frame('ef67bc30-0464-420c-bbf9-835ae8e8b506', living_patristic_consensus).
narrative_ontology:cs_drift_state('ef67bc30-0464-420c-bbf9-835ae8e8b506', contemporary_post_christendom, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('ef67bc30-0464-420c-bbf9-835ae8e8b506', '').
narrative_ontology:cs_kernel_id(biblical_authority__conciliar_reading, biblical_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(biblical_authority__conciliar_reading, episcopal_collegiality).
narrative_ontology:constraint_beneficiary(biblical_authority__conciliar_reading, sacramental_priesthood).
narrative_ontology:constraint_victim(biblical_authority__conciliar_reading, lay_faithful).
narrative_ontology:constraint_victim(biblical_authority__conciliar_reading, dissenting_theologians).
narrative_ontology:constraint_victim(biblical_authority__conciliar_reading, women_in_ecclesial_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(biblical_authority__conciliar_reading, lay_faithful).
narrative_ontology:constraint_vindicates(biblical_authority__conciliar_reading, apostolic_succession).
narrative_ontology:constraint_vindicates(biblical_authority__conciliar_reading, conciliar_consensus_as_interpretive_norm).
narrative_ontology:constraint_vindicates(biblical_authority__conciliar_reading, lex_orandi_lex_credendi).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The assembled episcopate that occupies the conciliar seats: it convenes synods, ratifies creedal formulas, and decides which patristic testimonies count as consensus. It collects the deference the tradition commands and administers the sacramental economy through the same office. Individual bishops are bound by the consensus they articulate - a bishop who departs from it is deposed or suspended - so the seat's freedom is collective, not personal, and its agenda power is exercised only through agreement with other sees.
narrative_ontology:constraint_stakeholder(biblical_authority__conciliar_reading, episcopal_collegiality, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(biblical_authority__conciliar_reading, episcopal_collegiality, beneficiary).

% The self-governing ecclesial bodies whose mutual agreement constitutes an ecumenical council. Each can refuse communion with the others, which gives it a veto but not an exit; they compete for precedence while needing one another for the conciliar claim to hold. Fragmentation cuts both ways: no single hierarchy can monopolize interpretation, but each governs its own flock without an internal competitor.
narrative_ontology:constraint_stakeholder(biblical_authority__conciliar_reading, autocephalous_churches, agenda_setter,
    institutional, generational, constrained, global).

% The ordained ministers who dispense the mysteries and hold the ordinary, quotidian face of the authority structure. Their standing depends on the sacraments remaining mysteries received rather than explanations audited: the more the rite is explained, the less the office mediates. They collect a share of the deference the episcopal college commands while being bound to a tradition they do not set and dependent on bishops for their faculties.
narrative_ontology:constraint_stakeholder(biblical_authority__conciliar_reading, sacramental_priesthood, beneficiary,
    moderate, biographical, constrained, regional).

% Receive the liturgy, the sacraments, and the creed as an inheritance; are governed by councils in which they hold no seat. Their sense of the faith is invoked as the reception that validates councils, but they can neither initiate nor veto one. They bear the practical costs of doctrinal decisions - marital discipline, communion rules, moral teaching - while gaining continuity, community, and a coherent world of worship. Exit means changing denomination, which most experience as abandoning the faith rather than changing a policy.
narrative_ontology:constraint_stakeholder(biblical_authority__conciliar_reading, lay_faithful, payer,
    powerless, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(biblical_authority__conciliar_reading, lay_faithful, beneficiary).

% Raise the questions the consensus has not yet answered: historical criticism of the canon, moral questions raised by new knowledge, the situation of the faithful in diaspora. Their work is used by the councils and also disciplined by them - loss of teaching licenses, communion, and academic posts. They can move to another ecclesiastical body or to a secular academy, at the cost of the community that gave their work its point.
narrative_ontology:constraint_stakeholder(biblical_authority__conciliar_reading, dissenting_theologians, payer,
    moderate, biographical, constrained, global).

% Would speak to the councils' doctrinal discernment but hold no conciliar seat in the autocephalous churches; the patristic consensus they inherit was produced in assemblies from which they were structurally absent. They bear the discipline of the sacramental order without enjoying its offices, and are organized in religious orders, parishes, and theological guilds that the councils do not seat. Exit is blocked less by law than by identity: the tradition is the medium of their faith, so leaving it means leaving themselves.
narrative_ontology:constraint_stakeholder(biblical_authority__conciliar_reading, women_in_ecclesial_communities, payer,
    organized, generational, identity_locked, global).
narrative_ontology:stakeholder_secondary_role(biblical_authority__conciliar_reading, women_in_ecclesial_communities, excluded).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(biblical_authority__conciliar_reading, episcopal_collegiality).
narrative_ontology:fixing_cost_class(biblical_authority__conciliar_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a shared canon, creed, and liturgy to self-governing churches that have no common sovereign: a way to settle together what Scripture means, to transmit worship and doctrine across generations and languages, and to maintain communion among communities that cannot enforce agreement through a single hierarchy.
% TRANSFER_FUNCTION: Moves interpretive authority - and the material support and deference that follow it - from individual readers, the lay faithful, and lower clergy to the episcopal college; also routes access to the sacraments through the ordained priesthood. In the other direction it delivers a stable inherited tradition, a coherent worship life, and communal continuity to those who receive it.
% ABSENT_VOICES: Dissenting theologians, the lay faithful (who hold no conciliar seat), women in ecclesial communities, and churches in mission or diaspora settings whose questions outrun the consensus. They would argue that reception is invoked to ratify decisions they never made; their absence is what lets the councils' consensus appear unanimous.
% DISAPPEARANCE_RATIONALE: The canon, the creed, and the liturgy are held together by this authority structure. If it vanished overnight, the churches would reorganize around other interpretive authorities - individual reading, a single magisterial see, or national churches - the sacramental order would be reconstituted, and centuries of doctrinal settlement would become available to competing readings. The faithful, the clergy, and the autocephalous bodies would all have to renegotiate how Scripture is interpreted.
% FOUNDING_PROBLEM: How scattered churches could agree on what Scripture teaches without a single sovereign: the fourth- and fifth-century disputes over the Trinity and the person of Christ that councils were convened to settle, and the need to transmit an apostolic faith across generations, languages, and empires.
% FOUNDING_PROBLEM_CORROBORATION: Church historians outside the episcopal college attest the disputes the councils addressed and the political as well as theological stakes of their settlements; dissenting theologians and secular historians attest that part of the apparatus now functions as boundary maintenance; the bishops attest that the founding problem remains live. No single seat's testimony is sufficient - the corroboration is the disagreement among them.
narrative_ontology:disappearance_verdict(biblical_authority__conciliar_reading, world_rearranges).
narrative_ontology:founding_problem_status(biblical_authority__conciliar_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(biblical_authority__conciliar_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(biblical_authority__conciliar_reading, 'none', 1).
narrative_ontology:epsilon_provenance(biblical_authority__conciliar_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(biblical_authority__conciliar_reading_tests).
:- end_tests(biblical_authority__conciliar_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed as tangled_rope because the structure has both a genuine coordination function (a common canon, creed, and liturgy held across self-governing churches) and asymmetric extraction (interpretive authority concentrated in the episcopal college and the sacramental priesthood, with the costs of slow adaptation pushed onto those without seats). The claim and the metrics are authored independently: extractiveness 0.42 (moderate - episcopal, not papal, scale), suppression 0.36 (canonical discipline, communion restrictions, deposition - real but not coercive in the modern period), theater 0.34 (creedal repetition and synodal reaffirmation are partly performative), accessibility collapse 0.55 (exit is available but identity-laden), resistance 0.38 (dissenters, reformers, and secular critics). Suppression is a raw structural property and is not scaled by scope; extractiveness is the quantity the engine scales by directionality and scope. The measurement series share one time grid (325, 600, 900, 1200, 1500, 1800, 2025) so no metric's end-state is substituted into an earlier point: extractiveness peaks in the established-church centuries and flattens in modernity; theater rises as dogmatic questions settle and synodal activity becomes reaffirmation; suppression requirement rises with imperial enforcement and declines with disestablishment and secularization.
 *
 * PERSPECTIVAL GAP:
 *   From the episcopal seat the structure is the church's living continuity - the mechanism by which the Spirit's guidance is discerned in common; from the dissenting theologian's seat the same structure is a slow filter that disciplines those who ask unanswered questions; from the lay seat it is at once the source of the sacraments and a government they do not elect; from the excluded seat it is a consensus invoked as universal while a whole sex was absent from its formation. The engine computes these divergences from role, power, and exit options rather than from the claim.
 *
 * DIRECTIONALITY LOGIC:
 *   episcopal_collegiality sits near the beneficiary end: it holds the agenda-setting office and collects the deference the tradition commands, though individual bishops are constrained by the consensus they administer, so its d is low but not zero. autocephalous_churches sit near symmetric: they hold jurisdiction and a veto (benefit) while bearing the costs of fragmentation and mutual non-recognition. The sacramental priesthood is a beneficiary of the sacramental economy but a constrained worker dependent on episcopal faculties. The lay faithful are dual - they bear doctrinal discipline without a seat (target side) and receive liturgy and community (beneficiary side), so their d sits toward the middle, weighted to the target side by powerlessness. Dissenting theologians are the clearest targets: excluded from consensus formation while disciplined by it. Women bear the discipline without any office, and their exit is identity-locked rather than merely constrained.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two errors: reading the conciliar structure as pure coordination because its creed and liturgy are genuinely shared, and reading it as pure extraction because its offices are clerical. Tangled rope keeps both: the coordination is real (one canon held across fragmented churches) and the extraction is real (interpretive authority concentrated in a college, adaptation costs pushed onto the unseated). The R5 interview is contested rather than dead: the founding problem - agreement on Scripture's meaning - remains live for new questions while the great dogmatic settlements are stable, so the mismatch consumer sees no dead-plus-world-rearranges capture flag. The piton reading is rejected because the function has not atrophied into theater: councils still adjudicate, and the sacramental and creedal coordination is operative, not merely performed.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_structure,
    'This constraint is one reading of the biblical_authority kernel (conciliar_reading). What would the sibling readings change structurally, and where is the disagreement located?',
    'Compare the compiled structural data of the sibling readings: sola_scriptura_reading relocates interpretive authority to the individual or congregational reader and to Scripture''s self-sufficiency, which lowers clerical extraction but raises fragmentation into competing private readings; tradition_scripture_reading concentrates interpretive authority in a magisterium, which raises extraction at a single see while lowering fragmentation. The disagreement is located at the authority seat (who interprets) and therefore at the beneficiary set (episcopal college vs. individual reader vs. magisterial office).',
    'If the interpretive seat is modeled differently, the beneficiary set and the extractiveness change; the three readings are structurally distinct constraints over one kernel, not one constraint with a measurement parameter.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_committer_structure, conceptual, 'Committer structure: conciliar_reading of the biblical_authority kernel; siblings relocate the interpretive seat.').

omega_variable(
    authority_locus_council_event_or_reception,
    'Does authority reside in the conciliar event itself (the bishops'' decree) or in the reception of the whole church (consensus ecclesiae)?',
    'Examine councils that were later repudiated or received unevenly across communions: if authority tracks reception, the beneficiary is the whole faithful; if it tracks the event, the beneficiary is the episcopal college.',
    'If reception constitutes authority, extractiveness falls because the laity hold an implicit veto and the beneficiary seat widens; if the event constitutes it, the episcopal college''s extraction is higher.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authority_locus_council_event_or_reception, conceptual, 'Whether conciliar authority is the decree or its reception.').

omega_variable(
    sacramental_mystery_coordination_or_gatekeeping,
    'Is the sacramental mediation of the priesthood a genuine coordination service (grace conveyed in a community''s worship) or extraction (clerical control of access to the sacred)?',
    'Compare traditions with different degrees of sacramental mediation and examine whether the rite''s efficacy is attributed to the office or to the assembly''s prayer.',
    'If genuine coordination, part of the measured extraction is the price of the coordination; if gatekeeping, the extraction is asymmetric and the case for a higher d at the priesthood seat strengthens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sacramental_mystery_coordination_or_gatekeeping, conceptual, 'Whether sacramental mediation coordinates worship or gates the sacred.').

omega_variable(
    fragmentation_disciplines_or_multiplies_extraction,
    'Does autocephalous fragmentation discipline extraction (exit and competition among hierarchies) or multiply it (each hierarchy governs its own flock without an internal competitor)?',
    'Compare jurisdiction-level measures of clerical authority across autocephalous churches, and observe the behavior of the faithful where migration between churches is practical.',
    'Determines whether the fragmentation term raises or lowers effective extraction for the payer seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(fragmentation_disciplines_or_multiplies_extraction, empirical, 'Whether fragmentation disciplines or multiplies extraction.').

omega_variable(
    imperial_establishment_share_of_extraction,
    'How much of the historical extraction was the conciliar apparatus itself, and how much was the coercive power of the state that convened and enforced councils?',
    'Compare periods of establishment and disestablishment, and the conduct of churches without state power.',
    'If most extraction was state-backed, the conciliar apparatus''s intrinsic extractiveness is lower than the historical record suggests and the modern values should be read as the apparatus''s own measure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(imperial_establishment_share_of_extraction, empirical, 'The state''s share of the historical extraction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(biblical_authority__conciliar_reading, 325, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bibl_tr_t325, biblical_authority__conciliar_reading, theater_ratio, 325, 0.1).
narrative_ontology:measurement(bibl_tr_t600, biblical_authority__conciliar_reading, theater_ratio, 600, 0.16).
narrative_ontology:measurement(bibl_tr_t900, biblical_authority__conciliar_reading, theater_ratio, 900, 0.22).
narrative_ontology:measurement(bibl_tr_t1200, biblical_authority__conciliar_reading, theater_ratio, 1200, 0.26).
narrative_ontology:measurement(bibl_tr_t1500, biblical_authority__conciliar_reading, theater_ratio, 1500, 0.3).
narrative_ontology:measurement(bibl_tr_t1800, biblical_authority__conciliar_reading, theater_ratio, 1800, 0.32).
narrative_ontology:measurement(bibl_tr_t2025, biblical_authority__conciliar_reading, theater_ratio, 2025, 0.34).

% Extraction over time
narrative_ontology:measurement(bibl_be_t325, biblical_authority__conciliar_reading, base_extractiveness, 325, 0.32).
narrative_ontology:measurement(bibl_be_t600, biblical_authority__conciliar_reading, base_extractiveness, 600, 0.39).
narrative_ontology:measurement(bibl_be_t900, biblical_authority__conciliar_reading, base_extractiveness, 900, 0.44).
narrative_ontology:measurement(bibl_be_t1200, biblical_authority__conciliar_reading, base_extractiveness, 1200, 0.47).
narrative_ontology:measurement(bibl_be_t1500, biblical_authority__conciliar_reading, base_extractiveness, 1500, 0.45).
narrative_ontology:measurement(bibl_be_t1800, biblical_authority__conciliar_reading, base_extractiveness, 1800, 0.42).
narrative_ontology:measurement(bibl_be_t2025, biblical_authority__conciliar_reading, base_extractiveness, 2025, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(bibl_su_t325, biblical_authority__conciliar_reading, suppression_requirement, 325, 0.32).
narrative_ontology:measurement(bibl_su_t600, biblical_authority__conciliar_reading, suppression_requirement, 600, 0.46).
narrative_ontology:measurement(bibl_su_t900, biblical_authority__conciliar_reading, suppression_requirement, 900, 0.5).
narrative_ontology:measurement(bibl_su_t1200, biblical_authority__conciliar_reading, suppression_requirement, 1200, 0.48).
narrative_ontology:measurement(bibl_su_t1500, biblical_authority__conciliar_reading, suppression_requirement, 1500, 0.44).
narrative_ontology:measurement(bibl_su_t1800, biblical_authority__conciliar_reading, suppression_requirement, 1800, 0.4).
narrative_ontology:measurement(bibl_su_t2025, biblical_authority__conciliar_reading, suppression_requirement, 2025, 0.36).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(biblical_authority__conciliar_reading, identity_coordination).
narrative_ontology:affects_constraint(biblical_authority__conciliar_reading, sola_scriptura_reading).
narrative_ontology:affects_constraint(biblical_authority__conciliar_reading, tradition_scripture_reading).

% DUAL FORMULATION NOTE:
% Member of the biblical_authority constraint family. The readings share one kernel text but seat interpretive authority differently - the conciliar reading seats the episcopal college and the received consensus - so each is a structurally distinct constraint with its own extractiveness, beneficiary set, and victim set, linked as a family rather than modeled as one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

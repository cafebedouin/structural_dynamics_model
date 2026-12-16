% ============================================================================
% CONSTRAINT STORY: vatican_ii_doctrinal_authority__continuity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_vatican_ii_doctrinal_authority__continuity_reading, []).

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
 *   constraint_id: vatican_ii_doctrinal_authority__continuity_reading
 *   human_readable: Hermeneutic of Continuity: Vatican II as Organic Development of Doctrine
 *   domain: ecclesiology/institutional_history/hermeneutics
 *
 * SUMMARY:
 *   The Second Vatican Council issued authoritative teaching that looked new:
 *   religious liberty, ecumenism, a vernacular liturgy, the Church as the
 *   People of God, and a positive account of non-Catholic Christians. The
 *   continuity reading holds that none of this reversed prior doctrine:
 *   apparent novelties are explications of what was already implicit, the
 *   ambiguities in the texts are prudential adaptations rather than doctrinal
 *   shifts, and the post-conciliar disorder that followed is an error of
 *   implementation rather than the Council's intent. The reading was made the
 *   magisterial position in Benedict XVI's 2005 address to the Curia, which
 *   named the 'hermeneutic of reform in continuity', and is instantiated in
 *   the 2007 widening and 2021 narrowing of access to the older rite, and in
 *   the doctrinal apparatus surrounding the Council's reception. It is one
 *   reading of the kernel vatican_ii_doctrinal_authority; the sibling
 *   readings are the rupture-progressive and rupture-traditionalist readings,
 *   with a composite overdetermination reading in the wider family.
 *
 * KEY AGENTS:
 *   - papal_magisterium: Primary administrator (institutional/constrained) - issues the interpretive frame and can reverse its application
 *   - roman_curia: Primary administrator (institutional/constrained) - adjudicates what counts as continuity
 *   - diocesan_episcopate: Beneficiary and constrained party (organized/constrained) - gains teaching role, loses interpretive control
 *   - continuity_theologians: Beneficiary (moderate/mobile) - academic standing rests on the settlement
 *   - conciliar_reform_theologians: Primary target (moderate/constrained) - disciplined for reading the Council as a break
 *   - old_rite_faithful: Primary target (powerless/constrained) - liturgical life replaced, partly restored, restricted again
 *   - traditionalist_communities: Target with partial benefit (organized/identity_locked) - regularized in part, restricted in part
 *   - catholic_women: Excluded (powerless/constrained) - no doctrinal office, ordination closed on continuity grounds
 *   - church_historians: Analytical observer (analytical/analytical) - evidence constrains all parties and settles none
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(vatican_ii_doctrinal_authority__continuity_reading, 0.58).
domain_priors:suppression_score(vatican_ii_doctrinal_authority__continuity_reading, 0.62).
domain_priors:theater_ratio(vatican_ii_doctrinal_authority__continuity_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(vatican_ii_doctrinal_authority__continuity_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(vatican_ii_doctrinal_authority__continuity_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(vatican_ii_doctrinal_authority__continuity_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(vatican_ii_doctrinal_authority__continuity_reading, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(vatican_ii_doctrinal_authority__continuity_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(vatican_ii_doctrinal_authority__continuity_reading, tangled_rope).
narrative_ontology:human_readable(vatican_ii_doctrinal_authority__continuity_reading, "Hermeneutic of Continuity: Vatican II as Organic Development of Doctrine").
narrative_ontology:topic_domain(vatican_ii_doctrinal_authority__continuity_reading, "ecclesiology/institutional_history/hermeneutics").

domain_priors:requires_active_enforcement(vatican_ii_doctrinal_authority__continuity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(vatican_ii_doctrinal_authority__continuity_reading, 'dc8fd4e6-f294-4a0d-b838-b34ef7c75ea8').
narrative_ontology:cs_kernel_codification('dc8fd4e6-f294-4a0d-b838-b34ef7c75ea8', fixed_text).
narrative_ontology:cs_authority_grounding('dc8fd4e6-f294-4a0d-b838-b34ef7c75ea8', lineage).
narrative_ontology:cs_interpretation_layer_present('dc8fd4e6-f294-4a0d-b838-b34ef7c75ea8').
narrative_ontology:cs_reading_relation('dc8fd4e6-f294-4a0d-b838-b34ef7c75ea8', vatican_ii_doctrinal_authority__rupture_progressive_reading, influences).
narrative_ontology:cs_reading_relation('dc8fd4e6-f294-4a0d-b838-b34ef7c75ea8', vatican_ii_doctrinal_authority__rupture_traditionalist_reading, forecloses).
narrative_ontology:cs_reading_relation('dc8fd4e6-f294-4a0d-b838-b34ef7c75ea8', vatican_ii_doctrinal_authority__composite_overdetermination_reading, coexists_with).
narrative_ontology:cs_axiom('dc8fd4e6-f294-4a0d-b838-b34ef7c75ea8', foundational, conciliar_novelties_are_explications_of_implicit_prior_teaching).
narrative_ontology:cs_axiom_status(conciliar_novelties_are_explications_of_implicit_prior_teaching, holdable).
narrative_ontology:cs_axiom_grounding('dc8fd4e6-f294-4a0d-b838-b34ef7c75ea8', conciliar_novelties_are_explications_of_implicit_prior_teaching, theological).
narrative_ontology:cs_axiom('dc8fd4e6-f294-4a0d-b838-b34ef7c75ea8', secondary, post_conciliar_excesses_are_implementation_errors_not_conciliar_intent).
narrative_ontology:cs_axiom_status(post_conciliar_excesses_are_implementation_errors_not_conciliar_intent, holdable).
narrative_ontology:cs_axiom_grounding('dc8fd4e6-f294-4a0d-b838-b34ef7c75ea8', post_conciliar_excesses_are_implementation_errors_not_conciliar_intent, empirically_contingent).
narrative_ontology:cs_reference_frame('dc8fd4e6-f294-4a0d-b838-b34ef7c75ea8', apostolic_deposit_organically_developing).
narrative_ontology:cs_drift_state('dc8fd4e6-f294-4a0d-b838-b34ef7c75ea8', post_conciliar_reception, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('dc8fd4e6-f294-4a0d-b838-b34ef7c75ea8', '').
narrative_ontology:cs_kernel_id(vatican_ii_doctrinal_authority__continuity_reading, vatican_ii_doctrinal_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(vatican_ii_doctrinal_authority__continuity_reading, roman_curia).
narrative_ontology:constraint_beneficiary(vatican_ii_doctrinal_authority__continuity_reading, diocesan_episcopate).
narrative_ontology:constraint_beneficiary(vatican_ii_doctrinal_authority__continuity_reading, continuity_theologians).
narrative_ontology:constraint_victim(vatican_ii_doctrinal_authority__continuity_reading, conciliar_reform_theologians).
narrative_ontology:constraint_victim(vatican_ii_doctrinal_authority__continuity_reading, old_rite_faithful).
narrative_ontology:constraint_victim(vatican_ii_doctrinal_authority__continuity_reading, traditionalist_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(vatican_ii_doctrinal_authority__continuity_reading, traditionalist_communities).
narrative_ontology:constraint_victim(vatican_ii_doctrinal_authority__continuity_reading, diocesan_episcopate).
narrative_ontology:constraint_vindicates(vatican_ii_doctrinal_authority__continuity_reading, development_of_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds supreme teaching and governing authority and must say something about the Council in every pontificate. Issues the documents that set the interpretive frame: the 2005 address to the Curia naming the 'hermeneutic of reform in continuity', the 2007 motu proprio widening the old rite, the 2021 motu proprio narrowing it again. A pope can reverse his predecessor's application without reversing the doctrine, and cannot decline the question.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__continuity_reading, papal_magisterium, agenda_setter,
    institutional, generational, constrained, global).

% Staffs the offices that review doctrinal writing, approve catechisms and translations, and issue the clarifications deciding which post-conciliar readings are admissible. Its jurisdiction, appointments and budget rest on the settlement that the Council is continuous with what preceded it; if that settlement failed, its authority to adjudicate would be the first thing contested. Officials move between offices, but the institution has no exit from the role of interpreter.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__continuity_reading, roman_curia, agenda_setter,
    institutional, generational, constrained, global).

% Gains from the Council a strengthened teaching role, a collegial self-description, and liturgical presidency; loses day-to-day control over the terms in which the Council is interpreted, which are settled in Rome. Bishops preach continuity, administer the reformed liturgy, and are answerable to the curia for how they do either. A bishop who wants a different reading can be moved, but not usually quickly.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__continuity_reading, diocesan_episcopate, beneficiary,
    organized, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(vatican_ii_doctrinal_authority__continuity_reading, diocesan_episcopate, payer).

% Works in seminaries and faculties arguing that the conciliar texts extend prior teaching: that 'subsistit in' qualifies rather than replaces the older identification, that religious liberty matures earlier tolerance doctrine, that the liturgical reform re-presents one rite. They publish with little interference, are consulted by the offices, and hold chairs; their standing depends on the settlement holding.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__continuity_reading, continuity_theologians, beneficiary,
    moderate, biographical, mobile, global).

% Read the Council as a genuine break and expected reform to continue past the texts. Some were investigated, some lost teaching licenses (KÃ¼ng 1979, Curran 1986), some saw books notified or condemned (Sobrino 2007). Their position inside the institution depends on whether they argue in continuity terms; those who do not are moved out of teaching posts or silenced, and a few leave.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__continuity_reading, conciliar_reform_theologians, payer,
    moderate, biographical, constrained, global).

% Attended the pre-1970 Mass as their ordinary liturgical life, saw it replaced within a few years, and were told the change was a reform of one and the same rite. They travel to find it; after 2007 they could request it more easily, after 2021 they could not. Some have money and lawyers; none has a doctrinal office.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__continuity_reading, old_rite_faithful, payer,
    powerless, generational, constrained, regional).

% Clerical societies and the Society of Saint Pius X, formed around the conviction that the Council broke with tradition. Declared irregular, their bishops excommunicated in 1988; several societies were then erected canonically and given the old rite, and the Society received limited jurisdiction for confessions and marriages in 2015-16. In 2021 the 2007 permissions were removed. Their identity is bound to the pre-conciliar rites, so accepting the continuity settlement costs them what they formed around, and rejecting it costs them canonical standing.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__continuity_reading, traditionalist_communities, payer,
    organized, generational, identity_locked, global).
narrative_ontology:stakeholder_secondary_role(vatican_ii_doctrinal_authority__continuity_reading, traditionalist_communities, beneficiary).

% Hold no doctrinal office, cannot be ordained, and are not consulted when the continuity of the tradition is adjudicated, though they are the majority of those attending the liturgies at issue. The ordination question was declared definitively settled in 1994 on continuity grounds, which is the same apparatus this constraint runs on. Exit would mean leaving the practice, not merely the office.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__continuity_reading, catholic_women, excluded,
    powerless, generational, constrained, global).

% Works from the archives of the conciliar commissions, the Consilium that produced the liturgical books, and curial correspondence. They can compare what the texts said with what the commissions did, and what the commissions did with what the offices approved, without having to settle whether the result is development or rupture. Their work is the main external check on the rival readings' factual claims.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__continuity_reading, church_historians, observer,
    analytical, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(vatican_ii_doctrinal_authority__continuity_reading, roman_curia).
narrative_ontology:fixing_cost_class(vatican_ii_doctrinal_authority__continuity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared criterion by which a global communion can distinguish legitimate development from corruption, so that a common faith can be transmitted across centuries and cultures while remaining recognizably the same faith, and so that the Council's authority and the Church's claim to teach an unchanging deposit do not have to be traded against each other.
% TRANSFER_FUNCTION: Moves interpretive authority, and the legitimacy it confers, from the wider body of the faithful, from theologians and from local churches into the magisterial offices that adjudicate continuity; and moves the costs of that adjudication onto the wings that read the Council as a rupture in either direction, through teaching licenses, canonical standing, and access to the older liturgy.
% ABSENT_VOICES: Catholic women, who hold no doctrinal office and cannot be ordained, and whose reception of the post-conciliar liturgy is not consulted when development is adjudicated; the ordinary lay faithful, whose sense of the faith is invoked by every party but who are never seated at the interpretive table; and the Eastern Orthodox and Protestant observers, who were heard at the Council but are not seated in its post-conciliar interpretation.
% DISAPPEARANCE_RATIONALE: If the continuity settlement vanished overnight, the interpretive monopoly of the Roman offices would lose its central justification, the traditionalist communities regularized under it would lose their legal footing, seminaries and liturgical formation programs organized around it would reorganize, and the Church would polarize quickly into 'spirit of the Council' and traditionalist blocs each claiming the Council's true meaning. The rearrangement is institutional, not merely doctrinal.
% FOUNDING_PROBLEM: The Council enacted authoritative changes whose authority could not be denied but whose novelty could not be reconciled with the Church's claim to teach an unchanging deposit: how can a Church that claims to teach the same faith now teach what appears to be new, without either repudiating the Council or conceding that doctrine changes?
% FOUNDING_PROBLEM_CORROBORATION: The magisterium attests the problem is live by continuing to address it (2005 address, 2007 motu proprio, 2021 motu proprio and its accompanying rescript). Outside the beneficiary set, both rupture wings attest it is live while disputing the solution: traditionalist theologians argue the continuity apparatus is a retrospective construction, and historians of the Council argue the texts genuinely departed from the pre-conciliar settlement. Church historians who take no side attest that the 'hermeneutic of continuity' formulation dates to 2005, forty years after the Council closed, which is itself evidence that the settlement was formulated after the fact.
narrative_ontology:disappearance_verdict(vatican_ii_doctrinal_authority__continuity_reading, world_rearranges).
narrative_ontology:founding_problem_status(vatican_ii_doctrinal_authority__continuity_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(vatican_ii_doctrinal_authority__continuity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(vatican_ii_doctrinal_authority__continuity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(vatican_ii_doctrinal_authority__continuity_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(vatican_ii_doctrinal_authority__continuity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(vatican_ii_doctrinal_authority__continuity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(vatican_ii_doctrinal_authority__continuity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate rather than low (0.58 at the end of the interval) because the continuity settlement does not merely describe the Council; it allocates who may interpret it. Suppression is slightly higher (0.62) because the settlement is backed by real jurisdiction: the 1979 revocation of KÃ¼ng's teaching license, the 1986 withdrawal of Curran's canonical license, the 2007 notification on Sobrino, the 1988 excommunication of the SSPX bishops, and the 2021 restrictions on the older Mass are all exercises of the same apparatus applied to opposite wings. Theater is substantial (0.48) and peaks between 2005 and 2021, when the formula was most often proclaimed while the practice it described diverged most visibly from it. Accessibility collapse is low (0.38): rival readings remain fully available and are held by millions. Resistance is correspondingly high (0.62). The claim is tangled rope rather than rope because the settlement genuinely coordinates, providing a criterion without which a global communion cannot tell development from corruption, and genuinely extracts, concentrating interpretive authority and disciplining both wings. The measurement series run on a single shared time grid so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the papal and curial seats the settlement is a service: it protects the deposit and keeps a communion of over a billion from splitting. From the disciplined theologians' seats the same structure is a licensing regime in which the criterion of continuity is applied by the party that benefits from the answer. From the old-rite faithful it is a promise made and withdrawn: the 1988 concession, the 2007 motu proprio and the 2021 reversal were all acts of the same authority. The engine computes each seat's classification from the authored structural data; the divergence is the object of measurement, not an error to be averaged away.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the seats whose standing or jurisdiction depends on the settlement holding: the papal magisterium, whose authority to adjudicate is the settlement's keystone; the Roman curia, which administers it; the diocesan episcopate, which gains teaching and liturgical office from the Council while losing interpretive control to Rome; and the continuity theologians, whose chairs rest on it. Targets are the seats whose commitments it disciplines: conciliar reform theologians, moved out of teaching posts for reading the Council as a break; the old-rite faithful, whose ordinary liturgical life was replaced within five years of the Council's close; and traditionalist communities, regularized in part and restricted in part. Catholic women are excluded rather than targeted: the apparatus that closed the ordination question in 1994 is the same apparatus, but they are not in the room. Church historians sit analytically. Gain is attributed to the curia rather than the papacy because the office that administers interpretation, and whose jurisdiction the settlement underwrites, is the curial apparatus; the two seats are not identical, which is why 2007 and 2021 could both issue from the same office.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is live, so this is not a mandatrophic constraint: the question of how an authoritative Council can teach novelty without repudiating its own claim to an unchanging deposit has not gone away, and every pontificate since 1965 has had to answer it in some form. What has drifted is the balance between the settlement's coordinating and legitimating functions. The coordinating function, a shared criterion for doctrinal development, is real and remains load-bearing. The legitimating function has grown: the formula is repeated more often than the criterion is actually applied, which is what the rising theater ratio measures. The distinction matters for classification. If the coordinating function were fully atrophied the constraint would be performance maintained by inertia. It is not: the disputes of 2021 onward show both wings still fighting over what the settlement permits, which is what a working constraint looks like.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    doctrinal_vs_practical_epsilon_split,
    'Is the extraction of this settlement genuinely low on doctrinal change and high on liturgical and pastoral practice, as the continuity reading''s expected structural delta asserts?',
    'Independent historical comparison of the conciliar texts against pre-conciliar manuals, and of the post-conciliar liturgical books against the 1962 books, performed by historians who are not parties to the adjudication.',
    'If doctrinal change is as substantial as the liturgical change, the reading''s central claim fails and the constraint collapses toward the rupture readings; if the liturgical change is itself explicable as doctrinal continuity, the extraction attributed to practice falls and the constraint moves toward rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(doctrinal_vs_practical_epsilon_split, empirical, 'Whether the doctrinal/practice extraction split is real.').

omega_variable(
    development_rupture_criterion,
    'By what non-circular criterion is an organic development distinguished from a rupture in doctrine?',
    'A formal criterion of development applied blind to specific contested cases such as the religious liberty declaration and the statement on non-Christian religions, with the adjudicators not knowing which case is which.',
    'If no criterion can be applied without already assuming the answer, the continuity claim is unfalsifiable and its low doctrinal extraction cannot be distinguished from a legitimating formula.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(development_rupture_criterion, conceptual, 'Whether continuity is a measurable claim or a hermeneutic that cannot fail.').

omega_variable(
    implementation_error_attribution,
    'Were the post-conciliar changes in practice caused by the Council''s texts or by their implementation, as this reading''s second axiom asserts?',
    'Archival study of the conciliar commissions, the Consilium that produced the liturgical books, and curial approvals between 1965 and 1975, comparing what the texts authorized with what was promulgated.',
    'If the texts authorized the changes, the implementation-error axiom fails and the constraint is better described as legitimating a real rupture; if the changes were made by bodies acting beyond the texts, the axiom holds and the extraction is attributable to implementation rather than to the Council.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(implementation_error_attribution, empirical, 'Whether the rupture, if any, is in the texts or in their execution.').

omega_variable(
    sibling_reading_disagreement_locus,
    'Where is the disagreement among the readings of this kernel actually located?',
    'Structural comparison across the four readings: the progressive reading locates discontinuity in the Council''s authorization for further change; the traditionalist reading locates it in the documents'' ambiguity; the composite reading locates it in the packaging of several distinct changes as one reform; this reading locates it only in reception and implementation.',
    'If the readings disagree about different structural elements rather than about one fact, the kernel supports several non-competing constraints rather than one contested classification, and each reading''s extractiveness must be assessed against its own referent.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_reading_disagreement_locus, conceptual, 'Committer-axis omega: what the sibling readings would change structurally.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(vatican_ii_doctrinal_authority__continuity_reading, 1965, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vati_tr_t1965, vatican_ii_doctrinal_authority__continuity_reading, theater_ratio, 1965, 0.2).
narrative_ontology:measurement(vati_tr_t1970, vatican_ii_doctrinal_authority__continuity_reading, theater_ratio, 1970, 0.26).
narrative_ontology:measurement(vati_tr_t1976, vatican_ii_doctrinal_authority__continuity_reading, theater_ratio, 1976, 0.32).
narrative_ontology:measurement(vati_tr_t1988, vatican_ii_doctrinal_authority__continuity_reading, theater_ratio, 1988, 0.38).
narrative_ontology:measurement(vati_tr_t2005, vatican_ii_doctrinal_authority__continuity_reading, theater_ratio, 2005, 0.5).
narrative_ontology:measurement(vati_tr_t2007, vatican_ii_doctrinal_authority__continuity_reading, theater_ratio, 2007, 0.52).
narrative_ontology:measurement(vati_tr_t2021, vatican_ii_doctrinal_authority__continuity_reading, theater_ratio, 2021, 0.55).
narrative_ontology:measurement(vati_tr_t2025, vatican_ii_doctrinal_authority__continuity_reading, theater_ratio, 2025, 0.48).

% Extraction over time
narrative_ontology:measurement(vati_be_t1965, vatican_ii_doctrinal_authority__continuity_reading, base_extractiveness, 1965, 0.35).
narrative_ontology:measurement(vati_be_t1970, vatican_ii_doctrinal_authority__continuity_reading, base_extractiveness, 1970, 0.42).
narrative_ontology:measurement(vati_be_t1976, vatican_ii_doctrinal_authority__continuity_reading, base_extractiveness, 1976, 0.48).
narrative_ontology:measurement(vati_be_t1988, vatican_ii_doctrinal_authority__continuity_reading, base_extractiveness, 1988, 0.55).
narrative_ontology:measurement(vati_be_t2005, vatican_ii_doctrinal_authority__continuity_reading, base_extractiveness, 2005, 0.58).
narrative_ontology:measurement(vati_be_t2007, vatican_ii_doctrinal_authority__continuity_reading, base_extractiveness, 2007, 0.56).
narrative_ontology:measurement(vati_be_t2021, vatican_ii_doctrinal_authority__continuity_reading, base_extractiveness, 2021, 0.62).
narrative_ontology:measurement(vati_be_t2025, vatican_ii_doctrinal_authority__continuity_reading, base_extractiveness, 2025, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(vati_su_t1965, vatican_ii_doctrinal_authority__continuity_reading, suppression_requirement, 1965, 0.25).
narrative_ontology:measurement(vati_su_t1970, vatican_ii_doctrinal_authority__continuity_reading, suppression_requirement, 1970, 0.35).
narrative_ontology:measurement(vati_su_t1976, vatican_ii_doctrinal_authority__continuity_reading, suppression_requirement, 1976, 0.45).
narrative_ontology:measurement(vati_su_t1988, vatican_ii_doctrinal_authority__continuity_reading, suppression_requirement, 1988, 0.55).
narrative_ontology:measurement(vati_su_t2005, vatican_ii_doctrinal_authority__continuity_reading, suppression_requirement, 2005, 0.58).
narrative_ontology:measurement(vati_su_t2007, vatican_ii_doctrinal_authority__continuity_reading, suppression_requirement, 2007, 0.5).
narrative_ontology:measurement(vati_su_t2021, vatican_ii_doctrinal_authority__continuity_reading, suppression_requirement, 2021, 0.68).
narrative_ontology:measurement(vati_su_t2025, vatican_ii_doctrinal_authority__continuity_reading, suppression_requirement, 2025, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(vatican_ii_doctrinal_authority__continuity_reading, identity_coordination).
narrative_ontology:affects_constraint(vatican_ii_doctrinal_authority__continuity_reading, vatican_ii_doctrinal_authority__rupture_progressive_reading).
narrative_ontology:affects_constraint(vatican_ii_doctrinal_authority__continuity_reading, vatican_ii_doctrinal_authority__rupture_traditionalist_reading).
narrative_ontology:affects_constraint(vatican_ii_doctrinal_authority__continuity_reading, vatican_ii_doctrinal_authority__composite_overdetermination_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the kernel vatican_ii_doctrinal_authority, decomposed because the single label 'what Vatican II did' covers structurally distinct claims with different extraction profiles. This reading (continuity) attributes low extraction to doctrinal change and high extraction to practice and implementation; the traditionalist reading attributes high extraction to the doctrinal settlement itself; the progressive reading attributes high extraction to the settlement's restriction of further reform; the composite reading attributes the extraction to the bundling of several changes as one. Each is a separate constraint with its own beneficiaries, victims and metrics, not one constraint viewed from several angles.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: biblical_authority__tradition_scripture_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_biblical_authority__tradition_scripture_reading, []).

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
 *   constraint_id: biblical_authority__tradition_scripture_reading
 *   human_readable: Magisterial Guardianship of the Deposit of Faith (Scripture Read Through Tradition)
 *   domain: theology/religion
 *
 * SUMMARY:
 *   The magisterial reading of the biblical_authority kernel holds that
 *   Scripture cannot be authoritatively interpreted apart from the tradition
 *   that carries it, and that the magisterium -- the pope and the bishops in
 *   communion with him -- is the divinely assisted guardian of the deposit of
 *   faith. On this reading the canon is not a self-interpreting document but
 *   a trust deposited with a living office: the text is normative, and its
 *   normative sense is the church's sense. The constraint is claimed as a
 *   tangled rope. It performs a real coordination function -- one text, one
 *   reading, one liturgy across a global community -- and it also transfers
 *   interpretive authority, together with the status and material support
 *   that follow it, to a clerical hierarchy, while lay interpretive agency is
 *   subordinated. This story is one reading of the kernel: epsilon is
 *   assessed for the standing magisterial arrangement under contest, not for
 *   the arrangement the reading itself would prefer.
 *
 * KEY AGENTS:
 *   - magisterial_hierarchy: primary beneficiary and agenda-setter (institutional/mobile) -- administers the interpretive office and collects deference
 *   - magisterial_theologians: beneficiary (organized/constrained) -- licensed interpreters whose standing depends on the office
 *   - parish_clergy: dual-positioned (moderate/constrained) -- mediate the arrangement locally while being supervised themselves
 *   - lay_faithful: primary target (powerless/constrained) -- bear the interpretive and sacramental costs
 *   - unlicensed_lay_exegetes: target (moderate/identity_locked) -- trained but unauthorized, bound by vocational identity
 *   - lay_women: excluded seat (powerless/constrained) -- barred from the ordained teaching office
 *   - sola_scriptura_communities: excluded interlocutor (organized/mobile) -- hold the sibling reading and are not bound
 *   - historical_critical_exegetes: analytical observer (organized/analytical) -- describe without bearing or collecting
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(biblical_authority__tradition_scripture_reading, 0.68).
domain_priors:suppression_score(biblical_authority__tradition_scripture_reading, 0.52).
domain_priors:theater_ratio(biblical_authority__tradition_scripture_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(biblical_authority__tradition_scripture_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(biblical_authority__tradition_scripture_reading, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(biblical_authority__tradition_scripture_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(biblical_authority__tradition_scripture_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(biblical_authority__tradition_scripture_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(biblical_authority__tradition_scripture_reading, tangled_rope).
narrative_ontology:human_readable(biblical_authority__tradition_scripture_reading, "Magisterial Guardianship of the Deposit of Faith (Scripture Read Through Tradition)").
narrative_ontology:topic_domain(biblical_authority__tradition_scripture_reading, "theology/religion").

domain_priors:requires_active_enforcement(biblical_authority__tradition_scripture_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(biblical_authority__tradition_scripture_reading, '0cf6cb5f-323e-4ca6-85d4-51d2129106f3').
narrative_ontology:cs_kernel_codification('0cf6cb5f-323e-4ca6-85d4-51d2129106f3', fixed_text).
narrative_ontology:cs_authority_grounding('0cf6cb5f-323e-4ca6-85d4-51d2129106f3', lineage).
narrative_ontology:cs_interpretation_layer_present('0cf6cb5f-323e-4ca6-85d4-51d2129106f3').
narrative_ontology:cs_reading_relation('0cf6cb5f-323e-4ca6-85d4-51d2129106f3', biblical_authority__sola_scriptura_reading, forecloses).
narrative_ontology:cs_reading_relation('0cf6cb5f-323e-4ca6-85d4-51d2129106f3', biblical_authority__conciliar_reading, influences).
narrative_ontology:cs_axiom('0cf6cb5f-323e-4ca6-85d4-51d2129106f3', foundational, scripture_requires_tradition_for_interpretation).
narrative_ontology:cs_axiom_status(scripture_requires_tradition_for_interpretation, holdable).
narrative_ontology:cs_axiom_grounding('0cf6cb5f-323e-4ca6-85d4-51d2129106f3', scripture_requires_tradition_for_interpretation, theological).
narrative_ontology:cs_axiom('0cf6cb5f-323e-4ca6-85d4-51d2129106f3', foundational, magisterium_is_authoritative_guardian_of_deposit).
narrative_ontology:cs_axiom_status(magisterium_is_authoritative_guardian_of_deposit, holdable).
narrative_ontology:cs_axiom_grounding('0cf6cb5f-323e-4ca6-85d4-51d2129106f3', magisterium_is_authoritative_guardian_of_deposit, theological).
narrative_ontology:cs_axiom('0cf6cb5f-323e-4ca6-85d4-51d2129106f3', secondary, lay_reading_subordinate_to_ecclesial_judgment).
narrative_ontology:cs_axiom_status(lay_reading_subordinate_to_ecclesial_judgment, holdable).
narrative_ontology:cs_axiom_grounding('0cf6cb5f-323e-4ca6-85d4-51d2129106f3', lay_reading_subordinate_to_ecclesial_judgment, conventional).
narrative_ontology:cs_reference_frame('0cf6cb5f-323e-4ca6-85d4-51d2129106f3', apostolic_magisterium_as_interpreter).
narrative_ontology:cs_drift_state('0cf6cb5f-323e-4ca6-85d4-51d2129106f3', contemporary_post_conciliar, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('0cf6cb5f-323e-4ca6-85d4-51d2129106f3', '').
narrative_ontology:cs_kernel_id(biblical_authority__tradition_scripture_reading, biblical_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(biblical_authority__tradition_scripture_reading, magisterial_hierarchy).
narrative_ontology:constraint_beneficiary(biblical_authority__tradition_scripture_reading, magisterial_theologians).
narrative_ontology:constraint_victim(biblical_authority__tradition_scripture_reading, lay_faithful).
narrative_ontology:constraint_victim(biblical_authority__tradition_scripture_reading, unlicensed_lay_exegetes).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(biblical_authority__tradition_scripture_reading, parish_clergy).
narrative_ontology:constraint_victim(biblical_authority__tradition_scripture_reading, parish_clergy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The pope, the curial offices, and the bishops in communion with him. It approves translations, issues doctrinal notes and responsa, grants and withdraws the canonical mission that lets a theologian teach, writes the catechism, and licenses preachers; its judgment is treated as the church's own reading of the text. It can change the terms of the arrangement by decree and bears none of the interpretive costs it distributes; the office's standing, revenues, and institutional weight depend on the arrangement continuing.
narrative_ontology:constraint_stakeholder(biblical_authority__tradition_scripture_reading, magisterial_hierarchy, agenda_setter,
    institutional, civilizational, mobile, global).
narrative_ontology:stakeholder_secondary_role(biblical_authority__tradition_scripture_reading, magisterial_hierarchy, beneficiary).

% Professors, consultors, and members of doctrinal commissions holding a canonical mission. They occupy the only licensed chairs and the only seats on the commissions that draft the vocabulary of official teaching. They collect the guild's monopoly on authoritative exegesis, but the monopoly is paid for in conformity: a negative judgment ends a career, and the mandate that opens the chair is the same instrument that closes it.
narrative_ontology:constraint_stakeholder(biblical_authority__tradition_scripture_reading, magisterial_theologians, beneficiary,
    organized, biographical, constrained, global).

% Priests and deacons who preach approved homilies, administer the sacraments, and are the daily face of the arrangement for the laity. They receive the deference and sacramental authority the structure distributes, but they are themselves supervised, reassigned, and disciplined by their bishops, and they carry the obedience, celibacy, and mobility obligations attached to the office.
narrative_ontology:constraint_stakeholder(biblical_authority__tradition_scripture_reading, parish_clergy, payer,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(biblical_authority__tradition_scripture_reading, parish_clergy, beneficiary).

% The baptized who meet Scripture in approved translations, through the lectionary, the homily, and the catechism. Their own reading carries no authoritative standing; public dissent can cost communion, and the sacraments they understand as the means of grace are dispensed by the office. Leaving is possible, but it costs family, community, and the means of grace as they understand them.
narrative_ontology:constraint_stakeholder(biblical_authority__tradition_scripture_reading, lay_faithful, payer,
    powerless, biographical, constrained, global).

% Lay theologians, catechists, and Bible-study leaders with the training but not the mandate. They may teach only under clerical supervision, cannot receive the mandate that would make their reading official, and see their questions routed to commissions they do not sit on. Their education gives them everything except standing, and their faith is often constituted through the same tradition that refuses them a voice in it.
narrative_ontology:constraint_stakeholder(biblical_authority__tradition_scripture_reading, unlicensed_lay_exegetes, payer,
    moderate, biographical, identity_locked, global).

% Baptized women who receive the same text but cannot occupy the ordained teaching office that authorizes interpretation. Their exclusion is structural rather than incidental: their theological work enters the record mainly through religious orders, catechesis, and academic posts, and their objections are heard in the church's forums without being able to become magisterial judgment.
narrative_ontology:constraint_stakeholder(biblical_authority__tradition_scripture_reading, lay_women, excluded,
    powerless, biographical, constrained, global).

% Communions holding the sibling reading, that Scripture is sufficient and self-interpreting. The magisterium's judgments do not bind them, but they are the live interlocutor against which the office defines itself, and they read the same text without the office. They are excluded from the authoritative conversation while remaining its reference point.
narrative_ontology:constraint_stakeholder(biblical_authority__tradition_scripture_reading, sola_scriptura_communities, excluded,
    organized, generational, mobile, global).

% Academic biblical scholars, inside and outside the churches, who reconstruct the text's composition, transmission, and history. Their findings often contradict magisterial readings; the office must answer them, but they cannot adjudicate doctrine. They can describe the arrangement without bearing its costs or capturing its gains.
narrative_ontology:constraint_stakeholder(biblical_authority__tradition_scripture_reading, historical_critical_exegetes, observer,
    organized, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(biblical_authority__tradition_scripture_reading, magisterial_hierarchy).
narrative_ontology:fixing_cost_class(biblical_authority__tradition_scripture_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: A single normative text plus a single adjudicating authority lets a global community with many languages and literacies act as one body: one lectionary, one creed, one sacramental practice, without renegotiating the meaning of the text in every congregation. The office also fixes who bears the cost of disagreement.
% TRANSFER_FUNCTION: Moves interpretive authority from readers to the clerical office, and with it deference, obedience, and material support; the laity's labor, donations, and sacramental dependence flow upward as the price of authorized access to the text and to grace.
% ABSENT_VOICES: Lay interpreters without mandate, women barred from the teaching office, the sola-scriptura communities outside the communion, and the scholars whose findings are disciplined rather than answered. They are not absent from the world, only from the room where interpretation is adjudicated: some are inside the church as catechists and teachers, some in the academy, some in other communions.
% DISAPPEARANCE_RATIONALE: If the magisterial office vanished overnight, Catholic liturgy, catechesis, and sacramental practice would reorganize around some other adjudicator (councils, synods, local bishops, or the individual reader): translations and homilies would multiply readings, the sacramental system would be contested, and the institutional resources now supporting the office would be redirected. The physical world would not notice; the ecclesial world would have to be rebuilt.
% FOUNDING_PROBLEM: In the first centuries a shared but contested text generated rival readings (Marcionite, Gnostic, Arian) that split communities; a canon, a rule of faith, and an episcopal teaching office were assembled to fix a normative reading so that the community could worship and teach as one body.
% FOUNDING_PROBLEM_CORROBORATION: Patristic and secular historians of Christianity corroborate the founding problem from outside the beneficiary set: the formation of the canon and the episcopate is documented as a response to interpretive conflict (Irenaeus' appeal to episcopal succession; the fourth-century creedal settlements). Protestant and secular scholars corroborate the problem while disputing the solution's necessity, citing post-Reformation fragmentation as evidence both ways. The hierarchy itself attests that the problem remains live, which by the R3 rule is not independent corroboration.
narrative_ontology:disappearance_verdict(biblical_authority__tradition_scripture_reading, world_rearranges).
narrative_ontology:founding_problem_status(biblical_authority__tradition_scripture_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(biblical_authority__tradition_scripture_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(biblical_authority__tradition_scripture_reading, 'none', 1).
narrative_ontology:epsilon_provenance(biblical_authority__tradition_scripture_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(biblical_authority__tradition_scripture_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(biblical_authority__tradition_scripture_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(biblical_authority__tradition_scripture_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.68: the office controls authorized translations, the mandate to teach, sacramental access, and the vocabulary of doctrine, and the gains concentrate in the hierarchy and the licensed theological guild. Suppression 0.52: formal coercion has declined since the council, but canonical penalties, the withholding of the mandate, and sacramental consequences remain, so suppression is structural without being an enforcement ratchet. Theater ratio 0.30: the guardianship function is genuine -- the office does adjudicate and its judgments do settle disputes -- but a growing share of curial activity is boundary maintenance and procedural performance. Accessibility collapse 0.50: alternatives (leave, join another communion, read privately) are visible but costly. Resistance 0.55: Protestant communities, dissenting theologians, secular criticism, and lay movements all push back. Coordination type is declared as identity_coordination -- boundary maintenance of a community's membership and reading -- with the awareness that identity narratives are a common cover for extraction; the metrics here are authored independently of that framing. The temporal series runs on one shared grid of seven epochal points (t=0 the Tridentine settlement, t=30 the anti-modernist consolidation, t=40 the conciliar opening, t=60 the present); suppression_requirement is authored because this story tracks enforcement capacity across that arc, not only extraction.
 *
 * PERSPECTIVAL GAP:
 *   From the hierarchy's seat the arrangement is stewardship of a gift: the office carries the burden of adjudication and is answerable for it. From the licensed theologian's seat it is a guild monopoly that pays in standing and charges in conformity. From the lay seat it is a gate on both the text and the sacraments -- the same words are available, but the authority to say what they mean is not. From the observer's seat it is an institution that solved a real problem and then kept the returns of the solution. The engine computes these divergences from power and exit; this prose does not pre-adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The magisterial hierarchy is the declared beneficiary and agenda-setter with mobile exit -- it can alter the terms by decree -- so its d sits near the beneficiary end. The licensed theologians are beneficiaries with constrained exit: subsidized, but not free. The parish clergy are genuinely dual: they collect the deference and sacramental authority the structure distributes while paying obedience, mobility, and celibacy costs under supervision, so their d sits near the symmetric middle. The lay faithful are targets with constrained exit, so their d sits near the full-target end. The unlicensed exegetes are targets whose vocational identity is fused with the tradition that denies them standing (identity_locked), which pushes d higher than their education and social capital alone would. No directionality override is authored: the derivation from beneficiary/victim declarations plus exit options already distinguishes these positions, and overrides are keyed by power atom, which would smear across seats that share one.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the founding problem -- interpretive fragmentation -- is still live. The hierarchy answers yes and points to the fragmentation of the sola-scriptura world; critics answer that the office now persists because of institutional interest rather than a live problem. The declared status is contested, and the metrics describe a functioning rather than an inert constraint: the office still adjudicates, so this is not a piton, and the theater ratio, though rising, has not reached the level at which the arrangement would be mostly performance. Two errors are to be avoided. Calling the coordination function pure extraction gets the counterfactual wrong: without an adjudicator the community does not become free, it becomes a market in readings in which the best-resourced interpreter wins. Calling the extraction pure coordination gets the distribution wrong: the office's judgments are not costless to those who receive them, and the gains are not diffuse.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is authoritative interpretation located within the biblical_authority kernel: in the magisterial office (this reading), in the text and the reader''s perspicuity (sola_scriptura_reading), or in conciliar consensus and reception (conciliar_reading)?',
    'Treat the three readings as a constraint family and compare their structural data: the seat holding final adjudication differs, and so do the beneficiary and victim sets.',
    'If the office is not structurally necessary, the extraction measured here is separable from the coordination function; if it is necessary, part of the extraction is the price of coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'One reading of the biblical_authority kernel; the disagreement is located at the adjudicating seat.').

omega_variable(
    sibling_reading_structural_delta,
    'What structural facts would change if a sibling reading were instantiated instead of this one?',
    'Instantiate sola_scriptura_reading and conciliar_reading as separate constraints and compare: the sola reading predicts low clerical extraction with high doctrinal fragmentation and the lay reader as beneficiary; the conciliar reading predicts moderate extraction with authority in reception rather than office.',
    'The delta is read at the beneficiary seat (hierarchy vs. individual reader vs. conciliar body) and at the victim seat (lay interpretive agency), which is what makes the family a natural experiment rather than three opinions.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'Committer structure: what the sibling readings would change.').

omega_variable(
    authority_grounding_framing,
    'Is the magisterium''s authority grounded in lineage (apostolic succession transmitting the deposit) or in extraction (the institutional benefit of preventing kernel revision)?',
    'Examine whether magisterial judgments track the deposit''s content or the institution''s interests when the two diverge: developments and reversals on usury, slavery, religious liberty, and biblical criticism are the natural test cases.',
    'A lineage grounding supports a commitment-system reading with a legitimate interpretive layer; an extraction grounding supports a capture reading in which drift denial is itself the source of authority.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authority_grounding_framing, conceptual, 'CS-framing under-determination: lineage vs. extraction as the authority''s ground.').

omega_variable(
    tradition_as_source_or_mode,
    'Is tradition a second deposit alongside Scripture, or the church''s mode of reading the one deposit?',
    'Historical and theological analysis of the Tridentine decree and of Dei Verbum, plus case studies of doctrines claimed to be scripturally grounded under magisterial reading.',
    'If tradition is only the mode of reading, the constraint''s extraction rests entirely on the office; if it is a distinct source, the office guards something genuinely additional and the coordination function is larger.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(tradition_as_source_or_mode, conceptual, 'Two-source vs. material-sufficiency accounts of tradition.').

omega_variable(
    internalized_vs_structural_suppression,
    'Is lay interpretive suppression structural (canonical rules, censures, the mandate) or internalized (the faithful do not seek to interpret because formation has taught them to defer)?',
    'Observe what happens where structural barriers relax: if lay Scripture reading and independent interpretation stay low after the council''s encouragement and the vernacular turn, the suppression is partly internalized.',
    'If internalized, effective suppression is higher than the structural measure suggests, and exit from the institution would not by itself restore interpretive agency.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(internalized_vs_structural_suppression, empirical, 'Structural vs. internalized suppression of lay interpretation.').

omega_variable(
    coordination_extraction_boundary,
    'Is a single adjudicating office necessary to prevent doctrinal fragmentation, or is the fragmentation risk the cover story for an office that mainly collects deference?',
    'Comparative analysis across communions with different adjudication structures (magisterial, conciliar, congregational, none), measuring doctrinal fragmentation against participation and interpretive agency.',
    'If the functions are separable, most of the measured extraction is rent; if inseparable, part of it is the coordination cost.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_boundary, empirical, 'Whether the coordination and extraction components are structurally separable.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(biblical_authority__tradition_scripture_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bibl_tr_t0, biblical_authority__tradition_scripture_reading, theater_ratio, 0, 0.16).
narrative_ontology:measurement(bibl_tr_t10, biblical_authority__tradition_scripture_reading, theater_ratio, 10, 0.2).
narrative_ontology:measurement(bibl_tr_t20, biblical_authority__tradition_scripture_reading, theater_ratio, 20, 0.24).
narrative_ontology:measurement(bibl_tr_t30, biblical_authority__tradition_scripture_reading, theater_ratio, 30, 0.3).
narrative_ontology:measurement(bibl_tr_t40, biblical_authority__tradition_scripture_reading, theater_ratio, 40, 0.22).
narrative_ontology:measurement(bibl_tr_t50, biblical_authority__tradition_scripture_reading, theater_ratio, 50, 0.27).
narrative_ontology:measurement(bibl_tr_t60, biblical_authority__tradition_scripture_reading, theater_ratio, 60, 0.3).

% Extraction over time
narrative_ontology:measurement(bibl_be_t0, biblical_authority__tradition_scripture_reading, base_extractiveness, 0, 0.62).
narrative_ontology:measurement(bibl_be_t10, biblical_authority__tradition_scripture_reading, base_extractiveness, 10, 0.66).
narrative_ontology:measurement(bibl_be_t20, biblical_authority__tradition_scripture_reading, base_extractiveness, 20, 0.7).
narrative_ontology:measurement(bibl_be_t30, biblical_authority__tradition_scripture_reading, base_extractiveness, 30, 0.72).
narrative_ontology:measurement(bibl_be_t40, biblical_authority__tradition_scripture_reading, base_extractiveness, 40, 0.62).
narrative_ontology:measurement(bibl_be_t50, biblical_authority__tradition_scripture_reading, base_extractiveness, 50, 0.65).
narrative_ontology:measurement(bibl_be_t60, biblical_authority__tradition_scripture_reading, base_extractiveness, 60, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(bibl_su_t0, biblical_authority__tradition_scripture_reading, suppression_requirement, 0, 0.58).
narrative_ontology:measurement(bibl_su_t10, biblical_authority__tradition_scripture_reading, suppression_requirement, 10, 0.68).
narrative_ontology:measurement(bibl_su_t20, biblical_authority__tradition_scripture_reading, suppression_requirement, 20, 0.74).
narrative_ontology:measurement(bibl_su_t30, biblical_authority__tradition_scripture_reading, suppression_requirement, 30, 0.76).
narrative_ontology:measurement(bibl_su_t40, biblical_authority__tradition_scripture_reading, suppression_requirement, 40, 0.44).
narrative_ontology:measurement(bibl_su_t50, biblical_authority__tradition_scripture_reading, suppression_requirement, 50, 0.5).
narrative_ontology:measurement(bibl_su_t60, biblical_authority__tradition_scripture_reading, suppression_requirement, 60, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(biblical_authority__tradition_scripture_reading, identity_coordination).
narrative_ontology:affects_constraint(biblical_authority__tradition_scripture_reading, biblical_authority__sola_scriptura_reading).
narrative_ontology:affects_constraint(biblical_authority__tradition_scripture_reading, biblical_authority__conciliar_reading).

% DUAL FORMULATION NOTE:
% Constraint family: biblical_authority decomposes into three readings (tradition_scripture, sola_scriptura, conciliar). Each locates the kernel's adjudicating seat differently and carries a different epsilon; they are separate stories linked here, not one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

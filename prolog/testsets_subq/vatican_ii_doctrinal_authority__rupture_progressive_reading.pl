% ============================================================================
% CONSTRAINT STORY: vatican_ii_doctrinal_authority__rupture_progressive_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_vatican_ii_doctrinal_authority__rupture_progressive_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: vatican_ii_doctrinal_authority__rupture_progressive_reading
 *   human_readable: Vatican II Doctrinal Authority (Rupture-Progressive Reading): the Spirit of the Council as an Ongoing Reform Mandate
 *   domain: religion/ecclesiology-hermeneutics
 *
 * SUMMARY:
 *   Vatican II (1962-1965) is a kernel: a single persisting commitment - the
 *   Council's doctrinal authority - that different parties read differently,
 *   each reading instantiating a different constraint. This story
 *   instantiates the rupture-progressive reading: the Council was a necessary
 *   break with the pre-conciliar settlement, its textual ambiguities are
 *   intentional openings for further development, and its 'spirit' authorizes
 *   ongoing reform beyond the letter. The expected structural delta is a high
 *   epsilon on doctrinal change: the reading treats Dignitatis Humanae's
 *   affirmation of religious liberty as a reversal of the Syllabus of Errors
 *   rather than an explication of prior teaching, and it treats
 *   post-conciliar implementation as the authentic realization of conciliar
 *   intent. The reading is not the whole Church's view: the magisterium has
 *   oscillated between it and the continuity reading, and traditionalists
 *   read the same ambiguities as errors enabling heterodoxy. The constraint
 *   is authored as tangled rope - it does genuine coordination work (a global
 *   institution updating its teaching without dissolving) while distributing
 *   interpretive authority asymmetrically to those who claim to speak for the
 *   spirit.
 *
 * KEY AGENTS:
 *   - the_roman_magisterium: institutional custodian (institutional/constrained) - administers the Council's authority and has moved between readings
 *   - progressive_theologians_and_periti: primary beneficiary (moderate/identity_locked) - authored and continue to interpret the reading
 *   - post_conciliar_reform_apparatus: institutional beneficiary (organized/constrained) - staffs the reformed institutions
 *   - traditionalist_clergy_and_faithful: primary payer (organized/constrained) - bears the settlement's costs
 *   - ordinary_lay_catholics: mixed seat (powerless/constrained) - receives the liturgy, carries the disruption
 *   - extension_movements: mixed seat (moderate/constrained) - claims the spirit further and is disciplined
 *   - lapsed_catholics: excluded seat (powerless/mobile) - departed, cited but not consulted
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(vatican_ii_doctrinal_authority__rupture_progressive_reading, 0.62).
domain_priors:suppression_score(vatican_ii_doctrinal_authority__rupture_progressive_reading, 0.55).
domain_priors:theater_ratio(vatican_ii_doctrinal_authority__rupture_progressive_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(vatican_ii_doctrinal_authority__rupture_progressive_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(vatican_ii_doctrinal_authority__rupture_progressive_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(vatican_ii_doctrinal_authority__rupture_progressive_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(vatican_ii_doctrinal_authority__rupture_progressive_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(vatican_ii_doctrinal_authority__rupture_progressive_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(vatican_ii_doctrinal_authority__rupture_progressive_reading, tangled_rope).
narrative_ontology:human_readable(vatican_ii_doctrinal_authority__rupture_progressive_reading, "Vatican II Doctrinal Authority (Rupture-Progressive Reading): the Spirit of the Council as an Ongoing Reform Mandate").
narrative_ontology:topic_domain(vatican_ii_doctrinal_authority__rupture_progressive_reading, "religion/ecclesiology-hermeneutics").

domain_priors:requires_active_enforcement(vatican_ii_doctrinal_authority__rupture_progressive_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(vatican_ii_doctrinal_authority__rupture_progressive_reading, '0b52e103-6e69-4ff2-93ec-a8c6027eb757').
narrative_ontology:cs_kernel_codification('0b52e103-6e69-4ff2-93ec-a8c6027eb757', fixed_text).
narrative_ontology:cs_authority_grounding('0b52e103-6e69-4ff2-93ec-a8c6027eb757', lineage).
narrative_ontology:cs_interpretation_layer_present('0b52e103-6e69-4ff2-93ec-a8c6027eb757').
narrative_ontology:cs_reading_relation('0b52e103-6e69-4ff2-93ec-a8c6027eb757', vatican_ii_doctrinal_authority__continuity_reading, forecloses).
narrative_ontology:cs_reading_relation('0b52e103-6e69-4ff2-93ec-a8c6027eb757', vatican_ii_doctrinal_authority__rupture_traditionalist_reading, coexists_with).
narrative_ontology:cs_axiom('0b52e103-6e69-4ff2-93ec-a8c6027eb757', foundational, spirit_of_council_authorizes_reform_beyond_text).
narrative_ontology:cs_axiom_status(spirit_of_council_authorizes_reform_beyond_text, holdable).
narrative_ontology:cs_axiom_grounding('0b52e103-6e69-4ff2-93ec-a8c6027eb757', spirit_of_council_authorizes_reform_beyond_text, theological).
narrative_ontology:cs_axiom('0b52e103-6e69-4ff2-93ec-a8c6027eb757', foundational, conciliar_ambiguities_are_intentional_openings).
narrative_ontology:cs_axiom_status(conciliar_ambiguities_are_intentional_openings, holdable).
narrative_ontology:cs_axiom_grounding('0b52e103-6e69-4ff2-93ec-a8c6027eb757', conciliar_ambiguities_are_intentional_openings, empirically_contingent).
narrative_ontology:cs_axiom('0b52e103-6e69-4ff2-93ec-a8c6027eb757', secondary, post_conciliar_implementation_realizes_conciliar_intent).
narrative_ontology:cs_axiom_status(post_conciliar_implementation_realizes_conciliar_intent, holdable).
narrative_ontology:cs_axiom_grounding('0b52e103-6e69-4ff2-93ec-a8c6027eb757', post_conciliar_implementation_realizes_conciliar_intent, conventional).
narrative_ontology:cs_reference_frame('0b52e103-6e69-4ff2-93ec-a8c6027eb757', conciliar_spirit_as_ongoing_mandate).
narrative_ontology:cs_drift_state('0b52e103-6e69-4ff2-93ec-a8c6027eb757', post_conciliar_magisterial_consolidation, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('0b52e103-6e69-4ff2-93ec-a8c6027eb757', '').
narrative_ontology:cs_kernel_id(vatican_ii_doctrinal_authority__rupture_progressive_reading, vatican_ii_doctrinal_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(vatican_ii_doctrinal_authority__rupture_progressive_reading, progressive_theologians_and_periti).
narrative_ontology:constraint_beneficiary(vatican_ii_doctrinal_authority__rupture_progressive_reading, post_conciliar_reform_apparatus).
narrative_ontology:constraint_beneficiary(vatican_ii_doctrinal_authority__rupture_progressive_reading, ordinary_lay_catholics).
narrative_ontology:constraint_beneficiary(vatican_ii_doctrinal_authority__rupture_progressive_reading, extension_movements).
narrative_ontology:constraint_victim(vatican_ii_doctrinal_authority__rupture_progressive_reading, traditionalist_clergy_and_faithful).
narrative_ontology:constraint_victim(vatican_ii_doctrinal_authority__rupture_progressive_reading, ordinary_lay_catholics).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(vatican_ii_doctrinal_authority__rupture_progressive_reading, extension_movements).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the Council's authority: it approves or restrains interpretations, appoints bishops, and controls the liturgical books. Since 1965 it has moved between readings of the Council - implementing the reforms, then insisting on continuity (the 1985 Synod, the 2005 address on hermeneutics), then reopening parts of the progressive reading (synodality, the 2021 restrictions on the old rite). It cannot repudiate the Council without undermining its own authority, and it cannot let every claimant of the spirit speak for it.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__rupture_progressive_reading, the_roman_magisterium, agenda_setter,
    institutional, civilizational, constrained, global).

% Drafted much of the conciliar text and its post-conciliar interpretation. They hold that the ambiguities are deliberate openings and that the spirit authorizes further reform. They gain teaching posts, influence in seminaries, and intellectual authority; they bear discipline when the magisterium closes a question (KÃ¼ng's mandate revoked in 1979, liberation theology investigated). Their professional and personal identity is fused with the reading; leaving it would mean leaving the Church or the field.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__rupture_progressive_reading, progressive_theologians_and_periti, beneficiary,
    moderate, biographical, identity_locked, global).

% Staffs the reformed institutions - national episcopal conferences, liturgical commissions, seminaries, religious congregations. It implements the reading in practice and draws resources and legitimacy from the settlement; its authority depends on the Council being read as a mandate for reform rather than a settlement to be conserved.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__rupture_progressive_reading, post_conciliar_reform_apparatus, beneficiary,
    organized, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(vatican_ii_doctrinal_authority__rupture_progressive_reading, post_conciliar_reform_apparatus, agenda_setter).

% Bear the settlement's costs: the old rite restricted or suppressed, their theology stigmatized, their institutions disciplined (Lefebvre's 1988 excommunication, the SSPX's irregular status). They remain attached to the same Church and the same Council's authority while rejecting its reading; leaving would mean abandoning the Church they hold to be the true one.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__rupture_progressive_reading, traditionalist_clergy_and_faithful, payer,
    organized, generational, constrained, global).

% Received the vernacular liturgy and the new ecclesiology without any deliberative role, and carry the disruption: catechetical collapse, unfamiliar practice, declining participation, contradictory teachings. Their exit is biographical - they can lapse or leave, but Catholic identity is woven into family and life cycle. Many stayed, many left, many drifted.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__rupture_progressive_reading, ordinary_lay_catholics, payer,
    powerless, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(vatican_ii_doctrinal_authority__rupture_progressive_reading, ordinary_lay_catholics, beneficiary).

% Claim the same spirit for reforms the Council did not treat - economic justice, women's ordination, sexual ethics. They benefit from the opening and pay for its limits: the magisterium disciplines them when the extension exceeds what it will authorize (CDF notifications, Ordinatio Sacerdotalis in 1994). They remain in the Church, arguing that its own principle applies to them.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__rupture_progressive_reading, extension_movements, beneficiary,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(vatican_ii_doctrinal_authority__rupture_progressive_reading, extension_movements, payer).

% Left or drifted away during the post-conciliar decades. Every party cites them and none consults them: traditionalists read their departure as the fruit of the rupture, progressives as the fruit of pre-conciliar rigidity, the magisterium as a failure of reception. They are absent from the conversation about what the Council meant, though their departure is among its largest effects.
narrative_ontology:constraint_stakeholder(vatican_ii_doctrinal_authority__rupture_progressive_reading, lapsed_catholics, excluded,
    powerless, biographical, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(vatican_ii_doctrinal_authority__rupture_progressive_reading, post_conciliar_reform_apparatus).
narrative_ontology:fixing_cost_class(vatican_ii_doctrinal_authority__rupture_progressive_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared warrant for a global institution to update its teaching and practice: it converts the Council's authority into a usable mandate for reform (liturgy, ecumenism, religious liberty, collegiality), so that changes can be made without each one requiring a new revelation or a fresh council.
% TRANSFER_FUNCTION: Moves interpretive authority from the fixed conciliar text - and from the pre-conciliar custodians who read it literally - to the post-conciliar interpreters of its spirit. With that authority flow institutional resources: seminary curricula, liturgical offices, religious-order governance, episcopal appointments, and theological careers.
% ABSENT_VOICES: The ordinary faithful, who had no deliberative role in the reforms and were never consulted; traditionalist Catholics, whose reading is treated as outside the Council's horizon (the SSPX bishops were excommunicated in 1988); and women, who were auditors at most and whose further claims on the spirit (ordination) were closed by the magisterium. Each would argue that the 'spirit' is an unfalsifiable warrant held by those who claim to interpret it.
% DISAPPEARANCE_RATIONALE: The post-conciliar settlement (vernacular liturgy, religious liberty, ecumenical engagement, collegial practice) is maintained by this reading's authority. If it vanished overnight, those reforms would lose their warrant and be reopened at the root: the magisterium could reassert the pre-conciliar settlement, the traditionalist reading would gain, and the progressive theological and episcopal apparatus would lose its legitimacy. The institutional arrangements built on the reading (conferences, reformed liturgies, religious orders) would have to be renegotiated.
% FOUNDING_PROBLEM: The pre-conciliar Church's defensive settlement against modernity (the Syllabus of Errors, the anti-modernist oath, the condemnation of democratic and liberal principles) had made Catholic teaching appear to reject religious liberty, historical scholarship, and non-Catholic dialogue; the Council was convened to address the Church's relation to the modern world and to renew its internal life.
% FOUNDING_PROBLEM_CORROBORATION: Progressive theologians and the post-conciliar reform apparatus attest the problem is still live (hence ongoing reform). From outside the beneficiary set: the magisterial continuity reading (the 1985 Synod's report, Pope Benedict XVI's 2005 'hermeneutic of continuity' address) attests the problem was substantially solved by the Council's own texts; traditionalist sources (the SSPX) attest it was a false problem and that the Council created a new one. No party outside the dispute adjudicates it.
narrative_ontology:disappearance_verdict(vatican_ii_doctrinal_authority__rupture_progressive_reading, world_rearranges).
narrative_ontology:founding_problem_status(vatican_ii_doctrinal_authority__rupture_progressive_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(vatican_ii_doctrinal_authority__rupture_progressive_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(vatican_ii_doctrinal_authority__rupture_progressive_reading, 'none', 1).
narrative_ontology:epsilon_provenance(vatican_ii_doctrinal_authority__rupture_progressive_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(vatican_ii_doctrinal_authority__rupture_progressive_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(vatican_ii_doctrinal_authority__rupture_progressive_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(vatican_ii_doctrinal_authority__rupture_progressive_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as descriptive facts about the reading's operation, independent of the claimed type. Extractive 0.62: the reading's authority does coordinate, but it transfers interpretive power from a checkable text to self-identifying interpreters and imposes a settlement on dissenting Catholics. Suppression 0.55: enforcement is real but soft - no inquisition, yet faculties removed (KÃ¼ng 1979), religious orders reformed, traditionalist bishops excommunicated (1988), the old rite restricted (1969-1984, re-tightened 2021), and Ordinatio Sacerdotalis (1994) closing the spirit's extension. Theater ratio 0.40: the 'spirit' is invoked ritually in nearly every dispute, but the reforms enacted were real, so the performative share is substantial without being dominant. Accessibility collapse 0.42: alternatives never collapsed - the traditionalist reading remained institutionally available (SSPX, FSSP, Ecclesia Dei communities, Summorum Pontificum 2007) and the continuity reading is the magisterium's own. Resistance 0.60: sustained from traditionalists, from the post-conciliar magisterium itself, and from lay attachment to the old rite. The measurement series is on one shared grid - every tracked metric is authored at every examined time point - and traces enforcement hardening to 1995, relaxation to 2015, and re-tightening to 2025.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the magisterium's position the reading is a delegated interpretation it can bound and has bound; from the progressive theologians' position it is the Council's own mandate and their identity is fused with it; from the traditionalists' position it is an unfalsifiable license that dispossessed them; from the ordinary laity's position it is a liturgy and catechesis received without consent; from the extension movements' position it is a principle the Church applies to everyone but them. The engine computes per-seat classifications from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the beneficiary end: progressive theologians and periti (d low - they collect interpretive authority), the post-conciliar reform apparatus (d low - it collects institutional resources), and the ordinary laity (mixed: real liturgical benefits against real disruption). Victims sit near the target end: traditionalist clergy and faithful (d high - they bear the settlement's costs), with the laity also carrying victim facts and the extension movements mixed (beneficiaries of the opening, targets of its limits). One override is authored: the Roman magisterium is neither beneficiary nor target but custodian - bound by the Council it administers - so the institutional fallback is overridden to d = 0.5. Without the override the derivation would treat an institutional actor as either a pure collector or a pure payer, when its structural position is symmetric.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two misreadings. Against 'pure rope': the reading's warrant is unfalsifiable in the hands of its claimants, and its costs fall asymmetrically on identifiable groups - a coordination story alone would hide that. Against 'pure snare': the reforms addressed real problems (religious liberty, ecumenism, liturgical participation) and the coordination function is not merely cover. Tangled rope holds both facts. The R5 interview records founding_problem_status = contested, which with disappearance_verdict = world_rearranges raises no capture flag: the parties dispute whether the pre-conciliar problem is dead, and the arrangement would genuinely rearrange the world if removed. If the founding problem is in fact dead, the reading persists as a license rather than a solution - that is the omega left open, not a verdict authored here.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between the sibling readings of the Vatican II doctrinal authority kernel located?',
    'Comparative structural analysis of the readings: this file instantiates the rupture_progressive_reading; continuity_reading and rupture_traditionalist_reading differ on whether the conciliar novelties are explications of prior teaching, a necessary break, or a betrayal enabled by ambiguous texts.',
    'If the continuity reading''s premise were correct, this reading''s foundational axiom would be false and the epsilon on doctrinal change would drop substantially; if the traditionalist reading were correct, the ambiguities would be errors rather than intentional openings.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-axis location of the Vatican II reading dispute.').

omega_variable(
    spirit_constraint_versus_license,
    'Does the ''spirit of the Council'' constrain interpretation - a discernible direction in the documents - or does it merely license whichever reform its claimant favors?',
    'Track which claimed reforms the magisterium accepted as conciliar (religious liberty, collegiality, ecumenism) versus rejected as beyond the Council (women''s ordination, contraception after Humanae Vitae). A constraining spirit should yield a pattern independent of the claimants'' preferences.',
    'If the spirit is a license rather than a constraint, the arrangement is closer to pure extraction under a coordination cover story than to a tangled rope; if it constrains, the coordination function is genuine.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(spirit_constraint_versus_license, conceptual, 'Whether the ''spirit of the Council'' is a constraint or a license.').

omega_variable(
    ambiguity_intentionality,
    'Were the conciliar ambiguities (religious freedom, collegiality, the nature of the Church) deliberate openings for development or negotiated compromises now interpreted as openings?',
    'Archival study of the conciliar acta, the relatio of the drafts, and the votes on the explanatory notes (for example the 1964 nota praevia on collegiality) to determine what the Council fathers understood themselves to be establishing.',
    'If the ambiguities were compromises rather than openings, the reading''s axiom of intentional ambiguity is empirically false and the reading becomes more extractive; if deliberate, the reading''s warrant is textual, not merely hermeneutic.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ambiguity_intentionality, empirical, 'Whether conciliar ambiguity was intentional.').

omega_variable(
    religious_freedom_reversal_or_development,
    'Is Dignitatis Humanae a reversal of the Syllabus of Errors or a development consistent with the prior teaching''s distinction between the ideal and the tolerated?',
    'Textual comparison of the Syllabus''s condemned propositions with Dignitatis Humanae''s affirmative theses, plus the historical record of the Church''s post-conciliar diplomacy and the magisterium''s own later readings.',
    'A confirmed reversal raises the doctrinal-change epsilon and supports the rupture reading; a confirmed development lowers it and supports the continuity reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(religious_freedom_reversal_or_development, empirical, 'Whether religious freedom reversed or developed prior teaching.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(vatican_ii_doctrinal_authority__rupture_progressive_reading, 1965, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vati_tr_t1965, vatican_ii_doctrinal_authority__rupture_progressive_reading, theater_ratio, 1965, 0.12).
narrative_ontology:measurement(vati_tr_t1975, vatican_ii_doctrinal_authority__rupture_progressive_reading, theater_ratio, 1975, 0.18).
narrative_ontology:measurement(vati_tr_t1985, vatican_ii_doctrinal_authority__rupture_progressive_reading, theater_ratio, 1985, 0.25).
narrative_ontology:measurement(vati_tr_t1995, vatican_ii_doctrinal_authority__rupture_progressive_reading, theater_ratio, 1995, 0.31).
narrative_ontology:measurement(vati_tr_t2005, vatican_ii_doctrinal_authority__rupture_progressive_reading, theater_ratio, 2005, 0.36).
narrative_ontology:measurement(vati_tr_t2015, vatican_ii_doctrinal_authority__rupture_progressive_reading, theater_ratio, 2015, 0.39).
narrative_ontology:measurement(vati_tr_t2025, vatican_ii_doctrinal_authority__rupture_progressive_reading, theater_ratio, 2025, 0.4).

% Extraction over time
narrative_ontology:measurement(vati_be_t1965, vatican_ii_doctrinal_authority__rupture_progressive_reading, base_extractiveness, 1965, 0.42).
narrative_ontology:measurement(vati_be_t1975, vatican_ii_doctrinal_authority__rupture_progressive_reading, base_extractiveness, 1975, 0.5).
narrative_ontology:measurement(vati_be_t1985, vatican_ii_doctrinal_authority__rupture_progressive_reading, base_extractiveness, 1985, 0.55).
narrative_ontology:measurement(vati_be_t1995, vatican_ii_doctrinal_authority__rupture_progressive_reading, base_extractiveness, 1995, 0.58).
narrative_ontology:measurement(vati_be_t2005, vatican_ii_doctrinal_authority__rupture_progressive_reading, base_extractiveness, 2005, 0.6).
narrative_ontology:measurement(vati_be_t2015, vatican_ii_doctrinal_authority__rupture_progressive_reading, base_extractiveness, 2015, 0.61).
narrative_ontology:measurement(vati_be_t2025, vatican_ii_doctrinal_authority__rupture_progressive_reading, base_extractiveness, 2025, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(vati_su_t1965, vatican_ii_doctrinal_authority__rupture_progressive_reading, suppression_requirement, 1965, 0.25).
narrative_ontology:measurement(vati_su_t1975, vatican_ii_doctrinal_authority__rupture_progressive_reading, suppression_requirement, 1975, 0.45).
narrative_ontology:measurement(vati_su_t1985, vatican_ii_doctrinal_authority__rupture_progressive_reading, suppression_requirement, 1985, 0.55).
narrative_ontology:measurement(vati_su_t1995, vatican_ii_doctrinal_authority__rupture_progressive_reading, suppression_requirement, 1995, 0.6).
narrative_ontology:measurement(vati_su_t2005, vatican_ii_doctrinal_authority__rupture_progressive_reading, suppression_requirement, 2005, 0.55).
narrative_ontology:measurement(vati_su_t2015, vatican_ii_doctrinal_authority__rupture_progressive_reading, suppression_requirement, 2015, 0.48).
narrative_ontology:measurement(vati_su_t2025, vatican_ii_doctrinal_authority__rupture_progressive_reading, suppression_requirement, 2025, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(vatican_ii_doctrinal_authority__rupture_progressive_reading, identity_coordination).
narrative_ontology:affects_constraint(vatican_ii_doctrinal_authority__rupture_progressive_reading, vatican_ii_doctrinal_authority__continuity_reading).
narrative_ontology:affects_constraint(vatican_ii_doctrinal_authority__rupture_progressive_reading, vatican_ii_doctrinal_authority__rupture_traditionalist_reading).

% DUAL FORMULATION NOTE:
% This constraint is one reading of the vatican_ii_doctrinal_authority kernel, decomposed into separate constraint stories per the epsilon-invariance principle: continuity_reading (novelties as explications), rupture_progressive_reading (this file: legitimate break and ongoing reform), rupture_traditionalist_reading (rupture as betrayal), composite_overdetermination_reading (multiple packaged shifts). The readings share a referent but author different epsilon because they interpret the same documents under different premises; they are linked here so contamination and family analysis can propagate between them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(vatican_ii_doctrinal_authority__rupture_progressive_reading, institutional, 0.5).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

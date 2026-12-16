% ============================================================================
% CONSTRAINT STORY: biblical_divine_nature__modalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_biblical_divine_nature__modalist_reading, []).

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
 *   constraint_id: biblical_divine_nature__modalist_reading
 *   human_readable: Modalist Reading of the Biblical Divine Nature: One Person, Successive Modes
 *   domain: theology/religious authority/doctrinal history
 *
 * SUMMARY:
 *   The modalist reading holds that the Father, the Son, and the Spirit are
 *   not three simultaneously existing persons but three successive modes or
 *   roles of the one God: one person who appears as Father in creation and
 *   covenant, as Son in incarnation and redemption, and as Spirit in
 *   sanctification. The reading appears in the second- and third-century
 *   monarchian controversies (Noetus of Smyrna, Praxeas, Sabellius, and the
 *   Roman disputes around Callistus), is condemned as Sabellianism, survives
 *   in anti-Trinitarian currents of the Reformation era, and is
 *   institutionalized in the Oneness Pentecostal movement after the 1913-1916
 *   Jesus-name baptism revival. It is one reading of the
 *   biblical_divine_nature kernel: the trinitarian_reading and the
 *   unitarian_reading are separate constraints with their own extractiveness,
 *   beneficiaries, and stakeholder surfaces, linked to this one by network
 *   edges rather than folded into it.
 *
 * KEY AGENTS:
 *   - oneness_pentecostal_denominations: institutional agenda-setter and beneficiary (institutional/constrained) - administers the Jesus-name standard, receives tithes and authority
 *   - modalist_devotional_communities: primary beneficiary (organized/constrained) - receive a philosophically unencumbered monotheism and Jesus-centered piety
 *   - oneness_pentecostal_laity: payer with a secondary beneficiary position (moderate/constrained) - tithe, submit to discipline, and receive community
 *   - dissenting_modalist_clergy: payer (moderate/identity_locked) - hold the reading but lose credentials and fellowship for questioning the order
 *   - trinitarian_creedal_churches: institutional agenda-setter of the wider field (institutional/constrained) - maintain the creedal boundary that names this reading heretical
 *   - former_oneness_members: excluded seat (powerless/constrained) - shunned after departure, their objections are not heard inside
 *   - patristics_historians: analytical observer (analytical/analytical) - reconstruct the doctrinal history and compare ancient and modern modalism
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(biblical_divine_nature__modalist_reading, 0.55).
domain_priors:suppression_score(biblical_divine_nature__modalist_reading, 0.5).
domain_priors:theater_ratio(biblical_divine_nature__modalist_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(biblical_divine_nature__modalist_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(biblical_divine_nature__modalist_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(biblical_divine_nature__modalist_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(biblical_divine_nature__modalist_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(biblical_divine_nature__modalist_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(biblical_divine_nature__modalist_reading, tangled_rope).
narrative_ontology:human_readable(biblical_divine_nature__modalist_reading, "Modalist Reading of the Biblical Divine Nature: One Person, Successive Modes").
narrative_ontology:topic_domain(biblical_divine_nature__modalist_reading, "theology/religious authority/doctrinal history").

domain_priors:requires_active_enforcement(biblical_divine_nature__modalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(biblical_divine_nature__modalist_reading, '06030b30-75a7-470b-87de-31ac11f487ba').
narrative_ontology:cs_kernel_codification('06030b30-75a7-470b-87de-31ac11f487ba', fixed_text).
narrative_ontology:cs_authority_grounding('06030b30-75a7-470b-87de-31ac11f487ba', lineage).
narrative_ontology:cs_interpretation_layer_present('06030b30-75a7-470b-87de-31ac11f487ba').
narrative_ontology:cs_reading_relation('06030b30-75a7-470b-87de-31ac11f487ba', biblical_divine_nature__trinitarian_reading, forecloses).
narrative_ontology:cs_reading_relation('06030b30-75a7-470b-87de-31ac11f487ba', biblical_divine_nature__unitarian_reading, coexists_with).
narrative_ontology:cs_axiom('06030b30-75a7-470b-87de-31ac11f487ba', foundational, one_divine_person_under_three_modes).
narrative_ontology:cs_axiom_status(one_divine_person_under_three_modes, holdable).
narrative_ontology:cs_axiom_grounding('06030b30-75a7-470b-87de-31ac11f487ba', one_divine_person_under_three_modes, theological).
narrative_ontology:cs_axiom('06030b30-75a7-470b-87de-31ac11f487ba', secondary, jesus_name_baptismal_formula_authoritative).
narrative_ontology:cs_axiom_status(jesus_name_baptismal_formula_authoritative, holdable).
narrative_ontology:cs_axiom_grounding('06030b30-75a7-470b-87de-31ac11f487ba', jesus_name_baptismal_formula_authoritative, conventional).
narrative_ontology:cs_reference_frame('06030b30-75a7-470b-87de-31ac11f487ba', apostolic_jesus_name_monotheism).
narrative_ontology:cs_drift_state('06030b30-75a7-470b-87de-31ac11f487ba', post_nicene_creedal_settlement, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('06030b30-75a7-470b-87de-31ac11f487ba', '').
narrative_ontology:cs_kernel_id(biblical_divine_nature__modalist_reading, biblical_divine_nature).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(biblical_divine_nature__modalist_reading, oneness_pentecostal_denominations).
narrative_ontology:constraint_beneficiary(biblical_divine_nature__modalist_reading, modalist_devotional_communities).
narrative_ontology:constraint_victim(biblical_divine_nature__modalist_reading, oneness_pentecostal_laity).
narrative_ontology:constraint_victim(biblical_divine_nature__modalist_reading, dissenting_modalist_clergy).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(biblical_divine_nature__modalist_reading, oneness_pentecostal_laity).
narrative_ontology:constraint_vindicates(biblical_divine_nature__modalist_reading, divine_monarchy).
narrative_ontology:constraint_vindicates(biblical_divine_nature__modalist_reading, jesus_name_soteriology).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Credentials ministers, publishes doctrinal and Sunday-school material, and administers the Jesus-name baptismal standard together with holiness expectations across congregations. Receives tithes and offerings and holds the authority to decide who is in good standing. It cannot abandon the reading without dissolving its own identity, which is why its exit is constrained rather than open.
narrative_ontology:constraint_stakeholder(biblical_divine_nature__modalist_reading, oneness_pentecostal_denominations, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(biblical_divine_nature__modalist_reading, oneness_pentecostal_denominations, beneficiary).

% Gather around a monotheism that needs no metaphysical apparatus: God is one, and Jesus is that God come in the flesh. They receive a coherent devotional life, a plain reading of scripture, and a Jesus-centered piety. Their alternatives are real but socially costly, since neighboring churches regard them as heretical.
narrative_ontology:constraint_stakeholder(biblical_divine_nature__modalist_reading, modalist_devotional_communities, beneficiary,
    organized, biographical, constrained, global).

% Pay tithes, submit to pastoral authority, and observe holiness codes covering dress, hair, and gender roles. They also receive community, meaning, and a devotional home. Leaving costs family ties and the interpretive world they were formed in, so most stay and carry the demands.
narrative_ontology:constraint_stakeholder(biblical_divine_nature__modalist_reading, oneness_pentecostal_laity, payer,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(biblical_divine_nature__modalist_reading, oneness_pentecostal_laity, beneficiary).

% Hold the modalist reading but question the surrounding discipline or the denominational order. They can lose credentials, pulpits, and fellowship while keeping the theology that formed them. Exit means losing the community in which the reading remains intelligible.
narrative_ontology:constraint_stakeholder(biblical_divine_nature__modalist_reading, dissenting_modalist_clergy, payer,
    moderate, biographical, identity_locked, national).

% Define and maintain the three-person settlement: the creeds that name this reading as Sabellian heresy. They set the boundary conditions within which modalist communities are legible as heterodox. They are bound by their own creedal commitments and cannot revise them casually.
narrative_ontology:constraint_stakeholder(biblical_divine_nature__modalist_reading, trinitarian_creedal_churches, agenda_setter,
    institutional, civilizational, constrained, global).

% Left the community and are typically shunned, so their objections are not heard inside it. They would contest both the doctrinal claims and the discipline, but they are absent from the conversation by design.
narrative_ontology:constraint_stakeholder(biblical_divine_nature__modalist_reading, former_oneness_members, excluded,
    powerless, biographical, constrained, local).

% Reconstruct the doctrinal history from polemical and fragmentary sources, debate whether Sabellius was an economic or an immanent modalist, and compare ancient monarchianism with modern Oneness Pentecostalism. They neither collect from nor pay into the arrangement.
narrative_ontology:constraint_stakeholder(biblical_divine_nature__modalist_reading, patristics_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(biblical_divine_nature__modalist_reading, oneness_pentecostal_denominations).
narrative_ontology:fixing_cost_class(biblical_divine_nature__modalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Holds together two commitments that otherwise pull apart: that God is one, and that Jesus is divine and worshipped. It does so by treating Father, Son, and Spirit as modes of one person rather than distinct persons, and it gives the community a practical standard in the Jesus-name baptismal formula.
% TRANSFER_FUNCTION: Moves tithes, offerings, and interpretive authority from lay adherents to denominational institutions; moves the cost of boundary maintenance onto dissenters and ex-members; and moves devotional benefit outward to participants in the form of a simplified monotheism.
% ABSENT_VOICES: Former members who are shunned and cannot object from inside; women excluded from teaching and pastoral office; Unitarian and Trinitarian critics outside the conversation; and laypeople who privately dissent but stay for family reasons.
% DISAPPEARANCE_RATIONALE: If the reading vanished overnight, Oneness Pentecostal denominations would lose their doctrinal identity and their baptismal practice, congregations would dissolve into other Pentecostal bodies or reconfigure around the Trinity, the tithe and discipline apparatus would need another rationale, and families formed around the reading would be reorganized. The Trinitarian churches would lose a named heresy that has helped define their boundary.
% FOUNDING_PROBLEM: How to affirm the oneness of God while worshipping Jesus as divine and experiencing the Spirit, without the metaphysical apparatus of persons and essence that the creedal tradition developed.
% FOUNDING_PROBLEM_CORROBORATION: Oneness Pentecostal institutions attest that the problem is live and that the reading answers it. No party outside the benefiting set attests that the modalist form still solves it: Trinitarian and Unitarian theologians attest the problem in their own terms, and patristics historians attest that the early monarchian debates were genuinely about this problem without endorsing the modern form.
narrative_ontology:disappearance_verdict(biblical_divine_nature__modalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(biblical_divine_nature__modalist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(biblical_divine_nature__modalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(biblical_divine_nature__modalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(biblical_divine_nature__modalist_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(biblical_divine_nature__modalist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(biblical_divine_nature__modalist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(biblical_divine_nature__modalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.55: the communities that carry the reading are high-demand (tithes, holiness codes, hierarchical submission, credential discipline), while the same structure delivers real devotional goods. Suppression is 0.50 because the coercion is social and interpretive rather than physical: alternatives exist in the surrounding society but are costly to take up, and dissent inside the community is costly. Theater is 0.35: doctrinal formulae, repeated baptismal slogans, and holiness performance are real but not the dominant activity. Accessibility collapse is 0.45 and resistance 0.55: Trinitarian and Unitarian alternatives remain fully available, and the reading meets active opposition from creedal churches, ex-members, and internal dissenters. The temporal series runs on one shared grid (0, 220, 325, 451, 1054, 1650, 1916, 2000) from a scriptural emphasis without institutional apparatus, through patristic condemnation, long marginalization, and modern re-institutionalization. Base extractiveness rises as community apparatus consolidates and does not fall after the modern revival because the revival was quickly institutionalized. Theater peaks in the medieval and Reformation-era doctrinal economy and dips at the 1916 revival before rising again. Suppression requirement tracks enforcement capacity: imperial and creedal enforcement against the reading in late antiquity, then the denomination's own discipline carrying the load in modernity. The final values match base_properties.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter's seat the arrangement is a scriptural restoration administered for the sake of the flock; from the laity's seat it is simultaneously a devotional home and a set of demands on money, body, and time; from the dissenting clergy's seat it is an identity that cannot be left without ceasing to be oneself; from the Trinitarian churches' seat it is a heresy to be named and excluded; from the excluded former member's seat it is a closed door. The engine computes these per-seat divergences from power, exit, and role; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The agenda-setter seats collect: Oneness denominations receive tithes, buildings, and interpretive authority. The payer seats bear the transfer: laity tithe and submit to discipline, dissenting clergy lose position. The devotional communities sit at the beneficiary end, since the reading subsidizes their worship by removing metaphysical complexity. The excluded seat has no channel to contest. Trinitarian creedal churches are an opposing agenda-setter rather than a beneficiary of this arrangement: they neither collect from nor pay into the modalist reading, they are the external boundary that defines it.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification the story exists to test is coordination versus extraction. The reading genuinely coordinates: it holds monotheism and Jesus-devotion together without a philosophical apparatus, and its adherents are net beneficiaries of a coherent devotional life. But the same structure transfers tithes and interpretive authority upward and disciplines dissent, which is the tangled-rope signature: coordination and extraction are carried by one arrangement. If the doctrinal content were dropped while the discipline persisted, the arrangement would degrade toward a snare; if the discipline were dropped while the reading persisted, it would approach a rope. The 1916 exclusion episode is the hinge: a revival briefly lowered theater and extraction, and the subsequent denominational consolidation restored them.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer,
    'Which reading of the biblical_divine_nature kernel is being classified, and what would a sibling reading change structurally?',
    'Explicit committer frame: this story instantiates modalist_reading; trinitarian_reading and unitarian_reading are separate constraint files linked through network.affects_constraints.',
    'Reading identity changes the beneficiary and victim sets and the referent of extractiveness: the Trinitarian reading would assess the creedal settlement as its own arrangement, not the modalist one.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_committer, conceptual, 'One reading of the biblical divine nature kernel, not the whole contest.').

omega_variable(
    immanent_or_economic_modalism,
    'Is the modalist claim about the immanent being of God (Sabellius: the Son is the Father, one hypostasis) or about the economy of revelation (successive modes in salvation history)?',
    'Textual reconstruction of the Sabellian fragments and the Hippolytan polemic, compared with fourth-century Marcellan formulations and twentieth-century Oneness statements.',
    'Economic modalism may be compatible with some Trinitarian language about the immanent life; immanent modalism is not. If the reading is economic, its distance from the Trinitarian sibling narrows and its extraction profile shifts.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(immanent_or_economic_modalism, conceptual, 'Whether the modes are ontological or revelatory.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the measured suppression carried by the constraint''s own denominational discipline, or by external condemnation from Trinitarian bodies?',
    'Separate the two enforcement streams at each period: internal disciplinary actions (credentials revoked, membership terminated) versus external actions (council anathemas, legal penalties, ecumenical exclusion).',
    'If internal, the suppression belongs to this constraint''s costs on its own adherents. If external, it belongs to the Trinitarian sibling constraint and this reading''s own suppression is much lower.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Internal discipline versus external condemnation.').

omega_variable(
    identity_lock_and_exit,
    'Is exit from the modalist community identity-locked or merely constrained?',
    'Post-exit narratives of former Oneness adherents: whether departure requires rebuilding the self-narrative of God and family or only changing congregation.',
    'Identity-locked exit raises effective extraction on payer seats toward the full-target end; merely constrained exit leaves them nearer the middle.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(identity_lock_and_exit, empirical, 'How costly exit actually is for payer seats.').

omega_variable(
    sibling_relation_foreclosure,
    'Do the modalist and Trinitarian readings foreclose each other, or coexist as different parties'' commitments?',
    'Formal comparison of core premises: one person with successive modes versus three simultaneous persons.',
    'If foreclosing, the readings cannot be combined in one framework and the kernel contest is a genuine contradiction; if coexisting, a party could hold both under different descriptions.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sibling_relation_foreclosure, conceptual, 'Whether the sibling readings are logically incompatible or merely different parties'' positions.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(biblical_divine_nature__modalist_reading, 0, 2000).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bibl_tr_t0, biblical_divine_nature__modalist_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(bibl_tr_t220, biblical_divine_nature__modalist_reading, theater_ratio, 220, 0.2).
narrative_ontology:measurement(bibl_tr_t325, biblical_divine_nature__modalist_reading, theater_ratio, 325, 0.3).
narrative_ontology:measurement(bibl_tr_t451, biblical_divine_nature__modalist_reading, theater_ratio, 451, 0.35).
narrative_ontology:measurement(bibl_tr_t1054, biblical_divine_nature__modalist_reading, theater_ratio, 1054, 0.45).
narrative_ontology:measurement(bibl_tr_t1650, biblical_divine_nature__modalist_reading, theater_ratio, 1650, 0.45).
narrative_ontology:measurement(bibl_tr_t1916, biblical_divine_nature__modalist_reading, theater_ratio, 1916, 0.3).
narrative_ontology:measurement(bibl_tr_t2000, biblical_divine_nature__modalist_reading, theater_ratio, 2000, 0.35).

% Extraction over time
narrative_ontology:measurement(bibl_be_t0, biblical_divine_nature__modalist_reading, base_extractiveness, 0, 0.2).
narrative_ontology:measurement(bibl_be_t220, biblical_divine_nature__modalist_reading, base_extractiveness, 220, 0.35).
narrative_ontology:measurement(bibl_be_t325, biblical_divine_nature__modalist_reading, base_extractiveness, 325, 0.45).
narrative_ontology:measurement(bibl_be_t451, biblical_divine_nature__modalist_reading, base_extractiveness, 451, 0.5).
narrative_ontology:measurement(bibl_be_t1054, biblical_divine_nature__modalist_reading, base_extractiveness, 1054, 0.52).
narrative_ontology:measurement(bibl_be_t1650, biblical_divine_nature__modalist_reading, base_extractiveness, 1650, 0.55).
narrative_ontology:measurement(bibl_be_t1916, biblical_divine_nature__modalist_reading, base_extractiveness, 1916, 0.55).
narrative_ontology:measurement(bibl_be_t2000, biblical_divine_nature__modalist_reading, base_extractiveness, 2000, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(bibl_su_t0, biblical_divine_nature__modalist_reading, suppression_requirement, 0, 0.15).
narrative_ontology:measurement(bibl_su_t220, biblical_divine_nature__modalist_reading, suppression_requirement, 220, 0.3).
narrative_ontology:measurement(bibl_su_t325, biblical_divine_nature__modalist_reading, suppression_requirement, 325, 0.45).
narrative_ontology:measurement(bibl_su_t451, biblical_divine_nature__modalist_reading, suppression_requirement, 451, 0.5).
narrative_ontology:measurement(bibl_su_t1054, biblical_divine_nature__modalist_reading, suppression_requirement, 1054, 0.55).
narrative_ontology:measurement(bibl_su_t1650, biblical_divine_nature__modalist_reading, suppression_requirement, 1650, 0.55).
narrative_ontology:measurement(bibl_su_t1916, biblical_divine_nature__modalist_reading, suppression_requirement, 1916, 0.55).
narrative_ontology:measurement(bibl_su_t2000, biblical_divine_nature__modalist_reading, suppression_requirement, 2000, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(biblical_divine_nature__modalist_reading, identity_coordination).
narrative_ontology:affects_constraint(biblical_divine_nature__modalist_reading, trinitarian_reading).
narrative_ontology:affects_constraint(biblical_divine_nature__modalist_reading, unitarian_reading).

% DUAL FORMULATION NOTE:
% The biblical_divine_nature kernel decomposes into three readings, each with its own extractiveness, beneficiary and victim sets, and stakeholder surface: modalist_reading (this file), trinitarian_reading, and unitarian_reading. They are linked as a constraint family rather than averaged into one story; the modalist reading is the upstream foil against which the creedal settlement defined itself, and it also shares the anti-creedal monotheist premise with the Unitarian reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

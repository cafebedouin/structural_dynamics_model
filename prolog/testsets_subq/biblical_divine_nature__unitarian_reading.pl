% ============================================================================
% CONSTRAINT STORY: biblical_divine_nature__unitarian_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_biblical_divine_nature__unitarian_reading, []).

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
 *   constraint_id: biblical_divine_nature__unitarian_reading
 *   human_readable: Credal Settlement over the Biblical Witness to God's Nature (Unitarian Reading)
 *   domain: theology/religious authority/doctrinal history
 *
 * SUMMARY:
 *   The kernel is the biblical witness to God's nature, and this story is the
 *   unitarian reading of it: God is numerically one; the Father alone is God;
 *   the Son and Spirit are subordinate or created. The constraint measured
 *   here is the standing arrangement that adjudicates the kernel as this
 *   reading assesses it: the Nicene-Constantinopolitan settlement, its
 *   magisterial interpreters, the theological guild that elaborates it, and
 *   the liturgical and legal forms that carry it. The reading's own community
 *   is flat and institutionally weak; the arrangement it contests is
 *   hierarchical and institutionally dense. Following the fixed referent
 *   rule, the metrics describe the settlement under contest, not the
 *   unitarian alternative, which would score far lower. The authored claim
 *   (tangled rope) and the authored metrics are independent judgments: the
 *   settlement genuinely coordinates a global community and genuinely
 *   extracts through the same structure.
 *
 * KEY AGENTS:
 *   - episcopal_magisterium: agenda setter and primary beneficiary; holds the power to define and enforce the doctrine
 *   - creedal_theology_guild: beneficiary; academic and catechetical elaborators of the settlement
 *   - parish_clergy: payer; bound by subscription while administering the settlement locally
 *   - biblical_unitarians: payer; the dissenting community the settlement defines itself against
 *   - lay_congregants: excluded; ordinary worshippers with no seat in definition
 *   - civil_authority: agenda setter; the state power that historically enforced uniformity
 *   - historian_of_dogma: analytical observer; reconstructs the genealogy from the documentary record
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(biblical_divine_nature__unitarian_reading, 0.6).
domain_priors:suppression_score(biblical_divine_nature__unitarian_reading, 0.58).
domain_priors:theater_ratio(biblical_divine_nature__unitarian_reading, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(biblical_divine_nature__unitarian_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(biblical_divine_nature__unitarian_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(biblical_divine_nature__unitarian_reading, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(biblical_divine_nature__unitarian_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(biblical_divine_nature__unitarian_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(biblical_divine_nature__unitarian_reading, tangled_rope).
narrative_ontology:human_readable(biblical_divine_nature__unitarian_reading, "Credal Settlement over the Biblical Witness to God's Nature (Unitarian Reading)").
narrative_ontology:topic_domain(biblical_divine_nature__unitarian_reading, "theology/religious authority/doctrinal history").

domain_priors:requires_active_enforcement(biblical_divine_nature__unitarian_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(biblical_divine_nature__unitarian_reading, 'e4e2bf68-487e-4f44-8626-d1f5c320dcf4').
narrative_ontology:cs_kernel_codification('e4e2bf68-487e-4f44-8626-d1f5c320dcf4', fixed_text).
narrative_ontology:cs_authority_grounding('e4e2bf68-487e-4f44-8626-d1f5c320dcf4', distributed).
narrative_ontology:cs_reading_relation('e4e2bf68-487e-4f44-8626-d1f5c320dcf4', biblical_divine_nature__trinitarian_reading, forecloses).
narrative_ontology:cs_reading_relation('e4e2bf68-487e-4f44-8626-d1f5c320dcf4', biblical_divine_nature__modalist_reading, coexists_with).
narrative_ontology:cs_axiom('e4e2bf68-487e-4f44-8626-d1f5c320dcf4', foundational, father_alone_is_god).
narrative_ontology:cs_axiom_status(father_alone_is_god, holdable).
narrative_ontology:cs_axiom_grounding('e4e2bf68-487e-4f44-8626-d1f5c320dcf4', father_alone_is_god, theological).
narrative_ontology:cs_axiom('e4e2bf68-487e-4f44-8626-d1f5c320dcf4', foundational, son_and_spirit_subordinate_or_created).
narrative_ontology:cs_axiom_status(son_and_spirit_subordinate_or_created, holdable).
narrative_ontology:cs_axiom_grounding('e4e2bf68-487e-4f44-8626-d1f5c320dcf4', son_and_spirit_subordinate_or_created, theological).
narrative_ontology:cs_reference_frame('e4e2bf68-487e-4f44-8626-d1f5c320dcf4', apostolic_monotheism).
narrative_ontology:cs_drift_state('e4e2bf68-487e-4f44-8626-d1f5c320dcf4', post_nicene_creedal_settlement, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('e4e2bf68-487e-4f44-8626-d1f5c320dcf4', '').
narrative_ontology:cs_kernel_id(biblical_divine_nature__unitarian_reading, biblical_divine_nature).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(biblical_divine_nature__unitarian_reading, episcopal_magisterium).
narrative_ontology:constraint_beneficiary(biblical_divine_nature__unitarian_reading, creedal_theology_guild).
narrative_ontology:constraint_victim(biblical_divine_nature__unitarian_reading, biblical_unitarians).
narrative_ontology:constraint_victim(biblical_divine_nature__unitarian_reading, parish_clergy).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(biblical_divine_nature__unitarian_reading, lay_congregants).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the power to define, teach, and enforce the doctrine of God: it convenes councils, approves catechisms, controls ordination, and decides who is in communion. Historically it worked with civil authority to impose penalties on those who read the divine nature differently (Servetus executed at Geneva in 1553; the Polish Brethren expelled in 1660; English Unitarians under legal disability until the Doctrine of the Trinity Act of 1813). It collects the interpretive authority and the material support that follows it. Its exit options are real: it can develop doctrine, reinterpret, or selectively enforce, and it has done each.
narrative_ontology:constraint_stakeholder(biblical_divine_nature__unitarian_reading, episcopal_magisterium, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(biblical_divine_nature__unitarian_reading, episcopal_magisterium, beneficiary).

% Seminaries, theology faculties, publishers, apologists, and the credentialing bodies that certify them. They do not run the institution, but their employment, prestige, and intellectual capital are invested in the Nicene settlement; a successful unitarian reading would devalue that stock. Individual theologians can move between institutions and into secular academia; the guild as a body has nowhere else to be.
narrative_ontology:constraint_stakeholder(biblical_divine_nature__unitarian_reading, creedal_theology_guild, beneficiary,
    organized, biographical, mobile, national).

% Ordained ministers who must subscribe to creedal formulas to hold office, administer a liturgy whose grammar is triadic, and teach a doctrine many of them hold only formally. They enforce the settlement locally while bearing its costs: vocational captivity, career sanctions for open doubt, and the labor of maintaining a doctrine they did not define. Their identity is fused with the office, which makes departure a self-dissolution rather than a career change.
narrative_ontology:constraint_stakeholder(biblical_divine_nature__unitarian_reading, parish_clergy, payer,
    moderate, biographical, identity_locked, local).
narrative_ontology:stakeholder_secondary_role(biblical_divine_nature__unitarian_reading, parish_clergy, agenda_setter).

% Congregations and individuals who read scripture as teaching that the Father alone is God and the Son is subordinate or created. They are excluded from most ecumenical bodies, treated as non-Christian by much of evangelicalism, marginalized in academic theology, and in some countries still legally restricted. Their options are to remain small, to conform, or to leave religion; the reading gives them a coherent God and little institutional standing.
narrative_ontology:constraint_stakeholder(biblical_divine_nature__unitarian_reading, biblical_unitarians, payer,
    powerless, biographical, constrained, national).

% Ordinary worshippers with no seat where the doctrine is defined. They receive the creed as a package with worship, community, and consolation, and their own reading of the text is not part of the adjudication. They would have something to say about whether the technical formula matches what they read, but the conversation is conducted above them.
narrative_ontology:constraint_stakeholder(biblical_divine_nature__unitarian_reading, lay_congregants, excluded,
    powerless, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(biblical_divine_nature__unitarian_reading, lay_congregants, beneficiary).

% The state power that historically enforced doctrinal uniformity through penal law and has since largely withdrawn to a regulatory role. It extracted social order and legitimacy from a unified religious settlement and could shift confessional allegiance when it suited it. Its modern forms enforce non-discrimination and free exercise, which changes the constraint's coercive profile without removing it.
narrative_ontology:constraint_stakeholder(biblical_divine_nature__unitarian_reading, civil_authority, agenda_setter,
    powerful, generational, arbitrage, regional).

% Works the documentary record: councils, imperial edicts, polemics, and the institutional interests visible in them. Not a party to the dispute; has the analytical exit of describing either side's account without holding it. Supplies the outside corroboration for the genealogy recorded below.
narrative_ontology:constraint_stakeholder(biblical_divine_nature__unitarian_reading, historian_of_dogma, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(biblical_divine_nature__unitarian_reading, episcopal_magisterium).
narrative_ontology:fixing_cost_class(biblical_divine_nature__unitarian_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Compresses a diverse scriptural witness into a portable, teachable confession of God's identity, and thereby makes possible shared worship, a canon, a liturgy, trans-local communion, and the transmission of a religious community across generations.
% TRANSFER_FUNCTION: Moves interpretive authority, and the material support that follows it (tithes, endowments, patronage, academic careers, social standing), from lay readers and dissenting communities to the magisterium and the theological guild; simultaneously moves the burden of subscription and vocational risk onto the local clergy.
% ABSENT_VOICES: Anti-Trinitarian readers were absent by force or by rule from the councils that fixed the formula (Nicaea 325, Constantinople 381, Chalcedon 451) and from most subsequent magisterial deliberation; the communities carrying their reading were destroyed or expelled (Servetus executed 1553, the Polish Brethren expelled 1660, Transylvanian Unitarians marginalized). In the modern period the absent voices are the doubting cleric who cannot speak without losing office and the lay reader with no seat in definition.
% DISAPPEARANCE_RATIONALE: Ordination standards, communion boundaries, the ecumenical architecture, seminary curricula, liturgical texts, and substantial institutional revenue all presuppose the settlement. Overnight disappearance would reopen the question the councils closed: unitarian, modalist, and Arian readings would no longer be defined by exclusion, and Christian worship would be renegotiated around a different grammar.
% FOUNDING_PROBLEM: To give a text-diverse, trans-local community a single teachable account of God's identity, in a setting of competing readings (Arian, modalist, unitarian, gnostic, Jewish, pagan) and an empire seeking religious unity.
% FOUNDING_PROBLEM_CORROBORATION: The magisterium and creedal theologians attest the problem as live and the settlement as its solution. Outside the beneficiary set: historians of dogma document the imperial-political engineering of the settlement (Nicaea convened by Constantine, enforced under Theodosius); unitarian theologians attest that the problem is real but that this solution imports post-biblical metaphysics; sociologists of religion observe that plural religious markets coordinate worship without a single authoritative formula.
narrative_ontology:disappearance_verdict(biblical_divine_nature__unitarian_reading, world_rearranges).
narrative_ontology:founding_problem_status(biblical_divine_nature__unitarian_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(biblical_divine_nature__unitarian_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(biblical_divine_nature__unitarian_reading, 'none', 1).
narrative_ontology:epsilon_provenance(biblical_divine_nature__unitarian_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(biblical_divine_nature__unitarian_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(biblical_divine_nature__unitarian_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(biblical_divine_nature__unitarian_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.6: the settlement imposes an authoritative account of God not directly derivable from the kernel text, and the authority to impose it is concentrated. Suppression 0.58: exit from the doctrinal field is costly (credal subscription, communion boundaries, family and community sanctions), though physical coercion has receded. Theater 0.44: a substantial share of doctrinal activity maintains ritual and institutional forms rather than resolving the question; it rose through the ecumenical era and remains high. Accessibility collapse 0.52: alternatives remain thinkable and are lived (unitarian, modalist, Jewish, Muslim, secular), but within the settlement's domain they are institutionally closed off. Resistance 0.55: anti-Trinitarian, modernist, and secular resistance is continuous and has cost dissenters heavily. The temporal series runs on one shared grid (325, 553, 1054, 1553, 1660, 1813, 1965, 2025) so every metric is authored at every point: extraction and suppression peak in the confessional era and decline with toleration and secularization without disappearing.
 *
 * PERSPECTIVAL GAP:
 *   The magisterial seat and the unitarian seat should compute differently from the same structural data. From the magisterium the settlement is coordination with modest overhead: it preserves monotheism, supplies a shared grammar, and its costs are the price of community. From the unitarian seat the same structure is enforced extraction: a metaphysical specification backed by institutional monopoly and, historically, by penal law. The lower clergy sit between: they administer the settlement locally and are personally bound by subscription. The engine computes this divergence; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (magisterium, theological guild) sit near the beneficiary end: they collect authority, revenue, and status from the settlement's stability. Victims (biblical unitarians, subscribing clergy) sit toward the target end: one pays through exclusion and stigma, the other through vocational captivity. The scope atoms amplify: the magisterium operates globally while the dissenting community is national and the congregation local, which raises effective extraction for the target seats. The excluded laity are declared neither beneficiary nor victim: they receive liturgical goods but hold no interpretive standing, and the derivation leaves them nearer the symmetric middle.
 *
 * MANDATROPHY ANALYSIS:
 *   Classifying the settlement as tangled rope rather than snare prevents two errors. Reducing it to pure extraction would discard a coordination function attested outside the beneficiary set: canon formation, liturgical continuity, and a monotheistic grammar even its critics use. Classifying it as pure rope would take the magisterium's self-assessment at face value and hide the concentration of authority and the exclusion riding on it. The unitarian reading supplies the extraction-side evidence (historical penalties, credal subscription, the absence of dissenters from definition); the trinitarian self-account supplies the coordination-side evidence. Both are structurally real, which is what tangled rope names. Whether the mandate has outlived its function is left contested: the founding problem (a shared account of God) is arguably live, while the particular metaphysical solution does not command agreement.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer,
    'How does this reading''s core commitment relate to its siblings, and where does the disagreement actually lie?',
    'Comparative constraint stories for the sibling readings on the same kernel; the structural delta is read off differences in beneficiary structure, extractiveness, and authority grounding rather than from any single story.',
    'If the readings differ only in their assessment of the same settlement, the family is an observer-axis decomposition; if they instantiate different arrangements (as the unitarian reading''s flat ecclesiology suggests), the family is a committer-axis decomposition and the siblings are not commensurable on extractiveness.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_committer, conceptual, 'Committer structure for the unitarian reading of biblical_divine_nature.').

omega_variable(
    settlement_vs_community_referent,
    'Is the standing arrangement under contest the creedal-institutional settlement or the unitarian community''s own flat regime?',
    'Apply the fixed referent rule (the arrangement the story is about, assessed by the reading''s own lights); a companion story authored from the trinitarian seat would show whether the same referent is assessed with a different extractiveness.',
    'Read against the settlement, extractiveness is substantial and the victims are dissenters and bound clergy; read against the unitarian community''s own regime, extractiveness would be low and the cost-bearing seats would shift toward the institutional hierarchy. This story takes the first reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(settlement_vs_community_referent, conceptual, 'Framing under-determination of the extraction referent.').

omega_variable(
    coordination_extraction_separability,
    'Can the settlement''s coordinating function (a shared account of God, canon, liturgy, trans-local community) be retained without the hierarchical extraction that rides on it?',
    'Comparative institutional evidence: congregational polities (unitarian, Quaker, some Anabaptist) that maintain canon, worship, and community without creedal hierarchy; measure whether they lose coordination capacity or only institutional scale.',
    'If separable, the extraction is not the price of coordination and the tangled-rope assessment moves toward snare; if inseparable, part of the measured extraction is a genuine coordination cost.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_separability, empirical, 'Whether the coordination and extraction components are separable.').

omega_variable(
    magisterium_exit_character,
    'Is the magisterium''s relation to the kernel arbitrage or identity-locked?',
    'Historical test: cases where the magisterium substantially reinterpreted or developed the doctrine. If it can change without losing legitimacy, arbitrage; if changes are self-dissolving, identity-locked.',
    'Identity-lock would raise the institutional seat''s directionality toward the target end, making the magisterium partly a payer and blurring the beneficiary structure; arbitrage keeps it near the beneficiary end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(magisterium_exit_character, empirical, 'Exit character of the institutional seat.').

omega_variable(
    suppression_structural_or_internalized,
    'For unitarians raised inside trinitarian families and churches, is the suppression structural or internalized?',
    'Post-exit trajectory: if suppression persists after the external mechanism is removed (after leaving the family or church), it is partly internalized.',
    'If internalized, effective suppression is higher than the structural measure and the unitarian seat''s experience sits closer to trapped than constrained.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_structural_or_internalized, empirical, 'Structural versus internalized suppression.').

omega_variable(
    clergy_cost_bearing,
    'Do the lower clergy bear net costs from the settlement, or are they beneficiaries of the same structure that binds them?',
    'Compare clergy exit behavior: rates of voluntary defrocking, career outcomes after dissent, and private-belief surveys against career trajectories.',
    'If they bear net costs, the victim set legitimately includes an institutional seat and the beneficiary structure is narrower than it appears; if they collect net benefits, their identity-lock is a preference rather than an extraction and directionality should sit lower.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(clergy_cost_bearing, empirical, 'Whether part of the institutional hierarchy is a payer seat.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(biblical_divine_nature__unitarian_reading, 325, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bdn_unitarian_tr_t325, biblical_divine_nature__unitarian_reading, theater_ratio, 325, 0.18).
narrative_ontology:measurement(bdn_unitarian_tr_t553, biblical_divine_nature__unitarian_reading, theater_ratio, 553, 0.22).
narrative_ontology:measurement(bdn_unitarian_tr_t1054, biblical_divine_nature__unitarian_reading, theater_ratio, 1054, 0.3).
narrative_ontology:measurement(bdn_unitarian_tr_t1553, biblical_divine_nature__unitarian_reading, theater_ratio, 1553, 0.36).
narrative_ontology:measurement(bdn_unitarian_tr_t1660, biblical_divine_nature__unitarian_reading, theater_ratio, 1660, 0.4).
narrative_ontology:measurement(bdn_unitarian_tr_t1813, biblical_divine_nature__unitarian_reading, theater_ratio, 1813, 0.42).
narrative_ontology:measurement(bdn_unitarian_tr_t1965, biblical_divine_nature__unitarian_reading, theater_ratio, 1965, 0.46).
narrative_ontology:measurement(bdn_unitarian_tr_t2025, biblical_divine_nature__unitarian_reading, theater_ratio, 2025, 0.44).

% Extraction over time
narrative_ontology:measurement(bdn_unitarian_be_t325, biblical_divine_nature__unitarian_reading, base_extractiveness, 325, 0.55).
narrative_ontology:measurement(bdn_unitarian_be_t553, biblical_divine_nature__unitarian_reading, base_extractiveness, 553, 0.62).
narrative_ontology:measurement(bdn_unitarian_be_t1054, biblical_divine_nature__unitarian_reading, base_extractiveness, 1054, 0.68).
narrative_ontology:measurement(bdn_unitarian_be_t1553, biblical_divine_nature__unitarian_reading, base_extractiveness, 1553, 0.78).
narrative_ontology:measurement(bdn_unitarian_be_t1660, biblical_divine_nature__unitarian_reading, base_extractiveness, 1660, 0.74).
narrative_ontology:measurement(bdn_unitarian_be_t1813, biblical_divine_nature__unitarian_reading, base_extractiveness, 1813, 0.66).
narrative_ontology:measurement(bdn_unitarian_be_t1965, biblical_divine_nature__unitarian_reading, base_extractiveness, 1965, 0.55).
narrative_ontology:measurement(bdn_unitarian_be_t2025, biblical_divine_nature__unitarian_reading, base_extractiveness, 2025, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(bdn_unitarian_su_t325, biblical_divine_nature__unitarian_reading, suppression_requirement, 325, 0.75).
narrative_ontology:measurement(bdn_unitarian_su_t553, biblical_divine_nature__unitarian_reading, suppression_requirement, 553, 0.85).
narrative_ontology:measurement(bdn_unitarian_su_t1054, biblical_divine_nature__unitarian_reading, suppression_requirement, 1054, 0.88).
narrative_ontology:measurement(bdn_unitarian_su_t1553, biblical_divine_nature__unitarian_reading, suppression_requirement, 1553, 0.94).
narrative_ontology:measurement(bdn_unitarian_su_t1660, biblical_divine_nature__unitarian_reading, suppression_requirement, 1660, 0.86).
narrative_ontology:measurement(bdn_unitarian_su_t1813, biblical_divine_nature__unitarian_reading, suppression_requirement, 1813, 0.65).
narrative_ontology:measurement(bdn_unitarian_su_t1965, biblical_divine_nature__unitarian_reading, suppression_requirement, 1965, 0.45).
narrative_ontology:measurement(bdn_unitarian_su_t2025, biblical_divine_nature__unitarian_reading, suppression_requirement, 2025, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(biblical_divine_nature__unitarian_reading, identity_coordination).
narrative_ontology:affects_constraint(biblical_divine_nature__unitarian_reading, biblical_divine_nature__trinitarian_reading).
narrative_ontology:affects_constraint(biblical_divine_nature__unitarian_reading, biblical_divine_nature__modalist_reading).

% DUAL FORMULATION NOTE:
% The kernel decomposes into three linked readings of the same textual witness. The trinitarian reading assesses the settlement as low-extraction coordination (a mystery faithfully transmitted); the unitarian reading assesses it as substantially extractive; the modalist reading locates the disagreement in the codification of personhood as simultaneous rather than sequential. Extractiveness differs across the three because the readings are indexed to different assessments of the same referent, not because they are about different topics. The upstream textual dispute influences each downstream institutional assessment.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: quran_9_5_scope__contextual_defensive
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_quran_9_5_scope__contextual_defensive, []).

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
 *   constraint_id: quran_9_5_scope__contextual_defensive
 *   human_readable: Quran 9:5 Scoped to Treaty Violators and Defensive War (Contextual-Defensive Reading)
 *   domain: religious/jurisprudence/hermeneutics
 *
 * SUMMARY:
 *   Quran 9:5 commands the believers to fight the polytheists who break their
 *   treaties. Through the doctrine of abrogation (naskh), classical
 *   jurisprudence came to treat it as superseding the peace-commanding verses
 *   and as grounding a standing obligation to fight until submission or
 *   conversion. This constraint is one reading of that kernel: the
 *   contextual-defensive reading, which holds that the verse addresses the
 *   specific treaty-breaking tribes of the Medinan period, that it does not
 *   abrogate the peaceful verses, and that force remains subordinate to
 *   treaty obligations and defense. The standing arrangement under contest is
 *   the operative scoping of 9:5 in the tradition; extractiveness is authored
 *   for that arrangement as this reading sees it, not for the order the
 *   reading itself would institute. Sibling readings are abrogating_universal
 *   and progressive_synthesis.
 *
 * KEY AGENTS:
 *   - - integrationist_muslim_majority_states: institutional beneficiary and agenda setter (institutional/constrained) â administers the reading and gains legitimacy and security
 *   - - contextualist_exegetes: interpretive agenda setter (organized/constrained) â supplies the reading and bears its reputational costs
 *   - - classical_abrogationist_jurists: institutional payer (institutional/constrained) â loses interpretive authority if the reading prevails
 *   - - non_muslim_communities_under_treaty: protected party (powerless/constrained) â protected only conditionally and without a seat
 *   - - muslim_minority_communities_in_western_states: protected party (moderate/constrained) â defends civic standing with the reading
 *   - - treaty_violating_factions: the only seat exposed to force (moderate/trapped) â no standing in the designation process
 *   - - militant_jihadist_mobilization_networks: interpretive loser (organized/identity_locked) â legitimacy claim closed off by the reading
 *   - - hermeneutics_scholars_and_observers: analytical observer (analytical/analytical) â documents the dispute without taking a side
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(quran_9_5_scope__contextual_defensive, 0.45).
domain_priors:suppression_score(quran_9_5_scope__contextual_defensive, 0.52).
domain_priors:theater_ratio(quran_9_5_scope__contextual_defensive, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(quran_9_5_scope__contextual_defensive, extractiveness, 0.45).
narrative_ontology:constraint_metric(quran_9_5_scope__contextual_defensive, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(quran_9_5_scope__contextual_defensive, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(quran_9_5_scope__contextual_defensive, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(quran_9_5_scope__contextual_defensive, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(quran_9_5_scope__contextual_defensive, tangled_rope).
narrative_ontology:human_readable(quran_9_5_scope__contextual_defensive, "Quran 9:5 Scoped to Treaty Violators and Defensive War (Contextual-Defensive Reading)").
narrative_ontology:topic_domain(quran_9_5_scope__contextual_defensive, "religious/jurisprudence/hermeneutics").

domain_priors:requires_active_enforcement(quran_9_5_scope__contextual_defensive).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(quran_9_5_scope__contextual_defensive, 'd2f748c0-61de-490c-8ed0-397a8500313d').
narrative_ontology:cs_kernel_codification('d2f748c0-61de-490c-8ed0-397a8500313d', fixed_text).
narrative_ontology:cs_authority_grounding('d2f748c0-61de-490c-8ed0-397a8500313d', practice).
narrative_ontology:cs_interpretation_layer_present('d2f748c0-61de-490c-8ed0-397a8500313d').
narrative_ontology:cs_reading_relation('d2f748c0-61de-490c-8ed0-397a8500313d', quran_9_5_scope__abrogating_universal, forecloses).
narrative_ontology:cs_reading_relation('d2f748c0-61de-490c-8ed0-397a8500313d', quran_9_5_scope__progressive_synthesis, influences).
narrative_ontology:cs_axiom('d2f748c0-61de-490c-8ed0-397a8500313d', foundational, address_restricted_to_treaty_breaking_contemporaries).
narrative_ontology:cs_axiom_status(address_restricted_to_treaty_breaking_contemporaries, holdable).
narrative_ontology:cs_axiom_grounding('d2f748c0-61de-490c-8ed0-397a8500313d', address_restricted_to_treaty_breaking_contemporaries, empirically_contingent).
narrative_ontology:cs_axiom('d2f748c0-61de-490c-8ed0-397a8500313d', foundational, treaty_fidelity_prevails_over_verse_generality).
narrative_ontology:cs_axiom_status(treaty_fidelity_prevails_over_verse_generality, holdable).
narrative_ontology:cs_axiom_grounding('d2f748c0-61de-490c-8ed0-397a8500313d', treaty_fidelity_prevails_over_verse_generality, deontological).
narrative_ontology:cs_axiom('d2f748c0-61de-490c-8ed0-397a8500313d', secondary, peace_verses_remain_operative).
narrative_ontology:cs_axiom_status(peace_verses_remain_operative, holdable).
narrative_ontology:cs_axiom_grounding('d2f748c0-61de-490c-8ed0-397a8500313d', peace_verses_remain_operative, conventional).
narrative_ontology:cs_reference_frame('d2f748c0-61de-490c-8ed0-397a8500313d', medinan_treaty_framework).
narrative_ontology:cs_drift_state('d2f748c0-61de-490c-8ed0-397a8500313d', contemporary_nation_state_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('d2f748c0-61de-490c-8ed0-397a8500313d', '').
narrative_ontology:cs_kernel_id(quran_9_5_scope__contextual_defensive, quran_9_5_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(quran_9_5_scope__contextual_defensive, integrationist_muslim_majority_states).
narrative_ontology:constraint_beneficiary(quran_9_5_scope__contextual_defensive, non_muslim_communities_under_treaty).
narrative_ontology:constraint_beneficiary(quran_9_5_scope__contextual_defensive, muslim_minority_communities_in_western_states).
narrative_ontology:constraint_victim(quran_9_5_scope__contextual_defensive, treaty_violating_factions).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(quran_9_5_scope__contextual_defensive, classical_abrogationist_jurists).
narrative_ontology:constraint_victim(quran_9_5_scope__contextual_defensive, militant_jihadist_mobilization_networks).
narrative_ontology:constraint_vindicates(quran_9_5_scope__contextual_defensive, contextual_occasion_of_revelation_hermeneutics).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Govern through religious ministries, official fatwa councils, and school curricula, so the scope of 9:5 shapes both foreign policy and domestic legitimacy. The contextual reading supplies a doctrinal basis for treaty relations, UN Charter commitments, and internal pluralism; it also exposes them to the charge of bending scripture to outside pressure. They are bound by treaties they did not write and can lose legitimacy by appearing either too permissive or too belligerent.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__contextual_defensive, integrationist_muslim_majority_states, beneficiary,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(quran_9_5_scope__contextual_defensive, integrationist_muslim_majority_states, agenda_setter).

% Work in universities and seminaries, reconstruct the Medinan occasion of revelation from occasion reports, treaty documents, and surrounding verses, and argue that 9:5 addresses specific treaty-breaking tribes. Their standing depends on the reading being received as faithful rather than as capitulation; they are pressed from the traditionalist side and from secular critics, and their positions often carry professional costs in institutions whose curricula are set by others.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__contextual_defensive, contextualist_exegetes, agenda_setter,
    organized, biographical, constrained, global).

% Teach and administer a corpus in which 9:5 is treated as superseding the peace verses and as grounding a standing war obligation, refined in the classical manuals of law and retained in seminaries. They experience the contextual reading as displacing their interpretive authority and a legal tradition they regard as continuous with prophetic practice; leaving that tradition is difficult because their professional identity is fused with it.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__contextual_defensive, classical_abrogationist_jurists, payer,
    institutional, generational, constrained, global).

% Live under pacts, citizenship, or minority arrangements in Muslim-majority polities. Under this reading they keep protection as long as the agreement holds; under the universalizing reading their standing is conditional on submission or conversion. They have little power over the exegesis that fixes their status and know that a finding of treaty violation can be issued without their participation.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__contextual_defensive, non_muslim_communities_under_treaty, beneficiary,
    powerless, biographical, constrained, regional).

% Rely on the contextual reading to argue that citizenship and military service are consistent with their religion and that 9:5 does not command hostility toward their neighbors. They carry the burden of explaining the verse to non-Muslim audiences and are among the first affected when militant groups invoke the universalizing reading.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__contextual_defensive, muslim_minority_communities_in_western_states, beneficiary,
    moderate, biographical, constrained, global).

% Are the parties designated as having broken agreements or opened hostilities: the 7th-century polytheist tribes in the verse's occasion, and armed factions in modern application. Once designated they lose the protection of the pact and become liable to force. The designation is made by states, commanders, or courts, and they have no standing in the interpretive process that decides whether their conduct counts as a violation.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__contextual_defensive, treaty_violating_factions, payer,
    moderate, immediate, trapped, local).

% Preach the universalizing reading, treat 9:5 as a standing summons, and recruit on the claim that treaties made by Muslim states are void or that contextualists serve hostile powers. The contextual reading closes off their legitimacy claim, and they are the object of counter-extremism enforcement; their commitment to the universalizing reading is constitutive of their identity and hard to leave.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__contextual_defensive, militant_jihadist_mobilization_networks, payer,
    organized, generational, identity_locked, global).

% Compare the readings across traditions, examine the transmission and legal-historical record, and take no position in the dispute. They can document when the abrogation doctrine crystallized, how the treaty context is attested, and how each reading is used by states and movements.
narrative_ontology:constraint_stakeholder(quran_9_5_scope__contextual_defensive, hermeneutics_scholars_and_observers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(quran_9_5_scope__contextual_defensive, integrationist_muslim_majority_states).
narrative_ontology:fixing_cost_class(quran_9_5_scope__contextual_defensive, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared rule for the legitimate use of force: force is permitted only against those who break agreements or attack, treaties remain binding, and the peace-commanding verses stay operative. This lets a community whose scripture contains a war verse keep predictable relations with treaty partners and settle, without private judgment, when force is permitted.
% TRANSFER_FUNCTION: Moves security across the boundary of conduct rather than creed: protection is withdrawn from a party that breaks an agreement and stays with those who keep it. Interpretive authority moves from the classical abrogation establishment to contextualist exegetes and to state religious institutions that codify the reading. The burden of restraint lands on states that must judge and justify, and the cost of breach lands on the violating faction.
% ABSENT_VOICES: The treaty-breaking parties leave no account of their own view of the pacts; the 7th-century tribes are known mostly through the tradition that condemned them. In modern application, civilian populations in areas where armed factions operate have no seat where 'violation' is determined, and women and non-Muslim residents whose status is fixed by adjacent legal rules are not party to the exegetical dispute. Also outside the framing: dissenters who hold the verse universal in principle but hold that present conditions forbid its application.
% DISAPPEARANCE_RATIONALE: If the defensive-scope reading vanished overnight, states would lose a doctrinal basis for treaty relations and pluralism, treaty-protected communities would lose a scriptural shield, militant recruitment would gain an argument, and exegetical institutions would reorganize around the universalizing reading. The verse would not change; the interpretive order built on it would.
% FOUNDING_PROBLEM: Medinan treaty security: a community bound by pacts with neighboring tribes needed a rule for responding when pacts were broken and allies attacked, while preserving earlier commands to peace and its own obligations toward parties that had kept faith.
% FOUNDING_PROBLEM_CORROBORATION: Historians of early Islam, Muslim and non-Muslim, working from treaty documents, the prophetic biography, and occasion-of-revelation reports attest the Medinan treaty context independently of the benefiting parties. States attest that treaty-violating factions remain a live problem; critics attest that the doctrine now serves legitimacy needs more than the original security problem. No corroboration exists from the treaty-violating parties themselves, whose perspective the sources do not preserve.
narrative_ontology:disappearance_verdict(quran_9_5_scope__contextual_defensive, world_rearranges).
narrative_ontology:founding_problem_status(quran_9_5_scope__contextual_defensive, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(quran_9_5_scope__contextual_defensive, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(quran_9_5_scope__contextual_defensive, 'none', 1).
narrative_ontology:epsilon_provenance(quran_9_5_scope__contextual_defensive, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(quran_9_5_scope__contextual_defensive_tests).
:- end_tests(quran_9_5_scope__contextual_defensive_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.45) is moderate: the constraint concentrates force on a narrow class and preserves treaty protection for others, but the designation of 'violator' is controlled by states and commanders, and interpretive authority accrues upward. Suppression (0.52) reflects both the military enforcement the rule authorizes and the institutional pressure it places on the universalizing reading. Accessibility collapse (0.38) is low because all three readings remain live and mutually available; resistance (0.60) is high because the reading is contested from the tradition, from militant networks, and from secular critics. Theater (0.40) is moderate: states profess defensive restraint while sometimes operating under broader designation. The temporal series traces the standing arrangement across seven points of the hijri era on one shared grid: narrow application in the Medinan period, a rise with imperial expansion and the crystallization of the abrogation doctrine, a plateau through the classical and gunpowder eras, and decline in the colonial and nation-state periods as contextualist readings regained ground. The claim (tangled_rope) is authored independently of these metrics. Receipt surface: the gains of the constraint, security and interpretive authority, accrue demonstrably to the state religious establishments named in gain_flow rather than diffusely; the cost of repair (relinquishing discretion over designation) is prohibitive for the seats that could undertake it.
 *
 * PERSPECTIVAL GAP:
 *   From the state establishment's seat the reading is coordination: a rule that lets a religious polity keep its treaties and its minorities. From the classical jurist's seat the same structure is the displacement of a settled legal tradition by modern political pressure. From the treaty-violating faction's seat it is force under a procedure it does not control. From the treaty partner's seat it is protection that lasts exactly as long as someone else's judgment of the agreement holds. The engine computes these seat-wise classifications from power, exit, and role; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the seats the constraint subsidizes: integrationist states, which gain a doctrinal basis for treaty relations and pluralism; non-Muslim communities under treaty, whose protection hinges on conduct rather than creed; and Muslim minority communities, whose civic standing the reading defends. They sit toward the beneficiary end, damped further by constrained exit, since none can leave the interpretive order that fixes their standing. Treaty-violating factions are the only seats exposed to force; with trapped exit and no standing in the designation process they sit near the full-target end. Classical abrogationist jurists and militant networks bear interpretive costs without being designated targets; their directionality is high but not maximal because their institutional or social positions remain considerable.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is contested rather than clearly live: the 7th-century problem of tribal treaty breach has no exact modern analogue, yet states cite treaty-violating armed factions and the arrangement persists. The classification matters here. Reading the constraint as pure coordination would erase the asymmetric designation power; reading it as pure extraction would erase the real protection treaty partners receive. The tangled-rope claim keeps both facts visible. If the founding problem is judged dead while the disappearance verdict remains world_rearranges, the genealogy mismatch should flag the constraint for capture investigation rather than benign acceptance.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where exactly does the disagreement among the readings of 9:5 sit: in the verse''s referent, in its abrogating force, or in its standing as law?',
    'Compare the readings'' foundational axioms against the historical drift of the abrogation doctrine: if the dispute is over who ''the polytheists'' are, the readings differ in application; if over abrogation, they are logically exclusive; if over standing, only the progressive reading separates.',
    'If the disagreement is located in referent rather than abrogation, this reading could coexist with a restricted form of the universalizing reading, and the foreclosure edge recorded in reading_relations would be misplaced.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the disagreement inside the kernel.').

omega_variable(
    sibling_reading_structural_delta,
    'What would the sibling readings change structurally in this story?',
    'Author each sibling as its own constraint and compare beneficiary and victim sets: the universalizing reading expands the victim set from treaty violators to all non-submitting polytheists and shifts beneficiaries toward conquest-legitimating elites; the progressive reading suspends the verse''s legal force and drops the enforcement requirement.',
    'The delta decides whether the family''s stories are linked by influence or by foreclosure, and whether the coexistence norms protected here are protected by the reading or merely by the modern state.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'Structural delta of the sibling readings.').

omega_variable(
    treaty_violation_determination,
    'Who determines that a treaty has been violated, and by what process is that determination checked?',
    'Compare recorded determinations â the 7th-century tribes'' breach, Ottoman treaty practice, and contemporary designations of armed groups as violators â against the evidence actually weighed in each case.',
    'If determination is unilateral, the protective scope depends on the agenda setter''s discretion and the exposure of designated parties rises; if adjudicated, the coordination function is genuine across seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(treaty_violation_determination, empirical, 'Who decides what counts as a treaty violation.').

omega_variable(
    abrogation_doctrine_historicity,
    'Is the abrogation of the peace verses by 9:5 a necessity of the text, or a juristic construction that crystallized in the imperial centuries?',
    'Source-critical study of the abrogation reports and legal-historical dating of the naskh doctrine''s formulation in legal theory.',
    'If the doctrine is a later construction, the standing arrangement''s extractiveness is higher than the text requires and this reading''s genealogy strengthens; if textually grounded, this reading bears a heavier burden of proof.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(abrogation_doctrine_historicity, empirical, 'Historicity of the abrogation doctrine.').

omega_variable(
    state_sponsorship_sincerity,
    'Is state adoption of the contextual reading a commitment to coexistence, or a legitimacy device while adjacent restrictions on minorities remain in force?',
    'Compare official exegesis and constitutional commitments with measured practice on blasphemy laws, conversion, and minority rights in the same jurisdictions.',
    'If it is a legitimacy device, theater_ratio should rise, the states'' beneficiary position is partly capture, and the protected communities pay for protection they do not fully receive.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(state_sponsorship_sincerity, empirical, 'Sincerity of state sponsorship.').

omega_variable(
    defensive_authorization_boundary,
    'Does ''defensive'' cover only response to attack, or also preemption and proxy defense?',
    'Compare the reading''s use in declared self-defense operations with its use in anticipatory or extraterritorial campaigns.',
    'A broad boundary expands the victim set beyond clear treaty violators and moves the constraint toward the universalizing reading in practice while keeping its vocabulary.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(defensive_authorization_boundary, preference, 'Boundary of defensive authorization.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(quran_9_5_scope__contextual_defensive, 0, 1450).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(q9_5_contextual_tr_t0, quran_9_5_scope__contextual_defensive, theater_ratio, 0, 0.1).
narrative_ontology:measurement(q9_5_contextual_tr_t200, quran_9_5_scope__contextual_defensive, theater_ratio, 200, 0.35).
narrative_ontology:measurement(q9_5_contextual_tr_t500, quran_9_5_scope__contextual_defensive, theater_ratio, 500, 0.45).
narrative_ontology:measurement(q9_5_contextual_tr_t800, quran_9_5_scope__contextual_defensive, theater_ratio, 800, 0.5).
narrative_ontology:measurement(q9_5_contextual_tr_t1100, quran_9_5_scope__contextual_defensive, theater_ratio, 1100, 0.45).
narrative_ontology:measurement(q9_5_contextual_tr_t1300, quran_9_5_scope__contextual_defensive, theater_ratio, 1300, 0.42).
narrative_ontology:measurement(q9_5_contextual_tr_t1450, quran_9_5_scope__contextual_defensive, theater_ratio, 1450, 0.4).

% Extraction over time
narrative_ontology:measurement(q9_5_contextual_be_t0, quran_9_5_scope__contextual_defensive, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(q9_5_contextual_be_t200, quran_9_5_scope__contextual_defensive, base_extractiveness, 200, 0.58).
narrative_ontology:measurement(q9_5_contextual_be_t500, quran_9_5_scope__contextual_defensive, base_extractiveness, 500, 0.62).
narrative_ontology:measurement(q9_5_contextual_be_t800, quran_9_5_scope__contextual_defensive, base_extractiveness, 800, 0.6).
narrative_ontology:measurement(q9_5_contextual_be_t1100, quran_9_5_scope__contextual_defensive, base_extractiveness, 1100, 0.55).
narrative_ontology:measurement(q9_5_contextual_be_t1300, quran_9_5_scope__contextual_defensive, base_extractiveness, 1300, 0.5).
narrative_ontology:measurement(q9_5_contextual_be_t1450, quran_9_5_scope__contextual_defensive, base_extractiveness, 1450, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(q9_5_contextual_su_t0, quran_9_5_scope__contextual_defensive, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(q9_5_contextual_su_t200, quran_9_5_scope__contextual_defensive, suppression_requirement, 200, 0.6).
narrative_ontology:measurement(q9_5_contextual_su_t500, quran_9_5_scope__contextual_defensive, suppression_requirement, 500, 0.65).
narrative_ontology:measurement(q9_5_contextual_su_t800, quran_9_5_scope__contextual_defensive, suppression_requirement, 800, 0.62).
narrative_ontology:measurement(q9_5_contextual_su_t1100, quran_9_5_scope__contextual_defensive, suppression_requirement, 1100, 0.55).
narrative_ontology:measurement(q9_5_contextual_su_t1300, quran_9_5_scope__contextual_defensive, suppression_requirement, 1300, 0.55).
narrative_ontology:measurement(q9_5_contextual_su_t1450, quran_9_5_scope__contextual_defensive, suppression_requirement, 1450, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(quran_9_5_scope__contextual_defensive, enforcement_mechanism).
narrative_ontology:affects_constraint(quran_9_5_scope__contextual_defensive, quran_9_5_scope__abrogating_universal).
narrative_ontology:affects_constraint(quran_9_5_scope__contextual_defensive, quran_9_5_scope__progressive_synthesis).

% DUAL FORMULATION NOTE:
% The kernel quran_9_5_scope decomposes into three readings that are structurally distinct constraints, not one constraint with an interpretation parameter. Their extractiveness differs because the standing arrangement looks different from each reading's seat: the universalizing reading treats a narrow, treaty-bounded practice as a deviation from a standing obligation; this reading treats the universalized jurisprudence as an over-extension; the progressive reading treats the whole legal frame as superseded. Each reading is authored as its own story and linked here.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

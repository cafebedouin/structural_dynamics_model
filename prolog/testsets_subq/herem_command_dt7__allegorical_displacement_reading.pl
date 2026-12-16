% ============================================================================
% CONSTRAINT STORY: herem_command_dt7__allegorical_displacement_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_herem_command_dt7__allegorical_displacement_reading, []).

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
    narrative_ontology:stakeholder_non_agent/2,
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
 *   constraint_id: herem_command_dt7__allegorical_displacement_reading
 *   human_readable: Herem Command as Interior Moral Warfare (Allegorical Displacement Reading)
 *   domain: religious/biblical-hermeneutics
 *
 * SUMMARY:
 *   Deuteronomy 7 commands Israel to devote the Canaanite nations to
 *   destruction, make no covenant with them, and show them no mercy. This
 *   constraint is the allegorical_displacement_reading of that kernel: the
 *   nations are read as typological placeholders for spiritual enemies (sin,
 *   temptation, disordered desire) rather than ethnic groups, and the
 *   conquest becomes interior moral warfare. The Îµ referent is the standing
 *   arrangement under contest as this reading sees it, namely the herem
 *   command operating as a discipline over the community that holds it. By
 *   the reading's own lights nothing is extracted from any people; the only
 *   cost is the cost of formation borne by the practitioner against their own
 *   vice. The authored metrics do not simply ratify that self-description:
 *   the reading genuinely defuses a lethal warrant, and it also relocates
 *   coercion onto the self and removes the named peoples from the moral
 *   frame. This is one reading of kernel herem_command_dt7; the sibling
 *   readings are separate constraints and are not folded in here.
 *
 * KEY AGENTS:
 *   - allegorical_exegetical_tradition: agenda-setter and institutional beneficiary (institutional/mobile) â maintains and transmits the reading, collects its authority
 *   - pastoral_authorities: agenda-setter under office constraint (institutional/constrained) â administers the reading week to week
 *   - confessional_community: beneficiary (organized/constrained) â receives a usable scripture and moral vocabulary
 *   - internalizing_practitioner: primary target (powerless/identity-locked) â bears the interior warfare
 *   - indwelling_sin: non-agent typological referent (powerless/trapped) â in the reading's frame, the thing named for destruction
 *   - descendants_of_herem_subjected_peoples: excluded seat (powerless/trapped) â would object, is not in the conversation
 *   - historical_critical_exegetes: analytical observer (institutional/analytical) â documents the reading's construction without paying or collecting
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(herem_command_dt7__allegorical_displacement_reading, 0.42).
domain_priors:suppression_score(herem_command_dt7__allegorical_displacement_reading, 0.58).
domain_priors:theater_ratio(herem_command_dt7__allegorical_displacement_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(herem_command_dt7__allegorical_displacement_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(herem_command_dt7__allegorical_displacement_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(herem_command_dt7__allegorical_displacement_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(herem_command_dt7__allegorical_displacement_reading, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(herem_command_dt7__allegorical_displacement_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(herem_command_dt7__allegorical_displacement_reading, tangled_rope).
narrative_ontology:human_readable(herem_command_dt7__allegorical_displacement_reading, "Herem Command as Interior Moral Warfare (Allegorical Displacement Reading)").
narrative_ontology:topic_domain(herem_command_dt7__allegorical_displacement_reading, "religious/biblical-hermeneutics").

domain_priors:requires_active_enforcement(herem_command_dt7__allegorical_displacement_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(herem_command_dt7__allegorical_displacement_reading, '9ff3decb-21d9-49da-813c-0d21ce7e7ea1').
narrative_ontology:cs_kernel_codification('9ff3decb-21d9-49da-813c-0d21ce7e7ea1', fixed_text).
narrative_ontology:cs_authority_grounding('9ff3decb-21d9-49da-813c-0d21ce7e7ea1', lineage).
narrative_ontology:cs_interpretation_layer_present('9ff3decb-21d9-49da-813c-0d21ce7e7ea1').
narrative_ontology:cs_reading_relation('9ff3decb-21d9-49da-813c-0d21ce7e7ea1', herem_command_dt7__durable_separation_reading, influences).
narrative_ontology:cs_reading_relation('9ff3decb-21d9-49da-813c-0d21ce7e7ea1', herem_command_dt7__contextual_supersession_reading, coexists_with).
narrative_ontology:cs_axiom('9ff3decb-21d9-49da-813c-0d21ce7e7ea1', foundational, typological_referent_not_ethnic).
narrative_ontology:cs_axiom_status(typological_referent_not_ethnic, holdable).
narrative_ontology:cs_axiom_grounding('9ff3decb-21d9-49da-813c-0d21ce7e7ea1', typological_referent_not_ethnic, theological).
narrative_ontology:cs_axiom('9ff3decb-21d9-49da-813c-0d21ce7e7ea1', secondary, conquest_is_internal_moral_warfare).
narrative_ontology:cs_axiom_status(conquest_is_internal_moral_warfare, holdable).
narrative_ontology:cs_axiom_grounding('9ff3decb-21d9-49da-813c-0d21ce7e7ea1', conquest_is_internal_moral_warfare, instrumental).
narrative_ontology:cs_reference_frame('9ff3decb-21d9-49da-813c-0d21ce7e7ea1', spiritual_warfare_hermeneutic).
narrative_ontology:cs_drift_state('9ff3decb-21d9-49da-813c-0d21ce7e7ea1', contemporary_historical_critical_consensus, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('9ff3decb-21d9-49da-813c-0d21ce7e7ea1', '').
narrative_ontology:cs_kernel_id(herem_command_dt7__allegorical_displacement_reading, herem_command_dt7).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(herem_command_dt7__allegorical_displacement_reading, allegorical_exegetical_tradition).
narrative_ontology:constraint_beneficiary(herem_command_dt7__allegorical_displacement_reading, confessional_community).
narrative_ontology:constraint_victim(herem_command_dt7__allegorical_displacement_reading, internalizing_practitioner).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Maintains and transmits the convention that the herem narratives name spiritual enemies rather than peoples. Produces the commentaries, homilies, and curricula that establish the reading, and its standing depends on the text staying authoritative and usable. Individual exegetes can shift to another reading without leaving the tradition, which keeps its exposure to the constraint's costs low while its authority is bound to the canon it interprets.
narrative_ontology:constraint_stakeholder(herem_command_dt7__allegorical_displacement_reading, allegorical_exegetical_tradition, agenda_setter,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(herem_command_dt7__allegorical_displacement_reading, allegorical_exegetical_tradition, beneficiary).

% Preach and catechize from the text week to week, deciding in practice when the named nations are treated as vices and when as peoples. Their office binds them to keep the text usable for the congregation, and their credibility depends on the reading remaining plausible from the pulpit. They carry interpretive labor but not the interior cost of the warfare they preach.
narrative_ontology:constraint_stakeholder(herem_command_dt7__allegorical_displacement_reading, pastoral_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Receives a scripture it can still read aloud in worship, together with a moral vocabulary for struggle. It performs no interpretive labor and pays no direct cost, but it is bound to the tradition that supplies the reading: leaving would mean leaving the community's whole frame, not rejecting one interpretation of one passage.
narrative_ontology:constraint_stakeholder(herem_command_dt7__allegorical_displacement_reading, confessional_community, beneficiary,
    organized, generational, constrained, national).

% Turns the command inward. Temptation becomes the enemy that must be devoted to destruction without covenant and without mercy, and severity toward the self becomes the measure of loyalty. The warfare has no armistice and no external battlefield, so the cost is carried in conscience, in scrupulous attention to motive, and in the near-impossibility of self-compassion framed as obedience. Exit is not a matter of opinion: the framework is fused with the person's identity and sense of moral worth.
narrative_ontology:constraint_stakeholder(herem_command_dt7__allegorical_displacement_reading, internalizing_practitioner, payer,
    powerless, biographical, identity_locked, local).

% In the reading's own frame this is what the named nations stand for: patterns of desire and temptation marked for destruction. It has no standing to speak and no interests the reading recognizes. It is listed because the reading's entire structure is organized around it as the named target, and because treating it as the only affected party is exactly what the reading does.
narrative_ontology:constraint_stakeholder(herem_command_dt7__allegorical_displacement_reading, indwelling_sin, payer,
    powerless, immediate, trapped, local).
narrative_ontology:stakeholder_non_agent(herem_command_dt7__allegorical_displacement_reading, indwelling_sin).

% Their ancestors are the peoples named in the text. The reading re-describes that destruction as a figure of interior vice, which removes them from the moral frame without restoring anything to them. They hold no seat in the interpretive conversation, and any objection of theirs would have to enter from outside the tradition that administers the reading.
narrative_ontology:constraint_stakeholder(herem_command_dt7__allegorical_displacement_reading, descendants_of_herem_subjected_peoples, excluded,
    powerless, generational, trapped, regional).

% Analyze the text's composition and its history of interpretation. They neither carry the constraint's costs nor collect its gains; they document that the allegorical reading is a later construction imposed on material whose original referent was ethnic and territorial. Their distance is analytical rather than practical.
narrative_ontology:constraint_stakeholder(herem_command_dt7__allegorical_displacement_reading, historical_critical_exegetes, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(herem_command_dt7__allegorical_displacement_reading, allegorical_exegetical_tradition).
narrative_ontology:fixing_cost_class(herem_command_dt7__allegorical_displacement_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves a real transmission problem for a canonical community: how to keep, teach, and preach a text that commands the total destruction of named peoples without transmitting the warrant to destroy them. The allegorical reading supplies a shared convention that lets the text stay authoritative while its imperative is redirected into a domain where it can be practiced without organizing killing.
% TRANSFER_FUNCTION: Moves severity from outside to inside. The no-mercy imperative is transferred from out-groups to the practitioner's own impulses; interpretive labor and moral authority accrue to the exegetical tradition and the pastoral institution that maintain the transfer; and the named peoples' claim on moral attention is converted into edification for the community.
% ABSENT_VOICES: The peoples named in the text and their descendants, who would object to their destruction being re-described as a figure of vice, are absent by the reading's structure rather than by accident: they have no seat in the interpretive conversation. Also absent are practitioners who experience the internalized warfare as harm (scrupulosity, self-punishment) rather than formation; their testimony circulates mostly outside the tradition's own channels.
% DISAPPEARANCE_RATIONALE: If the allegorical reading vanished overnight, the community would face the literal imperative directly: it would move toward separationist literalism, toward supersessionist rejection, or toward abandoning the canon's normative authority. Preaching, catechesis, and the interior disciplines built on the reading would reorganize around that forced choice.
% FOUNDING_PROBLEM: How can a community that holds a canonical text commanding the annihilation of named peoples transmit, teach, and revere it without endorsing annihilation?
% FOUNDING_PROBLEM_CORROBORATION: The exegetical tradition attests the problem and claims to solve it, but it is a benefiting party. Outside that set: historical-critical exegetes attest the problem's reality while disputing that allegory solves it rather than displacing it, and post-Holocaust and decolonial theologians attest that the allegorical solution leaves the text's violent authority structurally intact. No party outside the benefiting set attests that the reading actually resolves the problem instead of relocating it.
narrative_ontology:disappearance_verdict(herem_command_dt7__allegorical_displacement_reading, world_rearranges).
narrative_ontology:founding_problem_status(herem_command_dt7__allegorical_displacement_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(herem_command_dt7__allegorical_displacement_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(herem_command_dt7__allegorical_displacement_reading, 'none', 1).
narrative_ontology:epsilon_provenance(herem_command_dt7__allegorical_displacement_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(herem_command_dt7__allegorical_displacement_reading_tests).
:- end_tests(herem_command_dt7__allegorical_displacement_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.42) is the extraction of the arrangement as this reading operates it, not of a literal conquest: it is carried by the practitioner's internalized severity and by the moral displacement of the named peoples' claim. It is moderate rather than high because the reading also genuinely prevents harm by redirecting an imperative that, read literally, organizes killing. Suppression (0.58) exceeds extraction because the reading operates through canon authority and identity fusion rather than argument alone: alternatives exist in principle (secular frames, other readings, leaving) but are costly to take, and the no-mercy clause applies to the self's own objections. Theater (0.32) is moderate: the reading does real work, but exegetical elaboration accumulates well past any operational content, especially where the text commands nothing external. Accessibility collapse (0.48) is middling: alternatives do not vanish, but once the warfare frame is internalized, self-compassion is re-described as disloyalty, closing exits that would otherwise be obvious. Resistance (0.40) is real but unorganized, coming from practitioners who experience the frame as harm, from exegetes who call it eisegesis, and from descendants of the peoples named. The claimed type is tangled_rope, authored independently of these values: a genuine coordination function and a genuine asymmetric burden run through the same structure. The identity_coordination coordination type is declared for the Boltzmann analysis, with the standing caveat that identity narratives are the most common cover story for extraction; here the identity work is real, but it does not excuse the asymmetry.
 *
 * PERSPECTIVAL GAP:
 *   From the tradition's seat the constraint is a mercy: it saves the text from being read as a warrant for massacre and saves the community from choosing between its scripture and its conscience. From the practitioner's seat the same structure is a permanent internal front with no negotiated settlement, because the enemy is indistinguishable from the self that fights it. From the excluded seat of the named peoples' descendants it is a second dispossession: first the destruction, then the re-description of the destruction as edification. The engine computes these divergences from the declared structure; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The exegetical tradition sits near the beneficiary end: it collects authority from the reading and can switch readings at low cost, which keeps it mobile rather than locked. The pastoral authorities are agenda-setters constrained by office, so they sit nearer the middle: they administer the constraint without carrying its interior cost. The confessional community benefits and is constrained, so it sits low but not at the extreme. The internalizing practitioner is the target: powerless, identity-locked, and paying in conscience, which pushes directionality toward the full-target end and keeps it there, since the lock prevents the damping that mobility would supply. The excluded descendants collect nothing and are trapped, but they are not the extraction's operational target within this reading, so their position is a moral exposure rather than a mechanical one. The exegetes are analytical and neutral.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading's mandate is to reconcile canon with conscience. That mandate is not dead, but it has atrophied in a specific way: where the community no longer faces the literal imperative as a live military program, the allegorical machinery is maintained partly by exegetical inertia while its productive function narrows to the interior discipline. The receipt surface reflects this honestly: the fixing cost is prohibitive for whoever could change it, and the gains are diffuse enough across the community that the cell reads piton-side. That is a real signal about the modern operation, and piton drift remains possible. The claim is still tangled_rope because the coordination function is live and the extraction is asymmetric and concentrated on a locked seat. The classification's job here is to prevent two mislabelings: calling the reading pure coordination ('we read it spiritually, so nothing is extracted') when the extraction has merely changed address to the practitioner's conscience and to the moral standing of the peoples named, and calling it pure extraction when it does in fact keep an annihilation warrant from being transmitted as an annihilation program.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_herem_command_dt7_reading_relations,
    'This constraint is the allegorical_displacement_reading of kernel herem_command_dt7, one of three declared readings. What would a sibling reading change structurally, and where is the disagreement actually located?',
    'Comparative exegesis of each reading''s treatment of the same verses, testing whether the readings'' claims are about the same object (referent), about whether it binds (normative force), or about when it binds (temporal scope).',
    'durable_separation_reading would restore an ethnic referent and a bounded-community mandate while keeping the command binding; contextual_supersession_reading would keep the ethnic referent but remove the binding force. If the disagreement is referential, the readings can be layered inside one framework (a literal sense plus a spiritual sense). If it is about force or scope, they are competing and displace one another. This is what decides whether this reading forecloses or coexists with its siblings.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_herem_command_dt7_reading_relations, conceptual, 'Where the three readings of herem_command_dt7 actually disagree.').

omega_variable(
    typological_referent_primary_or_layered,
    'Are the ''nations'' of Deuteronomy 7 typological placeholders with no ethnic referent, or is the typological sense a second layer resting on a literal sense that remains the text''s primary meaning?',
    'Historical-critical analysis of Deuteronomy 7''s composition and semantic range, combined with the history of interpretation: did allegorical readers deny the literal referent or subordinate it?',
    'If the typological sense displaces the ethnic referent entirely, the constraint has zero interethnic extractiveness as the reading claims. If it is layered, the ethnic referent remains operative and the constraint retains a literal victim class beneath the spiritual one, which would raise Îµ substantially.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(typological_referent_primary_or_layered, empirical, 'Whether the allegorical sense displaces or layers over the literal referent.').

omega_variable(
    internalized_warfare_net_effect,
    'Does the internalized moral warfare produce net harm (scrupulosity, self-punishment, depressive severity) or net benefit (moral formation, meaning, self-governance) for the practitioners it governs?',
    'Empirical study of scrupulosity and religious-OCD outcomes among practitioners formed by warfare imagery, compared with practitioners formed by non-militarized moral frameworks.',
    'Net harm would move the practitioner seat toward the full-target end and would support a snare-leaning classification. Net benefit would support rope. The authored metrics currently split the difference at 0.42.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(internalized_warfare_net_effect, empirical, 'Whether internalized warfare extracts from or forms the practitioner.').

omega_variable(
    allegory_authority_protection,
    'Does the allegorical reading dissolve the violent command''s force, or does it protect the canon''s authority from moral critique by rendering the violence figurative?',
    'Compare communities that adopted allegorical readings with communities that adopted explicit moral rejection of the text: does canonical authority survive in each, and at what cost?',
    'If the reading protects authority, the exegetical tradition is the seat that captures the constraint''s gains. If it dissolves force, the receipt is genuinely diffuse and the claimed type should move toward rope. The authored gain_flow follows the first reading, with low confidence.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(allegory_authority_protection, conceptual, 'Whether allegory defuses the text or shields its authority.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(herem_command_dt7__allegorical_displacement_reading, 200, 2000).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(here_tr_t200, herem_command_dt7__allegorical_displacement_reading, theater_ratio, 200, 0.12).
narrative_ontology:measurement(here_tr_t400, herem_command_dt7__allegorical_displacement_reading, theater_ratio, 400, 0.16).
narrative_ontology:measurement(here_tr_t700, herem_command_dt7__allegorical_displacement_reading, theater_ratio, 700, 0.22).
narrative_ontology:measurement(here_tr_t1100, herem_command_dt7__allegorical_displacement_reading, theater_ratio, 1100, 0.3).
narrative_ontology:measurement(here_tr_t1600, herem_command_dt7__allegorical_displacement_reading, theater_ratio, 1600, 0.3).
narrative_ontology:measurement(here_tr_t2000, herem_command_dt7__allegorical_displacement_reading, theater_ratio, 2000, 0.32).

% Extraction over time
narrative_ontology:measurement(here_be_t200, herem_command_dt7__allegorical_displacement_reading, base_extractiveness, 200, 0.34).
narrative_ontology:measurement(here_be_t400, herem_command_dt7__allegorical_displacement_reading, base_extractiveness, 400, 0.36).
narrative_ontology:measurement(here_be_t700, herem_command_dt7__allegorical_displacement_reading, base_extractiveness, 700, 0.42).
narrative_ontology:measurement(here_be_t1100, herem_command_dt7__allegorical_displacement_reading, base_extractiveness, 1100, 0.46).
narrative_ontology:measurement(here_be_t1600, herem_command_dt7__allegorical_displacement_reading, base_extractiveness, 1600, 0.44).
narrative_ontology:measurement(here_be_t2000, herem_command_dt7__allegorical_displacement_reading, base_extractiveness, 2000, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(here_su_t200, herem_command_dt7__allegorical_displacement_reading, suppression_requirement, 200, 0.38).
narrative_ontology:measurement(here_su_t400, herem_command_dt7__allegorical_displacement_reading, suppression_requirement, 400, 0.48).
narrative_ontology:measurement(here_su_t700, herem_command_dt7__allegorical_displacement_reading, suppression_requirement, 700, 0.62).
narrative_ontology:measurement(here_su_t1100, herem_command_dt7__allegorical_displacement_reading, suppression_requirement, 1100, 0.72).
narrative_ontology:measurement(here_su_t1600, herem_command_dt7__allegorical_displacement_reading, suppression_requirement, 1600, 0.66).
narrative_ontology:measurement(here_su_t2000, herem_command_dt7__allegorical_displacement_reading, suppression_requirement, 2000, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(herem_command_dt7__allegorical_displacement_reading, identity_coordination).
narrative_ontology:affects_constraint(herem_command_dt7__allegorical_displacement_reading, herem_command_dt7__durable_separation_reading).
narrative_ontology:affects_constraint(herem_command_dt7__allegorical_displacement_reading, herem_command_dt7__contextual_supersession_reading).

% DUAL FORMULATION NOTE:
% Constraint family herem_command_dt7 decomposes into three readings of one kernel. This story is the allegorical_displacement_reading (spiritual referent, binding force retained). durable_separation_reading keeps the ethnic referent and the binding force; contextual_supersession_reading keeps the ethnic referent and drops the binding force. Îµ differs across them because the referent and the victim set differ: this reading authors Îµ for the interior discipline and the moral displacement, the separation reading for communal boundary enforcement, the supersession reading for a historically bounded mandate. They are linked rather than merged because the Îµ-invariance test fails for any single story: measured by interethnic extraction the constraint reads near zero here and high for the siblings, which means the label covers more than one constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

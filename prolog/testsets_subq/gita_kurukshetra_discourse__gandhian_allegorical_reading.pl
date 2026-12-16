% ============================================================================
% CONSTRAINT STORY: gita_kurukshetra_discourse__gandhian_allegorical_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gita_kurukshetra_discourse__gandhian_allegorical_reading, []).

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
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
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
 *   constraint_id: gita_kurukshetra_discourse__gandhian_allegorical_reading
 *   human_readable: Gandhian Allegorical Reading of the Kurukshetra Discourse
 *   domain: religious/textual-hermeneutics/ethical-philosophy
 *
 * SUMMARY:
 *   The Bhagavad Gita's frame is a battlefield: Arjuna refuses to fight and
 *   Krishna answers him. What the frame means is a contested kernel, and this
 *   story is one reading of it: the Gandhian allegorical reading, in which
 *   Kurukshetra is the field of inner struggle and the violence the text
 *   addresses is spiritual rather than physical. Under this reading the caste
 *   order the text assumes loses its divine mandate, physical war is
 *   repudiated, ahimsa becomes the supreme principle, and interpretive
 *   authority moves from hereditary Sanskrit commentators to individual moral
 *   conscience. The reading genuinely coordinates: it lets people committed
 *   to nonviolence keep a martial canon, and it opens the text to readers
 *   without Sanskrit or priestly standing. It also extracts: the moral
 *   urgency of caste and of war suffering is translated into inner
 *   discipline, and interpretive authority and prestige accrue to the small
 *   community that administers the reading. Per the epsilon-invariance
 *   principle, epsilon here is indexed to this reading alone (OQ-26): the
 *   referent is the standing arrangement under contest as this reading sees
 *   it, and the sibling readings are separate constraints with their own
 *   epsilon, not angles on this one.
 *
 * KEY AGENTS:
 *   - gandhian_interpretive_community: agenda setter (organized/mobile) - administers the reading and collects its authority
 *   - individual_conscience_readers: beneficiary (moderate/constrained) - gains unmediated access to the text
 *   - nonviolent_movement_networks: beneficiary (organized/mobile) - borrows the reading without bearing its cost
 *   - dalit_anticaste_interpreters: payer (powerless/identity_locked) - bears the spiritualization of caste
 *   - orthodox_brahminical_commentators: payer (organized/constrained) - loses interpretive monopoly
 *   - victims_of_communal_and_state_violence: payer (powerless/trapped) - has material injury recast as inner struggle
 *   - hermeneutics_scholars: analytical observer (analytical/analytical) - can compare the readings without cost
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gita_kurukshetra_discourse__gandhian_allegorical_reading, 0.42).
domain_priors:suppression_score(gita_kurukshetra_discourse__gandhian_allegorical_reading, 0.4).
domain_priors:theater_ratio(gita_kurukshetra_discourse__gandhian_allegorical_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gita_kurukshetra_discourse__gandhian_allegorical_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(gita_kurukshetra_discourse__gandhian_allegorical_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(gita_kurukshetra_discourse__gandhian_allegorical_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gita_kurukshetra_discourse__gandhian_allegorical_reading, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(gita_kurukshetra_discourse__gandhian_allegorical_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gita_kurukshetra_discourse__gandhian_allegorical_reading, tangled_rope).
narrative_ontology:human_readable(gita_kurukshetra_discourse__gandhian_allegorical_reading, "Gandhian Allegorical Reading of the Kurukshetra Discourse").
narrative_ontology:topic_domain(gita_kurukshetra_discourse__gandhian_allegorical_reading, "religious/textual-hermeneutics/ethical-philosophy").

domain_priors:requires_active_enforcement(gita_kurukshetra_discourse__gandhian_allegorical_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gita_kurukshetra_discourse__gandhian_allegorical_reading, 'f8b77d28-1944-4559-81d9-8fe4ab7f1895').
narrative_ontology:cs_kernel_codification('f8b77d28-1944-4559-81d9-8fe4ab7f1895', fixed_text).
narrative_ontology:cs_authority_grounding('f8b77d28-1944-4559-81d9-8fe4ab7f1895', practice).
narrative_ontology:cs_interpretation_layer_present('f8b77d28-1944-4559-81d9-8fe4ab7f1895').
narrative_ontology:cs_reading_relation('f8b77d28-1944-4559-81d9-8fe4ab7f1895', gita_kurukshetra_discourse__orthodox_literal_reading, influences).
narrative_ontology:cs_reading_relation('f8b77d28-1944-4559-81d9-8fe4ab7f1895', gita_kurukshetra_discourse__universalist_devotional_reading, coexists_with).
narrative_ontology:cs_axiom('f8b77d28-1944-4559-81d9-8fe4ab7f1895', foundational, ahimsa_parama_dharma).
narrative_ontology:cs_axiom_status(ahimsa_parama_dharma, holdable).
narrative_ontology:cs_axiom_grounding('f8b77d28-1944-4559-81d9-8fe4ab7f1895', ahimsa_parama_dharma, deontological).
narrative_ontology:cs_axiom('f8b77d28-1944-4559-81d9-8fe4ab7f1895', foundational, kurukshetra_as_inner_battlefield).
narrative_ontology:cs_axiom_status(kurukshetra_as_inner_battlefield, holdable).
narrative_ontology:cs_axiom_grounding('f8b77d28-1944-4559-81d9-8fe4ab7f1895', kurukshetra_as_inner_battlefield, conventional).
narrative_ontology:cs_axiom('f8b77d28-1944-4559-81d9-8fe4ab7f1895', secondary, conscience_over_priestly_authority).
narrative_ontology:cs_axiom_status(conscience_over_priestly_authority, holdable).
narrative_ontology:cs_axiom_grounding('f8b77d28-1944-4559-81d9-8fe4ab7f1895', conscience_over_priestly_authority, deontological).
narrative_ontology:cs_reference_frame('f8b77d28-1944-4559-81d9-8fe4ab7f1895', inner_battlefield_of_moral_conscience).
narrative_ontology:cs_drift_state('f8b77d28-1944-4559-81d9-8fe4ab7f1895', contemporary_anticaste_and_hindutva_reception, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('f8b77d28-1944-4559-81d9-8fe4ab7f1895', '').
narrative_ontology:cs_kernel_id(gita_kurukshetra_discourse__gandhian_allegorical_reading, gita_kurukshetra_discourse).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gita_kurukshetra_discourse__gandhian_allegorical_reading, gandhian_interpretive_community).
narrative_ontology:constraint_beneficiary(gita_kurukshetra_discourse__gandhian_allegorical_reading, individual_conscience_readers).
narrative_ontology:constraint_beneficiary(gita_kurukshetra_discourse__gandhian_allegorical_reading, nonviolent_movement_networks).
narrative_ontology:constraint_victim(gita_kurukshetra_discourse__gandhian_allegorical_reading, dalit_anticaste_interpreters).
narrative_ontology:constraint_victim(gita_kurukshetra_discourse__gandhian_allegorical_reading, orthodox_brahminical_commentators).
narrative_ontology:constraint_victim(gita_kurukshetra_discourse__gandhian_allegorical_reading, victims_of_communal_and_state_violence).
narrative_ontology:constraint_vindicates(gita_kurukshetra_discourse__gandhian_allegorical_reading, ahimsa_supreme_dharma).
narrative_ontology:constraint_vindicates(gita_kurukshetra_discourse__gandhian_allegorical_reading, conscience_based_hermeneutics).
narrative_ontology:constraint_vindicates(gita_kurukshetra_discourse__gandhian_allegorical_reading, nonviolence_as_political_method).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the reading: the commentaries and the Gujarati paraphrase, the ashram pedagogy that trains readers, the publishing houses that circulate the text, and the movement's moral spokespeople. They decide what counts as a faithful reading and in return collect interpretive authority, moral prestige, and a place in the nationalist canon. Any individual can read differently and walk away; the community's standing is bound to the reading remaining authoritative.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__gandhian_allegorical_reading, gandhian_interpretive_community, agenda_setter,
    organized, generational, mobile, national).

% Ordinary readers without Sanskrit, women, and members of castes barred from priestly learning receive a route into the text that does not pass through a Brahmin intermediary. They gain moral vocabulary for their own conduct and the dignity of being addressed as moral agents. Their constraint is that the vocabulary arrives already shaped by the Gandhian frame: alternative readings exist in print but not in the settings where they learned to read the text at all.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__gandhian_allegorical_reading, individual_conscience_readers, beneficiary,
    moderate, biographical, constrained, regional).

% Pacifist and anti-colonial movements outside India borrow the reading as a template for turning a martial canon toward nonviolence. They gain legitimacy and a trans-local moral vocabulary without administering anything. They bear almost none of the reading's cost and can switch to another text whenever it suits them.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__gandhian_allegorical_reading, nonviolent_movement_networks, beneficiary,
    organized, generational, mobile, continental).

% Read the same text from the position the reading's spiritualization passes over. For them the Gita's social teaching is not dissolved by allegory: the caste order the text assumes continued to organize their lives while the reading announced that the real battle was inner. Ambedkar's public rejection of the text and the anticaste hermeneutics that followed are the standing counter-claim. They cannot exit: the text and its readings are part of the social world they must live in.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__gandhian_allegorical_reading, dalit_anticaste_interpreters, payer,
    powerless, generational, identity_locked, national).

% Hereditary Sanskrit commentators whose authority over the text's meaning is displaced when a vernacular, conscience-based reading becomes the national one. What they lose is interpretive monopoly and ritual patronage, not livelihood outright. They can contest the reading in scholarly venues, but the public authority they held does not come back by winning an argument.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__gandhian_allegorical_reading, orthodox_brahminical_commentators, payer,
    organized, generational, constrained, regional).

% People who have endured physical violence in war and communal conflict. The claim that violence is spiritual rather than physical can be heard as a claim about them rather than by them: their injuries become figures for an inner struggle. They carry the cost of having material claims translated into moral instruction, hold no seat in the interpretive conversation, and cannot exit the consequences.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__gandhian_allegorical_reading, victims_of_communal_and_state_violence, payer,
    powerless, biographical, trapped, regional).

% Reconstruct what the text says and what its commentators said. They neither collect the reading's authority nor bear its costs, and they can set the Gandhian reading beside the Sanskrit commentarial tradition and beside the other readings of the same kernel.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__gandhian_allegorical_reading, hermeneutics_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(gita_kurukshetra_discourse__gandhian_allegorical_reading, gandhian_interpretive_community).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves a genuine problem for readers committed to nonviolence who hold a martial text as authoritative: it supplies a reading under which the war is about the self, so the poem can be loved without endorsing killing, and it supplies an access route for people without Sanskrit or priestly standing.
% TRANSFER_FUNCTION: Moves interpretive authority from hereditary Sanskrit commentators to individual moral conscience and to the vernacular interpreters who teach it; moves moral legitimacy from ritual duty and warrior dharma to ahimsa; and moves the moral meaning of caste and war suffering into the register of inner struggle, where the reader's own discipline rather than social repair is the answer.
% ABSENT_VOICES: Women readers are addressed by the reading but hold no seat in the Gandhian interpretive institutions that administer it; Muslim and Sikh interlocutors in the independence-era debates would contest the elevation of the Gita as the national moral text; and the Sanskrit commentarial tradition's own dissenters are absent from the vernacular canon the reading assembles.
% DISAPPEARANCE_RATIONALE: If the reading vanished overnight, the nationalist canon would have to be rebuilt around a different Gita, the Gandhian institutions would lose one of their founding warrants, readers committed to nonviolence would either drop the text or adopt another reading, and the orthodox reading would recover public ground. The text would not change; the arrangements governing who may interpret it would.
% FOUNDING_PROBLEM: How can a canonical text that narrates a righteous war and assumes a caste-ordered society be held as authoritative by people committed to nonviolence and to the moral equality of readers?
% FOUNDING_PROBLEM_CORROBORATION: B. R. Ambedkar's critique of the Gita attests the problem from outside the benefiting set, arguing that the text's social teaching is not dissolved by allegory; orthodox commentators attest it from the opposite side, denying that the allegorical reading is faithful to the text's own frame. Testimony from inside the Gandhian community is self-serving, so the external attestations carry the weight.
narrative_ontology:disappearance_verdict(gita_kurukshetra_discourse__gandhian_allegorical_reading, world_rearranges).
narrative_ontology:founding_problem_status(gita_kurukshetra_discourse__gandhian_allegorical_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gita_kurukshetra_discourse__gandhian_allegorical_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gita_kurukshetra_discourse__gandhian_allegorical_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gita_kurukshetra_discourse__gandhian_allegorical_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gita_kurukshetra_discourse__gandhian_allegorical_reading_tests).
:- end_tests(gita_kurukshetra_discourse__gandhian_allegorical_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.42) because the reading's costs are real but indirect: it does not seize anything, it redirects attention and authority, and the people who pay most are not the people who transact with it. Suppression is 0.40: the reading does not coerce, but it occupied public and curricular space for decades and made the literal-caste reading socially costly to voice. Theater is 0.28 - the moral work is partly genuine and partly the reproduction of a canon and a set of institutions that would continue without the moral work. Accessibility collapse is low (0.38) because alternative readings stay in print and in practice. Resistance is 0.55 because both the anticaste and the orthodox counter-readings are live and articulate. The temporal series runs on one shared grid so no metric is silently backfilled. The arc: extraction and enforcement rise from the 1920s through the 1960s as the reading becomes first the nationalist and then the pedagogical Gita, plateau in the 1980s, and erode slowly as Dalit assertion and Hindutva reception displace it. The rise in suppression_requirement is an enforcement-capacity story rather than an extraction story: the reading's institutional backing grew faster than what it delivered. Receipt: the gains - interpretive authority, moral prestige, institutional position - land with the Gandhian interpretive community, so gain_flow names that seat rather than 'diffuse'; the deflection of caste critique may also benefit the wider caste order, but that benefit is a by-product, not the seat where the extraction lands.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the arrangement is a moral achievement that rescued a beloved text for nonviolence and gave ordinary people a voice in it. From the Dalit seat the same structure is a spiritualization that leaves the material order intact while declaring it dissolved. From the orthodox seat it is a vernacular usurpation dressed as conscience. From the war-affected seat it is a translation of injury into instruction. The engine computes these seat-level classifications from power, exit and role; I do not author them here.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary declarations cover the Gandhian community (administers and collects), ordinary readers (receive access), and nonviolent networks (receive a template): these sit toward the beneficiary end. The victim declarations cover the Dalit interpreters (powerless, identity_locked - nearest full target), the war-affected (powerless, trapped - also near full target), and the orthodox commentators (organized, constrained - intermediate, since they keep scholarly standing but lose public authority). The asymmetry is not in the number of paying seats but in what they pay: the powerless seats bear material and epistemic costs with no exit, while the orthodox seat bears a status cost with real but constrained mobility. The observer seat neither collects nor pays.
 *
 * MANDATROPHY ANALYSIS:
 *   Mandatrophy is in question but not established. The founding problem - reconciling a martial canon with nonviolence, and making the text available without priestly mediation - is not dead; it is contested, because the parties disagree about whether the allegory solves it or evades it. What has clearly declined is the reading's authority, not its function, and authority decline alone is not mandatrophy. If the allegory were shown to be a purely modern projection onto a text that means something else, the constraint would drift toward theatrical maintenance of a mandate nobody needs; the kernel-location omega holds that question open rather than settling it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_gita_kurukshetra_reading_location,
    'This constraint is one reading (gandhian_allegorical_reading) of kernel gita_kurukshetra_discourse: is the Kurukshetra frame narrative an allegory of the inner struggle, or a historical war whose moral problem is dharmic duty? The sibling readings (orthodox_literal_reading, universalist_devotional_reading) resolve the same kernel differently.',
    'Comparative reading of the Sanskrit frame story, the commentarial tradition (Shankara, Ramanuja, Madhva) and the modern vernacular interpreters, together with the historical question of what Gandhi himself took the text to be doing.',
    'If the allegorical reading is not a defensible reading of the kernel, the constraint''s coordination function collapses into appropriation and its extractiveness rises; if it is defensible, part of the measured extraction is the price of the coordination itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_gita_kurukshetra_reading_location, conceptual, 'Kernel gita_kurukshetra_discourse, reading gandhian_allegorical_reading; the disagreement with siblings is located in the ontological status of the battlefield frame, which decides whether the text''s ethics is about inner discipline or dharmic war.').

omega_variable(
    spiritualization_of_material_violence,
    'Does the claim that violence is spiritual rather than physical reduce violence by turning actors inward, or does it obscure the material violence borne by people who have no inner-struggle option?',
    'Compare material outcomes for caste-oppressed and war-affected communities where the allegorical reading dominated against those where it did not, and read the anticaste hermeneutics against the Gandhian literature.',
    'If the reading obscures more than it reduces, extractiveness is higher than measured and the powerless victim seats carry more weight; if it reduces violence, most of the extraction is the cost of a working coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(spiritualization_of_material_violence, empirical, 'Whether the allegory''s spiritualization of violence is protective or obscuring.').

omega_variable(
    gandhian_caste_ambivalence,
    'Does the reading actually exit caste hierarchy, given Gandhi''s long defense of varnashrama and the caste composition of the institutions that teach the reading?',
    'Archival work on Gandhi''s writings on varnashrama and untouchability across periods, plus the social composition of ashram and Congress leadership.',
    'If the reading retains caste hierarchy while declaring its divine mandate void, the ''caste exits'' delta is nominal and the beneficiaries array should shift toward caste-Hindu institutions generally rather than the Gandhian community narrowly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gandhian_caste_ambivalence, empirical, 'Whether the reading''s anticaste claim is structural or rhetorical.').

omega_variable(
    ahimsa_supremacy_grounding,
    'Is ahimsa as supreme principle a reading of the Gita or an import from Jain, Buddhist and Vaishnava sources that the reading projects onto the text?',
    'Philological comparison of the text''s own uses of himsa and dharma against the sources Gandhi acknowledged reading (Tolstoy, Ruskin, the commentarial tradition, Jain interlocutors in Gujarat).',
    'If imported, the reading is less a coordination device for the text than a coordination device for modern moral commitments using the text, which redistributes the constraint''s beneficiaries.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ahimsa_supremacy_grounding, conceptual, 'Whether ahimsa''s supremacy is intrinsic to the text or brought to it.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gita_kurukshetra_discourse__gandhian_allegorical_reading, 1925, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gita_gandhian_tr_t1925, gita_kurukshetra_discourse__gandhian_allegorical_reading, theater_ratio, 1925, 0.12).
narrative_ontology:measurement(gita_gandhian_tr_t1945, gita_kurukshetra_discourse__gandhian_allegorical_reading, theater_ratio, 1945, 0.18).
narrative_ontology:measurement(gita_gandhian_tr_t1965, gita_kurukshetra_discourse__gandhian_allegorical_reading, theater_ratio, 1965, 0.26).
narrative_ontology:measurement(gita_gandhian_tr_t1985, gita_kurukshetra_discourse__gandhian_allegorical_reading, theater_ratio, 1985, 0.32).
narrative_ontology:measurement(gita_gandhian_tr_t2005, gita_kurukshetra_discourse__gandhian_allegorical_reading, theater_ratio, 2005, 0.3).
narrative_ontology:measurement(gita_gandhian_tr_t2025, gita_kurukshetra_discourse__gandhian_allegorical_reading, theater_ratio, 2025, 0.28).

% Extraction over time
narrative_ontology:measurement(gita_gandhian_be_t1925, gita_kurukshetra_discourse__gandhian_allegorical_reading, base_extractiveness, 1925, 0.26).
narrative_ontology:measurement(gita_gandhian_be_t1945, gita_kurukshetra_discourse__gandhian_allegorical_reading, base_extractiveness, 1945, 0.36).
narrative_ontology:measurement(gita_gandhian_be_t1965, gita_kurukshetra_discourse__gandhian_allegorical_reading, base_extractiveness, 1965, 0.44).
narrative_ontology:measurement(gita_gandhian_be_t1985, gita_kurukshetra_discourse__gandhian_allegorical_reading, base_extractiveness, 1985, 0.46).
narrative_ontology:measurement(gita_gandhian_be_t2005, gita_kurukshetra_discourse__gandhian_allegorical_reading, base_extractiveness, 2005, 0.44).
narrative_ontology:measurement(gita_gandhian_be_t2025, gita_kurukshetra_discourse__gandhian_allegorical_reading, base_extractiveness, 2025, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(gita_gandhian_su_t1925, gita_kurukshetra_discourse__gandhian_allegorical_reading, suppression_requirement, 1925, 0.18).
narrative_ontology:measurement(gita_gandhian_su_t1945, gita_kurukshetra_discourse__gandhian_allegorical_reading, suppression_requirement, 1945, 0.32).
narrative_ontology:measurement(gita_gandhian_su_t1965, gita_kurukshetra_discourse__gandhian_allegorical_reading, suppression_requirement, 1965, 0.45).
narrative_ontology:measurement(gita_gandhian_su_t1985, gita_kurukshetra_discourse__gandhian_allegorical_reading, suppression_requirement, 1985, 0.46).
narrative_ontology:measurement(gita_gandhian_su_t2005, gita_kurukshetra_discourse__gandhian_allegorical_reading, suppression_requirement, 2005, 0.43).
narrative_ontology:measurement(gita_gandhian_su_t2025, gita_kurukshetra_discourse__gandhian_allegorical_reading, suppression_requirement, 2025, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gita_kurukshetra_discourse__gandhian_allegorical_reading, identity_coordination).
narrative_ontology:affects_constraint(gita_kurukshetra_discourse__gandhian_allegorical_reading, gita_kurukshetra_discourse__orthodox_literal_reading).
narrative_ontology:affects_constraint(gita_kurukshetra_discourse__gandhian_allegorical_reading, gita_kurukshetra_discourse__universalist_devotional_reading).

% DUAL FORMULATION NOTE:
% One colloquial claim ('what Kurukshetra means') decomposed into three readings, each with its own epsilon, beneficiary and victim structure. This reading's epsilon is moderate because it both coordinates (nonviolence plus vernacular access) and extracts (spiritualization of caste and war suffering); the orthodox literal reading's epsilon runs higher for caste-oppressed readers and lower for warrior-caste beneficiaries. Linking the readings rather than averaging them preserves epsilon-invariance.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

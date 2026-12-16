% ============================================================================
% CONSTRAINT STORY: gita_kurukshetra_discourse__orthodox_literal_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gita_kurukshetra_discourse__orthodox_literal_reading, []).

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
 *   constraint_id: gita_kurukshetra_discourse__orthodox_literal_reading
 *   human_readable: Orthodox Literal Reading of the Gita's Kurukshetra Discourse: Varnashrama Duty and Dharmic War
 *   domain: religious/textual-hermeneutics/ethical-philosophy
 *
 * SUMMARY:
 *   One kernel, several readings: the Kurukshetra dialogue of the Bhagavad
 *   Gita is a single persisting commitment that different communities read
 *   differently, and each reading instantiates a different constraint. This
 *   story authors the orthodox literal reading. On it, Arjuna's collapse
 *   before battle is answered by Krishna's disclosure that the self is
 *   immortal, that the four varnas were brought forth by the divine, and that
 *   a warrior must perform his own dharma rather than renounce action out of
 *   grief. The text therefore mandates caste-based duty, reserves the
 *   interpretive seat to the Brahminical lineage, and legitimates violence
 *   when it is dharmic war. The referent for extractiveness is the standing
 *   arrangement this reading authorizes - the varna order and the warrior
 *   ethic as they have actually operated - not the reading's account of
 *   itself. The sibling readings are other constraints from the same verses,
 *   with different extractiveness and different victim sets; they are linked
 *   in network.affects_constraints and recorded in the omegas, not folded
 *   into this classification.
 *
 * KEY AGENTS:
 *   - krishna_teacher: divine speaker (powerful/universal) - confers the text's authority and sets the frame
 *   - brahmin_interpretive_class: agenda setter and primary beneficiary (institutional/constrained) - holds the interpretive monopoly
 *   - kshatriya_ruling_elite: beneficiary (powerful/constrained) - receives the warrant for rule and for war
 *   - arjuna_addressee: dual seat (powerful/identity_locked) - the warrior the counsel binds and relieves
 *   - shudra_laboring_orders: primary target (powerless/trapped) - birth-assigned service with no Vedic access
 *   - avarna_outcastes: primary target (powerless/trapped) - outside the varna scheme entirely
 *   - war_slain_kshatriyas: target (moderate/trapped) - the dead of dharmic war
 *   - women_bound_to_dependent_dharma: target (powerless/trapped) - dependent dharma, no seat in the dialogue
 *   - rival_sramana_contesters: excluded (organized/mobile) - the contemporaneous ahimsa and anti-varna critique
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gita_kurukshetra_discourse__orthodox_literal_reading, 0.6).
domain_priors:suppression_score(gita_kurukshetra_discourse__orthodox_literal_reading, 0.55).
domain_priors:theater_ratio(gita_kurukshetra_discourse__orthodox_literal_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gita_kurukshetra_discourse__orthodox_literal_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(gita_kurukshetra_discourse__orthodox_literal_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(gita_kurukshetra_discourse__orthodox_literal_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gita_kurukshetra_discourse__orthodox_literal_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(gita_kurukshetra_discourse__orthodox_literal_reading, resistance, 0.48).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gita_kurukshetra_discourse__orthodox_literal_reading, tangled_rope).
narrative_ontology:human_readable(gita_kurukshetra_discourse__orthodox_literal_reading, "Orthodox Literal Reading of the Gita's Kurukshetra Discourse: Varnashrama Duty and Dharmic War").
narrative_ontology:topic_domain(gita_kurukshetra_discourse__orthodox_literal_reading, "religious/textual-hermeneutics/ethical-philosophy").

domain_priors:requires_active_enforcement(gita_kurukshetra_discourse__orthodox_literal_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gita_kurukshetra_discourse__orthodox_literal_reading, '23c6b3c2-8cf5-4d02-8a75-e4e2c9124a75').
narrative_ontology:cs_kernel_codification('23c6b3c2-8cf5-4d02-8a75-e4e2c9124a75', fixed_text).
narrative_ontology:cs_authority_grounding('23c6b3c2-8cf5-4d02-8a75-e4e2c9124a75', lineage).
narrative_ontology:cs_interpretation_layer_present('23c6b3c2-8cf5-4d02-8a75-e4e2c9124a75').
narrative_ontology:cs_reading_relation('23c6b3c2-8cf5-4d02-8a75-e4e2c9124a75', gita_kurukshetra_discourse__gandhian_allegorical_reading, coexists_with).
narrative_ontology:cs_reading_relation('23c6b3c2-8cf5-4d02-8a75-e4e2c9124a75', gita_kurukshetra_discourse__universalist_devotional_reading, influences).
narrative_ontology:cs_axiom('23c6b3c2-8cf5-4d02-8a75-e4e2c9124a75', foundational, varna_dharma_divinely_ordained).
narrative_ontology:cs_axiom_status(varna_dharma_divinely_ordained, holdable).
narrative_ontology:cs_axiom_grounding('23c6b3c2-8cf5-4d02-8a75-e4e2c9124a75', varna_dharma_divinely_ordained, theological).
narrative_ontology:cs_axiom('23c6b3c2-8cf5-4d02-8a75-e4e2c9124a75', foundational, svadharma_overrides_consequentialist_ahimsa).
narrative_ontology:cs_axiom_status(svadharma_overrides_consequentialist_ahimsa, holdable).
narrative_ontology:cs_axiom_grounding('23c6b3c2-8cf5-4d02-8a75-e4e2c9124a75', svadharma_overrides_consequentialist_ahimsa, deontological).
narrative_ontology:cs_axiom('23c6b3c2-8cf5-4d02-8a75-e4e2c9124a75', secondary, lineage_commentary_is_normative_authority).
narrative_ontology:cs_axiom_status(lineage_commentary_is_normative_authority, holdable).
narrative_ontology:cs_axiom_grounding('23c6b3c2-8cf5-4d02-8a75-e4e2c9124a75', lineage_commentary_is_normative_authority, conventional).
narrative_ontology:cs_reference_frame('23c6b3c2-8cf5-4d02-8a75-e4e2c9124a75', revealed_sanatana_dharma_order).
narrative_ontology:cs_drift_state('23c6b3c2-8cf5-4d02-8a75-e4e2c9124a75', contemporary_constitutional_republic, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('23c6b3c2-8cf5-4d02-8a75-e4e2c9124a75', '').
narrative_ontology:cs_kernel_id(gita_kurukshetra_discourse__orthodox_literal_reading, gita_kurukshetra_discourse).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gita_kurukshetra_discourse__orthodox_literal_reading, brahmin_interpretive_class).
narrative_ontology:constraint_beneficiary(gita_kurukshetra_discourse__orthodox_literal_reading, kshatriya_ruling_elite).
narrative_ontology:constraint_victim(gita_kurukshetra_discourse__orthodox_literal_reading, shudra_laboring_orders).
narrative_ontology:constraint_victim(gita_kurukshetra_discourse__orthodox_literal_reading, avarna_outcastes).
narrative_ontology:constraint_victim(gita_kurukshetra_discourse__orthodox_literal_reading, war_slain_kshatriyas).
narrative_ontology:constraint_victim(gita_kurukshetra_discourse__orthodox_literal_reading, women_bound_to_dependent_dharma).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(gita_kurukshetra_discourse__orthodox_literal_reading, arjuna_addressee).
narrative_ontology:constraint_victim(gita_kurukshetra_discourse__orthodox_literal_reading, arjuna_addressee).
narrative_ontology:constraint_vindicates(gita_kurukshetra_discourse__orthodox_literal_reading, varnashrama_dharma_doctrine).
narrative_ontology:constraint_vindicates(gita_kurukshetra_discourse__orthodox_literal_reading, dharmic_war_justification).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Speaks as the divine charioteer and resolves Arjuna's paralysis by disclosing the immortal self, the discipline of acting without attachment to fruits, and the divine origin of the four social orders. His voice is the authority-conferring source of the text; the lineage that later owns the text speaks in his name and administers what he is held to have said.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__orthodox_literal_reading, krishna_teacher, agenda_setter,
    powerful, civilizational, mobile, universal).

% Holds the transmitted monopoly on reading and commenting on the text through its lineages. Patronage, priestly office and ritual fees flow to it because the text's authority cannot be exercised without its custodianship. Its exit is constrained: its standing is fused with the continuation of the order it interprets, so abandoning the reading would cost it the seat from which it speaks.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__orthodox_literal_reading, brahmin_interpretive_class, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(gita_kurukshetra_discourse__orthodox_literal_reading, brahmin_interpretive_class, beneficiary).

% Receives the warrant for sovereign rule and for violence in war when duty-bound. It funds the interpretive class and enforces the order with arms. It can leave by conquest or renunciation, but not by dropping the warrior's role without loss of standing.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__orthodox_literal_reading, kshatriya_ruling_elite, beneficiary,
    powerful, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(gita_kurukshetra_discourse__orthodox_literal_reading, kshatriya_ruling_elite, agenda_setter).

% The warrior addressed. He is offered the answer that killing kin is not killing when done as duty to the imperishable self, and that not fighting is itself a fault. His identity as a warrior is what makes the counsel binding on him; renunciation appears in the text only as a lower-ranked path for one who cannot fight.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__orthodox_literal_reading, arjuna_addressee, beneficiary,
    powerful, immediate, identity_locked, regional).
narrative_ontology:stakeholder_secondary_role(gita_kurukshetra_discourse__orthodox_literal_reading, arjuna_addressee, payer).

% Assigned service and labor by birth, with no access to recitation of the Vedic corpus and no path to the warrior's role. The order's merit economy explains their station as the fruit of past action, so the cost is borne in this life and deferred to the next. Exit is through death and rebirth only, and only if the doctrine is believed.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__orthodox_literal_reading, shudra_laboring_orders, payer,
    powerless, biographical, trapped, local).

% Outside the four-order scheme entirely, barred from the ritual order and from the interpretive seats. They bear the heaviest costs of the hierarchy with the least standing to contest it; the text's framework gives them no seat from which to argue.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__orthodox_literal_reading, avarna_outcastes, payer,
    powerless, biographical, trapped, local).

% Die on the field in wars whose warrant is duty. The counsel addresses the survivor's conscience, not the dead: they pay with their bodies for an account of violence that assigns merit to the warrior's duty and loss to the warrior's line.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__orthodox_literal_reading, war_slain_kshatriyas, payer,
    moderate, immediate, trapped, regional).

% Assigned a dependent role tied to household and lineage, with no seat in the dialogue and no interpretive authority. The text's single mention of women groups them with low orders as recipients of grace, not as holders of independent duty. Exit is through household roles only.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__orthodox_literal_reading, women_bound_to_dependent_dharma, payer,
    powerless, biographical, trapped, local).

% Buddhist and Jain communities contemporaneous with the text's composition, whose nonviolence critique and rejection of the birth hierarchy challenged the sacrificial and warrior order. They are not addressed in the dialogue; the synthesis is written as though the objection were already answered. They can and did attract patronage elsewhere, which is why their exit is open.
narrative_ontology:constraint_stakeholder(gita_kurukshetra_discourse__orthodox_literal_reading, rival_sramana_contesters, excluded,
    organized, generational, mobile, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(gita_kurukshetra_discourse__orthodox_literal_reading, brahmin_interpretive_class).
narrative_ontology:fixing_cost_class(gita_kurukshetra_discourse__orthodox_literal_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared framework of role-specific duty that makes social expectation predictable, gives the warrior a coherent answer to moral paralysis in combat, and links action to a cosmic order of action and rebirth so that present station and present suffering are intelligible.
% TRANSFER_FUNCTION: Moves interpretive and ritual authority - and the material surplus that supports it - upward to the Brahmin interpretive class; moves military service and bodily risk onto the kshatriya warriors; assigns the heaviest labor with the least ritual standing to shudras and avarnas; and assigns dependent household duty to women.
% ABSENT_VOICES: Shudras, avarnas and women are absent from the dialogue's seats; the sramana critics were contemporaneous and excluded; Dalit anti-caste thinkers are the later voice of the same objection. They would argue that duty assigned by birth is extraction dressed as cosmology, and that the war ethic serves the elite who survive it.
% DISAPPEARANCE_RATIONALE: If the orthodox reading's authority vanished, the commentary lineages, the temple priesthood's warrant, the warrior ethic and the merit economy explaining birth would lose their scriptural ground within a generation. Recitation, funeral rites drawn from the text, and the modern nationalist war reading would all reorganize. The verses would survive; the social order they authorize would not.
% FOUNDING_PROBLEM: Arjuna's collapse before battle: the warrior order faced a crisis of legitimacy about killing kin, and the social order needed a framework reconciling duty-bound violence with cosmic justice through action, rebirth and social role.
% FOUNDING_PROBLEM_CORROBORATION: The text's own narrative attests the warrior's crisis. The caste-justification function is corroborated from outside the benefiting parties by Dalit and anti-caste testimony, by the sramana traditions that contested the order contemporaneously, and by the modern constitutional order that abolished it in law. The interpretive class is the only seat attesting that the order serves all parties; no independent source supports that claim.
narrative_ontology:disappearance_verdict(gita_kurukshetra_discourse__orthodox_literal_reading, world_rearranges).
narrative_ontology:founding_problem_status(gita_kurukshetra_discourse__orthodox_literal_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gita_kurukshetra_discourse__orthodox_literal_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gita_kurukshetra_discourse__orthodox_literal_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gita_kurukshetra_discourse__orthodox_literal_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gita_kurukshetra_discourse__orthodox_literal_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(gita_kurukshetra_discourse__orthodox_literal_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(gita_kurukshetra_discourse__orthodox_literal_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The constraint is claimed as tangled_rope: it performs a genuine coordination function (a role-specific ethics that answers moral paralysis, makes social expectation predictable, and ties action to a cosmic order) while carrying a genuine asymmetric extraction (the interpretive rent of the Brahmin class, the bodily risk of the warrior, the locked labor of the shudra and avarna). Extractiveness ends at 0.60, well below the Dharmashastra-era peak of 0.71 because constitutional abolition, anti-caste movements and the modern state stripped the order of legal enforcement while leaving it ritually and socially operative. Suppression (0.55) is the coercive capacity behind the order rather than its prestige: it rose with temple and Dharmashastra institutionalization and fell with colonial reform and constitutional repudiation. Theater (0.38) rises because a growing share of interpretive activity now maintains the form - recitation, ritual, commentarial elaboration - while the operative force is legally gone. Accessibility collapse (0.60) is partial: within the reading's own frame alternatives are foreclosed ('better one's own dharma imperfectly performed than another's well'), but bhakti, sramana and modern egalitarian options remained available. Resistance (0.48) is the real opposition the order has met, from Buddhist and Jain critique at composition to Dalit anti-caste movements today. All three series run on one shared time grid so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda setter's seat the arrangement is a revealed order that holds society together and the interpretive labor is service; from the payer seats the same arrangement assigns station by birth and explains the cost as karmic debt, which makes the extraction appear as justice; from Arjuna's seat it is a duty that cannot be refused without losing the self that would refuse it. The engine computes this divergence from power, exit and the beneficiary/victim declarations; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   The Brahmin interpretive class and the kshatriya ruling elite are declared beneficiaries: the first collects the interpretive rent, the second the sovereign warrant. Shudras, avarnas, war-slain kshatriyas and women under dependent dharma are declared victims: they bear the order's costs with trapped or identity-locked exits. Arjuna sits near symmetric - the counsel relieves him and binds him to killing - which is why his seat carries both roles.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is contested rather than dead: the warrior's crisis before kin-killing persists in every war, while the caste-justification component has been repudiated from outside the benefiting parties. Since the disappearance verdict is world_rearranges, the mismatch consumer should read the contested status as an unresolved genealogy rather than a zombie capture. The classification prevents two misreadings: pure extraction would ignore the real coordination the text performs for its adherents, and pure coordination would ignore the birth-assigned victims who cannot exit. Fixing cost is authored as prohibitive because the seat that could fix it - the interpretive class - would lose its standing and its cosmology entirely, while the external fix required defeating the whole order.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This story is one reading (orthodox_literal_reading) of kernel gita_kurukshetra_discourse. What would the sibling readings change structurally?',
    'Compare against gita_kurukshetra_discourse__gandhian_allegorical_reading and gita_kurukshetra_discourse__universalist_devotional_reading: the Gandhian reading relocates the battlefield from Kurukshetra to the self and reads the war as inner struggle, collapsing the violence-legitimation component of extractiveness to near zero; the devotional reading detaches the soteriological subject from varna, collapsing the caste-extraction component.',
    'If a sibling reading is authoritative, the measured extraction attaches to the Brahminical interpretive regime rather than to the text''s plain sense: the Gandhian reading would move the constraint toward a coordination-dominant classification with a near-empty victim set, the devotional reading toward a lower-extractiveness hybrid with the caste order as an accretion rather than a mandate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Committer structure: what the sibling readings would change, and where the disagreement is located.').

omega_variable(
    battlefield_referent,
    'Is Kurukshetra a historical battlefield whose events prescribe kshatriya conduct, or a metaphor for inner conflict?',
    'Textual-historical analysis of the Mahabharata frame plus the history of commentary: the literal reading is attested in the Mimamsa-Vedanta commentarial tradition and in the martial reception of the text; the allegorical reading is attested from medieval commentators and in Gandhi''s reading.',
    'If allegorical, the violence-legitimation component of extractiveness is an artifact of this reading, and the war-dead victims attach to the political order rather than to the text; if literal, the war ethic is a genuine mandate and the war dead are its direct cost-bearers.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(battlefield_referent, conceptual, 'The referent of the battlefield: historical field or inner struggle.').

omega_variable(
    caste_ordinance_revealed_or_historical,
    'Is the four-varna order in the text a revealed eternal ordinance, or a historically contingent social order retrospectively sanctified?',
    'Historical-critical and comparative evidence on the formation of varna (the Purusha-sukta, Dharmashastra codification, early occupational fluidity) weighed against the orthodox claim of unauthored scriptural authority.',
    'If historical, the interpretive class''s authority by lineage is a rent on a constructed kernel and the extraction reading strengthens; if revealed, the extraction is the cost of a genuine cosmic coordination and the beneficiaries'' seat is closer to a service role.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(caste_ordinance_revealed_or_historical, conceptual, 'Whether the varna ordinance is revealed or constructed.').

omega_variable(
    war_ethic_violence_contribution,
    'Does the legitimation of dharmic war measurably increase violence, or does it only give post-hoc meaning to violence that would occur anyway?',
    'Comparative study of martial legitimation across traditions, and of the modern nationalist receptions of the text (Tilak, Savarkar, Aurobindo) against its nonviolent receptions.',
    'If causal, the war-slain count as victims of this constraint; if merely expressive, they attach to the political order and the constraint''s victim set narrows to those held by the caste order.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(war_ethic_violence_contribution, empirical, 'The causal contribution of the war ethic to violence.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gita_kurukshetra_discourse__orthodox_literal_reading, 0, 24).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gita_tr_t0, gita_kurukshetra_discourse__orthodox_literal_reading, theater_ratio, 0, 0.16).
narrative_ontology:measurement(gita_tr_t6, gita_kurukshetra_discourse__orthodox_literal_reading, theater_ratio, 6, 0.24).
narrative_ontology:measurement(gita_tr_t12, gita_kurukshetra_discourse__orthodox_literal_reading, theater_ratio, 12, 0.3).
narrative_ontology:measurement(gita_tr_t18, gita_kurukshetra_discourse__orthodox_literal_reading, theater_ratio, 18, 0.35).
narrative_ontology:measurement(gita_tr_t24, gita_kurukshetra_discourse__orthodox_literal_reading, theater_ratio, 24, 0.38).

% Extraction over time
narrative_ontology:measurement(gita_be_t0, gita_kurukshetra_discourse__orthodox_literal_reading, base_extractiveness, 0, 0.52).
narrative_ontology:measurement(gita_be_t6, gita_kurukshetra_discourse__orthodox_literal_reading, base_extractiveness, 6, 0.64).
narrative_ontology:measurement(gita_be_t12, gita_kurukshetra_discourse__orthodox_literal_reading, base_extractiveness, 12, 0.71).
narrative_ontology:measurement(gita_be_t18, gita_kurukshetra_discourse__orthodox_literal_reading, base_extractiveness, 18, 0.65).
narrative_ontology:measurement(gita_be_t24, gita_kurukshetra_discourse__orthodox_literal_reading, base_extractiveness, 24, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(gita_su_t0, gita_kurukshetra_discourse__orthodox_literal_reading, suppression_requirement, 0, 0.48).
narrative_ontology:measurement(gita_su_t6, gita_kurukshetra_discourse__orthodox_literal_reading, suppression_requirement, 6, 0.66).
narrative_ontology:measurement(gita_su_t12, gita_kurukshetra_discourse__orthodox_literal_reading, suppression_requirement, 12, 0.74).
narrative_ontology:measurement(gita_su_t18, gita_kurukshetra_discourse__orthodox_literal_reading, suppression_requirement, 18, 0.62).
narrative_ontology:measurement(gita_su_t24, gita_kurukshetra_discourse__orthodox_literal_reading, suppression_requirement, 24, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gita_kurukshetra_discourse__orthodox_literal_reading, identity_coordination).
narrative_ontology:affects_constraint(gita_kurukshetra_discourse__orthodox_literal_reading, gita_kurukshetra_discourse__gandhian_allegorical_reading).
narrative_ontology:affects_constraint(gita_kurukshetra_discourse__orthodox_literal_reading, gita_kurukshetra_discourse__universalist_devotional_reading).

% DUAL FORMULATION NOTE:
% The Gita kernel decomposes into readings that are structurally distinct constraints: the literal reading carries a war-legitimation and a caste-extraction component, the Gandhian reading relocates the battlefield inward and near-empties the violence component, and the devotional reading detaches salvation from varna. They share a kernel and differ in extractiveness, victim set and beneficiary set; each is authored separately per the invariance principle.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

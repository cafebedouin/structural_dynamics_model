% ============================================================================
% CONSTRAINT STORY: maat_order_principle__divine_mandate_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_maat_order_principle__divine_mandate_reading, []).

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
 *   constraint_id: maat_order_principle__divine_mandate_reading
 *   human_readable: Pharaonic Ma'at Mandate: Royal Embodiment of Cosmic Order
 *   domain: religious/political
 *
 * SUMMARY:
 *   Ancient Egyptian royal order as the divine-mandate reading renders it.
 *   Ma'at - order, truth, right measure, the justice that makes the Nile rise
 *   in season - is held to originate in the creator's establishment of the
 *   world and to reach human society through the king. The king is depicted
 *   offering Ma'at to the gods: he is the hinge of the circuit rather than a
 *   party to it. Because his act defines the current measure of Ma'at, no
 *   Ma'at-claim can be lodged against royal action from within the system;
 *   opposition is transposed into isfet, disorder. The reading's
 *   beneficiaries are the palace and the temple estates, which collect
 *   surplus and obedience; its payers are cultivating households, conscripted
 *   labor gangs, and subject peoples whose tribute is framed as order's
 *   extension. The interval runs thirty centuries in century units, from the
 *   unification horizon to the Ptolemaic period, across which the reading's
 *   carrier apparatus grows, absorbs foreign dynasties, and becomes an
 *   increasingly ritual shell around military-sovereign power.
 *
 * KEY AGENTS:
 *   - pharaonic_court: Primary beneficiary and agenda-setter (powerful/identity_locked) - administers Ma'at as its source and collects the surplus
 *   - temple_estate_priesthood: Beneficiary and secondary agenda-setter (institutional/constrained) - ritual maintenance and estate revenue
 *   - provincial_officials: Local administrator (organized/constrained) - collects quotas and is liable upward
 *   - peasant_cultivators: Primary target of extraction (powerless/trapped) - pays grain and labor dues
 *   - corvee_laborers: Target of conscripted labor (powerless/trapped) - builds the order's visible form
 *   - tributary_subject_peoples: External target (powerless/trapped) - tribute, labor, and soldiers framed as order's extension
 *   - moralizing_scribes: Excluded corrective voice (moderate/constrained) - holds that Ma'at judges the king
 *   - analytical_egyptologists: Analytical observer (analytical/analytical) - reads the record, alters nothing
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(maat_order_principle__divine_mandate_reading, 0.64).
domain_priors:suppression_score(maat_order_principle__divine_mandate_reading, 0.82).
domain_priors:theater_ratio(maat_order_principle__divine_mandate_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(maat_order_principle__divine_mandate_reading, extractiveness, 0.64).
narrative_ontology:constraint_metric(maat_order_principle__divine_mandate_reading, suppression_requirement, 0.82).
narrative_ontology:constraint_metric(maat_order_principle__divine_mandate_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(maat_order_principle__divine_mandate_reading, accessibility_collapse, 0.72).
narrative_ontology:constraint_metric(maat_order_principle__divine_mandate_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(maat_order_principle__divine_mandate_reading, tangled_rope).
narrative_ontology:human_readable(maat_order_principle__divine_mandate_reading, "Pharaonic Ma'at Mandate: Royal Embodiment of Cosmic Order").
narrative_ontology:topic_domain(maat_order_principle__divine_mandate_reading, "religious/political").

domain_priors:requires_active_enforcement(maat_order_principle__divine_mandate_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(maat_order_principle__divine_mandate_reading, '0d831384-2416-4c52-bad1-6b3b9b2f9a2c').
narrative_ontology:cs_kernel_codification('0d831384-2416-4c52-bad1-6b3b9b2f9a2c', formalized).
narrative_ontology:cs_authority_grounding('0d831384-2416-4c52-bad1-6b3b9b2f9a2c', lineage).
narrative_ontology:cs_interpretation_layer_present('0d831384-2416-4c52-bad1-6b3b9b2f9a2c').
narrative_ontology:cs_reading_relation('0d831384-2416-4c52-bad1-6b3b9b2f9a2c', maat_order_principle__reciprocity_reading, forecloses).
narrative_ontology:cs_reading_relation('0d831384-2416-4c52-bad1-6b3b9b2f9a2c', maat_order_principle__distributed_maintenance_reading, influences).
narrative_ontology:cs_axiom('0d831384-2416-4c52-bad1-6b3b9b2f9a2c', foundational, royal_maat_embodiment_is_definitional).
narrative_ontology:cs_axiom_status(royal_maat_embodiment_is_definitional, holdable).
narrative_ontology:cs_axiom_grounding('0d831384-2416-4c52-bad1-6b3b9b2f9a2c', royal_maat_embodiment_is_definitional, theological).
narrative_ontology:cs_axiom('0d831384-2416-4c52-bad1-6b3b9b2f9a2c', foundational, maat_flows_downward_from_divine_order_through_king).
narrative_ontology:cs_axiom_status(maat_flows_downward_from_divine_order_through_king, holdable).
narrative_ontology:cs_axiom_grounding('0d831384-2416-4c52-bad1-6b3b9b2f9a2c', maat_flows_downward_from_divine_order_through_king, theological).
narrative_ontology:cs_axiom('0d831384-2416-4c52-bad1-6b3b9b2f9a2c', secondary, maat_embodiment_requires_native_king).
narrative_ontology:cs_axiom_status(maat_embodiment_requires_native_king, overridden).
narrative_ontology:cs_axiom_grounding('0d831384-2416-4c52-bad1-6b3b9b2f9a2c', maat_embodiment_requires_native_king, conventional).
narrative_ontology:cs_reference_frame('0d831384-2416-4c52-bad1-6b3b9b2f9a2c', royal_maat_embodiment_norm).
narrative_ontology:cs_drift_state('0d831384-2416-4c52-bad1-6b3b9b2f9a2c', contemporary_egyptological_discourse, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('0d831384-2416-4c52-bad1-6b3b9b2f9a2c', '').
narrative_ontology:cs_kernel_id(maat_order_principle__divine_mandate_reading, maat_order_principle).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(maat_order_principle__divine_mandate_reading, pharaonic_court).
narrative_ontology:constraint_beneficiary(maat_order_principle__divine_mandate_reading, temple_estate_priesthood).
narrative_ontology:constraint_victim(maat_order_principle__divine_mandate_reading, peasant_cultivators).
narrative_ontology:constraint_victim(maat_order_principle__divine_mandate_reading, corvee_laborers).
narrative_ontology:constraint_victim(maat_order_principle__divine_mandate_reading, tributary_subject_peoples).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(maat_order_principle__divine_mandate_reading, provincial_officials).
narrative_ontology:constraint_victim(maat_order_principle__divine_mandate_reading, provincial_officials).
narrative_ontology:constraint_vindicates(maat_order_principle__divine_mandate_reading, cosmic_order_requires_single_authoritative_source).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The king and his household administer Ma'at as its living source: the king offers Ma'at to the gods daily, issues decrees, appoints judges and governors, and consumes the surplus of the land. In this reading his acts cannot be measured against Ma'at from outside, because he defines its current measure. Exit from the role means ceasing to be king; there is no position from which the office could be set down and resumed as an ordinary party.
narrative_ontology:constraint_stakeholder(maat_order_principle__divine_mandate_reading, pharaonic_court, agenda_setter,
    powerful, generational, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(maat_order_principle__divine_mandate_reading, pharaonic_court, beneficiary).

% Temple estates hold land, offerings, and personnel granted by the crown, and the priests perform the ritual that keeps Ma'at circulating between divine and royal spheres. They collect a share of the surplus without setting the terms of the order, though in some periods their estates rival the crown's. Exit is constrained: leaving the ritual system means losing the endowment and the role in the cosmic economy.
narrative_ontology:constraint_stakeholder(maat_order_principle__divine_mandate_reading, temple_estate_priesthood, beneficiary,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(maat_order_principle__divine_mandate_reading, temple_estate_priesthood, agenda_setter).

% Local governors and scribes collect quotas, adjudicate petty disputes in the name of Ma'at, and are personally liable for what they render upward. They profit from the local surplus but are judged by the same ideology they administer: a shortfall can be read as their failure in Ma'at. They carry a risk layer the court does not.
narrative_ontology:constraint_stakeholder(maat_order_principle__divine_mandate_reading, provincial_officials, beneficiary,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(maat_order_principle__divine_mandate_reading, provincial_officials, payer).

% They work the fields, pay grain and labor dues, and are conscripted for royal and temple works. The order that gives their year its rhythm also assigns their station: their Ma'at is to keep it. Flight or absconding is the only exit and is punished. They have no standing to challenge the royal definition of order, though the funerary cult gives them a post-mortem court where the heart is weighed.
narrative_ontology:constraint_stakeholder(maat_order_principle__divine_mandate_reading, peasant_cultivators, payer,
    powerless, biographical, trapped, local).

% Conscripted gangs on construction, canal, and quarry works, housed and fed from the stores their labor produces. Their bodies are the visible material of the cosmic order: temples, tombs, granaries. Exit is desertion, punished; the Ramesside workmen's downing of tools shows that even comparatively privileged workers had to act collectively because individual exit did not exist.
narrative_ontology:constraint_stakeholder(maat_order_principle__divine_mandate_reading, corvee_laborers, payer,
    powerless, immediate, trapped, regional).

% Nubian, Libyan, and Levantine communities drawn into Egypt's orbit by trade, tribute, and conquest, which royal ideology represents as order's extension against disorder. They render tribute, labor, and soldiers, and their gods and elites are sometimes co-opted into the Egyptian order. Exit is not available: the frame casts submission as cosmic order and resistance as chaos.
narrative_ontology:constraint_stakeholder(maat_order_principle__divine_mandate_reading, tributary_subject_peoples, payer,
    powerless, generational, trapped, regional).

% The scribal tradition behind the Eloquent Peasant, the Admonitions, and the Instructions. They hold that Ma'at judges the ruler too, that the king is a shepherd who must answer for justice. Trained inside the palace system and dependent on it, they write this view as literature and instruction rather than as policy. They would object that the divine-mandate reading empties Ma'at of its corrective function, but they are not in the room where the reading is codified.
narrative_ontology:constraint_stakeholder(maat_order_principle__divine_mandate_reading, moralizing_scribes, excluded,
    moderate, biographical, constrained, regional).

% Read the surviving record - royal inscriptions, wisdom literature, temple reliefs, legal documents - and disagree about how far the divine-mandate ideology was believed, how far it was a formal frame around a practically constrained kingship, and how far the reciprocity literature expresses a real counter-ideology. They neither collect nor pay; their analysis can revise the reading but not the constraint.
narrative_ontology:constraint_stakeholder(maat_order_principle__divine_mandate_reading, analytical_egyptologists, observer,
    analytical, civilizational, analytical, universal).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(maat_order_principle__divine_mandate_reading, pharaonic_court).
narrative_ontology:fixing_cost_class(maat_order_principle__divine_mandate_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single final reference for adjudication and collective action: who decides what is right, when the flood comes, who owes what labor, how a dispute closes. A shared Ma'at lets thousands of local negotiations resolve against one standard without renegotiating the standard each time, and ties the agricultural calendar, the temple cult, and the legal order into one addressable system.
% TRANSFER_FUNCTION: Moves grain, labor, soldiers, and obedience upward from cultivating households, labor gangs, and subject peoples to the palace and temple estates; returns ritual service, adjudication, granary buffer, and legitimacy downward. The king's offering of Ma'at to the gods is the ideological return leg that makes the upward leg a circulation rather than a seizure.
% ABSENT_VOICES: Those who held that Ma'at binds the king too: the moralizing scribes of the Instructions and the Admonitions, litigants like the peasant who argued Ma'at against a royal steward, and ordinary Egyptians whose Osiris cult promised a post-mortem weighing that applied to everyone. They are absent from the room where the royal reading is codified, surviving in literature, funerary text, and popular practice rather than in policy. Subject peoples are absent in a stronger sense: they are spoken for as disorder's extension.
% DISAPPEARANCE_RATIONALE: Egyptian administration was literally the house of Ma'at: taxation, courts, festival calendar, temple estates, and royal legitimacy all referenced it. If it vanished overnight the temple economy, legal order, and kingship would lose their common justification, and the seats that collect from it would need another legitimacy source within a generation - roughly what happened historically under Persian, Ptolemaic, and Roman rulers, who kept the ritual and replaced the substance. Practical flood-cycle knowledge and local custom would persist; the justificatory architecture would not.
% FOUNDING_PROBLEM: How to make a unified, immensely powerful kingship legitimate to a population that expects power to serve order - and how to coordinate a hydraulic agrarian state around one authoritative measure of right and wrong.
% FOUNDING_PROBLEM_CORROBORATION: The court and temple priesthood attest the problem is live and the arrangement is its answer: order needs a source. Egyptological scholarship and the literary tradition outside the beneficiary set - the Eloquent Peasant, the Admonitions of Ipuwer, the Instruction for Merikare, the negative confession and heart-weighing texts - attest that the founding problem was already understood in antiquity as answered by justice to the weak and accountable rulership, and that the divine-mandate reading was one party's answer rather than the answer. No modern authority structure attests divine mandate as a live public mandate.
narrative_ontology:disappearance_verdict(maat_order_principle__divine_mandate_reading, world_rearranges).
narrative_ontology:founding_problem_status(maat_order_principle__divine_mandate_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(maat_order_principle__divine_mandate_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(maat_order_principle__divine_mandate_reading, 'none', 1).
narrative_ontology:epsilon_provenance(maat_order_principle__divine_mandate_reading, 0.64, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(maat_order_principle__divine_mandate_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(maat_order_principle__divine_mandate_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(maat_order_principle__divine_mandate_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored from the record, independently of the type claim. Extractiveness 0.64 at interval end: the state took grain, labor, and military service, financing real public goods (irrigation, granaries, courts, defense) and real non-public ones (pyramids, temple estates, imperial campaigns). The series dips at t=12 (Middle Kingdom, after the First Intermediate Period's ideological shock, when the state made broader welfare claims) and peaks at t=18 (Ramesside empire: temple wealth, colossal construction, professional military). Suppression 0.82: the apparatus producing and policing the reading controlled writing, the temple schools, and the army; rival articulations of Ma'at survived mostly as literary or funerary texts. Amarna is the limiting case - a rival royal reading briefly suppressed the Amun cult, and its reversal suppressed the Aten in return. Suppression is authored as a raw structural property and is not scaled. Theater 0.48: the ritual was not merely staged, since participants were genuinely engaged in maintaining what they took to be cosmic order, but by the Ptolemaic end the royal offering was performed by a foreign dynasty through a priesthood whose economic function was the main business - just under half of the late activity is performative maintenance of a form whose sovereign substance had moved elsewhere. Accessibility collapse 0.72: once internalized, alternatives were hard to formulate, since critique of the king's order sounds like a wish for chaos - but they never fully collapsed: the Osiris afterlife cult, popular piety, moralizing literature, and the heart-weighing judgment preserved counter-claims. Resistance 0.40: episodic but real - flight and absconding, the Ramesside workmen's strikes, tomb robbery, provincial moralism, the First Intermediate Period collapse, foreign takeovers, and native revolts under the Ptolemies. Time grid: one shared grid at 0/6/12/18/24/30, each unit approximately a century - t=0 the unification horizon (c. 3100 BCE), t=6 the pyramid age (c. 2500), t=12 the Middle Kingdom (c. 1900), t=18 the Ramesside New Kingdom (c. 1300), t=24 the Kushite/Late Period (c. 700), t=30 the Ptolemaic period (c. 100 BCE). Every tracked metric is authored at every point.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural, not rhetorical. From the pharaonic court's seat the arrangement is a given of the world: the king is Ma'at's source, the office is identity-locked (exiting means ceasing to be king), and the order is simply how things are. From the temple estate's seat it is closer to a coordination with a constrained partner: real ritual and calendar functions plus dependence on royal grants. From the peasant's and laborer's seats the same arrangement is pure extraction: powerless, trapped, paying, with the ideological frame naming their payment cosmic necessity. The scribal seat computes neither as beneficiary nor as target - it is excluded, holding a corrective view of Ma'at with no standing to enforce it. The engine computes these per-seat types from power, exit, and role; this commentary only describes the situations.
 *
 * DIRECTIONALITY LOGIC:
 *   The court is a beneficiary: it sets the rules, collects the surplus, and its exit is identity-locked rather than a cost, so its d sits near the beneficiary end. Temple estates are beneficiaries with constrained exit: they collect offerings and land revenue but depend on royal endowment. Provincial officials are dual - they collect locally but are liable upward - so their d should sit nearer the middle than the court's. Peasants, corvee laborers, and tributary peoples are targets: trapped exit, powerless, declared victims, so d near the target end. The scribes are excluded rather than targeted or subsidized; their situation is bounded by the same apparatus they serve. No directionality overrides are declared: the beneficiary/victim declarations plus exit options already distinguish the seats, and an override keyed to a power atom would smear across every seat sharing that atom.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem - how a unified kingship could be legitimate against a shared expectation that power serve order - was solved by making the king the definition of order. The mandate was the maintenance of Ma'at; the mask is the claim that royal action is identical with it. The first major failure of order, the First Intermediate Period, could not be registered as royal failure: it was redistributed onto usurpers and foreigners. The classification prevents two opposite errors. Calling the arrangement a pure snare would ignore that Ma'at was a genuinely shared reference the powerless could use against officials - the Eloquent Peasant argues Ma'at against the very steward the king appointed - and that a single adjudicating reference solved a real coordination problem. Calling it a rope would ignore that the reading removes the corrective function for the one seat with the most power. Tangled rope is the claim: coordination and extraction run through the same structure. Whether the extractive half has outgrown the coordinating half is exactly what the surplus-destination omega asks.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among the maat_order_principle readings sit - in the king''s location relative to Ma''at (source vs. subject vs. participant), or merely in rhetorical emphasis?',
    'Compare the readings'' structural data: if they differ in beneficiary/victim structure and in the visibility of royal failure, they are structurally distinct constraints; if they share all structural data and differ only in prose, they are one constraint with an observer axis.',
    'If structurally distinct, this reading is one of several genuine constraints over one kernel and must be linked by network edges, never averaged. Sibling readings would relocate the king from Ma''at''s source to its subject or its participant - changing the victim set (royal failure becomes visible) and the directionality of the court seat. If not distinct, the corpus should merge them.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'One reading of kernel maat_order_principle (divine_mandate_reading); locates the disagreement between it and the reciprocity and distributed-maintenance readings.').

omega_variable(
    pharaoh_subject_or_source,
    'Was the historical king structurally outside Ma''at as its source, or inside it as its highest subject, as the moralizing literature and funerary judgment texts suggest?',
    'Evidence from royal and non-royal sources: does any text judge a reigning king for Ma''at-failure (Admonitions, Eloquent Peasant, Instruction for Merikare)? Does the afterlife weighing apply to the king''s heart? How do decrees and the vizier''s accountability work in practice?',
    'If the king is structurally inside, the divine-mandate reading is an ideological claim rather than a structural description, and its extraction becomes asymmetric rather than cosmically necessary.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(pharaoh_subject_or_source, empirical, 'Whether royal immunity from Ma''at was structural or ideological.').

omega_variable(
    cosmic_necessity_vs_legitimated_surplus,
    'Is the extraction justified as cosmic necessity proportionate to a coordination function, or is the Ma''at frame a cover for palace and temple surplus capture?',
    'Archaeological quantification of state-take as a share of peasant output; comparison with the service actually delivered (irrigation, courts, granaries, security); tracing the itinerary of the surplus into tombs, temples, and campaigns.',
    'If the surplus goes mostly to non-coordinating consumption, effective extraction is higher and the arrangement leans toward pure extraction at the payer seats; if the take funds real public goods, part of it is coordination cost.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(cosmic_necessity_vs_legitimated_surplus, preference, 'Whether the legitimating cosmology tracks a real coordination cost.').

omega_variable(
    suppression_mechanism_internalized,
    'Is the suppression of alternative Ma''at readings structural (the temple-state monopoly on writing and force) or internalized (the order was experienced as cosmically true, so alternatives were unthinkable before being forbidden)?',
    'Post-collapse trajectory: after the pharaonic order ended, how quickly did alternative readings emerge? Rapid emergence suggests structural suppression; slow emergence suggests internalization.',
    'If internalized, effective suppression is higher than the structural measure suggests and the payer seats sit nearer the trapped end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_internalized, empirical, 'Structural vs. internalized suppression of rival Ma''at readings.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(maat_order_principle__divine_mandate_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(maat_tr_t0, maat_order_principle__divine_mandate_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(maat_tr_t6, maat_order_principle__divine_mandate_reading, theater_ratio, 6, 0.2).
narrative_ontology:measurement(maat_tr_t12, maat_order_principle__divine_mandate_reading, theater_ratio, 12, 0.26).
narrative_ontology:measurement(maat_tr_t18, maat_order_principle__divine_mandate_reading, theater_ratio, 18, 0.34).
narrative_ontology:measurement(maat_tr_t24, maat_order_principle__divine_mandate_reading, theater_ratio, 24, 0.42).
narrative_ontology:measurement(maat_tr_t30, maat_order_principle__divine_mandate_reading, theater_ratio, 30, 0.48).

% Extraction over time
narrative_ontology:measurement(maat_be_t0, maat_order_principle__divine_mandate_reading, base_extractiveness, 0, 0.46).
narrative_ontology:measurement(maat_be_t6, maat_order_principle__divine_mandate_reading, base_extractiveness, 6, 0.6).
narrative_ontology:measurement(maat_be_t12, maat_order_principle__divine_mandate_reading, base_extractiveness, 12, 0.54).
narrative_ontology:measurement(maat_be_t18, maat_order_principle__divine_mandate_reading, base_extractiveness, 18, 0.68).
narrative_ontology:measurement(maat_be_t24, maat_order_principle__divine_mandate_reading, base_extractiveness, 24, 0.6).
narrative_ontology:measurement(maat_be_t30, maat_order_principle__divine_mandate_reading, base_extractiveness, 30, 0.64).

% Suppression requirement over time
narrative_ontology:measurement(maat_su_t0, maat_order_principle__divine_mandate_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(maat_su_t6, maat_order_principle__divine_mandate_reading, suppression_requirement, 6, 0.66).
narrative_ontology:measurement(maat_su_t12, maat_order_principle__divine_mandate_reading, suppression_requirement, 12, 0.7).
narrative_ontology:measurement(maat_su_t18, maat_order_principle__divine_mandate_reading, suppression_requirement, 18, 0.8).
narrative_ontology:measurement(maat_su_t24, maat_order_principle__divine_mandate_reading, suppression_requirement, 24, 0.72).
narrative_ontology:measurement(maat_su_t30, maat_order_principle__divine_mandate_reading, suppression_requirement, 30, 0.82).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(maat_order_principle__divine_mandate_reading, identity_coordination).
narrative_ontology:affects_constraint(maat_order_principle__divine_mandate_reading, maat_order_principle__reciprocity_reading).
narrative_ontology:affects_constraint(maat_order_principle__divine_mandate_reading, maat_order_principle__distributed_maintenance_reading).

% DUAL FORMULATION NOTE:
% The maat_order_principle kernel decomposes into three constraint stories, each with its own epsilon: divine_mandate_reading (the king as Ma'at's source; the standing arrangement's extraction assessed here), reciprocity_reading (the king as Ma'at's subject, obligated to provide justice), and distributed_maintenance_reading (every station participates in sustaining order). They share a kernel but not a structure: victim set, the directionality of the court seat, and the visibility of royal failure all differ, so epsilon differs by construction. This story is one member of the family, not an average over it.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

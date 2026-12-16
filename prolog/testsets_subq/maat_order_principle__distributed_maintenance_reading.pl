% ============================================================================
% CONSTRAINT STORY: maat_order_principle__distributed_maintenance_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_maat_order_principle__distributed_maintenance_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: maat_order_principle__distributed_maintenance_reading
 *   human_readable: Ma'at as Distributed Maintenance of Cosmic and Social Order
 *   domain: ancient_history/political_philosophy/religious_studies
 *
 * SUMMARY:
 *   In ancient Egyptian thought, Ma'at names the order of the cosmos and the
 *   conduct that sustains it: truth, justice, balance, and the proper
 *   relation among gods, ruler, and people. This constraint is the
 *   distributed-maintenance reading of that kernel: order is not maintained
 *   by Pharaoh alone but by every actor doing what their station requires,
 *   from the palace and temple down to the village cultivator, and each actor
 *   can be judged against the standard they are supposed to maintain. The
 *   reading picks out a real normative structure with genuine coordination
 *   functions (irrigation, dispute resolution, ritual observance) and real
 *   material extraction (grain tax, corvÃ©e, captive labor, temple
 *   endowment), which is why it is claimed as a tangled rope rather than as
 *   pure coordination. It is one reading of a contested kernel; the
 *   disagreement among readings is recorded in omegas and in cs_structure
 *   rather than folded into this reading's epsilon. Generation note: no
 *   commit hashes, model identifier, or sampling parameters were supplied in
 *   the generation context, so the provenance fields for those values are
 *   recorded as unknown rather than invented.
 *
 * KEY AGENTS:
 *   - pharaoh: primary administrator and material beneficiary (powerful/constrained)
 *   - royal_administration_and_judges: working interpreters and enforcers of Ma'at (organized/constrained)
 *   - temple_estates_and_priesthood: ritual maintainers and endowed beneficiaries (institutional/constrained)
 *   - scribal_administrators: literate record-keepers and exempt beneficiaries (moderate/constrained)
 *   - cultivators_and_corvee_laborers: primary cost-bearers and petitioners (powerless/trapped)
 *   - foreign_captives_and_laborers: labor force outside Ma'at's protected community (powerless/trapped)
 *   - household_women_and_dependents: excluded maintainers (powerless/constrained)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(maat_order_principle__distributed_maintenance_reading, 0.38).
domain_priors:suppression_score(maat_order_principle__distributed_maintenance_reading, 0.45).
domain_priors:theater_ratio(maat_order_principle__distributed_maintenance_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(maat_order_principle__distributed_maintenance_reading, extractiveness, 0.38).
narrative_ontology:constraint_metric(maat_order_principle__distributed_maintenance_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(maat_order_principle__distributed_maintenance_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(maat_order_principle__distributed_maintenance_reading, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(maat_order_principle__distributed_maintenance_reading, resistance, 0.32).

% --- Constraint claim ---
narrative_ontology:constraint_claim(maat_order_principle__distributed_maintenance_reading, tangled_rope).
narrative_ontology:human_readable(maat_order_principle__distributed_maintenance_reading, "Ma'at as Distributed Maintenance of Cosmic and Social Order").
narrative_ontology:topic_domain(maat_order_principle__distributed_maintenance_reading, "ancient_history/political_philosophy/religious_studies").

domain_priors:requires_active_enforcement(maat_order_principle__distributed_maintenance_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(maat_order_principle__distributed_maintenance_reading, '44c1a57e-b4e6-479b-a84b-21e86f947f94').
narrative_ontology:cs_kernel_codification('44c1a57e-b4e6-479b-a84b-21e86f947f94', distributed).
narrative_ontology:cs_authority_grounding('44c1a57e-b4e6-479b-a84b-21e86f947f94', practice).
narrative_ontology:cs_interpretation_layer_present('44c1a57e-b4e6-479b-a84b-21e86f947f94').
narrative_ontology:cs_reading_relation('44c1a57e-b4e6-479b-a84b-21e86f947f94', maat_order_principle__divine_mandate_reading, forecloses).
narrative_ontology:cs_reading_relation('44c1a57e-b4e6-479b-a84b-21e86f947f94', maat_order_principle__reciprocity_reading, influences).
narrative_ontology:cs_axiom('44c1a57e-b4e6-479b-a84b-21e86f947f94', foundational, accountability_binds_every_station).
narrative_ontology:cs_axiom_status(accountability_binds_every_station, holdable).
narrative_ontology:cs_axiom_grounding('44c1a57e-b4e6-479b-a84b-21e86f947f94', accountability_binds_every_station, deontological).
narrative_ontology:cs_axiom('44c1a57e-b4e6-479b-a84b-21e86f947f94', foundational, interpretive_authority_is_plural).
narrative_ontology:cs_axiom_status(interpretive_authority_is_plural, holdable).
narrative_ontology:cs_axiom_grounding('44c1a57e-b4e6-479b-a84b-21e86f947f94', interpretive_authority_is_plural, conventional).
narrative_ontology:cs_reference_frame('44c1a57e-b4e6-479b-a84b-21e86f947f94', distributed_accountability_norm).
narrative_ontology:cs_drift_state('44c1a57e-b4e6-479b-a84b-21e86f947f94', late_period_temple_economy, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('44c1a57e-b4e6-479b-a84b-21e86f947f94', '').
narrative_ontology:cs_kernel_id(maat_order_principle__distributed_maintenance_reading, maat_order_principle).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(maat_order_principle__distributed_maintenance_reading, pharaoh).
narrative_ontology:constraint_beneficiary(maat_order_principle__distributed_maintenance_reading, temple_estates_and_priesthood).
narrative_ontology:constraint_beneficiary(maat_order_principle__distributed_maintenance_reading, scribal_administrators).
narrative_ontology:constraint_victim(maat_order_principle__distributed_maintenance_reading, cultivators_and_corvee_laborers).
narrative_ontology:constraint_victim(maat_order_principle__distributed_maintenance_reading, foreign_captives_and_laborers).
narrative_ontology:constraint_vindicates(maat_order_principle__distributed_maintenance_reading, conditional_royal_legitimacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Stands at the apex of the order: performs the daily ritual that keeps Ma'at in the world, issues decrees, hears petitions, and appoints the officials who judge in his name. Grain and labor flow to the palace, and legitimacy flows back only while the order visibly holds. In this reading his authority is measured by maintenance, and after death his heart is weighed against Ma'at like everyone else's; a failed reign can be remembered as a time of isfet.
narrative_ontology:constraint_stakeholder(maat_order_principle__distributed_maintenance_reading, pharaoh, agenda_setter,
    powerful, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(maat_order_principle__distributed_maintenance_reading, pharaoh, beneficiary).

% Viziers, nomarchs, and local court members who hear disputes, assess grain, and organize corvÃ©e. They are the working interpreters of Ma'at: a steward's verdict can protect a peasant or ruin him, and their own conduct is supposed to be judged by the same standard. They draw rations and land from the palace, and they can be petitioned, criticized, dismissed, or judged for corruption.
narrative_ontology:constraint_stakeholder(maat_order_principle__distributed_maintenance_reading, royal_administration_and_judges, agenda_setter,
    organized, biographical, constrained, national).

% Perform the cult that maintains the gods and Ma'at, and hold estates endowed with fields, workers, and exemptions from royal service. They are custodians of the ritual and funerary knowledge through which the order is understood, including the judgment of the dead. Their material position grows as endowments accumulate, and their interpretive authority is one of the seats where Ma'at's meaning is decided.
narrative_ontology:constraint_stakeholder(maat_order_principle__distributed_maintenance_reading, temple_estates_and_priesthood, beneficiary,
    institutional, generational, constrained, national).

% Record the order: taxes, labor rolls, court decisions, and ritual texts. Literacy is their station, and it brings exemptions from heavy labor, rations, and a measure of choice among patrons. They make the bookkeeping of everyone else's obligations possible, and their own accountability is mostly to their supervisors.
narrative_ontology:constraint_stakeholder(maat_order_principle__distributed_maintenance_reading, scribal_administrators, beneficiary,
    moderate, biographical, constrained, regional).

% Work the land through the inundation cycle, owe grain and labor to palace and temple, and are tied to their villages and fields. Their station's proper conduct is what feeds the order, and Ma'at is also the standard they can invoke: a peasant's petition against a steward is a claim that even the lowest station is owed justice. In practice they carry the immediate penalties for failure and have the least power to enforce anyone else's.
narrative_ontology:constraint_stakeholder(maat_order_principle__distributed_maintenance_reading, cultivators_and_corvee_laborers, payer,
    powerless, biographical, trapped, local).

% Brought in through war or trade and set to work in temples, palaces, and households. They are outside the community Ma'at is said to protect; the ideology that distributes responsibility among Egyptians does not assign them a protected station. They have no petition path, and their labor is part of the surplus the order rests on.
narrative_ontology:constraint_stakeholder(maat_order_principle__distributed_maintenance_reading, foreign_captives_and_laborers, payer,
    powerless, biographical, trapped, local).

% Carry much of the maintenance work of the household: grain processing, brewing, weaving, and care of dependents. Elite women can hold property and bring suit, but the literate Ma'at discourse that distributes responsibility across stations is addressed mostly to male office-holders. Their conduct is judged, but their voice in defining the order is limited.
narrative_ontology:constraint_stakeholder(maat_order_principle__distributed_maintenance_reading, household_women_and_dependents, excluded,
    powerless, biographical, constrained, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(maat_order_principle__distributed_maintenance_reading, pharaoh).
narrative_ontology:fixing_cost_class(maat_order_principle__distributed_maintenance_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared cosmic and social order across the Nile valley by assigning every station the conduct that keeps the whole in balance: the agricultural cycle and irrigation works, dispute resolution, ritual observance, defense, and the legitimacy of collective obligations. The burden of order-keeping is distributed rather than concentrated at a single center.
% TRANSFER_FUNCTION: Moves grain, labor, and deference upward from cultivators through local officials to palace and temple, and moves justice, ritual efficacy, protection, and rations downward in return. It also moves responsibility outward: every actor is made the bearer of order, so the costs of disorder are charged to whoever is said to have failed their station.
% ABSENT_VOICES: Foreign captives, who are outside the community Ma'at is said to protect, and household women and dependents, whose maintenance labor is not counted as a station in the literate record, would object that the universal order is bounded by ethnicity and household status. They are present in the economy but not in the interpretive conversation.
% DISAPPEARANCE_RATIONALE: The Ma'at order is the shared warrant for taxation, corvÃ©e, judicial authority, and temple endowment. If it vanished overnight, those arrangements would lose their common justification and would have to be rebuilt on other grounds (royal command alone, market exchange, temple cult, local custom). The irrigation works and the courts would not vanish, but the legitimacy structure that distributes their maintenance would be reorganized.
% FOUNDING_PROBLEM: How to bind a ruler and his administration to the order they govern. If Pharaoh embodies Ma'at by definition, no petition can hold him to account. Distributing maintenance across every station gives each actor standing to demand that others do their part, and gives the ruler an obligation he can visibly fail.
% FOUNDING_PROBLEM_CORROBORATION: The benefiting palace and temple establish the norm in their own inscriptions, but they cannot corroborate that it constrained them. From outside the beneficiary set, the Eloquent Peasant (a peasant's plea against a steward), Ipuwer's laments, the individual negative confession, and the Deir el-Medina work records and strike attest that subordinate seats invoked the norm and that it periodically failed. Modern Egyptology (for example Assmann and Hornung) reads Ma'at as both a genuine normative resource and a royal legitimation. The status is contested because whether the founding problem was distributed accountability or hierarchical legitimation is exactly what the sources dispute.
narrative_ontology:disappearance_verdict(maat_order_principle__distributed_maintenance_reading, world_rearranges).
narrative_ontology:founding_problem_status(maat_order_principle__distributed_maintenance_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(maat_order_principle__distributed_maintenance_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(maat_order_principle__distributed_maintenance_reading, 'none', 1).
narrative_ontology:epsilon_provenance(maat_order_principle__distributed_maintenance_reading, 0.38, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(maat_order_principle__distributed_maintenance_reading_tests).
:- end_tests(maat_order_principle__distributed_maintenance_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.38: the order moves real surplus and labor upward, but its normative machinery also binds elites, underwrites reciprocal provision, and leaves room for petition, so the extraction attributable to the Ma'at order is moderate rather than predatory. This reflects the reading's expected structural delta (lower extraction than ruler-monopoly readings) without treating the order as pure coordination. Suppression 0.45: compliance is substantially self-administered through a shared moral cosmology, but the state backs the order with corvÃ©e, punishment, and temple authority. Suppression is authored as a raw structural property; only extractiveness is scaled by directionality and scope in the engine's computation. Theater ratio 0.35: ritual and monumental proclamation are functional to the belief system, yet a substantial share of Ma'at-performance defends elite position rather than cosmic balance; the ratio rises across the interval as temple estates and ritual maintenance outgrow the accountability they commemorate. Accessibility collapse 0.65: practical alternatives existed (local custom, temple oracles, evasion, foreign refuge), but they did not present themselves as legitimate alternatives to Ma'at, which framed dissent as isfet. Resistance 0.32: open rejection was rare and dangerous; the documented forms are petition, strike, flight, tomb robbery, and quiet non-performance. The temporal series run on one shared grid of seven points (0 through 12, in centuries covering the imperial and Late Period span; Middle Kingdom sources are earlier context): base extractiveness rises from 0.30 to 0.38 as the temple economy absorbs the order, and theater ratio rises from 0.24 to 0.35. The final grid values are the authored base-property values.
 *
 * PERSPECTIVAL GAP:
 *   From the palace seat the order reads as coordination: the ruler performs Ma'at, the administration delivers justice, the temples sustain the cult, and the harvest depends on everyone's station. From the cultivator seat the same order is the authority that assesses grain, summons labor, and defines the peasant's obligation, while the peasant's petition is the only lever available. From the captive seat it is a boundary that defines them as outside the protected community. From the temple seat it is both a service to the gods and a claim on endowed labor. The engine derives these differences from the declared power, exit options, and beneficiary/victim positions; this story does not adjudicate them by fiat.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: pharaoh (administers the order and receives its surplus), temple estates and priesthood (endowments, labor, and interpretive authority), and scribal administrators (exemptions, rations, and literate access). Targets: cultivators and corvÃ©e laborers (tax and labor obligations, tied to land and village) and foreign captives and laborers (labor without standing in Ma'at's protected community). The royal administration and judges sit near the middle: they are provisioned by the order and exercise its authority, but their legitimacy is measured by the maintenance they deliver, and they can be petitioned, dismissed, or judged. Household women and dependents are outside the literate interpretive conversation while carrying much of the maintenance work. Coalition among the two victim seats is structurally unlikely: captives lack Ma'at standing and cultivators are dispersed across villages and households, so resistance stays local and petitionary. No directionality overrides are declared because the beneficiary and victim declarations already carry the structural asymmetry; adding overrides would substitute authorial assertion for declared structure.
 *
 * MANDATROPHY ANALYSIS:
 *   A stricter reading would call this a snare: a moral cosmology that distributes responsibility for order to those who bear its costs, and thereby teaches them to internalize their own subordination. A looser reading would call it a rope: a genuine collective-action solution that gives even the weakest a language in which to petition the strongest. The authored metrics sit between: substantial extraction and suppression, real coordination, nonzero resistance, and incomplete accessibility collapse. Tangled rope is the honest claim because the same normative structure carries both the coordination and the extraction, and the arrangement requires active enforcement to hold. The omega on distributed accountability versus diffused extraction records the unresolved question that would move the classification toward rope or snare. The identity coordination declared in the Boltzmann block is not being used to excuse the extraction: the identity is genuinely shared, and the metrics still record who pays for it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of the Ma''at kernel does the evidence support: distributed maintenance, divine mandate, or reciprocity?',
    'Cross-read the sibling constraints against the primary sources: who is represented as interpreting Ma''at (ruler alone, ruler and subject, or every station), and whether non-royal verdicts and petitions were treated as binding.',
    'If interpretation was concentrated in the ruler and cult, this reading''s distributed-authority premise fails, its extraction should read higher, and the divine-mandate reading governs the classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Committer-frame uncertainty: this story is one reading of a contested kernel.').

omega_variable(
    distributed_accountability_or_diffused_extraction,
    'Does distributing responsibility for order across all stations reduce extraction by making power accountable, or diffuse extraction by making each station internalize its own subordination?',
    'Compare who bears the immediate cost of failure (cultivators, captives) with who is actually judged and punished (officials, occasionally the king) across administrative and literary records; test whether petitions by the powerless changed outcomes.',
    'If internalization dominates, effective extraction is higher than the base metric and the classification moves toward snare; if accountability is real, the tangled-rope reading stands and effective extraction is lower for powerless seats.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(distributed_accountability_or_diffused_extraction, conceptual, 'Whether distributed responsibility is accountability or internalized extraction.').

omega_variable(
    royal_accountability_reality,
    'Is Pharaoh''s accountability to Ma''at enforceable in life, or only ritual and posthumous?',
    'Assess cases of royal failure being publicly named (Ipuwer''s laments, Hatshepsut''s erasure, the Ramesses III harem conspiracy trial), the courts'' capacity to rule against royal interest, and whether the weighing-of-the-heart ritual affected living policy.',
    'If accountability is posthumous only, the ruler sits nearer the beneficiary end, suppression is understated, and the distributed reading''s low-extraction claim is weakened; if officials could be judged in the king''s name and the king could be posthumously condemned, the reading is stronger.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(royal_accountability_reality, empirical, 'Whether the ruler''s accountability is real or ritual.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the order''s suppression primarily structural (corvÃ©e, punishment, temple authority) or internalized (each station believes its subordination is Ma''at)?',
    'Compare enforcement records (punishments, corvÃ©e seizures) with voluntary compliance in periods of weak central power; if order persists when enforcement weakens, internalization dominates.',
    'If internalized, effective suppression is higher than the structural metric suggests and persists after the institution is removed; if structural, suppression drops when enforcement capacity drops.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression mechanism.').

omega_variable(
    cs_authority_framing,
    'Is Ma''at''s authority best framed as practice-grounded (the doing of maintenance is the standard, with an interpretive layer) or distributed (multiple parties produce competing readings, with no authoritative interpreter)?',
    'Examine whether non-royal, non-temple interpretations were institutionally binding (local court verdicts, oracle decisions accepted by the state) or merely tolerated; binding pluralism supports practice-with-interpretation, while unreconciled competing readings support distributed authority.',
    'Under the practice framing, interpretation_layer_present is true and drift is absorbed below the kernel; under the distributed framing the layer is absent and the kernel is directly contested by multiple parties. The two framings yield different commitment-system classifications from the same sources.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(cs_authority_framing, conceptual, 'Framing under-determination for the CS authority field.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(maat_order_principle__distributed_maintenance_reading, 0, 12).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(maat_distributed_tr_t0, maat_order_principle__distributed_maintenance_reading, theater_ratio, 0, 0.24).
narrative_ontology:measurement(maat_distributed_tr_t2, maat_order_principle__distributed_maintenance_reading, theater_ratio, 2, 0.26).
narrative_ontology:measurement(maat_distributed_tr_t4, maat_order_principle__distributed_maintenance_reading, theater_ratio, 4, 0.28).
narrative_ontology:measurement(maat_distributed_tr_t6, maat_order_principle__distributed_maintenance_reading, theater_ratio, 6, 0.3).
narrative_ontology:measurement(maat_distributed_tr_t8, maat_order_principle__distributed_maintenance_reading, theater_ratio, 8, 0.32).
narrative_ontology:measurement(maat_distributed_tr_t10, maat_order_principle__distributed_maintenance_reading, theater_ratio, 10, 0.34).
narrative_ontology:measurement(maat_distributed_tr_t12, maat_order_principle__distributed_maintenance_reading, theater_ratio, 12, 0.35).

% Extraction over time
narrative_ontology:measurement(maat_distributed_be_t0, maat_order_principle__distributed_maintenance_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(maat_distributed_be_t2, maat_order_principle__distributed_maintenance_reading, base_extractiveness, 2, 0.32).
narrative_ontology:measurement(maat_distributed_be_t4, maat_order_principle__distributed_maintenance_reading, base_extractiveness, 4, 0.33).
narrative_ontology:measurement(maat_distributed_be_t6, maat_order_principle__distributed_maintenance_reading, base_extractiveness, 6, 0.35).
narrative_ontology:measurement(maat_distributed_be_t8, maat_order_principle__distributed_maintenance_reading, base_extractiveness, 8, 0.36).
narrative_ontology:measurement(maat_distributed_be_t10, maat_order_principle__distributed_maintenance_reading, base_extractiveness, 10, 0.37).
narrative_ontology:measurement(maat_distributed_be_t12, maat_order_principle__distributed_maintenance_reading, base_extractiveness, 12, 0.38).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(maat_order_principle__distributed_maintenance_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(maat_order_principle__distributed_maintenance_reading, identity_coordination).
narrative_ontology:affects_constraint(maat_order_principle__distributed_maintenance_reading, maat_order_principle__divine_mandate_reading).
narrative_ontology:affects_constraint(maat_order_principle__distributed_maintenance_reading, maat_order_principle__reciprocity_reading).

% DUAL FORMULATION NOTE:
% This story is one of three readings of the maat_order_principle kernel. The distributed-maintenance reading emphasizes accountability across stations; the divine-mandate reading locates Ma'at in the ruler; the reciprocity reading frames it as a bilateral pact. They share sources but differ in epsilon and in the direction of accountability, so they are separate constraints rather than one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

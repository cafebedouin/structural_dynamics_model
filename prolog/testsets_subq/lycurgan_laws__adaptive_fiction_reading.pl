% ============================================================================
% CONSTRAINT STORY: lycurgan_laws__adaptive_fiction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_lycurgan_laws__adaptive_fiction_reading, []).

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
 *   constraint_id: lycurgan_laws__adaptive_fiction_reading
 *   human_readable: Lycurgan Immutability as Adaptive Fiction
 *   domain: political_philosophy/constitutional_theory
 *
 * SUMMARY:
 *   The Lycurgan settlement of Sparta presented itself as an unalterable
 *   ancestral order: an unwritten constitution ascribed to a divine lawgiver,
 *   guarded by an oath against change and by Delphic sanction. This
 *   constraint is that immutability norm together with the interpretive
 *   apparatus around it, read as an adaptive fiction. On this reading the
 *   rhetoric of fixity was maintained by the very offices that adjusted the
 *   order through interpretation, decree, and restorationist reform: the
 *   ephors, the kings, and the council of elders. The mountain claim is the
 *   public face of a structure that coordinated a citizen elite and drew
 *   tribute and labor from the helot and perioikoi population, while its own
 *   agents quietly revised its operation. The reading explains why the
 *   decisive third-century reforms were argued as restorations, and why the
 *   citizen body's collapse is better traced to enforcement failure in the
 *   mess and allotment system than to rigidity as such.
 *
 * KEY AGENTS:
 *   - ephorate: agenda setter, secondary beneficiary [institutional/constrained] - enforces the ancestral order and controls its interpretation
 *   - dyarchy_kingship: agenda setter, secondary beneficiary [institutional/constrained] - hereditary authority legitimated by the sacred frame
 *   - gerousia: agenda setter, secondary beneficiary [institutional/constrained] - life-tenured council that filters what the assembly may decide
 *   - spartiate_landholding_elite: beneficiary [powerful/arbitrage] - accumulates allotments while the citizen body shrinks
 *   - homoioi_citizen_soldiery: payer, secondary beneficiary [organized/constrained] - receives helot rent and bears the training and mess dues
 *   - hypomeiones_inferiors: payer [powerless/constrained] - disfranchised former citizens with no voice
 *   - helots: payer [powerless/trapped] - enslaved cultivators under ritual war and secret killing
 *   - perioikoi: payer, secondary beneficiary [moderate/constrained] - free but politically excluded town residents who serve in the army
 *   - reformist_kings: agenda setter, secondary payer [powerful/identity_locked] - Agis IV and Cleomenes III, who could only propose change as restoration
 *   - spartan_women: excluded [moderate/constrained] - property holders without political voice
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(lycurgan_laws__adaptive_fiction_reading, 0.72).
domain_priors:suppression_score(lycurgan_laws__adaptive_fiction_reading, 0.6).
domain_priors:theater_ratio(lycurgan_laws__adaptive_fiction_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(lycurgan_laws__adaptive_fiction_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(lycurgan_laws__adaptive_fiction_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(lycurgan_laws__adaptive_fiction_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(lycurgan_laws__adaptive_fiction_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(lycurgan_laws__adaptive_fiction_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(lycurgan_laws__adaptive_fiction_reading, tangled_rope).
narrative_ontology:human_readable(lycurgan_laws__adaptive_fiction_reading, "Lycurgan Immutability as Adaptive Fiction").
narrative_ontology:topic_domain(lycurgan_laws__adaptive_fiction_reading, "political_philosophy/constitutional_theory").

domain_priors:requires_active_enforcement(lycurgan_laws__adaptive_fiction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(lycurgan_laws__adaptive_fiction_reading, '3f43cfb6-04b2-456c-8df6-cdd743760bcf').
narrative_ontology:cs_kernel_codification('3f43cfb6-04b2-456c-8df6-cdd743760bcf', distributed).
narrative_ontology:cs_authority_grounding('3f43cfb6-04b2-456c-8df6-cdd743760bcf', extraction).
narrative_ontology:cs_interpretation_layer_present('3f43cfb6-04b2-456c-8df6-cdd743760bcf').
narrative_ontology:cs_reading_relation('3f43cfb6-04b2-456c-8df6-cdd743760bcf', lycurgan_laws__sacral_fidelity_reading, coexists_with).
narrative_ontology:cs_reading_relation('3f43cfb6-04b2-456c-8df6-cdd743760bcf', lycurgan_laws__demographic_trap_reading, influences).
narrative_ontology:cs_axiom('3f43cfb6-04b2-456c-8df6-cdd743760bcf', foundational, immutability_rhetoric_masked_adaptation).
narrative_ontology:cs_axiom_status(immutability_rhetoric_masked_adaptation, holdable).
narrative_ontology:cs_axiom_grounding('3f43cfb6-04b2-456c-8df6-cdd743760bcf', immutability_rhetoric_masked_adaptation, empirically_contingent).
narrative_ontology:cs_axiom('3f43cfb6-04b2-456c-8df6-cdd743760bcf', secondary, oliganthropia_from_enforcement_failure).
narrative_ontology:cs_axiom_status(oliganthropia_from_enforcement_failure, holdable).
narrative_ontology:cs_axiom_grounding('3f43cfb6-04b2-456c-8df6-cdd743760bcf', oliganthropia_from_enforcement_failure, empirically_contingent).
narrative_ontology:cs_reference_frame('3f43cfb6-04b2-456c-8df6-cdd743760bcf', living_ancestral_constitution).
narrative_ontology:cs_drift_state('3f43cfb6-04b2-456c-8df6-cdd743760bcf', cleomenic_reform, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('3f43cfb6-04b2-456c-8df6-cdd743760bcf', '').
narrative_ontology:cs_kernel_id(lycurgan_laws__adaptive_fiction_reading, lycurgan_laws).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(lycurgan_laws__adaptive_fiction_reading, ephorate).
narrative_ontology:constraint_beneficiary(lycurgan_laws__adaptive_fiction_reading, dyarchy_kingship).
narrative_ontology:constraint_beneficiary(lycurgan_laws__adaptive_fiction_reading, gerousia).
narrative_ontology:constraint_beneficiary(lycurgan_laws__adaptive_fiction_reading, spartiate_landholding_elite).
narrative_ontology:constraint_victim(lycurgan_laws__adaptive_fiction_reading, helots).
narrative_ontology:constraint_victim(lycurgan_laws__adaptive_fiction_reading, hypomeiones_inferiors).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(lycurgan_laws__adaptive_fiction_reading, homoioi_citizen_soldiery).
narrative_ontology:constraint_beneficiary(lycurgan_laws__adaptive_fiction_reading, perioikoi).
narrative_ontology:constraint_victim(lycurgan_laws__adaptive_fiction_reading, homoioi_citizen_soldiery).
narrative_ontology:constraint_victim(lycurgan_laws__adaptive_fiction_reading, perioikoi).
narrative_ontology:constraint_victim(lycurgan_laws__adaptive_fiction_reading, reformist_kings).
narrative_ontology:constraint_vindicates(lycurgan_laws__adaptive_fiction_reading, restoration_as_sole_legitimate_reform_idiom).
narrative_ontology:constraint_vindicates(lycurgan_laws__adaptive_fiction_reading, mixed_constitution_stability).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Five annually elected officials who preside over the assembly, judge disputes, supervise the young, and can prosecute even kings. They speak for the ancestral order and are its chief interpreters, and their decisions accumulate as binding practice while the order is declared unchanged. They gain standing and leverage from controlling that interpretive machinery; each serves one year and is subject to audit afterward.
narrative_ontology:constraint_stakeholder(lycurgan_laws__adaptive_fiction_reading, ephorate, agenda_setter,
    institutional, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(lycurgan_laws__adaptive_fiction_reading, ephorate, beneficiary).

% The two hereditary kings hold priestly, judicial, and military roles and sit on the council of elders. Their authority is legitimated by the sacred ancestral frame, and they participate in adding riders to the founding utterance. They can be fined or exiled by the ephors, and the reforming kings who tried to reopen the settlement were killed or driven out.
narrative_ontology:constraint_stakeholder(lycurgan_laws__adaptive_fiction_reading, dyarchy_kingship, agenda_setter,
    institutional, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(lycurgan_laws__adaptive_fiction_reading, dyarchy_kingship, beneficiary).

% The council of twenty-eight elders plus the kings, holding life tenure. It sets the agenda for the assembly and filters what may be decided. Its members come from the wealthiest families, and their position depends on the order being treated as fixed while interpretation stays in their hands.
narrative_ontology:constraint_stakeholder(lycurgan_laws__adaptive_fiction_reading, gerousia, agenda_setter,
    institutional, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(lycurgan_laws__adaptive_fiction_reading, gerousia, beneficiary).

% Wealthy Spartiate households that accumulated land through inheritance, dowries, and the failure of others to pay mess dues. By the late period they hold most of the allotments while the number of full citizens shrinks. The immutability rhetoric shields their holdings from redistribution, and they can work both the ancestral idiom and the practical machinery of the state.
narrative_ontology:constraint_stakeholder(lycurgan_laws__adaptive_fiction_reading, spartiate_landholding_elite, beneficiary,
    powerful, biographical, arbitrage, regional).

% The body of full citizens who hold allotments, attend the assembly, eat in the common messes, and serve in the phalanx. They receive helot rent and status but must pay mess dues and endure the training regimen. Those who cannot pay lose citizenship, and their number declines across the period even as the rhetoric of equality persists.
narrative_ontology:constraint_stakeholder(lycurgan_laws__adaptive_fiction_reading, homoioi_citizen_soldiery, payer,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(lycurgan_laws__adaptive_fiction_reading, homoioi_citizen_soldiery, beneficiary).

% Former citizens who fell out through debt, failure to pay mess dues, or defeat in the training system. They remain in Laconia with no political voice and are watched as a source of resentment; the conspiracy led by Cinadon was suppressed at the start of the fourth century.
narrative_ontology:constraint_stakeholder(lycurgan_laws__adaptive_fiction_reading, hypomeiones_inferiors, payer,
    powerless, biographical, constrained, local).

% The enslaved cultivators of Messenia and Laconia who work the allotments and hand over a fixed share to the citizen householders. They live under the annual declaration of war, the secret killings, and military supervision, and they have revolted repeatedly, most seriously after the earthquake.
narrative_ontology:constraint_stakeholder(lycurgan_laws__adaptive_fiction_reading, helots, payer,
    powerless, generational, trapped, regional).

% The free residents of the surrounding towns who serve in the army, work the trades the citizens avoid, and have no share in political decisions. They are protected by the Spartan military order and also bear its campaigns and its limits on their autonomy.
narrative_ontology:constraint_stakeholder(lycurgan_laws__adaptive_fiction_reading, perioikoi, payer,
    moderate, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(lycurgan_laws__adaptive_fiction_reading, perioikoi, beneficiary).

% Kings such as Agis IV and Cleomenes III who proposed redistribution of land and cancellation of debts by claiming to restore the original order rather than to change it. They were opposed by the ephors and by the wealthy; Agis was executed and Cleomenes died in exile after arming non-citizens. Their fate shows the price of attempting revision in a polity whose idiom permits only restoration.
narrative_ontology:constraint_stakeholder(lycurgan_laws__adaptive_fiction_reading, reformist_kings, agenda_setter,
    powerful, biographical, identity_locked, regional).
narrative_ontology:stakeholder_secondary_role(lycurgan_laws__adaptive_fiction_reading, reformist_kings, payer).

% Women of the citizen households who inherit land and control a large share of Spartan wealth but hold no vote in the assembly or the councils. Their holdings grow as the citizen number shrinks, and they are blamed by Aristotle for the concentration that follows.
narrative_ontology:constraint_stakeholder(lycurgan_laws__adaptive_fiction_reading, spartan_women, excluded,
    moderate, biographical, constrained, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(lycurgan_laws__adaptive_fiction_reading, spartiate_landholding_elite).
narrative_ontology:fixing_cost_class(lycurgan_laws__adaptive_fiction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a stable citizen polity: it fixes who may interpret the ancestral order, keeps kings, elders, ephors, and assembly from open factional revision, and sustains the messes, the training system, and the army that made a small citizen body a credible ruler over a much larger subject population.
% TRANSFER_FUNCTION: Moves helot agricultural surplus to citizen households as allotment rent, moves deference and authority to the interpretive offices, and moves legitimacy to the ancestral order itself, so that any reform must be paid for in the currency of restoration.
% ABSENT_VOICES: Helots and perioikoi have no voice where the order is read; the disfranchised appear only in suppressed plots such as Cinadon's, and women hold property without a vote. The helot objection surfaces only as revolt, and the objection of the disfranchised only as conspiracy.
% DISAPPEARANCE_RATIONALE: If the immutability norm vanished overnight and open revision became normal, the interpretive offices would lose their central function, the property question would become immediately contestable (redistribution was already being demanded), the ritual-legal cover of helotage would be exposed to open attack, and the training system would be renegotiated. The third-century reforms show the shape of that rearrangement: redistribution, debt cancellation, arming of non-citizens, and a military revolution.
% FOUNDING_PROBLEM: To keep a small citizen body internally stable and militarily effective while it ruled a much larger enslaved population, by making the constitutional settlement immune to factional revision.
% FOUNDING_PROBLEM_CORROBORATION: Aristotle (Politics 1269-1274, 1306b) attests from outside the benefiting offices that the order suffered from the inequalities it denied, and Polybius (6.48-50) attests its decline; Plutarch transmits the internal tradition but writes within a philo-Laconian frame, and the reforming kings speak from inside the system. No helot testimony survives. The archaeological record and the Theban liberation of Messenia support the enforcement-failure account.
narrative_ontology:disappearance_verdict(lycurgan_laws__adaptive_fiction_reading, world_rearranges).
narrative_ontology:founding_problem_status(lycurgan_laws__adaptive_fiction_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(lycurgan_laws__adaptive_fiction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(lycurgan_laws__adaptive_fiction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(lycurgan_laws__adaptive_fiction_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(lycurgan_laws__adaptive_fiction_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(lycurgan_laws__adaptive_fiction_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(lycurgan_laws__adaptive_fiction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high and rising across the series (0.48 at the archaic consolidation to 0.72 at the Cleomenic moment). The order rests on helot cultivation transferred as rent to citizen households and on legitimacy collected by the offices that control interpretation; land concentration inside a shrinking citizen body raises the per-household transfer even as the number of households collapses. Suppression is a raw structural property (0.60) and is not scaled by scope: the training regimen, the annual war declaration against the helots, the secret killings, and the supervision of the messes are coercive machinery whatever the order's self-description. The suppression series peaks at the post-Peloponnesian-War crisis and then declines, which is the reading's causal claim in numbers: the enforcement apparatus failed rather than the order being too rigid to move. Theater rises from 0.15 to 0.55 because the immutability rhetoric grows more insistent as the actual order is adapted more, and because late rituals persist after the citizen body they served has shrunk. Accessibility collapse (0.60) and resistance (0.50) are moderate: helots were trapped yet revolted, and citizens had few alternatives yet produced reformers. Time points are years since 700 BCE (0 archaic consolidation, 100 the ephorate's ascendancy, 200 the late archaic order, 250 the helot revolt era, 300 the post-war crisis, 350 the post-Leuctra order, 400 the early Hellenistic order, 473 the Cleomenic reform), and all three series share that one grid so no metric is sampled on a different clock.
 *
 * PERSPECTIVAL GAP:
 *   From the offices' seats the order is ancestral coordination faithfully administered, and each adaptation is a reading of a stable law. From the helot seat the same order is hereditary servitude enforced by ritual war and secret killing. From the inferiors' seat it is a machine that converts a failed mess payment into political death. From the landholding elite's seat it is a shield for accumulated property. The engine computes these divergences from declared power, exit, and role; this commentary does not assign any seat a type.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary seats sit at the low end: the ephorate, the kingship, the council of elders, and the landholding elite receive legitimacy, authority, or rent while the order's costs flow past them. Target seats sit at the high end: helots are the most trapped and bear the largest transfer, and the disfranchised inferiors bear exclusion with few legal exits. Mixed seats sit near the middle: the homoioi receive helot rent and status but pay mess dues, training, and demographic risk, and the perioikoi receive military protection while bearing campaign service and political exclusion. The reformist kings are the anomalous seat: they hold high power but are locked to the Spartan idiom, so their exit from the constraint is unimaginable even as it costs them their lives.
 *
 * MANDATROPHY ANALYSIS:
 *   Taking the mountain claim at face value would describe a changeless natural order and miss both the extraction (helotage, land concentration) and the adaptation. Taking only the extraction would describe pure predation and miss the genuine coordination the order delivered among citizens (a stable mixed constitution, common messes, a functioning army) and the way the immutability fiction solved a real commitment problem among the elite. The tangled-rope classification keeps both, because coordination and extraction run through the same structure. It also guards against a piton reading: by the late period the order looks vestigial, but it was still being actively adapted and fought over (Agis, Cleomenes, Nabis), not merely performed.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is one reading of the lycurgan_laws kernel: was the immutability claim a real constitutional fixity, a sincerely held sacred commitment, or a maintained fiction that licensed covert adaptation?',
    'Cross-reading comparison within the lycurgan_laws family (sacral_fidelity_reading, demographic_trap_reading, adaptive_fiction_reading) against the ancient evidence: the Rhetra and its rider, the accumulated ephoral decisions, the restorationist framing of Agis IV and Cleomenes III, and the sacred-oath tradition reported by Plutarch.',
    'If the sacral reading holds, the constraint is closer to a genuine commitment with low extraction and the adaptation was marginal deviance; if the demographic-trap reading holds, the fiction was rigid exactly where it mattered and the collapse is attributable to unrevisability; this reading holds that adaptation was real but selective and that the costs fell outside the interpretive circle.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Kernel-level under-determination of what the immutability claim was doing.').

omega_variable(
    immutability_sincerity,
    'Was the immutability claim sincerely held as sacred ordinance by those who enforced it, or knowingly maintained as a legitimating fiction by the interpretive offices?',
    'Evidence of restorationist framing as the only accepted idiom of reform, the prosecutions and exiles of kings, and the accumulation of ephoral decisions never presented as revisions; comparison with other unwritten constitutions.',
    'If sincerely held, the suppression is normative commitment rather than enforcement of a fiction, the theater ratio falls, and the constraint moves toward rope; if maintained as fiction, the authored theater ratio and extractiveness stand.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(immutability_sincerity, empirical, 'Sincerity versus instrumental maintenance of the immutability claim.').

omega_variable(
    demographic_cause_attribution,
    'Did the collapse of the citizen body follow from unrevisability, or from enforcement failure in the allotment, inheritance, and mess-dues system that the fiction concealed?',
    'Land-tenure and household evidence (Aristotle''s report on women''s holdings, the shrinking number of allotments, the citizen counts at Leuctra) plus timing: concentration proceeded while the order was being adapted, not while it was frozen.',
    'If rigidity was causal, the demographic-trap reading is favored and part of this constraint''s extractiveness belongs to the immutability itself; if enforcement failure, the extraction sits in the property regime and the fiction was functional cover rather than the cause.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(demographic_cause_attribution, empirical, 'Causal attribution for oliganthropia.').

omega_variable(
    helotage_constraint_boundary,
    'Is helotage part of the Lycurgan-immutability constraint or a separate constraint that the same rhetoric protects?',
    'Epsilon-invariance check: measure the immutability norm alone (constitutional revision behavior) against the whole order including helotage; if extractiveness changes substantially with the observable, decompose into linked constraints.',
    'If helotage is a separate constraint, this story''s extractiveness falls and the classification shifts toward rope; if inseparable, the tangled-rope classification stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(helotage_constraint_boundary, conceptual, 'Scope of the constraint under epsilon-invariance.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(lycurgan_laws__adaptive_fiction_reading, 0, 473).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(lycu_tr_t0, lycurgan_laws__adaptive_fiction_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(lycu_tr_t100, lycurgan_laws__adaptive_fiction_reading, theater_ratio, 100, 0.22).
narrative_ontology:measurement(lycu_tr_t200, lycurgan_laws__adaptive_fiction_reading, theater_ratio, 200, 0.3).
narrative_ontology:measurement(lycu_tr_t250, lycurgan_laws__adaptive_fiction_reading, theater_ratio, 250, 0.35).
narrative_ontology:measurement(lycu_tr_t300, lycurgan_laws__adaptive_fiction_reading, theater_ratio, 300, 0.42).
narrative_ontology:measurement(lycu_tr_t350, lycurgan_laws__adaptive_fiction_reading, theater_ratio, 350, 0.48).
narrative_ontology:measurement(lycu_tr_t400, lycurgan_laws__adaptive_fiction_reading, theater_ratio, 400, 0.52).
narrative_ontology:measurement(lycu_tr_t473, lycurgan_laws__adaptive_fiction_reading, theater_ratio, 473, 0.55).

% Extraction over time
narrative_ontology:measurement(lycu_be_t0, lycurgan_laws__adaptive_fiction_reading, base_extractiveness, 0, 0.48).
narrative_ontology:measurement(lycu_be_t100, lycurgan_laws__adaptive_fiction_reading, base_extractiveness, 100, 0.54).
narrative_ontology:measurement(lycu_be_t200, lycurgan_laws__adaptive_fiction_reading, base_extractiveness, 200, 0.6).
narrative_ontology:measurement(lycu_be_t250, lycurgan_laws__adaptive_fiction_reading, base_extractiveness, 250, 0.63).
narrative_ontology:measurement(lycu_be_t300, lycurgan_laws__adaptive_fiction_reading, base_extractiveness, 300, 0.66).
narrative_ontology:measurement(lycu_be_t350, lycurgan_laws__adaptive_fiction_reading, base_extractiveness, 350, 0.69).
narrative_ontology:measurement(lycu_be_t400, lycurgan_laws__adaptive_fiction_reading, base_extractiveness, 400, 0.71).
narrative_ontology:measurement(lycu_be_t473, lycurgan_laws__adaptive_fiction_reading, base_extractiveness, 473, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(lycu_su_t0, lycurgan_laws__adaptive_fiction_reading, suppression_requirement, 0, 0.45).
narrative_ontology:measurement(lycu_su_t100, lycurgan_laws__adaptive_fiction_reading, suppression_requirement, 100, 0.52).
narrative_ontology:measurement(lycu_su_t200, lycurgan_laws__adaptive_fiction_reading, suppression_requirement, 200, 0.6).
narrative_ontology:measurement(lycu_su_t250, lycurgan_laws__adaptive_fiction_reading, suppression_requirement, 250, 0.68).
narrative_ontology:measurement(lycu_su_t300, lycurgan_laws__adaptive_fiction_reading, suppression_requirement, 300, 0.7).
narrative_ontology:measurement(lycu_su_t350, lycurgan_laws__adaptive_fiction_reading, suppression_requirement, 350, 0.64).
narrative_ontology:measurement(lycu_su_t400, lycurgan_laws__adaptive_fiction_reading, suppression_requirement, 400, 0.61).
narrative_ontology:measurement(lycu_su_t473, lycurgan_laws__adaptive_fiction_reading, suppression_requirement, 473, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(lycurgan_laws__adaptive_fiction_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(lycurgan_laws__adaptive_fiction_reading, lycurgan_laws__sacral_fidelity_reading).
narrative_ontology:affects_constraint(lycurgan_laws__adaptive_fiction_reading, lycurgan_laws__demographic_trap_reading).

% DUAL FORMULATION NOTE:
% The lycurgan_laws kernel decomposes into three linked readings that share a referent but differ in what the immutability claim was doing. The sacral-fidelity reading takes it as sincerely held sacred ordinance (lowest attributed extraction); the demographic-trap reading takes it as real unrevisability that caused the citizen body's collapse (highest attributed extraction to the norm itself); this adaptive-fiction reading takes it as a maintained fiction licensing selective adaptation, with decline traced to enforcement failure. Each is a separate constraint with its own epsilon; they are linked rather than merged because measuring the same order through the immutability claim alone versus through helotage changes epsilon substantially.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

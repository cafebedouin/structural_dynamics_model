% ============================================================================
% CONSTRAINT STORY: rbio_practice_norm_complex__sovereignty_maximalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_rbio_practice_norm_complex__sovereignty_maximalist_reading, []).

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
    narrative_ontology:cs_interpretation_layer_present/1,
    narrative_ontology:cs_kernel_id/2,
    narrative_ontology:cs_reading_relation/3,
    narrative_ontology:cs_axiom/3,
    narrative_ontology:cs_axiom_status/2,
    narrative_ontology:cs_axiom_grounding/3,
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: rbio_practice_norm_complex__sovereignty_maximalist_reading
 *   human_readable: Sovereignty-Maximalist Reading of the RBIO Practice/Norm Complex
 *   domain: international_relations/international_law/political_economy
 *
 * SUMMARY:
 *   The RBIO practice/norm complex is the body of Charter-based rules,
 *   Security Council practice, and legal doctrine governing whether outside
 *   actors may reach into a state's domestic conduct. This story is the
 *   sovereignty-maximalist reading of that kernel: sovereignty is absolute,
 *   norms are legitimate only where they protect a state from external
 *   interference, and humanitarian exceptions are pretexts for regime change.
 *   The reading is not a description of the existing order but a program for
 *   interpreting it strictly, and its operation has a double structure: it
 *   genuinely protects weak states from predation and genuinely denies
 *   populations any external recourse. The claim/metric gap is authored
 *   deliberately: the reading is claimed as a tangled rope because both the
 *   coordination and the extraction run through one rule, while the metrics
 *   describe how much extraction has accumulated as conditionality and
 *   intervention apparatus grew. The family is the three readings of this
 *   kernel; their epsilon values differ because each reading assesses the
 *   same standing arrangement against a different account of what the
 *   arrangement is for, and this one attributes the shield's benefit to
 *   sovereignty while its siblings attribute it to the state's consent or to
 *   hegemonic capture.
 *
 * KEY AGENTS:
 *   - great_power_incumbents: agenda-setter and beneficiary (powerful/arbitrage) â administer the exception machinery and can invoke either the shield or the exception
 *   - authoritarian_regimes: beneficiary (institutional/constrained) â collect impunity from the shield
 *   - small_state_governments: beneficiary (moderate/constrained) â collect protection from predation, bear conditionality
 *   - populations_under_repressive_governments: target (powerless/trapped) â bear the costs, have no external channel
 *   - civil_society_dissidents: target (powerless/identity_locked) â bear the costs, cannot exit without dissolving the work
 *   - humanitarian_protection_advocates: excluded (organized/constrained) â the voice the reading's classification suppresses
 *   - international_legal_scholarship: analytical observer (analytical/analytical) â supplies the vocabulary each reading uses
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(rbio_practice_norm_complex__sovereignty_maximalist_reading, 0.64).
domain_priors:suppression_score(rbio_practice_norm_complex__sovereignty_maximalist_reading, 0.76).
domain_priors:theater_ratio(rbio_practice_norm_complex__sovereignty_maximalist_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(rbio_practice_norm_complex__sovereignty_maximalist_reading, extractiveness, 0.64).
narrative_ontology:constraint_metric(rbio_practice_norm_complex__sovereignty_maximalist_reading, suppression_requirement, 0.76).
narrative_ontology:constraint_metric(rbio_practice_norm_complex__sovereignty_maximalist_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(rbio_practice_norm_complex__sovereignty_maximalist_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(rbio_practice_norm_complex__sovereignty_maximalist_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(rbio_practice_norm_complex__sovereignty_maximalist_reading, tangled_rope).
narrative_ontology:human_readable(rbio_practice_norm_complex__sovereignty_maximalist_reading, "Sovereignty-Maximalist Reading of the RBIO Practice/Norm Complex").
narrative_ontology:topic_domain(rbio_practice_norm_complex__sovereignty_maximalist_reading, "international_relations/international_law/political_economy").

domain_priors:requires_active_enforcement(rbio_practice_norm_complex__sovereignty_maximalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(rbio_practice_norm_complex__sovereignty_maximalist_reading, '94443efc-419d-4f46-892b-3c84de538b78').
narrative_ontology:cs_kernel_codification('94443efc-419d-4f46-892b-3c84de538b78', fixed_text).
narrative_ontology:cs_authority_grounding('94443efc-419d-4f46-892b-3c84de538b78', lineage).
narrative_ontology:cs_interpretation_layer_present('94443efc-419d-4f46-892b-3c84de538b78').
narrative_ontology:cs_reading_relation('94443efc-419d-4f46-892b-3c84de538b78', rbio_practice_norm_complex__liberal_institutional_reading, forecloses).
narrative_ontology:cs_reading_relation('94443efc-419d-4f46-892b-3c84de538b78', rbio_practice_norm_complex__hegemonic_extraction_reading, influences).
narrative_ontology:cs_axiom('94443efc-419d-4f46-892b-3c84de538b78', foundational, no_intervention_authority_beyond_self_defense).
narrative_ontology:cs_axiom_status(no_intervention_authority_beyond_self_defense, holdable).
narrative_ontology:cs_axiom_grounding('94443efc-419d-4f46-892b-3c84de538b78', no_intervention_authority_beyond_self_defense, deontological).
narrative_ontology:cs_axiom('94443efc-419d-4f46-892b-3c84de538b78', secondary, humanitarian_justification_predicts_regime_change).
narrative_ontology:cs_axiom_status(humanitarian_justification_predicts_regime_change, holdable).
narrative_ontology:cs_axiom_grounding('94443efc-419d-4f46-892b-3c84de538b78', humanitarian_justification_predicts_regime_change, empirically_contingent).
narrative_ontology:cs_created_at('94443efc-419d-4f46-892b-3c84de538b78', '').
narrative_ontology:cs_kernel_id(rbio_practice_norm_complex__sovereignty_maximalist_reading, rbio_practice_norm_complex).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(rbio_practice_norm_complex__sovereignty_maximalist_reading, authoritarian_regimes).
narrative_ontology:constraint_beneficiary(rbio_practice_norm_complex__sovereignty_maximalist_reading, great_power_incumbents).
narrative_ontology:constraint_beneficiary(rbio_practice_norm_complex__sovereignty_maximalist_reading, small_state_governments).
narrative_ontology:constraint_victim(rbio_practice_norm_complex__sovereignty_maximalist_reading, populations_under_repressive_governments).
narrative_ontology:constraint_victim(rbio_practice_norm_complex__sovereignty_maximalist_reading, civil_society_dissidents).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold permanent Security Council seats and staff the machinery that decides when the norm applies. They can invoke sovereignty to shield a client, invoke humanitarian exceptions to justify pressure on a rival, and treat either choice as consistent because they adjudicate the exceptions themselves. The reading costs them nothing it does not also let them suspend.
narrative_ontology:constraint_stakeholder(rbio_practice_norm_complex__sovereignty_maximalist_reading, great_power_incumbents, agenda_setter,
    powerful, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(rbio_practice_norm_complex__sovereignty_maximalist_reading, great_power_incumbents, beneficiary).

% Govern without external accountability and can cite non-interference as the governing rule of international society. Their conduct toward their own populations is placed outside the jurisdiction of any outside body, and critics of that conduct are cast as agents of foreign interference. The rule protects them whether or not they respect it themselves.
narrative_ontology:constraint_stakeholder(rbio_practice_norm_complex__sovereignty_maximalist_reading, authoritarian_regimes, beneficiary,
    institutional, generational, constrained, national).

% Depend on the non-interference rule for survival against larger neighbors; it is the only protection that does not require them to field an army or a patron. They invoke it sincerely, yet also bear the conditionality and sanctions that the same institutions apply when a great power wants leverage. Their protection and their exposure arrive through the same rule.
narrative_ontology:constraint_stakeholder(rbio_practice_norm_complex__sovereignty_maximalist_reading, small_state_governments, beneficiary,
    moderate, generational, constrained, national).

% Live under governments that can invoke the non-interference rule against any outside body that would investigate, document, or restrain them. Leaving means exile, and exile usually forfeits the language, family, and property that staying preserves. Their only available remedy is domestic, and the domestic authority is the party the rule protects.
narrative_ontology:constraint_stakeholder(rbio_practice_norm_complex__sovereignty_maximalist_reading, populations_under_repressive_governments, payer,
    powerless, biographical, trapped, national).

% Organize inside the state that the rule shields, and are cast as foreign-connected when they seek outside attention. Their work is tied to the country they are trying to change, so exit would dissolve the point of the work. International advocacy on their behalf is exactly the move the reading reclassifies as interference.
narrative_ontology:constraint_stakeholder(rbio_practice_norm_complex__sovereignty_maximalist_reading, civil_society_dissidents, payer,
    powerless, biographical, identity_locked, national).

% Argue for access and protection in atrocity cases and are heard as parties to regime change rather than as witnesses. They can negotiate access with a government but cannot contest the classification that makes their testimony suspect. Their evidence is admissible mainly when it supports inaction.
narrative_ontology:constraint_stakeholder(rbio_practice_norm_complex__sovereignty_maximalist_reading, humanitarian_protection_advocates, excluded,
    organized, biographical, constrained, global).

% Reconstructs the doctrine from Charter text, state practice, and Security Council resolutions, and produces the competing readings in circulation. It neither collects the protection nor bears the costs; it supplies the vocabulary each side uses.
narrative_ontology:constraint_stakeholder(rbio_practice_norm_complex__sovereignty_maximalist_reading, international_legal_scholarship, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(rbio_practice_norm_complex__sovereignty_maximalist_reading, authoritarian_regimes).
narrative_ontology:fixing_cost_class(rbio_practice_norm_complex__sovereignty_maximalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Keeps plural political communities with incompatible regimes from continuous war by making non-interference the default rule, and gives every state, including weak ones, formal standing against predation that does not depend on fielding power.
% TRANSFER_FUNCTION: Moves the decision of whether a population receives outside protection from international institutions to the government that controls the state, and moves legitimacy from the population to the incumbent as the sole authorized voice of the country.
% ABSENT_VOICES: Populations under repressive governments, dissidents, and protection advocates would object, and their objection cannot be registered in the norm's own register: the reading reclassifies outside advocacy on their behalf as the interference it prohibits. They are structurally excluded, not merely outvoted.
% DISAPPEARANCE_RATIONALE: If the maximalist reading vanished, the Security Council's jurisdictional shield would weaken, accountability mechanisms and humanitarian access would become more available, and states that rely on non-interference would have to negotiate protections on other grounds. Authoritarian regimes would lose their principal legal defense, trapped populations would gain channels, and great powers would lose the option of invoking either side at will.
% FOUNDING_PROBLEM: How plural political communities with incompatible regimes can coexist without hegemonic war, and how weak states can be protected from strong ones when the strong write the rules.
% FOUNDING_PROBLEM_CORROBORATION: Governments inside the beneficiary set attest the problem is live. Outside it: humanitarian protection advocates, dissidents, and international legal scholarship attest the coexistence problem is real but argue it was addressed by a conditional rather than absolute sovereignty, and treaty-body and special-rapporteur reporting documents populations for whom the state is the threat rather than the protector. No corroborating source attests the maximalist version specifically.
narrative_ontology:disappearance_verdict(rbio_practice_norm_complex__sovereignty_maximalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(rbio_practice_norm_complex__sovereignty_maximalist_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(rbio_practice_norm_complex__sovereignty_maximalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(rbio_practice_norm_complex__sovereignty_maximalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(rbio_practice_norm_complex__sovereignty_maximalist_reading, 0.64, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(rbio_practice_norm_complex__sovereignty_maximalist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(rbio_practice_norm_complex__sovereignty_maximalist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(rbio_practice_norm_complex__sovereignty_maximalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is high (0.64) because the rule's operation withholds accountability from incumbents and routes every claim on behalf of a population through the government being complained of. Suppression is higher (0.76) because the reading does not merely permit non-interference; it reclassifies advocacy as interference, which removes the vocabulary in which the excluded seats could object. Theater is moderate (0.38): humanitarian language is used as ritual cover while the jurisdictional shield does the work, and great powers perform both registers. All three tracked metrics are authored on one shared grid (1945, 1965, 1990, 2001, 2011, 2019, 2025) so no metric is sampled on a different time base; the rise across the grid tracks the growth of conditionality, sanctions, and protection doctrine alongside the persistence of the shield.
 *
 * PERSPECTIVAL GAP:
 *   From the incumbent government's seat the rule is the constitutional principle of plural coexistence and costs nothing it does not protect. From the trapped population's seat the same rule is a wall: the only authority that can investigate their treatment is the authority that invokes the rule. From the great power's seat the rule is one option among several, to be invoked or suspended. The engine computes these differences from the declared exits and roles; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the seats that collect from the rule: authoritarian regimes (impunity), great powers (selective invocation), and small states (protection from predation). Targets are the seats whose costs the rule's persistence depends on: populations under repressive governments (trapped, no exit) and dissidents (identity-locked, exit dissolves the work). The excluded seat, humanitarian advocates, is neither a declared beneficiary nor a victim: it is the voice the reading's classification suppresses. The receipt surface names authoritarian regimes as the seat the shield's gains demonstrably accrue to in the ordinary case; great powers capture a distinct discretionary channel (invoking either the shield or the exception), which is why they carry a beneficiary secondary role rather than the receipt.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading cannot be classified as pure coordination by pointing at the protection it gives small states, nor as pure extraction by pointing at the impunity it gives incumbents. Both run through the same rule and neither is separable from it: the shield that protects the weak is the shield that shelters the repressive. The tangled-rope claim records that inseparability. The omegas record what would separate them: evidence that the shield falls mainly on weak states would move the classification toward rope, evidence that it falls mainly on incumbents would move it toward snare.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment_location,
    'This story is one reading of the RBIO practice/norm complex kernel: where do the sibling readings disagree structurally?',
    'Compare this reading with the liberal-institutional and hegemonic-extraction readings of the same kernel. The readings agree on the Charter text and differ on (a) whether enforcement selectivity is a legitimacy defect or a capacity problem, and (b) whether the sovereignty shield''s beneficiary is the weak state or the incumbent regime. Cross-reading comparison of beneficiary sets and selectivity evidence locates the disagreement.',
    'If selectivity is a capacity problem (liberal reading), the extraction measured here is coordination cost and the classification moves toward rope. If the shield''s beneficiary is the incumbent regime rather than the state (hegemonic reading), the extraction is deliberate and the classification moves toward snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment_location, conceptual, 'Where the three readings structurally diverge on the same Charter kernel.').

omega_variable(
    humanitarian_exception_motive,
    'Are humanitarian exceptions in practice pretexts for regime change, as this reading holds, or do they sometimes protect populations the target government is harming?',
    'Case-level comparison of interventions'' stated aims against outcomes: whether the post-intervention authority was selected by the intervened population or by the intervening coalition, and whether civilian protection improved or deteriorated.',
    'If pretext is the general pattern, the maximalist reading''s structure stands and the extraction from trapped populations is the price of a shield that protects only incumbents. If protection is sometimes genuine, the rule''s suppression of those cases is a distinct cost attributable to the reading rather than to the underlying norm.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(humanitarian_exception_motive, empirical, 'Whether humanitarian justification predicts regime-change intent.').

omega_variable(
    sovereignty_shield_beneficiary,
    'Does the non-interference rule primarily protect weak states from predation, or incumbent governments from accountability?',
    'Tabulate which states were actually shielded in cases where intervention was considered and declined, and compare their power position and regime type.',
    'If the shield falls mainly on weak states, the coordination function dominates and the reading is closer to rope. If it falls mainly on incumbents regardless of state strength, the extraction dominates and the reading is closer to snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sovereignty_shield_beneficiary, empirical, 'Whether the protected party is the state or the government.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(rbio_practice_norm_complex__sovereignty_maximalist_reading, 1945, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(rbio_tr_t1945, rbio_practice_norm_complex__sovereignty_maximalist_reading, theater_ratio, 1945, 0.16).
narrative_ontology:measurement(rbio_tr_t1965, rbio_practice_norm_complex__sovereignty_maximalist_reading, theater_ratio, 1965, 0.21).
narrative_ontology:measurement(rbio_tr_t1990, rbio_practice_norm_complex__sovereignty_maximalist_reading, theater_ratio, 1990, 0.27).
narrative_ontology:measurement(rbio_tr_t2001, rbio_practice_norm_complex__sovereignty_maximalist_reading, theater_ratio, 2001, 0.32).
narrative_ontology:measurement(rbio_tr_t2011, rbio_practice_norm_complex__sovereignty_maximalist_reading, theater_ratio, 2011, 0.35).
narrative_ontology:measurement(rbio_tr_t2019, rbio_practice_norm_complex__sovereignty_maximalist_reading, theater_ratio, 2019, 0.37).
narrative_ontology:measurement(rbio_tr_t2025, rbio_practice_norm_complex__sovereignty_maximalist_reading, theater_ratio, 2025, 0.38).

% Extraction over time
narrative_ontology:measurement(rbio_be_t1945, rbio_practice_norm_complex__sovereignty_maximalist_reading, base_extractiveness, 1945, 0.48).
narrative_ontology:measurement(rbio_be_t1965, rbio_practice_norm_complex__sovereignty_maximalist_reading, base_extractiveness, 1965, 0.53).
narrative_ontology:measurement(rbio_be_t1990, rbio_practice_norm_complex__sovereignty_maximalist_reading, base_extractiveness, 1990, 0.57).
narrative_ontology:measurement(rbio_be_t2001, rbio_practice_norm_complex__sovereignty_maximalist_reading, base_extractiveness, 2001, 0.6).
narrative_ontology:measurement(rbio_be_t2011, rbio_practice_norm_complex__sovereignty_maximalist_reading, base_extractiveness, 2011, 0.62).
narrative_ontology:measurement(rbio_be_t2019, rbio_practice_norm_complex__sovereignty_maximalist_reading, base_extractiveness, 2019, 0.63).
narrative_ontology:measurement(rbio_be_t2025, rbio_practice_norm_complex__sovereignty_maximalist_reading, base_extractiveness, 2025, 0.64).

% Suppression requirement over time
narrative_ontology:measurement(rbio_su_t1945, rbio_practice_norm_complex__sovereignty_maximalist_reading, suppression_requirement, 1945, 0.52).
narrative_ontology:measurement(rbio_su_t1965, rbio_practice_norm_complex__sovereignty_maximalist_reading, suppression_requirement, 1965, 0.59).
narrative_ontology:measurement(rbio_su_t1990, rbio_practice_norm_complex__sovereignty_maximalist_reading, suppression_requirement, 1990, 0.65).
narrative_ontology:measurement(rbio_su_t2001, rbio_practice_norm_complex__sovereignty_maximalist_reading, suppression_requirement, 2001, 0.7).
narrative_ontology:measurement(rbio_su_t2011, rbio_practice_norm_complex__sovereignty_maximalist_reading, suppression_requirement, 2011, 0.73).
narrative_ontology:measurement(rbio_su_t2019, rbio_practice_norm_complex__sovereignty_maximalist_reading, suppression_requirement, 2019, 0.75).
narrative_ontology:measurement(rbio_su_t2025, rbio_practice_norm_complex__sovereignty_maximalist_reading, suppression_requirement, 2025, 0.76).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(rbio_practice_norm_complex__sovereignty_maximalist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(rbio_practice_norm_complex__sovereignty_maximalist_reading, rbio_practice_norm_complex__liberal_institutional_reading).
narrative_ontology:affects_constraint(rbio_practice_norm_complex__sovereignty_maximalist_reading, rbio_practice_norm_complex__hegemonic_extraction_reading).

% DUAL FORMULATION NOTE:
% The three readings are one constraint family over a single Charter kernel. They share the referent (the standing RBIO arrangement) and differ in epsilon: the liberal reading assesses the arrangement's extraction as capacity-limited coordination, the maximalist reading as interference plus impunity, the hegemonic reading as extraction across the whole project. They are separate stories because changing the reading changes epsilon, not because the facts differ.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

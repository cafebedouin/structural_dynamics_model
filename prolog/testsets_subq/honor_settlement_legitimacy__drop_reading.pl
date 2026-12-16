% ============================================================================
% CONSTRAINT STORY: honor_settlement_legitimacy__drop_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_honor_settlement_legitimacy__drop_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: honor_settlement_legitimacy__drop_reading
 *   human_readable: Honor Settlement Legitimacy (Drop Reading): Dueling as Persisting Fringe Practice
 *   domain: historical_sociology/legal_history/cultural_anthropology
 *
 * SUMMARY:
 *   This constraint is one reading of the honor_settlement_legitimacy kernel:
 *   the drop reading, which treats dueling's long decline as attrition rather
 *   than cognitive transformation. On this reading the honor repertoire was
 *   never eliminated; the practice lost its social base and its legal
 *   standing, but the normative option survived in residual honor cultures
 *   (military tribunals, Mediterranean and Southern American political
 *   classes, culture-of-honor regions, prison and street codes) and can be
 *   reactivated where state protection is distrusted. The constraint is the
 *   standing honor-settlement arrangement assessed from this reading's own
 *   lights: it coordinates reputation and settles status disputes, and it
 *   extracts from those bound by it, unevenly by class. Sibling readings are
 *   contraction_reading (dueling became unthinkable through framework
 *   transformation) and composite_reading (overdetermined mechanisms with a
 *   contraction edge); they describe the same kernel with different epsilon
 *   and are linked through network.affects_constraints rather than merged.
 *
 * KEY AGENTS:
 *   - dueling_aristocracy: agenda-setter and beneficiary (powerful/identity_locked) - administers the code and collects the status it confers
 *   - military_officer_corps: organized beneficiary and bearer (organized/identity_locked) - runs honor tribunals, pays with careers and lives
 *   - seconds_and_physicians: beneficiary (moderate/mobile) - administers the ritual and brokers satisfaction
 *   - provincial_honor_adherents: payer (moderate/constrained) - bound by the code without elite protection
 *   - subaltern_honor_defendants: payer (powerless/trapped) - prosecuted for the honor violence gentlemen settle privately
 *   - widows_and_dependents: payer (powerless/trapped) - inherit the costs without standing
 *   - women_of_honor_class: excluded (powerless/constrained) - their honor is the stake but not a seat
 *   - state_courts: agenda-setter and selective enforcer (institutional/constrained) - claims a monopoly on adjudication, enforces unevenly
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(honor_settlement_legitimacy__drop_reading, 0.6).
domain_priors:suppression_score(honor_settlement_legitimacy__drop_reading, 0.55).
domain_priors:theater_ratio(honor_settlement_legitimacy__drop_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(honor_settlement_legitimacy__drop_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(honor_settlement_legitimacy__drop_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(honor_settlement_legitimacy__drop_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(honor_settlement_legitimacy__drop_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(honor_settlement_legitimacy__drop_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(honor_settlement_legitimacy__drop_reading, tangled_rope).
narrative_ontology:human_readable(honor_settlement_legitimacy__drop_reading, "Honor Settlement Legitimacy (Drop Reading): Dueling as Persisting Fringe Practice").
narrative_ontology:topic_domain(honor_settlement_legitimacy__drop_reading, "historical_sociology/legal_history/cultural_anthropology").

domain_priors:requires_active_enforcement(honor_settlement_legitimacy__drop_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(honor_settlement_legitimacy__drop_reading, '3e9d93fc-7755-41db-856d-60fe4646fac9').
narrative_ontology:cs_kernel_codification('3e9d93fc-7755-41db-856d-60fe4646fac9', formalized).
narrative_ontology:cs_authority_grounding('3e9d93fc-7755-41db-856d-60fe4646fac9', practice).
narrative_ontology:cs_interpretation_layer_present('3e9d93fc-7755-41db-856d-60fe4646fac9').
narrative_ontology:cs_reading_relation('3e9d93fc-7755-41db-856d-60fe4646fac9', honor_settlement_legitimacy__contraction_reading, coexists_with).
narrative_ontology:cs_reading_relation('3e9d93fc-7755-41db-856d-60fe4646fac9', honor_settlement_legitimacy__composite_reading, coexists_with).
narrative_ontology:cs_axiom('3e9d93fc-7755-41db-856d-60fe4646fac9', foundational, honor_repertoire_survives_practice_decline).
narrative_ontology:cs_axiom_status(honor_repertoire_survives_practice_decline, holdable).
narrative_ontology:cs_axiom_grounding('3e9d93fc-7755-41db-856d-60fe4646fac9', honor_repertoire_survives_practice_decline, empirically_contingent).
narrative_ontology:cs_axiom('3e9d93fc-7755-41db-856d-60fe4646fac9', secondary, niche_persistence_tracks_state_capacity_gaps).
narrative_ontology:cs_axiom_status(niche_persistence_tracks_state_capacity_gaps, holdable).
narrative_ontology:cs_axiom_grounding('3e9d93fc-7755-41db-856d-60fe4646fac9', niche_persistence_tracks_state_capacity_gaps, empirically_contingent).
narrative_ontology:cs_reference_frame('3e9d93fc-7755-41db-856d-60fe4646fac9', honor_court_jurisdiction).
narrative_ontology:cs_drift_state('3e9d93fc-7755-41db-856d-60fe4646fac9', contemporary_legal_monopoly, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('3e9d93fc-7755-41db-856d-60fe4646fac9', '').
narrative_ontology:cs_kernel_id(honor_settlement_legitimacy__drop_reading, honor_settlement_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(honor_settlement_legitimacy__drop_reading, dueling_aristocracy).
narrative_ontology:constraint_beneficiary(honor_settlement_legitimacy__drop_reading, military_officer_corps).
narrative_ontology:constraint_beneficiary(honor_settlement_legitimacy__drop_reading, seconds_and_physicians).
narrative_ontology:constraint_victim(honor_settlement_legitimacy__drop_reading, provincial_honor_adherents).
narrative_ontology:constraint_victim(honor_settlement_legitimacy__drop_reading, subaltern_honor_defendants).
narrative_ontology:constraint_victim(honor_settlement_legitimacy__drop_reading, widows_and_dependents).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(honor_settlement_legitimacy__drop_reading, military_officer_corps).
narrative_ontology:constraint_vindicates(honor_settlement_legitimacy__drop_reading, honor_as_credible_collateral).
narrative_ontology:constraint_vindicates(honor_settlement_legitimacy__drop_reading, duel_as_bounded_conflict).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Officers, landowners, and politicians whose standing is constituted by the honor code. They convene honor courts, choose seconds, and negotiate the terms of satisfaction; peer juries drawn from their own circle usually acquit them. Refusing a challenge would cost them the standing the code underwrites, so exit means social death rather than a change of address. They collect the reputational credit the ritual produces.
narrative_ontology:constraint_stakeholder(honor_settlement_legitimacy__drop_reading, dueling_aristocracy, agenda_setter,
    powerful, biographical, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(honor_settlement_legitimacy__drop_reading, dueling_aristocracy, beneficiary).

% The officer corps administers honor tribunals and expects satisfaction from its members; an officer who declines is ostracized, passed over, or pressed to resign. It gains a professional identity grounded in personal risk and pays for that identity with careers, injuries, and lives. Its tribunals can override a man's own preference to settle.
narrative_ontology:constraint_stakeholder(honor_settlement_legitimacy__drop_reading, military_officer_corps, beneficiary,
    organized, biographical, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(honor_settlement_legitimacy__drop_reading, military_officer_corps, payer).

% The professionals who stage the encounter: seconds set distance and weapons and often broker the apology that ends the affair without blood; surgeons attend. They accumulate status, deference, and fees from administering the ritual, and they can decline a particular affair without losing caste.
narrative_ontology:constraint_stakeholder(honor_settlement_legitimacy__drop_reading, seconds_and_physicians, beneficiary,
    moderate, biographical, mobile, national).

% Provincial gentlemen, journalists, lawyers, and petty officials bound by the code without the metropolitan elite's protection. They must answer challenges to keep their names, face real legal exposure, and often have inferior seconds and surgeons. The code costs them time, risk, and money while granting a thinner version of the status it grants the aristocracy.
narrative_ontology:constraint_stakeholder(honor_settlement_legitimacy__drop_reading, provincial_honor_adherents, payer,
    moderate, biographical, constrained, regional).

% Working-class and marginalized men whose honor disputes are prosecuted as assault or murder. The insult that earns a gentleman a trial and an acquittal earns them prison or the gallows. They bear the code's costs without its exemptions, and their honor is real to them even where the law refuses to recognize it.
narrative_ontology:constraint_stakeholder(honor_settlement_legitimacy__drop_reading, subaltern_honor_defendants, payer,
    powerless, biographical, trapped, local).

% Families who lose a husband or father to a duel or an honor killing and inherit debt, shame, or feud obligations. They have no standing in the negotiation of satisfaction, cannot refuse its consequences, and are often dependent on the same honor circles that produced the challenge.
narrative_ontology:constraint_stakeholder(honor_settlement_legitimacy__drop_reading, widows_and_dependents, payer,
    powerless, biographical, trapped, local).

% Their reputation is the object over which many affairs are fought, but they cannot testify in honor courts, give or receive satisfaction, or set the code's terms. If given a seat they would object to being represented as the property of male honor; they are structurally absent from the settlement process and enter it only as stake or as mourner.
narrative_ontology:constraint_stakeholder(honor_settlement_legitimacy__drop_reading, women_of_honor_class, excluded,
    powerless, biographical, constrained, national).

% Claims a monopoly on legitimate violence and criminalizes private settlement, yet prosecutes unevenly: gentlemen are acquitted by peer juries while common men are convicted for comparable honor violence. It administers the legal environment the honor code survives inside, and its enforcement capacity largely determines where honor practice can persist.
narrative_ontology:constraint_stakeholder(honor_settlement_legitimacy__drop_reading, state_courts, agenda_setter,
    institutional, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(honor_settlement_legitimacy__drop_reading, dueling_aristocracy).
narrative_ontology:fixing_cost_class(honor_settlement_legitimacy__drop_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: The honor code settled status disputes and priced insult where courts were slow, distant, or captured by the same elite: a challenge, negotiated terms, and a public satisfaction established who had been wronged and what the wrong was worth. It also produced a professional identity for officers and a bounded alternative to feud escalation.
% TRANSFER_FUNCTION: It moves reputational credit and social rank between men, collateralized by bodily risk: the insulted party collects satisfaction, the insulter pays in apology or exposure, and seconds and surgeons collect status for administering the exchange. Money and time flow outward from participants to the ritual's infrastructure, and risk flows down to those with the least legal protection.
% ABSENT_VOICES: Women whose honor is the stake, common men prosecuted for the same honor violence gentlemen settle privately, clergy who condemned dueling, and the dead. They are absent from honor courts and from the negotiation of terms; their objections enter only through law reform, moral suasion, and after-the-fact prosecution.
% DISAPPEARANCE_RATIONALE: If the honor settlement vanished overnight, reputation disputes would route to defamation litigation, media, and other status institutions; military cohesion would need other mechanisms; street and prison honor codes would lose their normative vocabulary; and the families who bear its costs would be relieved. The arrangements depend on it in niches even as the wider society has replaced it.
% FOUNDING_PROBLEM: How to settle status disputes between armed equals, and enforce reputational claims, without a reliable state monopoly on adjudication or an escalation into feud.
% FOUNDING_PROBLEM_CORROBORATION: State courts and legal scholars attest the problem is solved by public adjudication; honor-culture adherents, ethnographers working on culture-of-honor dynamics, and criminologists of honor homicide attest it remains live where state protection is distrusted. Historians of the duel attest the original function from outside the benefiting class.
narrative_ontology:disappearance_verdict(honor_settlement_legitimacy__drop_reading, world_rearranges).
narrative_ontology:founding_problem_status(honor_settlement_legitimacy__drop_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(honor_settlement_legitimacy__drop_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(honor_settlement_legitimacy__drop_reading, 'none', 1).
narrative_ontology:epsilon_provenance(honor_settlement_legitimacy__drop_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(honor_settlement_legitimacy__drop_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(honor_settlement_legitimacy__drop_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(honor_settlement_legitimacy__drop_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Time points are integers 0, 40, 80, 120, 160, 200, standing for roughly 1820-2020; all three tracked metrics are authored on that single shared grid so none is sampled privately. The final time point matches base_properties. Extraction stays substantial (0.60) because the code still prices insult in bodily risk for those it binds and because its costs fall hardest on those with the least legal protection; it declines only modestly because the norm's grip on residual adherents did not fall with the practice's incidence. Suppression is a raw structural property and is not scaled by scope or power: it falls from 0.82 to 0.55 as the state's adjudicative monopoly and alternative status orders erode the code's coercive reach over the whole society, while remaining locally high inside niches (see the niche_suppression_mechanism omega). Theater rises from 0.18 to 0.45 as the ritual's performative content outlives its deterrent function.
 *
 * PERSPECTIVAL GAP:
 *   The same code reads as honor from the aristocracy's seat, as professional duty from the officer corps's seat, as criminal liability from the subaltern defendant's seat, and as grief and dependence from the widow's seat. The engine computes per-seat classifications from power, exit, and directionality; the authored claim does not adjudicate between them. The sharpest divergence is between gentlemen acquitted by peer juries and common men hanged for honor killings under the same normative vocabulary.
 *
 * DIRECTIONALITY LOGIC:
 *   The aristocracy, officer corps, and seconds are declared beneficiaries: the code underwrites their standing and, for the seconds, their professional identity. Provincial adherents, subaltern defendants, and widows are declared victims and seated as payers: they bear the code's costs and hold the least protection from them. Two overrides correct the derivation. The officer corps is declared a beneficiary but is identity-locked and career-exposed, so the organized atom is pushed toward symmetric (0.45). State courts appear as agenda-setters but are captured by the honor class they nominally prosecute, so the institutional atom is set at 0.35 rather than the beneficiary end.
 *
 * MANDATROPHY ANALYSIS:
 *   Classifying the honor settlement as pure rope would erase its asymmetric extraction: the coordination gains accrue to those who can duel with impunity while the risks concentrate on those who cannot. Classifying it as pure snare would erase the genuine dispute-settlement and deterrence function that made the practice usable and its abolition contested. The tangled-rope claim keeps both: the coordination is real and the extraction rides on it, which is why the founding problem reads contested rather than dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_drop_vs_contraction,
    'Does residual honor practice demonstrate a persisting normative repertoire (drop_reading) or a vestige compatible with dueling having become unthinkable (contraction_reading)?',
    'Compare contemporary honor-culture niches against the contraction reading''s prediction of cognitive unavailability: can adherents articulate the code, act on it, and recruit others into it, or do they treat it as inherited ritual? Ethnographic and experimental evidence from culture-of-honor settings, military tribunals, and prison and street codes decides.',
    'If the practice is vestigial, contraction governs and this reading''s persistence claim should be reduced to a residual; if it is live, honor settlement remains in the repertoire and this reading''s lower suppression with higher residual extraction profile is the correct measurement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_drop_vs_contraction, conceptual, 'Location of the kernel disagreement: persisting repertoire versus cognitive elimination.').

omega_variable(
    honor_culture_liveness_in_niches,
    'Is honor culture a live option in specific geographic and social niches, or a rhetorical residue without behavioral consequences?',
    'Culture-of-honor experiments, regional homicide and assault data, survey measures of honor endorsement, and ethnographic accounts of military, prison, and street codes.',
    'If not live, the drop reading collapses into the contraction reading; if live, dueling is suppressed but not eliminated from the normative repertoire, as this reading claims.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(honor_culture_liveness_in_niches, empirical, 'Whether residual honor culture is behaviorally live or merely rhetorical.').

omega_variable(
    coordination_framing_identity_vs_enforcement,
    'Is the honor code primarily identity coordination (membership and rank maintenance) or enforcement (a private adjudication and sanction system)?',
    'Ask which function''s failure would dissolve the practice: if honor status vanished, dueling would vanish; if enforcement vanished, feuds would escalate. Historical cases in which honor courts lost sanction power while status remained discriminate the two framings.',
    'The framing changes the Boltzmann coordination type and therefore the floor and coupling thresholds; it does not change the authored directionality, which rests on beneficiary and victim declarations.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_framing_identity_vs_enforcement, conceptual, 'Alternative framings of the honor code''s primary coordination function.').

omega_variable(
    niche_suppression_mechanism,
    'Does the fall in aggregate suppression understate the code''s grip inside residual niches?',
    'Compare refusal rates, ostracism outcomes, and exit costs inside honor-culture niches against aggregate measures; if identity-locked adherents face the same sanctions as before, local suppression is unchanged even as the aggregate falls.',
    'If local suppression remains high, the aggregate suppression measure understates the constraint''s effective grip on those it binds, and the directionality of residual adherents should be reassessed toward the full-target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(niche_suppression_mechanism, empirical, 'Whether aggregate suppression decline hides persistent local coercion.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(honor_settlement_legitimacy__drop_reading, 0, 200).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hono_tr_t0, honor_settlement_legitimacy__drop_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(hono_tr_t40, honor_settlement_legitimacy__drop_reading, theater_ratio, 40, 0.25).
narrative_ontology:measurement(hono_tr_t80, honor_settlement_legitimacy__drop_reading, theater_ratio, 80, 0.32).
narrative_ontology:measurement(hono_tr_t120, honor_settlement_legitimacy__drop_reading, theater_ratio, 120, 0.38).
narrative_ontology:measurement(hono_tr_t160, honor_settlement_legitimacy__drop_reading, theater_ratio, 160, 0.42).
narrative_ontology:measurement(hono_tr_t200, honor_settlement_legitimacy__drop_reading, theater_ratio, 200, 0.45).

% Extraction over time
narrative_ontology:measurement(hono_be_t0, honor_settlement_legitimacy__drop_reading, base_extractiveness, 0, 0.72).
narrative_ontology:measurement(hono_be_t40, honor_settlement_legitimacy__drop_reading, base_extractiveness, 40, 0.69).
narrative_ontology:measurement(hono_be_t80, honor_settlement_legitimacy__drop_reading, base_extractiveness, 80, 0.66).
narrative_ontology:measurement(hono_be_t120, honor_settlement_legitimacy__drop_reading, base_extractiveness, 120, 0.63).
narrative_ontology:measurement(hono_be_t160, honor_settlement_legitimacy__drop_reading, base_extractiveness, 160, 0.61).
narrative_ontology:measurement(hono_be_t200, honor_settlement_legitimacy__drop_reading, base_extractiveness, 200, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(hono_su_t0, honor_settlement_legitimacy__drop_reading, suppression_requirement, 0, 0.82).
narrative_ontology:measurement(hono_su_t40, honor_settlement_legitimacy__drop_reading, suppression_requirement, 40, 0.78).
narrative_ontology:measurement(hono_su_t80, honor_settlement_legitimacy__drop_reading, suppression_requirement, 80, 0.72).
narrative_ontology:measurement(hono_su_t120, honor_settlement_legitimacy__drop_reading, suppression_requirement, 120, 0.66).
narrative_ontology:measurement(hono_su_t160, honor_settlement_legitimacy__drop_reading, suppression_requirement, 160, 0.6).
narrative_ontology:measurement(hono_su_t200, honor_settlement_legitimacy__drop_reading, suppression_requirement, 200, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(honor_settlement_legitimacy__drop_reading, identity_coordination).
narrative_ontology:affects_constraint(honor_settlement_legitimacy__drop_reading, honor_settlement_legitimacy__contraction_reading).
narrative_ontology:affects_constraint(honor_settlement_legitimacy__drop_reading, honor_settlement_legitimacy__composite_reading).

% DUAL FORMULATION NOTE:
% The honor_settlement_legitimacy kernel decomposes into three readings of one contested commitment: contraction (cognitive transformation), composite (overdetermined mechanisms with a contraction edge), and drop (attrition with a persisting repertoire). All three describe the same honor order with different epsilon and different victim sets; the drop reading keeps the norm live and so measures a smaller suppression collapse with a larger residual extraction in niches, while the contraction reading measures a near-total collapse of availability. They are linked as a family rather than merged because their epsilon values differ.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(honor_settlement_legitimacy__drop_reading, organized, 0.45).
constraint_indexing:directionality_override(honor_settlement_legitimacy__drop_reading, institutional, 0.35).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

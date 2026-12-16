% ============================================================================
% CONSTRAINT STORY: article_17_complementarity__national_primacy_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_article_17_complementarity__national_primacy_reading, []).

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
 *   constraint_id: article_17_complementarity__national_primacy_reading
 *   human_readable: Article 17 Complementarity Gate (National Primacy Reading)
 *   domain: international_law/criminal_justice/state_sovereignty
 *
 * SUMMARY:
 *   Article 17 of the Rome Statute makes a case inadmissible where a state
 *   with jurisdiction is investigating or prosecuting it, unless that state
 *   is unwilling or unable genuinely to act. This story instantiates the
 *   national-primacy reading of that kernel: national courts are presumed
 *   adequate, the ICC bears the burden of demonstrating otherwise, and
 *   unwillingness or inability is reserved for proceedings that are a sham or
 *   a system that has collapsed. On this reading complementarity is not an
 *   accountability trigger but a sovereignty-protection mechanism: it is the
 *   clause that made ratification possible for states that would never have
 *   accepted a court of first instance, and the clause that keeps the court
 *   dependent on cooperation from the states whose nationals it might charge.
 *   The metrics describe the standing arrangement as this reading sees it:
 *   substantial extraction from victims whose states have functioning but
 *   weak systems, moderate foreclosure of alternative forums, and a theater
 *   component in a genuineness review that rarely ends in a finding of
 *   unwillingness.
 *
 * KEY AGENTS:
 *   - sovereignty_maximizing_states: beneficiary (institutional/arbitrage) â hold the jurisdictional shield and control cooperation
 *   - national_judiciaries: beneficiary (institutional/mobile) â presumed adequate, keep the case and the custody
 *   - icc_chambers: agenda_setter (institutional/constrained) â administer the presumption under Articles 17 and 19
 *   - icc_office_of_the_prosecutor: payer (institutional/constrained) â carries the burden and absorbs the cost of deferral
 *   - atrocity_victims_in_weak_states: primary target (powerless/trapped) â bear the closure of the ICC route
 *   - victim_advocacy_coalitions: excluded (moderate/constrained) â heard as observers, not seated at the decision
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(article_17_complementarity__national_primacy_reading, 0.58).
domain_priors:suppression_score(article_17_complementarity__national_primacy_reading, 0.55).
domain_priors:theater_ratio(article_17_complementarity__national_primacy_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(article_17_complementarity__national_primacy_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(article_17_complementarity__national_primacy_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(article_17_complementarity__national_primacy_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(article_17_complementarity__national_primacy_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(article_17_complementarity__national_primacy_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(article_17_complementarity__national_primacy_reading, tangled_rope).
narrative_ontology:human_readable(article_17_complementarity__national_primacy_reading, "Article 17 Complementarity Gate (National Primacy Reading)").
narrative_ontology:topic_domain(article_17_complementarity__national_primacy_reading, "international_law/criminal_justice/state_sovereignty").

domain_priors:requires_active_enforcement(article_17_complementarity__national_primacy_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(article_17_complementarity__national_primacy_reading, '16042cbc-1233-4a74-aabe-9f3621a2e67b').
narrative_ontology:cs_kernel_codification('16042cbc-1233-4a74-aabe-9f3621a2e67b', fixed_text).
narrative_ontology:cs_authority_grounding('16042cbc-1233-4a74-aabe-9f3621a2e67b', lineage).
narrative_ontology:cs_interpretation_layer_present('16042cbc-1233-4a74-aabe-9f3621a2e67b').
narrative_ontology:cs_reading_relation('16042cbc-1233-4a74-aabe-9f3621a2e67b', article_17_complementarity__international_oversight_reading, coexists_with).
narrative_ontology:cs_axiom('16042cbc-1233-4a74-aabe-9f3621a2e67b', foundational, national_proceedings_presumed_genuine).
narrative_ontology:cs_axiom_status(national_proceedings_presumed_genuine, holdable).
narrative_ontology:cs_axiom_grounding('16042cbc-1233-4a74-aabe-9f3621a2e67b', national_proceedings_presumed_genuine, conventional).
narrative_ontology:cs_axiom('16042cbc-1233-4a74-aabe-9f3621a2e67b', secondary, icc_cooperation_dependence_grounds_deference).
narrative_ontology:cs_axiom_status(icc_cooperation_dependence_grounds_deference, holdable).
narrative_ontology:cs_axiom_grounding('16042cbc-1233-4a74-aabe-9f3621a2e67b', icc_cooperation_dependence_grounds_deference, instrumental).
narrative_ontology:cs_reference_frame('16042cbc-1233-4a74-aabe-9f3621a2e67b', national_jurisdiction_presumption).
narrative_ontology:cs_drift_state('16042cbc-1233-4a74-aabe-9f3621a2e67b', contemporary_icc_jurisprudence, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('16042cbc-1233-4a74-aabe-9f3621a2e67b', '').
narrative_ontology:cs_kernel_id(article_17_complementarity__national_primacy_reading, article_17_complementarity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(article_17_complementarity__national_primacy_reading, sovereignty_maximizing_states).
narrative_ontology:constraint_beneficiary(article_17_complementarity__national_primacy_reading, national_judiciaries).
narrative_ontology:constraint_victim(article_17_complementarity__national_primacy_reading, atrocity_victims_in_weak_states).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(article_17_complementarity__national_primacy_reading, icc_office_of_the_prosecutor).
narrative_ontology:constraint_vindicates(article_17_complementarity__national_primacy_reading, national_jurisdiction_primacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% States parties that negotiated Article 17 as the price of joining the court. They can invoke admissibility, decide how much to cooperate (arrests, records, transfer of suspects), and press the Assembly of States Parties on budget and judicial elections. Under this reading the gate gives them dispositive authority over cases touching their nationals or their territory without their having to produce a credible trial, and the option of simply not cooperating stays open to them.
narrative_ontology:constraint_stakeholder(article_17_complementarity__national_primacy_reading, sovereignty_maximizing_states, beneficiary,
    institutional, generational, arbitrage, global).

% Domestic courts, prosecutors, and investigating magistrates whose proceedings are presumed genuine. A file that is slow, under-funded, or limited to one low-level suspect still bars the ICC, and the judiciary keeps the case, the custody, and the institutional standing. The standard they are measured against is a sham standard rather than an effectiveness standard; their practical way out of ICC scrutiny is to keep doing something.
narrative_ontology:constraint_stakeholder(article_17_complementarity__national_primacy_reading, national_judiciaries, beneficiary,
    institutional, generational, mobile, national).

% Pre-trial, trial, and appeals chambers that decide admissibility under Articles 17 and 19. Under this reading they administer a presumption: absent a demonstrated sham or a collapsed system the case is inadmissible, so their decisional room is set by what the state shows and by what the prosecutor can prove about the state's proceedings. They command no enforcement of their own and depend on states to execute their orders.
narrative_ontology:constraint_stakeholder(article_17_complementarity__national_primacy_reading, icc_chambers, agenda_setter,
    institutional, generational, constrained, global).

% Carries the burden this reading places on the court: to show that a state's proceedings are not genuine before the chambers will let a case proceed, often without access to the state's files. It absorbs the cost of deferral when it loses: closed dockets, years of preliminary examination, raised expectations among victims. Its preliminary-examination record is the empirical surface against which the presumption is measured.
narrative_ontology:constraint_stakeholder(article_17_complementarity__national_primacy_reading, icc_office_of_the_prosecutor, payer,
    institutional, generational, constrained, global).

% Survivors of crimes within the court's jurisdiction whose state has a functioning but slow, under-resourced, or politically compromised justice system. Their state's proceedings close the ICC's door under this reading without any outcome they recognize as justice. They may submit observations in admissibility proceedings but cannot compel a determination, and the other forums (third-state prosecution, civil claims, regional courts) are distant, expensive, or nonexistent. The side of the gate that decides is held by the state they are complaining about.
narrative_ontology:constraint_stakeholder(article_17_complementarity__national_primacy_reading, atrocity_victims_in_weak_states, payer,
    powerless, biographical, trapped, local).

% Legal representatives and NGOs that file observations under Article 19 and press for admissibility hearings. They are heard but not seated: the question is litigated among the prosecutor, the state, and the chambers, and the standard does not encode their reading of the record. They can neither appeal a deferral on the victims' behalf nor force the prosecutor to investigate a state's proceedings.
narrative_ontology:constraint_stakeholder(article_17_complementarity__national_primacy_reading, victim_advocacy_coalitions, excluded,
    moderate, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(article_17_complementarity__national_primacy_reading, sovereignty_maximizing_states).
narrative_ontology:fixing_cost_class(article_17_complementarity__national_primacy_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates criminal jurisdiction between national systems and the ICC so that the same conduct is not pursued twice, so that custody and evidence sit with the authority that holds them, and so that a court with no police force can operate through the states that have one.
% TRANSFER_FUNCTION: Moves case-dispositive authority, and the costs of investigation, custody, and trial, from the ICC to national systems; and moves the risk of non-prosecution in the other direction, from states and their officials onto victims. Cooperation that states would extend or withhold anyway becomes the currency that closes the court's docket.
% ABSENT_VOICES: Atrocity victims in states with functioning-but-unwilling or under-resourced systems have no seat at the admissibility table; victim representatives may only submit observations. Third-state prosecutors with universal-jurisdiction claims and would-be ICC investigators are outside the conversation as well. They would argue that a proceeding which ends in the shielding of one perpetrator, or which tries only the least responsible, should not close the court's gate.
% DISAPPEARANCE_RATIONALE: Without the presumption the ICC becomes a court of first instance over the same cases: it would demand arrests through states that would refuse them, its budget would be fought over in the Assembly of States Parties by those same states, and non-party states would harden. The docket would expand and prosecutorial selection, not consent, would carry the institution's legitimacy.
% FOUNDING_PROBLEM: How to build a permanent international criminal court in a world of sovereign states: the Rome Conference needed a court that states would ratify and cooperate with, which meant a court that did not claim primacy over their own courts.
% FOUNDING_PROBLEM_CORROBORATION: The Rome Conference record and the negotiating positions of states, including the United States and the like-minded group, attest the consent problem from outside the beneficiary set. Whether it is still live is disputed by parties outside that set: victim advocacy coalitions and much of the academic commentary attest that the problem was solved at ratification and that the presumption now shields perpetrators, while the OTP's own preliminary-examination record is cited on both sides, and national judiciaries and sovereignty-maximizing states attest that the problem remains live because cooperation remains voluntary.
narrative_ontology:disappearance_verdict(article_17_complementarity__national_primacy_reading, world_rearranges).
narrative_ontology:founding_problem_status(article_17_complementarity__national_primacy_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(article_17_complementarity__national_primacy_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(article_17_complementarity__national_primacy_reading, 'none', 1).
narrative_ontology:epsilon_provenance(article_17_complementarity__national_primacy_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(article_17_complementarity__national_primacy_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(article_17_complementarity__national_primacy_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(article_17_complementarity__national_primacy_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness ends at 0.58: the cost falls on victims whose states have functioning but slow, under-funded, or politically compromised systems, and the cost is the loss of the only forum with compulsory process and distance from the suspects. Suppression is 0.55 rather than higher because the constraint forecloses the ICC route without coercing anyone: there is no police power behind the presumption, only a jurisdictional bar, and some alternatives (third-state prosecution, civil remedy, regional courts) remain technically open. Theater is 0.35: the genuineness review is real work, but most of it produces deferral, and the elaborate Article 19 briefing over same conduct and same person seldom ends in a finding of unwillingness. Accessibility collapse (0.55) and resistance (0.45) describe a constraint that closes the main door while meeting continuing pushback from victim counsel and from parts of the OTP. The temporal series share one grid (0, 4, 8, 12, 16, 19, 22) so both metrics carry an authored value at every examined point; the trajectory rises as the presumption hardened from the court's early cooperation-seeking years through the state-challenge litigation.
 *
 * PERSPECTIVAL GAP:
 *   From the chambers' and states' seats the presumption is what makes the court legitimate and effective: a court that second-guesses national judges loses cooperation it cannot live without. From the victim's seat the same clause is a gate that closes on a file she cannot influence, held by the state whose officials she may be complaining about. The OTP sits between: it is institutionally bound to the presumption and professionally exposed to its cost. The engine computes each seat's experience from the structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Sovereignty-maximizing states collect the jurisdictional shield and choose how much cooperation to give (d near the beneficiary end, arbitrage-grade exit). National judiciaries keep the cases and the custody and are measured against a sham standard rather than an effectiveness standard (d near the beneficiary end, mobile). The chambers administer the presumption but are themselves bounded by state cooperation (near symmetric). The OTP carries the burden and absorbs the cost of deferral while collecting nothing (d nearer the target end than the other institutional seats, though it is not a victim). Atrocity victims in weak states are the full targets: powerless, trapped, local scope, no forum they can reach (d near 1.0). Victim advocacy coalitions are excluded rather than targeted: they bear the cost of exclusion from the determinative conversation, not a transfer.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether complementarity is coordination with an extraction component or extraction wearing coordination's clothes. The evidence for genuine coordination is that the ICC has no independent enforcement capacity and that duplicative proceedings are a real harm (the ne bis in idem problem is not invented). The evidence for extraction is that the presumption converts a minimal domestic proceeding into a jurisdictional bar, and that the states most invested in it are those whose officials are the most likely defendants. Tangled rope is the honest classification because both are true at once: a rope claim would ignore the victim set, and a snare claim would ignore the cooperation problem, which is real rather than staged. What tips the mandatrophy question is whether the founding problem (state consent) is still live: if it is, the presumption is doing real work; if it was solved at ratification and now only protects perpetrators, what remains is an inertial arrangement with a sovereignty story attached.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This story instantiates the national_primacy_reading of the article_17_complementarity kernel; what would the sibling international_oversight_reading change structurally?',
    'Compare against article_17_complementarity__international_oversight_reading: the sibling relocates the disagreement to the evidentiary threshold for unwilling or unable and allocates the burden to the state rather than the court, which expands the victim set beyond complete judicial collapse and lowers effective extraction for victims.',
    'If the sibling reading is the better account of Article 17''s object and purpose, this story''s victim set is too narrow and its extractiveness understated; if this reading is correct, the sibling overstates the court''s supervisory role and misallocates the burden the treaty assigns.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Committer structure: the reading axis of the Article 17 kernel and where the disagreement is located.').

omega_variable(
    burden_allocation_ambiguity,
    'Does Article 17 in operation place the burden of showing inadmissibility on the ICC, as this reading asserts, or on the state that challenges admissibility?',
    'Close reading of Article 19(2) to 19(4) together with the chambers'' rulings on state admissibility challenges in the Kenya, Libya, and CÃ´te d''Ivoire situations, and the OTP''s preliminary-examination practice, which filters cases before any state challenge is filed.',
    'If the de facto burden sits with the state once it engages Article 19, this reading describes the treaty''s aspiration rather than its operation and the extractiveness for victims is lower; if the OTP''s own deference is dispositive, the reading is accurate and the extractiveness is higher than authored.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(burden_allocation_ambiguity, empirical, 'Who actually bears the admissibility burden in ICC practice.').

omega_variable(
    genuineness_threshold,
    'Where is the line between inability (Article 17(3): total or substantial collapse of the judicial system) and unwillingness (Article 17(2): shielding, delay, impartiality) for a state with a functioning but compromised judiciary?',
    'Case-by-case examination of whether domestic proceedings cover the same conduct and the same persons, and whether a trial of a single low-level suspect bars the ICC from the senior perpetrators.',
    'A narrow reading of unwillingness leaves victims in weak states with no ICC route (higher extraction); a broad reading reopens the court and moves this story toward the sibling reading''s victim set.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(genuineness_threshold, conceptual, 'The unwillingness/inability boundary for functioning-but-compromised judiciaries.').

omega_variable(
    victim_standing_compellability,
    'Should victim representatives be able to compel an admissibility determination, or only submit observations?',
    'Normative assessment of Article 68(3) participation against the court''s control of its docket, informed by the Assembly of States Parties'' review process.',
    'If victims could compel determinations, the presumption would be tested case by case rather than asserted once per situation, lowering effective extraction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_standing_compellability, preference, 'Whether victim standing should be procedural or merely observational.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(article_17_complementarity__national_primacy_reading, 0, 22).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(arti_tr_t0, article_17_complementarity__national_primacy_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(arti_tr_t4, article_17_complementarity__national_primacy_reading, theater_ratio, 4, 0.22).
narrative_ontology:measurement(arti_tr_t8, article_17_complementarity__national_primacy_reading, theater_ratio, 8, 0.26).
narrative_ontology:measurement(arti_tr_t12, article_17_complementarity__national_primacy_reading, theater_ratio, 12, 0.3).
narrative_ontology:measurement(arti_tr_t16, article_17_complementarity__national_primacy_reading, theater_ratio, 16, 0.32).
narrative_ontology:measurement(arti_tr_t19, article_17_complementarity__national_primacy_reading, theater_ratio, 19, 0.34).
narrative_ontology:measurement(arti_tr_t22, article_17_complementarity__national_primacy_reading, theater_ratio, 22, 0.35).

% Extraction over time
narrative_ontology:measurement(arti_be_t0, article_17_complementarity__national_primacy_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(arti_be_t4, article_17_complementarity__national_primacy_reading, base_extractiveness, 4, 0.46).
narrative_ontology:measurement(arti_be_t8, article_17_complementarity__national_primacy_reading, base_extractiveness, 8, 0.5).
narrative_ontology:measurement(arti_be_t12, article_17_complementarity__national_primacy_reading, base_extractiveness, 12, 0.54).
narrative_ontology:measurement(arti_be_t16, article_17_complementarity__national_primacy_reading, base_extractiveness, 16, 0.56).
narrative_ontology:measurement(arti_be_t19, article_17_complementarity__national_primacy_reading, base_extractiveness, 19, 0.57).
narrative_ontology:measurement(arti_be_t22, article_17_complementarity__national_primacy_reading, base_extractiveness, 22, 0.58).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(article_17_complementarity__national_primacy_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(article_17_complementarity__national_primacy_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(article_17_complementarity__national_primacy_reading, article_17_complementarity__international_oversight_reading).

% DUAL FORMULATION NOTE:
% Article 17 complementarity is a kernel: one clause, two structurally distinct constraints. This reading (national primacy) has the higher extraction for victims because fewer cases reach the ICC; the sibling oversight reading has the lower. They are linked as a constraint family and never averaged: each has its own beneficiary and victim structure and its own stakeholder set.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

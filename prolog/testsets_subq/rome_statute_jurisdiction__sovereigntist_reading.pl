% ============================================================================
% CONSTRAINT STORY: rome_statute_jurisdiction__sovereigntist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_rome_statute_jurisdiction__sovereigntist_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: rome_statute_jurisdiction__sovereigntist_reading
 *   human_readable: Rome Statute Jurisdiction as Consent-Conditional Delegation (Sovereigntist Reading)
 *   domain: international_law/treaty_interpretation/institutional_authority
 *
 * SUMMARY:
 *   The Rome Statute's jurisdictional architecture conditions the Court's
 *   authority on state consent: the Court may act where the territorial or
 *   nationality state is a party, or where the Security Council refers a
 *   situation; national courts retain primary authority through
 *   complementarity; and nationals of non-party states are otherwise outside
 *   its reach. This story instantiates the sovereigntist reading of that
 *   architecture, on which the Statute is a conditional delegation whose
 *   legitimacy depends on the consent condition being real rather than
 *   ceremonial. The extractiveness referent is the standing arrangement, the
 *   Court's actual jurisdictional practice, assessed by this reading's own
 *   lights: how far practice has drifted from the consent model it claims to
 *   operate.
 *
 * KEY AGENTS:
 *   - office_of_the_prosecutor: agenda setter (institutional/constrained) - exercises discretionary jurisdiction and tests the consent limits
 *   - assembly_of_states_party: agenda setter (organized/constrained) - administers the treaty and carries amendment and withdrawal options
 *   - national_courts_of_states_party: primary beneficiary (institutional/mobile) - retain first-instance authority under complementarity
 *   - non_party_states: payer (powerful/constrained) - nationals exposed through territorial jurisdiction and referral without consent
 *   - unsc_permanent_members: beneficiary and secondary agenda setter (powerful/arbitrage) - hold the nonconsensual referral route and the veto
 *   - african_states_party: payer (organized/constrained) - carry most cases and cooperation demands
 *   - victim_communities: beneficiary (powerless/trapped) - receive the justice function slowly and conditionally
 *   - accused_individuals: payer (powerless/trapped) - bear warrant, detention, and trial
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(rome_statute_jurisdiction__sovereigntist_reading, 0.55).
domain_priors:suppression_score(rome_statute_jurisdiction__sovereigntist_reading, 0.55).
domain_priors:theater_ratio(rome_statute_jurisdiction__sovereigntist_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(rome_statute_jurisdiction__sovereigntist_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(rome_statute_jurisdiction__sovereigntist_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(rome_statute_jurisdiction__sovereigntist_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(rome_statute_jurisdiction__sovereigntist_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(rome_statute_jurisdiction__sovereigntist_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(rome_statute_jurisdiction__sovereigntist_reading, tangled_rope).
narrative_ontology:human_readable(rome_statute_jurisdiction__sovereigntist_reading, "Rome Statute Jurisdiction as Consent-Conditional Delegation (Sovereigntist Reading)").
narrative_ontology:topic_domain(rome_statute_jurisdiction__sovereigntist_reading, "international_law/treaty_interpretation/institutional_authority").

domain_priors:requires_active_enforcement(rome_statute_jurisdiction__sovereigntist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(rome_statute_jurisdiction__sovereigntist_reading, 'cc825706-c4af-425f-98fe-1031c9fbcf07').
narrative_ontology:cs_kernel_codification('cc825706-c4af-425f-98fe-1031c9fbcf07', fixed_text).
narrative_ontology:cs_authority_grounding('cc825706-c4af-425f-98fe-1031c9fbcf07', distributed).
narrative_ontology:cs_reading_relation('cc825706-c4af-425f-98fe-1031c9fbcf07', rome_statute_jurisdiction__universalist_reading, coexists_with).
narrative_ontology:cs_reading_relation('cc825706-c4af-425f-98fe-1031c9fbcf07', rome_statute_jurisdiction__hybrid_complementarity_reading, influences).
narrative_ontology:cs_axiom('cc825706-c4af-425f-98fe-1031c9fbcf07', foundational, jurisdiction_requires_state_consent).
narrative_ontology:cs_axiom_status(jurisdiction_requires_state_consent, holdable).
narrative_ontology:cs_axiom_grounding('cc825706-c4af-425f-98fe-1031c9fbcf07', jurisdiction_requires_state_consent, conventional).
narrative_ontology:cs_axiom('cc825706-c4af-425f-98fe-1031c9fbcf07', foundational, complementarity_is_deference_not_override).
narrative_ontology:cs_axiom_status(complementarity_is_deference_not_override, holdable).
narrative_ontology:cs_axiom_grounding('cc825706-c4af-425f-98fe-1031c9fbcf07', complementarity_is_deference_not_override, conventional).
narrative_ontology:cs_axiom('cc825706-c4af-425f-98fe-1031c9fbcf07', secondary, security_council_referral_is_the_only_nonconsensual_route).
narrative_ontology:cs_axiom_status(security_council_referral_is_the_only_nonconsensual_route, holdable).
narrative_ontology:cs_axiom_grounding('cc825706-c4af-425f-98fe-1031c9fbcf07', security_council_referral_is_the_only_nonconsensual_route, conventional).
narrative_ontology:cs_reference_frame('cc825706-c4af-425f-98fe-1031c9fbcf07', consent_conditioned_delegation).
narrative_ontology:cs_drift_state('cc825706-c4af-425f-98fe-1031c9fbcf07', contemporary_court_practice, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('cc825706-c4af-425f-98fe-1031c9fbcf07', '').
narrative_ontology:cs_kernel_id(rome_statute_jurisdiction__sovereigntist_reading, rome_statute_jurisdiction).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(rome_statute_jurisdiction__sovereigntist_reading, national_courts_of_states_party).
narrative_ontology:constraint_beneficiary(rome_statute_jurisdiction__sovereigntist_reading, unsc_permanent_members).
narrative_ontology:constraint_beneficiary(rome_statute_jurisdiction__sovereigntist_reading, victim_communities).
narrative_ontology:constraint_victim(rome_statute_jurisdiction__sovereigntist_reading, non_party_states).
narrative_ontology:constraint_victim(rome_statute_jurisdiction__sovereigntist_reading, african_states_party).
narrative_ontology:constraint_victim(rome_statute_jurisdiction__sovereigntist_reading, accused_individuals).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The Assembly administers the Court: it elects judges and the prosecutor, adopts the budget, and can propose amendments to the Statute. It is where consent-based authority is formally exercised, but its agenda is shaped by the Court's own institutional demands and by the prosecutor's situation selection. Individual states can withdraw under Article 127, yet leaving forfeits the seat at the table while the Court continues and jurisdiction already exercised is not undone.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__sovereigntist_reading, assembly_of_states_party, agenda_setter,
    organized, generational, constrained, global).

% The Office selects situations and cases, opens preliminary examinations, seeks Pre-Trial Chamber authorization for proprio motu investigations, and negotiates cooperation with states. Its discretionary reach is where the Statute's consent conditions are actually tested: it decides whether nationals of a non-party state are pursued under territorial jurisdiction and whether a national proceeding is genuine enough to defer. Its institutional authority grows with each accepted interpretation.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__sovereigntist_reading, office_of_the_prosecutor, agenda_setter,
    institutional, generational, constrained, global).

% National courts hold primary authority under the complementarity regime: where they are able and willing to investigate, the Court must defer. The arrangement subsidizes them with a backstop against institutional collapse and with the legitimacy of an external standard, while their own proceedings determine whether the Court can act. Their option is to act and keep the case, or to remain passive and hand it over.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__sovereigntist_reading, national_courts_of_states_party, beneficiary,
    institutional, generational, mobile, national).

% Non-party states have not consented to the Court's jurisdiction, yet their nationals can be prosecuted when conduct occurs on the territory of a state party, and can be referred by the Security Council. Territorial jurisdiction is not something they can opt out of by staying outside the treaty. Their options are to pressure the territorial state, shelter their nationals, work the Security Council where they hold leverage, or accept exposure where they do not.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__sovereigntist_reading, non_party_states, payer,
    powerful, generational, constrained, global).

% The permanent members of the Security Council can refer situations in states that have not consented and can block referrals with a veto. The referral power extends the Court's reach to non-party states, while the veto shields the members themselves and their allies from that same reach. They hold the nonconsensual route without bearing it.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__sovereigntist_reading, unsc_permanent_members, beneficiary,
    powerful, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(rome_statute_jurisdiction__sovereigntist_reading, unsc_permanent_members, agenda_setter).

% A large bloc of states party, many African governments have carried most of the Court's cases while their proposals for Security Council deference and for immunity of sitting heads of state were refused. They bear cooperation demands, the diplomatic costs of non-surrender disputes, and the perception of selective prosecution. Withdrawal is legally available and has been used, but it forfeits the Court's protections and the seat at the table.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__sovereigntist_reading, african_states_party, payer,
    organized, generational, constrained, continental).

% Communities that suffered atrocity crimes get a standing legal process, witness protection, and reparations mechanisms. The benefit is real but slow and conditional: long preliminary examinations, few trials, dependence on state cooperation, and no exit from the underlying situation. The Court's authority to act on their behalf is bounded by the same consent conditions the states contest.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__sovereigntist_reading, victim_communities, beneficiary,
    powerless, biographical, trapped, local).

% Individuals under warrant bear arrest, detention, trial, and sentence. They face the coercive apparatus of the arrangement with limited means to contest jurisdiction, though they can raise admissibility challenges under complementarity. Their exposure is real whether or not their state has consented, which makes them the concrete seat where the consent question is lived.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__sovereigntist_reading, accused_individuals, payer,
    powerless, biographical, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(rome_statute_jurisdiction__sovereigntist_reading, office_of_the_prosecutor).
narrative_ontology:fixing_cost_class(rome_statute_jurisdiction__sovereigntist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a standing multilateral court and a reciprocal cooperation network for investigating and trying genocide, war crimes, crimes against humanity, and aggression when national systems are unable or unwilling; allocates custody, evidence-sharing, and judicial labor among states instead of requiring each to build ad hoc tribunals.
% TRANSFER_FUNCTION: Moves jurisdictional authority, custody of suspects, funding, and legitimacy from states to the Court's organs; in the other direction, exposes non-party states whose nationals are prosecuted under territorial jurisdiction or referral to coercive process without their consent, and shifts the burden of accountability from perpetrators to victims through trial.
% ABSENT_VOICES: Non-party states are structurally absent from the Assembly yet subject to territorial jurisdiction; accused persons' home communities and victims in situations the prosecutor declines to pursue are also unheard; states that cannot fund national proceedings have no real seat at the admissibility table. Admitted, they would argue for consent-based limits on one side and for universal reach on the other.
% DISAPPEARANCE_RATIONALE: Without the Court and its cooperation network, atrocity cases would revert to national courts, ad hoc and hybrid tribunals authorized case by case, and Security Council measures. Outstanding warrants would lapse, the surrender network would dissolve, and the Assembly's budget and elections would lose their object, though national systems and advocacy organizations would continue their work.
% FOUNDING_PROBLEM: How to end impunity for the gravest crimes without creating a court that overrides national sovereignty: the post-Nuremberg and post-ad-hoc-tribunal problem of a permanent judicial body that states would actually accept.
% FOUNDING_PROBLEM_CORROBORATION: The Court's organs and many states party attest that impunity remains the live problem. From outside the beneficiary set: non-party governments such as the United States, China, Russia, India, and Israel attest that the Court has departed from the consent architecture; the African Union attests selective enforcement; and scholars on both sides dispute the same record. No single seat's attestation settles it.
narrative_ontology:disappearance_verdict(rome_statute_jurisdiction__sovereigntist_reading, world_rearranges).
narrative_ontology:founding_problem_status(rome_statute_jurisdiction__sovereigntist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(rome_statute_jurisdiction__sovereigntist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(rome_statute_jurisdiction__sovereigntist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(rome_statute_jurisdiction__sovereigntist_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(rome_statute_jurisdiction__sovereigntist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(rome_statute_jurisdiction__sovereigntist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(rome_statute_jurisdiction__sovereigntist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claim is tangled rope: the arrangement coordinates real work (a standing court, a surrender network, shared evidentiary standards) while allocating its coercive reach unevenly. Extractiveness is 0.55 because the consent architecture limits the Court's reach for states that can shelter their nationals, while territorial jurisdiction and referral expose those that cannot. Suppression is 0.55: compliance depends on legal obligation, arrest warrants, and cooperation demands rather than on participant preference. Theater is 0.45: complementarity review, preliminary examinations, and admissibility litigation consume much of the institution's activity while trial outcomes are few. Accessibility collapse is 0.40: national courts, ad hoc and hybrid tribunals, withdrawal, and non-cooperation remain available alternatives, each costly. Resistance is 0.60: non-party states, the African Union bloc, and withdrawing states actively contest the Court's reach. The temporal series runs on one shared grid: extractiveness rises as jurisdictional interpretations expanded, theater rises as examinations accumulated, and the suppression requirement rises with the number of coercive demands issued even though effective enforcement remains weak.
 *
 * PERSPECTIVAL GAP:
 *   From the prosecutor's seat the arrangement is a coordination device: a discretionary judicial actor applying a statute to situations it selects. From the non-party states' seat the same structure is a jurisdictional claim reaching their nationals without their consent, since territorial jurisdiction cannot be opted out of. From national courts it is a subsidy and a standard. From accused individuals it is a coercive process regardless of which state consented. The engine computes these divergences from power and exit; the authored metrics do not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations map to seats that collect without bearing the coercive cost: national courts of states party keep primary authority and are subsidized by the Court's backstop; Security Council permanent members hold the referral route and the veto without exposure; victim communities receive the justice function. Victim declarations map to seats that bear the arrangement's reach: non-party states whose nationals are exposed without consent, African states party that carry most cases and cooperation demands, and accused individuals who bear the coercive process directly. The agenda setters are not declared beneficiaries or victims: they administer the arrangement, and their directionality derives from the institutional seat rather than from collecting or paying. The receipt surface names the prosecutor's office as the seat where the gains concentrate, since discretionary authority grows with each accepted jurisdictional interpretation while the costs are distributed to the payer seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification keeps coordination and extraction distinct. If the consent architecture is genuine interstate coordination, the arrangement is a tangled rope rather than a snare: there are real beneficiaries (national courts, victims) and the extraction is asymmetric rather than total. The Article 12 question is the pivot: if territorial jurisdiction over non-party nationals is upheld, the consent story looks increasingly ceremonial and the arrangement drifts toward extraction without coordination; if it is rejected, the coordination reading is confirmed. The theater ratio tracks the middle: complementarity review and preliminary examinations are partly real function and partly the performance of a court that cannot secure custody of most suspects.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest_location,
    'This story instantiates the sovereigntist reading of kernel rome_statute_jurisdiction; where exactly does it diverge from the sibling readings?',
    'Structural comparison of the readings'' beneficiary sets and axioms: the readings diverge on whether consent is a necessary condition of jurisdiction (sovereigntist versus universalist) and on whether complementarity defers or balances (sovereigntist versus hybrid).',
    'A sibling reading would change the beneficiary set and the drift direction: under the universalist reading non-party nationals appear as beneficiaries of universal reach and the drift reads as revival pressure rather than practice drift.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_contest_location, conceptual, 'Location of the kernel contest across the three readings.').

omega_variable(
    consent_vs_practice_authority_framing,
    'Is the Statute''s authority grounded in state consent as a fixed condition, or in the practice of an institution whose mandate grows through exercise?',
    'Analysis of Assembly responses to Court interpretations, of amendment proposals, and of the Article 127 withdrawal record: sustained acceptance of expanded interpretations supports practice-based authority; amendment or withdrawal supports consent conditionality.',
    'If practice-based authority is the true framing, the consent axiom is no longer the kernel''s foundational premise and this reading collapses into the universalist reading, changing the baseline against which extractiveness is measured.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consent_vs_practice_authority_framing, conceptual, 'Whether the kernel''s authority is consent-conditional or practice-grown.').

omega_variable(
    article_12_territorial_scope,
    'Does Article 12(2)(a) permit jurisdiction over nationals of non-party states for conduct on the territory of a state party?',
    'Judicial interpretation on the record (Afghanistan Appeals Chamber ruling, Myanmar/Bangladesh and Ukraine authorizations), together with subsequent state practice and any Assembly response.',
    'If yes, non-party nationals are exposed without consent and the arrangement''s extractiveness rises; if no, the consent condition holds and the arrangement sits closer to pure coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(article_12_territorial_scope, empirical, 'Territorial jurisdiction over nationals of non-party states.').

omega_variable(
    complementarity_deference_threshold,
    'Does complementarity operate as deference to national proceedings or as an override through the genuineness test?',
    'Systematic coding of admissibility decisions (Kenya, Libya, CÃ´te d''Ivoire, Georgia, Venezuela) against the unwillingness and inability criteria, and comparison of same-person-same-conduct versus substantially-same-conduct standards.',
    'If the genuineness test operates as override, national courts'' primary authority is nominal and the balancing reading is falsified; if it operates as deference, the sovereigntist reading is structurally confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(complementarity_deference_threshold, empirical, 'Whether complementarity defers or overrides.').

omega_variable(
    unsc_referral_asymmetry,
    'Is the Security Council referral route a neutral consent-substitute or a one-sided extension that shields the powerful?',
    'Comparative record of referrals and vetoes (Darfur and Libya referred; Syria, Myanmar, and Israel/Gaza blocked) against the Court''s exercise of jurisdiction in each situation.',
    'If asymmetric, the arrangement extracts from states without a veto while exempting those with one, raising extractiveness for the payer seats and supporting a tangled characterization over pure coordination.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(unsc_referral_asymmetry, empirical, 'Symmetry of the nonconsensual referral route.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(rome_statute_jurisdiction__sovereigntist_reading, 0, 24).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(rome_tr_t0, rome_statute_jurisdiction__sovereigntist_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement_basis(rome_tr_t0, observed).
narrative_ontology:measurement(rome_tr_t4, rome_statute_jurisdiction__sovereigntist_reading, theater_ratio, 4, 0.25).
narrative_ontology:measurement_basis(rome_tr_t4, observed).
narrative_ontology:measurement(rome_tr_t8, rome_statute_jurisdiction__sovereigntist_reading, theater_ratio, 8, 0.3).
narrative_ontology:measurement_basis(rome_tr_t8, observed).
narrative_ontology:measurement(rome_tr_t12, rome_statute_jurisdiction__sovereigntist_reading, theater_ratio, 12, 0.34).
narrative_ontology:measurement_basis(rome_tr_t12, observed).
narrative_ontology:measurement(rome_tr_t16, rome_statute_jurisdiction__sovereigntist_reading, theater_ratio, 16, 0.38).
narrative_ontology:measurement_basis(rome_tr_t16, observed).
narrative_ontology:measurement(rome_tr_t20, rome_statute_jurisdiction__sovereigntist_reading, theater_ratio, 20, 0.42).
narrative_ontology:measurement_basis(rome_tr_t20, observed).
narrative_ontology:measurement(rome_tr_t24, rome_statute_jurisdiction__sovereigntist_reading, theater_ratio, 24, 0.45).
narrative_ontology:measurement_basis(rome_tr_t24, observed).

% Extraction over time
narrative_ontology:measurement(rome_be_t0, rome_statute_jurisdiction__sovereigntist_reading, base_extractiveness, 0, 0.35).
narrative_ontology:measurement_basis(rome_be_t0, observed).
narrative_ontology:measurement(rome_be_t4, rome_statute_jurisdiction__sovereigntist_reading, base_extractiveness, 4, 0.39).
narrative_ontology:measurement_basis(rome_be_t4, observed).
narrative_ontology:measurement(rome_be_t8, rome_statute_jurisdiction__sovereigntist_reading, base_extractiveness, 8, 0.43).
narrative_ontology:measurement_basis(rome_be_t8, observed).
narrative_ontology:measurement(rome_be_t12, rome_statute_jurisdiction__sovereigntist_reading, base_extractiveness, 12, 0.47).
narrative_ontology:measurement_basis(rome_be_t12, observed).
narrative_ontology:measurement(rome_be_t16, rome_statute_jurisdiction__sovereigntist_reading, base_extractiveness, 16, 0.5).
narrative_ontology:measurement_basis(rome_be_t16, observed).
narrative_ontology:measurement(rome_be_t20, rome_statute_jurisdiction__sovereigntist_reading, base_extractiveness, 20, 0.53).
narrative_ontology:measurement_basis(rome_be_t20, observed).
narrative_ontology:measurement(rome_be_t24, rome_statute_jurisdiction__sovereigntist_reading, base_extractiveness, 24, 0.55).
narrative_ontology:measurement_basis(rome_be_t24, observed).

% Suppression requirement over time
narrative_ontology:measurement(rome_su_t0, rome_statute_jurisdiction__sovereigntist_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement_basis(rome_su_t0, observed).
narrative_ontology:measurement(rome_su_t4, rome_statute_jurisdiction__sovereigntist_reading, suppression_requirement, 4, 0.4).
narrative_ontology:measurement_basis(rome_su_t4, observed).
narrative_ontology:measurement(rome_su_t8, rome_statute_jurisdiction__sovereigntist_reading, suppression_requirement, 8, 0.45).
narrative_ontology:measurement_basis(rome_su_t8, observed).
narrative_ontology:measurement(rome_su_t12, rome_statute_jurisdiction__sovereigntist_reading, suppression_requirement, 12, 0.49).
narrative_ontology:measurement_basis(rome_su_t12, observed).
narrative_ontology:measurement(rome_su_t16, rome_statute_jurisdiction__sovereigntist_reading, suppression_requirement, 16, 0.52).
narrative_ontology:measurement_basis(rome_su_t16, observed).
narrative_ontology:measurement(rome_su_t20, rome_statute_jurisdiction__sovereigntist_reading, suppression_requirement, 20, 0.54).
narrative_ontology:measurement_basis(rome_su_t20, observed).
narrative_ontology:measurement(rome_su_t24, rome_statute_jurisdiction__sovereigntist_reading, suppression_requirement, 24, 0.55).
narrative_ontology:measurement_basis(rome_su_t24, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(rome_statute_jurisdiction__sovereigntist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(rome_statute_jurisdiction__sovereigntist_reading, rome_statute_jurisdiction__universalist_reading).
narrative_ontology:affects_constraint(rome_statute_jurisdiction__sovereigntist_reading, rome_statute_jurisdiction__hybrid_complementarity_reading).

% DUAL FORMULATION NOTE:
% One kernel text, three readings emitted as separate constraints: sovereigntist (consent-conditional), hybrid_complementarity (balanced), and universalist (transcending consent). They share a referent but differ in extractiveness because the standing arrangement looks different from each reading's seat: the sovereigntist sees a consent delegation whose extraction appears only where consent is bypassed; the universalist sees a universal mandate throttled by an unnecessary consent filter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

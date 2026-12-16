% ============================================================================
% CONSTRAINT STORY: rome_statute_jurisdiction__universalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_rome_statute_jurisdiction__universalist_reading, []).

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
 *   constraint_id: rome_statute_jurisdiction__universalist_reading
 *   human_readable: Rome Statute Jurisdiction Architecture (Universalist Reading)
 *   domain: international_law/treaty_interpretation/institutional_authority
 *
 * SUMMARY:
 *   The Rome Statute's jurisdiction architecture read as a universal mandate
 *   rather than a delegated consent regime. Under this reading the Court's
 *   authority over genocide, crimes against humanity, war crimes and
 *   aggression derives from the international community's interest in ending
 *   impunity, not from the consent of the state of nationality: Article 12(2)
 *   lets the Court act where the crime occurred on a party's territory,
 *   Article 13(b) lets the Security Council refer any situation, Article 27
 *   removes official immunities, and Article 68 gives victims standing
 *   independent of their state's position. Complementarity under Article 17
 *   is then an allocation of enforcement work rather than a sovereignty
 *   guarantee. The reading has a real coordination core - a standing forum,
 *   evidence infrastructure, victim participation - and a real extractive
 *   edge: non-party states can be reached without any vote in the Assembly,
 *   accused persons bear years of coercive process, and the enforcement
 *   burden has fallen unevenly, most visibly on African states parties during
 *   the Court's first two decades.
 *
 * KEY AGENTS:
 *   - icc_institution: Primary administrator (institutional/constrained) - prosecutes and adjudicates, but depends on states for arrests and budget
 *   - state_party_coalition: Primary beneficiary (organized/constrained) - funds and governs the Court, receives the standing-forum service
 *   - security_council_p5: Secondary beneficiary (powerful/arbitrage) - referral and deferral leverage without treaty obligations
 *   - victims_of_core_crimes: Intended beneficiary (powerless/constrained) - standing, protection and reparations eligibility, slowly delivered
 *   - civil_society_coalition: Beneficiary (organized/mobile) - evidence, advocacy and professional purpose, dependent on prosecutorial access
 *   - non_party_states: Primary target (powerful/arbitrage) - reachable by territorial or referral jurisdiction yet excluded from governance
 *   - accused_individuals: Target (powerless/trapped) - liberty, detention and years of proceedings
 *   - african_states_parties: Target (organized/constrained) - enforcement burden concentrated on African situations without commensurate influence
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(rome_statute_jurisdiction__universalist_reading, 0.56).
domain_priors:suppression_score(rome_statute_jurisdiction__universalist_reading, 0.6).
domain_priors:theater_ratio(rome_statute_jurisdiction__universalist_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(rome_statute_jurisdiction__universalist_reading, extractiveness, 0.56).
narrative_ontology:constraint_metric(rome_statute_jurisdiction__universalist_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(rome_statute_jurisdiction__universalist_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(rome_statute_jurisdiction__universalist_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(rome_statute_jurisdiction__universalist_reading, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(rome_statute_jurisdiction__universalist_reading, tangled_rope).
narrative_ontology:human_readable(rome_statute_jurisdiction__universalist_reading, "Rome Statute Jurisdiction Architecture (Universalist Reading)").
narrative_ontology:topic_domain(rome_statute_jurisdiction__universalist_reading, "international_law/treaty_interpretation/institutional_authority").

domain_priors:requires_active_enforcement(rome_statute_jurisdiction__universalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(rome_statute_jurisdiction__universalist_reading, '8d68b9b2-b3a9-4474-b44d-ec1a512370b7').
narrative_ontology:cs_kernel_codification('8d68b9b2-b3a9-4474-b44d-ec1a512370b7', fixed_text).
narrative_ontology:cs_authority_grounding('8d68b9b2-b3a9-4474-b44d-ec1a512370b7', lineage).
narrative_ontology:cs_interpretation_layer_present('8d68b9b2-b3a9-4474-b44d-ec1a512370b7').
narrative_ontology:cs_reading_relation('8d68b9b2-b3a9-4474-b44d-ec1a512370b7', rome_statute_jurisdiction__sovereigntist_reading, coexists_with).
narrative_ontology:cs_reading_relation('8d68b9b2-b3a9-4474-b44d-ec1a512370b7', rome_statute_jurisdiction__hybrid_complementarity_reading, influences).
narrative_ontology:cs_axiom('8d68b9b2-b3a9-4474-b44d-ec1a512370b7', foundational, consent_not_a_jurisdictional_condition).
narrative_ontology:cs_axiom_status(consent_not_a_jurisdictional_condition, holdable).
narrative_ontology:cs_axiom_grounding('8d68b9b2-b3a9-4474-b44d-ec1a512370b7', consent_not_a_jurisdictional_condition, conventional).
narrative_ontology:cs_axiom('8d68b9b2-b3a9-4474-b44d-ec1a512370b7', secondary, victim_standing_independent_of_state_consent).
narrative_ontology:cs_axiom_status(victim_standing_independent_of_state_consent, holdable).
narrative_ontology:cs_axiom_grounding('8d68b9b2-b3a9-4474-b44d-ec1a512370b7', victim_standing_independent_of_state_consent, deontological).
narrative_ontology:cs_reference_frame('8d68b9b2-b3a9-4474-b44d-ec1a512370b7', universal_mandate_primacy).
narrative_ontology:cs_drift_state('8d68b9b2-b3a9-4474-b44d-ec1a512370b7', contemporary_sanctions_era, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('8d68b9b2-b3a9-4474-b44d-ec1a512370b7', '').
narrative_ontology:cs_kernel_id(rome_statute_jurisdiction__universalist_reading, rome_statute_jurisdiction).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(rome_statute_jurisdiction__universalist_reading, icc_institution).
narrative_ontology:constraint_beneficiary(rome_statute_jurisdiction__universalist_reading, state_party_coalition).
narrative_ontology:constraint_beneficiary(rome_statute_jurisdiction__universalist_reading, security_council_p5).
narrative_ontology:constraint_beneficiary(rome_statute_jurisdiction__universalist_reading, victims_of_core_crimes).
narrative_ontology:constraint_beneficiary(rome_statute_jurisdiction__universalist_reading, civil_society_coalition).
narrative_ontology:constraint_victim(rome_statute_jurisdiction__universalist_reading, non_party_states).
narrative_ontology:constraint_victim(rome_statute_jurisdiction__universalist_reading, accused_individuals).
narrative_ontology:constraint_victim(rome_statute_jurisdiction__universalist_reading, african_states_parties).
narrative_ontology:constraint_vindicates(rome_statute_jurisdiction__universalist_reading, erga_omnes_accountability_norm).
narrative_ontology:constraint_vindicates(rome_statute_jurisdiction__universalist_reading, official_capacity_irrelevance).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the Statute: the Prosecutor selects situations and seeks warrants, the chambers rule on jurisdiction and admissibility, the Registry runs victim participation and defence support. Its authority is real but its coercive power is borrowed - it holds no police, depends on states parties and custodial states for arrests and evidence, and on the Assembly for its budget. It accumulates standing, staff and permanence, but a single great-power sanctions regime or non-cooperation decision can freeze its operations.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__universalist_reading, icc_institution, agenda_setter,
    institutional, generational, constrained, global).

% Funds the Court through assessed contributions, elects judges and the Prosecutor, and sets budget and amendments in the Assembly. It receives a standing judicial mechanism for crimes committed in its territories or by others' nationals without paying the full cost of ad hoc tribunals, plus a diplomatic venue for accountability claims. It also carries cooperation duties, and it is not unified: states whose nationals become targets and states that have borne the enforcement burden press in opposite directions.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__universalist_reading, state_party_coalition, beneficiary,
    organized, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(rome_statute_jurisdiction__universalist_reading, state_party_coalition, agenda_setter).

% Permanent members can refer any situation to the Prosecutor and can request deferral under Article 16 in renewable twelve-month periods. Referral lets them outsource prosecution of others' conduct, while deferral and treaty non-membership protect their own nationals and allies. The United States has sanctioned Court officials; Russia has issued counter-warrants against them. They hold a hand on the docket and an exit from the jurisdiction at the same time.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__universalist_reading, security_council_p5, beneficiary,
    powerful, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(rome_statute_jurisdiction__universalist_reading, security_council_p5, agenda_setter).

% People who suffered the crimes the Court was built for. They gain standing to participate, legal representation, protection and eligibility for reparations, plus recognition that the harm is an international concern rather than a domestic misfortune. Delivery is slow and selective: investigations track political circumstance, reparations depend on a voluntary Trust Fund, and most victims in situations the Court declines or cannot reach receive nothing.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__universalist_reading, victims_of_core_crimes, beneficiary,
    powerless, biographical, constrained, local).

% The NGO and legal-advocacy network that documents crimes, submits evidence, briefs victims' counsel and lobbies the Assembly. It draws funding, professional purpose and policy influence from the Court's existence, and its members can shift between The Hague, domestic proceedings and other forums. It is a collector that is also a service provider, and its access depends on the Prosecutor's goodwill.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__universalist_reading, civil_society_coalition, beneficiary,
    organized, biographical, mobile, global).

% States outside the treaty. Their nationals can be prosecuted when crimes occur on a party's territory or when the Security Council refers a situation, yet they have no vote on judges, budget or amendments - only observer access. They pay in sovereignty and dignity: officials can be indicted, warrants impair travel and negotiation, and domestic proceedings may be scrutinized. They retain real counter-leverage - Article 98 agreements, vetoes, sanctions, refusal to surrender - so exposure varies enormously with power.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__universalist_reading, non_party_states, payer,
    powerful, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(rome_statute_jurisdiction__universalist_reading, non_party_states, excluded).

% People under warrant or in custody. They face years of detention and proceedings, usually in The Hague, with resources dwarfed by the Prosecutor's and with the burden of showing national proceedings were genuine if they contest admissibility. They are the point where the Court's authority becomes physically coercive: a warrant converts a legal claim into arrest, detention and trial. For officials of powerful states the warrant may never be executed; for those of weak states it usually is.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__universalist_reading, accused_individuals, payer,
    powerless, biographical, trapped, national).

% African states parties, early and numerous backers of the Court. Their nationals and officials filled the first two decades of the docket, and the African Union has repeatedly accused the Court of selective justice, sought Article 16 deferrals and debated mass withdrawal (Burundi left; South Africa and Gambia rescinded notices). They bear the political cost of the Court's presence without commensurate influence in the Assembly or protection from the deferral shield. Later warrants against Russian and Israeli officials have partly changed the pattern.
narrative_ontology:constraint_stakeholder(rome_statute_jurisdiction__universalist_reading, african_states_parties, payer,
    organized, generational, constrained, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(rome_statute_jurisdiction__universalist_reading, icc_institution).
narrative_ontology:fixing_cost_class(rome_statute_jurisdiction__universalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a standing court and shared evidentiary, arrest and detention infrastructure for core international crimes, so prosecution does not depend on the perpetrator state's own institutions or on ad hoc tribunals created after each conflict, and so victims have a forum independent of their own state's willingness.
% TRANSFER_FUNCTION: Moves authority and obligation toward a central court: assessed budget and cooperation duties from states parties, arrest and surrender from any custodial state, immunity from officials, and liberty from the accused. Moves recognition, participation rights and limited reparations toward victims, and moves referral and deferral leverage toward the Security Council.
% ABSENT_VOICES: Non-party states and their populations have no vote in the Assembly even when jurisdiction reaches their nationals; they sit as observers. Victims in situations the Prosecutor declines or deprioritizes, and those protected by Article 16 or by the unexecuted warrant of a powerful state's official, would argue the mandate is applied to whoever is weakest. Defence-side voices are thin in governance compared with the advocacy sector.
% DISAPPEARANCE_RATIONALE: If the jurisdiction architecture vanished, pending situations would lose their only international forum, outstanding warrants against heads of state would lapse, victims' participation and reparations would end, states would revert to domestic prosecutions, universal jurisdiction, hybrid tribunals or nothing, and the Security Council would lose a referral and deferral instrument. National systems would absorb a few cases and drop most.
% FOUNDING_PROBLEM: Core crimes are committed with state involvement, so state-based enforcement is unreliable; the post-1945 ad hoc tribunals were retrospective, expensive and vulnerable to victor's justice. The Statute was meant to make accountability permanent, standing and treaty-based rather than post hoc and political.
% FOUNDING_PROBLEM_CORROBORATION: The Court and its beneficiary coalition attest that impunity persists, citing ongoing crimes in Sudan, Ukraine, Myanmar and Gaza. Outside the beneficiary set, UN commissions of inquiry, the ICRC, human rights NGOs and independent academics corroborate that the problem persists while disputing whether this arrangement answers it. Non-party states and the African Union do not deny the problem is live; they dispute jurisdiction and selectivity. No one attests that the founding problem is solved.
narrative_ontology:disappearance_verdict(rome_statute_jurisdiction__universalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(rome_statute_jurisdiction__universalist_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(rome_statute_jurisdiction__universalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(rome_statute_jurisdiction__universalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(rome_statute_jurisdiction__universalist_reading, 0.56, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(rome_statute_jurisdiction__universalist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(rome_statute_jurisdiction__universalist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(rome_statute_jurisdiction__universalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.56: the arrangement imposes real costs - liberty for the accused, sovereignty and dignitary costs for non-party states, assessed budget and cooperation for states parties, unmet expectations for victims - while delivering a genuine coordination service, so it is neither pure transfer nor costless public good. Suppression is 0.60: the Court has no police, but it claims to strip official immunity, obliges states parties to arrest and surrender, and makes admissibility findings that override national proceedings judged not genuine; its coercive claims are strong even where enforcement is borrowed. Theater is 0.45 and rises across the interval because the promise to end impunity is sustained by a small docket, long trials, few convictions and selective enforcement. Accessibility collapse is 0.45: alternatives survive - domestic prosecution under complementarity, universal jurisdiction in national courts, hybrid tribunals, amnesties and truth commissions - which is exactly what makes the primacy claim contestable. Resistance is 0.72: the United States has sanctioned Court officials, Russia has issued counter-warrants, several states have withdrawn or threatened to, and the African Union has sought deferrals. All three tracked metrics run on one shared time grid (0, 6, 12, 18, 24, 27), so every value is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the institution and the state-party coalition the arrangement is a hard-won coordination achievement constrained only by non-cooperation; from non-party states the same structure is an imposed jurisdiction with no representation; from accused individuals it is coercive process; from African states parties it is a burden borne without protection; from victims it is a slow promise. The engine derives these divergences from power, exit and role rather than from authored perception, so one statutory structure yields several computed positions.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations put the institution, the state-party coalition, the P5, victims and civil society near the beneficiary end; victim declarations put non-party states, accused individuals and African states parties near the target end. Exit options modulate the result: the P5 and non-party states hold arbitrage-grade leverage (veto, Article 98 agreements, sanctions, refusal to surrender), so their effective extraction is damped despite being targets; accused individuals are trapped once arrested, so their position sits nearest the full-target end; the institution is nominally an agenda setter but depends on states for arrests and budget, so its beneficiary position is constrained rather than free.
 *
 * MANDATROPHY ANALYSIS:
 *   The live failure mode here is mislabeling. Read as atrophied theater, the Court would be a vestigial institution maintained for symbolism - but warrants against heads of state and continuing investigations show the function is live, so an inertial-performance label would be wrong. Crediting only the coordination story would make it a public good with compliance friction - but the selectivity record and the deferral shield show systematic asymmetric cost-bearing, so a pure-coordination label would be wrong. The tangled classification keeps both: coordination and asymmetric extraction are produced by the same enforcement dependence. Mandatrophy would fit only if the founding problem had died while the institution persisted; the corroboration shows it has not.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_location_consent_as_condition,
    'Where is the kernel disagreement located: is Article 12(2) consent a condition of jurisdiction, or a floor already transcended by the Court''s universal mandate?',
    'Comparative reading of the Court''s jurisdictional decisions and the Assembly''s responses; sibling readings sovereigntist_reading and hybrid_complementarity_reading encode the alternative answers to the same question.',
    'If consent is a condition, non-party states move from payer to agenda setter with a veto, the deferral power becomes the only route to their nationals, and the victim set shrinks to nationals of consenting states.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_location_consent_as_condition, conceptual, 'Committer structure: where this reading sits inside the Rome Statute jurisdiction kernel.').

omega_variable(
    article_16_shield_scope,
    'Does the Security Council''s Article 16 deferral power reduce the universal mandate to a P5-dispensable one?',
    'Track deferral requests and renewals, and whether any situation involving P5 nationals or allies has been effectively suspended.',
    'If deferral functions as a permanent shield, the beneficiary set shifts decisively toward the P5 and the burden on non-P5 states rises, moving the constraint toward pure extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(article_16_shield_scope, empirical, 'Whether great-power deferral converts the universal mandate into a selective one.').

omega_variable(
    selectivity_structural_or_contingent,
    'Is the observed concentration of cases on weaker states a structural consequence of enforcement dependence, or a contingent product of prosecutorial and political choices?',
    'Docket and warrant composition over time, arrest rates by the target state''s power and cooperation capacity, and comparison with situations shielded by the Security Council.',
    'If structural, the payer seats are effectively pure targets and the coordination story is cover; if contingent, the tangled reading is confirmed and reform is possible.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(selectivity_structural_or_contingent, empirical, 'Whether asymmetric enforcement is structural or contingent.').

omega_variable(
    universal_mandate_legal_or_normative,
    'Is the universal mandate a positive legal structure already operating without consent, or a normative aspiration read into the text?',
    'Textual and doctrinal analysis of Articles 12, 13(b) and 27, plus practice in the Ukraine and Palestine situations (Article 12(3) acceptance versus territorial trigger).',
    'If aspirational only, the universalist reading is a reform program rather than a description, and the current arrangement''s burdens fall mostly on consenting states; if already legal, non-party states are inside the constraint whether or not they accept it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(universal_mandate_legal_or_normative, conceptual, 'Whether universality is already operative or still aspirational.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(rome_statute_jurisdiction__universalist_reading, 0, 27).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(rome_tr_t0, rome_statute_jurisdiction__universalist_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(rome_tr_t6, rome_statute_jurisdiction__universalist_reading, theater_ratio, 6, 0.18).
narrative_ontology:measurement(rome_tr_t12, rome_statute_jurisdiction__universalist_reading, theater_ratio, 12, 0.28).
narrative_ontology:measurement(rome_tr_t18, rome_statute_jurisdiction__universalist_reading, theater_ratio, 18, 0.34).
narrative_ontology:measurement(rome_tr_t24, rome_statute_jurisdiction__universalist_reading, theater_ratio, 24, 0.4).
narrative_ontology:measurement(rome_tr_t27, rome_statute_jurisdiction__universalist_reading, theater_ratio, 27, 0.45).

% Extraction over time
narrative_ontology:measurement(rome_be_t0, rome_statute_jurisdiction__universalist_reading, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(rome_be_t6, rome_statute_jurisdiction__universalist_reading, base_extractiveness, 6, 0.44).
narrative_ontology:measurement(rome_be_t12, rome_statute_jurisdiction__universalist_reading, base_extractiveness, 12, 0.5).
narrative_ontology:measurement(rome_be_t18, rome_statute_jurisdiction__universalist_reading, base_extractiveness, 18, 0.54).
narrative_ontology:measurement(rome_be_t24, rome_statute_jurisdiction__universalist_reading, base_extractiveness, 24, 0.56).
narrative_ontology:measurement(rome_be_t27, rome_statute_jurisdiction__universalist_reading, base_extractiveness, 27, 0.56).

% Suppression requirement over time
narrative_ontology:measurement(rome_su_t0, rome_statute_jurisdiction__universalist_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(rome_su_t6, rome_statute_jurisdiction__universalist_reading, suppression_requirement, 6, 0.34).
narrative_ontology:measurement(rome_su_t12, rome_statute_jurisdiction__universalist_reading, suppression_requirement, 12, 0.44).
narrative_ontology:measurement(rome_su_t18, rome_statute_jurisdiction__universalist_reading, suppression_requirement, 18, 0.5).
narrative_ontology:measurement(rome_su_t24, rome_statute_jurisdiction__universalist_reading, suppression_requirement, 24, 0.56).
narrative_ontology:measurement(rome_su_t27, rome_statute_jurisdiction__universalist_reading, suppression_requirement, 27, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(rome_statute_jurisdiction__universalist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(rome_statute_jurisdiction__universalist_reading, rome_statute_jurisdiction__sovereigntist_reading).
narrative_ontology:affects_constraint(rome_statute_jurisdiction__universalist_reading, rome_statute_jurisdiction__hybrid_complementarity_reading).

% DUAL FORMULATION NOTE:
% Constraint family from kernel rome_statute_jurisdiction: universalist_reading (this story), sovereigntist_reading, hybrid_complementarity_reading. The family decomposes by epsilon-invariance: each reading fixes the same referent, the Statute's jurisdiction architecture, but assesses it by its own lights, so the extraction values differ by construction rather than by measurement choice. The universalist reading is the normative source the other two position against: it supplies the justification for the Court's assertiveness, and degradation of its purity propagates to the hybrid reading, which relies on the universalist aspiration for its balance, and to the sovereigntist reading, which defines itself against it.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

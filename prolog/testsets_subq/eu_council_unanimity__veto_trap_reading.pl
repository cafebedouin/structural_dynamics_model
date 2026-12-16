% ============================================================================
% CONSTRAINT STORY: eu_council_unanimity__veto_trap_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_eu_council_unanimity__veto_trap_reading, []).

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
 *   constraint_id: eu_council_unanimity__veto_trap_reading
 *   human_readable: Council of the EU Unanimity Requirement as a Veto-Pricing Structure
 *   domain: institutional/international_relations/political_economy
 *
 * SUMMARY:
 *   The Council of the European Union decides a substantial set of files by
 *   unanimity: much of foreign and security policy, sanctions, taxation,
 *   treaty change, accession, and parts of justice and home affairs. Formally
 *   this is a consent rule, and the consent it requires is real. This story
 *   models what the rule does when consent is priced: a single member state
 *   can credibly withhold it, and the rest of the Council must choose between
 *   abandoning the file and paying for its release. The payments are ordinary
 *   Council currency: opt-outs, derogations, softened obligations, budget
 *   lines, sequencing, and delay. The interval follows the rule from a
 *   smaller union with a thicker shared political culture to a 27-member
 *   union in which blocking has become a routine bargaining move. The claim
 *   is tangled rather than pure: unanimity delivers a real assurance product,
 *   and it also converts every state's preference into an option on the
 *   others' urgency. The metrics are authored independently of the claim and
 *   describe rising extraction, rising performative consensus language, and a
 *   majority whose alternatives have narrowed over time.
 *
 * KEY AGENTS:
 *   - veto_wielding_member_states: primary beneficiary (powerful/arbitrage) - prices its consent and collects opt-outs, side payments, or dilution
 *   - coalition_majority_member_states: primary payer (organized/constrained) - holds the votes, lacks the veto, funds the concession
 *   - council_presidency: broker (institutional/constrained) - converts veto threats into packages and presents them as consensus
 *   - european_commission: proposer (institutional/constrained) - revises the text to accommodate a blocker because it wants the file to survive
 *   - european_parliament: excluded (institutional/constrained) - in the procedure, not in the room where the concession is priced
 *   - eu_citizens_under_veto: diffuse payer (powerless/constrained) - bear the policy gap with no procedural remedy
 *   - candidate_countries: external payer (powerless/trapped) - accession and aid held behind a gate they cannot address
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(eu_council_unanimity__veto_trap_reading, 0.68).
domain_priors:suppression_score(eu_council_unanimity__veto_trap_reading, 0.62).
domain_priors:theater_ratio(eu_council_unanimity__veto_trap_reading, 0.47).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(eu_council_unanimity__veto_trap_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(eu_council_unanimity__veto_trap_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(eu_council_unanimity__veto_trap_reading, theater_ratio, 0.47).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(eu_council_unanimity__veto_trap_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(eu_council_unanimity__veto_trap_reading, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(eu_council_unanimity__veto_trap_reading, tangled_rope).
narrative_ontology:human_readable(eu_council_unanimity__veto_trap_reading, "Council of the EU Unanimity Requirement as a Veto-Pricing Structure").
narrative_ontology:topic_domain(eu_council_unanimity__veto_trap_reading, "institutional/international_relations/political_economy").

domain_priors:requires_active_enforcement(eu_council_unanimity__veto_trap_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(eu_council_unanimity__veto_trap_reading, '059d9a10-f157-4e35-8ccb-b5c4b2e320e1').
narrative_ontology:cs_kernel_codification('059d9a10-f157-4e35-8ccb-b5c4b2e320e1', fixed_text).
narrative_ontology:cs_authority_grounding('059d9a10-f157-4e35-8ccb-b5c4b2e320e1', extraction).
narrative_ontology:cs_interpretation_layer_present('059d9a10-f157-4e35-8ccb-b5c4b2e320e1').
narrative_ontology:cs_reading_relation('059d9a10-f157-4e35-8ccb-b5c4b2e320e1', eu_council_unanimity__sovereignty_guarantor_reading, coexists_with).
narrative_ontology:cs_reading_relation('059d9a10-f157-4e35-8ccb-b5c4b2e320e1', eu_council_unanimity__diplomatic_capital_reading, influences).
narrative_ontology:cs_axiom('059d9a10-f157-4e35-8ccb-b5c4b2e320e1', foundational, veto_power_requires_actual_vital_interest).
narrative_ontology:cs_axiom_status(veto_power_requires_actual_vital_interest, holdable).
narrative_ontology:cs_axiom_grounding('059d9a10-f157-4e35-8ccb-b5c4b2e320e1', veto_power_requires_actual_vital_interest, deontological).
narrative_ontology:cs_axiom('059d9a10-f157-4e35-8ccb-b5c4b2e320e1', foundational, distributional_incidence_determines_rule_character).
narrative_ontology:cs_axiom_status(distributional_incidence_determines_rule_character, holdable).
narrative_ontology:cs_axiom_grounding('059d9a10-f157-4e35-8ccb-b5c4b2e320e1', distributional_incidence_determines_rule_character, empirically_contingent).
narrative_ontology:cs_axiom('059d9a10-f157-4e35-8ccb-b5c4b2e320e1', secondary, majority_preference_presumptive_default).
narrative_ontology:cs_axiom_status(majority_preference_presumptive_default, holdable).
narrative_ontology:cs_axiom_grounding('059d9a10-f157-4e35-8ccb-b5c4b2e320e1', majority_preference_presumptive_default, conventional).
narrative_ontology:cs_reference_frame('059d9a10-f157-4e35-8ccb-b5c4b2e320e1', vital_interest_consent_floor).
narrative_ontology:cs_drift_state('059d9a10-f157-4e35-8ccb-b5c4b2e320e1', post_polycrisis_council_practice, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('059d9a10-f157-4e35-8ccb-b5c4b2e320e1', '').
narrative_ontology:cs_kernel_id(eu_council_unanimity__veto_trap_reading, eu_council_unanimity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(eu_council_unanimity__veto_trap_reading, veto_wielding_member_states).
narrative_ontology:constraint_victim(eu_council_unanimity__veto_trap_reading, coalition_majority_member_states).
narrative_ontology:constraint_victim(eu_council_unanimity__veto_trap_reading, eu_citizens_under_veto).
narrative_ontology:constraint_victim(eu_council_unanimity__veto_trap_reading, candidate_countries).
narrative_ontology:constraint_vindicates(eu_council_unanimity__veto_trap_reading, consent_principle_in_collective_action).
narrative_ontology:constraint_vindicates(eu_council_unanimity__veto_trap_reading, formal_equality_of_member_states).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the decisive consent in a unanimity file and can withhold it at low direct cost. Withholding turns its disagreement into a price the rest of the Council has to pay: an opt-out, a softened text, a budget line, or a delayed file. Its leverage is greatest where the file matters a great deal to the majority and little to itself, and where the majority cannot move the file to another legal basis. It can walk out of any negotiation at any time; it cannot easily leave the Union.
narrative_ontology:constraint_stakeholder(eu_council_unanimity__veto_trap_reading, veto_wielding_member_states, beneficiary,
    powerful, biographical, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(eu_council_unanimity__veto_trap_reading, veto_wielding_member_states, agenda_setter).

% Hold the votes but not the veto. Their options are to buy the blocker's consent with concessions, to dilute or abandon the file, to wait for a change of government, or to move part of the agenda elsewhere. Each option costs something and the cheapest is usually the concession, which is why the bargain clears. They are the ones who pay, and they are also, when their own interest is at stake, the ones who invoke the same veto.
narrative_ontology:constraint_stakeholder(eu_council_unanimity__veto_trap_reading, coalition_majority_member_states, payer,
    organized, biographical, constrained, continental).

% Sets the meeting calendar and drafts the compromise texts. Its six-month term is judged by whether files close, which makes it the broker who turns a veto threat into a package: it finds the opt-out wording, sequences the side payments, and presents the result as consensus. It does not hold the veto and cannot outvote one.
narrative_ontology:constraint_stakeholder(eu_council_unanimity__veto_trap_reading, council_presidency, agenda_setter,
    institutional, immediate, constrained, continental).

% Proposes the text and can revise it to accommodate a blocker. It has no vote in the Council and cannot force one. Its interest is in the file surviving at all, which gives it a reason to negotiate with the blocker even when the majority would rather vote.
narrative_ontology:constraint_stakeholder(eu_council_unanimity__veto_trap_reading, european_commission, agenda_setter,
    institutional, generational, constrained, continental).

% Is in the procedure but not in the room for unanimity decisions: consulted or asked to consent, unable to amend the bargain that lifts a veto. It speaks for voters who are not represented at the table where the concession is priced.
narrative_ontology:constraint_stakeholder(eu_council_unanimity__veto_trap_reading, european_parliament, excluded,
    institutional, generational, constrained, continental).

% Bear the policy gap: sanctions delayed, tax rules stalled, enlargement held. They cannot vote on Council procedure, cannot override one government's block, and experience the outcome as diluted or absent policy. Individual mobility is available; a remedy is not.
narrative_ontology:constraint_stakeholder(eu_council_unanimity__veto_trap_reading, eu_citizens_under_veto, payer,
    powerless, generational, constrained, continental).

% Their accession, aid, or sanctions relief needs consent from every member state, including states whose grievances have little to do with the file. They can meet technical conditions indefinitely and still be blocked. They have no vote, no appeal, and no alternative route into the club.
narrative_ontology:constraint_stakeholder(eu_council_unanimity__veto_trap_reading, candidate_countries, payer,
    powerless, generational, trapped, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(eu_council_unanimity__veto_trap_reading, veto_wielding_member_states).
narrative_ontology:fixing_cost_class(eu_council_unanimity__veto_trap_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Assures every member state that it will not be bound to collective action it regards as implicating its sovereignty or vital interests, in a club of states with sharply different security positions, fiscal capacities, and foreign-policy orientations. It also forces negotiation to continue until a text is acceptable to every party that can block, which surfaces information about how much each state values the file.
% TRANSFER_FUNCTION: Moves policy content, money, and legal exemptions from the majority coalition toward whichever member state can credibly withhold consent: opt-outs, derogations, softened obligations, budget side-payments, and delayed files flow to the blocker in exchange for its consent. Decision rights over the file's content move with them.
% ABSENT_VOICES: The European Parliament, EU citizens, and candidate countries are outside the room where the concession is priced, and so are future member states who will inherit the compromise. Within a blocking state, the domestic opposition that favors the blocked measure is also absent: the government speaks with a single voice in the Council regardless of internal disagreement.
% DISAPPEARANCE_RATIONALE: If unanimity in the Council vanished overnight, sanctions, tax measures, enlargement steps, and treaty amendments would move to majority voting. Files would close faster and some would be more ambitious; some member states would face decisions they regard as sovereignty-implicating. The brokering machinery, the opt-out market, and the political identity of the states that rely on the veto would reorganize, and some states would likely seek formal opt-outs or exit arrangements instead.
% FOUNDING_PROBLEM: A heterogeneous union of sovereign states needed a decision rule that could not bind any member to collective action it regarded as threatening its core interests, at a time when member states had radically different security positions and no shared political identity.
% FOUNDING_PROBLEM_CORROBORATION: The governments that use the veto attest the founding problem is live and cite vital interests; the European Parliament, the Commission's passerelle proposals, and independent legal scholars attest that it is substantially solved or has shifted into rent-seeking, pointing to vetoes traded for opt-outs and budget items unrelated to the declared interest. No source can settle it: the blocking government is the only party that can claim to know its own interest, and it is also the party that gains from the claim.
narrative_ontology:disappearance_verdict(eu_council_unanimity__veto_trap_reading, world_rearranges).
narrative_ontology:founding_problem_status(eu_council_unanimity__veto_trap_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(eu_council_unanimity__veto_trap_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(eu_council_unanimity__veto_trap_reading, 'none', 1).
narrative_ontology:epsilon_provenance(eu_council_unanimity__veto_trap_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(eu_council_unanimity__veto_trap_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(eu_council_unanimity__veto_trap_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(eu_council_unanimity__veto_trap_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.68 at the end of the interval, not higher because most files still close and because the assurance product is genuine: a rule that protected nothing would not survive. It is not lower because the concession is priced against the majority's urgency rather than against the blocker's cost, which is the signature of extraction rather than cost-sharing. Suppression is 0.62: the majority's alternatives are structurally closed, since treaty change requires unanimity, enhanced cooperation is slow and partial, and no vote can outvote a veto. Theater is 0.47: the 'spirit of consensus' vocabulary, the long negotiation sessions, and the vital-interest justifications that settle for modest opt-outs are partly performative, but the bargaining they stage is real. Accessibility collapse is 0.55 and resistance 0.52: alternatives exist but are costly, and there is real pressure from the Parliament, several governments, and legal scholarship to extend qualified majority voting. The measurement series runs on a single shared grid so every metric is authored at every examined time point; the trajectory rises because the number of potential blockers grew with enlargement while the unanimity domains did not shrink.
 *
 * PERSPECTIVAL GAP:
 *   From the blocking state's seat the rule looks like protection: it is a consent requirement, the cost it imposes is invisible from inside, and the state can describe itself as defending a vital interest. From the majority's seat the same rule looks like a toll: the file is ready, the votes are there, and one government sets the price. From the presidency's seat it is a coordination problem to be solved file by file, and from the candidate's seat it is a gate with no appeal. The engine computes these seat differences from the declared power and exit options rather than from the labels, so the same structure should yield a beneficiary-side classification for the blocker and a target-side classification for the majority.
 *
 * DIRECTIONALITY LOGIC:
 *   The veto-wielding state is a beneficiary with arbitrage-grade exit: it can block or release, and it captures the difference between the majority's valuation of the file and its own. Its directionality sits near the beneficiary end. The majority coalition are payers with constrained exit: they cannot outvote the veto, cannot easily route around it, and bear the cost of the concession; their directionality sits near the target end. Citizens and candidate countries sit further toward the target end because their exit is weakest - they have no procedural remedy at all. The presidency and the Commission sit in between: they are institutional actors that both serve the structure and pay for its failures, and their constrained exit reflects that they cannot abandon the file.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether unanimity is a functioning coordination rule, an extraction structure, or an atrophied one maintained for show. This reading rules out the atrophied case: the rule is load-bearing and actively used, not vestigial, and the theater ratio stays below half. It also rules out pure coordination: the assurance product is real but its cost is distributed asymmetrically. The claim is tangled rope, and the metrics are authored to describe what the episodes show rather than to land on that claim. If the engine computes a snare-flavored seat for the majority coalition, that divergence is the measurement: it would say the majority experiences the rule as extraction even though the rule as a whole still coordinates.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_support,
    'Which reading of the unanimity kernel does the episode record support: does veto use predominantly end in material transfer to the blocker, or in substantive withdrawal on grounds the majority itself accepts?',
    'Code a sample of blocked or veto-threatened Council files by stated justification, realized outcome (concession type and value), and whether the measure would have passed under qualified majority voting.',
    'If most blocks end in transfers to the blocker, this reading''s high epsilon governs; if most end in withdrawal on grounds the majority shares, the sovereignty reading governs and epsilon collapses toward the coordination floor. The disagreement between readings is located here, in the beneficiary/victim assignment rather than in the formal rule.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_support, empirical, 'Which kernel reading the veto-episode record supports.').

omega_variable(
    consent_bearer_state_or_government,
    'Whose consent is at stake: the member state as a sovereign, or the government of the day that casts the veto?',
    'Compare veto behaviour across changes of government within the same state: if veto patterns flip with domestic coalitions, the bearer is the government; if they persist across governments, the bearer is the state.',
    'If the bearer is the government, the sovereignty justification is weaker (a government is not a sovereignty) and the extraction reading gains; if the bearer is the state, the justification is stronger and the reading loses force.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consent_bearer_state_or_government, conceptual, 'Whether the consent right belongs to the state or to its incumbent government.').

omega_variable(
    blocker_motive_revealed,
    'Are declared vital interests revealed as bargaining positions when a modest opt-out settles the file?',
    'Compare the stated justification to the settlement finally accepted: a settlement far below the declared stakes suggests the interest was a price, not a principle.',
    'Revealed-position settlements support the high-extraction reading; settlements at the declared stakes support the sovereignty reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(blocker_motive_revealed, empirical, 'Whether the stated vital interest survives contact with the settlement.').

omega_variable(
    rotation_symmetry,
    'Does position rotation - every state is sometimes the blocker and sometimes the blocked - make the transfer symmetric over time and therefore lower the effective extraction for the average member?',
    'Measure the distribution of realized blocks and concessions across states over a long window, weighting by the value of concessions won versus lost.',
    'If net transfers across states are near zero, the extraction is positional rather than state-specific and the average member''s effective extraction is lower than the base metric; if the distribution is concentrated on a few states, it is not.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(rotation_symmetry, empirical, 'Whether rotation makes the veto transfer symmetric in the long run.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(eu_council_unanimity__veto_trap_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(eu_c_tr_t0, eu_council_unanimity__veto_trap_reading, theater_ratio, 0, 0.26).
narrative_ontology:measurement(eu_c_tr_t5, eu_council_unanimity__veto_trap_reading, theater_ratio, 5, 0.3).
narrative_ontology:measurement(eu_c_tr_t10, eu_council_unanimity__veto_trap_reading, theater_ratio, 10, 0.34).
narrative_ontology:measurement(eu_c_tr_t15, eu_council_unanimity__veto_trap_reading, theater_ratio, 15, 0.38).
narrative_ontology:measurement(eu_c_tr_t20, eu_council_unanimity__veto_trap_reading, theater_ratio, 20, 0.41).
narrative_ontology:measurement(eu_c_tr_t25, eu_council_unanimity__veto_trap_reading, theater_ratio, 25, 0.44).
narrative_ontology:measurement(eu_c_tr_t30, eu_council_unanimity__veto_trap_reading, theater_ratio, 30, 0.47).

% Extraction over time
narrative_ontology:measurement(eu_c_be_t0, eu_council_unanimity__veto_trap_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(eu_c_be_t5, eu_council_unanimity__veto_trap_reading, base_extractiveness, 5, 0.48).
narrative_ontology:measurement(eu_c_be_t10, eu_council_unanimity__veto_trap_reading, base_extractiveness, 10, 0.55).
narrative_ontology:measurement(eu_c_be_t15, eu_council_unanimity__veto_trap_reading, base_extractiveness, 15, 0.6).
narrative_ontology:measurement(eu_c_be_t20, eu_council_unanimity__veto_trap_reading, base_extractiveness, 20, 0.63).
narrative_ontology:measurement(eu_c_be_t25, eu_council_unanimity__veto_trap_reading, base_extractiveness, 25, 0.66).
narrative_ontology:measurement(eu_c_be_t30, eu_council_unanimity__veto_trap_reading, base_extractiveness, 30, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(eu_c_su_t0, eu_council_unanimity__veto_trap_reading, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(eu_c_su_t5, eu_council_unanimity__veto_trap_reading, suppression_requirement, 5, 0.43).
narrative_ontology:measurement(eu_c_su_t10, eu_council_unanimity__veto_trap_reading, suppression_requirement, 10, 0.48).
narrative_ontology:measurement(eu_c_su_t15, eu_council_unanimity__veto_trap_reading, suppression_requirement, 15, 0.53).
narrative_ontology:measurement(eu_c_su_t20, eu_council_unanimity__veto_trap_reading, suppression_requirement, 20, 0.57).
narrative_ontology:measurement(eu_c_su_t25, eu_council_unanimity__veto_trap_reading, suppression_requirement, 25, 0.6).
narrative_ontology:measurement(eu_c_su_t30, eu_council_unanimity__veto_trap_reading, suppression_requirement, 30, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(eu_council_unanimity__veto_trap_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(eu_council_unanimity__veto_trap_reading, eu_council_unanimity__sovereignty_guarantor_reading).
narrative_ontology:affects_constraint(eu_council_unanimity__veto_trap_reading, eu_council_unanimity__diplomatic_capital_reading).

% DUAL FORMULATION NOTE:
% Constraint family: the unanimity kernel decomposes into three readings that share one referent and author different epsilons over it. These edges record family membership for contamination propagation, not causal influence: if the veto-trap reading's empirical support degrades (for example, if blocked files turn out to be withdrawn on grounds the majority accepts), the sovereignty reading's support rises and vice versa.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

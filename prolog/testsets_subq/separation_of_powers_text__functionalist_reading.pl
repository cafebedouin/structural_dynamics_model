% ============================================================================
% CONSTRAINT STORY: separation_of_powers_text__functionalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_separation_of_powers_text__functionalist_reading, []).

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
 *   constraint_id: separation_of_powers_text__functionalist_reading
 *   human_readable: Functionalist Separation of Powers: Overlapping Authority and Intelligible-Principle Delegation
 *   domain: constitutional_law/political_theory/administrative_law
 *
 * SUMMARY:
 *   The kernel is the separation-of-powers structure of Articles I-III:
 *   legislative power in Congress, executive power in the President, judicial
 *   power in courts, with mutual checks. The standing arrangement under
 *   contest is the modern administrative-delegation regime -- broad statutory
 *   delegation to agencies plus judicial deference doctrines (Chevron and its
 *   relatives, the intelligible principle standard, the major questions
 *   doctrine). This story is the functionalist reading: the branches' powers
 *   overlap by design (veto, appointments, war powers, impeachment, shared
 *   lawmaking through agency implementation) and Congress may delegate so
 *   long as it supplies an intelligible principle. Sibling readings
 *   instantiate the same kernel differently: the formalist reading assesses
 *   the same regime as usurpation with strict boundaries and no delegation,
 *   and the unitary executive reading centers on the President's control of
 *   the executive establishment. Per the epsilon-invariance principle each
 *   reading is a separate constraint with its own stable epsilon; this
 *   reading's epsilon (0.32) is lower than the formalist assessment would be
 *   because overlapping authority and deference are treated here as
 *   coordination that lowers friction, not as extraction.
 *
 * KEY AGENTS:
 *   - administrative_agencies: Primary administrator (institutional/constrained) -- exercises delegated legislative power and receives deference
 *   - executive_branch: Agenda setter and beneficiary (institutional/constrained) -- accumulates delegated authority, shares legislative function via veto
 *   - congress: Agenda setter and delegator (institutional/constrained) -- avoids blame while retaining oversight and appropriations
 *   - incumbent_regulated_industries: Beneficiary (powerful/mobile) -- shapes rules, protected by compliance barriers
 *   - individuals_subject_to_agency_action: Primary target (powerless/trapped) -- bears adjudication without forum choice
 *   - article_iii_courts: Mixed seat (institutional/constrained) -- administers the framework that limits its own interpretive authority
 *   - regulated_small_businesses: Target (moderate/constrained) -- bears compliance costs without lobbying capacity
 *   - nondelegation_advocates: Excluded voice (organized/analytical) -- argues for strict boundaries at the margin
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(separation_of_powers_text__functionalist_reading, 0.32).
domain_priors:suppression_score(separation_of_powers_text__functionalist_reading, 0.34).
domain_priors:theater_ratio(separation_of_powers_text__functionalist_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(separation_of_powers_text__functionalist_reading, extractiveness, 0.32).
narrative_ontology:constraint_metric(separation_of_powers_text__functionalist_reading, suppression_requirement, 0.34).
narrative_ontology:constraint_metric(separation_of_powers_text__functionalist_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(separation_of_powers_text__functionalist_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(separation_of_powers_text__functionalist_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(separation_of_powers_text__functionalist_reading, tangled_rope).
narrative_ontology:human_readable(separation_of_powers_text__functionalist_reading, "Functionalist Separation of Powers: Overlapping Authority and Intelligible-Principle Delegation").
narrative_ontology:topic_domain(separation_of_powers_text__functionalist_reading, "constitutional_law/political_theory/administrative_law").

domain_priors:requires_active_enforcement(separation_of_powers_text__functionalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(separation_of_powers_text__functionalist_reading, '51eb16d1-56aa-4908-88b4-a9e3be254730').
narrative_ontology:cs_kernel_codification('51eb16d1-56aa-4908-88b4-a9e3be254730', fixed_text).
narrative_ontology:cs_authority_grounding('51eb16d1-56aa-4908-88b4-a9e3be254730', practice).
narrative_ontology:cs_interpretation_layer_present('51eb16d1-56aa-4908-88b4-a9e3be254730').
narrative_ontology:cs_reading_relation('51eb16d1-56aa-4908-88b4-a9e3be254730', separation_of_powers_text__formalist_reading, coexists_with).
narrative_ontology:cs_reading_relation('51eb16d1-56aa-4908-88b4-a9e3be254730', separation_of_powers_text__unitary_executive_reading, coexists_with).
narrative_ontology:cs_axiom('51eb16d1-56aa-4908-88b4-a9e3be254730', foundational, permeable_branch_boundaries).
narrative_ontology:cs_axiom_status(permeable_branch_boundaries, holdable).
narrative_ontology:cs_axiom_grounding('51eb16d1-56aa-4908-88b4-a9e3be254730', permeable_branch_boundaries, conventional).
narrative_ontology:cs_axiom('51eb16d1-56aa-4908-88b4-a9e3be254730', foundational, intelligible_principle_satisfies_delegation_limit).
narrative_ontology:cs_axiom_status(intelligible_principle_satisfies_delegation_limit, holdable).
narrative_ontology:cs_axiom_grounding('51eb16d1-56aa-4908-88b4-a9e3be254730', intelligible_principle_satisfies_delegation_limit, instrumental).
narrative_ontology:cs_axiom('51eb16d1-56aa-4908-88b4-a9e3be254730', secondary, judicial_deference_to_agency_interpretation).
narrative_ontology:cs_axiom_status(judicial_deference_to_agency_interpretation, overridden).
narrative_ontology:cs_axiom_grounding('51eb16d1-56aa-4908-88b4-a9e3be254730', judicial_deference_to_agency_interpretation, conventional).
narrative_ontology:cs_reference_frame('51eb16d1-56aa-4908-88b4-a9e3be254730', flexible_overlapping_authority_framework).
narrative_ontology:cs_drift_state('51eb16d1-56aa-4908-88b4-a9e3be254730', post_loper_bright_major_questions_era, gap(axiom_overriding, substantial, true)).
narrative_ontology:cs_created_at('51eb16d1-56aa-4908-88b4-a9e3be254730', '').
narrative_ontology:cs_kernel_id(separation_of_powers_text__functionalist_reading, separation_of_powers_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(separation_of_powers_text__functionalist_reading, administrative_agencies).
narrative_ontology:constraint_beneficiary(separation_of_powers_text__functionalist_reading, incumbent_regulated_industries).
narrative_ontology:constraint_beneficiary(separation_of_powers_text__functionalist_reading, executive_branch).
narrative_ontology:constraint_victim(separation_of_powers_text__functionalist_reading, individuals_subject_to_agency_action).
narrative_ontology:constraint_victim(separation_of_powers_text__functionalist_reading, article_iii_courts).
narrative_ontology:constraint_victim(separation_of_powers_text__functionalist_reading, regulated_small_businesses).
narrative_ontology:constraint_vindicates(separation_of_powers_text__functionalist_reading, intelligible_principle_doctrine).
narrative_ontology:constraint_vindicates(separation_of_powers_text__functionalist_reading, administrative_state_legitimacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Write and enforce the rules that implement broad congressional statutes: they set rates, permit conditions, and eligibility criteria, adjudicate disputes in-house, and interpret the very statutes they administer. Courts historically deferred to those interpretations. Their authority rests on claimed expertise and on Congress's choice to legislate at a level of generality that leaves the operative choices to them.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__functionalist_reading, administrative_agencies, agenda_setter,
    institutional, generational, constrained, national).

% Holds the veto over the statutes that create and fund agencies, directs enforcement priorities, runs regulatory review of agency rules, and makes the appointments that staff them. It gains authority as delegated power accumulates inside the executive establishment, while sharing in the legislative function through veto, signing statements, and policy-setting.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__functionalist_reading, executive_branch, agenda_setter,
    institutional, generational, constrained, national).

% Passes the broad statutes that delegate power, controls appropriations, conducts oversight, confirms officials, and can amend or repeal. Delegation lets members claim credit for announced goals while avoiding blame for specific regulatory choices; once authority is delegated, reasserting it requires assembling a coalition the member cannot assemble alone.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__functionalist_reading, congress, agenda_setter,
    institutional, generational, constrained, national).

% Large firms that participate in notice-and-comment rulemaking, litigate agency decisions, and often shape the rules they must follow. Licensing and compliance requirements that they can absorb more easily than smaller competitors raise barriers to entry; they collect the protection of the regulatory framework without administering it.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__functionalist_reading, incumbent_regulated_industries, beneficiary,
    powerful, biographical, mobile, national).

% Ordinary persons who face agency inspections, benefit denials, citations, or in-house adjudication. They must exhaust administrative remedies, often lack counsel, cannot choose the forum, and historically had to overcome judicial deference to the agency's own view of the law. Exit is essentially unavailable: the regulated activity -- employment, health care, housing, benefits -- is not optional.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__functionalist_reading, individuals_subject_to_agency_action, payer,
    powerless, biographical, trapped, national).

% Article III judges review agency action under deferential standards and historically had to accept the agency's statutory interpretation. They administer the framework that limits their own interpretive authority; the 2024 overruling of Chevron restored some authority but left many deference doctrines and statutory standards of review in place. Exit from the framework is not available to courts; they can only vary the intensity of review.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__functionalist_reading, article_iii_courts, payer,
    institutional, generational, constrained, national).

% Smaller firms that bear per-employee compliance costs but lack the lobbying and litigation capacity of incumbents. They depend on agencies for permits and approvals, cannot shape the rules, and cannot absorb compliance costs as easily; regulatory barriers that protect incumbents cost them market entry.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__functionalist_reading, regulated_small_businesses, payer,
    moderate, biographical, constrained, national).

% Judges, scholars, and litigants who argue that Article I vests legislative power exclusively in Congress and that broad delegation is unconstitutional. They litigate and write, but the operative standard has remained the intelligible principle; they are heard mainly through the major questions doctrine, which limits agency interpretation without striking down statutes.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__functionalist_reading, nondelegation_advocates, excluded,
    organized, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(separation_of_powers_text__functionalist_reading, administrative_agencies).
narrative_ontology:fixing_cost_class(separation_of_powers_text__functionalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the governance problem of a large modern state: Congress fixes broad goals and accountability, agencies supply technical expertise and flexible implementation, courts review, and the branches check one another through overlapping powers (veto, appointments, appropriations, oversight, impeachment). It also coordinates expectations -- regulated parties, courts, and citizens can predict who decides what.
% TRANSFER_FUNCTION: Moves legislative authority from Congress to administrative agencies (and interpretive authority from courts to agencies where deference applies), together with the compliance costs agencies impose on regulated parties; rents flow to agencies as discretionary power and to organized incumbents who can shape the rules, while ordinary regulated persons and small firms bear the costs of compliance and lose forum choice.
% ABSENT_VOICES: The people who bear agency action individually are not at the rulemaking table; they appear only in notice-and-comment as one comment among thousands and in adjudication after the rules are set. Future generations inherit the accumulated regulatory code without a seat. Nondelegation advocates speak for these absentees in litigation but the operative standard keeps them at the margin. States are also excluded by preemption in many fields.
% DISAPPEARANCE_RATIONALE: The regulatory code rests on delegated authority: if the framework vanished overnight, thousands of rules in the Federal Register would lose their legal footing, agency adjudications would be open to collateral attack, and Congress would have to re-legislate or stall. The economy would rearrange around a governance gap rather than stay unchanged.
% FOUNDING_PROBLEM: How to give a government enough energy to govern a large commercial republic while preventing tyranny -- the framers' problem of divided power, addressed by vesting legislative power in Congress and executive power in a President while building mutual checks. The administrative state later added the problem of governing a complex industrial economy at speed.
% FOUNDING_PROBLEM_CORROBORATION: Historians of the administrative state and comparative evidence (every modern regulatory state delegates) attest from outside the benefiting agencies that the governance problem is real and unsolved. Nondelegation advocates corroborate that the problem is live, disputing only whether the current arrangement solves it or exploits it; no one outside the beneficiary set attests that the delegation regime is the only solution.
narrative_ontology:disappearance_verdict(separation_of_powers_text__functionalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(separation_of_powers_text__functionalist_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(separation_of_powers_text__functionalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(separation_of_powers_text__functionalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(separation_of_powers_text__functionalist_reading, 0.32, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(separation_of_powers_text__functionalist_reading_tests).
:- end_tests(separation_of_powers_text__functionalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction (0.32) is moderate: the delegation regime transfers legislative authority to unelected agencies and shields organized incumbents, but the coordination function (expertise, flexible implementation, mutual checks) is genuine and participants broadly receive governance they use. Suppression (0.34) is moderate because the means of suppression are legal-doctrinal (deference, standing, exhaustion, preemption) rather than violent, and alternatives remain formally available. Theater ratio (0.34) reflects that the intelligible principle standard has been widely described as vacuous -- only two delegations were invalidated in the twentieth century (Panama, Schechter) -- while some review remains real (the major questions doctrine since 2014, Loper Bright in 2024). Accessibility collapse (0.42) is moderate: nondelegation, unitary executive, and de novo review are live alternatives argued by sitting judges, so alternatives have not collapsed; resistance (0.60) is substantial because the arrangement faces sustained litigation and scholarship. All three temporal series are authored on one shared grid {0, 20, 40, 60, 80, 100, 120, 140} so no metric is sampled at a time point another metric lacks; the series show gradual accumulation of extractiveness and theatricality through the administrative state's growth, flattening after 2024 when deference was partially withdrawn.
 *
 * PERSPECTIVAL GAP:
 *   Seats should compute differently from the same structural data. From the agency seat the arrangement is coordination: technical problems solved at scale, with courts and Congress as intermittent reviewers. From the individual seat it is extraction: no jury, in-house adjudication, mandated exhaustion, and (historically) deference to the agency's own legal view. From the incumbent industry seat it is protection; from the small-business seat it is a compliance cost with no corresponding voice. From the court seat it is both administration and diminution. The engine derives these divergences from declared roles, beneficiary/victim position, and exit options; this story describes them rather than adjudicating them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries get low d (the constraint subsidizes them): administrative agencies, the executive branch, and incumbent regulated industries sit near the beneficiary end because they collect discretionary authority or protection from the arrangement. Victims get high d: individuals subject to agency action are nearest full-target (trapped, powerless), small businesses near target (constrained, moderate), and courts nearer symmetric -- they administer the framework yet lose interpretive authority under it, and regained some after 2024. Congress is an agenda setter that is also drained of authority, so its seat is mixed rather than fully beneficiary. Nondelegation advocates are excluded from the operative standard rather than targeted by it.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate was to prevent tyranny by dividing power. If the delegation regime now mainly transfers legislative power to unelected agencies and shields incumbents, the mandate has atrophied into maintenance of the administrative state -- but the coordination function is genuine, so the honest classification is tangled rope rather than snare: the same structure coordinates and extracts. The R5 mismatch test is a guard against flattering genealogies: founding_problem_status 'live' with disappearance_verdict 'world_rearranges' records that the problem is real and the arrangement is load-bearing, not that the arrangement solves it well. If the vacuity omega resolves toward a fully rubber-stamp standard and the expertise omega resolves toward separability, the arrangement drifts toward snare; if post-Loper Bright review proves real and the coordination function separable, it drifts toward rope.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'This story is one reading of the separation_of_powers_text kernel; would the formalist or unitary executive reading classify the same standing arrangement differently?',
    'Cross-reading comparison within the constraint family: formalist_reading and unitary_executive_reading author the same arrangement with their own epsilon, beneficiary sets, and types; compare per-seat classifications across the three files.',
    'If sibling readings converge on the same type and epsilon, the kernel contest is merely rhetorical; if they diverge, the divergence localizes exactly where the constitutional text under-determines.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'One reading of a contested kernel; sibling readings may classify the same arrangement differently.').

omega_variable(
    intelligible_principle_vacuity,
    'Is the intelligible principle test a real constraint on delegation or a rubber stamp?',
    'Tabulate delegation challenges and outcomes across the doctrinal history; measure how often the major questions doctrine supplies the only operative limit; independently code agency discretion in statutes upheld.',
    'If vacuous, extraction and theater are understated and the coordination rationale rests on expertise alone; if real, this reading''s extraction is lower.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(intelligible_principle_vacuity, empirical, 'Whether the delegation limit does any work.').

omega_variable(
    deference_baseline_currency,
    'After Loper Bright (2024) overruled Chevron, is the functionalist arrangement''s reliance on judicial deference still structural or now residual?',
    'Track agency statutory-interpretation win rates in federal courts before and after Loper Bright; code the survival of Skidmore respect and the major questions doctrine.',
    'If deference is truly gone, suppression and extraction decline and the classification moves toward rope; if respect doctrines preserve the same effective deference, only the name changed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(deference_baseline_currency, empirical, 'Whether judicial deference to agencies still underwrites the arrangement.').

omega_variable(
    expertise_extraction_separability,
    'Is the expertise/coordination rationale separable from the transfer of legislative power to agencies?',
    'Compare regulatory outcomes under alternative institutional designs (independent commissions with stricter review, parliamentary delegation with political accountability) and test whether expertise gains persist without unaccountable discretion.',
    'If separable, the extraction component can be removed while preserving coordination (rope); if inseparable, part of the measured extraction is the price of expertise itself.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(expertise_extraction_separability, conceptual, 'Whether the coordination and extraction components of delegation are structurally separable.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(separation_of_powers_text__functionalist_reading, 0, 140).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sepa_tr_t0, separation_of_powers_text__functionalist_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(sepa_tr_t20, separation_of_powers_text__functionalist_reading, theater_ratio, 20, 0.16).
narrative_ontology:measurement(sepa_tr_t40, separation_of_powers_text__functionalist_reading, theater_ratio, 40, 0.2).
narrative_ontology:measurement(sepa_tr_t60, separation_of_powers_text__functionalist_reading, theater_ratio, 60, 0.24).
narrative_ontology:measurement(sepa_tr_t80, separation_of_powers_text__functionalist_reading, theater_ratio, 80, 0.28).
narrative_ontology:measurement(sepa_tr_t100, separation_of_powers_text__functionalist_reading, theater_ratio, 100, 0.31).
narrative_ontology:measurement(sepa_tr_t120, separation_of_powers_text__functionalist_reading, theater_ratio, 120, 0.34).
narrative_ontology:measurement(sepa_tr_t140, separation_of_powers_text__functionalist_reading, theater_ratio, 140, 0.34).

% Extraction over time
narrative_ontology:measurement(sepa_be_t0, separation_of_powers_text__functionalist_reading, base_extractiveness, 0, 0.18).
narrative_ontology:measurement(sepa_be_t20, separation_of_powers_text__functionalist_reading, base_extractiveness, 20, 0.22).
narrative_ontology:measurement(sepa_be_t40, separation_of_powers_text__functionalist_reading, base_extractiveness, 40, 0.26).
narrative_ontology:measurement(sepa_be_t60, separation_of_powers_text__functionalist_reading, base_extractiveness, 60, 0.28).
narrative_ontology:measurement(sepa_be_t80, separation_of_powers_text__functionalist_reading, base_extractiveness, 80, 0.3).
narrative_ontology:measurement(sepa_be_t100, separation_of_powers_text__functionalist_reading, base_extractiveness, 100, 0.32).
narrative_ontology:measurement(sepa_be_t120, separation_of_powers_text__functionalist_reading, base_extractiveness, 120, 0.33).
narrative_ontology:measurement(sepa_be_t140, separation_of_powers_text__functionalist_reading, base_extractiveness, 140, 0.32).

% Suppression requirement over time
narrative_ontology:measurement(sepa_su_t0, separation_of_powers_text__functionalist_reading, suppression_requirement, 0, 0.1).
narrative_ontology:measurement(sepa_su_t20, separation_of_powers_text__functionalist_reading, suppression_requirement, 20, 0.14).
narrative_ontology:measurement(sepa_su_t40, separation_of_powers_text__functionalist_reading, suppression_requirement, 40, 0.19).
narrative_ontology:measurement(sepa_su_t60, separation_of_powers_text__functionalist_reading, suppression_requirement, 60, 0.24).
narrative_ontology:measurement(sepa_su_t80, separation_of_powers_text__functionalist_reading, suppression_requirement, 80, 0.29).
narrative_ontology:measurement(sepa_su_t100, separation_of_powers_text__functionalist_reading, suppression_requirement, 100, 0.33).
narrative_ontology:measurement(sepa_su_t120, separation_of_powers_text__functionalist_reading, suppression_requirement, 120, 0.35).
narrative_ontology:measurement(sepa_su_t140, separation_of_powers_text__functionalist_reading, suppression_requirement, 140, 0.34).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(separation_of_powers_text__functionalist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(separation_of_powers_text__functionalist_reading, separation_of_powers_text__formalist_reading).
narrative_ontology:affects_constraint(separation_of_powers_text__functionalist_reading, separation_of_powers_text__unitary_executive_reading).

% DUAL FORMULATION NOTE:
% Part of the separation_of_powers_text constraint family. This functionalist reading is linked to formalist_reading and unitary_executive_reading: same kernel, different constraints. The formalist reading assesses the delegation regime as usurpation (higher epsilon), the unitary executive reading centers on presidential removal and control of agencies (executive-internal epsilon), and this reading assesses overlapping authority as coordination with modest extraction (lower epsilon). The relation is not hierarchical: each reading cites different text (Article I vesting versus the Necessary and Proper Clause versus Article II) and different historical evidence.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: separation_of_powers_text__formalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_separation_of_powers_text__formalist_reading, []).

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
 *   constraint_id: separation_of_powers_text__formalist_reading
 *   human_readable: Strict Nondelegation Limit on Congressional Delegation (Article I Vesting Clauses, Formalist Reading)
 *   domain: constitutional_law/administrative_law/political_theory
 *
 * SUMMARY:
 *   Article I's Vesting Clauses give Congress 'all legislative powers herein
 *   granted.' The formalist reading takes the allocation literally: the
 *   branches are separated by impermeable boundaries, legislative authority
 *   is Congress's alone, and a statute transferring open-ended lawmaking to
 *   an agency is not legislative grace but unconstitutional self-abdication.
 *   On this reading the administrative state is not a coordination solution
 *   with a delegation subsidy attached; it is a standing violation, and the
 *   agencies exercising delegated legislative power are its instruments
 *   rather than its beneficiaries. This constraint is ONE reading of a
 *   contested kernel. Functionalists read the same text as a flexible
 *   framework in which overlapping authority is permissible so long as
 *   Congress supplies an intelligible principle; unitary-executive readers
 *   accept the administrative state but insist that all executive power,
 *   including agency administration, run through the President. This story
 *   authors only the formalist reading: one reading, one constraint, one
 *   epsilon. The formalist reading's own endorsed alternative (a strict
 *   nondelegation rule) is not the referent; the referent is the standing
 *   arrangement under contest (broad congressional delegation and agencies'
 *   exercise of legislative power), assessed as the formalist assesses it.
 *
 * KEY AGENTS:
 *   - congress: agenda_setter (institutional/constrained) - enacts the delegating statutes and could reclaim the authority
 *   - administrative_agencies: payer (organized/constrained) - exercise the delegated legislative power the reading finds unconstitutional
 *   - federal_courts: beneficiary + agenda_setter (institutional/constrained) - interpret and enforce the boundary
 *   - regulated_industry_litigants: beneficiary (powerful/mobile) - invoke the doctrine and gain from reduced regulatory capacity
 *   - statutory_beneficiary_publics: payer (powerless/trapped) - depend on agency implementation
 *   - state_legislatures: beneficiary (organized/mobile) - gain relative regulatory power
 *   - small_entrants_without_litigation_capacity: excluded (powerless/trapped) - bear compliance costs without the capacity to invoke the doctrine
 *   - administrative_law_scholars: observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(separation_of_powers_text__formalist_reading, 0.74).
domain_priors:suppression_score(separation_of_powers_text__formalist_reading, 0.78).
domain_priors:theater_ratio(separation_of_powers_text__formalist_reading, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(separation_of_powers_text__formalist_reading, extractiveness, 0.74).
narrative_ontology:constraint_metric(separation_of_powers_text__formalist_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(separation_of_powers_text__formalist_reading, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(separation_of_powers_text__formalist_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(separation_of_powers_text__formalist_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(separation_of_powers_text__formalist_reading, tangled_rope).
narrative_ontology:human_readable(separation_of_powers_text__formalist_reading, "Strict Nondelegation Limit on Congressional Delegation (Article I Vesting Clauses, Formalist Reading)").
narrative_ontology:topic_domain(separation_of_powers_text__formalist_reading, "constitutional_law/administrative_law/political_theory").

domain_priors:requires_active_enforcement(separation_of_powers_text__formalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(separation_of_powers_text__formalist_reading, '7341b2cb-0820-4b6a-ab1b-5d512ccb5e7c').
narrative_ontology:cs_kernel_codification('7341b2cb-0820-4b6a-ab1b-5d512ccb5e7c', fixed_text).
narrative_ontology:cs_authority_grounding('7341b2cb-0820-4b6a-ab1b-5d512ccb5e7c', lineage).
narrative_ontology:cs_interpretation_layer_present('7341b2cb-0820-4b6a-ab1b-5d512ccb5e7c').
narrative_ontology:cs_reading_relation('7341b2cb-0820-4b6a-ab1b-5d512ccb5e7c', separation_of_powers_text__functionalist_reading, forecloses).
narrative_ontology:cs_reading_relation('7341b2cb-0820-4b6a-ab1b-5d512ccb5e7c', separation_of_powers_text__unitary_executive_reading, influences).
narrative_ontology:cs_axiom('7341b2cb-0820-4b6a-ab1b-5d512ccb5e7c', foundational, article_i_vests_legislative_power_exclusively).
narrative_ontology:cs_axiom_status(article_i_vests_legislative_power_exclusively, holdable).
narrative_ontology:cs_axiom_grounding('7341b2cb-0820-4b6a-ab1b-5d512ccb5e7c', article_i_vests_legislative_power_exclusively, conventional).
narrative_ontology:cs_axiom('7341b2cb-0820-4b6a-ab1b-5d512ccb5e7c', secondary, intelligible_principle_standard_is_abdication).
narrative_ontology:cs_axiom_status(intelligible_principle_standard_is_abdication, holdable).
narrative_ontology:cs_axiom_grounding('7341b2cb-0820-4b6a-ab1b-5d512ccb5e7c', intelligible_principle_standard_is_abdication, instrumental).
narrative_ontology:cs_reference_frame('7341b2cb-0820-4b6a-ab1b-5d512ccb5e7c', article_i_vesting_exclusivity).
narrative_ontology:cs_drift_state('7341b2cb-0820-4b6a-ab1b-5d512ccb5e7c', post_new_deal_administrative_state, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('7341b2cb-0820-4b6a-ab1b-5d512ccb5e7c', '').
narrative_ontology:cs_kernel_id(separation_of_powers_text__formalist_reading, separation_of_powers_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(separation_of_powers_text__formalist_reading, regulated_industry_litigants).
narrative_ontology:constraint_beneficiary(separation_of_powers_text__formalist_reading, state_legislatures).
narrative_ontology:constraint_beneficiary(separation_of_powers_text__formalist_reading, federal_courts).
narrative_ontology:constraint_victim(separation_of_powers_text__formalist_reading, administrative_agencies).
narrative_ontology:constraint_victim(separation_of_powers_text__formalist_reading, statutory_beneficiary_publics).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Writes the statutes that create agencies and hand them rulemaking power, and retains oversight, appropriations, and amendment authority. Broad delegation lets it claim credit for policy goals while others absorb the distributive choices, and it keeps its own workload tractable. Under the strict rule it would have to specify the operative rules itself, at a scale it currently has no capacity to sustain.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__formalist_reading, congress, agenda_setter,
    institutional, generational, constrained, national).

% Implement statutes by issuing binding rules, adjudicating cases, and enforcing. On the formalist reading, open-ended rulemaking is legislative power exercised by bodies that are not Congress, so their authority is void at the root. They depend on delegated authority for everything they do and cannot exit the structure they administer.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__formalist_reading, administrative_agencies, payer,
    organized, biographical, constrained, national).

% Review agency action and decide how much of a statute's meaning belongs to Congress and how much to the agency. A strict boundary returns interpretive authority to them and makes them the arbiters of what counts as legislative. They enforce the doctrine or decline to, which is exactly the active enforcement the arrangement requires.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__formalist_reading, federal_courts, beneficiary,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(separation_of_powers_text__formalist_reading, federal_courts, agenda_setter).

% Regulated firms and their counsel who challenge agency rules and can fund the litigation that reaches the Supreme Court. A favorable nondelegation holding eliminates a rule outright, more durably than a merits challenge. They move across forums and markets and shift activity toward jurisdictions with lower regulatory capacity.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__formalist_reading, regulated_industry_litigants, beneficiary,
    powerful, biographical, mobile, national).

% Workers, consumers, patients, and environmental plaintiffs who depend on agencies actually implementing protective statutes. They rarely appear in nondelegation cases and lack litigation capacity at that level; if a delegation is invalidated they lose the protection, because a re-enacted detailed statute is not forthcoming. Their exposure is not something they can exit.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__formalist_reading, statutory_beneficiary_publics, payer,
    powerless, biographical, trapped, national).

% Gain relative authority when federal regulatory capacity contracts: they can regulate where the federal government cannot, and invalidation moves policy competition to them. They are organized litigants in their own right and can act in either federal or state forums.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__formalist_reading, state_legislatures, beneficiary,
    organized, generational, mobile, regional).

% Smaller regulated entities that carry compliance costs but cannot fund the appellate litigation that invokes the limit. They would object that the boundary is enforced only for incumbents with counsel, but they are not in the room where it is applied.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__formalist_reading, small_entrants_without_litigation_capacity, excluded,
    powerless, immediate, trapped, local).

% Analyze the doctrine's history, argue about its desuetude and revival, and supply the apparatus both sides use. They neither collect the extraction nor bear its costs directly, but their framing shapes what courts treat as a delegation.
narrative_ontology:constraint_stakeholder(separation_of_powers_text__formalist_reading, administrative_law_scholars, observer,
    analytical, civilizational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(separation_of_powers_text__formalist_reading, regulated_industry_litigants).
narrative_ontology:fixing_cost_class(separation_of_powers_text__formalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, public allocation of lawmaking authority: rules that bind people are traceable to a body they can identify and replace, and statutory limits on agency discretion have a determinate source courts can enforce.
% TRANSFER_FUNCTION: Shifts decision authority from administrative agencies to Congress and courts; in consequence it shifts the practical power to block protective regulation toward the seats that can influence legislation and litigation (organized industry, state governments).
% ABSENT_VOICES: The diffuse publics who depend on agency implementation but have no litigation capacity, no lobbying capacity, and no way to appear in the nondelegation cases where their interests would be extinguished; also agency staff, heard only through the agencies' own advocacy.
% DISAPPEARANCE_RATIONALE: If the nondelegation limit vanished overnight, the major-questions doctrine and the drafting conventions resting on it would lose their constitutional backstop, agency rulemaking would expand at the margins, and the litigation strategies of industry and states would reorganize. The rearrangement is real but marginal, because the doctrine has been weakly enforced for most of the interval.
% FOUNDING_PROBLEM: The framers' fear of legislative self-abdication and of the concentration of legislative, executive, and judicial power in the same hands: a legislature that hands its lawmaking power to an unaccountable body destroys the accountability the separation of powers exists to secure.
% FOUNDING_PROBLEM_CORROBORATION: Formalist judges and scholars attest the problem is live (nondelegation concurrences and dissents, originalist work on the Vesting Clauses). Functionalist scholars, agency practitioners, and several Justices attest it was answered by procedural safeguards, judicial review, and presidential oversight. No agency attests that its own authority is unconstitutional. Outside the benefiting parties, historians of the founding attest the framers' concern with legislative abdication, which supports the problem's reality but not its present severity.
narrative_ontology:disappearance_verdict(separation_of_powers_text__formalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(separation_of_powers_text__formalist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(separation_of_powers_text__formalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(separation_of_powers_text__formalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(separation_of_powers_text__formalist_reading, 0.74, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(separation_of_powers_text__formalist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(separation_of_powers_text__formalist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(separation_of_powers_text__formalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the claimed type. Extractiveness 0.74: the standing delegation arrangement, by the formalist reading's lights, transfers open-ended lawmaking to bodies not electorally answerable in Congress's way, and the resulting accountability deficit plus compliance burden is counted as extraction. Suppression 0.78: alternatives to delegation are effectively foreclosed in operation - Congress lacks detailed-lawmaking capacity, courts deferred for decades under the intelligible principle, and agencies control implementation whatever the statute says. Theater 0.50: for most of the interval the doctrine was recited and not applied; the post-2022 revival raises the functional share without eliminating ritual. Accessibility collapse 0.55 (the formalist path is reachable but blocked by stare decisis and institutional interest) and resistance 0.62 (agencies, Congress, and regulatory beneficiaries actively resist) are authored honestly for a construct that must be defended rather than a natural law that cannot be. The series runs on ONE shared grid (1935, 1953, 1970, 1988, 2006, 2024) so every tracked metric is asserted at every point. 1935 is the last year the Court invalidated statutes on nondelegation grounds (Panama Refining, Schechter) and anchors the low-extraction end; the later points track the administrative state's growth (Yakus 1944, Mistretta 1989, Whitman 2001) and the partial revival (Gundy 2019, West Virginia 2022, Loper Bright 2024). The suppression series tracks the standing arrangement's coercive maintenance - the enforcement capacity that keeps the delegation alternative foreclosed - not the rule's own declining bite; that referent ambiguity is recorded as an omega rather than resolved by the measurement.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural rather than rhetorical. From the courts' and industry litigants' seats the constraint is a principled limit restoring accountability; from the agencies' seat it is a jurisdictional wall converting every rulemaking into a constitutional gamble; from the statutory-beneficiary publics' seat it is an exit-closing device - the protection they depend on would disappear while nothing replaces it, since Congress cannot re-legislate at that granularity. The engine computes each seat from the authored power, exit, and role data; this story does not classify them. Formalism predicts a target-shaped agency seat, whereas functionalism would predict a symmetric one (benefit from delegation, cost from procedural constraints).
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are the seats that collect from the constraint: regulated industry litigants (who convert the doctrine into deregulatory outcomes and can invoke it), state legislatures (whose relative regulatory power rises as federal capacity contracts), and federal courts (who gain interpretive authority over what counts as legislative). Declared victims are the seats that bear its costs: administrative agencies (whose exercise of delegated lawmaking is the violation on this reading) and statutory-beneficiary publics (who depend on implementation and cannot litigate into the nondelegation cases). No directionality override is needed: beneficiary/victim declarations plus exit options already discriminate the seats - industry mobile, publics trapped, agencies constrained.
 *
 * MANDATROPHY ANALYSIS:
 *   The live classification question is whether the nondelegation mandate has outlived its function while the constraint persists. A piton reading would say the doctrine is recited and not applied, with no party profiting enough to maintain it and none hurt enough to fix it. The tangled-rope claim made here says the coordination function is real (statutory limits need a constitutional backstop; courts need a determinate boundary) and the extraction is real and asymmetric (enforcement favors seats with litigation capacity). The R5 interview keeps the genealogy honest: founding_problem_status is contested, not dead, because the parties dispute whether the founding worry survives modern safeguards. If status were dead while the disappearance verdict stayed world_rearranges, the mismatch consumer would flag a zombie - an arrangement whose justification is gone but whose structure persists. That flag would be evidence for the piton reading against the tangled-rope claim, which is exactly the measurement this corpus exists to take.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among readings of separation_of_powers_text located, and would a sibling reading change this constraint''s structure?',
    'Compare this story''s authored structure against the sibling readings on the same referent: determinacy of the Article I boundary, justiciability of the delegation question, and membership of the beneficiary/victim sets.',
    'If the text is under-determined between readings, the formalist reading''s high extractiveness is reading-indexed rather than text-determined; under the functionalist reading agencies would leave the victim set and extractiveness would fall substantially.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint is one reading of the separation-of-powers kernel; the disagreement is located at the determinacy and justiciability of the Article I boundary.').

omega_variable(
    framing_ambiguity_constraint_or_project,
    'Is the constraint under analysis the constitutional nondelegation limit itself, or the formalist litigation project that invokes it?',
    'Separate the referents and re-measure: classify the rule in operation (how it structures statutory drafting and judicial review) apart from the movement litigating it (whose organizational interests shape which delegations are challenged).',
    'The two framings give different beneficiary sets and different extractiveness: the limit in operation is closer to coordination, the litigation project closer to extraction. The authored metrics describe the combined arrangement; separated, the project-side story would carry higher extractiveness and lower theater.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(framing_ambiguity_constraint_or_project, conceptual, 'Under-determination between the constitutional limit and the organized project that enforces it.').

omega_variable(
    enforcement_counterfactual_capacity,
    'If the strict nondelegation rule were actually enforced, how much regulatory capacity would be destroyed, and who would bear the cost?',
    'Inventory federal statutes containing broad delegations against the legislative capacity to re-enact their content; compare with the 1935 invalidation episode and with state-level experience where legislatures draft in more detail.',
    'If most of the regulatory apparatus is delegation-dependent, strict enforcement is prohibitive to fix and the cost falls on statutory-beneficiary publics, corroborating the tangled-rope reading. If Congress can re-enact detailed standards at acceptable cost, extraction is smaller and the doctrine is closer to a rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_counterfactual_capacity, empirical, 'How much regulatory capacity strict enforcement would destroy and on whom the cost would fall.').

omega_variable(
    suppression_referent_ambiguity,
    'Does the authored suppression measure the delegation regime''s foreclosure of alternatives (Congress cannot practically legislate in detail) or the nondelegation rule''s foreclosure (agencies would be shut out)?',
    'Author the suppression value at each referent separately and check which one the temporal series tracks over the interval.',
    'The referents move oppositely: delegation-regime suppression has risen with administrative capacity, while rule-side suppression has fallen since 1935. The authored series tracks the standing arrangement (rising), matching the extractiveness referent.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_referent_ambiguity, conceptual, 'Which arrangement the suppression scalar refers to.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(separation_of_powers_text__formalist_reading, 1935, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sepa_tr_t1935, separation_of_powers_text__formalist_reading, theater_ratio, 1935, 0.18).
narrative_ontology:measurement(sepa_tr_t1953, separation_of_powers_text__formalist_reading, theater_ratio, 1953, 0.28).
narrative_ontology:measurement(sepa_tr_t1970, separation_of_powers_text__formalist_reading, theater_ratio, 1970, 0.38).
narrative_ontology:measurement(sepa_tr_t1988, separation_of_powers_text__formalist_reading, theater_ratio, 1988, 0.45).
narrative_ontology:measurement(sepa_tr_t2006, separation_of_powers_text__formalist_reading, theater_ratio, 2006, 0.48).
narrative_ontology:measurement(sepa_tr_t2024, separation_of_powers_text__formalist_reading, theater_ratio, 2024, 0.5).

% Extraction over time
narrative_ontology:measurement(sepa_be_t1935, separation_of_powers_text__formalist_reading, base_extractiveness, 1935, 0.45).
narrative_ontology:measurement(sepa_be_t1953, separation_of_powers_text__formalist_reading, base_extractiveness, 1953, 0.54).
narrative_ontology:measurement(sepa_be_t1970, separation_of_powers_text__formalist_reading, base_extractiveness, 1970, 0.62).
narrative_ontology:measurement(sepa_be_t1988, separation_of_powers_text__formalist_reading, base_extractiveness, 1988, 0.68).
narrative_ontology:measurement(sepa_be_t2006, separation_of_powers_text__formalist_reading, base_extractiveness, 2006, 0.72).
narrative_ontology:measurement(sepa_be_t2024, separation_of_powers_text__formalist_reading, base_extractiveness, 2024, 0.74).

% Suppression requirement over time
narrative_ontology:measurement(sepa_su_t1935, separation_of_powers_text__formalist_reading, suppression_requirement, 1935, 0.5).
narrative_ontology:measurement(sepa_su_t1953, separation_of_powers_text__formalist_reading, suppression_requirement, 1953, 0.58).
narrative_ontology:measurement(sepa_su_t1970, separation_of_powers_text__formalist_reading, suppression_requirement, 1970, 0.66).
narrative_ontology:measurement(sepa_su_t1988, separation_of_powers_text__formalist_reading, suppression_requirement, 1988, 0.72).
narrative_ontology:measurement(sepa_su_t2006, separation_of_powers_text__formalist_reading, suppression_requirement, 2006, 0.76).
narrative_ontology:measurement(sepa_su_t2024, separation_of_powers_text__formalist_reading, suppression_requirement, 2024, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(separation_of_powers_text__formalist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(separation_of_powers_text__formalist_reading, separation_of_powers_text__functionalist_reading).
narrative_ontology:affects_constraint(separation_of_powers_text__formalist_reading, separation_of_powers_text__unitary_executive_reading).

% DUAL FORMULATION NOTE:
% Constraint-family decomposition of the separation_of_powers_text kernel. This formalist reading (strict Article I boundary; nondelegation as a hard rule) shares a referent with the functionalist reading (permeable boundary; intelligible principle suffices) and the unitary-executive reading (administrative state presidentialized) but not a structure or an epsilon: formalism places agencies in the victim set, functionalism treats them as coordinated executors, unitary-executive shifts the target set toward independent agencies. The formalist reading influences both siblings - it supplies the baseline against which functionalist deference must be defended and against which the unitary executive's structure question is posed.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: irc_469_material_participation_kernel__strict_gatekeeper_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_irc_469_material_participation_kernel__strict_gatekeeper_reading, []).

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
 *   constraint_id: irc_469_material_participation_kernel__strict_gatekeeper_reading
 *   human_readable: IRC Section 469 Material Participation Gate (Strict Gatekeeper Reading)
 *   domain: legal/regulatory/tax
 *
 * SUMMARY:
 *   Section 469 disallows losses from passive activities against wages and
 *   portfolio income, and material participation is the door through which a
 *   working owner may claim an active loss. This story is the strict
 *   gatekeeper reading of that door: participation means substantial personal
 *   labor, provable, with the burden on the taxpayer, and the qualifying
 *   population is correspondingly narrow. The interval is indexed in years
 *   from enactment (0) to the present (40), over which the enforcement
 *   apparatus and the documentation industry grew together.
 *
 * KEY AGENTS:
 *   - irs_and_treasury: administrator and revenue seat (institutional/constrained) - writes the tests and collects what they suspend
 *   - tax_court_interpreters: standard-setting seat (institutional/analytical) - decides what evidence counts, for everyone who never litigates
 *   - tax_practice_advisers: beneficiary (organized/mobile) - sells the documentation the gate demands
 *   - syndication_general_partners: beneficiary (organized/mobile) - clears the tests that their investors cannot
 *   - self_managing_small_landlords: primary target (moderate/constrained) - does the work, lacks the record
 *   - real_estate_professionals: dual seat (moderate/constrained) - pays the friction, may collect the exception
 *   - passive_limited_partners: target (moderate/trapped) - hours never count, interest illiquid
 *   - taxpayer_advocate_service: excluded voice (moderate/constrained) - documents the burden, cannot alter the tests
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(irc_469_material_participation_kernel__strict_gatekeeper_reading, 0.62).
domain_priors:suppression_score(irc_469_material_participation_kernel__strict_gatekeeper_reading, 0.68).
domain_priors:theater_ratio(irc_469_material_participation_kernel__strict_gatekeeper_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(irc_469_material_participation_kernel__strict_gatekeeper_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(irc_469_material_participation_kernel__strict_gatekeeper_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(irc_469_material_participation_kernel__strict_gatekeeper_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(irc_469_material_participation_kernel__strict_gatekeeper_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(irc_469_material_participation_kernel__strict_gatekeeper_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(irc_469_material_participation_kernel__strict_gatekeeper_reading, tangled_rope).
narrative_ontology:human_readable(irc_469_material_participation_kernel__strict_gatekeeper_reading, "IRC Section 469 Material Participation Gate (Strict Gatekeeper Reading)").
narrative_ontology:topic_domain(irc_469_material_participation_kernel__strict_gatekeeper_reading, "legal/regulatory/tax").

domain_priors:requires_active_enforcement(irc_469_material_participation_kernel__strict_gatekeeper_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(irc_469_material_participation_kernel__strict_gatekeeper_reading, 'f2504606-1636-4262-a157-4db5641bb31b').
narrative_ontology:cs_kernel_codification('f2504606-1636-4262-a157-4db5641bb31b', formalized).
narrative_ontology:cs_authority_grounding('f2504606-1636-4262-a157-4db5641bb31b', lineage).
narrative_ontology:cs_interpretation_layer_present('f2504606-1636-4262-a157-4db5641bb31b').
narrative_ontology:cs_reading_relation('f2504606-1636-4262-a157-4db5641bb31b', irc_469_material_participation_kernel__strategic_shelter_reading, coexists_with).
narrative_ontology:cs_axiom('f2504606-1636-4262-a157-4db5641bb31b', foundational, material_participation_requires_personal_substantial_labor).
narrative_ontology:cs_axiom_status(material_participation_requires_personal_substantial_labor, holdable).
narrative_ontology:cs_axiom_grounding('f2504606-1636-4262-a157-4db5641bb31b', material_participation_requires_personal_substantial_labor, conventional).
narrative_ontology:cs_axiom('f2504606-1636-4262-a157-4db5641bb31b', foundational, taxpayer_bears_proof_burden_with_verifiable_records).
narrative_ontology:cs_axiom_status(taxpayer_bears_proof_burden_with_verifiable_records, holdable).
narrative_ontology:cs_axiom_grounding('f2504606-1636-4262-a157-4db5641bb31b', taxpayer_bears_proof_burden_with_verifiable_records, conventional).
narrative_ontology:cs_reference_frame('f2504606-1636-4262-a157-4db5641bb31b', contemporaneous_documented_labor).
narrative_ontology:cs_drift_state('f2504606-1636-4262-a157-4db5641bb31b', post_grouping_election_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('f2504606-1636-4262-a157-4db5641bb31b', '').
narrative_ontology:cs_kernel_id(irc_469_material_participation_kernel__strict_gatekeeper_reading, irc_469_material_participation_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(irc_469_material_participation_kernel__strict_gatekeeper_reading, irs_and_treasury).
narrative_ontology:constraint_beneficiary(irc_469_material_participation_kernel__strict_gatekeeper_reading, tax_practice_advisers).
narrative_ontology:constraint_beneficiary(irc_469_material_participation_kernel__strict_gatekeeper_reading, syndication_general_partners).
narrative_ontology:constraint_victim(irc_469_material_participation_kernel__strict_gatekeeper_reading, self_managing_small_landlords).
narrative_ontology:constraint_victim(irc_469_material_participation_kernel__strict_gatekeeper_reading, real_estate_professionals).
narrative_ontology:constraint_victim(irc_469_material_participation_kernel__strict_gatekeeper_reading, passive_limited_partners).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(irc_469_material_participation_kernel__strict_gatekeeper_reading, real_estate_professionals).
narrative_ontology:constraint_vindicates(irc_469_material_participation_kernel__strict_gatekeeper_reading, passive_loss_limitation_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers Section 469: writes and defends the regulations that define the participation tests, selects returns for examination, and litigates substantiation. It receives the revenue that suspended losses eventually produce, and it is bound by the statute Congress wrote, so its exit from the arrangement is essentially nil: it can vary enforcement intensity but cannot abandon the rule.
narrative_ontology:constraint_stakeholder(irc_469_material_participation_kernel__strict_gatekeeper_reading, irs_and_treasury, agenda_setter,
    institutional, generational, constrained, national).

% Decide case by case whether a taxpayer's evidence establishes participation: whether a log written after the fact counts, whether a spouse's hours count, whether a grouping election holds. Their decisions become the operative standard for everyone who never litigates, and they see only the small fraction of disputes that survive examination, rendered as a documentary record rather than as an operating business.
narrative_ontology:constraint_stakeholder(irc_469_material_participation_kernel__strict_gatekeeper_reading, tax_court_interpreters, agenda_setter,
    institutional, generational, analytical, national).

% Produce and defend the documentation: hour logs, activity grouping studies, cost segregation reports, examination defense. The stricter the evidentiary standard, the larger the share of their work that is necessary rather than optional, and they are paid by the engagement, so they collect more as the bar rises. They serve any client and can leave any particular taxpayer behind.
narrative_ontology:constraint_stakeholder(irc_469_material_participation_kernel__strict_gatekeeper_reading, tax_practice_advisers, beneficiary,
    organized, biographical, mobile, national).

% Sponsor and manage real estate syndications. They are the ones who actually work the property, so they clear the participation tests, while the limited partners who supplied the capital do not. Their fees and promoted interest depend on the structure's losses being usable by somebody, they are indifferent to which seat claims them, and they can restructure a deal when the gate moves.
narrative_ontology:constraint_stakeholder(irc_469_material_participation_kernel__strict_gatekeeper_reading, syndication_general_partners, beneficiary,
    organized, biographical, mobile, national).

% Own one to a few rental units and do the work themselves: tenant screening, repairs, calls at night, bookkeeping. Their participation is real and continuous but rarely documented contemporaneously, and they cannot usually afford the studies and representatives that would make it provable. Losses are suspended and carried forward; their exits are to sell, to hire an adviser, or to stop taking the deduction.
narrative_ontology:constraint_stakeholder(irc_469_material_participation_kernel__strict_gatekeeper_reading, self_managing_small_landlords, payer,
    moderate, biographical, constrained, local).

% Work full time in real property trades or businesses and claim the real estate professional exception: more than half of personal services and more than 750 hours, plus material participation in each rental activity or a grouping election. The exception rewards volume and record-keeping, and the per-activity requirement means success depends as much on how the portfolio is grouped as on how the work is done.
narrative_ontology:constraint_stakeholder(irc_469_material_participation_kernel__strict_gatekeeper_reading, real_estate_professionals, payer,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(irc_469_material_participation_kernel__strict_gatekeeper_reading, real_estate_professionals, beneficiary).

% Supply capital to syndications and hold limited partnership interests. A limited interest is presumptively passive, so their hours do not count however much they care about the property; losses stay suspended until the interest is sold or the activity throws off passive income. They have no operational control, illiquid interests, and no seat at the table where the hours are logged.
narrative_ontology:constraint_stakeholder(irc_469_material_participation_kernel__strict_gatekeeper_reading, passive_limited_partners, payer,
    moderate, biographical, trapped, national).

% An independent office inside the agency that reports to Congress on taxpayer burden and repeatedly identifies material participation as among the most-litigated issues. It can recommend simplification and publicize the burden, but it cannot change the tests, and its recommendations have not produced a statutory simplification of them.
narrative_ontology:constraint_stakeholder(irc_469_material_participation_kernel__strict_gatekeeper_reading, taxpayer_advocate_service, excluded,
    moderate, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(irc_469_material_participation_kernel__strict_gatekeeper_reading, irs_and_treasury).
narrative_ontology:fixing_cost_class(irc_469_material_participation_kernel__strict_gatekeeper_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Defines and enforces a boundary between income from activities a taxpayer actually works in and income from passive investment, so that losses from the latter cannot offset wages and portfolio income. The boundary answers a genuine collective-action problem: without some administered test, loss-generating activities become a market for converting ordinary income into deductible losses, and the base erodes for everyone who cannot buy into one.
% TRANSFER_FUNCTION: Moves loss deductions out of the current year for taxpayers whose participation cannot be proven (suspended and carried forward, realized on disposition), moves compliance dollars from taxpayers to advisers, preparers, and appraisers, and delivers the eventual tax to the Treasury. The real work of the property is unchanged by the transfer; what moves is who may deduct it and when.
% ABSENT_VOICES: The unrepresented small taxpayer in examination: no counsel, no petition to the Tax Court, no published opinion, and therefore no trace in the record other than a closed case file. Alongside them, family members and informal helpers whose labor on the property is real but whose hours are not attributable to the taxpayer claiming the deduction. They are absent because their disputes settle at examination and generate no precedent.
% DISAPPEARANCE_RATIONALE: If the material participation gate vanished overnight, billions in suspended passive losses would become immediately deductible against wages, syndication economics would be repriced within a quarter, the cost segregation and tax advisory practices built around documentation would shrink sharply, and Treasury receipts would fall by a visible fraction. The underlying housing and rental activity would continue largely unchanged, which is precisely why the rearrangement would be financial and institutional rather than physical.
% FOUNDING_PROBLEM: Pre-1986 tax shelters: investors bought losses from activities they did not work in, deducted them against salary and portfolio income, and the tax base became a market for fictional deductions. Section 469 was enacted to sever that arbitrage.
% FOUNDING_PROBLEM_CORROBORATION: The fiscal authority attests that the problem is still live, citing continued shelter promotion and the cases it litigates. Outside the beneficiary set, practitioners, the Taxpayer Advocate's reports to Congress, and academic tax commentators attest that the mass shelter market of the 1970s is largely dead and that other doctrines (basis limits, at-risk rules, economic substance) now carry the anti-abuse load, leaving the participation tests as a documentation regime. The legislative history records the original problem and says nothing about the present one.
narrative_ontology:disappearance_verdict(irc_469_material_participation_kernel__strict_gatekeeper_reading, world_rearranges).
narrative_ontology:founding_problem_status(irc_469_material_participation_kernel__strict_gatekeeper_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(irc_469_material_participation_kernel__strict_gatekeeper_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(irc_469_material_participation_kernel__strict_gatekeeper_reading, 'none', 1).
narrative_ontology:epsilon_provenance(irc_469_material_participation_kernel__strict_gatekeeper_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(irc_469_material_participation_kernel__strict_gatekeeper_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(irc_469_material_participation_kernel__strict_gatekeeper_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(irc_469_material_participation_kernel__strict_gatekeeper_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.62: the gate does genuine boundary work, but a large share of what it extracts is the deadweight cost of proof plus losses suspended for taxpayers who really did the work and cannot document it. Suppression is 0.68 because participation in the tax system is not optional and the only alternatives are to pay representatives or to abandon the deduction. Theater is 0.42: the substantive question (did you work?) is frequently resolved by the form of the record, hour logs are commonly assembled after the year closes, examination coverage is thin, and the seven tests are defended as though they measured involvement rather than documentation. Accessibility collapse is 0.55: grouping elections, the real estate professional exception, restructuring, and disposition are real alternatives, but each requires expertise most affected owners lack. Resistance is 0.60, visible in sustained litigation, repeated regulatory amendment, and the advocate's recurring reports. The three temporal series share one time grid so each metric is asserted at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the administrator's seat the gate is a boundary that must be defended against engineered participation, and a failure to defend it is a failure of the tax system. From the small landlord's seat the same gate is a paperwork machine: the labor was real, the record was not, and the deduction is gone. From the adviser's seat it is a priced service whose demand rises with the standard. From the limited partner's seat it is a wall with no door, since their hours are excluded by status rather than by proof. The engine computes these seat classifications from power and exit; the narrative does not assign them.
 *
 * DIRECTIONALITY LOGIC:
 *   The Treasury collects the revenue that suspension produces, advisers collect the compliance spend, and syndication sponsors clear a test their investors cannot, so all three sit toward the beneficiary end. Small landlords, professionals, and limited partners bear the cost and sit toward the target end, with the limited partner nearest full target because trapped illiquidity removes even the option of restructuring. No directionality overrides are declared: the derivation from beneficiary/victim declarations plus exit options already separates these seats, and the override surface is keyed by power atom, which would blur four distinct moderate-power seats with very different relationships.
 *
 * MANDATROPHY ANALYSIS:
 *   The question is whether the anti-shelter mandate survives. Other doctrines (basis limits, at-risk, economic substance) now do much of the anti-abuse work, which suggests the participation tests may be an apparatus whose primary output is a documentary record rather than a check on sheltering. But the founding problem is genuinely contested rather than dead, and the constraint still coordinates something real, so it is authored as a tangled rope: a functioning boundary fused to an extraction that rides the same structure. Declaring the mandate dead would overstate what the evidence shows, and declaring it fully live would ignore the accumulation visible in the temporal series.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of the material participation kernel does administration actually instantiate - a strict evidentiary gate or an elective threshold - and where is the disagreement located?',
    'Cross-reading comparison of qualifying outcomes on matched taxpayer populations: the distribution of who clears the tests under this reading''s criteria versus the sibling reading''s (irc_469_material_participation_kernel__strategic_shelter_reading) criteria.',
    'If the readings converge in practice, the kernel contest is rhetorical and this constraint''s extraction is documentation cost only. If they diverge, the reading determines which taxpayers receive the deduction, and the sibling reading would structurally change who is a beneficiary and who is a target.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'One reading of a contested kernel; the disagreement is located at whether the numerical tests are floors requiring real labor or menus for elective engineering.').

omega_variable(
    contemporaneous_records_evidentiary_standard,
    'Do courts treat contemporaneous records as dispositive, or do they routinely accept reconstructed hour logs?',
    'Coding Tax Court opinions under Section 469 for the evidentiary weight given to contemporaneous versus reconstructed records, and correlating outcome with record type.',
    'If reconstruction is routinely accepted, this reading''s documentation bar is partly performative, raising theater and lowering effective suppression. If contemporaneous records are effectively required, the compliance burden on small operators is higher than the base metric shows.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(contemporaneous_records_evidentiary_standard, empirical, 'Whether the documentation bar is actually enforced or is ritual language around credibility findings.').

omega_variable(
    documentation_burden_versus_participation_reality,
    'Is the extraction (disallowed losses) proportional to actual non-participation, or to the absence of records?',
    'Comparison of disallowed taxpayers'' operating evidence - contractor payments, tenant correspondence, maintenance records - against their documentary record of hours.',
    'If most disallowances reflect record failures rather than sham participation, the coordination function is weak relative to the extraction and this reading''s tangled-rope claim tilts toward a pure-extraction characterization.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(documentation_burden_versus_participation_reality, conceptual, 'Whether the gate measures involvement or measures paperwork.').

omega_variable(
    rep_exception_distributional_effect,
    'Does the real estate professional exception shift the participation burden onto wage earners or onto passive investors?',
    'Distributional analysis of real estate professional claimants by income source, hours composition, and grouping elections.',
    'If the exception is captured mainly by high-income households with professional staff, the burden falls on lower-income working landlords and the beneficiary set changes. If it is broadly used by small operators, it is a genuine relief valve and lowers the extraction estimate.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(rep_exception_distributional_effect, empirical, 'Who actually clears the exception and who is left paying for it.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(irc_469_material_participation_kernel__strict_gatekeeper_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(irc__tr_t0, irc_469_material_participation_kernel__strict_gatekeeper_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(irc__tr_t8, irc_469_material_participation_kernel__strict_gatekeeper_reading, theater_ratio, 8, 0.2).
narrative_ontology:measurement(irc__tr_t16, irc_469_material_participation_kernel__strict_gatekeeper_reading, theater_ratio, 16, 0.26).
narrative_ontology:measurement(irc__tr_t24, irc_469_material_participation_kernel__strict_gatekeeper_reading, theater_ratio, 24, 0.32).
narrative_ontology:measurement(irc__tr_t32, irc_469_material_participation_kernel__strict_gatekeeper_reading, theater_ratio, 32, 0.37).
narrative_ontology:measurement(irc__tr_t40, irc_469_material_participation_kernel__strict_gatekeeper_reading, theater_ratio, 40, 0.42).

% Extraction over time
narrative_ontology:measurement(irc__be_t0, irc_469_material_participation_kernel__strict_gatekeeper_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(irc__be_t8, irc_469_material_participation_kernel__strict_gatekeeper_reading, base_extractiveness, 8, 0.38).
narrative_ontology:measurement(irc__be_t16, irc_469_material_participation_kernel__strict_gatekeeper_reading, base_extractiveness, 16, 0.45).
narrative_ontology:measurement(irc__be_t24, irc_469_material_participation_kernel__strict_gatekeeper_reading, base_extractiveness, 24, 0.52).
narrative_ontology:measurement(irc__be_t32, irc_469_material_participation_kernel__strict_gatekeeper_reading, base_extractiveness, 32, 0.57).
narrative_ontology:measurement(irc__be_t40, irc_469_material_participation_kernel__strict_gatekeeper_reading, base_extractiveness, 40, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(irc__su_t0, irc_469_material_participation_kernel__strict_gatekeeper_reading, suppression_requirement, 0, 0.45).
narrative_ontology:measurement(irc__su_t8, irc_469_material_participation_kernel__strict_gatekeeper_reading, suppression_requirement, 8, 0.52).
narrative_ontology:measurement(irc__su_t16, irc_469_material_participation_kernel__strict_gatekeeper_reading, suppression_requirement, 16, 0.58).
narrative_ontology:measurement(irc__su_t24, irc_469_material_participation_kernel__strict_gatekeeper_reading, suppression_requirement, 24, 0.62).
narrative_ontology:measurement(irc__su_t32, irc_469_material_participation_kernel__strict_gatekeeper_reading, suppression_requirement, 32, 0.65).
narrative_ontology:measurement(irc__su_t40, irc_469_material_participation_kernel__strict_gatekeeper_reading, suppression_requirement, 40, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(irc_469_material_participation_kernel__strict_gatekeeper_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(irc_469_material_participation_kernel__strict_gatekeeper_reading, irc_469_material_participation_kernel__strategic_shelter_reading).

% DUAL FORMULATION NOTE:
% Constraint family: irc_469_material_participation_kernel decomposes into strict_gatekeeper_reading (this story) and strategic_shelter_reading. The two readings share the statutory kernel but differ in what the numerical tests are for, so they carry different beneficiary/victim structures and different extractiveness: this reading treats the same text as an evidentiary gate with a narrow qualifying population, while the sibling treats it as an elective threshold. The readings are modeled as separate constraints because changing the reading changes who pays and who collects, which is exactly the kind of observable-dependence that requires decomposition rather than a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

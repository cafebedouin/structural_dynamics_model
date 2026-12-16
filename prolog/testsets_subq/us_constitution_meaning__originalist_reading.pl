% ============================================================================
% CONSTRAINT STORY: us_constitution_meaning__originalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_us_constitution_meaning__originalist_reading, []).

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
 *   constraint_id: us_constitution_meaning__originalist_reading
 *   human_readable: Originalist Constitutional Meaning: Ratification-Fixed Public Meaning as Judicial Constraint
 *   domain: legal/constitutional
 *
 * SUMMARY:
 *   A constitutional order in which the enacted text's meaning is fixed at
 *   ratification (and at each amendment) and judges are bound to the
 *   historical public meaning rather than to contemporary values. The reading
 *   treats the ratification-era public record as the authoritative semantic
 *   fact; contemporary circumstances matter only for how a fixed meaning is
 *   applied. Courts administer the criterion, historians and legal scholars
 *   supply the record, and the arrangement is justified as the only account
 *   that makes the Constitution binding law rather than a license for
 *   judicial policy. Its costs fall most directly on claimants whose
 *   constitutional protection has no ratification-era pedigree, and its
 *   benefits accrue to those who want the Constitution to constrain
 *   majorities and to the legal movement that built the method.
 *
 * KEY AGENTS:
 *   - federal_judiciary: institutional agenda-setter (institutional/constrained) - decides cases and administers the historical-meaning criterion
 *   - originalist_legal_movement: dual-positioned method-builder (organized/mobile) - produces scholarship, prepares nominees, argues cases, gains standing
 *   - counter_majoritarian_constraint_advocates: beneficiary (organized/mobile) - collect the legitimating theory and outcomes
 *   - rights_claimants_without_historical_support: primary payer (powerless/constrained) - bear the historical-proof burden
 *   - constitutional_historians: analytical observer (moderate/constrained) - supply and contest the historical record
 *   - unrepresented_at_ratification: excluded (powerless/trapped) - consent presumed, absent from the record
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(us_constitution_meaning__originalist_reading, 0.58).
domain_priors:suppression_score(us_constitution_meaning__originalist_reading, 0.78).
domain_priors:theater_ratio(us_constitution_meaning__originalist_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(us_constitution_meaning__originalist_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(us_constitution_meaning__originalist_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(us_constitution_meaning__originalist_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(us_constitution_meaning__originalist_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(us_constitution_meaning__originalist_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(us_constitution_meaning__originalist_reading, tangled_rope).
narrative_ontology:human_readable(us_constitution_meaning__originalist_reading, "Originalist Constitutional Meaning: Ratification-Fixed Public Meaning as Judicial Constraint").
narrative_ontology:topic_domain(us_constitution_meaning__originalist_reading, "legal/constitutional").

domain_priors:requires_active_enforcement(us_constitution_meaning__originalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(us_constitution_meaning__originalist_reading, 'cfd643c8-a82f-4b2e-81b1-ae16ca3a91c0').
narrative_ontology:cs_kernel_codification('cfd643c8-a82f-4b2e-81b1-ae16ca3a91c0', fixed_text).
narrative_ontology:cs_authority_grounding('cfd643c8-a82f-4b2e-81b1-ae16ca3a91c0', lineage).
narrative_ontology:cs_interpretation_layer_present('cfd643c8-a82f-4b2e-81b1-ae16ca3a91c0').
narrative_ontology:cs_reading_relation('cfd643c8-a82f-4b2e-81b1-ae16ca3a91c0', us_constitution_meaning__living_constitutionalist_reading, coexists_with).
narrative_ontology:cs_reading_relation('cfd643c8-a82f-4b2e-81b1-ae16ca3a91c0', us_constitution_meaning__positivist_reading, influences).
narrative_ontology:cs_axiom('cfd643c8-a82f-4b2e-81b1-ae16ca3a91c0', foundational, ratification_public_meaning_controls_constitutional_meaning).
narrative_ontology:cs_axiom_status(ratification_public_meaning_controls_constitutional_meaning, holdable).
narrative_ontology:cs_axiom_grounding('cfd643c8-a82f-4b2e-81b1-ae16ca3a91c0', ratification_public_meaning_controls_constitutional_meaning, conventional).
narrative_ontology:cs_axiom('cfd643c8-a82f-4b2e-81b1-ae16ca3a91c0', foundational, contemporary_attitudes_lack_interpretive_authority).
narrative_ontology:cs_axiom_status(contemporary_attitudes_lack_interpretive_authority, holdable).
narrative_ontology:cs_axiom_grounding('cfd643c8-a82f-4b2e-81b1-ae16ca3a91c0', contemporary_attitudes_lack_interpretive_authority, deontological).
narrative_ontology:cs_axiom('cfd643c8-a82f-4b2e-81b1-ae16ca3a91c0', secondary, framers_subjective_intent_is_the_interpretive_target).
narrative_ontology:cs_axiom_status(framers_subjective_intent_is_the_interpretive_target, overridden).
narrative_ontology:cs_axiom_grounding('cfd643c8-a82f-4b2e-81b1-ae16ca3a91c0', framers_subjective_intent_is_the_interpretive_target, conventional).
narrative_ontology:cs_reference_frame('cfd643c8-a82f-4b2e-81b1-ae16ca3a91c0', ratification_public_meaning_framework).
narrative_ontology:cs_drift_state('cfd643c8-a82f-4b2e-81b1-ae16ca3a91c0', contemporary_constitutional_practice, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('cfd643c8-a82f-4b2e-81b1-ae16ca3a91c0', '').
narrative_ontology:cs_kernel_id(us_constitution_meaning__originalist_reading, us_constitution_meaning).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(us_constitution_meaning__originalist_reading, counter_majoritarian_constraint_advocates).
narrative_ontology:constraint_beneficiary(us_constitution_meaning__originalist_reading, originalist_legal_movement).
narrative_ontology:constraint_victim(us_constitution_meaning__originalist_reading, rights_claimants_without_historical_support).
narrative_ontology:constraint_vindicates(us_constitution_meaning__originalist_reading, enacted_text_authority).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The judges who decide constitutional cases and must justify their conclusions in historical terms. They control what counts as the relevant ratification-era record, how much weight precedent receives, and which claims survive long enough to be decided on the merits. Their institutional authority is strongest when decisions read as compelled by the enacted text rather than by personal policy preference, so each judge is bound by a credibility constraint with the legal profession. Leaving the interpretive regime means giving up that legitimacy claim.
narrative_ontology:constraint_stakeholder(us_constitution_meaning__originalist_reading, federal_judiciary, agenda_setter,
    institutional, generational, constrained, national).

% A network of law professors, litigators, clerks, and advocacy organizations that builds originalist methodology, produces the historical scholarship, prepares judicial nominees, and argues the cases. Its members gain professional standing, appointments, and influence as the method becomes authoritative, and they can move between academia, government, and private practice.
narrative_ontology:constraint_stakeholder(us_constitution_meaning__originalist_reading, originalist_legal_movement, agenda_setter,
    organized, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(us_constitution_meaning__originalist_reading, originalist_legal_movement, beneficiary).

% Political and legal actors who want the Constitution to bind majorities and who see fixed historical meaning as the strongest available justification for unelected judges invalidating legislation. They collect the policy outcomes and the legitimating theory the regime produces without doing the daily interpretive work, and they can shift between litigation, electoral politics, and scholarship.
narrative_ontology:constraint_stakeholder(us_constitution_meaning__originalist_reading, counter_majoritarian_constraint_advocates, beneficiary,
    organized, generational, mobile, national).

% Individuals and groups seeking constitutional protection that has no ratification-era pedigree: dignity claims, modern equal protection, substantive due process, reproductive and sexual autonomy. They must establish historical support to be heard on the merits, and when the record is silent or adverse their claims fail regardless of contemporary consensus. They carry the cost of the historical-research burden, and the only exits are to abandon the claim or to pursue political channels.
narrative_ontology:constraint_stakeholder(us_constitution_meaning__originalist_reading, rights_claimants_without_historical_support, payer,
    powerless, biographical, constrained, national).

% Academic and professional historians who reconstruct ratification-era meanings, testify as experts, and file amicus briefs. Their work is indispensable to the method but is filtered through legal doctrine and cited selectively; they can move between courts, universities, and public commentary, but their findings carry no authority as findings.
narrative_ontology:constraint_stakeholder(us_constitution_meaning__originalist_reading, constitutional_historians, observer,
    moderate, biographical, constrained, national).

% People absent from the ratifying public of 1788 and of later amendment dates: women, enslaved and freed Black people, indigenous nations, the propertyless. Their consent is presumed by the fixed meaning while their interests were structurally missing from the record the method consults. Their descendants can contest meaning only through amendment or through claims phrased in the vocabulary of the era that excluded them; there is no exit from a meaning fixed at a moment they could not influence.
narrative_ontology:constraint_stakeholder(us_constitution_meaning__originalist_reading, unrepresented_at_ratification, excluded,
    powerless, generational, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(us_constitution_meaning__originalist_reading, originalist_legal_movement).
narrative_ontology:fixing_cost_class(us_constitution_meaning__originalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a single public criterion of constitutional meaning so that judges, legislators, and citizens can coordinate on what the enacted text authorizes without each generation re-opening foundational questions, and anchors judicial review in the ratification public's enacted consent rather than in the preferences of sitting judges.
% TRANSFER_FUNCTION: Moves interpretive authority from sitting judges' contemporary values to a historically reconstructed ratification-era public meaning, certified by legal historians and originalist practitioners; the practical effect is to shift the burden of proof onto claimants seeking constitutional protection and to allocate outcomes toward the arrangement encoded at ratification as amended.
% ABSENT_VOICES: The unrepresented at ratification - women, enslaved and freed Black people, indigenous nations, the propertyless - whose consent the fixed meaning presumes and whose descendants can re-enter only through Article V or litigation. Historians whose evidence contests determinacy are heard but selectively cited.
% DISAPPEARANCE_RATIONALE: If the constraint vanished overnight, a large body of doctrine organized around historical evidence, the amendment system's justification, and the judiciary's legitimacy story would reorganize: courts would default to living-constitutionalist or positivist deference accounts, the historical-evidence practice in litigation would collapse, and the counter-majoritarian justification for judicial review would have to be re-founded.
% FOUNDING_PROBLEM: Judicial review of an enacted text creates an agency problem: life-tenured judges can substitute their own values for the law, and a constitution that means whatever judges say is not binding law. Originalism was built to give judges a criterion that is public, checkable, and grounded in enacted consent.
% FOUNDING_PROBLEM_CORROBORATION: No one outside the benefiting set attests that the arrangement solves the problem it was built for. Living-constitutionalist and positivist critics concede the agency problem is real but argue that historical meaning is indeterminate and that originalist judges exercise discretion in selecting history; constitutional historians likewise attest that the ratification-era record rarely determines modern questions. The originalist legal movement attests the problem is solved, but it is a beneficiary.
narrative_ontology:disappearance_verdict(us_constitution_meaning__originalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(us_constitution_meaning__originalist_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(us_constitution_meaning__originalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(us_constitution_meaning__originalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(us_constitution_meaning__originalist_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(us_constitution_meaning__originalist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(us_constitution_meaning__originalist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(us_constitution_meaning__originalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.58: the method does real coordinating work (a public criterion of meaning, predictability, a check on judicial will) while systematically shifting the burden of historical proof onto claimants and locking in outcomes encoded at ratification. Suppression is higher, 0.78, because persistence depends on active enforcement: judicial appointments, reversal of non-conforming decisions, doctrinal gates that keep claims from being heard, and the professional cost of departing from the method. Theater is moderate, 0.34: a genuine historical-inquiry function coexists with performative citation of history that ratifies pre-existing conclusions. Accessibility collapse is 0.62 and resistance 0.58: amendment and interpretive re-argument remain available, and the regime is actively contested. The temporal series runs on a single shared grid (0, 6, 12, 18, 24, 30) so every tracked metric is authored at every examined point; it models consolidation from a marginal academic position to an authoritative method, with the enforcement requirement rising fastest.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the regime looks like a rule-of-law achievement: a checkable public standard replacing unconstrained discretion. From the payer seat the same structure looks like an evidentiary trap: a claim's fate depends on whether eighteenth- or nineteenth-century sources happen to protect it, and the historical record was produced by people who excluded the claimant's ancestors. The historian's seat sees a third picture: indispensable but non-authoritative expertise, cited selectively. The engine computes these divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   counter_majoritarian_constraint_advocates are declared beneficiaries: they collect the legitimating theory and the outcomes, and their mobile exit (they can move between litigation, politics, and scholarship) places them near the beneficiary end. rights_claimants_without_historical_support are declared victims: they pay the historical-proof cost, bear adverse outcomes, and cannot exit except by abandoning the claim, so their constrained exit places them near the target end. The originalist legal movement is dual-positioned: it administers the method and collects professional and institutional gains. The federal judiciary administers the criterion without being declared beneficiary or victim; individual judges bear the credibility constraint. The unrepresented at ratification are excluded rather than coordinated: their consent is presumed by the fixed meaning but they were absent from the record.
 *
 * MANDATROPHY ANALYSIS:
 *   The R5 interview keeps this from being read as either pure coordination or pure extraction. The founding problem - judicial agency under an enacted text - is attested as live by critics as well as by beneficiaries, but the solution's success is attested only by beneficiaries. The mismatch check matters: the founding problem is not dead, so no capture/zombie flag is warranted; the open question is whether the historical-inquiry function is being maintained or theatrically invoked.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer,
    'This constraint is one reading of the us_constitution_meaning kernel; where do the sibling readings disagree, and what would change structurally if a sibling reading were adopted?',
    'Compare the three readings directly: the living_constitutionalist_reading relocates authority to evolving application under enduring principles, while the positivist_reading relocates it to formal enactment and institutional practice. The disagreement is located at the semantic fact of ratification-era public meaning and at who is authorized to determine it.',
    'If the disagreement is really about authority rather than meaning, the originalist reading''s beneficiary and victim structure would shift toward the judiciary and away from counter-majoritarian advocates.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_committer, conceptual, 'Kernel-level disagreement among the three readings of us_constitution_meaning.').

omega_variable(
    historical_determinacy,
    'Is ratification-era public meaning determinate enough to constrain judges, or does the historical record underdetermine modern questions so that discretion re-enters through the selection of evidence?',
    'Independent coding of originalist opinions against the sources they cite, testing whether the cited record actually discriminates between the chosen outcome and its alternatives.',
    'If indeterminate, the coordination function is weaker than claimed and the extractive character stronger; if determinate, the reverse.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(historical_determinacy, empirical, 'Whether historical public meaning constrains outcomes or rationalizes them.').

omega_variable(
    beneficiary_capture,
    'Does the constraint serve counter-majoritarian coordination broadly, or does it concentrate benefits in the originalist legal movement and aligned political coalitions?',
    'Compare the distribution of outcomes across rights claimants and the distribution of institutional gains across the legal movement against a counterfactual living-constitutionalist baseline.',
    'If concentrated, the coordination story is partly cover and the seat classifications shift toward extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_capture, empirical, 'Whether the constraint''s gains are diffuse coordination benefits or concentrated.').

omega_variable(
    suppression_mechanism,
    'Is the suppression of non-originalist outcomes structural (reversal, doctrinal gates, evidentiary burdens) or internalized (judges and litigants pre-emptively conform because the method is treated as the only legitimate one)?',
    'Track self-censorship indicators: claims avoided or not raised, opinions that reach a result without historical analysis, and the career consequences of judges who depart from the method.',
    'If internalized, the effective suppression is higher than the structural measure suggests and persists even where formal barriers are relaxed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, empirical, 'Structural versus internalized suppression of non-originalist outcomes.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(us_constitution_meaning__originalist_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(us_c_tr_t0, us_constitution_meaning__originalist_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(us_c_tr_t6, us_constitution_meaning__originalist_reading, theater_ratio, 6, 0.22).
narrative_ontology:measurement(us_c_tr_t12, us_constitution_meaning__originalist_reading, theater_ratio, 12, 0.26).
narrative_ontology:measurement(us_c_tr_t18, us_constitution_meaning__originalist_reading, theater_ratio, 18, 0.29).
narrative_ontology:measurement(us_c_tr_t24, us_constitution_meaning__originalist_reading, theater_ratio, 24, 0.32).
narrative_ontology:measurement(us_c_tr_t30, us_constitution_meaning__originalist_reading, theater_ratio, 30, 0.34).

% Extraction over time
narrative_ontology:measurement(us_c_be_t0, us_constitution_meaning__originalist_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(us_c_be_t6, us_constitution_meaning__originalist_reading, base_extractiveness, 6, 0.36).
narrative_ontology:measurement(us_c_be_t12, us_constitution_meaning__originalist_reading, base_extractiveness, 12, 0.43).
narrative_ontology:measurement(us_c_be_t18, us_constitution_meaning__originalist_reading, base_extractiveness, 18, 0.48).
narrative_ontology:measurement(us_c_be_t24, us_constitution_meaning__originalist_reading, base_extractiveness, 24, 0.54).
narrative_ontology:measurement(us_c_be_t30, us_constitution_meaning__originalist_reading, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(us_c_su_t0, us_constitution_meaning__originalist_reading, suppression_requirement, 0, 0.42).
narrative_ontology:measurement(us_c_su_t6, us_constitution_meaning__originalist_reading, suppression_requirement, 6, 0.5).
narrative_ontology:measurement(us_c_su_t12, us_constitution_meaning__originalist_reading, suppression_requirement, 12, 0.58).
narrative_ontology:measurement(us_c_su_t18, us_constitution_meaning__originalist_reading, suppression_requirement, 18, 0.66).
narrative_ontology:measurement(us_c_su_t24, us_constitution_meaning__originalist_reading, suppression_requirement, 24, 0.72).
narrative_ontology:measurement(us_c_su_t30, us_constitution_meaning__originalist_reading, suppression_requirement, 30, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(us_constitution_meaning__originalist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(us_constitution_meaning__originalist_reading, us_constitution_meaning__living_constitutionalist_reading).
narrative_ontology:affects_constraint(us_constitution_meaning__originalist_reading, us_constitution_meaning__positivist_reading).

% DUAL FORMULATION NOTE:
% The us_constitution_meaning kernel is decomposed into three readings. This originalist reading fixes meaning at ratification; the living-constitutionalist reading keeps principles enduring while application evolves; the positivist reading grounds validity in formal enactment and institutional authority. Each reading has its own beneficiaries, victims, and metrics, so they are separate constraints rather than one constraint seen from several angles.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

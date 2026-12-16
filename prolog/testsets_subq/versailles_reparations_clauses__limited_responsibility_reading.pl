% ============================================================================
% CONSTRAINT STORY: versailles_reparations_clauses__limited_responsibility_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_versailles_reparations_clauses__limited_responsibility_reading, []).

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
 *   constraint_id: versailles_reparations_clauses__limited_responsibility_reading
 *   human_readable: Versailles Reparations Settlement (Limited-Responsibility Reading)
 *   domain: international_relations/legal_history/political_economy
 *
 * SUMMARY:
 *   The Treaty of Versailles made Germany liable for war damages in Article
 *   231 and then, in Article 234 and the Annexes, gave it a right to be heard
 *   on its capacity to pay. This story is the limited-responsibility reading
 *   of that kernel: Article 231 is a liability formula that fixes the legal
 *   basis of the claim without establishing a moral verdict, and the payment
 *   obligation is bounded by what the German economy can actually transfer.
 *   On this reading the 1921 London Schedule was an unsustainable claim, and
 *   the Dawes (1924), Young (1929) and Lausanne (1932) revisions were not
 *   collapses of the settlement but the working-out of the treaty's own
 *   capacity clause. The reading is contested: the punitive-liability reading
 *   holds that Article 231 carries moral responsibility for the war and
 *   grounds a quasi-unlimited claim, and the repudiation reading holds that a
 *   treaty imposed under duress obligates nothing. The metrics are authored
 *   independently of the claim: they describe a regime that was substantially
 *   extractive and coercive during its enforcement era while genuinely
 *   coordinating the settlement of inter-state debt and the financing of
 *   reconstruction.
 *
 * KEY AGENTS:
 *   - german_foreign_ministry: beneficiary of downward revision (institutional/constrained) â converts capacity arguments into schedule cuts
 *   - german_heavy_industry: beneficiary (organized/mobile) â debts extinguished by inflation, assets financed by Dawes loans
 *   - us_dawes_loan_banks: beneficiary (institutional/arbitrage) â underwrites the annuity circuit, exits when it stops paying
 *   - reparation_commission: agenda setter (institutional/constrained) â administers accounts, deliveries, and default findings
 *   - french_treasury: payer and secondary agenda setter (institutional/constrained) â receives annuities, bears collection costs
 *   - british_treasury: payer (institutional/constrained) â creditor squeezed between reparations and its own US debt
 *   - devastated_region_residents: payer (powerless/trapped) â reconstruction financed by the receipts, no seat in negotiations
 *   - german_middle_class_savers: payer (powerless/trapped) â absorb the internal transfer and the 1923 inflation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(versailles_reparations_clauses__limited_responsibility_reading, 0.68).
domain_priors:suppression_score(versailles_reparations_clauses__limited_responsibility_reading, 0.72).
domain_priors:theater_ratio(versailles_reparations_clauses__limited_responsibility_reading, 0.28).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(versailles_reparations_clauses__limited_responsibility_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(versailles_reparations_clauses__limited_responsibility_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(versailles_reparations_clauses__limited_responsibility_reading, theater_ratio, 0.28).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(versailles_reparations_clauses__limited_responsibility_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(versailles_reparations_clauses__limited_responsibility_reading, resistance, 0.78).

% --- Constraint claim ---
narrative_ontology:constraint_claim(versailles_reparations_clauses__limited_responsibility_reading, tangled_rope).
narrative_ontology:human_readable(versailles_reparations_clauses__limited_responsibility_reading, "Versailles Reparations Settlement (Limited-Responsibility Reading)").
narrative_ontology:topic_domain(versailles_reparations_clauses__limited_responsibility_reading, "international_relations/legal_history/political_economy").

domain_priors:requires_active_enforcement(versailles_reparations_clauses__limited_responsibility_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(versailles_reparations_clauses__limited_responsibility_reading, '1ccf1c5a-85a6-4aa5-875d-ffdd552c96e1').
narrative_ontology:cs_kernel_codification('1ccf1c5a-85a6-4aa5-875d-ffdd552c96e1', fixed_text).
narrative_ontology:cs_authority_grounding('1ccf1c5a-85a6-4aa5-875d-ffdd552c96e1', extraction).
narrative_ontology:cs_interpretation_layer_present('1ccf1c5a-85a6-4aa5-875d-ffdd552c96e1').
narrative_ontology:cs_reading_relation('1ccf1c5a-85a6-4aa5-875d-ffdd552c96e1', versailles_reparations_clauses__punitive_liability_reading, coexists_with).
narrative_ontology:cs_reading_relation('1ccf1c5a-85a6-4aa5-875d-ffdd552c96e1', versailles_reparations_clauses__repudiation_reading, influences).
narrative_ontology:cs_axiom('1ccf1c5a-85a6-4aa5-875d-ffdd552c96e1', foundational, article_231_is_liability_formula_not_moral_judgment).
narrative_ontology:cs_axiom_status(article_231_is_liability_formula_not_moral_judgment, holdable).
narrative_ontology:cs_axiom_grounding('1ccf1c5a-85a6-4aa5-875d-ffdd552c96e1', article_231_is_liability_formula_not_moral_judgment, conventional).
narrative_ontology:cs_axiom('1ccf1c5a-85a6-4aa5-875d-ffdd552c96e1', foundational, reparations_bounded_by_german_capacity_to_pay).
narrative_ontology:cs_axiom_status(reparations_bounded_by_german_capacity_to_pay, holdable).
narrative_ontology:cs_axiom_grounding('1ccf1c5a-85a6-4aa5-875d-ffdd552c96e1', reparations_bounded_by_german_capacity_to_pay, empirically_contingent).
narrative_ontology:cs_axiom('1ccf1c5a-85a6-4aa5-875d-ffdd552c96e1', secondary, schedule_revision_preserves_rather_than_voids_the_obligation).
narrative_ontology:cs_axiom_status(schedule_revision_preserves_rather_than_voids_the_obligation, holdable).
narrative_ontology:cs_axiom_grounding('1ccf1c5a-85a6-4aa5-875d-ffdd552c96e1', schedule_revision_preserves_rather_than_voids_the_obligation, instrumental).
narrative_ontology:cs_reference_frame('1ccf1c5a-85a6-4aa5-875d-ffdd552c96e1', capacity_bounded_legal_liability).
narrative_ontology:cs_drift_state('1ccf1c5a-85a6-4aa5-875d-ffdd552c96e1', london_schedule_1921, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('1ccf1c5a-85a6-4aa5-875d-ffdd552c96e1', '').
narrative_ontology:cs_kernel_id(versailles_reparations_clauses__limited_responsibility_reading, versailles_reparations_clauses).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(versailles_reparations_clauses__limited_responsibility_reading, german_foreign_ministry).
narrative_ontology:constraint_beneficiary(versailles_reparations_clauses__limited_responsibility_reading, german_heavy_industry).
narrative_ontology:constraint_beneficiary(versailles_reparations_clauses__limited_responsibility_reading, us_dawes_loan_banks).
narrative_ontology:constraint_victim(versailles_reparations_clauses__limited_responsibility_reading, french_treasury).
narrative_ontology:constraint_victim(versailles_reparations_clauses__limited_responsibility_reading, british_treasury).
narrative_ontology:constraint_victim(versailles_reparations_clauses__limited_responsibility_reading, devastated_region_residents).
narrative_ontology:constraint_victim(versailles_reparations_clauses__limited_responsibility_reading, german_middle_class_savers).
narrative_ontology:constraint_vindicates(versailles_reparations_clauses__limited_responsibility_reading, transfer_problem_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Conducts the treaty's reparations diplomacy: protests the capacity gap, petitions the Reparation Commission, negotiates at Wiesbaden and London, and after 1922 pursues fulfillment and then revision. Every downward revision strengthens its hand against the Allied governments and weakens the domestic repudiation camp. It cannot leave the obligation; it can only argue about its size.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__limited_responsibility_reading, german_foreign_ministry, beneficiary,
    institutional, generational, constrained, national).

% Owns the Ruhr and Rhenish mines and mills. Delivers coal and goods in kind under the treaty while the 1923 inflation extinguishes its domestic debts, and the Dawes settlement mortgages its assets on terms its representatives help negotiate. Capital moves abroad when politics turn; the firms survive whichever government is in power.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__limited_responsibility_reading, german_heavy_industry, beneficiary,
    organized, biographical, mobile, continental).

% Syndicate the German loans that fund the annuity payments. They lend only where the payment stream is legally protected, so they have an interest in the machinery being orderly rather than in its being either maximal or cancelled. They can withdraw from the market at short notice, and after 1929 they do.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__limited_responsibility_reading, us_dawes_loan_banks, beneficiary,
    institutional, biographical, arbitrage, global).

% Sits in Paris as the treaty's administrator of payment accounts, coal deliveries, and default determinations. Its members are the creditor governments, and its capacity findings are what German representatives petition. It can declare default; whether it can enforce beyond that depends on the governments it serves.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__limited_responsibility_reading, reparation_commission, agenda_setter,
    institutional, generational, constrained, continental).

% Finances reconstruction of the devastated departments against the reparations claim. It receives annuities and deliveries, presses for the maximum, and carries the cost of the occupying authority. After the Ruhr it watches receipts fall below the cost of collection and must reconcile itself to schedules it never accepts in principle.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__limited_responsibility_reading, french_treasury, payer,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(versailles_reparations_clauses__limited_responsibility_reading, french_treasury, agenda_setter).

% Holds inter-Allied claims against France and Belgium and war debt to the United States. It wants reparations paid but wants European trade restored more, and argues that a broken German economy damages Britain more than a full claim helps. Its receipts are small against its own debt service, and it is squeezed from both sides.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__limited_responsibility_reading, british_treasury, payer,
    institutional, generational, constrained, global).

% Lived through the occupation and the destruction of the northern departments and of Belgian towns. Rebuilding depends on reparations receipts reaching local reconstruction councils. They hold no seat on the Reparation Commission and no voice in revision negotiations, which are conducted in capitals far from them.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__limited_responsibility_reading, devastated_region_residents, payer,
    powerless, generational, trapped, regional).

% Hold rents, mortgages, and savings in marks. They bear the internal transfers the German state raises to meet the annuities, and in 1923 they lose the value of their holdings to the inflation. The 1924 stabilization restores the currency at a rate that does not restore them, and the annuity continues to be collected.
narrative_ontology:constraint_stakeholder(versailles_reparations_clauses__limited_responsibility_reading, german_middle_class_savers, payer,
    powerless, biographical, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(versailles_reparations_clauses__limited_responsibility_reading, french_treasury).
narrative_ontology:fixing_cost_class(versailles_reparations_clauses__limited_responsibility_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Consolidates the reconstruction and war-debt claims of the Allied governments against Germany into one administrable, negotiable schedule, so that creditor treasuries can fund rebuilding and service their inter-Allied debts without re-fighting the war or maintaining a permanent occupation.
% TRANSFER_FUNCTION: Moves gold, foreign exchange, coal, ships, and industrial goods from German taxpayers and producers to Allied treasuries and reconstruction authorities; after 1924 it also moves American loan capital into Germany and the annuity back out to the creditors.
% ABSENT_VOICES: The German public had no seat at the treaty negotiations and its elected representatives were admitted only to payment discussions; residents of the devastated regions never sat on the Reparation Commission, which is composed entirely of creditor governments; German savers and wage-earners enter the discussions only as a capacity figure. Those who would have objected to the level of the claim, and those who would have objected to the level of the revision, were both outside the room.
% DISAPPEARANCE_RATIONALE: If the reparations obligation had vanished in 1921, French and Belgian reconstruction would have needed immediate domestic or American financing, the Ruhr occupation would not have occurred, and the German inflation and stabilization would have taken a different course. The parties reorganized around the schedules, the occupying armies, and the loan markets, and all of those would have had to be arranged differently.
% FOUNDING_PROBLEM: How to fund the reconstruction of northern France and Belgium and service inter-Allied war debts after a total war, without a second war or an indefinite occupation.
% FOUNDING_PROBLEM_CORROBORATION: Corroborated from outside the German beneficiary set by the Dawes Committee's report (1924), which made German capacity the basis of the schedule, and by the Young Committee (1929), which reduced it again; British Treasury and Balfour Note reasoning separately attests that reparations were tied to inter-Allied debt. German Foreign Ministry memoranda and industrialists attest it from inside the beneficiary set. The French Treasury disputes the status, attesting that the reconstruction problem remained live and unmet and that the revisions were a failure of enforcement rather than a resolution of the problem.
narrative_ontology:disappearance_verdict(versailles_reparations_clauses__limited_responsibility_reading, world_rearranges).
narrative_ontology:founding_problem_status(versailles_reparations_clauses__limited_responsibility_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(versailles_reparations_clauses__limited_responsibility_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(versailles_reparations_clauses__limited_responsibility_reading, 'none', 1).
narrative_ontology:epsilon_provenance(versailles_reparations_clauses__limited_responsibility_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(versailles_reparations_clauses__limited_responsibility_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(versailles_reparations_clauses__limited_responsibility_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(versailles_reparations_clauses__limited_responsibility_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored separately. The claim is tangled_rope: the arrangement has a real coordination function (consolidating and financing reconstruction and inter-Allied debt) and a real asymmetric extraction (claims beyond capacity, enforced by sanctions and occupation). Extractiveness is 0.68 and suppression 0.72, measured for the enforcement era 1921-24 rather than for the end state, because the arrangement's structure is fully expressed there. The measurement series runs on one shared six-point grid (1919, 1921, 1923, 1924, 1929, 1932) so every metric is authored at every point. Extraction peaks in 1923 at 0.82, when passive resistance and hyperinflation coincided with the Ruhr occupation, then falls as schedules are revised: 0.58 at Dawes, 0.45 at Young, 0.22 at Lausanne. The suppression_requirement series tracks enforcement capacity: 0.20 in 1919, 0.55 at the London ultimatum, 0.90 during the Ruhr, 0.40 after Dawes, 0.08 after the Hoover moratorium and Lausanne. Theater ratio rises through the Dawes period because the annuity was increasingly funded by loans rather than by German production, so the appearance of payment was maintained by a credit circuit that worked only while lending continued; it falls at Lausanne when the pretense is dropped. Resistance is high (0.78) because German passive resistance, repudiation politics, and inflation financing were sustained and deliberate, and because the French position resisted revision in turn.
 *
 * PERSPECTIVAL GAP:
 *   The same structure reads differently by seat. From the creditor treasury's seat it is a debt collection that is persistently underpaid; from the German foreign ministry's seat it is a claim that can only be negotiated downward; from the devastated regions it is a promise that never arrives intact; from German heavy industry it is a burden that the inflation dissolved. The engine computes these divergences from role, power, and exit options; the story records only the structural positions.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the German Foreign Ministry (gains negotiating leverage from every downward revision), German heavy industry (debts extinguished in 1923, assets financed by Dawes loans), and the Dawes loan underwriters (fees and interest on a protected payment stream). Victims: the French and British treasuries (creditors whose receipts fall below their claims), residents of the devastated regions (reconstruction financed by those receipts), and German middle-class savers (who bear the internal transfer and lose their holdings to the inflation). The creditor treasuries are dual-positioned: France enforces the treaty and receives its payments, so it is authored as payer with an agenda_setter secondary role rather than as a pure beneficiary. One override is declared: the organized power atom is set to d = 0.25 rather than the near-zero the derivation would give a beneficiary with mobile exit, because German heavy industry also carried coal and goods deliveries and became mortgaged to the Dawes annuity.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's founding problem is contested rather than dead, so no capture flag is asserted here. Reconstruction was substantially financed by the 1930s and the war-debt question was settled by default, but the transfer problem the regime was built around is still live in sovereign-debt practice. The classification prevents mislabeling in both directions: reading the regime as pure extraction would miss the genuine coordination it performed in settling inter-state debt and financing reconstruction, while reading it as pure coordination would miss that the claims exceeded capacity and were enforced by occupation. Attribution of the 1923 inflation is genuinely uncertain, which is why it is carried as an omega rather than resolved in the metrics.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its siblings located: in the semantics of Article 231, or in the capacity procedure of Article 234?',
    'Comparative reading of the treaty text and of the Reparation Commission''s practice: whether Article 231 was ever treated as an independent basis for a claim that Article 234 could not cut down.',
    'If Article 231 is only a liability formula and Article 234 governs the amount, the limited-responsibility reading is textually best supported; if Article 231 carries independent moral weight, the punitive reading gains and this reading''s beneficiary set is smaller than claimed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Whether the kernel''s contested element is Article 231''s semantics or Article 234''s capacity procedure.').

omega_variable(
    sibling_delta_structural,
    'What would the sibling readings change structurally if adopted?',
    'Generate the sibling stories and compare victim sets: the punitive reading makes German taxpayers the sole victim set and the Allied treasuries the sole beneficiary set; the repudiation reading makes the obligation void and the creditors the victims of a non-existent claim; this reading splits the victim set across both sides.',
    'If the punitive reading''s structure is correct, this reading''s German beneficiaries are misclassified and extraction is higher; if the repudiation reading''s structure is correct, the coordination function is cover and the type moves toward extraction without coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_delta_structural, conceptual, 'Structural delta between this reading and its sibling readings.').

omega_variable(
    hyperinflation_attribution,
    'Was the 1923 hyperinflation caused by the reparations obligation or chosen by German elites as a resistance strategy?',
    'Fiscal and monetary analysis of Reichsbank discount policy and of passive-resistance financing, compared against the reparations share of the deficit.',
    'If it was primarily a resistance strategy, the extraction borne by German savers is substantially self-inflicted by their own elites and the constraint''s extraction on German payers is lower than the transfer record suggests; if it was obligation-driven, the obligation is the direct cause and extraction rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(hyperinflation_attribution, empirical, 'Attribution of the 1923 inflation between the obligation and German resistance policy.').

omega_variable(
    net_transfer_direction,
    'In the Dawes-Young era, did resources actually move to the Allies, or did American credit recycle to Germany?',
    'Balance-of-payments accounting of the 1924-1931 flows, net of loan capital and short-term deposits.',
    'If the net flow was to Germany, this reading''s reduced-compensation claim is even stronger and the Allied creditors are the primary victims; if the net flow went to the Allies, the downward-revision claim is weaker.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(net_transfer_direction, empirical, 'Direction of the net transfer under the Dawes and Young plans.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(versailles_reparations_clauses__limited_responsibility_reading, 1919, 1932).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vers_tr_t1919, versailles_reparations_clauses__limited_responsibility_reading, theater_ratio, 1919, 0.15).
narrative_ontology:measurement(vers_tr_t1921, versailles_reparations_clauses__limited_responsibility_reading, theater_ratio, 1921, 0.25).
narrative_ontology:measurement(vers_tr_t1923, versailles_reparations_clauses__limited_responsibility_reading, theater_ratio, 1923, 0.3).
narrative_ontology:measurement(vers_tr_t1924, versailles_reparations_clauses__limited_responsibility_reading, theater_ratio, 1924, 0.45).
narrative_ontology:measurement(vers_tr_t1929, versailles_reparations_clauses__limited_responsibility_reading, theater_ratio, 1929, 0.6).
narrative_ontology:measurement(vers_tr_t1932, versailles_reparations_clauses__limited_responsibility_reading, theater_ratio, 1932, 0.4).

% Extraction over time
narrative_ontology:measurement(vers_be_t1919, versailles_reparations_clauses__limited_responsibility_reading, base_extractiveness, 1919, 0.45).
narrative_ontology:measurement(vers_be_t1921, versailles_reparations_clauses__limited_responsibility_reading, base_extractiveness, 1921, 0.68).
narrative_ontology:measurement(vers_be_t1923, versailles_reparations_clauses__limited_responsibility_reading, base_extractiveness, 1923, 0.82).
narrative_ontology:measurement(vers_be_t1924, versailles_reparations_clauses__limited_responsibility_reading, base_extractiveness, 1924, 0.58).
narrative_ontology:measurement(vers_be_t1929, versailles_reparations_clauses__limited_responsibility_reading, base_extractiveness, 1929, 0.45).
narrative_ontology:measurement(vers_be_t1932, versailles_reparations_clauses__limited_responsibility_reading, base_extractiveness, 1932, 0.22).

% Suppression requirement over time
narrative_ontology:measurement(vers_su_t1919, versailles_reparations_clauses__limited_responsibility_reading, suppression_requirement, 1919, 0.2).
narrative_ontology:measurement(vers_su_t1921, versailles_reparations_clauses__limited_responsibility_reading, suppression_requirement, 1921, 0.55).
narrative_ontology:measurement(vers_su_t1923, versailles_reparations_clauses__limited_responsibility_reading, suppression_requirement, 1923, 0.9).
narrative_ontology:measurement(vers_su_t1924, versailles_reparations_clauses__limited_responsibility_reading, suppression_requirement, 1924, 0.4).
narrative_ontology:measurement(vers_su_t1929, versailles_reparations_clauses__limited_responsibility_reading, suppression_requirement, 1929, 0.25).
narrative_ontology:measurement(vers_su_t1932, versailles_reparations_clauses__limited_responsibility_reading, suppression_requirement, 1932, 0.08).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(versailles_reparations_clauses__limited_responsibility_reading, resource_allocation).
narrative_ontology:affects_constraint(versailles_reparations_clauses__limited_responsibility_reading, versailles_reparations_clauses__punitive_liability_reading).
narrative_ontology:affects_constraint(versailles_reparations_clauses__limited_responsibility_reading, versailles_reparations_clauses__repudiation_reading).

% DUAL FORMULATION NOTE:
% Constraint family: the Versailles reparations kernel decomposed into three readings. This story is the limited-responsibility reading; it shares the treaty text with the punitive-liability and repudiation readings but assigns a different referent to Article 231 and a different victim set, so its extraction value is authored against the same standing arrangement by different lights.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(versailles_reparations_clauses__limited_responsibility_reading, organized, 0.25).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

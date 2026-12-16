% ============================================================================
% CONSTRAINT STORY: equality_clause_scope__restrictive_originalist
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_equality_clause_scope__restrictive_originalist, []).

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
 *   constraint_id: equality_clause_scope__restrictive_originalist
 *   human_readable: Equality Clause Scope (Restrictive Originalist Reading)
 *   domain: constitutional_law/political_philosophy/civil_rights_history
 *
 * SUMMARY:
 *   The equality clause is a single persisting constitutional commitment read
 *   differently by different parties. This story instantiates the
 *   restrictive_originalist reading: equality, as the 18th-century social
 *   contract understood it, applies to propertied white male political
 *   actors, so franchise and rights claims outside that class or domain
 *   require a separate constitutional basis, normally an amendment, and the
 *   legitimacy threshold for expansion is high. The constraint is the
 *   equality clause's operative scope as an authoritative interpretive
 *   commitment; its referent is that arrangement, not the reading's preferred
 *   alternative. The claim and the metrics are authored independently: the
 *   constraint is claimed as a hybrid coordination/extraction structure, and
 *   the metrics describe substantial extraction under active enforcement.
 *
 * KEY AGENTS:
 *   - propertied_white_male_electorate: founding beneficiary (powerful/arbitrage)
 *   - interpretive_judiciary: agenda setter (institutional/constrained)
 *   - expansive_rights_claimants: contemporary beneficiary (organized/constrained)
 *   - democratic_majorities: payer (organized/constrained)
 *   - associational_dissenters: payer (organized/constrained)
 *   - enslaved_persons: founding payer (powerless/trapped)
 *   - women_under_coverture: founding payer (powerless/identity_locked)
 *   - amendment_coalitions: excluded (organized/constrained)
 *   - comparative_constitutional_scholars: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(equality_clause_scope__restrictive_originalist, 0.6).
domain_priors:suppression_score(equality_clause_scope__restrictive_originalist, 0.58).
domain_priors:theater_ratio(equality_clause_scope__restrictive_originalist, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(equality_clause_scope__restrictive_originalist, extractiveness, 0.6).
narrative_ontology:constraint_metric(equality_clause_scope__restrictive_originalist, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(equality_clause_scope__restrictive_originalist, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(equality_clause_scope__restrictive_originalist, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(equality_clause_scope__restrictive_originalist, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(equality_clause_scope__restrictive_originalist, tangled_rope).
narrative_ontology:human_readable(equality_clause_scope__restrictive_originalist, "Equality Clause Scope (Restrictive Originalist Reading)").
narrative_ontology:topic_domain(equality_clause_scope__restrictive_originalist, "constitutional_law/political_philosophy/civil_rights_history").

domain_priors:requires_active_enforcement(equality_clause_scope__restrictive_originalist).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(equality_clause_scope__restrictive_originalist, '64f1a654-a78e-4cb8-854a-6faf98e79ad0').
narrative_ontology:cs_kernel_codification('64f1a654-a78e-4cb8-854a-6faf98e79ad0', fixed_text).
narrative_ontology:cs_authority_grounding('64f1a654-a78e-4cb8-854a-6faf98e79ad0', lineage).
narrative_ontology:cs_interpretation_layer_present('64f1a654-a78e-4cb8-854a-6faf98e79ad0').
narrative_ontology:cs_reading_relation('64f1a654-a78e-4cb8-854a-6faf98e79ad0', equality_clause_scope__expansive_universalist, forecloses).
narrative_ontology:cs_reading_relation('64f1a654-a78e-4cb8-854a-6faf98e79ad0', equality_clause_scope__progressive_textualist, coexists_with).
narrative_ontology:cs_axiom('64f1a654-a78e-4cb8-854a-6faf98e79ad0', foundational, founding_public_meaning_fixes_equality_scope).
narrative_ontology:cs_axiom_status(founding_public_meaning_fixes_equality_scope, holdable).
narrative_ontology:cs_axiom_grounding('64f1a654-a78e-4cb8-854a-6faf98e79ad0', founding_public_meaning_fixes_equality_scope, empirically_contingent).
narrative_ontology:cs_axiom('64f1a654-a78e-4cb8-854a-6faf98e79ad0', foundational, amendment_precedes_universal_application).
narrative_ontology:cs_axiom_status(amendment_precedes_universal_application, holdable).
narrative_ontology:cs_axiom_grounding('64f1a654-a78e-4cb8-854a-6faf98e79ad0', amendment_precedes_universal_application, conventional).
narrative_ontology:cs_reference_frame('64f1a654-a78e-4cb8-854a-6faf98e79ad0', founding_social_contract_equality).
narrative_ontology:cs_drift_state('64f1a654-a78e-4cb8-854a-6faf98e79ad0', contemporary_judicial_supremacy, gap(practice_drift, severe, true)).
narrative_ontology:cs_created_at('64f1a654-a78e-4cb8-854a-6faf98e79ad0', '').
narrative_ontology:cs_kernel_id(equality_clause_scope__restrictive_originalist, equality_clause_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(equality_clause_scope__restrictive_originalist, interpretive_judiciary).
narrative_ontology:constraint_beneficiary(equality_clause_scope__restrictive_originalist, expansive_rights_claimants).
narrative_ontology:constraint_beneficiary(equality_clause_scope__restrictive_originalist, propertied_white_male_electorate).
narrative_ontology:constraint_victim(equality_clause_scope__restrictive_originalist, democratic_majorities).
narrative_ontology:constraint_victim(equality_clause_scope__restrictive_originalist, associational_dissenters).
narrative_ontology:constraint_victim(equality_clause_scope__restrictive_originalist, enslaved_persons).
narrative_ontology:constraint_victim(equality_clause_scope__restrictive_originalist, women_under_coverture).
narrative_ontology:constraint_vindicates(equality_clause_scope__restrictive_originalist, original_public_meaning_criterion).
narrative_ontology:constraint_vindicates(equality_clause_scope__restrictive_originalist, article_v_amendment_channel).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% State and federal courts hold the authoritative power to say what the equality clause requires: they decide which classifications and which claimants fall within its reach, invalidate statutes, and enjoin institutions. Justices arrive through appointment and confirmation; individual judges can revise doctrine, but the institution cannot step outside its own interpretive role. It administers the clause under both broad and narrow constructions and carries the legitimacy cost of whichever it adopts.
narrative_ontology:constraint_stakeholder(equality_clause_scope__restrictive_originalist, interpretive_judiciary, agenda_setter,
    institutional, generational, constrained, national).

% Students, employees, same-sex couples, incarcerated persons, and others bring claims that succeed only if the equality clause reaches beyond its founding-era addressee class. They hold little institutional power but real stakes and organized legal support; under a narrower construction their claims would need a separate constitutional basis, and under a broader one they collect the protections the clause delivers.
narrative_ontology:constraint_stakeholder(equality_clause_scope__restrictive_originalist, expansive_rights_claimants, beneficiary,
    organized, biographical, constrained, national).

% At the founding, held the franchise, office, and property that defined who counted as a participant in the political compact. Equality secured their standing against one another (no hereditary titles, no federal religious test) while leaving others under status-based law. They could move between jurisdictions and possessed the political power to define who was inside the social contract.
narrative_ontology:constraint_stakeholder(equality_clause_scope__restrictive_originalist, propertied_white_male_electorate, beneficiary,
    powerful, generational, arbitrage, regional).

% Vote in state and national elections and form the legislatures whose choices are invalidated under the equality clause. They bear the cost when courts substitute their judgment for the electorate's, and their exit is constrained: they cannot leave the constitutional order, and reversing a decision by amendment is practically closed.
narrative_ontology:constraint_stakeholder(equality_clause_scope__restrictive_originalist, democratic_majorities, payer,
    organized, biographical, constrained, regional).

% Religious congregations, fraternal bodies, and dissenting communities whose membership rules or practices are tested against equality mandates. They can conform, seek exemptions, or litigate; they cannot exit the constitutional order, and their internal governance is reshaped by requirements imposed from outside.
narrative_ontology:constraint_stakeholder(equality_clause_scope__restrictive_originalist, associational_dissenters, payer,
    organized, biographical, constrained, national).

% At the founding, were property in law and stood entirely outside the class the equality principle addressed; other constitutional provisions accommodated their bondage. Exit was foreclosed by law and force. Their descendants later became the central claimants of the Reconstruction amendments.
narrative_ontology:constraint_stakeholder(equality_clause_scope__restrictive_originalist, enslaved_persons, payer,
    powerless, generational, trapped, regional).

% At the founding, were legally absorbed into their husbands' persons under coverture, could not hold property or vote, and were outside the political class the equality principle addressed. Exit from the status was nearly impossible; change came through married women's property acts, the Nineteenth Amendment, and later doctrine.
narrative_ontology:constraint_stakeholder(equality_clause_scope__restrictive_originalist, women_under_coverture, payer,
    powerless, generational, identity_locked, local).

% Organize to change the constitutional text through Article V, the channel this reading treats as the legitimate route for expanding equality's scope. They must assemble two-thirds majorities in both chambers and ratification in three-fourths of the states; only a handful of amendments have succeeded in two centuries, and on contested rights questions the process is closed in practice.
narrative_ontology:constraint_stakeholder(equality_clause_scope__restrictive_originalist, amendment_coalitions, excluded,
    organized, generational, constrained, national).

% Study how other constitutional orders construe equality clauses and what has followed from broad and narrow constructions. They exercise no authority over the clause's operation but supply doctrinal and empirical analysis to every seat in the dispute.
narrative_ontology:constraint_stakeholder(equality_clause_scope__restrictive_originalist, comparative_constitutional_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(equality_clause_scope__restrictive_originalist, diffuse).
narrative_ontology:fixing_cost_class(equality_clause_scope__restrictive_originalist, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies one shared, authoritative answer to what equal treatment requires, so that legislatures, courts, employers, schools, and claimants coordinate on a single constitutional baseline instead of bargaining case by case; and supplies a recognized procedure (Article V) for changing that baseline so that changes are accepted as legitimate rather than imposed.
% TRANSFER_FUNCTION: Moves ultimate authority over equality questions from electorates and legislatures to courts, and with it the policy benefits to whichever claimants the courts favor and the institutional gains to the litigation and advocacy organizations that operate the doctrine. At the founding the same structure moved political standing to propertied male participants and left the excluded under status-based law until amendments transferred standing to them.
% ABSENT_VOICES: Amendment coalitions would object that the only legitimate expansion channel is practically closed while courts expand the scope without them; the founding excluded (enslaved persons, women under coverture, unpropertied men) could not address the authority that fixed equality's scope; legislatures that claim co-equal interpretive authority are excluded from the interpretive monopoly. Only amendment_coalitions is seated as excluded here; the founding excluded appear as payers because their costs were structural, not merely unrepresented speech.
% DISAPPEARANCE_RATIONALE: If the equality clause vanished overnight, the constitutional basis for invalidating classifications would disappear: thousands of statutes and institutional policies would be thrown open, courts would lose their central non-enumerated ground of review, and every institution now coordinating on the clause's baseline would have to renegotiate its obligations. The world would rearrange, though the direction is contested: the restrictive reading expects a return to democratic self-governance, the expansive reading expects a loss of protection for vulnerable classes.
% FOUNDING_PROBLEM: How to ground political obligation in the consent of those subject to the sovereign while drawing a line between the participants in the compact and those governed as dependents: the founding solution gave equal standing among propertied male heads of household and left enslaved persons, women, unpropertied laborers, and indigenous nations under status-based law.
% FOUNDING_PROBLEM_CORROBORATION: The narrow founding scope is corroborated from outside the beneficiary set by state property qualifications, the Three-Fifths and Fugitive Slave provisions, coverture statutes, and the amendment sequence (13th, 14th, 15th, 19th, 24th, 26th) required to change the class. What is contested, and attested differently by the readings, is whether the narrow scope was the equality principle's meaning (restrictive), a defect the principle always condemned (expansive), or a starting point whose extension belongs to democratic amendment (progressive). Abolitionist and women's-rights testimony from the founding era disputes the narrow reading's normative claim while supporting its historical description.
narrative_ontology:disappearance_verdict(equality_clause_scope__restrictive_originalist, world_rearranges).
narrative_ontology:founding_problem_status(equality_clause_scope__restrictive_originalist, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(equality_clause_scope__restrictive_originalist, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(equality_clause_scope__restrictive_originalist, 'none', 1).
narrative_ontology:epsilon_provenance(equality_clause_scope__restrictive_originalist, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(equality_clause_scope__restrictive_originalist_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(equality_clause_scope__restrictive_originalist, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(equality_clause_scope__restrictive_originalist_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Referent: the equality clause as an authoritative interpretive commitment from founding to present, assessed by this reading's own lights (not the reading's preferred alternative); values are reading-indexed over that shared referent, so a sibling reading can author different numbers for the same arrangement. Metrics are measured at interval end. Extractiveness 0.60: the contemporary operation imposes obligations and displaces policy choices beyond the settlement as this reading reconstructs it, while still delivering the formal-equality coordination the reading accepts. Suppression 0.58: judicial invalidation, injunctions, and conditions on funds are real coercive force, and the amendment alternative is practically closed. Accessibility collapse 0.65: once the interpretive authority rules, legislative and state-level alternatives close quickly. Resistance 0.55: originalist movements, dissenting justices, states, and scholars actively contest the current scope. Theater 0.38: a share of equality discourse performs universality while the operative work is the distribution of interpretive authority. Suppression is authored as a raw structural property and is not pre-scaled by scope or directionality; only extractiveness is scaled by the engine. The temporal series is cyclical rather than monotone because doctrine oscillates with appointment cycles: the oscillation is itself part of the structure, since each cycle redistributes constitutional meaning without resolving it. All time points are historical or current and are observed, not projected.
 *
 * PERSPECTIVAL GAP:
 *   From the interpretive seat the clause is a text to be construed, and its expansion is an institutional achievement; from the democratic majority seat the same operation is unaccountable policy substitution; from the founding-excluded seat the clause's narrowness was not a boundary of meaning but a fact of subordination; from the expansive claimant seat the expansion is the clause finally doing what it says. The engine computes per-seat classifications from the same structural data: payer and beneficiary seats should diverge because their power and exit options differ, not because the story tells them apart.
 *
 * DIRECTIONALITY LOGIC:
 *   The interpretive judiciary administers the clause and accrues authority from administering it, so it sits near the beneficiary end despite bearing legitimacy costs. Expansive rights claimants collect the broad construction's protections but depend on doctrine they do not control: beneficiary-side with constrained exit. The propertied electorate at the founding held both power and arbitrage-grade mobility, the strongest beneficiary position in the story. Democratic majorities, associational dissenters, enslaved persons, and women under coverture are targets: they bear the costs, with exit running from trapped (enslaved persons) through identity_locked (coverture) to constrained (majorities and associations). The derivation should spread widely: near the beneficiary end for the founding electorate, near the full-target end for the enslaved. Receipt of the gains has no stable capturer across the interval: it concentrated in the propertied electorate at the founding and disperses in the modern era across the interpretive apparatus, advocacy organizations, and successful claimants, which is why gain_flow is authored as diffuse rather than assigned to one seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate (equal standing among those subject to a common sovereign) is not obviously dead, but the class it addressed is gone: the arrangement's original function was superseded by amendments the restrictive reading itself accepts, while the interpretive authority built around the narrow scope persists. The genealogy interview is designed to catch exactly this: a live claim that the founding problem persists, when the class-bound problem is dead, would suggest capture. Here the status is marked contested and the disappearance verdict world_rearranges, so the mismatch check does not fire on a zombie-mandate pattern. The honest uncertainty is whether the remaining function is coordination (a stable baseline) or maintenance of a judicial monopoly over a political question.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story is one reading of kernel equality_clause_scope (restrictive_originalist). Where is the disagreement with the sibling readings located structurally?',
    'Compare the readings'' beneficiary and victim sets and their cs_structure axioms: expansive_universalist locates the disagreement in whether founding exclusions limit the principle; progressive_textualist locates it in the channel of expansion (amendment versus interpretation); this reading locates it in the addressee class fixed by the founding compact.',
    'If the disagreement is located in the addressee class, sibling readings emit different directionality for the same seats (for example, expansive_rights_claimants become beneficiaries of a legitimate operation rather than dependents of an extractive one), so per-seat classification flips even though the kernel is identical.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates this reading within the equality_clause_scope kernel and names what a sibling reading would change.').

omega_variable(
    founding_meaning_determinacy,
    'Is the founding-era meaning of equality determinate enough to fix the clause''s addressee class?',
    'Historical-linguistic evidence from ratification records, state constitutions, and contemporaneous usage, noting that the founding generation itself contained antislavery readings (early abolition societies) alongside the dominant exclusionary understanding.',
    'If founding meaning is underdetermined, the restrictive reading''s scope claim loses its evidentiary basis and the default moves toward the progressive textualist or expansive readings; if determinate, the amendment record is the only legitimate expansion route.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(founding_meaning_determinacy, empirical, 'Whether founding meaning fixes the addressee class.').

omega_variable(
    coordination_or_extraction,
    'Is the expanded equality operation genuine coordination (equal standing for all persons) or extraction from the constitutional settlement?',
    'Cross-jurisdiction comparison of constitutional regimes with different equality constructions, measuring both equality outcomes and democratic satisfaction; plus the amendment-price test: would the same outcomes have been obtained through Article V?',
    'If coordination, the arrangement is more rope-like and extractiveness 0.60 is too high; if extraction, theater should rise and the arrangement moves toward snare. The reading''s answer (extraction) is not the only defensible one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_or_extraction, conceptual, 'Whether the expanded equality operation is coordination or extraction.').

omega_variable(
    amendment_channel_availability,
    'Is Article V a practically available channel for the expansions the restrictive reading requires?',
    'Count amendment proposals that reached ratification versus the judicial expansions they would have replaced, and assess supermajority requirements against contemporary polarization.',
    'If the channel is practically closed, the restrictive reading''s legitimacy claim (expansion requires amendment) becomes a recipe for constitutional sclerosis, shifting the equilibrium toward the sibling readings or toward sustained judicial oscillation.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(amendment_channel_availability, empirical, 'Practical availability of the amendment channel.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(equality_clause_scope__restrictive_originalist, 1776, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(equa_tr_t1776, equality_clause_scope__restrictive_originalist, theater_ratio, 1776, 0.4).
narrative_ontology:measurement(equa_tr_t1868, equality_clause_scope__restrictive_originalist, theater_ratio, 1868, 0.22).
narrative_ontology:measurement(equa_tr_t1896, equality_clause_scope__restrictive_originalist, theater_ratio, 1896, 0.35).
narrative_ontology:measurement(equa_tr_t1954, equality_clause_scope__restrictive_originalist, theater_ratio, 1954, 0.25).
narrative_ontology:measurement(equa_tr_t1973, equality_clause_scope__restrictive_originalist, theater_ratio, 1973, 0.3).
narrative_ontology:measurement(equa_tr_t2015, equality_clause_scope__restrictive_originalist, theater_ratio, 2015, 0.36).
narrative_ontology:measurement(equa_tr_t2022, equality_clause_scope__restrictive_originalist, theater_ratio, 2022, 0.37).
narrative_ontology:measurement(equa_tr_t2024, equality_clause_scope__restrictive_originalist, theater_ratio, 2024, 0.38).

% Extraction over time
narrative_ontology:measurement(equa_be_t1776, equality_clause_scope__restrictive_originalist, base_extractiveness, 1776, 0.72).
narrative_ontology:measurement(equa_be_t1868, equality_clause_scope__restrictive_originalist, base_extractiveness, 1868, 0.44).
narrative_ontology:measurement(equa_be_t1896, equality_clause_scope__restrictive_originalist, base_extractiveness, 1896, 0.55).
narrative_ontology:measurement(equa_be_t1954, equality_clause_scope__restrictive_originalist, base_extractiveness, 1954, 0.45).
narrative_ontology:measurement(equa_be_t1973, equality_clause_scope__restrictive_originalist, base_extractiveness, 1973, 0.52).
narrative_ontology:measurement(equa_be_t2015, equality_clause_scope__restrictive_originalist, base_extractiveness, 2015, 0.6).
narrative_ontology:measurement(equa_be_t2022, equality_clause_scope__restrictive_originalist, base_extractiveness, 2022, 0.59).
narrative_ontology:measurement(equa_be_t2024, equality_clause_scope__restrictive_originalist, base_extractiveness, 2024, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(equa_su_t1776, equality_clause_scope__restrictive_originalist, suppression_requirement, 1776, 0.85).
narrative_ontology:measurement(equa_su_t1868, equality_clause_scope__restrictive_originalist, suppression_requirement, 1868, 0.62).
narrative_ontology:measurement(equa_su_t1896, equality_clause_scope__restrictive_originalist, suppression_requirement, 1896, 0.78).
narrative_ontology:measurement(equa_su_t1954, equality_clause_scope__restrictive_originalist, suppression_requirement, 1954, 0.7).
narrative_ontology:measurement(equa_su_t1973, equality_clause_scope__restrictive_originalist, suppression_requirement, 1973, 0.52).
narrative_ontology:measurement(equa_su_t2015, equality_clause_scope__restrictive_originalist, suppression_requirement, 2015, 0.5).
narrative_ontology:measurement(equa_su_t2022, equality_clause_scope__restrictive_originalist, suppression_requirement, 2022, 0.55).
narrative_ontology:measurement(equa_su_t2024, equality_clause_scope__restrictive_originalist, suppression_requirement, 2024, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(equality_clause_scope__restrictive_originalist, enforcement_mechanism).
narrative_ontology:affects_constraint(equality_clause_scope__restrictive_originalist, equality_clause_scope__expansive_universalist).
narrative_ontology:affects_constraint(equality_clause_scope__restrictive_originalist, equality_clause_scope__progressive_textualist).

% DUAL FORMULATION NOTE:
% The equality_clause_scope kernel decomposes into three readings linked as a family: restrictive_originalist (this story), expansive_universalist, and progressive_textualist. They share the referent (the equality clause as an operative constitutional commitment) but differ in addressee class and legitimate expansion channel, so their extractiveness values are reading-indexed over the same referent rather than averaged into one.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

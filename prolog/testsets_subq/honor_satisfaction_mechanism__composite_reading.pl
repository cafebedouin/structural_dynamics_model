% ============================================================================
% CONSTRAINT STORY: honor_satisfaction_mechanism__composite_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_honor_satisfaction_mechanism__composite_reading, []).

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
 *   constraint_id: honor_satisfaction_mechanism__composite_reading
 *   human_readable: Honor Satisfaction Mechanism (Composite Reading)
 *   domain: historical_sociology/legal_history/normative_systems
 *
 * SUMMARY:
 *   This story treats the honor satisfaction mechanism as a contested
 *   commitment kernel and instantiates the composite reading: the practice of
 *   dueling declined because several distinct mechanisms operated at once.
 *   State centralization stripped honor tribunals of jurisdiction; bourgeois
 *   norms supplied a rival status economy; insurance and actuarial thinking
 *   recoded lethal risk as a priceable hazard; and a category-shift
 *   reclassified the duel from an affair of honor into a species of homicide
 *   or scandal. The constraint under contest is the standing honor
 *   arrangement, not the reading's preferred explanation. Its epsilon is
 *   assessed by this reading's lights: the code genuinely coordinated
 *   reputation among armed equals, and it also extracted lethal risk from
 *   compelled duelists and material security from their households.
 *
 * KEY AGENTS:
 *   - aristocratic_officer_corps: Primary beneficiary (organized/constrained) â collects the reputational premium and staffs the tribunals.
 *   - honor_tribunal_seconds: Agenda setter (moderate/constrained) â administers the terms of satisfaction.
 *   - compelled_duelists: Primary payer (moderate/identity_locked) â bears the lethal risk and cannot refuse without social death.
 *   - duelist_households: Payer (powerless/trapped) â bears material and emotional costs without standing to object.
 *   - centralizing_state_authorities: Agenda setter (institutional/arbitrage) â claims a monopoly on violence and shifts the legal category.
 *   - bourgeois_commercial_class: Excluded (organized/mobile) â holds a rival status economy and public sphere.
 *   - actuarial_insurance_underwriters: Excluded (organized/mobile) â recodes honor risk as actuarial cost.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(honor_satisfaction_mechanism__composite_reading, 0.58).
domain_priors:suppression_score(honor_satisfaction_mechanism__composite_reading, 0.55).
domain_priors:theater_ratio(honor_satisfaction_mechanism__composite_reading, 0.46).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(honor_satisfaction_mechanism__composite_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(honor_satisfaction_mechanism__composite_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(honor_satisfaction_mechanism__composite_reading, theater_ratio, 0.46).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(honor_satisfaction_mechanism__composite_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(honor_satisfaction_mechanism__composite_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(honor_satisfaction_mechanism__composite_reading, tangled_rope).
narrative_ontology:human_readable(honor_satisfaction_mechanism__composite_reading, "Honor Satisfaction Mechanism (Composite Reading)").
narrative_ontology:topic_domain(honor_satisfaction_mechanism__composite_reading, "historical_sociology/legal_history/normative_systems").

domain_priors:requires_active_enforcement(honor_satisfaction_mechanism__composite_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(honor_satisfaction_mechanism__composite_reading, 'c6fcec30-59ef-43d0-8137-c289deba2b52').
narrative_ontology:cs_kernel_codification('c6fcec30-59ef-43d0-8137-c289deba2b52', distributed).
narrative_ontology:cs_authority_grounding('c6fcec30-59ef-43d0-8137-c289deba2b52', practice).
narrative_ontology:cs_interpretation_layer_present('c6fcec30-59ef-43d0-8137-c289deba2b52').
narrative_ontology:cs_reading_relation('c6fcec30-59ef-43d0-8137-c289deba2b52', honor_satisfaction_mechanism__decline_reading, coexists_with).
narrative_ontology:cs_reading_relation('c6fcec30-59ef-43d0-8137-c289deba2b52', honor_satisfaction_mechanism__contraction_reading, influences).
narrative_ontology:cs_axiom('c6fcec30-59ef-43d0-8137-c289deba2b52', foundational, multiple_mechanisms_overdetermined_erosion).
narrative_ontology:cs_axiom_status(multiple_mechanisms_overdetermined_erosion, holdable).
narrative_ontology:cs_axiom_grounding('c6fcec30-59ef-43d0-8137-c289deba2b52', multiple_mechanisms_overdetermined_erosion, empirically_contingent).
narrative_ontology:cs_axiom('c6fcec30-59ef-43d0-8137-c289deba2b52', secondary, category_shift_is_one_mechanism_among_several).
narrative_ontology:cs_axiom_status(category_shift_is_one_mechanism_among_several, holdable).
narrative_ontology:cs_axiom_grounding('c6fcec30-59ef-43d0-8137-c289deba2b52', category_shift_is_one_mechanism_among_several, empirically_contingent).
narrative_ontology:cs_reference_frame('c6fcec30-59ef-43d0-8137-c289deba2b52', layered_honor_jurisdiction).
narrative_ontology:cs_drift_state('c6fcec30-59ef-43d0-8137-c289deba2b52', consolidated_state_legal_monopoly, gap(authority_erosion, severe, true)).
narrative_ontology:cs_created_at('c6fcec30-59ef-43d0-8137-c289deba2b52', '').
narrative_ontology:cs_kernel_id(honor_satisfaction_mechanism__composite_reading, honor_satisfaction_mechanism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(honor_satisfaction_mechanism__composite_reading, aristocratic_officer_corps).
narrative_ontology:constraint_victim(honor_satisfaction_mechanism__composite_reading, compelled_duelists).
narrative_ontology:constraint_victim(honor_satisfaction_mechanism__composite_reading, duelist_households).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The hereditary officer estate whose standing is underwritten by the honor code. Its members collect the reputational premium of being men who can give and demand satisfaction, staff the tribunals that decide which insults require a meeting, and draw seconds from the same circle. Leaving the code would mean leaving the status economy that makes commissions, marriages, and credit legible, so exit is constrained rather than absent.
narrative_ontology:constraint_stakeholder(honor_satisfaction_mechanism__composite_reading, aristocratic_officer_corps, beneficiary,
    organized, biographical, constrained, national).

% The seconds, regimental arbiters, and informal honor courts who fix the terms of satisfaction: weapons, distance, whether an insult has been answered, and whether a meeting may be avoided with an apology. They administer the code without commanding it. Their authority depends on both parties accepting their reading, and a botched settlement costs them the same reputation they are trying to manage.
narrative_ontology:constraint_stakeholder(honor_satisfaction_mechanism__composite_reading, honor_tribunal_seconds, agenda_setter,
    moderate, biographical, constrained, regional).

% Every gentleman who is challenged and must stand or be shamed. The code recognizes no cheap exit: refusing is not a private choice but a public recategorization as coward, with consequences for marriage, office, and credit. The duelist bears the lethal risk while the honor economy converts his compliance into the collective standing of the estate.
narrative_ontology:constraint_stakeholder(honor_satisfaction_mechanism__composite_reading, compelled_duelists, payer,
    moderate, immediate, identity_locked, regional).

% Wives, children, and dependents whose material security is tied to the duelist's standing and whose lives are rearranged by his death or wounding. They have no seat at the tribunal and no recognized standing to object; their costs are collateral that the honor code does not price.
narrative_ontology:constraint_stakeholder(honor_satisfaction_mechanism__composite_reading, duelist_households, payer,
    powerless, generational, trapped, local).

% Courts, ministries, and military commands that claim a monopoly on legitimate violence while depending on honor culture to discipline officers. They prosecute the duel in one jurisdiction, tolerate it in another, and absorb its jurisdiction into criminal law when the political balance allows. Their exit is the option to shift the legal category rather than to leave the field.
narrative_ontology:constraint_stakeholder(honor_satisfaction_mechanism__composite_reading, centralizing_state_authorities, agenda_setter,
    institutional, generational, arbitrage, national).

% The commercial and professional strata whose status rests on contract, credit, and industry rather than landed honor. They stand outside the tribunal's jurisdiction and often regard the duel as aristocratic waste; their expanding public sphere supplies an alternative audience and alternative markers of standing. They would object if consulted, but the honor code does not consult them.
narrative_ontology:constraint_stakeholder(honor_satisfaction_mechanism__composite_reading, bourgeois_commercial_class, excluded,
    organized, biographical, mobile, national).

% Insurance offices that price death, injury, and reputation as calculable risks. They treat the duel as a moral hazard to be excluded or surcharged, and their actuarial categories recode honor risk as an economic cost. They have no standing in the honor tribunal, but their classifications migrate into law and commerce.
narrative_ontology:constraint_stakeholder(honor_satisfaction_mechanism__composite_reading, actuarial_insurance_underwriters, excluded,
    organized, generational, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(honor_satisfaction_mechanism__composite_reading, aristocratic_officer_corps).
narrative_ontology:fixing_cost_class(honor_satisfaction_mechanism__composite_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: A gentleman's reputation is a shared good that no superior court he trusts can adjudicate: the honor code supplies a common script for matching insult to satisfaction and coordinates challengers, seconds, witnesses, and publics so that a dispute ends without an open feud.
% TRANSFER_FUNCTION: The code moves risk of death and social standing between challenger and challenged, converts the compliance of many gentlemen into the collective prestige of the honor estate, and shifts material security from households into the reputation accounts of the officer corps.
% ABSENT_VOICES: Households, the commercial class, and insurers carry costs or hold rival accounts of risk but have no seat at the tribunal. They would object that the code prices neither grief nor actuarial hazard: the commercial class would replace honor with contract, the insurers with a risk table, and the households would ask why their security is collateral for someone else's standing.
% DISAPPEARANCE_RATIONALE: If the honor mechanism vanished overnight, the officer corps would lose its reputational currency, state courts would absorb the disputes, and households would stop being collateral. Whether that counts as a rearrangement of the social world or as the removal of a parasitic layer that never did the coordinating work is genuinely contested.
% FOUNDING_PROBLEM: How can armed social equals settle insults and status contests without a trusted superior court, without endless feud, and without losing the reputation that makes their agreements credible?
% FOUNDING_PROBLEM_CORROBORATION: The officer corps attests that the problem is live. Legal historians and the state's criminal dockets attest that centralized courts had largely absorbed it by the nineteenth century, and the commercial class attests a different solution in contract and credit. No single outside authority confirms the honor estate's own genealogy.
narrative_ontology:disappearance_verdict(honor_satisfaction_mechanism__composite_reading, contested).
narrative_ontology:founding_problem_status(honor_satisfaction_mechanism__composite_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(honor_satisfaction_mechanism__composite_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(honor_satisfaction_mechanism__composite_reading, 'none', 1).
narrative_ontology:epsilon_provenance(honor_satisfaction_mechanism__composite_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(honor_satisfaction_mechanism__composite_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(honor_satisfaction_mechanism__composite_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(honor_satisfaction_mechanism__composite_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness is authored at 0.58: the code demands lethal risk and converts compliance into elite status, but much of what it does is genuine dispute settlement, so epsilon sits in the middle rather than at the extraction ceiling. Suppression is 0.55 because compliance is held by social sanction and identity rather than continuous physical force; the temporal series peaks at 0.71 around 1820, when legal prohibition and honor enforcement both intensified, then falls as the mechanisms erode. Theater rises from 0.18 to 0.46 as the duel becomes increasingly ceremonial and status-displaying while its jurisdiction is absorbed elsewhere. Accessibility collapse is 0.45: alternatives existed in courts, apology, arbitration, and commercial credit, but were locally unavailable to a gentleman who had been challenged. Resistance is 0.55: anti-dueling campaigns, state prosecution, and internal refusal all pressed against the code. The claim is tangled_rope: a real coordination function and asymmetric extraction operate through the same structure. The metrics are authored independently; at the interval end the theater ratio is high enough that the engine may compute a different type for some seats, and that divergence is the measurement rather than an error to reconcile.
 *
 * PERSPECTIVAL GAP:
 *   From the officer corps seat the code looks like honorable coordination protecting a shared reputational currency. From the compelled duelist seat it looks like an inescapable identity that prices refusal as social death. From the household seat it looks like a machine converting domestic security into someone else's standing. From the state seat it looks like a rival jurisdiction to be tolerated, used, or absorbed. From the insurance seat it looks like a moral hazard to be priced. The same structure produces these readings because the seats differ in power, exit options, and what flows toward or away from them.
 *
 * DIRECTIONALITY LOGIC:
 *   The officer corps is a beneficiary: it collects the reputational premium and controls the tribunal, so d sits near the beneficiary end. Compelled duelists are targets: they pay with risk and are identity-locked, so d sits near the target end. Households are trapped and powerless, pushing them toward the target end as well, though they are not the direct objects of the challenge. Seconds are a mixed seat: they administer the code but bear its risks, so d should sit near the middle. The state is an institutional agenda setter with arbitrage across jurisdictions, so its d depends on which legal posture it takes; the derivation should keep it nearer the beneficiary end than the compelled duelist. Bourgeois and insurance seats are excluded rather than coordinated or extracted from, so their d is low but not zero: the code's persistence costs them alternative arrangements.
 *
 * MANDATROPHY ANALYSIS:
 *   The honor code's founding problem was dispute settlement among armed equals. By the nineteenth century that problem was increasingly solved by state courts, commercial credit, and insurance, while the code persisted as status theater and as a gatekeeping mechanism for the officer estate. A simple piton reading would say the function atrophied and only performance remained. The composite reading resists that reduction: the code still coordinated reputation for those inside it, and it still extracted from those compelled to stand. The classification prevents two errors: reading the code as pure coordination, which would ignore the compelled duelist and the household, and reading it as pure extraction, which would ignore the genuine settlement work and the fact that participants often sought the duel as a way to resolve disputes they could not take elsewhere.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    mechanism_weighting_underdetermined,
    'Which of the four mechanisms carried the decisive causal weight, and did they operate independently or interact?',
    'Comparative legal and insurance records across jurisdictions plus event-history analysis of duel frequency and prosecution rates.',
    'If state monopoly dominates, the constraint is better read as a scaffold absorbed by law; if honor extraction dominates, it is a snare that was repudiated rather than outgrown.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(mechanism_weighting_underdetermined, empirical, 'Weights and independence of the composite mechanisms.').

omega_variable(
    category_shift_vs_cognitive_contraction,
    'Is the category-shift mechanism distinct from the claim that dueling became cognitively unthinkable?',
    'Comparative analysis of legal reclassification records and discourse corpora, testing whether actors stopped treating honor as a valid category or only stopped treating the duel as its valid instrument.',
    'If the two are identical, the composite reading loses its distinct epsilon and collapses into the contraction account; if distinct, contraction names one mechanism among several.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(category_shift_vs_cognitive_contraction, conceptual, 'Whether category-shift and cognitive contraction are the same mechanism.').

omega_variable(
    insurance_referent_ambiguity,
    'What does insurance name: actuarial pricing of duel risk, the risk-pooling functions of seconds and regimental funds, or the bourgeois substitution of insurable interest for honor?',
    'Archival study of insurance ledgers, regimental pension records, and dueling manuals'' provisions for survivors.',
    'If insurance is a metaphor for risk pooling internal to the honor economy, it reinforces the reading that coordination and extraction share a structure; if it is external actuarial repudiation, it belongs with bourgeois norms.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(insurance_referent_ambiguity, conceptual, 'The referent and causal role of the insurance mechanism.').

omega_variable(
    honor_coordination_or_extraction,
    'Is the honor satisfaction mechanism a genuine coordination solution for reputation disputes or a coercive status cartel?',
    'Compare dispute outcomes under the honor code with outcomes under the legal alternatives available to the same class of insults.',
    'Genuine coordination would lower epsilon and support a rope reading; pure extraction would raise it and support a snare reading. The composite reading expects both to be present.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(honor_coordination_or_extraction, conceptual, 'Whether honor satisfaction coordinates reputation or extracts from the compelled.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression that keeps duelists compliant structural, internalized, or both?',
    'Post-exit trajectories of men who refused to duel, traced after legal abolition reduced the structural penalties.',
    'If suppression persists after the external penalties fall, it is internalized honor identity; that would confirm the identity-locked exit and make effective suppression higher than the scalar measure suggests.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression in the honor code.').

omega_variable(
    reading_choice_composite_vs_single_mechanism,
    'Does the kernel''s history require a composite reading, or does one mechanism explain the evidence?',
    'Model comparison across the readings using the same duel-frequency, legal, and discourse data.',
    'If a single mechanism fits, the composite reading''s epsilon should be replaced by that reading''s; if not, the composite reading is the better constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_choice_composite_vs_single_mechanism, conceptual, 'Whether the composite reading is the right unit of analysis for the kernel.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(honor_satisfaction_mechanism__composite_reading, 1700, 1900).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hono_tr_t1700, honor_satisfaction_mechanism__composite_reading, theater_ratio, 1700, 0.18).
narrative_ontology:measurement(hono_tr_t1740, honor_satisfaction_mechanism__composite_reading, theater_ratio, 1740, 0.22).
narrative_ontology:measurement(hono_tr_t1780, honor_satisfaction_mechanism__composite_reading, theater_ratio, 1780, 0.28).
narrative_ontology:measurement(hono_tr_t1820, honor_satisfaction_mechanism__composite_reading, theater_ratio, 1820, 0.34).
narrative_ontology:measurement(hono_tr_t1860, honor_satisfaction_mechanism__composite_reading, theater_ratio, 1860, 0.41).
narrative_ontology:measurement(hono_tr_t1900, honor_satisfaction_mechanism__composite_reading, theater_ratio, 1900, 0.46).

% Extraction over time
narrative_ontology:measurement(hono_be_t1700, honor_satisfaction_mechanism__composite_reading, base_extractiveness, 1700, 0.64).
narrative_ontology:measurement(hono_be_t1740, honor_satisfaction_mechanism__composite_reading, base_extractiveness, 1740, 0.68).
narrative_ontology:measurement(hono_be_t1780, honor_satisfaction_mechanism__composite_reading, base_extractiveness, 1780, 0.72).
narrative_ontology:measurement(hono_be_t1820, honor_satisfaction_mechanism__composite_reading, base_extractiveness, 1820, 0.71).
narrative_ontology:measurement(hono_be_t1860, honor_satisfaction_mechanism__composite_reading, base_extractiveness, 1860, 0.64).
narrative_ontology:measurement(hono_be_t1900, honor_satisfaction_mechanism__composite_reading, base_extractiveness, 1900, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(hono_su_t1700, honor_satisfaction_mechanism__composite_reading, suppression_requirement, 1700, 0.58).
narrative_ontology:measurement(hono_su_t1740, honor_satisfaction_mechanism__composite_reading, suppression_requirement, 1740, 0.63).
narrative_ontology:measurement(hono_su_t1780, honor_satisfaction_mechanism__composite_reading, suppression_requirement, 1780, 0.68).
narrative_ontology:measurement(hono_su_t1820, honor_satisfaction_mechanism__composite_reading, suppression_requirement, 1820, 0.71).
narrative_ontology:measurement(hono_su_t1860, honor_satisfaction_mechanism__composite_reading, suppression_requirement, 1860, 0.64).
narrative_ontology:measurement(hono_su_t1900, honor_satisfaction_mechanism__composite_reading, suppression_requirement, 1900, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(honor_satisfaction_mechanism__composite_reading, identity_coordination).
narrative_ontology:affects_constraint(honor_satisfaction_mechanism__composite_reading, honor_satisfaction_mechanism__decline_reading).
narrative_ontology:affects_constraint(honor_satisfaction_mechanism__composite_reading, honor_satisfaction_mechanism__contraction_reading).

% DUAL FORMULATION NOTE:
% The honor satisfaction mechanism is one kernel with multiple readings. This composite reading is a sibling of the decline and contraction readings; the edges record family membership, not that one reading causes another.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

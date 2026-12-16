% ============================================================================
% CONSTRAINT STORY: all_men_created_equal__originalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_all_men_created_equal__originalist_reading, []).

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
 *   constraint_id: all_men_created_equal__originalist_reading
 *   human_readable: Originalist Reading of the Equality Clause: Founder-Intent Scope over the 18th-Century Social Taxonomy
 *   domain: constitutional_law/political_philosophy/american_studies
 *
 * SUMMARY:
 *   This constraint is the originalist reading of the equality clause: the
 *   scope of 'all men' is fixed by what the founders' generation meant by it,
 *   and that meaning was bounded by an 18th-century social taxonomy in which
 *   enslaved people, women, and Native nations were not rights-holding
 *   parties. The reading has a genuine coordination function -- it gives a
 *   plural legal community one publicly checkable method for settling the
 *   meaning of an ambiguous founding text without re-founding the order each
 *   generation -- and it carries asymmetric extraction: the continuity it
 *   secures is the continuity of a settlement whose baseline excluded, and
 *   still measures, the groups outside the taxonomy. It is claimed as
 *   tangled_rope because both halves are structurally present, not because
 *   either is a cover story. The interval runs 1776 to 2026 on a single time
 *   grid shared by every tracked metric.
 *
 * KEY AGENTS:
 *   - - originalist_jurists: agenda setter (institutional/constrained) -- administer the scope-fixing doctrine
 *   - - founding_elite_descendants: beneficiary (organized/mobile) -- inherit the settlement's continuity
 *   - - descendants_of_the_enslaved: cost bearer (powerless/trapped) -- claims measured against a standard set without them
 *   - - native_nations: cost bearer (organized/constrained) -- outside the compact as nations, inside its adjudication
 *   - - women_without_political_personhood: cost bearer (powerless/constrained) -- excluded by contemporaneous usage of 'men'
 *   - - non_originalist_claimants: excluded (organized/constrained) -- would object, but not seated as authorities
 *   - - constitutional_historians: analytical observer (moderate/analytical) -- recover the record every seat cites
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(all_men_created_equal__originalist_reading, 0.72).
domain_priors:suppression_score(all_men_created_equal__originalist_reading, 0.55).
domain_priors:theater_ratio(all_men_created_equal__originalist_reading, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(all_men_created_equal__originalist_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(all_men_created_equal__originalist_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(all_men_created_equal__originalist_reading, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(all_men_created_equal__originalist_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(all_men_created_equal__originalist_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(all_men_created_equal__originalist_reading, tangled_rope).
narrative_ontology:human_readable(all_men_created_equal__originalist_reading, "Originalist Reading of the Equality Clause: Founder-Intent Scope over the 18th-Century Social Taxonomy").
narrative_ontology:topic_domain(all_men_created_equal__originalist_reading, "constitutional_law/political_philosophy/american_studies").

domain_priors:requires_active_enforcement(all_men_created_equal__originalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(all_men_created_equal__originalist_reading, 'bfb60f9b-9d8f-4f8e-9384-daad068b0880').
narrative_ontology:cs_kernel_codification('bfb60f9b-9d8f-4f8e-9384-daad068b0880', fixed_text).
narrative_ontology:cs_authority_grounding('bfb60f9b-9d8f-4f8e-9384-daad068b0880', lineage).
narrative_ontology:cs_interpretation_layer_present('bfb60f9b-9d8f-4f8e-9384-daad068b0880').
narrative_ontology:cs_reading_relation('bfb60f9b-9d8f-4f8e-9384-daad068b0880', all_men_created_equal__universalist_reading, coexists_with).
narrative_ontology:cs_reading_relation('bfb60f9b-9d8f-4f8e-9384-daad068b0880', all_men_created_equal__textualist_paradox_reading, influences).
narrative_ontology:cs_axiom('bfb60f9b-9d8f-4f8e-9384-daad068b0880', foundational, founder_usage_fixes_equality_scope).
narrative_ontology:cs_axiom_status(founder_usage_fixes_equality_scope, holdable).
narrative_ontology:cs_axiom_grounding('bfb60f9b-9d8f-4f8e-9384-daad068b0880', founder_usage_fixes_equality_scope, conventional).
narrative_ontology:cs_axiom('bfb60f9b-9d8f-4f8e-9384-daad068b0880', secondary, contemporaneous_taxonomy_evidence_controls_construction).
narrative_ontology:cs_axiom_status(contemporaneous_taxonomy_evidence_controls_construction, holdable).
narrative_ontology:cs_axiom_grounding('bfb60f9b-9d8f-4f8e-9384-daad068b0880', contemporaneous_taxonomy_evidence_controls_construction, empirically_contingent).
narrative_ontology:cs_reference_frame('bfb60f9b-9d8f-4f8e-9384-daad068b0880', founding_taxonomy_bounded_equality).
narrative_ontology:cs_drift_state('bfb60f9b-9d8f-4f8e-9384-daad068b0880', contemporary_equal_protection_settlement, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('bfb60f9b-9d8f-4f8e-9384-daad068b0880', '').
narrative_ontology:cs_kernel_id(all_men_created_equal__originalist_reading, all_men_created_equal).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(all_men_created_equal__originalist_reading, founding_elite_descendants).
narrative_ontology:constraint_victim(all_men_created_equal__originalist_reading, descendants_of_the_enslaved).
narrative_ontology:constraint_victim(all_men_created_equal__originalist_reading, women_without_political_personhood).
narrative_ontology:constraint_victim(all_men_created_equal__originalist_reading, native_nations).
narrative_ontology:constraint_vindicates(all_men_created_equal__originalist_reading, fidelity_to_founding_text).
narrative_ontology:constraint_vindicates(all_men_created_equal__originalist_reading, original_public_meaning_controls_construction).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interpret the constitutional text by recovering the meaning it had for those who ratified it, and thereby administer the boundary of the equality clause's scope. Their authority rests on the claim that they are reading a fixed meaning rather than making one, so a departure from the founders' taxonomy registers as interpretive error rather than legal change. They sit inside the interpretive tradition and cannot leave it without losing the source of their authority; they can revise doctrine at the margin, but not abandon the premise that the founders' usage governs.
narrative_ontology:constraint_stakeholder(all_men_created_equal__originalist_reading, originalist_jurists, agenda_setter,
    institutional, generational, constrained, national).

% Inherit holdings, status, and institutional positions whose legal continuity runs back to the founding settlement. The scope-fixing reading keeps that settlement's legitimacy continuous with its origin, so what they hold is never reopened as a founding-era injustice. They do not administer the doctrine and need do nothing to collect the quiet advantage of an order whose baseline is not disturbed; they can move, invest, and litigate with the baseline in their favor.
narrative_ontology:constraint_stakeholder(all_men_created_equal__originalist_reading, founding_elite_descendants, beneficiary,
    organized, generational, mobile, national).

% Bear the material and legal legacy of a taxonomy that placed their ancestors outside the class of rights-holders. Their equality claims are measured against a standard set by people who did not count them as parties, and remedies arrive through a doctrine whose baseline is the exclusion. The interpretation applies to them whether or not they accept its framework; there is no exit from being governed by a meaning fixed before their ancestors were admitted to the conversation.
narrative_ontology:constraint_stakeholder(all_men_created_equal__originalist_reading, descendants_of_the_enslaved, payer,
    powerless, biographical, trapped, national).

% Stood outside the compact as nations with their own sovereignty, and were treated in the founding text as outside the community the equality claim addressed. Treaty relations give them standing individual claimants lack, but their political claims are still adjudicated inside a constitutional order whose founding taxonomy did not include them. They can negotiate and litigate, but they cannot exit the order that measures them.
narrative_ontology:constraint_stakeholder(all_men_created_equal__originalist_reading, native_nations, payer,
    organized, generational, constrained, continental).

% Were classed by coverture and by the ordinary usage of 'men' as outside the political person the founding text named. The reading does not have to say so explicitly: it recovers scope from contemporaneous usage, and contemporaneous usage excluded them. Their claims arrive afterward, as amendments and reinterpretations that the reading must then absorb on its own terms; formal exits now exist, but the interpretive baseline remains upstream of them.
narrative_ontology:constraint_stakeholder(all_men_created_equal__originalist_reading, women_without_political_personhood, payer,
    powerless, biographical, constrained, national).

% Hold that the equality clause's meaning is not exhausted by its founding usage and that later generations' reasons enter its interpretation. They argue in the same courts and law reviews but are not seats where scope is fixed: on the reading's terms their reasons are not evidence of the text's meaning, only evidence of their own preferences. They are in the conversation as parties and out of it as authorities.
narrative_ontology:constraint_stakeholder(all_men_created_equal__originalist_reading, non_originalist_claimants, excluded,
    organized, biographical, constrained, national).

% Recover the record of founding-era usage, ratification debates, and the social taxonomy, and are cited by every seat. They neither collect from nor pay for the arrangement, but their findings constrain what the reading can claim the founders meant. Their exit is analytical: they can describe the taxonomy and its consequences without having to adjudicate its legitimacy.
narrative_ontology:constraint_stakeholder(all_men_created_equal__originalist_reading, constitutional_historians, observer,
    moderate, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(all_men_created_equal__originalist_reading, founding_elite_descendants).
narrative_ontology:fixing_cost_class(all_men_created_equal__originalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a shared, third-party method for settling what an ambiguous founding text means, so that courts, legislators, and factions with incompatible values can converge on one public meaning without re-founding the constitutional order in each generation.
% TRANSFER_FUNCTION: Moves interpretive authority over the equality clause to those who can demonstrate continuity with the founders' meaning. Materially, it secures the legal continuity of holdings and statuses settled at the founding, while the groups outside the founders' taxonomy bear that continuity in delayed, narrowed, or denied claims.
% ABSENT_VOICES: Enslaved people, women, and Native nations were not parties to the compact and are not seats at the interpretive table on this reading's terms; their claims arrive as petitions against a standard they had no hand in setting. Non-originalist claimants and future generations are also outside the frame that nevertheless binds them.
% DISAPPEARANCE_RATIONALE: Without the founder-intent canon, equality claims would be measured against present-day reasons rather than 18th-century usage. The apparatus of originalist adjudication, its canon-formation, its law-review economy, and the legal weight assigned to founding-era settlement would reorganize within a decade, and the excluded groups' claims would be adjudicated on a different baseline.
% FOUNDING_PROBLEM: How to ground legitimate, non-monarchical public authority in a plural revolutionary republic, so that disputes about rights can be settled by reference to a shared text rather than to a living sovereign or a present majority's will.
% FOUNDING_PROBLEM_CORROBORATION: Originalist jurists and their institutional allies attest the problem is live, citing continuing disagreement over constitutional meaning. Constitutional historians and the excluded groups' claimants attest it is superseded: the polity now includes everyone the taxonomy excluded, and legitimacy is no longer answered by founding usage. No one outside the beneficiary set attests that the founders' taxonomy is a legitimate bound on the class of rights-holders; that claim is asserted only by the seats that administer and inherit the arrangement.
narrative_ontology:disappearance_verdict(all_men_created_equal__originalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(all_men_created_equal__originalist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(all_men_created_equal__originalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(all_men_created_equal__originalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(all_men_created_equal__originalist_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(all_men_created_equal__originalist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(all_men_created_equal__originalist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(all_men_created_equal__originalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.72 at the interval end) because the reading does not merely interpret an old text: it keeps the class of rights-holders' baseline continuous with an exclusion, so claims from outside the taxonomy are measured against a standard their bearers had no part in setting. Suppression is moderate (0.55): the reading now relies less on open coercion than on the ordinary authority of courts and the cost of departing from a ratified text, but the coercion was explicit earlier -- the suppression series runs from 0.90 at the founding (slave patrols, coverture, dispossession) to 0.45 after the civil-rights settlement, and back to 0.55 as the reading is reasserted in adjudication. Theater is 0.50: the text's universal quantifier is celebrated in public ritual while application is held to a restricted class, and the gap between the two is the performative content. Accessibility collapse is 0.45 -- rival methods (living constitutionalism, non-originalist textualism) remain available, so the reading is contested rather than closed. Resistance is 0.60: the groups it excludes and competing interpretive schools actively contest it. The extractiveness curve is not monotone: the material extraction fell after Reconstruction and the civil-rights settlement while the interpretive constraint's force rose again as originalism became an adjudicative doctrine. All three series are authored at every point of the shared grid (0, 50, 100, 150, 200, 250), so no metric is silently substituted at a point where it was not authored.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter's seat the reading is fidelity: a method that constrains judges and protects the settlement from arbitrary revision. From the payer seats it is inheritance: the meaning of a promise is fixed at the moment when they were not counted, and the fixity itself is the mechanism by which the exclusion travels forward. The same structural fact -- that meaning is fixed by the founders' usage -- is protection from one seat and lock-in from another. The engine computes this divergence from power and exit: the institutional seat has constrained but real options (it can revise doctrine at the margin), while the excluded seats are trapped or constrained with far fewer.
 *
 * DIRECTIONALITY LOGIC:
 *   Founding_elite_descendants are the declared beneficiaries: the settlement's continuity preserves what they inherit, and they need do nothing to collect it. Descendants_of_the_enslaved, women_without_political_personhood, and native_nations are declared victims: the taxonomy fixed their ancestors outside the class of parties, and the reading makes the founders' usage the measure of their claims. Originalist jurists are agenda-setters rather than beneficiaries -- their authority depends on the reading's legitimacy, so they are constrained by it as much as served by it. Non-originalist claimants are excluded: present as parties, absent as authorities. Constitutional historians are analytical: they recover the record every seat cites but collect nothing from it. The receipt of gain is placed with founding_elite_descendants because the continuity doctrine's material incidence is inheritance of the settlement, not the jurists' interpretive authority.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem -- how a revolutionary republic grounds authority in a text without a living sovereign -- remains live in form, but the specific mandate to settle meaning by founders' usage has outlived the conditions that made it the only available method: the polity now includes the descendants of everyone the taxonomy excluded, and no one outside the beneficiary set attests that the taxonomy is a legitimate bound. The classification matters in both directions: because the coordination function is real, calling the constraint a pure extraction would misdescribe the problem it actually solves; because the extraction is real, calling it a rope would accept the coordination story as complete. Declaring the founding problem contested rather than dead avoids both the flattering origin myth and the premature obituary.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    committer_reading_location,
    'Where is the disagreement between this reading and its siblings located, and what would change if a sibling reading were adopted for the same text?',
    'Structural comparison across the kernel family: each reading''s scope-fixing step is compared against the others'' -- universalist_reading expands iteratively regardless of founder intent; textualist_paradox_reading locates the conflict in the text''s own universal quantifier.',
    'The disagreement is located at the scope-fixing step, not at the text. If the universalist framing were adopted, extractiveness for the standing settlement would not fall on its own -- the same excluded groups remain the payers until remedies are actually applied -- but the coordination function attributed to the arrangement would shift from meaning-fixing to legitimacy-renewal.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(committer_reading_location, conceptual, 'Committer-frame ambiguity: this is one reading of the kernel all_men_created_equal.').

omega_variable(
    founder_taxonomy_recoverability,
    'Does the documentary record establish that the founders'' generation understood ''all men'' as restricted to the 18th-century taxonomy, or is the restriction a later construction read back into the text?',
    'Ratification debates, state suffrage provisions, contemporaneous legal treatises, and the founding era''s own exclusions (slavery, coverture, treaty practice).',
    'If restricted usage is documented -- it is, in application -- the reading''s scope-fixing is historically supported and its extractiveness is inherited from the settlement rather than invented by the interpreter. If the usage was universal in intent, the restriction is a construction and the extraction is attributable to the jurists who impose it.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(founder_taxonomy_recoverability, empirical, 'Whether the 18th-century taxonomy was the founders'' actual usage.').

omega_variable(
    benefit_accrual_ambiguity,
    'Does the extraction accrue to the founding elite''s descendants, to the jurists who administer the reading, or is it diffuse across the whole legal order?',
    'Traced material and legal advantage: inheritance, litigation outcomes, and the distributional incidence of the continuity doctrine over the interval.',
    'Determines gain_flow. If the jurists capture, the arrangement is extraction-serving-administrators with a coordination story attached; if diffuse, a piton reading becomes available; if the descendants capture, it is a hybrid whose beneficiary is external to its administration.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(benefit_accrual_ambiguity, empirical, 'Who receives the extraction: descendants, jurists, or diffuse.').

omega_variable(
    coordination_extraction_boundary,
    'Is a shared method for settling textual meaning separable from the founder-taxonomy scope-limitation?',
    'Comparative constitutional practice: jurisdictions that fix meaning by original public meaning without treating founding-era exclusion as authoritative, and jurisdictions that treat the universal quantifier as governing.',
    'If separable, the taxonomy is extraction riding on a genuine coordination function and is removable without losing meaning-fixing; if inseparable, part of the measured extraction is the price of having any stable meaning at all.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_boundary, conceptual, 'Whether the coordination and extraction components are structurally separable.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(all_men_created_equal__originalist_reading, 0, 250).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(all__tr_t0, all_men_created_equal__originalist_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(all__tr_t50, all_men_created_equal__originalist_reading, theater_ratio, 50, 0.3).
narrative_ontology:measurement(all__tr_t100, all_men_created_equal__originalist_reading, theater_ratio, 100, 0.45).
narrative_ontology:measurement(all__tr_t150, all_men_created_equal__originalist_reading, theater_ratio, 150, 0.5).
narrative_ontology:measurement(all__tr_t200, all_men_created_equal__originalist_reading, theater_ratio, 200, 0.35).
narrative_ontology:measurement(all__tr_t250, all_men_created_equal__originalist_reading, theater_ratio, 250, 0.5).

% Extraction over time
narrative_ontology:measurement(all__be_t0, all_men_created_equal__originalist_reading, base_extractiveness, 0, 0.85).
narrative_ontology:measurement(all__be_t50, all_men_created_equal__originalist_reading, base_extractiveness, 50, 0.82).
narrative_ontology:measurement(all__be_t100, all_men_created_equal__originalist_reading, base_extractiveness, 100, 0.78).
narrative_ontology:measurement(all__be_t150, all_men_created_equal__originalist_reading, base_extractiveness, 150, 0.7).
narrative_ontology:measurement(all__be_t200, all_men_created_equal__originalist_reading, base_extractiveness, 200, 0.6).
narrative_ontology:measurement(all__be_t250, all_men_created_equal__originalist_reading, base_extractiveness, 250, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(all__su_t0, all_men_created_equal__originalist_reading, suppression_requirement, 0, 0.9).
narrative_ontology:measurement(all__su_t50, all_men_created_equal__originalist_reading, suppression_requirement, 50, 0.88).
narrative_ontology:measurement(all__su_t100, all_men_created_equal__originalist_reading, suppression_requirement, 100, 0.8).
narrative_ontology:measurement(all__su_t150, all_men_created_equal__originalist_reading, suppression_requirement, 150, 0.75).
narrative_ontology:measurement(all__su_t200, all_men_created_equal__originalist_reading, suppression_requirement, 200, 0.45).
narrative_ontology:measurement(all__su_t250, all_men_created_equal__originalist_reading, suppression_requirement, 250, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(all_men_created_equal__originalist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(all_men_created_equal__originalist_reading, universalist_reading).
narrative_ontology:affects_constraint(all_men_created_equal__originalist_reading, textualist_paradox_reading).

% DUAL FORMULATION NOTE:
% The kernel all_men_created_equal decomposes into structurally distinct readings: this one (founder-intent scope over the 18th-century taxonomy) fixes the class of rights-holders by original usage; universalist_reading treats the universal quantifier as governing and expands iteratively; textualist_paradox_reading reads the text's universal language against its restricted application as a performative contradiction. Each member authors epsilon for the standing arrangement under contest, not for the reformed order it would put in place.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

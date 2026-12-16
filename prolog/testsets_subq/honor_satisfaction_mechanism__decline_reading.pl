% ============================================================================
% CONSTRAINT STORY: honor_satisfaction_mechanism__decline_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_honor_satisfaction_mechanism__decline_reading, []).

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
 *   constraint_id: honor_satisfaction_mechanism__decline_reading
 *   human_readable: Honor Satisfaction Mechanism (Dueling) â Decline to Fringe Persistence
 *   domain: historical_sociology/legal_history/normative_systems
 *
 * SUMMARY:
 *   This story is one reading of the honor-satisfaction kernel: the decline
 *   reading. The honor satisfaction mechanism, of which dueling is the
 *   extreme form, coordinated reputation among a status class and extracted
 *   lethal risk from those bound by it. On this reading the practice did not
 *   become unintelligible; it persisted at declining frequency until fringe
 *   status, weakened by legal enforcement and rising social cost. Epsilon is
 *   assessed for the standing honor arrangement, not for the courts and
 *   reputational institutions that displaced it. The reading's siblings,
 *   contraction_reading and composite_reading, attribute the end state to
 *   cognitive contraction and to multiple concurrent mechanisms respectively.
 *
 * KEY AGENTS:
 *   - aristocratic_duelists: primary target (powerful/identity_locked) â bears the risk and compulsion of the code
 *   - young_officers_and_students: residual target (moderate/constrained) â carries the fringe practice's danger
 *   - military_honor_establishment: agenda setter and incidental beneficiary (institutional/constrained) â adjudicates and certifies satisfaction
 *   - state_legal_authorities: external agenda setter (institutional/mobile) â bans, prosecutes, and tolerates
 *   - women_of_the_honor_class: excluded (moderate/constrained) â reputational stakes without standing
 *   - bourgeois_press_readership: observer (organized/mobile) â audience whose valuation shifts the social cost
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(honor_satisfaction_mechanism__decline_reading, 0.2).
domain_priors:suppression_score(honor_satisfaction_mechanism__decline_reading, 0.25).
domain_priors:theater_ratio(honor_satisfaction_mechanism__decline_reading, 0.78).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(honor_satisfaction_mechanism__decline_reading, extractiveness, 0.2).
narrative_ontology:constraint_metric(honor_satisfaction_mechanism__decline_reading, suppression_requirement, 0.25).
narrative_ontology:constraint_metric(honor_satisfaction_mechanism__decline_reading, theater_ratio, 0.78).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(honor_satisfaction_mechanism__decline_reading, accessibility_collapse, 0.12).
narrative_ontology:constraint_metric(honor_satisfaction_mechanism__decline_reading, resistance, 0.2).

% --- Constraint claim ---
narrative_ontology:constraint_claim(honor_satisfaction_mechanism__decline_reading, piton).
narrative_ontology:human_readable(honor_satisfaction_mechanism__decline_reading, "Honor Satisfaction Mechanism (Dueling) â Decline to Fringe Persistence").
narrative_ontology:topic_domain(honor_satisfaction_mechanism__decline_reading, "historical_sociology/legal_history/normative_systems").

domain_priors:requires_active_enforcement(honor_satisfaction_mechanism__decline_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(honor_satisfaction_mechanism__decline_reading, 'df37107b-2d4f-44a1-b305-21f8f324ea6c').
narrative_ontology:cs_kernel_codification('df37107b-2d4f-44a1-b305-21f8f324ea6c', formalized).
narrative_ontology:cs_authority_grounding('df37107b-2d4f-44a1-b305-21f8f324ea6c', practice).
narrative_ontology:cs_interpretation_layer_present('df37107b-2d4f-44a1-b305-21f8f324ea6c').
narrative_ontology:cs_reading_relation('df37107b-2d4f-44a1-b305-21f8f324ea6c', honor_satisfaction_mechanism__contraction_reading, influences).
narrative_ontology:cs_reading_relation('df37107b-2d4f-44a1-b305-21f8f324ea6c', honor_satisfaction_mechanism__composite_reading, coexists_with).
narrative_ontology:cs_axiom('df37107b-2d4f-44a1-b305-21f8f324ea6c', foundational, attrition_without_categorical_rupture).
narrative_ontology:cs_axiom_status(attrition_without_categorical_rupture, holdable).
narrative_ontology:cs_axiom_grounding('df37107b-2d4f-44a1-b305-21f8f324ea6c', attrition_without_categorical_rupture, empirically_contingent).
narrative_ontology:cs_axiom('df37107b-2d4f-44a1-b305-21f8f324ea6c', secondary, residual_practice_remains_available).
narrative_ontology:cs_axiom_status(residual_practice_remains_available, holdable).
narrative_ontology:cs_axiom_grounding('df37107b-2d4f-44a1-b305-21f8f324ea6c', residual_practice_remains_available, empirically_contingent).
narrative_ontology:cs_reference_frame('df37107b-2d4f-44a1-b305-21f8f324ea6c', honor_satisfaction_as_live_obligation).
narrative_ontology:cs_drift_state('df37107b-2d4f-44a1-b305-21f8f324ea6c', post_war_mass_democratic_society, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('df37107b-2d4f-44a1-b305-21f8f324ea6c', '').
narrative_ontology:cs_kernel_id(honor_satisfaction_mechanism__decline_reading, honor_satisfaction_mechanism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(honor_satisfaction_mechanism__decline_reading, military_honor_establishment).
narrative_ontology:constraint_victim(honor_satisfaction_mechanism__decline_reading, aristocratic_duelists).
narrative_ontology:constraint_victim(honor_satisfaction_mechanism__decline_reading, young_officers_and_students).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Gentlemen of the honor class who must answer a challenge or lose standing. The code defines who they are: a refusal is not a private choice but a public demotion, so exit means ceasing to be the person they are. They bear the risk of death or injury, the cost of seconds, physicians, and travel, and the reputational accounting that follows every affair. By the end of the interval their numbers are small and aging, and the wider public barely attends to them.
narrative_ontology:constraint_stakeholder(honor_satisfaction_mechanism__decline_reading, aristocratic_duelists, payer,
    powerful, biographical, identity_locked, national).

% Subalterns and student fraternity members at the fringe of the practice, pressed by courts of honor or corps norms to satisfy challenges. They carry real risk for little public honor: the institution that once conferred broad standing now confers membership in a shrinking circle. Refusing brings career and membership consequences; complying brings danger and a ritual that outside society treats as archaic.
narrative_ontology:constraint_stakeholder(honor_satisfaction_mechanism__decline_reading, young_officers_and_students, payer,
    moderate, biographical, constrained, regional).

% Officers' courts of honor, seconds, and dueling associations that adjudicate whether a challenge must be answered, interpret the code, and certify satisfaction. They draw deference and disciplinary authority from administering it, and they are the ones who could reform or abolish it. By the end they preside over a ceremonial, shrinking practice; abolition would cost them their institutional identity more than it would gain them anything.
narrative_ontology:constraint_stakeholder(honor_satisfaction_mechanism__decline_reading, military_honor_establishment, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(honor_satisfaction_mechanism__decline_reading, military_honor_establishment, beneficiary).

% Legislatures, monarchs, prosecutors, and juries that ban dueling, punish it sporadically, and often tolerate it through lenient verdicts. Their enforcement becomes more credible over the interval and raises the cost of the practice; they bear none of the duellists' risks and can escalate or relax enforcement as politics allows.
narrative_ontology:constraint_stakeholder(honor_satisfaction_mechanism__decline_reading, state_legal_authorities, agenda_setter,
    institutional, generational, mobile, national).

% Women whose reputations are the object of many challenges and who bear the consequences of affairs fought over them, yet who have no standing to demand, refuse, or adjudicate satisfaction. Their fate is decided in a conversation they are not in; they may influence it privately, but the code gives them no voice, and widowhood and scandal are theirs to bear.
narrative_ontology:constraint_stakeholder(honor_satisfaction_mechanism__decline_reading, women_of_the_honor_class, excluded,
    moderate, biographical, constrained, national).

% The expanding reading public and press that report duels, moralize about them, and over time find them archaic. They neither fight nor adjudicate, but their changing valuation becomes the social cost that makes dueling less honorable; by the end they treat the practice as a curiosity rather than an exemplar.
narrative_ontology:constraint_stakeholder(honor_satisfaction_mechanism__decline_reading, bourgeois_press_readership, observer,
    organized, biographical, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(honor_satisfaction_mechanism__decline_reading, diffuse).
narrative_ontology:fixing_cost_class(honor_satisfaction_mechanism__decline_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: It coordinates honor accounting inside a status class: reputation becomes legible and verifiable, insults and claims courts cannot reach are settled, and membership is marked. A gentleman's standing is made credible by the possibility that he will answer.
% TRANSFER_FUNCTION: It moves risk of life and limb, time, and money from those who must answer challenges, and from their families, to the honor establishment that adjudicates and certifies satisfaction; it moves standing between challenger and challenged according to who satisfies the code.
% ABSENT_VOICES: Women, whose reputations are the object of many affairs but who have no standing in the code; the families of the dead; the laboring classes, who are outside the honor class and cannot demand satisfaction; religious authorities who condemn the practice. By the end, the excluded are most of society, for whom the practice is unintelligible or contemptible.
% DISAPPEARANCE_RATIONALE: Honor courts, seconds, dueling fraternities, and the officer discipline built on them would have to be replaced: disputes would migrate to courts, the press, and formal reputational systems. The rearrangement would be large at the start of the interval and modest by the end, because the practice has already been hollowed out.
% FOUNDING_PROBLEM: How does a status class settle insults, seduction, debt of honor, and other claims that ordinary courts cannot adjudicate, when reputation is the currency of trust and the state is weak or remote?
% FOUNDING_PROBLEM_CORROBORATION: The honor establishments attest that the problem is live: in their circle a man without honor remains defenseless. Legal historians, sociologists, and the courts themselves attest that it is substantially dead: defamation law, the press, and formal reputation systems absorb the function, and the practice's frequency falls by orders of magnitude. By the end, no body outside the beneficiaries treats dueling as a live necessity.
narrative_ontology:disappearance_verdict(honor_satisfaction_mechanism__decline_reading, world_rearranges).
narrative_ontology:founding_problem_status(honor_satisfaction_mechanism__decline_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(honor_satisfaction_mechanism__decline_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(honor_satisfaction_mechanism__decline_reading, 'none', 1).
narrative_ontology:epsilon_provenance(honor_satisfaction_mechanism__decline_reading, 0.2, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(honor_satisfaction_mechanism__decline_reading_tests).
:- end_tests(honor_satisfaction_mechanism__decline_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The end-state metrics describe the residue: extractiveness 0.20 because the practice governs almost no one; suppression 0.25 because the code's coercive hold is confined to small, identity-bound circles; theater ratio 0.78 because the remaining activity is largely ceremonial and membership-ritual; accessibility collapse 0.12 because courts, apology, and exit into civilian life are readily available; resistance 0.20 because little active opposition is needed against a fringe. The series carry the story: extraction and the code's own suppressive requirement decline while theater rises, the signature of attrition rather than a single rupture. The claimed type is authored from the structural judgment that the residue is inertial; the metrics are authored from the historical trajectory, and the two are not tuned to each other.
 *
 * PERSPECTIVAL GAP:
 *   From the honor establishment's seat the code is a valued order that maintains discipline and meaning; from the duellists' seat it is a coercive demand on their lives; from the state's seat it is a rival jurisdiction and a public-order problem; from women's seat it is a system that trades their reputations among people who do not consult them; from the reading public's seat it becomes, over time, an archaic spectacle. The engine computes these divergences from power and exit; the structural data above is what should produce them.
 *
 * DIRECTIONALITY LOGIC:
 *   The honor establishment is the structural beneficiary: it collects deference and disciplinary authority from administering the code, so its directionality sits toward the beneficiary end. Duelists and young officers are the targets: they bear the risk and the compulsion, and their identity-lock or constrained exit keeps them there, so their directionality sits toward the target end. The legal authorities are a suppressor that remains inside the honor culture, so their relation is mixed rather than beneficiary. Women bear consequences without standing, and the reading public is an audience whose valuation shifts the constraint's cost without paying it directly.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate of honor satisfaction outlived its function once courts, the press, and formal reputation systems absorbed the settlement of insults and the accounting of standing. The residue persists because the cost to its administrators of abolishing it, in identity and institutional purpose, exceeds the harm it now does. The classification matters: a pure extraction reading would overstate present coercion, a pure coordination reading would overstate present function, and a contraction reading would deny the persistence the record shows. The inertial middle is what this reading names, and the R5 fields record that the founding problem is contested rather than plainly dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between the decline reading and its siblings located: in the fact of the end state, or in the mechanism that produced it?',
    'Comparative process-tracing across jurisdictions: if persistence at fringe frequency is explained by continuous attrition of frequency, cost, and enforcement, the decline reading is supported; if contemporaries describe the practice as unthinkable rather than merely rare, the contraction reading is supported; if independent mechanisms each account for a portion, the composite reading is supported.',
    'If contraction is correct, the residual practice is an anachronism rather than a persisting mechanism and this constraint''s epsilon should be assessed discontinuously; if decline is correct, epsilon declines continuously and the practice remains conceptually available.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'One reading of the honor_satisfaction_mechanism kernel (decline) against contraction and composite readings.').

omega_variable(
    enforcement_versus_social_cost,
    'How much of the decline is attributable to state legal enforcement versus changing social valuation (bourgeois norms, religious objection, economic cost)?',
    'Cross-jurisdiction comparison of places with similar honor cultures but different legal regimes (England, France, Germany), together with prosecution and acquittal records and press commentary over the interval.',
    'If enforcement dominates, the constraint weakened because it was suppressed from outside; if social cost dominates, it weakened because its own participants stopped valuing it. The two imply different expected persistence at the fringe.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_versus_social_cost, empirical, 'Relative contribution of legal enforcement and social cost to the decline.').

omega_variable(
    residual_availability,
    'Does fringe persistence (student fencing, political duels, courts of honor) show that the mechanism remains conceptually available, or is it ceremonial survival of an emptied form?',
    'Examine whether fringe participants actually settle honor claims through satisfaction (availability) or perform a ritual with no adjudicative function (ceremony), and whether outsiders can still be challenged on honor grounds.',
    'If merely ceremonial, the residue is an inertial form maintained by identity; if available, the constraint is a dormant hybrid that could reactivate under changed conditions.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(residual_availability, conceptual, 'Whether fringe persistence evidences conceptual availability or ceremonial residue.').

omega_variable(
    honor_function_substitution,
    'Did courts, the press, and formal reputational systems functionally substitute for honor satisfaction, or did the practice decline for independent reasons?',
    'Compare the timing of legal-remedy expansion (defamation, divorce, policing) with the timing of dueling decline in each jurisdiction.',
    'If substitute institutions absorbed the function, the founding problem is dead and the residue is a zombie; if decline preceded substitution, the practice''s own internal costs drove it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(honor_function_substitution, empirical, 'Whether alternative institutions absorbed the honor function.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(honor_satisfaction_mechanism__decline_reading, 1750, 1950).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hono_tr_t1750, honor_satisfaction_mechanism__decline_reading, theater_ratio, 1750, 0.15).
narrative_ontology:measurement(hono_tr_t1790, honor_satisfaction_mechanism__decline_reading, theater_ratio, 1790, 0.18).
narrative_ontology:measurement(hono_tr_t1830, honor_satisfaction_mechanism__decline_reading, theater_ratio, 1830, 0.25).
narrative_ontology:measurement(hono_tr_t1870, honor_satisfaction_mechanism__decline_reading, theater_ratio, 1870, 0.38).
narrative_ontology:measurement(hono_tr_t1910, honor_satisfaction_mechanism__decline_reading, theater_ratio, 1910, 0.58).
narrative_ontology:measurement(hono_tr_t1950, honor_satisfaction_mechanism__decline_reading, theater_ratio, 1950, 0.78).

% Extraction over time
narrative_ontology:measurement(hono_be_t1750, honor_satisfaction_mechanism__decline_reading, base_extractiveness, 1750, 0.72).
narrative_ontology:measurement(hono_be_t1790, honor_satisfaction_mechanism__decline_reading, base_extractiveness, 1790, 0.7).
narrative_ontology:measurement(hono_be_t1830, honor_satisfaction_mechanism__decline_reading, base_extractiveness, 1830, 0.63).
narrative_ontology:measurement(hono_be_t1870, honor_satisfaction_mechanism__decline_reading, base_extractiveness, 1870, 0.48).
narrative_ontology:measurement(hono_be_t1910, honor_satisfaction_mechanism__decline_reading, base_extractiveness, 1910, 0.31).
narrative_ontology:measurement(hono_be_t1950, honor_satisfaction_mechanism__decline_reading, base_extractiveness, 1950, 0.2).

% Suppression requirement over time
narrative_ontology:measurement(hono_su_t1750, honor_satisfaction_mechanism__decline_reading, suppression_requirement, 1750, 0.75).
narrative_ontology:measurement(hono_su_t1790, honor_satisfaction_mechanism__decline_reading, suppression_requirement, 1790, 0.74).
narrative_ontology:measurement(hono_su_t1830, honor_satisfaction_mechanism__decline_reading, suppression_requirement, 1830, 0.7).
narrative_ontology:measurement(hono_su_t1870, honor_satisfaction_mechanism__decline_reading, suppression_requirement, 1870, 0.58).
narrative_ontology:measurement(hono_su_t1910, honor_satisfaction_mechanism__decline_reading, suppression_requirement, 1910, 0.38).
narrative_ontology:measurement(hono_su_t1950, honor_satisfaction_mechanism__decline_reading, suppression_requirement, 1950, 0.25).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(honor_satisfaction_mechanism__decline_reading, identity_coordination).
narrative_ontology:affects_constraint(honor_satisfaction_mechanism__decline_reading, honor_satisfaction_mechanism__contraction_reading).
narrative_ontology:affects_constraint(honor_satisfaction_mechanism__decline_reading, honor_satisfaction_mechanism__composite_reading).

% DUAL FORMULATION NOTE:
% The honor_satisfaction_mechanism kernel decomposes into three readings, each a separate constraint with its own epsilon: decline (continuous attrition, epsilon falling gradually while the practice stays available), contraction (category-level unthinkability, epsilon assessed discontinuously), and composite (mechanism-specific decomposition). This reading treats attrition as primary; the contraction reading is downstream in the sense that attrition creates the conditions for unthinkability.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

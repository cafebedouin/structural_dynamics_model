% ============================================================================
% CONSTRAINT STORY: honor_satisfaction_substrate__composite_overdetermined_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_honor_satisfaction_substrate__composite_overdetermined_reading, []).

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
 *   constraint_id: honor_satisfaction_substrate__composite_overdetermined_reading
 *   human_readable: Aristocratic Honor-Satisfaction Complex (Composite Overdetermined Reading)
 *   domain: historical_sociology/cultural_anthropology/legal_history
 *
 * SUMMARY:
 *   The aristocratic honor-satisfaction complex is the standing arrangement
 *   by which a class of armed near-equals maintained credible reputation
 *   through the enforceable prospect of the encounter, administered by courts
 *   of honor and under-written by a legal order that formally outlawed the
 *   practice while practically tolerating it. This reading treats the
 *   arrangement as a coupled system rather than as either a stable normative
 *   substrate or an autonomous cultural formation: legal-institutional
 *   pressure and the internal transformation of the honor code operated at
 *   the same time, and each fed the other, so that the practice's
 *   disappearance cannot be decomposed into independent exogenous and
 *   endogenous shares. Epsilon is authored for the standing arrangement
 *   (0.58), not for the dignity-culture alternative that eventually replaced
 *   it. The receipt surface records the composite's central claim: the gains
 *   of the honor economy accrued to the honor-bearing class, and the fix was
 *   not purchasable with any single lever (prohibitive), because prohibition
 *   without transformation did not work and transformation without
 *   prohibition was slow.
 *
 * KEY AGENTS:
 *   - - aristocratic_honor_elite: Primary beneficiary and primary target (powerful/identity_locked) - collects standing, bears lethal risk
 *   - - honor_tribunals: Agenda setter (institutional/constrained) - administers satisfaction
 *   - - crown_legal_authorities: Agenda setter (institutional/constrained) - suppresses by law
 *   - - bourgeois_professionals: Beneficiary (organized/mobile) - carries the rival honor currency
 *   - - aristocratic_women: Excluded (powerless/constrained) - no standing, bears consequences
 *   - - seconds_surgeons_servants: Payer (powerless/trapped) - bears practical risk without standing
 *   - - religious_refusers: Excluded (organized/constrained) - holds an alternative honor economy
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(honor_satisfaction_substrate__composite_overdetermined_reading, 0.58).
domain_priors:suppression_score(honor_satisfaction_substrate__composite_overdetermined_reading, 0.7).
domain_priors:theater_ratio(honor_satisfaction_substrate__composite_overdetermined_reading, 0.46).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(honor_satisfaction_substrate__composite_overdetermined_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(honor_satisfaction_substrate__composite_overdetermined_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(honor_satisfaction_substrate__composite_overdetermined_reading, theater_ratio, 0.46).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(honor_satisfaction_substrate__composite_overdetermined_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(honor_satisfaction_substrate__composite_overdetermined_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(honor_satisfaction_substrate__composite_overdetermined_reading, tangled_rope).
narrative_ontology:human_readable(honor_satisfaction_substrate__composite_overdetermined_reading, "Aristocratic Honor-Satisfaction Complex (Composite Overdetermined Reading)").
narrative_ontology:topic_domain(honor_satisfaction_substrate__composite_overdetermined_reading, "historical_sociology/cultural_anthropology/legal_history").

domain_priors:requires_active_enforcement(honor_satisfaction_substrate__composite_overdetermined_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(honor_satisfaction_substrate__composite_overdetermined_reading, '5bb1a728-69ca-4deb-bc80-84f20927cf19').
narrative_ontology:cs_kernel_codification('5bb1a728-69ca-4deb-bc80-84f20927cf19', distributed).
narrative_ontology:cs_authority_grounding('5bb1a728-69ca-4deb-bc80-84f20927cf19', practice).
narrative_ontology:cs_interpretation_layer_present('5bb1a728-69ca-4deb-bc80-84f20927cf19').
narrative_ontology:cs_reading_relation('5bb1a728-69ca-4deb-bc80-84f20927cf19', honor_satisfaction_substrate__practice_decline_reading, influences).
narrative_ontology:cs_reading_relation('5bb1a728-69ca-4deb-bc80-84f20927cf19', honor_satisfaction_substrate__cultural_contraction_reading, coexists_with).
narrative_ontology:cs_axiom('5bb1a728-69ca-4deb-bc80-84f20927cf19', foundational, decline_pathways_causally_entangled).
narrative_ontology:cs_axiom_status(decline_pathways_causally_entangled, holdable).
narrative_ontology:cs_axiom_grounding('5bb1a728-69ca-4deb-bc80-84f20927cf19', decline_pathways_causally_entangled, empirically_contingent).
narrative_ontology:cs_axiom('5bb1a728-69ca-4deb-bc80-84f20927cf19', secondary, honor_transformation_co_constituted_by_legal_pressure).
narrative_ontology:cs_axiom_status(honor_transformation_co_constituted_by_legal_pressure, holdable).
narrative_ontology:cs_axiom_grounding('5bb1a728-69ca-4deb-bc80-84f20927cf19', honor_transformation_co_constituted_by_legal_pressure, empirically_contingent).
narrative_ontology:cs_reference_frame('5bb1a728-69ca-4deb-bc80-84f20927cf19', coupled_honor_legal_regime).
narrative_ontology:cs_drift_state('5bb1a728-69ca-4deb-bc80-84f20927cf19', post_dueling_extinction_historiography, gap(practice_drift, severe, true)).
narrative_ontology:cs_created_at('5bb1a728-69ca-4deb-bc80-84f20927cf19', '').
narrative_ontology:cs_kernel_id(honor_satisfaction_substrate__composite_overdetermined_reading, honor_satisfaction_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(honor_satisfaction_substrate__composite_overdetermined_reading, aristocratic_honor_elite).
narrative_ontology:constraint_beneficiary(honor_satisfaction_substrate__composite_overdetermined_reading, honor_tribunals).
narrative_ontology:constraint_beneficiary(honor_satisfaction_substrate__composite_overdetermined_reading, bourgeois_professionals).
narrative_ontology:constraint_victim(honor_satisfaction_substrate__composite_overdetermined_reading, aristocratic_honor_elite).
narrative_ontology:constraint_victim(honor_satisfaction_substrate__composite_overdetermined_reading, aristocratic_women).
narrative_ontology:constraint_victim(honor_satisfaction_substrate__composite_overdetermined_reading, seconds_surgeons_servants).
narrative_ontology:constraint_vindicates(honor_satisfaction_substrate__composite_overdetermined_reading, honor_as_enforceable_social_credit).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The class whose standing the code defines. Its members collect precedence, offices, and deference from the honor economy, and each must demand or give satisfaction when insulted or lose the standing that makes his word credible. The encounter puts their lives at stake, and the code fuses their identity with their rank: refusing satisfaction is a kind of social death, so exit is not a decision any one of them can make a duel at a time.
narrative_ontology:constraint_stakeholder(honor_satisfaction_substrate__composite_overdetermined_reading, aristocratic_honor_elite, beneficiary,
    powerful, biographical, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(honor_satisfaction_substrate__composite_overdetermined_reading, aristocratic_honor_elite, payer).

% Courts of honor, seconds, and military honor councils that decide whether an insult requires satisfaction and in what form. They administer the code, increasingly steering disputes into arbitration and bloodless encounters, and their authority depends on the code's credibility. They can soften the code, but they cannot abandon it without surrendering their jurisdiction to the ordinary courts.
narrative_ontology:constraint_stakeholder(honor_satisfaction_substrate__composite_overdetermined_reading, honor_tribunals, agenda_setter,
    institutional, generational, constrained, national).

% Prosecutors, legislators, and magistrates who outlaw the encounter and prosecute it unevenly. Their enforcement is real but bounded: jurors, officers, and ministers are drawn from the same honor-bearing class, so convictions are rare and penalties light. They voice a deepening moral consensus while their practical leverage depends on the code already weakening from within.
narrative_ontology:constraint_stakeholder(honor_satisfaction_substrate__composite_overdetermined_reading, crown_legal_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Lawyers, physicians, merchants, journalists, and industrialists who carry an alternative currency of standing: credit, character, professional reputation, and respectability. They gain as the code erodes, because their standing does not depend on physical courage, and they staff the press, parliaments, and professions that press for prohibition. They are not outside the honor economy; they hold a different one.
narrative_ontology:constraint_stakeholder(honor_satisfaction_substrate__composite_overdetermined_reading, bourgeois_professionals, beneficiary,
    organized, generational, mobile, national).

% They can neither give nor receive satisfaction and have no seat on the tribunals, yet they are the stake of many challenges and they bear widowhood, scandal, and the reputational consequences of the men's honor. Their class privileges do not convert into standing within the code, and their interests are spoken for, if at all, by fathers, husbands, and brothers.
narrative_ontology:constraint_stakeholder(honor_satisfaction_substrate__composite_overdetermined_reading, aristocratic_women, excluded,
    powerless, biographical, constrained, national).

% They arrange the encounter, load the pistols, dress the wounds, and manage the consequences. They are legally exposed as accomplices when authorities prosecute and socially invisible when they do not. They carry practical risk and cost without honor standing of their own, and their livelihoods depend on the goodwill of the men whose affairs they manage.
narrative_ontology:constraint_stakeholder(honor_satisfaction_substrate__composite_overdetermined_reading, seconds_surgeons_servants, payer,
    powerless, biographical, trapped, local).

% Quakers, Mennonites, evangelical dissenters, and gentlemen who refuse on principle. Their standing rests on a religious community rather than on the code, which lets them refuse, but they pay with exclusion from offices, the officer corps, and polite society. Their persistence shows the code was never a natural fact, and their testimony is not admitted by the tribunals that decide what honor requires.
narrative_ontology:constraint_stakeholder(honor_satisfaction_substrate__composite_overdetermined_reading, religious_refusers, excluded,
    organized, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(honor_satisfaction_substrate__composite_overdetermined_reading, aristocratic_honor_elite).
narrative_ontology:fixing_cost_class(honor_satisfaction_substrate__composite_overdetermined_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: The honor code solved a real assurance problem among armed social equals: it made a gentleman's standing credible without constant violence, gave a shared procedure for settling insults when ordinary courts could not restore reputation, and coordinated mutual restraint by making the cost of aggression predictable. It also coordinated membership, deciding who counted as a gentleman, whose word could be trusted, and who could be armed without danger to his peers.
% TRANSFER_FUNCTION: It moved risk and standing: bodily risk from the class to individual principals, and from principals to their seconds, surgeons, and servants; status from those outside the honor circle to those inside it; and adjudicative legitimacy from the state's courts to the class's own tribunals. As the code eroded, it also moved honor from a courage-based currency to a credit, character, and respectability-based one.
% ABSENT_VOICES: Women, who had no standing to give or receive satisfaction but bore widowhood, scandal, and the reputational consequences; seconds, surgeons, and servants, who prepared and witnessed the encounters and were legally exposed; religious refusers, who were excluded from offices and the officer corps; and the dead, whose objections do not enter the record. The absence is structural: the tribunals were composed exclusively of honor-bearing men.
% DISAPPEARANCE_RATIONALE: If the honor-satisfaction complex vanished overnight, defamation law, the courts of honor, the officer corps' disciplinary codes, the credit system, and the whole economy of reputation would reorganize. The composite reading predicts rearrangement of both the legal-institutional arrangement and the currency of honor: after the practice's disappearance, honor migrated into new forms (professional reputation, military caste codes, nationalist honor) rather than being eliminated.
% FOUNDING_PROBLEM: In a society of armed near-equals where the state's courts could not restore personal standing, how could a gentleman's reputation be made credible, insults be settled without open feud, and the class be bound by a shared standard of conduct?
% FOUNDING_PROBLEM_CORROBORATION: Historians outside the honor-bearing class attest the problem and its fate, including McAleer on Wilhelmine Germany, Frevert on the German honor code, Nye on France, Kiernan on European dueling, and Hughes on Italy; court-of-honor records, military archives, and duel casualty statistics are the primary sources. No surviving honor tribunal attests its own obsolescence, and none should be expected to.
narrative_ontology:disappearance_verdict(honor_satisfaction_substrate__composite_overdetermined_reading, world_rearranges).
narrative_ontology:founding_problem_status(honor_satisfaction_substrate__composite_overdetermined_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(honor_satisfaction_substrate__composite_overdetermined_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(honor_satisfaction_substrate__composite_overdetermined_reading, 'none', 1).
narrative_ontology:epsilon_provenance(honor_satisfaction_substrate__composite_overdetermined_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(honor_satisfaction_substrate__composite_overdetermined_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(honor_satisfaction_substrate__composite_overdetermined_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(honor_satisfaction_substrate__composite_overdetermined_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metric authoring is independent of the type claim. Extractiveness falls from 0.72 to 0.58 across the interval because the code's hold over the class weakened as alternative currencies of standing matured; it does not fall to zero because the substrate migrated into the officer corps, the honor councils, and later nationalist and academic forms rather than vanishing. Suppression_requirement rises from 0.60 to a peak of 0.72 and settles at 0.70: legal enforcement hardened at the same time that the code's own sanctions thinned, so the coercive force changed hands rather than diminishing. Theater_ratio rises from 0.18 to 0.46 as satisfaction became increasingly ceremonial (deloping, first-blood conventions, arbitration by councils), so a growing share of the ritual's activity was performative. Accessibility_collapse (0.50) and resistance (0.45) are moderate: real alternatives existed and were pressed by real actors, and the code was defended by real institutions. All three temporal series share one time grid (T = 0, 30, 60, 90, 120, 150) so that no metric is sampled on a different schedule.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge structurally. From the honor elite's seat the arrangement is a genuine assurance system it maintains and suffers under; from the seconds' and servants' seat the same arrangement is a risk imposed without standing; from the women's seat it assigns consequences without a voice; from the tribunals' seat it is a jurisdiction to be preserved; from the crown's seat it is a rival enforcement order to be absorbed. The engine computes each seat's classification from power, exit, and beneficiary/victim position; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (aristocratic_honor_elite, honor_tribunals, bourgeois_professionals) sit toward the beneficiary end: the honor economy subsidizes their standing, and the bourgeois professionals are positively subsidized by its erosion. Payers (aristocratic_honor_elite in its second role, seconds_surgeons_servants, aristocratic_women) sit toward the target end: they bear risk, legal exposure, and reputational consequence. The elite appears in both sets because it is genuinely dual: it collects the standing and supplies the bodies. Women and servants are targets without any offsetting collection; the religious refusers are excluded rather than targeted, since their own community supplies an alternative standing. No explicit override is authored because the beneficiary/victim declarations plus exit options already encode the structural relationships the derivation reads.
 *
 * MANDATROPHY ANALYSIS:
 *   The composite reading guards against two mislabels. If the decline were read as pure exogenous suppression, the honor substrate would look like a coordination arrangement merely suppressed by law, and the persistence of honor after the duel would be invisible. If it were read as pure cultural transformation, the legal regime would be a symptom and the enforcement cost would be under-counted. The composite keeps both: the founding problem is contested (the reputation problem persists in transformed form while the practice's mandate is dead), and the disappearance verdict is world_rearranges (arrangements did depend on the complex). Because the status is contested rather than dead, the R5 mismatch consumer sees no capture or zombie signature, which is the honest result: this is neither a live institution nor a dead one wearing its own mask, but a substrate in transformation.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_selection_among_kernel_readings,
    'Is the practice''s decline best explained by exogenous enforcement, by endogenous transformation of the honor code, or by their entanglement?',
    'Process-tracing across jurisdictions with different prosecution regimes but shared honor discourse (Britain, France, Germany, Italy), sequencing legal-enforcement intensity against shifts in honor discourse in the same archives.',
    'If exogenous enforcement alone suffices, the substrate''s epsilon is low and the constraint is a suppressed practice rather than a transformed substrate; if endogenous transformation alone suffices, the legal regime is a symptom and the beneficiaries shift to the carriers of the new honor currency; if entangled, the coupled-system epsilon authored here (0.58) stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_selection_among_kernel_readings, empirical, 'Which reading of the honor kernel the evidence supports.').

omega_variable(
    causal_pathway_independence,
    'Were legal suppression and honor-code transformation independent causes, or did each cause the other?',
    'Temporal precedence and cross-jurisdiction comparison: whether prosecution intensity rose before or after honor-discourse shifts, and whether jurisdictions with weak enforcement still saw the code transform.',
    'If entangled as this reading claims, additive decomposition is invalid and the composite epsilon is the right one; if independent, the decline can be summed and the sibling readings are additive components.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(causal_pathway_independence, empirical, 'Independence versus entanglement of the two decline pathways.').

omega_variable(
    honor_substrate_persistence_after_duel,
    'Did the honor substrate survive the practice''s disappearance in transformed institutions (officer corps, academic fencing, nationalist honor), or was it replaced by dignity culture?',
    'Comparative ethnography of surviving honor communities and longitudinal discourse measures of honor vocabulary.',
    'If it survives, the constraint is a transformed substrate and its extraction is redistributed rather than eliminated; if replaced, the disappearance verdict is world_rearranges and the substrate is dead.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(honor_substrate_persistence_after_duel, conceptual, 'Whether the substrate persisted in transformed form or was replaced.').

omega_variable(
    theatrical_share_of_satisfaction,
    'How much of the encounter''s function was performative satisfaction rather than actual risk, and did the performative share rise over the interval?',
    'Duel records: casualty rates, deloping frequency, first-blood conventions, and the share of encounters settled by the councils without combat.',
    'If theater dominates late, the late constraint drifts toward inertial performance and part of its measured extraction is symbolic rather than borne.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(theatrical_share_of_satisfaction, empirical, 'Performative versus substantive satisfaction.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Was the coercion holding the honor code in place structural (legal exposure, ostracism, military discipline) or internalized (identity fused with honor, so refusal felt like annihilation)?',
    'Post-abolition trajectories: whether honor-bearing men continued to seek satisfaction after the councils were abolished, or whether the hold collapsed once the institution was removed.',
    'If internalized, the code''s effective suppression is higher than the legal measure and its decline required identity transformation, not only prohibition; if structural, prohibition is the sufficient lever.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Structural versus internalized coercion in the honor code.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(honor_satisfaction_substrate__composite_overdetermined_reading, 0, 150).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hono_tr_t0, honor_satisfaction_substrate__composite_overdetermined_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(hono_tr_t30, honor_satisfaction_substrate__composite_overdetermined_reading, theater_ratio, 30, 0.21).
narrative_ontology:measurement(hono_tr_t60, honor_satisfaction_substrate__composite_overdetermined_reading, theater_ratio, 60, 0.26).
narrative_ontology:measurement(hono_tr_t90, honor_satisfaction_substrate__composite_overdetermined_reading, theater_ratio, 90, 0.32).
narrative_ontology:measurement(hono_tr_t120, honor_satisfaction_substrate__composite_overdetermined_reading, theater_ratio, 120, 0.39).
narrative_ontology:measurement(hono_tr_t150, honor_satisfaction_substrate__composite_overdetermined_reading, theater_ratio, 150, 0.46).

% Extraction over time
narrative_ontology:measurement(hono_be_t0, honor_satisfaction_substrate__composite_overdetermined_reading, base_extractiveness, 0, 0.72).
narrative_ontology:measurement(hono_be_t30, honor_satisfaction_substrate__composite_overdetermined_reading, base_extractiveness, 30, 0.7).
narrative_ontology:measurement(hono_be_t60, honor_satisfaction_substrate__composite_overdetermined_reading, base_extractiveness, 60, 0.67).
narrative_ontology:measurement(hono_be_t90, honor_satisfaction_substrate__composite_overdetermined_reading, base_extractiveness, 90, 0.63).
narrative_ontology:measurement(hono_be_t120, honor_satisfaction_substrate__composite_overdetermined_reading, base_extractiveness, 120, 0.6).
narrative_ontology:measurement(hono_be_t150, honor_satisfaction_substrate__composite_overdetermined_reading, base_extractiveness, 150, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(hono_su_t0, honor_satisfaction_substrate__composite_overdetermined_reading, suppression_requirement, 0, 0.6).
narrative_ontology:measurement(hono_su_t30, honor_satisfaction_substrate__composite_overdetermined_reading, suppression_requirement, 30, 0.63).
narrative_ontology:measurement(hono_su_t60, honor_satisfaction_substrate__composite_overdetermined_reading, suppression_requirement, 60, 0.67).
narrative_ontology:measurement(hono_su_t90, honor_satisfaction_substrate__composite_overdetermined_reading, suppression_requirement, 90, 0.7).
narrative_ontology:measurement(hono_su_t120, honor_satisfaction_substrate__composite_overdetermined_reading, suppression_requirement, 120, 0.72).
narrative_ontology:measurement(hono_su_t150, honor_satisfaction_substrate__composite_overdetermined_reading, suppression_requirement, 150, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(honor_satisfaction_substrate__composite_overdetermined_reading, identity_coordination).
narrative_ontology:affects_constraint(honor_satisfaction_substrate__composite_overdetermined_reading, honor_satisfaction_substrate__practice_decline_reading).
narrative_ontology:affects_constraint(honor_satisfaction_substrate__composite_overdetermined_reading, honor_satisfaction_substrate__cultural_contraction_reading).

% DUAL FORMULATION NOTE:
% Constraint family honor_satisfaction_substrate. This composite reading links to its sibling readings under the shared kernel naming convention. If the coupled-system epsilon authored here is correct, the siblings' independent-pathway epsilon values are components of one process rather than alternative descriptions, and the family should be read together.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

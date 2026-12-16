% ============================================================================
% CONSTRAINT STORY: udhr_article_3__negative_liberty_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_udhr_article_3__negative_liberty_reading, []).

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
 *   constraint_id: udhr_article_3__negative_liberty_reading
 *   human_readable: UDHR Article 3 as a Negative-Liberty Shield: State Deprivation of Life or Liberty Only Through Narrow Procedural Justice
 *   domain: constitutional law / human rights / political philosophy
 *
 * SUMMARY:
 *   Article 3 of the Universal Declaration ('Everyone has the right to life,
 *   liberty and security of person') is a kernel: one persisting text that
 *   different parties read into different constraints. This story
 *   instantiates the negative-liberty reading, in which the article is a
 *   limit on state action, so that the state may deprive a person of life or
 *   liberty only through narrow, procedurally rigorous justice, and
 *   'security' means freedom from state violence rather than a claim on
 *   material provision. The standing arrangement under contest is the state's
 *   coercive apparatus of police, prosecution, custody, and execution, which
 *   simultaneously coordinates mutual restraint from private violence and
 *   extracts life, liberty, and bodily integrity from the people it holds,
 *   while conferring legitimacy, budget, and discretion on those who
 *   administer it. The story is generated as one clean reading: sibling
 *   readings are other constraints, not qualifications folded into this one.
 *
 * KEY AGENTS:
 *   - individual_rights_claimants: primary beneficiary (powerless/constrained) - shielded by the reading, but only through the machinery that coerces them
 *   - criminal_defense_bar: secondary beneficiary (moderate/mobile) - converts the shield into filings and collects standing from it
 *   - carceral_security_apparatus: agenda setter and receipt holder (institutional/arbitrage) - administers the deprivation and gains legitimacy from its procedural ratification
 *   - constitutional_courts: agenda setter (institutional/arbitrage) - set the width of the narrow-justice exception
 *   - legislative_majorities: agenda setter (organized/constrained) - authorize and fund the deprivation
 *   - capital_defendants: primary target (powerless/trapped) - face the ultimate deprivation under the narrowest procedure
 *   - pretrial_detainees: primary target (powerless/trapped) - bear deprivation before any finding of guilt
 *   - people_subject_to_police_force: primary target (powerless/trapped) - meet the state's force in the street, largely unreviewed
 *   - violence_affected_communities: excluded seat (powerless/constrained) - their security interest in protection from private violence is not heard by this reading
 *   - human_rights_treaty_bodies: analytical observer (organized/analytical) - see the comparative record and attest the founding problem from outside the benefiting parties
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(udhr_article_3__negative_liberty_reading, 0.63).
domain_priors:suppression_score(udhr_article_3__negative_liberty_reading, 0.77).
domain_priors:theater_ratio(udhr_article_3__negative_liberty_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(udhr_article_3__negative_liberty_reading, extractiveness, 0.63).
narrative_ontology:constraint_metric(udhr_article_3__negative_liberty_reading, suppression_requirement, 0.77).
narrative_ontology:constraint_metric(udhr_article_3__negative_liberty_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(udhr_article_3__negative_liberty_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(udhr_article_3__negative_liberty_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(udhr_article_3__negative_liberty_reading, tangled_rope).
narrative_ontology:human_readable(udhr_article_3__negative_liberty_reading, "UDHR Article 3 as a Negative-Liberty Shield: State Deprivation of Life or Liberty Only Through Narrow Procedural Justice").
narrative_ontology:topic_domain(udhr_article_3__negative_liberty_reading, "constitutional law / human rights / political philosophy").

domain_priors:requires_active_enforcement(udhr_article_3__negative_liberty_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(udhr_article_3__negative_liberty_reading, '5a4215ca-b250-4304-91da-f91c513d9b45').
narrative_ontology:cs_kernel_codification('5a4215ca-b250-4304-91da-f91c513d9b45', fixed_text).
narrative_ontology:cs_authority_grounding('5a4215ca-b250-4304-91da-f91c513d9b45', lineage).
narrative_ontology:cs_interpretation_layer_present('5a4215ca-b250-4304-91da-f91c513d9b45').
narrative_ontology:cs_reading_relation('5a4215ca-b250-4304-91da-f91c513d9b45', udhr_article_3__positive_entitlement_reading, forecloses).
narrative_ontology:cs_reading_relation('5a4215ca-b250-4304-91da-f91c513d9b45', udhr_article_3__procedural_hybrid_reading, coexists_with).
narrative_ontology:cs_axiom('5a4215ca-b250-4304-91da-f91c513d9b45', foundational, article_3_limits_state_coercion_only).
narrative_ontology:cs_axiom_status(article_3_limits_state_coercion_only, holdable).
narrative_ontology:cs_axiom_grounding('5a4215ca-b250-4304-91da-f91c513d9b45', article_3_limits_state_coercion_only, deontological).
narrative_ontology:cs_axiom('5a4215ca-b250-4304-91da-f91c513d9b45', foundational, security_means_freedom_from_state_violence).
narrative_ontology:cs_axiom_status(security_means_freedom_from_state_violence, holdable).
narrative_ontology:cs_axiom_grounding('5a4215ca-b250-4304-91da-f91c513d9b45', security_means_freedom_from_state_violence, conventional).
narrative_ontology:cs_reference_frame('5a4215ca-b250-4304-91da-f91c513d9b45', procedural_justice_constraint_on_state_killing).
narrative_ontology:cs_drift_state('5a4215ca-b250-4304-91da-f91c513d9b45', contemporary_mass_incarceration_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('5a4215ca-b250-4304-91da-f91c513d9b45', '').
narrative_ontology:cs_kernel_id(udhr_article_3__negative_liberty_reading, udhr_article_3).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(udhr_article_3__negative_liberty_reading, individual_rights_claimants).
narrative_ontology:constraint_beneficiary(udhr_article_3__negative_liberty_reading, criminal_defense_bar).
narrative_ontology:constraint_beneficiary(udhr_article_3__negative_liberty_reading, carceral_security_apparatus).
narrative_ontology:constraint_victim(udhr_article_3__negative_liberty_reading, capital_defendants).
narrative_ontology:constraint_victim(udhr_article_3__negative_liberty_reading, pretrial_detainees).
narrative_ontology:constraint_victim(udhr_article_3__negative_liberty_reading, people_subject_to_police_force).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% People who invoke Article 3 against the state after a killing, a detention, or an excessive use of force. What flows to them is a shield: the state must justify the deprivation on a narrow procedural record. What flows from them is the burden of proving the deprivation wrongful in a forum run by the same institution that did the depriving. Exit is constrained: they cannot leave the jurisdiction whose coercion they are contesting, and the remedy usually arrives as money or a changed sentence long after the harm.
narrative_ontology:constraint_stakeholder(udhr_article_3__negative_liberty_reading, individual_rights_claimants, beneficiary,
    powerless, biographical, constrained, national).

% Lawyers who convert Article 3 claims into filings, bail arguments, habeas petitions, and appeals. They collect fees, professional standing, and a share of interpretive authority over the article. They are mobile across jurisdictions and can select which claims to carry, which shapes which deprivations become visible in the record at all.
narrative_ontology:constraint_stakeholder(udhr_article_3__negative_liberty_reading, criminal_defense_bar, beneficiary,
    moderate, biographical, mobile, national).

% Police, prosecutors, and prison administrations that carry out the deprivation and determine its day-to-day form. They receive budgets, discretion, immunity, and legitimacy from the arrangement, since satisfying the procedural requirement ratifies what they did. They are arbitrage-grade: they can shift a person between arrest, charge, custody, and release, and can absorb a rights claim by adjusting the paperwork rather than the outcome.
narrative_ontology:constraint_stakeholder(udhr_article_3__negative_liberty_reading, carceral_security_apparatus, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(udhr_article_3__negative_liberty_reading, carceral_security_apparatus, beneficiary).

% Adjudicate whether a deprivation satisfies the procedural standard, thereby setting the width of the narrow-justice exception and deciding whether capital punishment, preventive detention, and police killings fall inside it. They are not targets of the constraint, but their doctrine can open or close the channel for everyone else, and they can reinterpret the standard without any external permission.
narrative_ontology:constraint_stakeholder(udhr_article_3__negative_liberty_reading, constitutional_courts, agenda_setter,
    institutional, generational, arbitrage, national).

% Enact the statutes that authorize detention, define the death penalty's scope, fund the apparatus, and set the procedural rules the courts then apply. Electoral pressure makes security legislation easy to expand and hard to retract; their exit from the arrangement is constrained by voters who would read leniency as danger.
narrative_ontology:constraint_stakeholder(udhr_article_3__negative_liberty_reading, legislative_majorities, agenda_setter,
    organized, biographical, constrained, national).

% Sit under a sentence in which the state proposes to take their life. The negative reading protects them most visibly here: the deprivation requires the narrowest procedure the state can muster. What flows from them is the entire appellate record; what flows to them is a lawyer, a stay, and a date. Exit is trapped: the only route out runs through the sovereign's own procedure or a commutation granted by the same executive.
narrative_ontology:constraint_stakeholder(udhr_article_3__negative_liberty_reading, capital_defendants, payer,
    powerless, biographical, trapped, national).

% Held before any finding of guilt, often on bail they cannot pay or on a risk assessment they cannot see or contest. They bear the deprivation while the procedural question is still open, and the jail's conditions are largely outside the article's reach. Exit is trapped in practice: pleading guilty is the fastest route out, which makes the procedure itself leverage over them.
narrative_ontology:constraint_stakeholder(udhr_article_3__negative_liberty_reading, pretrial_detainees, payer,
    powerless, biographical, trapped, local).

% Encounter the state's authority to kill or injure in the street, at a volume far exceeding what courts can review. The negative reading addresses them directly: security means freedom from state violence. Exit is trapped at the moment of encounter; afterwards, review is constrained by qualified immunity, evidentiary deference, and the cost of litigation.
narrative_ontology:constraint_stakeholder(udhr_article_3__negative_liberty_reading, people_subject_to_police_force, payer,
    powerless, immediate, trapped, local).

% Communities where state force and private violence both concentrate. Because the negative reading defines security against the state alone, their interest in protection from each other has no seat in the conversation except as an objection the reading does not hear. They would argue that the trade between liberty from the state and safety from neighbors is being made without them, and they cannot exit either the violence or the jurisdiction.
narrative_ontology:constraint_stakeholder(udhr_article_3__negative_liberty_reading, violence_affected_communities, excluded,
    powerless, biographical, constrained, local).

% The Human Rights Committee and special rapporteurs who issue general comments, hear individual communications, and document executions, disappearances, and custodial deaths. They sit outside any single state, see the comparative record, and produce most of the attestation for the founding problem that does not come from the states themselves. Their authority is advisory and their remedies non-coercive.
narrative_ontology:constraint_stakeholder(udhr_article_3__negative_liberty_reading, human_rights_treaty_bodies, observer,
    organized, generational, analytical, global).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Substitutes adjudication for private vengeance: a single authorized decision procedure over the use of force that lets strangers coordinate on mutual restraint and lets disputes terminate in judgment rather than feud. Article 3's negative reading supplies the outer boundary of that procedure, holding that life and liberty may be taken only through narrow justice.
% TRANSFER_FUNCTION: Moves life, liberty, and bodily integrity from the person to the state when procedure is satisfied; moves legitimacy, budget, and discretion from the governed to the security apparatus and the courts; and moves the cost of the state's errors onto the people it detains, executes, or kills.
% ABSENT_VOICES: People already killed by the state or dead in custody cannot object, and neither can those held incommunicado or outside a court's jurisdictional reach. Non-citizens detained at borders, people serving decades-long sentences who will age out of the political community, and communities for whom the stake is security from private violence rather than liberty from state violence are also structurally absent, appearing only as the excluded seat.
% DISAPPEARANCE_RATIONALE: If the negative limit vanished overnight, the procedural channel that constrains killing and detention would lose its outer boundary: courts would have no standard to apply, the security apparatus would face fewer reviewable constraints, and states would keep the monopoly of force without the obligation to justify how they use it. Detention and killings would not stop; they would proceed under looser forms of authorization, and private retaliation would likely grow where adjudication lost legitimacy.
% FOUNDING_PROBLEM: The record of state killing, disappearance, and lawless detention under the Nazi and Stalinist regimes, together with the absence of any international standard limiting what a sovereign may do to a person's life and liberty. Article 3 was drafted as the shortest possible statement that the state's power over life is bounded.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting parties by UN special rapporteurs on extrajudicial executions and on torture, the Human Rights Committee's General Comment 36, treaty-body concluding observations, and NGOs documenting unlawful killings and custodial deaths. Retentionist states, including major democracies, dispute the limit's scope, which itself corroborates that the founding problem persists rather than being settled.
narrative_ontology:disappearance_verdict(udhr_article_3__negative_liberty_reading, world_rearranges).
narrative_ontology:founding_problem_status(udhr_article_3__negative_liberty_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(udhr_article_3__negative_liberty_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(udhr_article_3__negative_liberty_reading, 'none', 1).
narrative_ontology:epsilon_provenance(udhr_article_3__negative_liberty_reading, 0.63, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(udhr_article_3__negative_liberty_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(udhr_article_3__negative_liberty_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(udhr_article_3__negative_liberty_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.63 at the interval's end) because, judged by this reading's own lights, the arrangement still takes life and liberty at scale: capital punishment survives in a minority of states, life sentences and pretrial detention are routine, custodial deaths and police killings are documented, and the procedure authorizes rather than prevents most of it. Suppression (0.77) is higher still because persistence depends on an enforcement apparatus, not on participant consent: custody, surveillance, prosecutorial charging power, and qualified immunity close the exits of the targets. Theater (0.34) is moderate: trials and appeals do real work, but a growing share of procedural activity legitimizes outcomes the record already determined. Accessibility collapse (0.50) is middling because litigation, political channels, and jurisdictional exit remain partly available once the arrangement is understood; resistance (0.60) reflects abolition movements, prisoner organizing, and treaty-body criticism. All three tracked metrics are authored on one shared time grid (0, 15, 30, 45, 60, 77, spanning 1948 to 2025) so no metric's end-state is silently substituted at earlier points: extractiveness and suppression climb through the Cold War, the mass-incarceration build, and the post-2001 security legislation, then flatten or dip slightly after the abolition wave and the decline in executions; theater climbs more slowly as procedural ritual expands. The final measurement of each series equals the story-level scalar.
 *
 * PERSPECTIVAL GAP:
 *   From the courts' and the apparatus's seat, Article 3 looks like genuine coordination: a constitutional floor that everyone benefits from and that the state itself is bound by. From the seats of the defendants, detainees, and people stopped in the street, the same structure operates as authorized force, where the procedure measures how much coercion will be certified rather than how much will be refused. The engine computes this divergence from the declared structural data; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   The carceral security apparatus sits nearest the beneficiary end: it collects the arrangement's legitimacy, budget, and discretion and pays almost nothing of its cost. Individual claimants and the defense bar also sit beneficiary-side, though claimants' exit is constrained enough that their subsidy is thin and conditional. Capital defendants, pretrial detainees, and people subjected to police force sit at the full-target end: they bear the deprivation, hold no exit that does not run through the sovereign's own procedure, and in the detainee case face a procedure that rewards self-incrimination with release. Violence-affected communities are structurally outside the transaction rather than targeted by it. Treaty bodies are analytical: no extraction and no subsidy, only observation.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem, arbitrary state killing and lawless detention, is still live, so this is not a straightforward mandatrophy of an obsolete mandate. The risk is the subtler one: a mandate that stays formally live while its function shifts to legitimizing the very apparatus it was written against. The R5 mismatch check is the diagnostic, and here founding_problem_status is live while disappearance_verdict is world_rearranges, which is the coherent pair, not the capture flag. The capture question is instead held open in the omega on where the gains land.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'Does Article 3''s text commit to the negative-liberty reading, or is it equally a warrant for positive provision and for procedural guarantees?',
    'Comparative state practice, the UDHR travaux preparatoires, and General Comment 36 of the Human Rights Committee on the right to life.',
    'If the text is genuinely plural, this story''s extractiveness is one reading-indexed value over a shared referent, and the kernel decomposes into sibling constraints rather than admitting one true reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'Which reading of Article 3''s fixed text the language actually under-determines.').

omega_variable(
    sibling_relation_contest,
    'Does the negative-liberty reading logically foreclose the positive-entitlement reading, or can a single framework hold both?',
    'Survey of jurisdictions that treat one article as both a limitation and a provision mandate, including dignity-based life jurisprudence.',
    'If a both-duties framework is coherent, the declared foreclosure toward the positive-entitlement sibling should be reclassified as coexistence, changing the kernel''s relation graph.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sibling_relation_contest, conceptual, 'Whether the foreclosure declared toward the positive-entitlement sibling is structurally real.').

omega_variable(
    authority_grounding_framing,
    'Is the interpretive authority for this reading best framed as lineage (fidelity to a founding text) or as distributed (competing state and treaty-body readings with no single adjudicator)?',
    'Mapping who actually settles Article 3 disputes: domestic courts, regional human rights courts, treaty bodies, or state practice.',
    'Under a distributed framing interpretation_layer_present is invalid and the commitment-system classification changes; under lineage framing it is valid as authored.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authority_grounding_framing, conceptual, 'Under-determination between lineage and distributed framings of the interpretive authority.').

omega_variable(
    capital_abolition_trajectory,
    'Is death-penalty contraction a durable reduction in the arrangement''s extractiveness or a policy oscillation?',
    'Time series of executions, retentionist-state counts, and moratoria, including reinstatement events after abolition.',
    'If durable, the late decline in extractiveness is a real reduction; if oscillatory, it should be read as a cycle and the extractiveness level as roughly stable.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(capital_abolition_trajectory, empirical, 'Whether late-period abolition durably reduces extractiveness.').

omega_variable(
    state_capture_of_gains,
    'Do the gains of the procedural arrangement accrue to the security apparatus, to individual rights claimants, or are they genuinely diffuse?',
    'Budget, immunity, and discretion data for police, prosecution, and prison systems compared with outcome data for claimants.',
    'If the apparatus captures the gains, gain_flow is a named seat and the constraint trends snare-ward under the receipt surface; if diffuse, the piton cell becomes available instead.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(state_capture_of_gains, empirical, 'Where the arrangement''s extraction actually lands.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(udhr_article_3__negative_liberty_reading, 0, 77).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(udhr_tr_t0, udhr_article_3__negative_liberty_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(udhr_tr_t15, udhr_article_3__negative_liberty_reading, theater_ratio, 15, 0.22).
narrative_ontology:measurement(udhr_tr_t30, udhr_article_3__negative_liberty_reading, theater_ratio, 30, 0.27).
narrative_ontology:measurement(udhr_tr_t45, udhr_article_3__negative_liberty_reading, theater_ratio, 45, 0.31).
narrative_ontology:measurement(udhr_tr_t60, udhr_article_3__negative_liberty_reading, theater_ratio, 60, 0.35).
narrative_ontology:measurement(udhr_tr_t77, udhr_article_3__negative_liberty_reading, theater_ratio, 77, 0.34).

% Extraction over time
narrative_ontology:measurement(udhr_be_t0, udhr_article_3__negative_liberty_reading, base_extractiveness, 0, 0.44).
narrative_ontology:measurement(udhr_be_t15, udhr_article_3__negative_liberty_reading, base_extractiveness, 15, 0.5).
narrative_ontology:measurement(udhr_be_t30, udhr_article_3__negative_liberty_reading, base_extractiveness, 30, 0.56).
narrative_ontology:measurement(udhr_be_t45, udhr_article_3__negative_liberty_reading, base_extractiveness, 45, 0.62).
narrative_ontology:measurement(udhr_be_t60, udhr_article_3__negative_liberty_reading, base_extractiveness, 60, 0.66).
narrative_ontology:measurement(udhr_be_t77, udhr_article_3__negative_liberty_reading, base_extractiveness, 77, 0.63).

% Suppression requirement over time
narrative_ontology:measurement(udhr_su_t0, udhr_article_3__negative_liberty_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(udhr_su_t15, udhr_article_3__negative_liberty_reading, suppression_requirement, 15, 0.6).
narrative_ontology:measurement(udhr_su_t30, udhr_article_3__negative_liberty_reading, suppression_requirement, 30, 0.66).
narrative_ontology:measurement(udhr_su_t45, udhr_article_3__negative_liberty_reading, suppression_requirement, 45, 0.72).
narrative_ontology:measurement(udhr_su_t60, udhr_article_3__negative_liberty_reading, suppression_requirement, 60, 0.78).
narrative_ontology:measurement(udhr_su_t77, udhr_article_3__negative_liberty_reading, suppression_requirement, 77, 0.77).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(udhr_article_3__negative_liberty_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(udhr_article_3__negative_liberty_reading, udhr_article_3__positive_entitlement_reading).
narrative_ontology:affects_constraint(udhr_article_3__negative_liberty_reading, udhr_article_3__procedural_hybrid_reading).

% DUAL FORMULATION NOTE:
% Constraint family udhr_article_3. The same seven-word sentence sustains three structurally distinct claims with different extractiveness, different beneficiary sets, and different failure modes: a negative limit on state deprivation (this story), a positive obligation of material provision, and a procedural floor that declines to resolve the substantive contest. They are linked rather than merged because changing the observable from 'state killing and detention' to 'material deprivation' changes the measured extraction, which by the invariance principle means a different constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

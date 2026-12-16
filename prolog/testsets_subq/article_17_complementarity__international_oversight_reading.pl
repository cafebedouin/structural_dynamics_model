% ============================================================================
% CONSTRAINT STORY: article_17_complementarity__international_oversight_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_article_17_complementarity__international_oversight_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: article_17_complementarity__international_oversight_reading
 *   human_readable: Article 17 Complementarity Gate (International Oversight Reading)
 *   domain: international_law/criminal_justice/state_sovereignty
 *
 * SUMMARY:
 *   Article 17 of the Rome Statute makes a case inadmissible where a state
 *   with jurisdiction is investigating or prosecuting it, 'unless the State
 *   is unwilling or unable genuinely to carry out the investigation or
 *   prosecution.' This story is one reading of that kernel: the reading on
 *   which complementarity is an accountability-trigger, the Court is guardian
 *   against impunity where states fail, 'unwilling or unable' is interpreted
 *   broadly enough to reach victor's justice and elite immunity, and the
 *   admissibility threshold is correspondingly low. The referent is the
 *   standing arrangement under contest -- Article 17 as operated -- not the
 *   reading's endorsed alternative; the metrics describe that arrangement's
 *   operation and the claim is what this reading holds it to be. The sibling
 *   reading, national_primacy_reading, treats the same text as a
 *   sovereignty-protection mechanism with a presumptively adequate national
 *   court and the burden on the ICC.
 *
 * KEY AGENTS:
 *   - icc_office_of_the_prosecutor: administrator (institutional/constrained) -- selects situations, brings admissibility challenges
 *   - assembly_of_states_parties: administrator (institutional/constrained) -- budget, elections, non-cooperation escalation
 *   - victims_in_unwilling_or_unable_states: declared beneficiary (powerless/trapped) -- named rationale of the mechanism, no control over case selection
 *   - security_council_permanent_members: beneficiary and agenda setter (institutional/arbitrage) -- shielded by the referral and deferral geometry
 *   - under_investigation_state_governments: payer (organized/constrained) -- bears sovereignty and cooperation costs
 *   - victims_under_security_council_conduct: payer (powerless/trapped) -- same harm, no forum
 *   - low_rank_accused_in_icc_custody: payer (moderate/trapped) -- bears the enforcement senior suspects do not
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(article_17_complementarity__international_oversight_reading, 0.58).
domain_priors:suppression_score(article_17_complementarity__international_oversight_reading, 0.66).
domain_priors:theater_ratio(article_17_complementarity__international_oversight_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(article_17_complementarity__international_oversight_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(article_17_complementarity__international_oversight_reading, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(article_17_complementarity__international_oversight_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(article_17_complementarity__international_oversight_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(article_17_complementarity__international_oversight_reading, resistance, 0.68).

% --- Constraint claim ---
narrative_ontology:constraint_claim(article_17_complementarity__international_oversight_reading, tangled_rope).
narrative_ontology:human_readable(article_17_complementarity__international_oversight_reading, "Article 17 Complementarity Gate (International Oversight Reading)").
narrative_ontology:topic_domain(article_17_complementarity__international_oversight_reading, "international_law/criminal_justice/state_sovereignty").

domain_priors:requires_active_enforcement(article_17_complementarity__international_oversight_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(article_17_complementarity__international_oversight_reading, '42511719-1cb4-4c53-8df6-7bb0aa51341c').
narrative_ontology:cs_kernel_codification('42511719-1cb4-4c53-8df6-7bb0aa51341c', fixed_text).
narrative_ontology:cs_authority_grounding('42511719-1cb4-4c53-8df6-7bb0aa51341c', practice).
narrative_ontology:cs_interpretation_layer_present('42511719-1cb4-4c53-8df6-7bb0aa51341c').
narrative_ontology:cs_reading_relation('42511719-1cb4-4c53-8df6-7bb0aa51341c', article_17_complementarity__national_primacy_reading, coexists_with).
narrative_ontology:cs_axiom('42511719-1cb4-4c53-8df6-7bb0aa51341c', foundational, complementarity_operates_as_accountability_trigger).
narrative_ontology:cs_axiom_status(complementarity_operates_as_accountability_trigger, holdable).
narrative_ontology:cs_axiom_grounding('42511719-1cb4-4c53-8df6-7bb0aa51341c', complementarity_operates_as_accountability_trigger, conventional).
narrative_ontology:cs_axiom('42511719-1cb4-4c53-8df6-7bb0aa51341c', foundational, icc_guardianship_over_impunity_gap_grounds_jurisdiction).
narrative_ontology:cs_axiom_status(icc_guardianship_over_impunity_gap_grounds_jurisdiction, holdable).
narrative_ontology:cs_axiom_grounding('42511719-1cb4-4c53-8df6-7bb0aa51341c', icc_guardianship_over_impunity_gap_grounds_jurisdiction, deontological).
narrative_ontology:cs_created_at('42511719-1cb4-4c53-8df6-7bb0aa51341c', '').
narrative_ontology:cs_kernel_id(article_17_complementarity__international_oversight_reading, article_17_complementarity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(article_17_complementarity__international_oversight_reading, victims_in_unwilling_or_unable_states).
narrative_ontology:constraint_beneficiary(article_17_complementarity__international_oversight_reading, security_council_permanent_members).
narrative_ontology:constraint_victim(article_17_complementarity__international_oversight_reading, under_investigation_state_governments).
narrative_ontology:constraint_victim(article_17_complementarity__international_oversight_reading, victims_under_security_council_conduct).
narrative_ontology:constraint_victim(article_17_complementarity__international_oversight_reading, low_rank_accused_in_icc_custody).
narrative_ontology:constraint_vindicates(article_17_complementarity__international_oversight_reading, duty_to_prosecute_atrocity_crimes).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Decides which situations to open, which cases within them to pursue, and when to argue that a state's domestic proceedings are not genuine. Bears the diplomatic cost of those choices directly: budget scrutiny from the Assembly, sanctions from non-party powers, and accusations of selectivity from the governments it investigates. Its authority depends on producing convictions it cannot obtain without state cooperation.
narrative_ontology:constraint_stakeholder(article_17_complementarity__international_oversight_reading, icc_office_of_the_prosecutor, agenda_setter,
    institutional, generational, constrained, global).

% The states-parties plenary body: it elects judges and prosecutors, sets the budget, and can escalate non-cooperation to the Security Council. It holds the Court's purse and its political license, and its members disagree sharply about how hard the admissibility gate should be pushed. Its leverage over the Court's operating choices is indirect but real and always present.
narrative_ontology:constraint_stakeholder(article_17_complementarity__international_oversight_reading, assembly_of_states_parties, agenda_setter,
    institutional, generational, constrained, global).

% People who survived mass killing, sexual violence, or forced displacement in states whose courts are collapsed, complicit, or prosecuting only one faction. They hold participation rights in proceedings and a claim to reparations if a case reaches conviction, but no power to open one; which situations get taken up is decided elsewhere. Testifying can expose them to retaliation from the authorities the Court's warrants target.
narrative_ontology:constraint_stakeholder(article_17_complementarity__international_oversight_reading, victims_in_unwilling_or_unable_states, beneficiary,
    powerless, biographical, trapped, local).

% Five states whose nationals and clients have never appeared on the Court's docket. They can refer situations and have done so selectively, can request deferral of investigations through the Security Council, and are not subject to surrenders their own forces would execute; three of the five are not parties at all. They bear none of the cooperation costs imposed on weaker states, and their posture ranges from financing the Court to sanctioning its officials.
narrative_ontology:constraint_stakeholder(article_17_complementarity__international_oversight_reading, security_council_permanent_members, beneficiary,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(article_17_complementarity__international_oversight_reading, security_council_permanent_members, agenda_setter).

% Governments whose officials or nationals are in preliminary examination, investigation, or under warrant. They answer admissibility challenges, produce records, and either surrender suspects or explain why not; refusal brings non-cooperation findings and referral upward. They argue the Court is selective, that their own courts are willing, and that the demands fall hardest on states with the least diplomatic protection. Their formal exit is withdrawal, which the Statute bars during an active investigation.
narrative_ontology:constraint_stakeholder(article_17_complementarity__international_oversight_reading, under_investigation_state_governments, payer,
    organized, generational, constrained, national).

% People harmed by the armed forces or allied militias of the states that sit on or shield from the Security Council, or by states outside the Statute entirely. Their situations are not opened: no jurisdiction, no referral, or an active deferral. They are the mirror image of the first victim seat -- same harm, different geopolitical address, no forum. They appear in the Court's public record mainly as preliminary-examination files that stay open for years.
narrative_ontology:constraint_stakeholder(article_17_complementarity__international_oversight_reading, victims_under_security_council_conduct, payer,
    powerless, biographical, trapped, regional).

% The men who reach The Hague are rarely the architects: mid-level commanders, militia leaders, a demolisher of shrines. They sit for years in detention through trial and appeal while warrants against heads of state go unexecuted. Their convictions are the Court's measurable output, and their rank is the visible signature of whom the mechanism can actually reach.
narrative_ontology:constraint_stakeholder(article_17_complementarity__international_oversight_reading, low_rank_accused_in_icc_custody, payer,
    moderate, biographical, trapped, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(article_17_complementarity__international_oversight_reading, security_council_permanent_members).
narrative_ontology:fixing_cost_class(article_17_complementarity__international_oversight_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one shared standard for deciding when an international court may take a case away from a national criminal justice system, so that 'the state is dealing with it' has a single adjudicable meaning across more than 120 states parties. Without such a standard, every state's claim to have handled an atrocity would weigh the same as every other's.
% TRANSFER_FUNCTION: Moves adjudicative authority, and the coercive demands that follow it -- surrender, evidence production, asset freezing, witness testimony -- from states to the Court; moves recognition and participation rights, and rarely material reparations, to victims; and moves the cost of compliance onto whichever state or suspect is actually reachable.
% ABSENT_VOICES: Populations harmed by Security Council members and their clients, and by non-party powers, are not in the room -- their situations never reach a chamber. Nor are defendants in sham domestic trials the Court declines to override. Both would argue that a guardian which cannot reach the powerful functions as a license rather than a check; they appear in the record only as preliminary-examination files and admissibility litigation.
% DISAPPEARANCE_RATIONALE: If Article 17's admissibility gate vanished overnight, every pending admissibility challenge (Kenya, Libya, Cote d'Ivoire, Georgia, Venezuela) would become moot, the Assembly would have to decide whether the Court holds primary jurisdiction over all atrocity crimes, states would face an unbounded cooperation obligation they never ratified, and existing withdrawal pressure would become mass exit. The docket, the budget, the cooperation regime, and every state party's negotiating position would reorganize at once.
% FOUNDING_PROBLEM: The 1998 Rome Conference had to reconcile two things that cannot both be maximized: a permanent court with real jurisdiction, which sovereign states would not join, and a court that could not touch a state protecting its own, which would be useless for the crimes it was built for. Article 17 was the compromise -- the Court acts only where a state is unwilling or unable.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting parties by the Office of the Prosecutor's public non-cooperation reports, the Assembly's non-cooperation debates, and the African Union's 2016-2017 withdrawal strategy -- all agree the underlying problem (impunity for atrocity crimes) is unsolved, though they disagree about whether the Court is solving it or re-describing it. The beneficiary seats are the weakest witnesses to their own arrangement; the strongest external evidence for the shifted-function reading is the dossier composition, which tracks weak-state vulnerability more visibly than crime incidence.
narrative_ontology:disappearance_verdict(article_17_complementarity__international_oversight_reading, world_rearranges).
narrative_ontology:founding_problem_status(article_17_complementarity__international_oversight_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(article_17_complementarity__international_oversight_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(article_17_complementarity__international_oversight_reading, 'none', 1).
narrative_ontology:epsilon_provenance(article_17_complementarity__international_oversight_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(article_17_complementarity__international_oversight_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(article_17_complementarity__international_oversight_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(article_17_complementarity__international_oversight_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.58) is authored for the arrangement as it operates, not for the ideal: warrants, admissibility challenges, and cooperation demands are real costs imposed on identifiable states and accused, and the mechanism's legitimating function runs alongside its accountability function. Suppression (0.66) is high because the Statute's coercive apparatus -- surrender obligations, non-cooperation findings, Security Council escalation -- rests on consent most states cannot revoke mid-investigation. Theater (0.42) is moderate: warrants against sitting heads of state have gone unexecuted for more than a decade while measurable output is a handful of mid-level convictions, yet the proceedings are not merely performative -- the Ntaganda, Ongwen, and Al Mahdi cases are real verdicts. Resistance (0.68) is documented: the US sanctions programs, the 2016-2017 African Union withdrawal strategy, the Philippines and Burundi withdrawals, Russia's 2016 withdrawal. Accessibility collapse (0.45) is middling because alternatives -- domestic prosecution, universal jurisdiction, hybrid tribunals -- remain live and the admissibility gate is exactly what decides between them. The temporal series runs on one shared grid (t=0 is the 1998 Rome Conference, t=30 is 2028): every tracked metric is authored at every point, values through t=25 are observed history, and t=30 is projected.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the prosecutor's chair the gate is a mandate with a budget: the question is whether a state is really doing the work, and often it is not. From an under-investigation government's chair the same gate is a sovereignty loss that lands on states with little diplomatic protection -- the governments that have faced it are mostly small, several are African, and the permanent members have faced it never. From a victim's seat in a collapsed state the gate is the only thing between them and nothing; from a victim's seat under permanent-member conduct it is a wall. From the accused's seat in custody it is the mechanism that reached them and not their superiors.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: victims in unwilling-or-unable states (the reading's named object, holding participation rights and reparations claims) and the permanent members (who bear no cooperation cost and whose exposure is structurally blocked by the referral and deferral geometry). Payers: under-investigation state governments (sovereignty and cooperation costs, constrained exit), victims under permanent-member conduct (no forum at all), and low-ranking accused in custody (who bear the enforcement the senior suspects do not). The derivation is designed to show an asymmetry worth reading: the failed-state victim seat is declared a beneficiary and therefore derives toward the subsidy end, which is precisely the measurement of how symbolic its recognition is -- standing, not remedies. The permanent-member seat derives toward subsidy too, and there the measurement is not symbolic at all.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem -- reconciling sovereignty with the impunity gap -- is live, so this is not mandatrophy in the classic sense: what the arrangement was built for has not gone away. The classification must prevent the opposite error, reading the arrangement as pure coordination because the coordination function is genuine. The gate does solve a real problem (one adjudicable meaning for 'the state is handling it') and it is also the channel through which a selective docket is legitimated. Tangled rope rather than snare because the coordination is not a cover story -- people who would otherwise be free are convicted -- and rather than rope because the costs fall asymmetrically on the states least able to resist them.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    admissibility_threshold_location,
    'Where does Article 17''s threshold actually sit: in the substantive ''unwilling or unable'' test, or in the ''same case'' and ''genuinely'' qualifiers that decide whether a domestic proceeding counts at all?',
    'Compare the Court''s admissibility rulings across the Libya (Gaddafi admitted, Al-Senussi inadmissible), Kenya, Cote d''Ivoire, and Georgia situations against each reading''s predicted outcomes: a consistent pattern of deferral where domestic proceedings are in good faith favors the national primacy reading, a consistent pattern of intervention where proceedings are sham-adjacent favors the oversight reading.',
    'If the threshold sits in the substantive test, this reading describes the Court correctly and its interventions are legitimate; if it sits in the ''same case'' qualifier, the sibling reading is correct and the same interventions are overreach. The classification of the constraint''s extractiveness moves with the answer.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(admissibility_threshold_location, conceptual, 'Kernel contest: this is the international_oversight_reading of article_17_complementarity; the national_primacy_reading relocates the threshold into the ''same case'' qualifier and puts the burden of proof on the ICC.').

omega_variable(
    selectivity_provenance,
    'Is the docket''s concentration on weak and non-aligned states produced by the complementarity structure itself -- referral triggers, deferral, non-cooperation, non-party status -- or by the distribution of atrocity criminality?',
    'Tabulate every situation opened by trigger mechanism (self-referral, state referral, Security Council referral, proprio motu) and by the target state''s power position; compare against independent atrocity-incidence estimates such as UCDP, ACLED, and OCHA reporting.',
    'If structural, the oversight reading''s accountability function is partly a legitimation function and the authored extractiveness is understated; if distributional, the reading holds and the claim of permanent-member shielding weakens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(selectivity_provenance, empirical, 'Whether the skewed docket is a property of the constraint or of the world it governs.').

omega_variable(
    sham_prosecution_net_effect,
    'When a state prosecutes the same person symbolically to keep jurisdiction, does the Court''s admissibility override help the people the reading names as beneficiaries, or harm them through stalled proceedings, lost years, and witness retaliation?',
    'Case-level comparison of domestic proceedings the Court accepted as adequate (Kenya 2016, Libya Al-Senussi) against those it rejected (Libya Gaddafi, Cote d''Ivoire Gbagbo), tracking trial outcome, detention conditions, witness safety, and victim participation rates.',
    'If the override harms more than it helps, the expanded victim set the reading claims is a declared beneficiary that is actually a payer, and its directionality moves toward the target end.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sham_prosecution_net_effect, empirical, 'Whether overriding sham domestic proceedings nets out in favor of victims.').

omega_variable(
    cooperation_dependence,
    'Is the constraint''s suppressive force real enforcement -- arrests, surrenders, asset freezes -- or norm-expressiveness that depends on state consent?',
    'Arrest rate for outstanding warrants, split by the suspect''s state''s power position and by whether that state is a party, a Security Council member, or a client of one.',
    'If norm-expressiveness dominates, the constraint sits closer to an inertial, theatrically maintained arrangement than to an enforced coordination mechanism; if enforcement is real, the authored suppression stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cooperation_dependence, empirical, 'Whether the suppressive force is enforcement or expression.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(article_17_complementarity__international_oversight_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(arti_tr_t0, article_17_complementarity__international_oversight_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement_basis(arti_tr_t0, observed).
narrative_ontology:measurement(arti_tr_t5, article_17_complementarity__international_oversight_reading, theater_ratio, 5, 0.18).
narrative_ontology:measurement_basis(arti_tr_t5, observed).
narrative_ontology:measurement(arti_tr_t10, article_17_complementarity__international_oversight_reading, theater_ratio, 10, 0.26).
narrative_ontology:measurement_basis(arti_tr_t10, observed).
narrative_ontology:measurement(arti_tr_t15, article_17_complementarity__international_oversight_reading, theater_ratio, 15, 0.34).
narrative_ontology:measurement_basis(arti_tr_t15, observed).
narrative_ontology:measurement(arti_tr_t20, article_17_complementarity__international_oversight_reading, theater_ratio, 20, 0.38).
narrative_ontology:measurement_basis(arti_tr_t20, observed).
narrative_ontology:measurement(arti_tr_t25, article_17_complementarity__international_oversight_reading, theater_ratio, 25, 0.41).
narrative_ontology:measurement_basis(arti_tr_t25, observed).
narrative_ontology:measurement(arti_tr_t30, article_17_complementarity__international_oversight_reading, theater_ratio, 30, 0.42).
narrative_ontology:measurement_basis(arti_tr_t30, projected).

% Extraction over time
narrative_ontology:measurement(arti_be_t0, article_17_complementarity__international_oversight_reading, base_extractiveness, 0, 0.35).
narrative_ontology:measurement_basis(arti_be_t0, observed).
narrative_ontology:measurement(arti_be_t5, article_17_complementarity__international_oversight_reading, base_extractiveness, 5, 0.4).
narrative_ontology:measurement_basis(arti_be_t5, observed).
narrative_ontology:measurement(arti_be_t10, article_17_complementarity__international_oversight_reading, base_extractiveness, 10, 0.47).
narrative_ontology:measurement_basis(arti_be_t10, observed).
narrative_ontology:measurement(arti_be_t15, article_17_complementarity__international_oversight_reading, base_extractiveness, 15, 0.52).
narrative_ontology:measurement_basis(arti_be_t15, observed).
narrative_ontology:measurement(arti_be_t20, article_17_complementarity__international_oversight_reading, base_extractiveness, 20, 0.55).
narrative_ontology:measurement_basis(arti_be_t20, observed).
narrative_ontology:measurement(arti_be_t25, article_17_complementarity__international_oversight_reading, base_extractiveness, 25, 0.56).
narrative_ontology:measurement_basis(arti_be_t25, observed).
narrative_ontology:measurement(arti_be_t30, article_17_complementarity__international_oversight_reading, base_extractiveness, 30, 0.58).
narrative_ontology:measurement_basis(arti_be_t30, projected).

% Suppression requirement over time
narrative_ontology:measurement(arti_su_t0, article_17_complementarity__international_oversight_reading, suppression_requirement, 0, 0.25).
narrative_ontology:measurement_basis(arti_su_t0, observed).
narrative_ontology:measurement(arti_su_t5, article_17_complementarity__international_oversight_reading, suppression_requirement, 5, 0.4).
narrative_ontology:measurement_basis(arti_su_t5, observed).
narrative_ontology:measurement(arti_su_t10, article_17_complementarity__international_oversight_reading, suppression_requirement, 10, 0.52).
narrative_ontology:measurement_basis(arti_su_t10, observed).
narrative_ontology:measurement(arti_su_t15, article_17_complementarity__international_oversight_reading, suppression_requirement, 15, 0.6).
narrative_ontology:measurement_basis(arti_su_t15, observed).
narrative_ontology:measurement(arti_su_t20, article_17_complementarity__international_oversight_reading, suppression_requirement, 20, 0.63).
narrative_ontology:measurement_basis(arti_su_t20, observed).
narrative_ontology:measurement(arti_su_t25, article_17_complementarity__international_oversight_reading, suppression_requirement, 25, 0.65).
narrative_ontology:measurement_basis(arti_su_t25, observed).
narrative_ontology:measurement(arti_su_t30, article_17_complementarity__international_oversight_reading, suppression_requirement, 30, 0.66).
narrative_ontology:measurement_basis(arti_su_t30, projected).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(article_17_complementarity__international_oversight_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(article_17_complementarity__international_oversight_reading, national_primacy_reading).
narrative_ontology:affects_constraint(article_17_complementarity__international_oversight_reading, article_16_security_council_deferral).

% DUAL FORMULATION NOTE:
% article_17_complementarity decomposes into two readings with different extractiveness. This story, the international_oversight_reading, treats the admissibility gate as rebuttable by evidence of domestic independence or intent deficits, producing a broad victim set and high cooperaion demands on shielding states. The national_primacy_reading treats the same gate as a jurisdictional bar with the ICC bearing the burden of proving inadmissibility, producing a narrow victim set and low extraction on states. The readings share a referent (Article 17 as operated) and differ in extractiveness because they locate the interpretive threshold differently -- this is a decomposition of a colloquial label into structurally distinct claims, not one constraint viewed from two angles.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

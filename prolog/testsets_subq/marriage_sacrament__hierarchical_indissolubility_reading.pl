% ============================================================================
% CONSTRAINT STORY: marriage_sacrament__hierarchical_indissolubility_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_marriage_sacrament__hierarchical_indissolubility_reading, []).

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
 *   constraint_id: marriage_sacrament__hierarchical_indissolubility_reading
 *   human_readable: Sacramental Indissolubility Under Hierarchical Adjudication
 *   domain: religious/canonical
 *
 * SUMMARY:
 *   This is the hierarchical_indissolubility_reading of the
 *   marriage_sacrament kernel: the position that a valid sacramental marriage
 *   constitutes an ontological bond no human power can dissolve, and that the
 *   hierarchy is the competent judge of whether such a bond exists. Under the
 *   Latin discipline, a Catholic who divorces civilly and remarries without a
 *   declaration of nullity is excluded from the Eucharist and confession, and
 *   obtaining a declaration requires a tribunal process with fees, delays,
 *   and evidentiary burdens. The reading is instantiated here as one clean
 *   constraint: a genuine coordination function (authoritative public
 *   determination of marital status, protection of the abandoned spouse's
 *   claim) is fused with asymmetric extraction (sacramental exclusion,
 *   procedural cost, professional fees) and active enforcement. The sibling
 *   civic_pastoral_reading relocates adjudication to the pastoral forum and
 *   treats indissolubility as an ideal; this story does not average over that
 *   dispute.
 *
 * KEY AGENTS:
 *   - roman_magisterium: agenda setter (institutional/identity_locked) - sets and teaches the doctrine, claims adjudicative authority
 *   - diocesan_tribunals: agenda setter and operational beneficiary (institutional/arbitrage) - adjudicate nullity, collect fees, control delay
 *   - canon_law_professionals: beneficiary (organized/mobile) - earn fees and standing from the process
 *   - divorced_catholics_seeking_remarriage: primary payer (powerless/constrained) - bear fees, delay, and sacramental exclusion
 *   - civilly_remarried_catholics: primary payer (powerless/identity_locked) - excluded from sacraments while remaining in the Church
 *   - parish_clergy: local enforcer (moderate/constrained) - apply the discipline face to face
 *   - pastoral_theologians: excluded voice (moderate/mobile) - hold the sibling reading, not seated in adjudication
 *   - eastern_catholic_churches: observer (institutional/constrained) - practice oikonomia in communion with Rome
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(marriage_sacrament__hierarchical_indissolubility_reading, 0.62).
domain_priors:suppression_score(marriage_sacrament__hierarchical_indissolubility_reading, 0.7).
domain_priors:theater_ratio(marriage_sacrament__hierarchical_indissolubility_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(marriage_sacrament__hierarchical_indissolubility_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(marriage_sacrament__hierarchical_indissolubility_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(marriage_sacrament__hierarchical_indissolubility_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(marriage_sacrament__hierarchical_indissolubility_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(marriage_sacrament__hierarchical_indissolubility_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(marriage_sacrament__hierarchical_indissolubility_reading, tangled_rope).
narrative_ontology:human_readable(marriage_sacrament__hierarchical_indissolubility_reading, "Sacramental Indissolubility Under Hierarchical Adjudication").
narrative_ontology:topic_domain(marriage_sacrament__hierarchical_indissolubility_reading, "religious/canonical").

domain_priors:requires_active_enforcement(marriage_sacrament__hierarchical_indissolubility_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(marriage_sacrament__hierarchical_indissolubility_reading, 'b8b90708-948c-4c29-96bb-c92a3648c956').
narrative_ontology:cs_kernel_codification('b8b90708-948c-4c29-96bb-c92a3648c956', formalized).
narrative_ontology:cs_authority_grounding('b8b90708-948c-4c29-96bb-c92a3648c956', lineage).
narrative_ontology:cs_interpretation_layer_present('b8b90708-948c-4c29-96bb-c92a3648c956').
narrative_ontology:cs_reading_relation('b8b90708-948c-4c29-96bb-c92a3648c956', marriage_sacrament__civic_pastoral_reading, coexists_with).
narrative_ontology:cs_axiom('b8b90708-948c-4c29-96bb-c92a3648c956', foundational, indissolubility_is_ontological_not_aspirational).
narrative_ontology:cs_axiom_status(indissolubility_is_ontological_not_aspirational, holdable).
narrative_ontology:cs_axiom_grounding('b8b90708-948c-4c29-96bb-c92a3648c956', indissolubility_is_ontological_not_aspirational, deontological).
narrative_ontology:cs_axiom('b8b90708-948c-4c29-96bb-c92a3648c956', foundational, hierarchy_is_competent_judge_of_bond_validity).
narrative_ontology:cs_axiom_status(hierarchy_is_competent_judge_of_bond_validity, holdable).
narrative_ontology:cs_axiom_grounding('b8b90708-948c-4c29-96bb-c92a3648c956', hierarchy_is_competent_judge_of_bond_validity, conventional).
narrative_ontology:cs_reference_frame('b8b90708-948c-4c29-96bb-c92a3648c956', ontological_bond_with_hierarchical_judication).
narrative_ontology:cs_drift_state('b8b90708-948c-4c29-96bb-c92a3648c956', contemporary_synodal_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('b8b90708-948c-4c29-96bb-c92a3648c956', '').
narrative_ontology:cs_kernel_id(marriage_sacrament__hierarchical_indissolubility_reading, marriage_sacrament).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(marriage_sacrament__hierarchical_indissolubility_reading, roman_magisterium).
narrative_ontology:constraint_beneficiary(marriage_sacrament__hierarchical_indissolubility_reading, diocesan_tribunals).
narrative_ontology:constraint_beneficiary(marriage_sacrament__hierarchical_indissolubility_reading, canon_law_professionals).
narrative_ontology:constraint_victim(marriage_sacrament__hierarchical_indissolubility_reading, divorced_catholics_seeking_remarriage).
narrative_ontology:constraint_victim(marriage_sacrament__hierarchical_indissolubility_reading, civilly_remarried_catholics).
narrative_ontology:constraint_vindicates(marriage_sacrament__hierarchical_indissolubility_reading, indissolubility_constitutive_doctrine).
narrative_ontology:constraint_vindicates(marriage_sacrament__hierarchical_indissolubility_reading, hierarchical_competence_over_marital_status).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Teaches that a ratified and consummated sacramental marriage is indissoluble by any human power and that the Church's courts are competent to judge its validity. Its authority over the sacraments is bound up with this claim: conceding that the bond can be dissolved by the parties or by pastoral decision would transfer jurisdiction away from the hierarchy. It can and does reform procedure, while reaffirming the doctrine.
narrative_ontology:constraint_stakeholder(marriage_sacrament__hierarchical_indissolubility_reading, roman_magisterium, agenda_setter,
    institutional, generational, identity_locked, global).

% Hear nullity cases and issue sentences that decide whether a petitioner may marry sacramentally. Judges, defenders of the bond, auditors, and notaries are appointed within a diocese; fees, staffing, and backlog vary widely, and the grounds accepted differ across tribunals. Their discretion is the point where the abstract claim becomes an individual's outcome.
narrative_ontology:constraint_stakeholder(marriage_sacrament__hierarchical_indissolubility_reading, diocesan_tribunals, agenda_setter,
    institutional, biographical, arbitrage, regional).
narrative_ontology:stakeholder_secondary_role(marriage_sacrament__hierarchical_indissolubility_reading, diocesan_tribunals, beneficiary).

% Advocates, procurators, and periti earn fees and professional standing by navigating an opaque process for petitioners. Their expertise is needed because grounds and procedures are technical; they can move between dioceses and between ecclesiastical and civil legal practice, so they are not captive to any single tribunal.
narrative_ontology:constraint_stakeholder(marriage_sacrament__hierarchical_indissolubility_reading, canon_law_professionals, beneficiary,
    organized, biographical, mobile, national).

% Petition a tribunal, often pay fees, wait months or years, gather witnesses and documents, and must prove a ground they may not understand or accept. If they remarry civilly without a declaration, they are barred from communion and confession; if they remain single, they carry the bond alone. Their options are to stay celibate, stay without sacraments, or leave the Church.
narrative_ontology:constraint_stakeholder(marriage_sacrament__hierarchical_indissolubility_reading, divorced_catholics_seeking_remarriage, payer,
    powerless, biographical, constrained, local).

% Live in a civil marriage while canonically married to someone else, and are excluded from the Eucharist and from roles such as lector or godparent unless a declaration of nullity is obtained. Many remain because Catholic identity is constitutive of who they are; leaving would be a self-loss rather than a release, so they stay and absorb the exclusion.
narrative_ontology:constraint_stakeholder(marriage_sacrament__hierarchical_indissolubility_reading, civilly_remarried_catholics, payer,
    powerless, biographical, identity_locked, local).

% Administer communion and confession locally and apply the discipline face to face. They are bound by the bishop and by canon law but exercise judgment about individual cases, and they bear the relational cost of refusing sacraments to people they know. Some seek pastoral solutions; others enforce strictly.
narrative_ontology:constraint_stakeholder(marriage_sacrament__hierarchical_indissolubility_reading, parish_clergy, agenda_setter,
    moderate, biographical, constrained, local).

% Hold that marriage is a human relationship subject to failure and that indissolubility is an ideal requiring discernment. They are consulted unevenly, do not sit as judges in tribunals, and some have been disciplined for public dissent; they would reshape the process if they had authority, but they do not occupy the adjudicating seat.
narrative_ontology:constraint_stakeholder(marriage_sacrament__hierarchical_indissolubility_reading, pastoral_theologians, excluded,
    moderate, biographical, mobile, regional).

% Practice oikonomia, permitting a second marriage after divorce with penitential discipline, while remaining in communion with Rome. They do not adjudicate Latin marriages, but their existence shows that the indissolubility claim and the Latin procedural discipline are not the same thing, a fact the Latin system does not have to answer for in its own courts.
narrative_ontology:constraint_stakeholder(marriage_sacrament__hierarchical_indissolubility_reading, eastern_catholic_churches, observer,
    institutional, generational, constrained, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(marriage_sacrament__hierarchical_indissolubility_reading, roman_magisterium).
narrative_ontology:fixing_cost_class(marriage_sacrament__hierarchical_indissolubility_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single, publicly reliable determination of marital status across generations, so that legitimacy, inheritance, care obligations, and sacramental membership do not depend on each spouse's self-report or on the more powerful party's will.
% TRANSFER_FUNCTION: Moves the power to declare a marriage null or dissolved from the spouses to a hierarchical tribunal, and moves sacramental access (Eucharist, confession, parish roles) away from those who civilly remarry; it also moves money in tribunal fees and canonical professional services.
% ABSENT_VOICES: Civilly remarried Catholics who are denied the sacraments, and the pastoral theologians who hold the sibling reading, are not in the adjudicating room; they can petition but cannot judge, and they are excluded from the body that sets doctrine. Eastern Catholic practice is present in the communion but absent from Latin adjudication.
% DISAPPEARANCE_RATIONALE: If the ontological claim and hierarchical adjudication vanished overnight, the tribunal system, the canon-law professions, the communion discipline, and the status of millions of civilly remarried Catholics would reorganize immediately; inheritance and legitimacy rules would fall entirely to civil law, and the sacramental economy would have to reconstitute its concept of marriage.
% FOUNDING_PROBLEM: In a society where marriage organized property, kinship, and legitimacy, the Church needed a single authoritative way to determine who was married to whom, and to prevent marital dissolution from becoming a function of the more powerful spouse's will.
% FOUNDING_PROBLEM_CORROBORATION: The magisterium attests the founding problem as still live, citing the protection of the bond and of the abandoned spouse. Outside the beneficiary set: medieval and family historians corroborate that ecclesiastical jurisdiction originally organized legitimacy, inheritance, and property; Eastern Catholic canonists attest that a different discipline is compatible with the same communion; divorced and remarried Catholics and pastoral theologians attest that civil law now performs the status-determination function and that the remaining function is sacramental control. No tribunal attests the genealogy independently of its own institutional interest.
narrative_ontology:disappearance_verdict(marriage_sacrament__hierarchical_indissolubility_reading, world_rearranges).
narrative_ontology:founding_problem_status(marriage_sacrament__hierarchical_indissolubility_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(marriage_sacrament__hierarchical_indissolubility_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(marriage_sacrament__hierarchical_indissolubility_reading, 'none', 1).
narrative_ontology:epsilon_provenance(marriage_sacrament__hierarchical_indissolubility_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(marriage_sacrament__hierarchical_indissolubility_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(marriage_sacrament__hierarchical_indissolubility_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(marriage_sacrament__hierarchical_indissolubility_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.62) is substantial rather than total: the arrangement performs a real coordination function (publicly determinable marital status, protection of the abandoned spouse, stability of inheritance and care obligations), but it also imposes costs that fall asymmetrically - tribunal fees and delays, exclusion from the Eucharist and confession - on people who have already lost a marriage. Suppression (0.70) exceeds extractiveness because the discipline is enforced by sacramental denial and moral sanction rather than by consent. Theater (0.30) is moderate: tribunals do real adjudication, but the expansion of nullity grounds makes the ontological bond increasingly declarative of what parties and judges construct. The three series share one time grid (0,10,20,30,40,50,60) so every metric is authored at every examined point: extractiveness dips after the mid-century reform, rises again with the codification and the later procedural reform; suppression declines as penalties soften but plateaus at the communion discipline.
 *
 * PERSPECTIVAL GAP:
 *   From the magisterium's seat the arrangement protects the bond and the weaker spouse; from the tribunal's seat it is a jurisdictional duty and a professional field; from the civilly remarried Catholic's seat it is a status they cannot alter and an exclusion they cannot appeal; from the parish clergy's seat it is a face-to-face relational burden. The engine computes these seats separately from the structural data; the story does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The magisterium and the tribunals are declared beneficiaries and sit near the beneficiary end (low d): the constraint grounds their authority and supplies their jurisdiction. Canon-law professionals are secondary beneficiaries with high mobility. Divorced Catholics seeking remarriage and civilly remarried Catholics are the declared victims and sit near the target end (high d): they bear the costs and have constrained or identity-locked exit. Parish clergy sit mid-range: they administer the constraint and are bound by it. Eastern Catholic churches are an observer seat: in communion but not subject to Latin adjudication.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two mislabels. It prevents rope: the coordination function is real, but costs are not shared symmetrically and exits are suppressed by sacramental denial, so the arrangement is not a minimal-overhead solution. It also prevents pure snare: status determination and protection of abandoned spouses are genuine goods, and many participants affirm the bond. The R5 question is whether the mandate has outlived its function: civil law now determines legitimacy, property, and dependency, and if the remaining function is sacramental control the arrangement is a mandate in atrophy. The founding problem is recorded as contested rather than dead because the sacramental problem remains real for believers even where the civil problem is solved.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'The marriage_sacrament kernel supports multiple readings; this story instantiates hierarchical_indissolubility_reading. Where do sibling readings such as civic_pastoral_reading diverge structurally from it?',
    'Compare the readings on the two axes they dispute - the locus of adjudication (hierarchical tribunal vs. pastoral forum and conscience) and the status of indissolubility (constitutive ontology vs. regulative ideal) - by generating both as separate epsilon-invariant stories and comparing extraction profiles.',
    'If the divergence is real, the readings produce different victim sets and different extraction: relocating adjudication to the pastoral forum lowers the payer seats'' burden and raises the discretionary burden on clergy; treating indissolubility as an ideal would make annulment unnecessary without by itself dissolving the bond.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-frame omega recording that this is one reading of a contested kernel.').

omega_variable(
    ontological_bond_vs_juridical_construct,
    'Is the indissoluble bond an ontological reality the tribunal merely declares, or does the tribunal''s power to declare nullity - with varying grounds and rates - show that the bond''s boundaries are juridically constructed?',
    'Compare nullity rates and accepted grounds across dioceses and over time, and examine whether grounds function as definitions of the bond or as post hoc releases.',
    'If juridically constructed, the naturalness claim is a false summit and the constraint''s classification shifts toward extraction; if ontological, the tribunal is declarative and the extraction is the price of a real coordination good.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ontological_bond_vs_juridical_construct, conceptual, 'Whether indissolubility is discovered or administered.').

omega_variable(
    procedural_burden_vs_sacramental_exclusion,
    'How much of the payer seats'' burden is procedural (fees, delay, evidentiary demands) versus sacramental exclusion itself?',
    'Compare short-process, fee-waiving dioceses against high-cost, high-delay dioceses and measure participation outcomes.',
    'If procedural, reform can reduce extraction without touching doctrine; if exclusion dominates, only doctrinal or disciplinary change matters.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(procedural_burden_vs_sacramental_exclusion, empirical, 'Decomposition of the burden borne by divorced and remarried Catholics.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is the suppression experienced by civilly remarried Catholics structural (formal denial of sacraments) or internalized (shame, self-exclusion, fear)?',
    'Post-change trajectory: if formal admission is granted and participation remains low, the suppression is substantially internalized.',
    'If internalized, formal liberalization under-delivers and effective suppression is higher than the formal measure; if structural, changing the discipline resolves it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Structural vs. internalized suppression mechanism.').

omega_variable(
    eastern_oikonomia_comparability,
    'Does the Eastern Catholic practice of oikonomia show that the Latin discipline is contingent rather than entailed by the doctrine?',
    'Compare the canonical traditions: does the East treat a second marriage as a new bond under penitential discipline, or as the same bond under economy? Consult Eastern canonists.',
    'If the same magisterium tolerates a different practice, the ontological reading must explain why the bond is indissoluble in the West but economically soluble in the East, which weakens the claim that hierarchical adjudication of indissolubility is constitutive.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(eastern_oikonomia_comparability, conceptual, 'Whether Eastern practice relativizes the Latin discipline.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(marriage_sacrament__hierarchical_indissolubility_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(marr_tr_t0, marriage_sacrament__hierarchical_indissolubility_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(marr_tr_t10, marriage_sacrament__hierarchical_indissolubility_reading, theater_ratio, 10, 0.2).
narrative_ontology:measurement(marr_tr_t20, marriage_sacrament__hierarchical_indissolubility_reading, theater_ratio, 20, 0.24).
narrative_ontology:measurement(marr_tr_t30, marriage_sacrament__hierarchical_indissolubility_reading, theater_ratio, 30, 0.28).
narrative_ontology:measurement(marr_tr_t40, marriage_sacrament__hierarchical_indissolubility_reading, theater_ratio, 40, 0.32).
narrative_ontology:measurement(marr_tr_t50, marriage_sacrament__hierarchical_indissolubility_reading, theater_ratio, 50, 0.3).
narrative_ontology:measurement(marr_tr_t60, marriage_sacrament__hierarchical_indissolubility_reading, theater_ratio, 60, 0.3).

% Extraction over time
narrative_ontology:measurement(marr_be_t0, marriage_sacrament__hierarchical_indissolubility_reading, base_extractiveness, 0, 0.58).
narrative_ontology:measurement(marr_be_t10, marriage_sacrament__hierarchical_indissolubility_reading, base_extractiveness, 10, 0.52).
narrative_ontology:measurement(marr_be_t20, marriage_sacrament__hierarchical_indissolubility_reading, base_extractiveness, 20, 0.55).
narrative_ontology:measurement(marr_be_t30, marriage_sacrament__hierarchical_indissolubility_reading, base_extractiveness, 30, 0.56).
narrative_ontology:measurement(marr_be_t40, marriage_sacrament__hierarchical_indissolubility_reading, base_extractiveness, 40, 0.58).
narrative_ontology:measurement(marr_be_t50, marriage_sacrament__hierarchical_indissolubility_reading, base_extractiveness, 50, 0.6).
narrative_ontology:measurement(marr_be_t60, marriage_sacrament__hierarchical_indissolubility_reading, base_extractiveness, 60, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(marr_su_t0, marriage_sacrament__hierarchical_indissolubility_reading, suppression_requirement, 0, 0.85).
narrative_ontology:measurement(marr_su_t10, marriage_sacrament__hierarchical_indissolubility_reading, suppression_requirement, 10, 0.78).
narrative_ontology:measurement(marr_su_t20, marriage_sacrament__hierarchical_indissolubility_reading, suppression_requirement, 20, 0.74).
narrative_ontology:measurement(marr_su_t30, marriage_sacrament__hierarchical_indissolubility_reading, suppression_requirement, 30, 0.72).
narrative_ontology:measurement(marr_su_t40, marriage_sacrament__hierarchical_indissolubility_reading, suppression_requirement, 40, 0.71).
narrative_ontology:measurement(marr_su_t50, marriage_sacrament__hierarchical_indissolubility_reading, suppression_requirement, 50, 0.7).
narrative_ontology:measurement(marr_su_t60, marriage_sacrament__hierarchical_indissolubility_reading, suppression_requirement, 60, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(marriage_sacrament__hierarchical_indissolubility_reading, identity_coordination).
narrative_ontology:affects_constraint(marriage_sacrament__hierarchical_indissolubility_reading, civic_pastoral_reading).

% DUAL FORMULATION NOTE:
% marriage_sacrament constraint family: this hierarchical_indissolubility_reading and the sibling civic_pastoral_reading are two structurally distinct constraints emitted from one kernel. They share the referent (the standing sacramental-marriage arrangement) but differ in locus of adjudication and in the status of indissolubility, so they carry different victim sets and different epsilon values. They are linked rather than merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

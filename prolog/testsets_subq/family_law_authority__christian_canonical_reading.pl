% ============================================================================
% CONSTRAINT STORY: family_law_authority__christian_canonical_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_family_law_authority__christian_canonical_reading, []).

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
 *   constraint_id: family_law_authority__christian_canonical_reading
 *   human_readable: Ecclesiastical Marriage Authority (Christian Canonical Reading)
 *   domain: religious governance/family law
 *
 * SUMMARY:
 *   Marriage in the Christian canonical tradition is a status conferred by
 *   the spouses and governed by an ecclesiastical authority that claims
 *   competence to say whether it ever existed. In the Catholic paradigm the
 *   spouses are the ministers of the sacrament, yet the church alone judges
 *   validity: diocesan tribunals hear nullity petitions, the Roman Rota
 *   reviews appeals, and the magisterium defines who may marry, on what
 *   terms, and with what permanence. A ratified and consummated sacramental
 *   marriage is held indissoluble, so the church offers no divorce, only a
 *   declaration that no marriage existed. Protestant denominational
 *   governance shares the premise that marriage is sacred and church-governed
 *   but disperses authority across councils, synods, and congregations, some
 *   of which permit divorce and remarriage and some of which do not. This
 *   story authors the reading as one constraint on the authority structure,
 *   with the Catholic sacramental forum as the high-enforcement pole and
 *   Protestant polity as the lower-enforcement pole; the internal variance is
 *   recorded in the omegas rather than resolved by fiat.
 *
 * KEY AGENTS:
 *   - catholic_magisterium: institutional agenda-setter that defines sacramental validity and controls the tribunal system
 *   - canon_tribunal_officials: organized administrators of the nullity process, beneficiaries of fees and discretion
 *   - married_laity: moderate participants who receive the sacrament and bear the jurisdiction
 *   - divorced_remarried_catholics: payers barred from communion with identity-locked exit
 *   - abused_spouses: powerless payers sealed into indissoluble marriages
 *   - protestant_denominational_bodies: organized parallel authority with mobile exit
 *   - civil_family_courts: institutional parallel jurisdiction, observer to the sacramental question
 *   - lgbt_catholics: excluded from the marital goods with identity-locked exit
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(family_law_authority__christian_canonical_reading, 0.62).
domain_priors:suppression_score(family_law_authority__christian_canonical_reading, 0.6).
domain_priors:theater_ratio(family_law_authority__christian_canonical_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(family_law_authority__christian_canonical_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(family_law_authority__christian_canonical_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(family_law_authority__christian_canonical_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(family_law_authority__christian_canonical_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(family_law_authority__christian_canonical_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(family_law_authority__christian_canonical_reading, tangled_rope).
narrative_ontology:human_readable(family_law_authority__christian_canonical_reading, "Ecclesiastical Marriage Authority (Christian Canonical Reading)").
narrative_ontology:topic_domain(family_law_authority__christian_canonical_reading, "religious governance/family law").

domain_priors:requires_active_enforcement(family_law_authority__christian_canonical_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(family_law_authority__christian_canonical_reading, '52838bf6-ebb7-402e-8810-905c76c6a3a5').
narrative_ontology:cs_kernel_codification('52838bf6-ebb7-402e-8810-905c76c6a3a5', fixed_text).
narrative_ontology:cs_authority_grounding('52838bf6-ebb7-402e-8810-905c76c6a3a5', lineage).
narrative_ontology:cs_interpretation_layer_present('52838bf6-ebb7-402e-8810-905c76c6a3a5').
narrative_ontology:cs_reading_relation('52838bf6-ebb7-402e-8810-905c76c6a3a5', family_law_authority__hindu_dharmashastra_reading, coexists_with).
narrative_ontology:cs_reading_relation('52838bf6-ebb7-402e-8810-905c76c6a3a5', family_law_authority__muslim_shariat_reading, coexists_with).
narrative_ontology:cs_reading_relation('52838bf6-ebb7-402e-8810-905c76c6a3a5', family_law_authority__parsi_zoroastrian_reading, coexists_with).
narrative_ontology:cs_reading_relation('52838bf6-ebb7-402e-8810-905c76c6a3a5', family_law_authority__secular_contractual_reading, forecloses).
narrative_ontology:cs_axiom('52838bf6-ebb7-402e-8810-905c76c6a3a5', foundational, marriage_as_indissoluble_sacrament).
narrative_ontology:cs_axiom_status(marriage_as_indissoluble_sacrament, holdable).
narrative_ontology:cs_axiom_grounding('52838bf6-ebb7-402e-8810-905c76c6a3a5', marriage_as_indissoluble_sacrament, deontological).
narrative_ontology:cs_axiom('52838bf6-ebb7-402e-8810-905c76c6a3a5', foundational, ecclesial_authority_over_marital_validity).
narrative_ontology:cs_axiom_status(ecclesial_authority_over_marital_validity, holdable).
narrative_ontology:cs_axiom_grounding('52838bf6-ebb7-402e-8810-905c76c6a3a5', ecclesial_authority_over_marital_validity, theological).
narrative_ontology:cs_axiom('52838bf6-ebb7-402e-8810-905c76c6a3a5', secondary, spousal_consent_constitutes_the_bond).
narrative_ontology:cs_axiom_status(spousal_consent_constitutes_the_bond, holdable).
narrative_ontology:cs_axiom_grounding('52838bf6-ebb7-402e-8810-905c76c6a3a5', spousal_consent_constitutes_the_bond, conventional).
narrative_ontology:cs_reference_frame('52838bf6-ebb7-402e-8810-905c76c6a3a5', sacramental_indissolubility_framework).
narrative_ontology:cs_drift_state('52838bf6-ebb7-402e-8810-905c76c6a3a5', contemporary_post_secularization, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('52838bf6-ebb7-402e-8810-905c76c6a3a5', '').
narrative_ontology:cs_kernel_id(family_law_authority__christian_canonical_reading, family_law_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(family_law_authority__christian_canonical_reading, catholic_magisterium).
narrative_ontology:constraint_beneficiary(family_law_authority__christian_canonical_reading, canon_tribunal_officials).
narrative_ontology:constraint_victim(family_law_authority__christian_canonical_reading, divorced_remarried_catholics).
narrative_ontology:constraint_victim(family_law_authority__christian_canonical_reading, abused_spouses).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(family_law_authority__christian_canonical_reading, married_laity).
narrative_ontology:constraint_victim(family_law_authority__christian_canonical_reading, married_laity).
narrative_ontology:constraint_vindicates(family_law_authority__christian_canonical_reading, sacramental_indissolubility_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Teaches and legislates the sacramental status of marriage, claims competence over the marriages of the baptized, and staffs the tribunals that declare whether a marriage ever existed. Its authority is self-authenticating: no external body can overrule its judgment of validity, though civil states can dissolve the civil effects. It holds the power to grant privileges, sanctions, and procedural reforms that change who can obtain a nullity decree and how quickly.
narrative_ontology:constraint_stakeholder(family_law_authority__christian_canonical_reading, catholic_magisterium, agenda_setter,
    institutional, generational, arbitrage, global).

% Judges, defenders of the bond, promoters of justice, advocates, and notaries who process nullity petitions. They apply grounds such as defect of consent, grave lack of discretion, or psychic incapacity, and their discretion materially decides whether a marriage is declared never to have existed. They earn fees and professional standing from the flow of petitions while remaining bound by the law and by appellate review at the Rota.
narrative_ontology:constraint_stakeholder(family_law_authority__christian_canonical_reading, canon_tribunal_officials, agenda_setter,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(family_law_authority__christian_canonical_reading, canon_tribunal_officials, beneficiary).

% Receive the sacrament, a public status, and community support, and in return accept the church's jurisdiction over the validity of their marriage and its teaching on sexuality and family life. Civil marriage, leaving the church, or simply ignoring the discipline are real options, but for observant Catholics they carry heavy identity and family costs.
narrative_ontology:constraint_stakeholder(family_law_authority__christian_canonical_reading, married_laity, payer,
    moderate, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(family_law_authority__christian_canonical_reading, married_laity, beneficiary).

% After a civil divorce, they are barred from communion and often from parish roles if they remarry civilly, unless a tribunal declares their first marriage null. They may spend years and substantial fees pursuing nullity, and their standing depends on grounds the tribunal chooses to accept. Their Catholic identity makes leaving unthinkable for many even when the discipline costs them the sacraments.
narrative_ontology:constraint_stakeholder(family_law_authority__christian_canonical_reading, divorced_remarried_catholics, payer,
    moderate, biographical, identity_locked, local).

% Bound by a promise the church treats as indissoluble, often counseled toward reconciliation, and offered separation from bed and board rather than freedom to remarry. Their remedies run through the same tribunal system that the abuser can contest. In communities where the permanence doctrine is strongest, exiting the marriage can mean exiting the church as well.
narrative_ontology:constraint_stakeholder(family_law_authority__christian_canonical_reading, abused_spouses, payer,
    powerless, biographical, trapped, local).

% Govern marriage discipline without a single magisterium: councils, synods, and congregations set their own rules, some permitting divorce and remarriage and some not. Authority is dispersed and mobile, since congregations can leave a denomination or form a new one. They share the premise that marriage is sacred and church-governed, but not the Catholic claim of universal jurisdiction or absolute indissolubility.
narrative_ontology:constraint_stakeholder(family_law_authority__christian_canonical_reading, protestant_denominational_bodies, agenda_setter,
    organized, generational, mobile, national).

% Register civil marriages and grant divorces. Their decrees bind property, custody, and civil status but have no effect on sacramental validity as the church sees it, so a couple can be civilly divorced and sacramentally married at once. They are a parallel authority: dominant in the civil domain, irrelevant to the internal forum except as evidence of breakdown.
narrative_ontology:constraint_stakeholder(family_law_authority__christian_canonical_reading, civil_family_courts, observer,
    institutional, generational, mobile, national).

% Are excluded from the church's marriage by a definition that reserves it to a man and a woman, and would object that they are denied the goods the constraint distributes. They hold no seat in the teaching, tribunal, or parish bodies that define their status. Their voice appears as dissent, advocacy, or departure.
narrative_ontology:constraint_stakeholder(family_law_authority__christian_canonical_reading, lgbt_catholics, excluded,
    powerless, biographical, identity_locked, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(family_law_authority__christian_canonical_reading, catholic_magisterium).
narrative_ontology:fixing_cost_class(family_law_authority__christian_canonical_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a public, authoritative forum for establishing and adjudicating marital status: it witnesses and records consent, defines support and care obligations, resolves disputes over whether a marriage exists, and supplies a sacramental account that motivates long-term commitment and draws community support around families.
% TRANSFER_FUNCTION: Moves authority, obedience, and legitimacy from the laity to the clergy and hierarchy, together with tribunal fees, unpaid labor, and moral governance; it also shifts the cost of failed marriages onto the parties with the fewest exits while the institution keeps the power to declare whether the marriage ever existed.
% ABSENT_VOICES: LGBT Catholics, divorced and remarried Catholics, abused spouses, and women excluded from teaching and tribunal offices would object to the definition of marriage and to the permanence doctrine that binds them, but they are structurally absent from the bodies that define their status. They appear only as petitioners, dissidents, or exits.
% DISAPPEARANCE_RATIONALE: Civil marriage would continue, but the sacramental bond, the tribunals, the nullity process, and communion discipline would vanish; couples would lose a cross-generational account of permanence, and the church would lose a major field of jurisdiction along with the professional class that staffs it. Clergy, canon lawyers, and observant families would all have to reorganize.
% FOUNDING_PROBLEM: Marital status required a public, authoritative adjudicator in societies without a unified civil registry or family court: legitimacy, inheritance, paternity, and the care of dependents all turned on who was married to whom, and abandoned spouses needed a forum that would bind the absent party.
% FOUNDING_PROBLEM_CORROBORATION: Legal historians and canonists outside the church's governing bodies attest that the medieval church's matrimonial jurisdiction filled a real gap in an era of weak civil courts. The magisterium attests that the founding problem of sacramental permanence and family stability remains live. Critics, abuse-survivor advocates, and many divorced and remarried Catholics attest that civil courts now supply the adjudication and that the doctrine persists as authority over a field it no longer governs.
narrative_ontology:disappearance_verdict(family_law_authority__christian_canonical_reading, world_rearranges).
narrative_ontology:founding_problem_status(family_law_authority__christian_canonical_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(family_law_authority__christian_canonical_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(family_law_authority__christian_canonical_reading, 'none', 1).
narrative_ontology:epsilon_provenance(family_law_authority__christian_canonical_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(family_law_authority__christian_canonical_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(family_law_authority__christian_canonical_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(family_law_authority__christian_canonical_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is authored at 0.62: the authority imposes real costs on the governed (barred communion after civil remarriage, no remarriage after divorce, tribunal fees and years of process, mandatory preparation, sexual and familial discipline) while also supplying real coordination (public status, community support, adjudication of disputes, care obligations). Suppression is 0.60 because the church no longer commands the state's coercive power in most jurisdictions but still commands sacramental discipline, family pressure, and identity-based compliance. Theater is 0.40: nullity is a genuine juridical inquiry and also a functional divorce, and the procedural apparatus has grown (1917 Code, 1983 Code, and the 2015 reform) as the substantive permanence claim has become harder to sustain. Accessibility collapse is 0.55 because civil marriage and exit from the church are real alternatives, but for observant Catholics the identity costs make them hard to see. Resistance is 0.45 from reform movements, dissenting theologians, abuse-survivor advocacy, and widespread non-observance. The measurement series use one shared grid over interval 0-30, read as approximately 1870-2020 in five-year units, with the final point matching the authored base metrics.
 *
 * PERSPECTIVAL GAP:
 *   From the magisterium's seat the constraint is a sacramental good and a coordination of family life under divine law; from the divorced-and-remarried seat the same structure is a barrier to communion that follows a person into every parish; from an abused spouse's seat it can be a sealed door; from the tribunal official's seat it is a professional and pastoral caseload. The engine computes these per-seat differences from power and exit options, and the structural facts that drive them are recorded here rather than adjudicated.
 *
 * DIRECTIONALITY LOGIC:
 *   The magisterium and tribunal officials sit toward the beneficiary pole: they set or administer the rules, collect authority and fees, and are not subject to the no-divorce discipline in any comparable way. Married laity sit near the middle: they receive the sacrament and community while accepting jurisdiction over their marriage. Divorced and remarried Catholics and abused spouses sit toward the target pole: the costs land on them and their exit is identity-locked or trapped. Protestant denominational bodies are a parallel authority with real mobility; civil family courts are a parallel jurisdiction with no stake in the sacramental question; LGBT Catholics are excluded from the goods entirely. The beneficiary and victim declarations supply the derivation, so no per-agent override is needed.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the church's matrimonial jurisdiction still serves the problem it was built for now that the state supplies the registry, the family court, and the divorce decree. Calling the constraint a pure coordination would miss the asymmetric costs borne by parties with the fewest exits and the institutional interest in preserving jurisdiction; calling it pure extraction would miss the genuine care, community, and adjudication it still supplies. Tangled rope is the honest middle: coordination and extraction run through the same structure, and the founding problem is contested rather than plainly dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    catholic_protestant_internal_variance,
    'Is the Christian canonical reading one constraint or two, given that Catholic sacramental permanence and Protestant denominational governance differ in suppression (no divorce versus permitted divorce) and in where authority sits (a universal magisterium versus congregational polity)?',
    'Measure exit costs for spouses in failed marriages under each variant on a common scale; if the no-divorce variant is substantially more costly to exit, decompose the reading into separate constraints linked in the family.',
    'If two, this story''s single epsilon averages a high-suppression Catholic case with a lower-suppression Protestant case and understates both; the reading-level identity would need to be split.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(catholic_protestant_internal_variance, conceptual, 'Whether Catholic permanence and Protestant polity are one reading or two constraints.').

omega_variable(
    doctrine_or_discipline,
    'Is indissolubility an unchangeable doctrine or a changeable discipline, as the Eastern Orthodox practice of oikonomia and divergent historical practice suggest?',
    'Historical-theological analysis of patristic practice, the Eastern churches'' divorce discipline, and magisterial statements from Familiaris Consortio through Amoris Laetitia.',
    'If discipline, the constraint is closer to a changeable extraction structure and its suppression is more contingent; if doctrine, part of the measured cost is the price of a genuine limit rather than avoidable extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(doctrine_or_discipline, conceptual, 'Doctrine versus discipline status of indissolubility.').

omega_variable(
    annulment_as_functional_divorce,
    'Does the nullity process function as divorce by another name, sustaining indissolubility rhetorically while dissolving marriages procedurally?',
    'Empirical study of nullity rates, grounds invoked (defect of consent, psychic incapacity), inter-tribunal variance, and the effects of the 2015 procedural reform.',
    'If yes, the authored theater ratio is too low and the permanence claim is weaker than the institution asserts; if no, the process is a genuine validity inquiry and the bond is as binding as claimed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(annulment_as_functional_divorce, empirical, 'Whether nullity functions as a procedural divorce.').

omega_variable(
    gender_asymmetry_of_exit_costs,
    'Are the costs of indissolubility distributed asymmetrically by gender and class, falling hardest on women and the poor?',
    'Data on separation and abuse, access to tribunal services (fees, legal representation), and outcomes for economically dependent spouses.',
    'If strongly asymmetric, the victim set should be weighted toward those seats and the payer-seat classification moves toward pure extraction; if not, the costs are more evenly distributed across the married laity.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gender_asymmetry_of_exit_costs, empirical, 'Distribution of the costs of no-divorce.').

omega_variable(
    consent_versus_jurisdiction,
    'Where does constitutive authority reside: in the spouses'' consent (the church teaches that the spouses are the ministers of the sacrament) or in the hierarchy''s jurisdiction over validity?',
    'Canonical analysis of the principle that consent makes the marriage, set against the reservation of validity judgments to tribunals, and comparison with Eastern practice in which the priest crowns the marriage.',
    'If consent is constitutive, the hierarchy''s role is more coordination than extraction; if jurisdiction is constitutive, the authority structure is the real object and the extraction story is stronger.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(consent_versus_jurisdiction, conceptual, 'Locus of constitutive authority in consent or hierarchy.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(family_law_authority__christian_canonical_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fami_tr_t0, family_law_authority__christian_canonical_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(fami_tr_t6, family_law_authority__christian_canonical_reading, theater_ratio, 6, 0.25).
narrative_ontology:measurement(fami_tr_t12, family_law_authority__christian_canonical_reading, theater_ratio, 12, 0.28).
narrative_ontology:measurement(fami_tr_t18, family_law_authority__christian_canonical_reading, theater_ratio, 18, 0.32).
narrative_ontology:measurement(fami_tr_t24, family_law_authority__christian_canonical_reading, theater_ratio, 24, 0.36).
narrative_ontology:measurement(fami_tr_t30, family_law_authority__christian_canonical_reading, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(fami_be_t0, family_law_authority__christian_canonical_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(fami_be_t6, family_law_authority__christian_canonical_reading, base_extractiveness, 6, 0.57).
narrative_ontology:measurement(fami_be_t12, family_law_authority__christian_canonical_reading, base_extractiveness, 12, 0.59).
narrative_ontology:measurement(fami_be_t18, family_law_authority__christian_canonical_reading, base_extractiveness, 18, 0.6).
narrative_ontology:measurement(fami_be_t24, family_law_authority__christian_canonical_reading, base_extractiveness, 24, 0.61).
narrative_ontology:measurement(fami_be_t30, family_law_authority__christian_canonical_reading, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(fami_su_t0, family_law_authority__christian_canonical_reading, suppression_requirement, 0, 0.75).
narrative_ontology:measurement(fami_su_t6, family_law_authority__christian_canonical_reading, suppression_requirement, 6, 0.72).
narrative_ontology:measurement(fami_su_t12, family_law_authority__christian_canonical_reading, suppression_requirement, 12, 0.67).
narrative_ontology:measurement(fami_su_t18, family_law_authority__christian_canonical_reading, suppression_requirement, 18, 0.63).
narrative_ontology:measurement(fami_su_t24, family_law_authority__christian_canonical_reading, suppression_requirement, 24, 0.6).
narrative_ontology:measurement(fami_su_t30, family_law_authority__christian_canonical_reading, suppression_requirement, 30, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(family_law_authority__christian_canonical_reading, identity_coordination).
narrative_ontology:affects_constraint(family_law_authority__christian_canonical_reading, family_law_authority__hindu_dharmashastra_reading).
narrative_ontology:affects_constraint(family_law_authority__christian_canonical_reading, family_law_authority__muslim_shariat_reading).
narrative_ontology:affects_constraint(family_law_authority__christian_canonical_reading, family_law_authority__parsi_zoroastrian_reading).
narrative_ontology:affects_constraint(family_law_authority__christian_canonical_reading, family_law_authority__secular_contractual_reading).

% DUAL FORMULATION NOTE:
% All five readings govern the same object (marital status) from different authority structures. This reading's influence on the secular contractual reading is historically the strongest, since canon law shaped Western marriage doctrine, while the religious siblings coexist with it in plural legal orders. The family is decomposed rather than averaged because each reading has a different epsilon: the sacramental readings claim permanence, the shariat and dharmashastra readings permit dissolution under varying conditions, and the secular reading makes termination a party right.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

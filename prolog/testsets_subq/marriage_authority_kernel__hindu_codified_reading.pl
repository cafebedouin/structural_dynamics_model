% ============================================================================
% CONSTRAINT STORY: marriage_authority_kernel__hindu_codified_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-26
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_marriage_authority_kernel__hindu_codified_reading, []).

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
 *   constraint_id: marriage_authority_kernel__hindu_codified_reading
 *   human_readable: Codified Hindu Marriage Law as Interpreted by Civil Courts
 *   domain: law/religion/governance
 *
 * SUMMARY:
 *   The Hindu Marriage Act 1955 codified marriage, divorce, maintenance, and
 *   custody for persons legally defined as Hindu (including Buddhists, Jains,
 *   and Sikhs), displacing the prior mix of regional custom and Dharmasastra
 *   commentary administered by colonial-era courts. Authority under this
 *   arrangement runs from the legislature's text through the civil courts,
 *   which interpret it in individual cases and increasingly measure it
 *   against constitutional rights. The arrangement genuinely coordinates: it
 *   gives one rule-set and one adjudicative forum to a religiously defined
 *   population, and it validates marriages, including inter-caste marriages,
 *   that older regimes did not. It also imposes asymmetric costs: the
 *   interpretive tradition it inherited was Brahminical, the gender
 *   provisions were negotiated against conservative opposition and remain
 *   unevenly enforced, and coverage is determined by ascriptive religious
 *   identity, with Scheduled Tribes expressly excluded. The metrics describe
 *   the arrangement's operation, not the reading's normative assessment of
 *   it.
 *
 * KEY AGENTS:
 *   - KEY AGENTS (by structural relationship):
 *   - - indian_state_codifier: Agenda setter (institutional/constrained) â enacts and amends the statute
 *   - - civil_courts_and_high_courts: Agenda setter (institutional/constrained) â interprets and applies it
 *   - - hindu_married_women: Primary target (moderate/constrained) holding a secondary beneficiary position
 *   - - dalit_and_lower_caste_hindus: Target (powerless/constrained) under an ascriptive legal identity
 *   - - hindu_undivided_family_coparceners: Beneficiary (powerful/mobile)
 *   - - family_law_bar: Beneficiary (organized/mobile)
 *   - - hindu_priestly_officiants: Beneficiary (moderate/constrained)
 *   - - scheduled_tribe_hindus: Excluded (powerless/constrained)
 *   - - hindu_children_in_custody_disputes: Excluded (powerless/trapped)
 *   - - khap_and_caste_councils: Rival agenda setter (organized/constrained)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(marriage_authority_kernel__hindu_codified_reading, 0.55).
domain_priors:suppression_score(marriage_authority_kernel__hindu_codified_reading, 0.6).
domain_priors:theater_ratio(marriage_authority_kernel__hindu_codified_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(marriage_authority_kernel__hindu_codified_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(marriage_authority_kernel__hindu_codified_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(marriage_authority_kernel__hindu_codified_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(marriage_authority_kernel__hindu_codified_reading, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(marriage_authority_kernel__hindu_codified_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(marriage_authority_kernel__hindu_codified_reading, tangled_rope).
narrative_ontology:human_readable(marriage_authority_kernel__hindu_codified_reading, "Codified Hindu Marriage Law as Interpreted by Civil Courts").
narrative_ontology:topic_domain(marriage_authority_kernel__hindu_codified_reading, "law/religion/governance").

domain_priors:requires_active_enforcement(marriage_authority_kernel__hindu_codified_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(marriage_authority_kernel__hindu_codified_reading, '4582a46a-3c75-44bc-97f2-7bfa2c607dff').
narrative_ontology:cs_kernel_codification('4582a46a-3c75-44bc-97f2-7bfa2c607dff', formalized).
narrative_ontology:cs_authority_grounding('4582a46a-3c75-44bc-97f2-7bfa2c607dff', lineage).
narrative_ontology:cs_interpretation_layer_present('4582a46a-3c75-44bc-97f2-7bfa2c607dff').
narrative_ontology:cs_reading_relation('4582a46a-3c75-44bc-97f2-7bfa2c607dff', marriage_authority_kernel__muslim_shariat_reading, coexists_with).
narrative_ontology:cs_reading_relation('4582a46a-3c75-44bc-97f2-7bfa2c607dff', marriage_authority_kernel__christian_canonical_reading, coexists_with).
narrative_ontology:cs_reading_relation('4582a46a-3c75-44bc-97f2-7bfa2c607dff', marriage_authority_kernel__parsi_communal_reading, coexists_with).
narrative_ontology:cs_reading_relation('4582a46a-3c75-44bc-97f2-7bfa2c607dff', marriage_authority_kernel__secular_civil_reading, influences).
narrative_ontology:cs_axiom('4582a46a-3c75-44bc-97f2-7bfa2c607dff', foundational, civil_courts_are_final_interpreter_of_codified_hindu_law).
narrative_ontology:cs_axiom_status(civil_courts_are_final_interpreter_of_codified_hindu_law, holdable).
narrative_ontology:cs_axiom_grounding('4582a46a-3c75-44bc-97f2-7bfa2c607dff', civil_courts_are_final_interpreter_of_codified_hindu_law, conventional).
narrative_ontology:cs_axiom('4582a46a-3c75-44bc-97f2-7bfa2c607dff', foundational, statutory_uniformity_overrides_community_custom).
narrative_ontology:cs_axiom_status(statutory_uniformity_overrides_community_custom, holdable).
narrative_ontology:cs_axiom_grounding('4582a46a-3c75-44bc-97f2-7bfa2c607dff', statutory_uniformity_overrides_community_custom, conventional).
narrative_ontology:cs_axiom('4582a46a-3c75-44bc-97f2-7bfa2c607dff', secondary, ceremonial_rites_retain_legal_validity).
narrative_ontology:cs_axiom_status(ceremonial_rites_retain_legal_validity, holdable).
narrative_ontology:cs_axiom_grounding('4582a46a-3c75-44bc-97f2-7bfa2c607dff', ceremonial_rites_retain_legal_validity, conventional).
narrative_ontology:cs_reference_frame('4582a46a-3c75-44bc-97f2-7bfa2c607dff', codified_statutory_hindu_law_authority).
narrative_ontology:cs_drift_state('4582a46a-3c75-44bc-97f2-7bfa2c607dff', contemporary_constitutional_rights_era, gap(axiom_overriding, substantial, true)).
narrative_ontology:cs_created_at('4582a46a-3c75-44bc-97f2-7bfa2c607dff', '').
narrative_ontology:cs_kernel_id(marriage_authority_kernel__hindu_codified_reading, marriage_authority_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(marriage_authority_kernel__hindu_codified_reading, family_law_bar).
narrative_ontology:constraint_beneficiary(marriage_authority_kernel__hindu_codified_reading, hindu_priestly_officiants).
narrative_ontology:constraint_beneficiary(marriage_authority_kernel__hindu_codified_reading, hindu_undivided_family_coparceners).
narrative_ontology:constraint_victim(marriage_authority_kernel__hindu_codified_reading, hindu_married_women).
narrative_ontology:constraint_victim(marriage_authority_kernel__hindu_codified_reading, dalit_and_lower_caste_hindus).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(marriage_authority_kernel__hindu_codified_reading, hindu_married_women).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Enacted the Hindu Marriage Act in 1955 and has amended it repeatedly (equal divorce grounds in 1976, coparcenary rights in 2005). Defines who counts as Hindu for marriage purposes, fixes grounds for divorce and maintenance, and maintains the court system that applies the text. It has taken over a jurisdiction formerly exercised by caste and sect authorities, and it carries the political cost of every amendment.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__hindu_codified_reading, indian_state_codifier, agenda_setter,
    institutional, generational, constrained, national).

% Interpret the statute case by case: marriage validity, divorce, maintenance, custody, restitution of conjugal rights. They read down sections, fill gaps the text leaves, and increasingly measure the statute against constitutional rights. They are bound by precedent and by the political reaction their rulings provoke.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__hindu_codified_reading, civil_courts_and_high_courts, agenda_setter,
    institutional, generational, constrained, national).

% Litigates and advises within the personal-law system and earns fees from contested validity, divorce, maintenance, and custody proceedings regardless of which party prevails. Its professional interest lies in the system's complexity and in the persistence of separate personal-law regimes that keep cases inside specialized practice.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__hindu_codified_reading, family_law_bar, beneficiary,
    organized, biographical, mobile, regional).

% Perform the rites whose performance the statute makes constitutive of a valid marriage, and collect fees and gifts for a legally consequential act. Their authority is ritual rather than adjudicative: courts can invalidate a marriage where the ceremony is not proved, so their gatekeeping role is real but subordinate to judicial finding.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__hindu_codified_reading, hindu_priestly_officiants, beneficiary,
    moderate, biographical, constrained, local).

% Hold joint-family property whose devolution depends on marriage validity, legitimacy of children, and the marital status of widows. The personal-law framework keeps succession questions inside a religiously defined system; the 2005 coparcenary amendment diluted but did not dissolve the patrilineal structure they sit inside.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__hindu_codified_reading, hindu_undivided_family_coparceners, beneficiary,
    powerful, generational, mobile, national).

% Carry asymmetric costs: evidentiary burdens in cruelty and adultery proceedings, custody patterns that historically favored fathers, weak enforcement of maintenance orders, and the restitution of conjugal rights. They also collect real statutory gains: rights to divorce, maintenance, and coparcenary property. Exit from the marriage is possible but costly; exit from the framework itself is not available.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__hindu_codified_reading, hindu_married_women, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(marriage_authority_kernel__hindu_codified_reading, hindu_married_women, beneficiary).

% Come under the Act through the legal definition of Hindu identity, and their marriages are administered by an interpretive tradition built historically on Brahminical commentaries. The Act validates inter-caste marriages that earlier regimes did not, but caste endogamy remains socially enforced and the ascriptive legal identity persists whether or not they claim the Hindu label.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__hindu_codified_reading, dalit_and_lower_caste_hindus, payer,
    powerless, biographical, constrained, national).

% Expressly outside the Act's application and governed instead by customary law, despite religious overlap with Hindu practice. They are excluded from the statutory marriage, divorce, and maintenance regime, and their customary systems may carry lower marriage ages or weaker protections for women. Their objection is not heard in the personal-law conversation.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__hindu_codified_reading, scheduled_tribe_hindus, excluded,
    powerless, biographical, constrained, national).

% Are the objects rather than parties of custody and guardianship decisions. Their welfare is the statutory criterion, but they have no standing to shape the proceedings, and the outcome is settled between parents, lawyers, and courts.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__hindu_codified_reading, hindu_children_in_custody_disputes, excluded,
    powerless, biographical, trapped, national).

% Enforce gotra and caste marriage norms outside the courts, sometimes coercing couples whom the statute treats as validly married, and sometimes mediating where state processes are slow. They contest the courts' practical authority over marriage without formally rejecting the statute; prosecutions against them are occasional rather than routine.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__hindu_codified_reading, khap_and_caste_councils, agenda_setter,
    organized, biographical, constrained, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(marriage_authority_kernel__hindu_codified_reading, family_law_bar).
narrative_ontology:fixing_cost_class(marriage_authority_kernel__hindu_codified_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one rule-set for validity, divorce, maintenance, and custody to a religiously defined population with many sects and customs, and one court system to interpret it, replacing the pre-1955 patchwork of regional custom and shastric commentary administered by colonial-era courts. It also makes inter-caste marriages legally valid.
% TRANSFER_FUNCTION: Moves marital status, property claims, maintenance obligations, and custody between spouses, and moves final interpretive authority over marriage from dharmasastra commentators and caste authorities to the legislature and civil courts.
% ABSENT_VOICES: Scheduled Tribe Hindus (statutorily outside the Act), children in custody disputes (no standing), and those who reject the Hindu identity the Act ascribes to them by birth or conversion. Their objections surface only indirectly, in customary-law protections, in custody litigation where they are not parties, and in Dalit critiques of the personal-law system.
% DISAPPEARANCE_RATIONALE: Overnight repeal would push marriage adjudication back toward sect and caste customary authorities, village councils, and religious tribunals, with uncertain consequences for women's maintenance and divorce rights and for the validity of inter-caste marriages. Court dockets and the family-law bar would reorganize, and the state would lose a major source of legal legibility over marriages.
% FOUNDING_PROBLEM: At independence, Hindu marriage was governed by a fragmented mix of custom and Dharmasastra commentary interpreted by colonial-era courts, varying widely by region and caste and offering limited rights for women within marriage. Codification was meant to produce a uniform, modern, and mildly reformist law.
% FOUNDING_PROBLEM_CORROBORATION: Women's rights organizations and constitutional jurisprudence (for instance the 2018 judgment striking down the adultery offence) attest, from outside the benefiting seats, that the reformist problem remains live. The state and the bar attest that the unification problem is solved. Dalit jurists and Scheduled Tribe representatives contest whether the arrangement ever addressed their problems. No party outside the beneficiary set attests that the founding problem is fully resolved.
narrative_ontology:disappearance_verdict(marriage_authority_kernel__hindu_codified_reading, world_rearranges).
narrative_ontology:founding_problem_status(marriage_authority_kernel__hindu_codified_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(marriage_authority_kernel__hindu_codified_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(marriage_authority_kernel__hindu_codified_reading, 'none', 1).
narrative_ontology:epsilon_provenance(marriage_authority_kernel__hindu_codified_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(marriage_authority_kernel__hindu_codified_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(marriage_authority_kernel__hindu_codified_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(marriage_authority_kernel__hindu_codified_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.55) is authored as moderate: the arrangement produces real coordination benefits but also transfers status, property, and authority asymmetrically. Suppression (0.60) reflects active enforcement through courts, criminal bigamy provisions, maintenance execution, and custody orders, not the mere existence of a statute. Theater ratio (0.30) is moderate: courts genuinely adjudicate, while reformist gestures coexist with functioning daily business. Accessibility collapse (0.65) is high because covered persons cannot opt out of the Act's application, though they may marry under the secular statute at a cost. Resistance (0.55) comes from caste councils, orthodox claimants, women's rights litigants, and Dalit critics, each resisting different features. The temporal series share one grid (t = 0, 10, ..., 70): suppression rises with criminal enforcement and the 2005 amendments, then eases as courts impose due-process limits on arrest, while extractiveness declines slowly after the 1976 and 2005 reforms and then flattens as enforcement gaps persist.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seats the arrangement looks like a lawful, bounded coordination of a plural society. From the women's seat it looks like real rights delivered slowly and unevenly. From the coparceners' seat the same rules look like the stable basis of family property. From the Scheduled Tribe seat the arrangement is simply absent. The engine computes these divergences from role, power, and exit rather than from the narrative's tone.
 *
 * DIRECTIONALITY LOGIC:
 *   The state legislature and the courts are the agenda-setters: they administer the statute and set its interpretive direction. The declared victims (hindu_married_women, dalit_and_lower_caste_hindus) are the payer seats, carrying asymmetric costs with constrained exit, so they should sit near the target end. The declared beneficiaries (family_law_bar, hindu_priestly_officiants, hindu_undivided_family_coparceners) collect from the arrangement without administering it and sit nearer the beneficiary end. Priestly officiants sit between the two: they collect ceremony fees but have constrained exit and are exposed to judicial proof standards. Scheduled Tribe Hindus are excluded rather than targeted, so their directionality should not read as either beneficiary or payer of this constraint's operation.
 *
 * MANDATROPHY ANALYSIS:
 *   The underlying question is whether the Hindu personal-law framework's mandate has outlived its function: the fragmentation problem is largely solved, while the reformist function remains partial. The classification does not force a single verdict. The coordination function is real, so this is not a pure snare, and the asymmetric extraction is real, so it is not a pure rope. Whether the residual mandate is dead is recorded in the R5 interview and in the omegas rather than asserted in the metrics.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'Which authority seat does the marriage-authority kernel instantiate for Hindus: statutory text read by civil courts, or dharmasastra mediated by religious authorities?',
    'Compare the classifications of the sibling readings of the same kernel and cross-read the network edges linking them.',
    'If a dharmasastra-mediated reading is stronger for sub-domains such as ritual validity or prohibited degrees, this reading''s extractiveness would be redistributed toward those sub-domains.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'This story is one reading of the marriage_authority_kernel; the reading boundary is itself contestable.').

omega_variable(
    customary_norm_survival,
    'How much of marriage practice is still governed by caste and gotra custom rather than by the statutory framework?',
    'Survey and litigation data comparing registered and customary marriages, council interventions, and ceremony-proof disputes.',
    'High survival would raise the effective authority of non-statutory seats and lower this reading''s descriptive accuracy as an account of actual governance.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(customary_norm_survival, empirical, 'Statutory uniformity versus persistent customary practice.').

omega_variable(
    constitutional_review_boundary,
    'Can the personal-law framework be subjected to constitutional rights review without dissolving personal law as a category?',
    'Track the Supreme Court''s personal-law jurisprudence after the 2018 adultery judgment and the legislative response to it.',
    'If review is accepted, the authority seat shifts from statute to constitutional court, changing this reading''s authority grounding and drift direction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(constitutional_review_boundary, conceptual, 'Whether constitutional review displaces statutory authority.').

omega_variable(
    tribal_exclusion_status,
    'Is the Scheduled Tribe exclusion a protection of customary autonomy or a denial of statutory marriage protections?',
    'Compare maintenance, divorce, and marriage-age outcomes for Scheduled Tribe women under customary law versus the statutory regime.',
    'If it is a denial of protection, the excluded seat should be reclassified as a payer, raising extractiveness.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(tribal_exclusion_status, empirical, 'Whether exclusion from the Act is protective or deprivational.').

omega_variable(
    gender_equity_measurement,
    'Does the formal gender neutrality of the post-1976 divorce grounds translate into substantive equity, given the maintenance enforcement gap?',
    'Enforcement data on maintenance orders and custody outcomes.',
    'If enforcement is weak, the formal equity gains are partly theatrical and extractiveness is higher than the 1955-2005 trend suggests.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gender_equity_measurement, empirical, 'Formal versus substantive gender equity.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(marriage_authority_kernel__hindu_codified_reading, 0, 70).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(marr_tr_t0, marriage_authority_kernel__hindu_codified_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(marr_tr_t10, marriage_authority_kernel__hindu_codified_reading, theater_ratio, 10, 0.1).
narrative_ontology:measurement(marr_tr_t20, marriage_authority_kernel__hindu_codified_reading, theater_ratio, 20, 0.14).
narrative_ontology:measurement(marr_tr_t30, marriage_authority_kernel__hindu_codified_reading, theater_ratio, 30, 0.18).
narrative_ontology:measurement(marr_tr_t40, marriage_authority_kernel__hindu_codified_reading, theater_ratio, 40, 0.22).
narrative_ontology:measurement(marr_tr_t50, marriage_authority_kernel__hindu_codified_reading, theater_ratio, 50, 0.25).
narrative_ontology:measurement(marr_tr_t60, marriage_authority_kernel__hindu_codified_reading, theater_ratio, 60, 0.28).
narrative_ontology:measurement(marr_tr_t70, marriage_authority_kernel__hindu_codified_reading, theater_ratio, 70, 0.3).

% Extraction over time
narrative_ontology:measurement(marr_be_t0, marriage_authority_kernel__hindu_codified_reading, base_extractiveness, 0, 0.58).
narrative_ontology:measurement(marr_be_t10, marriage_authority_kernel__hindu_codified_reading, base_extractiveness, 10, 0.57).
narrative_ontology:measurement(marr_be_t20, marriage_authority_kernel__hindu_codified_reading, base_extractiveness, 20, 0.56).
narrative_ontology:measurement(marr_be_t30, marriage_authority_kernel__hindu_codified_reading, base_extractiveness, 30, 0.53).
narrative_ontology:measurement(marr_be_t40, marriage_authority_kernel__hindu_codified_reading, base_extractiveness, 40, 0.52).
narrative_ontology:measurement(marr_be_t50, marriage_authority_kernel__hindu_codified_reading, base_extractiveness, 50, 0.52).
narrative_ontology:measurement(marr_be_t60, marriage_authority_kernel__hindu_codified_reading, base_extractiveness, 60, 0.54).
narrative_ontology:measurement(marr_be_t70, marriage_authority_kernel__hindu_codified_reading, base_extractiveness, 70, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(marr_su_t0, marriage_authority_kernel__hindu_codified_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(marr_su_t10, marriage_authority_kernel__hindu_codified_reading, suppression_requirement, 10, 0.35).
narrative_ontology:measurement(marr_su_t20, marriage_authority_kernel__hindu_codified_reading, suppression_requirement, 20, 0.42).
narrative_ontology:measurement(marr_su_t30, marriage_authority_kernel__hindu_codified_reading, suppression_requirement, 30, 0.58).
narrative_ontology:measurement(marr_su_t40, marriage_authority_kernel__hindu_codified_reading, suppression_requirement, 40, 0.62).
narrative_ontology:measurement(marr_su_t50, marriage_authority_kernel__hindu_codified_reading, suppression_requirement, 50, 0.66).
narrative_ontology:measurement(marr_su_t60, marriage_authority_kernel__hindu_codified_reading, suppression_requirement, 60, 0.6).
narrative_ontology:measurement(marr_su_t70, marriage_authority_kernel__hindu_codified_reading, suppression_requirement, 70, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(marriage_authority_kernel__hindu_codified_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(marriage_authority_kernel__hindu_codified_reading, marriage_authority_kernel__muslim_shariat_reading).
narrative_ontology:affects_constraint(marriage_authority_kernel__hindu_codified_reading, marriage_authority_kernel__christian_canonical_reading).
narrative_ontology:affects_constraint(marriage_authority_kernel__hindu_codified_reading, marriage_authority_kernel__parsi_communal_reading).
narrative_ontology:affects_constraint(marriage_authority_kernel__hindu_codified_reading, marriage_authority_kernel__secular_civil_reading).

% DUAL FORMULATION NOTE:
% The marriage_authority_kernel decomposes into five readings: Hindu codified, Muslim shariat, Christian canonical, Parsi communal, and secular civil. Each is a separate constraint with its own extractiveness, beneficiaries, and victims; they are linked here as a constraint family. This file is the Hindu codified reading only.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

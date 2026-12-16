% ============================================================================
% CONSTRAINT STORY: woman_female_category__sex_biology_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_woman_female_category__sex_biology_reading, []).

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
 *   constraint_id: woman_female_category__sex_biology_reading
 *   human_readable: Sex-Based Determination of the Woman/Female Category
 *   domain: political_philosophy/bioethics/law
 *
 * SUMMARY:
 *   The woman/female category is written into civil registries, prison and
 *   shelter admissions, sports eligibility rules, hospital wards, and medical
 *   protocols, and in this reading its membership is settled by chromosomal
 *   sex, reproductive anatomy, and developmental biology (XX/XY, gamete
 *   production capacity). The criterion is presented as a description of
 *   material reality rather than a policy choice, and it does have genuine
 *   coordination uses: sex-segregated settings serve privacy, physical
 *   safety, and sex-specific medicine, and a bright line is cheap for
 *   institutions to administer. It also distributes costs unevenly: people
 *   whose bodies do not satisfy the criterion -- trans women, intersex
 *   people, athletes with differences in sex development -- lose access to
 *   services and carry a verification burden they cannot discharge, while
 *   natal females seeking sex-based protections and the institutions running
 *   sex-segregated services collect the benefits. The interval 0-50 is read
 *   as roughly 1975-2025, a period in which document rules liberalized in
 *   many jurisdictions while custodial and athletic enforcement oscillated
 *   and, recently, hardened.
 *
 * KEY AGENTS:
 *   - natal_females_seeking_sex_based_protections: protected class (organized/national) -- the criterion is written in their interest
 *   - sex_segregated_service_operators: administrators of the criterion (institutional/constrained) -- run the sorting machinery and gain a defensible bright line
 *   - trans_women_and_girls: excluded class (powerless/trapped) -- cannot satisfy the criterion; lose access and carry the burden of proof
 *   - intersex_people: boundary class (powerless/trapped) -- bodies that do not fit; historically assigned and surgically altered
 *   - elite_athletes_with_dsd: boundary class under global governance (moderate/trapped) -- examined and excluded by eligibility panels
 *   - trans_women_in_custody: absent seat (powerless/trapped) -- housed by decisions they do not make
 *   - human_rights_courts: adjudicators (institutional/analytical) -- set legal conditions without running facilities
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(woman_female_category__sex_biology_reading, 0.58).
domain_priors:suppression_score(woman_female_category__sex_biology_reading, 0.62).
domain_priors:theater_ratio(woman_female_category__sex_biology_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(woman_female_category__sex_biology_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(woman_female_category__sex_biology_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(woman_female_category__sex_biology_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(woman_female_category__sex_biology_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(woman_female_category__sex_biology_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(woman_female_category__sex_biology_reading, tangled_rope).
narrative_ontology:human_readable(woman_female_category__sex_biology_reading, "Sex-Based Determination of the Woman/Female Category").
narrative_ontology:topic_domain(woman_female_category__sex_biology_reading, "political_philosophy/bioethics/law").

domain_priors:requires_active_enforcement(woman_female_category__sex_biology_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(woman_female_category__sex_biology_reading, '48d6cdd3-f319-4d80-a0fb-8449d792224c').
narrative_ontology:cs_kernel_codification('48d6cdd3-f319-4d80-a0fb-8449d792224c', formalized).
narrative_ontology:cs_authority_grounding('48d6cdd3-f319-4d80-a0fb-8449d792224c', expertise).
narrative_ontology:cs_interpretation_layer_present('48d6cdd3-f319-4d80-a0fb-8449d792224c').
narrative_ontology:cs_reading_relation('48d6cdd3-f319-4d80-a0fb-8449d792224c', woman_female_category__gender_identity_reading, coexists_with).
narrative_ontology:cs_reading_relation('48d6cdd3-f319-4d80-a0fb-8449d792224c', woman_female_category__hybrid_contextual_reading, influences).
narrative_ontology:cs_axiom('48d6cdd3-f319-4d80-a0fb-8449d792224c', foundational, category_tracks_reproductive_biology).
narrative_ontology:cs_axiom_status(category_tracks_reproductive_biology, holdable).
narrative_ontology:cs_axiom_grounding('48d6cdd3-f319-4d80-a0fb-8449d792224c', category_tracks_reproductive_biology, empirically_contingent).
narrative_ontology:cs_axiom('48d6cdd3-f319-4d80-a0fb-8449d792224c', secondary, sex_based_admission_serves_safety_and_privacy).
narrative_ontology:cs_axiom_status(sex_based_admission_serves_safety_and_privacy, holdable).
narrative_ontology:cs_axiom_grounding('48d6cdd3-f319-4d80-a0fb-8449d792224c', sex_based_admission_serves_safety_and_privacy, instrumental).
narrative_ontology:cs_reference_frame('48d6cdd3-f319-4d80-a0fb-8449d792224c', sex_linked_biological_category).
narrative_ontology:cs_drift_state('48d6cdd3-f319-4d80-a0fb-8449d792224c', contemporary_self_id_and_dsd_visibility_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('48d6cdd3-f319-4d80-a0fb-8449d792224c', '').
narrative_ontology:cs_kernel_id(woman_female_category__sex_biology_reading, woman_female_category).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(woman_female_category__sex_biology_reading, natal_females_seeking_sex_based_protections).
narrative_ontology:constraint_beneficiary(woman_female_category__sex_biology_reading, sex_segregated_service_operators).
narrative_ontology:constraint_victim(woman_female_category__sex_biology_reading, trans_women_and_girls).
narrative_ontology:constraint_victim(woman_female_category__sex_biology_reading, intersex_people).
narrative_ontology:constraint_victim(woman_female_category__sex_biology_reading, elite_athletes_with_dsd).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Women and girls who rely on female-only shelters, wards, changing rooms, and sports categories and who argue publicly that admission should turn on biological sex. The criterion is written in their interest, and where their documents match their stated sex they move between sex-segregated and mixed settings without friction. Their organized voice -- survivor advocacy, women's rights campaigns, athletes' associations -- is a principal source of the political demand that the institutions respond to.
narrative_ontology:constraint_stakeholder(woman_female_category__sex_biology_reading, natal_females_seeking_sex_based_protections, beneficiary,
    organized, biographical, mobile, national).

% Prison administrations, sports federations, shelter networks, hospital systems, and civil registries that must decide who enters which space and which records say what. They write eligibility rules, run panels, and absorb liability when placement goes wrong. The biological criterion gives them a bright line that is cheap to administer and defensible in court, while individualized assessment is expensive and exposes them to claims from either direction. Statutes and human rights rulings bind them, so their room to maneuver is real but limited.
narrative_ontology:constraint_stakeholder(woman_female_category__sex_biology_reading, sex_segregated_service_operators, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(woman_female_category__sex_biology_reading, sex_segregated_service_operators, beneficiary).

% Women whose sex assigned at birth was male, who live as women, and who cannot satisfy a criterion framed around chromosomes or gametes no matter what they do. Under it they are refused admission to women's shelters, wards, and sports categories and are often housed in men's facilities when in custody. They carry the burden of proof -- documents, medical records, appearance -- and the only 'exit' would be abandoning the identity they live under, which the criterion does not offer as an alternative.
narrative_ontology:constraint_stakeholder(woman_female_category__sex_biology_reading, trans_women_and_girls, payer,
    powerless, biographical, trapped, national).

% People born with chromosomes, gonads, or anatomy that do not fit the XX/XY and gamete criteria cleanly. Historically assigned a binary sex at birth and often operated on to make their bodies fit it, they are the living counterexample the criterion must handle administratively. They can neither demonstrate the required biology nor opt out of the classification: registries, medical protocols, and eligibility panels decide for them, and their advocacy organizations are small and in many countries absent from the rule-making conversation.
narrative_ontology:constraint_stakeholder(woman_female_category__sex_biology_reading, intersex_people, payer,
    powerless, biographical, trapped, global).

% Competitive athletes with differences in sex development -- for example 46,XY women with complete androgen insensitivity, or 46,XY athletes with elevated endogenous testosterone -- who live as women but fail a sex-eligibility criterion. They face panel examinations, testosterone limits, and exclusion from the female category, with careers, privacy, and livelihoods riding on the outcome. They have some platform and counsel, cannot change the governing rules, and have watched the criteria change repeatedly around them.
narrative_ontology:constraint_stakeholder(woman_female_category__sex_biology_reading, elite_athletes_with_dsd, payer,
    moderate, biographical, trapped, global).

% Trans women held in prisons or immigration detention, whose housing is decided by wardens, medical officers, and courts rather than by them. Their testimony about assault rates is rarely part of the rule-making record. They are the seat most directly exposed to the safety consequences of the criterion in either direction -- housed with men or housed with women -- and the least represented where the criterion is set.
narrative_ontology:constraint_stakeholder(woman_female_category__sex_biology_reading, trans_women_in_custody, excluded,
    powerless, biographical, trapped, local).

% Courts and treaty bodies -- the European Court of Human Rights, the Inter-American Court, UN human rights committees -- that adjudicate challenges to sex-based rules in custody, documents, and medical treatment. They do not run facilities; they set the legal conditions under which the other seats operate, and their rulings have required gender-recognition procedures to be quick, transparent, and accessible while often conceding sex-based exceptions in custodial settings.
narrative_ontology:constraint_stakeholder(woman_female_category__sex_biology_reading, human_rights_courts, observer,
    institutional, generational, analytical, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(woman_female_category__sex_biology_reading, natal_females_seeking_sex_based_protections).
narrative_ontology:fixing_cost_class(woman_female_category__sex_biology_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains one legible criterion for admission to sex-segregated spaces and services -- prisons, shelters, wards, changing rooms, sport, sex-specific medicine -- and for vital records, so that institutions can sort people consistently without individual adjudication and so that women's privacy and safety needs in those settings can be served by an administrable rule.
% TRANSFER_FUNCTION: Moves legal recognition, admission to protected spaces, and the burden of proof. Those who satisfy the criterion receive access and protection; those who cannot satisfy it lose access and carry the verification burden of documents, examinations, and testimony. Responsibility for deciding sits with the institutions, which also receive the legitimacy of operating a defensible bright line.
% ABSENT_VOICES: Trans women in custody, intersex children and their families, and athletes under eligibility investigation would object that the criterion is decided over their heads; they are seated only through advocates, clinicians, and occasional litigation, not at the table where eligibility rules are written.
% DISAPPEARANCE_RATIONALE: If the biological criterion vanished overnight, prison and shelter admissions, sports categories, hospital wards, changing rooms, passports and birth certificates, and medical protocols would all need replacement criteria within days. Administrators would move to individualized assessment or contextual rules, and the safety and privacy guarantees now supplied by the bright line would have to be rebuilt from other mechanisms. The women relying on female-only spaces and the institutions running them would both reorganize around a new rule.
% FOUNDING_PROBLEM: Institutions needed an administrative way to assign sex for records, medical care, and sex-segregated protection at a time when women were excluded from most public life and needed separate facilities and protections, and when births had to be registered in a binary.
% FOUNDING_PROBLEM_CORROBORATION: The reading's own institutions -- sports federations, prison services, some women's organizations -- attest that the problem is still live, citing physical safety and fairness. Outside the benefiting parties, the European Court of Human Rights, UN human rights committees, the AMA, AAP, Endocrine Society, and the WHO (which moved gender incongruence out of the mental-disorder chapter in ICD-11) attest that the binary administrative criterion now imposes costs exceeding its justification in most contexts, and independent prison-violence data attest severe assault rates against trans women housed in men's facilities. No source outside the beneficiaries attests that the criterion as currently applied is proportionate.
narrative_ontology:disappearance_verdict(woman_female_category__sex_biology_reading, world_rearranges).
narrative_ontology:founding_problem_status(woman_female_category__sex_biology_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(woman_female_category__sex_biology_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(woman_female_category__sex_biology_reading, 'none', 1).
narrative_ontology:epsilon_provenance(woman_female_category__sex_biology_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(woman_female_category__sex_biology_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(woman_female_category__sex_biology_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(woman_female_category__sex_biology_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the claim. Extractiveness (0.58) is substantial but not total: the coordination work is real (a shelter or ward needs an admission rule; sex-specific medicine needs a category), yet a small, identifiable class bears severe costs -- exclusion from women's services, placement of trans women in men's facilities, medical normalization of intersex children, repeated eligibility examinations of athletes with DSD. Suppression (0.62) is high because for part of the governed population the criterion is unsatisfiable: no document, surgery, or conduct changes chromosomal history or gamete production, so admission is refused regardless, and abandoning a lived identity is not an exit in any meaningful sense. Theater (0.40) is moderate: verification often functions as proxy -- document checks substitute for anatomy, the chromosome testing used in sport from the 1960s to 1999 produced almost no disqualifications and was abandoned after harming women, and current testosterone limits are contested as proxies with no demonstrated fairness effect. Accessibility collapse (0.42) is moderate-low because alternative rules (self-declaration, context-specific admission, individualized placement) exist and operate in many jurisdictions. Resistance (0.60) is high: trans advocacy, medical bodies, and human rights courts contest the criterion, while counter-mobilizations contest the alternatives. All three temporal series share one six-point grid (0, 10, 20, 30, 40, 50) so no metric is silently backfilled at a time point where it was not authored.
 *
 * PERSPECTIVAL GAP:
 *   From the beneficiary seat the criterion is protective and self-evident: a female-only shelter, a women's ward, a fair sports category. From the administrator seat it is a neutral sorting rule with legal exposure on both sides. From the payer seats it is an exclusion that decides where they may live, be treated, compete, and be housed, applied through examinations and documents they cannot satisfy. From the human rights bench it is a proportionality question. The same fact -- the criterion -- is a shield, a liability, a wall, and a docket item, and the engine classifies each seat from its own structural position rather than from the reading's uniform self-description.
 *
 * DIRECTIONALITY LOGIC:
 *   Structural declarations drive d. Natal females seeking sex-based protections are beneficiaries: the criterion admits them, subsidizes their protection, and their exit is unconstrained, so d sits near the beneficiary end. Sex-segregated service operators are administrators and collectors at once: they gain a defensible bright line and legitimacy but also carry liability and are bound by statute and rulings, so their derived d should land low-moderate rather than fully beneficiary; no override is authored because the declared structure already places them between the seats. Trans women and girls, intersex people, and athletes with DSD are target seats: admission is withheld from them by name of category, their exit is trapped because the criterion cannot be satisfied, and the derivation pushes them toward the full-target end. Courts are analytical observers with no flow to or from them. The reading's own framing predicts uniform experience ('it is simply biology'), but the seat structure shows that what varies is access, not biology -- which is exactly why the seats compute differently.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate is to protect privacy, safety, and medical needs in sex-segregated settings and to keep records coherent. Part of it is live: custodial safety and sex-specific medicine are real problems that need an admission rule. Part has outlived its function: binary sex markers on ordinary documents no longer do the administrative work they did when manual records required a proxy for anatomy, and sports sex testing has repeatedly harmed the women it was meant to protect without demonstrated fairness gains. Classifying the constraint as tangled rope rather than snare keeps the genuine coordination half visible; classifying it as rope would hide that its persistence depends on actively excluding a class that cannot comply. The coordination/extraction separability omega is where the two readings of the mandate could resolve.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where exactly does the disagreement lie between this reading and its sibling readings of the woman_female_category kernel?',
    'Compare institutional adjudication of identical edge cases across jurisdictions -- a trans woman''s admission to a women''s shelter, a DSD athlete''s eligibility, a birth-certificate correction -- and observe whether membership tracks biology, identity, or context.',
    'If institutions converge on contextual membership, this reading governs fewer domains and its extraction falls; if they converge on biology, the sibling readings'' extraction rises. The answer decides which reading''s extractiveness best represents the standing arrangement in most settings.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'The committer structure: one reading of a contested kernel, and where the readings diverge.').

omega_variable(
    chromosomal_sex_vs_developmental_primacy,
    'When karyotype, gonads, and phenotype diverge (46,XY with complete androgen insensitivity; 46,XX with congenital adrenal hyperplasia), which biological marker is authoritative for membership?',
    'Audit how registries, eligibility panels, and clinicians actually decide such cases and which marker they treat as dispositive.',
    'A karyotype-first reading excludes women who live as women or have borne children, expanding the payer set; a phenotype-first reading abandons strict chromosomal determination and shifts this reading''s empirical basis.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(chromosomal_sex_vs_developmental_primacy, empirical, 'Which biological marker governs when the markers disagree.').

omega_variable(
    gamete_capacity_scope,
    'Does ''gamete production capacity'' mean current function or the developmental organization of a body that produced ova?',
    'Check whether postmenopausal, infertile, or contraceptive-using women are treated as members under actual rules and clinical protocols.',
    'A current-function reading excludes most adult women past menopause and drastically expands the payer set; an organizational reading includes them but blunts the criterion''s claim to a sharp biological line.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gamete_capacity_scope, empirical, 'The scope of the gamete criterion and who fails it.').

omega_variable(
    coordination_extraction_separability,
    'Is a sex-based admission rule separable from the exclusion of trans women in the settings where it is claimed to matter (prisons, shelters, wards, sport)?',
    'Natural experiment from jurisdictions and facilities that adopted individualized or context-specific placement: do privacy and safety outcomes hold, and for whom?',
    'If separable, the measured extraction is not the price of coordination and the constraint tends toward pure extraction; if inseparable, part of the cost is the price of the coordination itself.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether the coordination half and the extraction half are structurally separable.').

omega_variable(
    custodial_safety_evidence,
    'Does excluding trans women from women''s custodial facilities measurably improve the safety of natal females in custody, and what happens to trans women housed in men''s facilities?',
    'Disaggregated assault and self-report data by housing status and prisoner category, collected confidentially and compared across jurisdictions with different placement policies.',
    'If the safety benefit to natal females is small while the cost to trans women is severe, the coordination half weakens substantially; a substantial benefit would make the exclusion far more defensible.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(custodial_safety_evidence, empirical, 'The empirical core of the safety justification in custodial settings.').

omega_variable(
    natural_fact_vs_institutional_rule,
    'Is the binary membership rule a natural fact, or an institutional policy layered on biological facts that are themselves more varied?',
    'Separate the biological claims (karyotype, gametes, and development are real and describable) from the membership rule (which of these facts admits a person to a legal and social category), and test whether the rule is forced by the biology or selected among several workable descriptions.',
    'If the rule is institutional, presenting it as material reality naturalizes an arrangement with beneficiaries; if the biology forces the rule, extraction is minimal and the mountain framing holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(natural_fact_vs_institutional_rule, conceptual, 'Whether the category rule is forced by biology or chosen over it.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(woman_female_category__sex_biology_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(woma_tr_t0, woman_female_category__sex_biology_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(woma_tr_t10, woman_female_category__sex_biology_reading, theater_ratio, 10, 0.28).
narrative_ontology:measurement(woma_tr_t20, woman_female_category__sex_biology_reading, theater_ratio, 20, 0.36).
narrative_ontology:measurement(woma_tr_t30, woman_female_category__sex_biology_reading, theater_ratio, 30, 0.28).
narrative_ontology:measurement(woma_tr_t40, woman_female_category__sex_biology_reading, theater_ratio, 40, 0.32).
narrative_ontology:measurement(woma_tr_t50, woman_female_category__sex_biology_reading, theater_ratio, 50, 0.4).

% Extraction over time
narrative_ontology:measurement(woma_be_t0, woman_female_category__sex_biology_reading, base_extractiveness, 0, 0.46).
narrative_ontology:measurement(woma_be_t10, woman_female_category__sex_biology_reading, base_extractiveness, 10, 0.5).
narrative_ontology:measurement(woma_be_t20, woman_female_category__sex_biology_reading, base_extractiveness, 20, 0.54).
narrative_ontology:measurement(woma_be_t30, woman_female_category__sex_biology_reading, base_extractiveness, 30, 0.55).
narrative_ontology:measurement(woma_be_t40, woman_female_category__sex_biology_reading, base_extractiveness, 40, 0.57).
narrative_ontology:measurement(woma_be_t50, woman_female_category__sex_biology_reading, base_extractiveness, 50, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(woma_su_t0, woman_female_category__sex_biology_reading, suppression_requirement, 0, 0.42).
narrative_ontology:measurement(woma_su_t10, woman_female_category__sex_biology_reading, suppression_requirement, 10, 0.48).
narrative_ontology:measurement(woma_su_t20, woman_female_category__sex_biology_reading, suppression_requirement, 20, 0.54).
narrative_ontology:measurement(woma_su_t30, woman_female_category__sex_biology_reading, suppression_requirement, 30, 0.5).
narrative_ontology:measurement(woma_su_t40, woman_female_category__sex_biology_reading, suppression_requirement, 40, 0.56).
narrative_ontology:measurement(woma_su_t50, woman_female_category__sex_biology_reading, suppression_requirement, 50, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(woman_female_category__sex_biology_reading, identity_coordination).
narrative_ontology:affects_constraint(woman_female_category__sex_biology_reading, woman_female_category__gender_identity_reading).
narrative_ontology:affects_constraint(woman_female_category__sex_biology_reading, woman_female_category__hybrid_contextual_reading).

% DUAL FORMULATION NOTE:
% The woman_female_category kernel decomposes into three linked readings rather than one constraint: sex_biology_reading (membership by biology), gender_identity_reading (membership by self-identification), and hybrid_contextual_reading (membership by context). They share a referent but differ in extractiveness, victim and beneficiary sets, and institutional carriers, so per the epsilon-invariance principle they are authored as separate stories and linked here. This reading is the upstream one for the sex-based carve-outs that the hybrid reading relies on.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

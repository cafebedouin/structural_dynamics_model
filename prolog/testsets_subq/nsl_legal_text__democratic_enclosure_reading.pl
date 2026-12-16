% ============================================================================
% CONSTRAINT STORY: nsl_legal_text__democratic_enclosure_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_nsl_legal_text__democratic_enclosure_reading, []).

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
 *   constraint_id: nsl_legal_text__democratic_enclosure_reading
 *   human_readable: Hong Kong National Security Law as Democratic Enclosure
 *   domain: legal/political
 *
 * SUMMARY:
 *   The Hong Kong National Security Law was enacted by the NPCSC on 30 June
 *   2020 and inserted into Basic Law Annex III. It creates four offenses
 *   (secession, subversion, terrorist activities, collusion with foreign
 *   forces), establishes a national security department in the Hong Kong
 *   police, assigns cases to designated judges, reverses the bail presumption
 *   for security offenses, and reaches conduct worldwide. This story reads
 *   that arrangement as a mechanism of democratic enclosure: a security
 *   framework whose operation has closed the space for opposition politics,
 *   independent journalism, and organized civil society, and criminalized
 *   dissent. The arrangement's extractiveness is high because its sanctions
 *   fall on expression and association rather than on violence, and its
 *   suppression is high because the remaining exits (silence, emigration,
 *   renunciation) are secured by the threat of prosecution rather than by
 *   consent.
 *
 * KEY AGENTS:
 *   - beijing_central_government: agenda setter and beneficiary (institutional/arbitrage) - wrote the law, holds final interpretation, collects political control
 *   - hksar_administration: constrained executor and beneficiary (institutional/constrained)
 *   - national_security_police: enforcement arm (organized/constrained)
 *   - hong_kong_judiciary: designated adjudicator (institutional/constrained)
 *   - pro_beijing_parties: beneficiary (powerful/mobile) - win under vetted elections
 *   - pro_democracy_opposition: primary target (moderate/constrained) - prosecuted, disqualified
 *   - independent_press: target (moderate/constrained) - closed and self-censoring
 *   - civil_society_organizations: target (moderate/constrained) - disbanding
 *   - human_rights_lawyers: target (moderate/constrained)
 *   - hong_kong_residents: mixed seat (moderate/constrained) - order benefits and speech costs
 *   - overseas_activists: excluded target (moderate/mobile) - warrants and bounties
 *   - international_human_rights_bodies: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(nsl_legal_text__democratic_enclosure_reading, 0.82).
domain_priors:suppression_score(nsl_legal_text__democratic_enclosure_reading, 0.87).
domain_priors:theater_ratio(nsl_legal_text__democratic_enclosure_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(nsl_legal_text__democratic_enclosure_reading, extractiveness, 0.82).
narrative_ontology:constraint_metric(nsl_legal_text__democratic_enclosure_reading, suppression_requirement, 0.87).
narrative_ontology:constraint_metric(nsl_legal_text__democratic_enclosure_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(nsl_legal_text__democratic_enclosure_reading, accessibility_collapse, 0.72).
narrative_ontology:constraint_metric(nsl_legal_text__democratic_enclosure_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(nsl_legal_text__democratic_enclosure_reading, snare).
narrative_ontology:human_readable(nsl_legal_text__democratic_enclosure_reading, "Hong Kong National Security Law as Democratic Enclosure").
narrative_ontology:topic_domain(nsl_legal_text__democratic_enclosure_reading, "legal/political").

domain_priors:requires_active_enforcement(nsl_legal_text__democratic_enclosure_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(nsl_legal_text__democratic_enclosure_reading, 'e1ec602b-26c9-49c2-85cb-2b7fb8c64965').
narrative_ontology:cs_kernel_codification('e1ec602b-26c9-49c2-85cb-2b7fb8c64965', fixed_text).
narrative_ontology:cs_authority_grounding('e1ec602b-26c9-49c2-85cb-2b7fb8c64965', extraction).
narrative_ontology:cs_interpretation_layer_present('e1ec602b-26c9-49c2-85cb-2b7fb8c64965').
narrative_ontology:cs_reading_relation('e1ec602b-26c9-49c2-85cb-2b7fb8c64965', nsl_legal_text__sovereignty_restoration_reading, coexists_with).
narrative_ontology:cs_reading_relation('e1ec602b-26c9-49c2-85cb-2b7fb8c64965', nsl_legal_text__jurisdictional_capture_reading, influences).
narrative_ontology:cs_axiom('e1ec602b-26c9-49c2-85cb-2b7fb8c64965', foundational, dissent_is_not_a_security_offense).
narrative_ontology:cs_axiom_status(dissent_is_not_a_security_offense, holdable).
narrative_ontology:cs_axiom_grounding('e1ec602b-26c9-49c2-85cb-2b7fb8c64965', dissent_is_not_a_security_offense, deontological).
narrative_ontology:cs_axiom('e1ec602b-26c9-49c2-85cb-2b7fb8c64965', foundational, democratic_closure_is_the_operative_function).
narrative_ontology:cs_axiom_status(democratic_closure_is_the_operative_function, holdable).
narrative_ontology:cs_axiom_grounding('e1ec602b-26c9-49c2-85cb-2b7fb8c64965', democratic_closure_is_the_operative_function, empirically_contingent).
narrative_ontology:cs_reference_frame('e1ec602b-26c9-49c2-85cb-2b7fb8c64965', security_law_with_liberal_guarantees).
narrative_ontology:cs_drift_state('e1ec602b-26c9-49c2-85cb-2b7fb8c64965', post_2024_safeguarding_ordinance, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('e1ec602b-26c9-49c2-85cb-2b7fb8c64965', '').
narrative_ontology:cs_kernel_id(nsl_legal_text__democratic_enclosure_reading, nsl_legal_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(nsl_legal_text__democratic_enclosure_reading, beijing_central_government).
narrative_ontology:constraint_beneficiary(nsl_legal_text__democratic_enclosure_reading, hksar_administration).
narrative_ontology:constraint_beneficiary(nsl_legal_text__democratic_enclosure_reading, pro_beijing_parties).
narrative_ontology:constraint_victim(nsl_legal_text__democratic_enclosure_reading, pro_democracy_opposition).
narrative_ontology:constraint_victim(nsl_legal_text__democratic_enclosure_reading, independent_press).
narrative_ontology:constraint_victim(nsl_legal_text__democratic_enclosure_reading, civil_society_organizations).
narrative_ontology:constraint_victim(nsl_legal_text__democratic_enclosure_reading, human_rights_lawyers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(nsl_legal_text__democratic_enclosure_reading, hong_kong_residents).
narrative_ontology:constraint_victim(nsl_legal_text__democratic_enclosure_reading, hong_kong_residents).
narrative_ontology:constraint_victim(nsl_legal_text__democratic_enclosure_reading, overseas_activists).
narrative_ontology:constraint_vindicates(nsl_legal_text__democratic_enclosure_reading, national_security_primacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Wrote the NSL through the NPCSC, added it to Basic Law Annex III, and retains final interpretation of its provisions. Operates the Office for Safeguarding National Security in Hong Kong, which can take over cases. Its political control over Hong Kong is more durable than before 2020, and it does not answer to the Hong Kong courts.
narrative_ontology:constraint_stakeholder(nsl_legal_text__democratic_enclosure_reading, beijing_central_government, agenda_setter,
    institutional, generational, arbitrage, global).

% Executes the law: brings prosecutions, designates the judges who hear security cases, disqualifies candidates through a vetting committee, and enacted the 2024 Safeguarding National Security Ordinance. Its authority depends on Beijing's approval while it absorbs public criticism for enforcement. It cannot amend or repeal the NSL.
narrative_ontology:constraint_stakeholder(nsl_legal_text__democratic_enclosure_reading, hksar_administration, agenda_setter,
    institutional, generational, constrained, regional).

% Arrests, searches, freezes assets, and detains suspects under expanded powers; its national security department was created by the law. Officers have been shielded from some civil claims and can hold suspects without charge for extended periods. Institutional standing and resources depend on continued operations.
narrative_ontology:constraint_stakeholder(nsl_legal_text__democratic_enclosure_reading, national_security_police, agenda_setter,
    organized, biographical, constrained, regional).

% Hears security cases through designated judges, with bail available only in narrow circumstances and NPCSC interpretations able to settle questions after the fact, as with the 2022 foreign-counsel interpretation. It has both acquitted and convicted defendants under the law. Its authority rests on common-law method while it applies a statute whose final meaning is set in Beijing.
narrative_ontology:constraint_stakeholder(nsl_legal_text__democratic_enclosure_reading, hong_kong_judiciary, agenda_setter,
    institutional, generational, constrained, regional).

% Hold nearly all seats under the post-2021 electoral rules and face no meaningful opposition at the ballot box. They support the security framework, hold office and patronage, and are not the subjects of its prosecutions. Their advantage comes from the new vetting and nomination system.
narrative_ontology:constraint_stakeholder(nsl_legal_text__democratic_enclosure_reading, pro_beijing_parties, beneficiary,
    powerful, biographical, mobile, regional).

% Faces disqualification, prosecution, and imprisonment: the '47 democrats' subversion case produced convictions and long sentences in 2024, and many leaders are jailed or in exile. Remaining groups do not campaign on their old platforms. Leaving politics or emigrating is possible but costly.
narrative_ontology:constraint_stakeholder(nsl_legal_text__democratic_enclosure_reading, pro_democracy_opposition, payer,
    moderate, biographical, constrained, regional).

% Outlets closed after arrests and asset freezes (Apple Daily and Stand News in 2021), and editors have been convicted of sedition. Surviving outlets avoid subjects that touch national security. Journalists can stop reporting on politics, leave Hong Kong, or continue at legal risk.
narrative_ontology:constraint_stakeholder(nsl_legal_text__democratic_enclosure_reading, independent_press, payer,
    moderate, biographical, constrained, regional).

% Unions, professional bodies, and rights groups have disbanded under legal pressure (the Civil Human Rights Front, the Professional Teachers' Union, and the Confederation of Trade Unions in 2021). Registration, foreign funding, and political advocacy are restricted. Remaining groups mostly provide services.
narrative_ontology:constraint_stakeholder(nsl_legal_text__democratic_enclosure_reading, civil_society_organizations, payer,
    moderate, biographical, constrained, regional).

% Represent security defendants under constrained conditions: foreign counsel were excluded by the 2022 interpretation, and some lawyers and funders have been arrested or warned. Practice that is seen as political carries professional and personal risk. The choice is to take cases, avoid them, or leave.
narrative_ontology:constraint_stakeholder(nsl_legal_text__democratic_enclosure_reading, human_rights_lawyers, payer,
    moderate, biographical, constrained, regional).

% Live under the law's effects on speech, media, assembly, and education. Some report restored public order as a benefit; others self-censor or emigrate, with UK BN(O) visas taken up by more than a hundred thousand people. For most, exit is available but costly, and staying means adapting to the narrowed public sphere.
narrative_ontology:constraint_stakeholder(nsl_legal_text__democratic_enclosure_reading, hong_kong_residents, payer,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(nsl_legal_text__democratic_enclosure_reading, hong_kong_residents, beneficiary).

% Left Hong Kong and face arrest warrants, bounties, and asset freezes under the law's extraterritorial reach; some have relatives in Hong Kong who have been questioned. They argue publicly from abroad but have no standing in the Hong Kong process. Their exit is complete geographically but incomplete for family and assets.
narrative_ontology:constraint_stakeholder(nsl_legal_text__democratic_enclosure_reading, overseas_activists, excluded,
    moderate, biographical, mobile, global).
narrative_ontology:stakeholder_secondary_role(nsl_legal_text__democratic_enclosure_reading, overseas_activists, payer).

% UN mandates and treaty bodies review and criticize the law, issuing reports and recommendations, including a 2022 Human Rights Committee review of Hong Kong. They have no enforcement power, and the authorities reject their findings and restrict access. They work analytically from outside.
narrative_ontology:constraint_stakeholder(nsl_legal_text__democratic_enclosure_reading, international_human_rights_bodies, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(nsl_legal_text__democratic_enclosure_reading, beijing_central_government).
narrative_ontology:fixing_cost_class(nsl_legal_text__democratic_enclosure_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Creates a legal process for investigating, prosecuting, and deterring acts defined as endangering national security (secession, subversion, terrorism, collusion with foreign forces), giving the HKSAR an enforcement framework it lacked, and establishing a public-order baseline after the 2019 unrest.
% TRANSFER_FUNCTION: Moves discretion over political speech, association, and candidacy from Hong Kong's open institutions to the central government, the national security police, designated judges, and a candidate-vetting committee; the legal sanction shifts from the policing of conduct toward the prosecution of expression and organizing.
% ABSENT_VOICES: Opposition legislators, civil society, and press were excluded from the law's drafting: the NPCSC enacted it without local consultation. They would contest the offense definitions, the reversed bail presumption, designated-judge process, and extraterritorial reach. Excluded voices also include residents who oppose the law but have no route to change it.
% DISAPPEARANCE_RATIONALE: If the NSL vanished overnight, the national security department, the designated-judge arrangement, the candidate-vetting basis, the '47' subversion sentences, and the legal ground for closing outlets would all be affected. Hong Kong politics would reorganize within months. The underlying security problem would remain, but the enclosure machinery would not.
% FOUNDING_PROBLEM: The 2019 unrest (mass protests, the storming of the Legislative Council, arson, and clashes with police) exposed that the HKSAR had not enacted Article 23 national-security legislation since 2003, while Beijing saw foreign interference in the crisis.
% FOUNDING_PROBLEM_CORROBORATION: The HKSAR and central governments attest that security threats remain and cite the 2019 violence and continuing plots; independent attestation that the current scope is necessary is limited. Outside the benefiting parties, UN human rights mechanisms, international NGOs, and many journalists and academics attest that public order was substantially restored by 2021 and that enforcement has shifted to expression and political organization. Court records showing convictions for speech and association offenses support the latter account.
narrative_ontology:disappearance_verdict(nsl_legal_text__democratic_enclosure_reading, world_rearranges).
narrative_ontology:founding_problem_status(nsl_legal_text__democratic_enclosure_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(nsl_legal_text__democratic_enclosure_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(nsl_legal_text__democratic_enclosure_reading, 'none', 1).
narrative_ontology:epsilon_provenance(nsl_legal_text__democratic_enclosure_reading, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(nsl_legal_text__democratic_enclosure_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(nsl_legal_text__democratic_enclosure_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(nsl_legal_text__democratic_enclosure_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.82 because the sanctions fall on expression and political association, and the security justification is only weakly matched by the enforcement mix: official figures report hundreds of arrests since 2020, and the most prominent cases are subversion and collusion prosecutions of politicians, publishers, and activists rather than terrorism. Suppression is 0.87 because persistence depends on enforcement capacity (the national security department, designated judges, the reversed bail presumption, the exclusion of foreign counsel) plus the 2024 Safeguarding National Security Ordinance, not on participants' preference. Theater is 0.35: security review and prosecution are real activities, but the security framing performs a function the enforcement record only partly supports. Accessibility collapse is 0.72: legal exits (acquittal, appeal) exist but are narrow, emigration remains possible, and principled opposition has no lawful route to power. Resistance is 0.45: open resistance was crushed after 2021, but court defenses, emigration, and diaspora advocacy continue. The measurement series share one 2020-2025 grid and show extractiveness and suppression rising as the apparatus expanded (electoral overhaul 2021, NPCSC interpretation 2022, Article 23 ordinance 2024). gain_flow names the central government because the durable gains from the arrangement (control over Hong Kong politics) accrue there rather than to the local enforcers; fixing_cost is prohibitive because the NSL sits in Basic Law Annex III and can only be removed or amended by the NPCSC, not by the HKSAR.
 *
 * PERSPECTIVAL GAP:
 *   From the central government's seat the law is a coordination success: it ended the 2019 crisis and secured 'patriots governing Hong Kong'. From the opposition and press seats the same arrangement is enforced extraction: the prosecuted conduct is speech and organizing, and the security framing is not experienced as protection. The HKSAR administration and judiciary sit in between: they enforce the law and absorb its unpopularity while remaining subordinate to Beijing's interpretation. Residents experience both the restored order the government cites and the narrowing of public life.
 *
 * DIRECTIONALITY LOGIC:
 *   The declared beneficiaries are the central government, the HKSAR administration, and the pro-Beijing parties: they set or support the rules and are not the subjects of the offenses. The declared victims are the opposition, the press, civil-society organizations, and rights lawyers: the sanctions land on their speech, association, and political activity, and their exits are constrained. The judiciary and residents are mixed seats, and overseas activists are targets with mobile exit. Under the engine's derivation, beneficiaries get low d and victims get high d; the HKSAR administration should sit between Beijing and the targets because it is both an executor and a subordinate.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is contested. If public order was substantially restored by 2021, as critics attest, the continued expansion of the security apparatus (the 2024 ordinance, prosecutions for books and slogans) shows the mandate shifting from security to political control. If security threats genuinely persist, as the authorities attest, the enforcement is proportionate. The classification does not settle this; the omega coordination_extraction_separability names the question. What the metrics record is that the extraction side is large and enforced, while the coordination side is asserted more than demonstrated in the prosecution mix.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'Which structural reading of the NSL text is correct: democratic enclosure, jurisdictional capture, or sovereign security restoration?',
    'Compare the prosecution mix (expression and association versus violence and terrorism), the interpretive record (NPCSC references and designated-judge outcomes), and the institutional effects on the legal system and the electoral system against each reading''s predictions.',
    'The readings assign different extractiveness to the same text. If the sovereignty reading is correct, extraction is low and the arrangement is coordination-dominant. If the enclosure reading is correct, extraction is high and the security framing is cover. If the capture reading is correct, the extraction operates at the legal-system level rather than the political level.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'The kernel admits multiple structural readings; this story instantiates the enclosure reading.').

omega_variable(
    suppression_structural_vs_internalized,
    'How much of the measured suppression is structural (prosecution, closure, disqualification) and how much is internalized (self-censorship, anticipatory compliance)?',
    'Compare the speech and publishing behavior of outlets and individuals in Hong Kong with those of the same organizations or journalists in exile; use survey measures of self-censorship; observe behavior when a legal threat is removed or clarified.',
    'If internalized suppression dominates, effective suppression will persist even if enforcement relaxes, and the cost is carried by the governed rather than imposed by the enforcers.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(suppression_structural_vs_internalized, empirical, 'Whether suppression operates through enforcement or through internalized caution.').

omega_variable(
    coordination_extraction_separability,
    'Could the security coordination function (preventing terrorism and restoring order) be served without the extraction from political speech, association, and candidacy?',
    'Compare jurisdictions with narrower security offenses and ordinary criminal process for comparable threat levels; assess whether the NSL''s design features (bail presumption, designated judges, extraterritorial reach, broad offense definitions) are necessary for the stated threats.',
    'If separable, the measured extraction is not the price of coordination and the arrangement is snare-like. If inseparable, part of the extraction is coordination cost.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether the security function and the political extraction are structurally separable.').

omega_variable(
    victim_set_boundary,
    'Does the cost fall on the whole resident population or mainly on the organized democratic sector?',
    'Survey data on support and fear; emigration data; comparison of residents who support the law with those who self-censor; analysis of who is actually prosecuted.',
    'Determines whether the constraint is targeted at organized actors or encloses the population generally, and shifts residents'' directionality between symmetric and target.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_set_boundary, empirical, 'Whether the victim set is the organized democratic sector or the general population.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(nsl_legal_text__democratic_enclosure_reading, 2020, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(nsl__tr_t2020, nsl_legal_text__democratic_enclosure_reading, theater_ratio, 2020, 0.2).
narrative_ontology:measurement(nsl__tr_t2021, nsl_legal_text__democratic_enclosure_reading, theater_ratio, 2021, 0.25).
narrative_ontology:measurement(nsl__tr_t2022, nsl_legal_text__democratic_enclosure_reading, theater_ratio, 2022, 0.28).
narrative_ontology:measurement(nsl__tr_t2023, nsl_legal_text__democratic_enclosure_reading, theater_ratio, 2023, 0.31).
narrative_ontology:measurement(nsl__tr_t2024, nsl_legal_text__democratic_enclosure_reading, theater_ratio, 2024, 0.33).
narrative_ontology:measurement(nsl__tr_t2025, nsl_legal_text__democratic_enclosure_reading, theater_ratio, 2025, 0.35).

% Extraction over time
narrative_ontology:measurement(nsl__be_t2020, nsl_legal_text__democratic_enclosure_reading, base_extractiveness, 2020, 0.62).
narrative_ontology:measurement(nsl__be_t2021, nsl_legal_text__democratic_enclosure_reading, base_extractiveness, 2021, 0.7).
narrative_ontology:measurement(nsl__be_t2022, nsl_legal_text__democratic_enclosure_reading, base_extractiveness, 2022, 0.75).
narrative_ontology:measurement(nsl__be_t2023, nsl_legal_text__democratic_enclosure_reading, base_extractiveness, 2023, 0.78).
narrative_ontology:measurement(nsl__be_t2024, nsl_legal_text__democratic_enclosure_reading, base_extractiveness, 2024, 0.81).
narrative_ontology:measurement(nsl__be_t2025, nsl_legal_text__democratic_enclosure_reading, base_extractiveness, 2025, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(nsl__su_t2020, nsl_legal_text__democratic_enclosure_reading, suppression_requirement, 2020, 0.65).
narrative_ontology:measurement(nsl__su_t2021, nsl_legal_text__democratic_enclosure_reading, suppression_requirement, 2021, 0.76).
narrative_ontology:measurement(nsl__su_t2022, nsl_legal_text__democratic_enclosure_reading, suppression_requirement, 2022, 0.8).
narrative_ontology:measurement(nsl__su_t2023, nsl_legal_text__democratic_enclosure_reading, suppression_requirement, 2023, 0.83).
narrative_ontology:measurement(nsl__su_t2024, nsl_legal_text__democratic_enclosure_reading, suppression_requirement, 2024, 0.86).
narrative_ontology:measurement(nsl__su_t2025, nsl_legal_text__democratic_enclosure_reading, suppression_requirement, 2025, 0.87).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(nsl_legal_text__democratic_enclosure_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(nsl_legal_text__democratic_enclosure_reading, sovereignty_restoration_reading).
narrative_ontology:affects_constraint(nsl_legal_text__democratic_enclosure_reading, jurisdictional_capture_reading).

% DUAL FORMULATION NOTE:
% The NSL kernel decomposes into three readings of one legal text: democratic enclosure (this story), sovereignty restoration, and jurisdictional capture. Each is a separate constraint with its own extractiveness and beneficiary/victim structure. The readings are linked by cs_structure.reading_relations; this story is not a measurement parameter of the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

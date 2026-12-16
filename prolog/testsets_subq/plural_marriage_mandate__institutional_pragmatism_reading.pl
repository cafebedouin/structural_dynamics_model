% ============================================================================
% CONSTRAINT STORY: plural_marriage_mandate__institutional_pragmatism_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_plural_marriage_mandate__institutional_pragmatism_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: plural_marriage_mandate__institutional_pragmatism_reading
 *   human_readable: Plural Marriage Mandate and the 1890 Manifesto (Institutional Pragmatism Reading)
 *   domain: religious/institutional/political
 *
 * SUMMARY:
 *   Between 1852 and 1904 the leadership of the Latter-day Saints publicly
 *   taught plural marriage as a requirement for exaltation, administered it
 *   through sealing ordinances, and defended it against escalating federal
 *   criminalization until the 1890 Manifesto announced its suspension. This
 *   story instantiates the institutional_pragmatism_reading of the
 *   plural_marriage_mandate kernel: the Manifesto is read as strategic
 *   institutional adaptation in which the revelation narrative legitimated a
 *   survival-driven capitulation to superior coercive power. On this reading
 *   the primary observable is the M-set gap: the canonical doctrine was not
 *   revised, public practice was suspended, and plural sealings continued in
 *   secret until the 1904 Second Manifesto and the Smoot hearings. The
 *   beneficiary seat is the church leadership, which retained authority and
 *   gained restored political rights; the victim seats include the plural
 *   wives whose households were the material of the system and the first
 *   wives who were not told what their husbands and their church were doing.
 *   The claimed type is tangled_rope: the arrangement coordinated real
 *   household and community functions while extracting from the people it
 *   governed. The metrics are authored independently of the claim and are not
 *   tuned to produce it.
 *
 * KEY AGENTS:
 *   - latter_day_saints_leadership: agenda setter and primary beneficiary (institutional power / arbitrage exit) - administers the mandate, receives loyalty and authority, negotiates the public suspension
 *   - plural_wives: primary payer (powerless / identity-locked) - bear the household, reproductive, and social costs of the mandate
 *   - monogamous_first_wives: secondary payer (powerless / constrained) - often uninformed of new sealings and bound to a household structure they cannot contest
 *   - federal_officials_and_courts: external coercive actor (institutional / mobile) - criminalize cohabitation, disincorporate the church, seize property
 *   - antipolygamy_women_organizers: excluded voice (organized / mobile) - petition Congress against the system but are outside the church's decision process
 *   - reorganized_lds_dissenters: excluded voice (moderate / mobile) - reject the mandate on doctrinal grounds and leave
 *   - mormon_studies_historians: analytical observer (analytical / analytical) - reconstruct the gap from archives, hearings, and diaries
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(plural_marriage_mandate__institutional_pragmatism_reading, 0.72).
domain_priors:suppression_score(plural_marriage_mandate__institutional_pragmatism_reading, 0.84).
domain_priors:theater_ratio(plural_marriage_mandate__institutional_pragmatism_reading, 0.68).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(plural_marriage_mandate__institutional_pragmatism_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(plural_marriage_mandate__institutional_pragmatism_reading, suppression_requirement, 0.84).
narrative_ontology:constraint_metric(plural_marriage_mandate__institutional_pragmatism_reading, theater_ratio, 0.68).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(plural_marriage_mandate__institutional_pragmatism_reading, accessibility_collapse, 0.78).
narrative_ontology:constraint_metric(plural_marriage_mandate__institutional_pragmatism_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(plural_marriage_mandate__institutional_pragmatism_reading, tangled_rope).
narrative_ontology:human_readable(plural_marriage_mandate__institutional_pragmatism_reading, "Plural Marriage Mandate and the 1890 Manifesto (Institutional Pragmatism Reading)").
narrative_ontology:topic_domain(plural_marriage_mandate__institutional_pragmatism_reading, "religious/institutional/political").

domain_priors:requires_active_enforcement(plural_marriage_mandate__institutional_pragmatism_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(plural_marriage_mandate__institutional_pragmatism_reading, 'a0743edd-b2b4-431f-90af-b693f7246fc8').
narrative_ontology:cs_kernel_codification('a0743edd-b2b4-431f-90af-b693f7246fc8', fixed_text).
narrative_ontology:cs_authority_grounding('a0743edd-b2b4-431f-90af-b693f7246fc8', extraction).
narrative_ontology:cs_interpretation_layer_present('a0743edd-b2b4-431f-90af-b693f7246fc8').
narrative_ontology:cs_reading_relation('a0743edd-b2b4-431f-90af-b693f7246fc8', plural_marriage_mandate__endogenous_reinterpretation_reading, forecloses).
narrative_ontology:cs_reading_relation('a0743edd-b2b4-431f-90af-b693f7246fc8', plural_marriage_mandate__exogenous_override_reading, coexists_with).
narrative_ontology:cs_axiom('a0743edd-b2b4-431f-90af-b693f7246fc8', foundational, revelation_claim_functions_as_legitimation).
narrative_ontology:cs_axiom_status(revelation_claim_functions_as_legitimation, holdable).
narrative_ontology:cs_axiom_grounding('a0743edd-b2b4-431f-90af-b693f7246fc8', revelation_claim_functions_as_legitimation, empirically_contingent).
narrative_ontology:cs_axiom('a0743edd-b2b4-431f-90af-b693f7246fc8', secondary, doctrinal_kernel_retained_while_practice_yields).
narrative_ontology:cs_axiom_status(doctrinal_kernel_retained_while_practice_yields, holdable).
narrative_ontology:cs_axiom_grounding('a0743edd-b2b4-431f-90af-b693f7246fc8', doctrinal_kernel_retained_while_practice_yields, instrumental).
narrative_ontology:cs_reference_frame('a0743edd-b2b4-431f-90af-b693f7246fc8', plural_sealing_required_for_exaltation).
narrative_ontology:cs_drift_state('a0743edd-b2b4-431f-90af-b693f7246fc8', post_manifesto_secret_continuation_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('a0743edd-b2b4-431f-90af-b693f7246fc8', '').
narrative_ontology:cs_kernel_id(plural_marriage_mandate__institutional_pragmatism_reading, plural_marriage_mandate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(plural_marriage_mandate__institutional_pragmatism_reading, latter_day_saints_leadership).
narrative_ontology:constraint_victim(plural_marriage_mandate__institutional_pragmatism_reading, plural_wives).
narrative_ontology:constraint_victim(plural_marriage_mandate__institutional_pragmatism_reading, monogamous_first_wives).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Wilford Woodruff and the apostles hold the sealing keys. They decide who may be sealed, teach the doctrine publicly, negotiate with federal officials, and in 1890 issue the Manifesto suspending public plural marriage while the doctrine remains canonical. They bear prosecutions and property seizure, and after 1890 they retain control of the sealings that continue, gaining restored political rights and statehood while the costs of concealment stay with the households. Leaving the arrangement would mean abandoning office and doctrine, so they move between public compliance and private continuation.
narrative_ontology:constraint_stakeholder(plural_marriage_mandate__institutional_pragmatism_reading, latter_day_saints_leadership, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(plural_marriage_mandate__institutional_pragmatism_reading, latter_day_saints_leadership, beneficiary).

% Women sealed into plural households bear childbearing, household labor, and the economic precariousness of families whose resources are divided. Their eternal status runs through a sealing they cannot dissolve without leaving the faith, and many were young and dependent at sealing. Exit looks like divorce, poverty, and loss of salvation, so most stay, and some record grief only in private diaries.
narrative_ontology:constraint_stakeholder(plural_marriage_mandate__institutional_pragmatism_reading, plural_wives, payer,
    powerless, biographical, identity_locked, regional).

% First wives in plural households live in a structure where a husband's new sealings need not be disclosed to them and their own salvation is tied to consent. They keep household standing and a public role, which gives them more room than the sealed plural wives but binds them to a marriage they cannot reform. After 1890 many are told the practice has ended while sealings continue, and those who speak of it face a church court.
narrative_ontology:constraint_stakeholder(plural_marriage_mandate__institutional_pragmatism_reading, monogamous_first_wives, payer,
    powerless, biographical, constrained, regional).

% Congress, the courts, and federal marshals criminalize cohabitation, disincorporate the church, seize its property, and bar polygamists from office and the ballot through the Morrill, Edmunds, and Edmunds-Tucker acts. They hold national power and no personal exposure to the mandate; their goal is the end of plural marriage as a condition of statehood. They can be satisfied by public compliance and have little access to what happens inside sealing rooms.
narrative_ontology:constraint_stakeholder(plural_marriage_mandate__institutional_pragmatism_reading, federal_officials_and_courts, agenda_setter,
    institutional, generational, mobile, national).

% Women's organizations outside the church collect tens of thousands of signatures against plural marriage and petition Congress, arguing that the system degrades women. They are organized and mobile, but they have no seat in the church's councils and their petitions cannot enter the sealing decision. Their voice is heard in the press and in Congress, not in the congregations.
narrative_ontology:constraint_stakeholder(plural_marriage_mandate__institutional_pragmatism_reading, antipolygamy_women_organizers, excluded,
    organized, biographical, mobile, national).

% Members and leaders who reject the mandate on doctrinal grounds reorganize outside the Utah church and argue that plural marriage was never a divine requirement. They hold moderate power and can leave, and their existence is a standing internal counter-voice that the leadership treats as apostasy. They preserve an alternative reading of the founding revelations.
narrative_ontology:constraint_stakeholder(plural_marriage_mandate__institutional_pragmatism_reading, reorganized_lds_dissenters, excluded,
    moderate, generational, mobile, regional).

% Academic and independent historians reconstruct what was sealed, by whom, and when, from church archives, the Smoot hearings, court records, and women's diaries. They have no stake in the arrangement and no power over it, but their work is the main outside check on the leadership's account of what the Manifesto did.
narrative_ontology:constraint_stakeholder(plural_marriage_mandate__institutional_pragmatism_reading, mormon_studies_historians, observer,
    analytical, biographical, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(plural_marriage_mandate__institutional_pragmatism_reading, latter_day_saints_leadership).
narrative_ontology:fixing_cost_class(plural_marriage_mandate__institutional_pragmatism_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: In a gathered settler community the arrangement assigns household membership, inheritance, kinship, and eternal status through a shared ordinance, and it gives the community one authoritative body to regulate marriage across a frontier population. It also coordinates relations with the federal state by giving the leadership a single seat to negotiate compliance.
% TRANSFER_FUNCTION: It moves women's labor, sexuality, property, and children into sealed households, and moves loyalty, tithes, and disciplinary authority to the church leadership. After 1890 it also moves public legitimacy and political rights to the institution while the legal and social costs stay with the plural families and the first wives who were not told.
% ABSENT_VOICES: Plural wives who objected are largely absent from the official record and speak only in diaries, divorce petitions, and later testimony. First wives not told of new sealings had no formal voice. Dissenters who left and women's organizations that petitioned Congress were outside the church's decision process. The most absent voice is that of the young brides whose consent was formalized by ordinance rather than by a contract they could refuse.
% DISAPPEARANCE_RATIONALE: Sealing, inheritance, household composition, and the exaltation doctrine are keyed to this arrangement. If it vanished overnight, the kinship system, the leadership's authority over family formation, and much of the community's social order would reorganize; the federal state would gain an immediate settlement, and the plural households would be the first to change.
% FOUNDING_PROBLEM: To institute the exaltation doctrine of celestial marriage in a gathered community and to consolidate prophetic authority over household formation, sealing, and inheritance against both internal and external opposition.
% FOUNDING_PROBLEM_CORROBORATION: The leadership attests that the founding problem remains live because the exaltation requirement is unchanged and only its public administration was suspended. Outside the beneficiary set, federal court records and the 1904 Smoot hearings attest that the legal problem was managed rather than resolved, RLDS dissident publications attest that the doctrine itself was disputed, and non-Mormon historians and women's diaries attest that the practical social problem was gone for most households by 1890. No one outside the leadership attests that the practical mandate was still necessary after statehood.
narrative_ontology:disappearance_verdict(plural_marriage_mandate__institutional_pragmatism_reading, world_rearranges).
narrative_ontology:founding_problem_status(plural_marriage_mandate__institutional_pragmatism_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(plural_marriage_mandate__institutional_pragmatism_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(plural_marriage_mandate__institutional_pragmatism_reading, 'none', 1).
narrative_ontology:epsilon_provenance(plural_marriage_mandate__institutional_pragmatism_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(plural_marriage_mandate__institutional_pragmatism_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(plural_marriage_mandate__institutional_pragmatism_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(plural_marriage_mandate__institutional_pragmatism_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.72: on this reading the mandate transfers women's labor, property, and reproductive capacity into sealed households and consolidates disciplinary authority over them in the leadership, and the transfer does not fall when public practice is suspended because the post-1890 period adds concealment and legal jeopardy to the same households. Suppression is 0.84: compliance was secured by salvific stakes, ecclesiastical courts, economic dependency, and after 1890 by secrecy enforced against those who spoke. Accessibility collapse is 0.78 because exit meant apostasy, which in this community meant losing one's eternal family as well as one's social world. Resistance is 0.45: the federal government was a powerful external adversary and internal dissent existed, but most members complied. Theater is 0.68 because the primary observable of this reading is the gap between the doctrinal claim and the practice actually administered. The measurement series share one grid (1852, 1861, 1870, 1878, 1887, 1890, 1896, 1904) so every metric is authored at every examined point; extractiveness rises through the federal crusade and stays high after the Manifesto, while theater jumps at 1890 and peaks in the statehood-and-secrecy years. The claim and the metrics are separately authored judgments: the metrics are what I believe descriptively true of the arrangement's operation, and the claim is what I believe structurally true of it.
 *
 * PERSPECTIVAL GAP:
 *   From the leadership's seat the arrangement is a stewardship that kept a covenant community intact through a war of attrition; from a plural wife's seat it is a system that allocated her body, labor, and eternal status through an ordinance she could not refuse without losing her salvation and her social world; from a first wife's seat it is a household economy in which new sealings could be contracted without her knowledge; from the federal seat it is a criminal arrangement the courts could reach only partially. The engine computes these seats from power, exit, and beneficiary or victim position; the divergence is the data.
 *
 * DIRECTIONALITY LOGIC:
 *   The leadership is declared beneficiary and administers the constraint, so its directionality sits near the beneficiary end: the arrangement subsidizes it rather than targeting it. Plural wives are declared victims with identity-locked exit, which pushes them toward the full-target end because the constraint reaches them and they cannot leave it without dissolving who they are. Monogamous first wives are victims with constrained exit, slightly less than full target because they retained household standing and could in rare cases divorce. Federal officials, antipolygamy organizers, dissenters, and historians are not declared beneficiaries or victims; they sit outside the transfer and should derive near symmetric. The federal seat shares the institutional power atom with the leadership, so the per-atom derivation may not fully separate them; the qualitative difference is documented in their situations, and no override is declared because an atom-level override would also move the leadership's directionality.
 *
 * MANDATROPHY ANALYSIS:
 *   On this reading the public mandate had outlived its legal and social function by 1890, but the doctrine had not, and the institution's authority was tied to the doctrine. That is exactly the shape that can be mislabeled: it looks like pure extraction, a coercive institution preserving itself, and it looks like pure coordination, a covenant community maintaining its kinship system. The tangled-rope claim records that both are real: the household and sealing functions were genuine for participants, and the leadership's retention of the doctrine while suspending the practice concentrated the gains at the top. The R5 interview is answered as contested rather than dead because the parties dispute whether the exaltation problem is still live; a death verdict would have been an over-claim, not an inference from the metrics.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    revelation_provenance,
    'Was the 1890 Manifesto a revelation received before the decision, or a post-hoc theological ratification of a decision already forced by federal power?',
    'Dating and provenance of Woodruff''s diary entries and the draft text against the political negotiations over Utah statehood and the pending Supreme Court property cases, compared with the different process behind the 1904 Second Manifesto.',
    'If ratification followed the political decision, the endogenous_reinterpretation_reading''s causal claim fails and this reading''s legitimation account gains support; if a genuine revelatory process preceded it, that sibling gains support.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(revelation_provenance, empirical, 'Whether the revelation narrative caused or ratified the 1890 capitulation.').

omega_variable(
    secret_continuation_scale,
    'How many plural marriages were authorized between 1890 and 1904, and by whom?',
    'Smoot hearing testimony, church sealing records, and genealogical reconstruction of post-Manifesto marriages.',
    'A large, leadership-authorized continuation establishes the M-set gap as primary and supports the tangled-rope classification; a small, local-only continuation would weaken the theater component.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(secret_continuation_scale, empirical, 'The scale of post-Manifesto plural marriages.').

omega_variable(
    consent_and_coercion_ambiguity,
    'Did plural wives consent, or was their participation coerced by economic dependency, youth, and salvific pressure?',
    'Diaries, divorce petitions, age-at-marriage records, and court testimony compared across household wealth.',
    'If coercion dominates, extractiveness and victim status rise; if consent dominates, the arrangement is closer to a coordination mechanism for the participants themselves.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(consent_and_coercion_ambiguity, empirical, 'Consent versus coercion in plural marriages.').

omega_variable(
    kernel_reading_disagreement_location,
    'Where is the disagreement between the institutional_pragmatism_reading and its siblings located: in the causal role of the revelation claim, in the normative status of the outcome, or in the scale of the post-1890 gap?',
    'Compare the readings on the same referent: the endogenous reading locates the dispute in the authority of the prophetic channel, the exogenous reading in the normative status of coercion, and this reading in the function of the doctrinal claim as legitimation. Archival tests of revelation provenance and continuation scale discriminate the causal accounts.',
    'If the disagreement proves purely normative, whether the outcome was legitimate, the readings are observer-axis variants of one constraint rather than structurally distinct constraints; if it is causal, they carry different extractiveness and belong to the family as separate stories.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_disagreement_location, conceptual, 'Where the kernel readings structurally diverge.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(plural_marriage_mandate__institutional_pragmatism_reading, 0, 52).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(plur_tr_t0, plural_marriage_mandate__institutional_pragmatism_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(plur_tr_t9, plural_marriage_mandate__institutional_pragmatism_reading, theater_ratio, 9, 0.18).
narrative_ontology:measurement(plur_tr_t18, plural_marriage_mandate__institutional_pragmatism_reading, theater_ratio, 18, 0.2).
narrative_ontology:measurement(plur_tr_t26, plural_marriage_mandate__institutional_pragmatism_reading, theater_ratio, 26, 0.25).
narrative_ontology:measurement(plur_tr_t35, plural_marriage_mandate__institutional_pragmatism_reading, theater_ratio, 35, 0.38).
narrative_ontology:measurement(plur_tr_t38, plural_marriage_mandate__institutional_pragmatism_reading, theater_ratio, 38, 0.62).
narrative_ontology:measurement(plur_tr_t44, plural_marriage_mandate__institutional_pragmatism_reading, theater_ratio, 44, 0.7).
narrative_ontology:measurement(plur_tr_t52, plural_marriage_mandate__institutional_pragmatism_reading, theater_ratio, 52, 0.68).

% Extraction over time
narrative_ontology:measurement(plur_be_t0, plural_marriage_mandate__institutional_pragmatism_reading, base_extractiveness, 0, 0.6).
narrative_ontology:measurement(plur_be_t9, plural_marriage_mandate__institutional_pragmatism_reading, base_extractiveness, 9, 0.62).
narrative_ontology:measurement(plur_be_t18, plural_marriage_mandate__institutional_pragmatism_reading, base_extractiveness, 18, 0.63).
narrative_ontology:measurement(plur_be_t26, plural_marriage_mandate__institutional_pragmatism_reading, base_extractiveness, 26, 0.65).
narrative_ontology:measurement(plur_be_t35, plural_marriage_mandate__institutional_pragmatism_reading, base_extractiveness, 35, 0.69).
narrative_ontology:measurement(plur_be_t38, plural_marriage_mandate__institutional_pragmatism_reading, base_extractiveness, 38, 0.7).
narrative_ontology:measurement(plur_be_t44, plural_marriage_mandate__institutional_pragmatism_reading, base_extractiveness, 44, 0.73).
narrative_ontology:measurement(plur_be_t52, plural_marriage_mandate__institutional_pragmatism_reading, base_extractiveness, 52, 0.72).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(plural_marriage_mandate__institutional_pragmatism_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(plural_marriage_mandate__institutional_pragmatism_reading, identity_coordination).
narrative_ontology:affects_constraint(plural_marriage_mandate__institutional_pragmatism_reading, plural_marriage_mandate__endogenous_reinterpretation_reading).
narrative_ontology:affects_constraint(plural_marriage_mandate__institutional_pragmatism_reading, plural_marriage_mandate__exogenous_override_reading).

% DUAL FORMULATION NOTE:
% The plural_marriage_mandate kernel decomposes into three readings that share a referent but differ in extractiveness because they locate the operative mechanism differently: endogenous reinterpretation locates it in a genuine prophetic channel, exogenous override in federal coercion, and institutional pragmatism in the leadership's survival calculation legitimated by doctrinal claims. They are linked as a family; none is the correct reading for classification purposes.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

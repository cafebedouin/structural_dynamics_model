% ============================================================================
% CONSTRAINT STORY: quran_hadith_substrate__state_hybrid
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_quran_hadith_substrate__state_hybrid, []).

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
 *   constraint_id: quran_hadith_substrate__state_hybrid
 *   human_readable: State-Administered Sharia: Selective Codification under Sovereign Legitimation
 *   domain: legal/religious/political
 *
 * SUMMARY:
 *   This constraint is the state_hybrid reading of the quran_hadith_substrate
 *   kernel: the modern state treats the Quran and hadith as authoritative
 *   sources it administers, applying classical rulings where they stabilize
 *   family and penal order and secular or reformist frameworks where they
 *   would obstruct commerce and administration. Legitimacy is claimed from
 *   political sovereignty rather than from fidelity to any single
 *   interpretive tradition. It is one reading among three; the
 *   traditionalist_taqlid and reformist_ijtihad readings instantiate
 *   different constraints with different epsilon values. The metrics below
 *   describe the standing arrangement as it operates, authored independently
 *   of the tangled_rope claim.
 *
 * KEY AGENTS:
 *   - - state_ruling_elite: Primary beneficiary and agenda setter (institutional/mobile) â decides the domain split and collects legitimacy from it
 *   - - official_religious_bureaucracy: Beneficiary and secondary agenda setter (organized/constrained) â administers the religious courts and fatwa apparatus under state parameters
 *   - - traditionalist_ulama: Payer (organized/constrained) â comprehensive sharia vision truncated to family and penal domains
 *   - - reformist_intellectuals: Payer (moderate/constrained) â methods borrowed, critique policed
 *   - - women_subject_to_family_law: Payer (powerless/trapped) â bears the retained classical personal-status rules that the secular half does not reach
 *   - - criminal_defendants: Payer (powerless/trapped) â bears selective prosecution under retained penal provisions
 *   - - commercial_enterprises: Beneficiary (organized/mobile) â enjoys the secular commercial and administrative framework
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(quran_hadith_substrate__state_hybrid, 0.38).
domain_priors:suppression_score(quran_hadith_substrate__state_hybrid, 0.62).
domain_priors:theater_ratio(quran_hadith_substrate__state_hybrid, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(quran_hadith_substrate__state_hybrid, extractiveness, 0.38).
narrative_ontology:constraint_metric(quran_hadith_substrate__state_hybrid, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(quran_hadith_substrate__state_hybrid, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(quran_hadith_substrate__state_hybrid, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(quran_hadith_substrate__state_hybrid, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(quran_hadith_substrate__state_hybrid, tangled_rope).
narrative_ontology:human_readable(quran_hadith_substrate__state_hybrid, "State-Administered Sharia: Selective Codification under Sovereign Legitimation").
narrative_ontology:topic_domain(quran_hadith_substrate__state_hybrid, "legal/religious/political").

domain_priors:requires_active_enforcement(quran_hadith_substrate__state_hybrid).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(quran_hadith_substrate__state_hybrid, '1634896b-e4f5-4654-98ff-7535365c1da7').
narrative_ontology:cs_kernel_codification('1634896b-e4f5-4654-98ff-7535365c1da7', formalized).
narrative_ontology:cs_authority_grounding('1634896b-e4f5-4654-98ff-7535365c1da7', extraction).
narrative_ontology:cs_interpretation_layer_present('1634896b-e4f5-4654-98ff-7535365c1da7').
narrative_ontology:cs_reading_relation('1634896b-e4f5-4654-98ff-7535365c1da7', quran_hadith_substrate__traditionalist_taqlid, influences).
narrative_ontology:cs_reading_relation('1634896b-e4f5-4654-98ff-7535365c1da7', quran_hadith_substrate__reformist_ijtihad, coexists_with).
narrative_ontology:cs_axiom('1634896b-e4f5-4654-98ff-7535365c1da7', foundational, political_sovereignty_grounds_interpretive_authority).
narrative_ontology:cs_axiom_status(political_sovereignty_grounds_interpretive_authority, holdable).
narrative_ontology:cs_axiom_grounding('1634896b-e4f5-4654-98ff-7535365c1da7', political_sovereignty_grounds_interpretive_authority, conventional).
narrative_ontology:cs_axiom('1634896b-e4f5-4654-98ff-7535365c1da7', foundational, selective_codification_serves_public_order).
narrative_ontology:cs_axiom_status(selective_codification_serves_public_order, holdable).
narrative_ontology:cs_axiom_grounding('1634896b-e4f5-4654-98ff-7535365c1da7', selective_codification_serves_public_order, instrumental).
narrative_ontology:cs_axiom('1634896b-e4f5-4654-98ff-7535365c1da7', secondary, madhhab_binding_across_all_legal_domains).
narrative_ontology:cs_axiom_status(madhhab_binding_across_all_legal_domains, overridden).
narrative_ontology:cs_axiom_grounding('1634896b-e4f5-4654-98ff-7535365c1da7', madhhab_binding_across_all_legal_domains, conventional).
narrative_ontology:cs_reference_frame('1634896b-e4f5-4654-98ff-7535365c1da7', sovereign_state_as_authoritative_interpreter).
narrative_ontology:cs_drift_state('1634896b-e4f5-4654-98ff-7535365c1da7', contemporary_legitimacy_contestation, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('1634896b-e4f5-4654-98ff-7535365c1da7', '').
narrative_ontology:cs_kernel_id(quran_hadith_substrate__state_hybrid, quran_hadith_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(quran_hadith_substrate__state_hybrid, state_ruling_elite).
narrative_ontology:constraint_beneficiary(quran_hadith_substrate__state_hybrid, official_religious_bureaucracy).
narrative_ontology:constraint_beneficiary(quran_hadith_substrate__state_hybrid, commercial_enterprises).
narrative_ontology:constraint_victim(quran_hadith_substrate__state_hybrid, traditionalist_ulama).
narrative_ontology:constraint_victim(quran_hadith_substrate__state_hybrid, reformist_intellectuals).
narrative_ontology:constraint_victim(quran_hadith_substrate__state_hybrid, women_subject_to_family_law).
narrative_ontology:constraint_victim(quran_hadith_substrate__state_hybrid, criminal_defendants).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Controls the constitutional order, the legislative agenda, and appointments to religious institutions. Decides which legal domains are governed by codified classical rulings and which by secular or reformist statutes, calibrating each to what sustains public order and external economic relations. Derives legitimacy from a claim to represent the community's sovereignty while retaining discretion over the sharia's administrative reach. Because it administers the constraint, it can revise the balance at will; the constraint does not bind it the way it binds the governed.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__state_hybrid, state_ruling_elite, agenda_setter,
    institutional, generational, mobile, national).

% Staffs the state's religious ministries, fatwa councils, and sharia courts. Issues rulings within parameters set by the executive, controls credentials for preachers and judges, and mediates between the ruling elite and popular piety. Its authority depends on state recognition, so departing the apparatus means losing the platform, the salary, and the standing to speak as a religious authority.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__state_hybrid, official_religious_bureaucracy, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(quran_hadith_substrate__state_hybrid, official_religious_bureaucracy, agenda_setter).

% Carries the classical madhhab tradition and the claim that comprehensive sharia, not sovereign discretion, should govern law. Is consulted and honored in family and penal matters but excluded from commercial and administrative codification. Has no independent means of enacting its vision; its options are service in state institutions, quietist teaching, or opposition that risks detention.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__state_hybrid, traditionalist_ulama, payer,
    organized, generational, constrained, national).

% Argues for contextual rereading of the Quran and hadith in light of ethics, human rights, and public interest. Finds its methods selectively borrowed by the state for commercial and administrative law while its critique of family and penal codes is policed as destabilizing. Lives a double bind: used as a technical resource, watched as a political threat.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__state_hybrid, reformist_intellectuals, payer,
    moderate, biographical, constrained, national).

% Lives under codified classical personal-status rules governing marriage, divorce, custody, and inheritance that the state retains and administers through religious courts. The secularized domains of the same legal system do not reach these rules. Contesting them means navigating the same courts that apply them; migration or civil alternatives are rarely available, so exit is effectively closed.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__state_hybrid, women_subject_to_family_law, payer,
    powerless, biographical, trapped, local).

% Are tried under penal provisions retained from classical doctrine, sometimes alongside secular codes. The selectivity is visible in what gets prosecuted: offenses framed as threats to the state move through secular or emergency courts, while moral offenses move through classical provisions. Flight or pardon depends on the same sovereign discretion that selected the charge.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__state_hybrid, criminal_defendants, payer,
    powerless, immediate, trapped, national).

% Operates under the secular or reformist commercial and administrative codes: enforceable contracts, interest-based finance, and predictable courts. Gains legal certainty from the bifurcation while avoiding the doctrinal constraints applied to family and penal matters. Can move capital to other jurisdictions if the commercial framework changes.
narrative_ontology:constraint_stakeholder(quran_hadith_substrate__state_hybrid, commercial_enterprises, beneficiary,
    organized, biographical, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(quran_hadith_substrate__state_hybrid, state_ruling_elite).
narrative_ontology:fixing_cost_class(quran_hadith_substrate__state_hybrid, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one enforceable legal order and one court system for a polity that would otherwise be split among rival interpretive communities: commercial and administrative domains receive the predictability of secular codes, while family and penal domains receive the social acceptance that classical rulings still carry.
% TRANSFER_FUNCTION: Moves interpretive authority and the legitimacy of sharia fidelity from independent scholarly communities to state institutions; distributes legal certainty to commercial actors, unequal personal-status outcomes to women and criminal defendants, and political legitimacy to the ruling elite.
% ABSENT_VOICES: Women governed by codified classical family law and reformist critics of the penal code are absent from the codification process that binds them; traditionalists are absent from the commercial and administrative codification that proceeds without them. Each would contest a specific boundary that excludes them, not merely the arrangement as a whole.
% DISAPPEARANCE_RATIONALE: If the hybrid vanished overnight, courts, commerce, marriage, and inheritance would all need new governing frameworks at once: commercial actors would face either doctrinal finance constraints or a legitimacy vacuum, family disputes would revert to community adjudication or secular courts, and the ruling elite would lose the legitimacy claim that anchors its authority.
% FOUNDING_PROBLEM: Post-colonial states inherited fragmentary courts and mixed jurisdictions and needed a unified, administrable legal system that could command popular legitimacy while supporting modern commerce and administration.
% FOUNDING_PROBLEM_CORROBORATION: Comparative-law scholarship outside the benefiting parties documents the unification motive; traditionalist scholars attest that the sharia-governance problem was never actually solved; reformist lawyers and human-rights organizations attest that the original unification problem is solved in form while the retained classical provisions now serve the state's legitimation rather than public order. The state elite itself attests the problem is still live.
narrative_ontology:disappearance_verdict(quran_hadith_substrate__state_hybrid, world_rearranges).
narrative_ontology:founding_problem_status(quran_hadith_substrate__state_hybrid, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(quran_hadith_substrate__state_hybrid, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(quran_hadith_substrate__state_hybrid, 'none', 1).
narrative_ontology:epsilon_provenance(quran_hadith_substrate__state_hybrid, 0.38, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(quran_hadith_substrate__state_hybrid_tests).
:- end_tests(quran_hadith_substrate__state_hybrid_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.38) sits in the low-to-moderate band because the arrangement genuinely delivers a functioning legal order while transferring legitimacy and interpretive authority to the state and imposing retained classical provisions on the least powerful. Suppression (0.62) is higher than extractiveness because persistence of the hybrid depends on policing both flanks: traditionalists who reject the secular domains and reformists who reject the retained ones. Theater (0.45) reflects the substantial performative component in the claim to implement sharia, since the commercial code often departs from it while the rhetoric does not. Accessibility collapse (0.5) is moderate: alternative readings remain culturally available even where institutional alternatives are closed. Resistance (0.55) is authored from visible contestation by both flanks. All three tracked metrics are authored at all six time points on one shared grid, so temporal sampling never substitutes an end-state scalar for a missing value; the series shows Islamization pressure and political crisis raising suppression and theater through the middle of the interval, then partial liberalization, then retrenchment.
 *
 * PERSPECTIVAL GAP:
 *   From the ruling elite's seat the arrangement is coordination: it unifies a fragmented judiciary, prevents theocratic or sectarian capture, and keeps commerce legible. From the traditionalist seat it is an extraction of loyalty: the state takes sharia legitimacy while refusing the comprehensive program. From the reformist seat it is a double extraction: methods are borrowed without credit while critique is policed. From the family-law subject's seat the secularizing half of the system is simply unavailable, and the state appears as the administrator of rules she cannot contest. The engine computes these divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The ruling elite and commercial enterprises are declared beneficiaries with mobile exit, so the derivation should place them toward the beneficiary end (low d). The religious bureaucracy is a beneficiary too but institutionally dependent on the state, so its d should sit nearer the middle than the elite's. Traditionalist ulama and reformist intellectuals are declared victims with constrained exit, placing them toward the target end (high d); women and criminal defendants, declared victims with trapped exit, nearer the full-target end still. No directionality overrides are declared because the beneficiary/victim declarations plus exit options already carry these distinctions, and forcing a per-power-atom override would blur two seats that share an atom but not a structural position.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the unifying function that founded the arrangement still requires the selective retention of classical rules, or whether retention now serves elite legitimacy. The R5 interview records the founding problem as contested rather than dead: states attest the sharia-compliance problem is live, outside attestors say unification is solved and legitimation has replaced it. Under a tangled_rope claim the diagnostic is whether the coordination component remains real: the unified commercial and administrative order is real, and family adjudication serves a real social function, so this is not a pure snare; the asymmetry in which domains are secularized and which are retained, and for whom, is the extraction riding on that coordination. If corroborated evidence showed the retained provisions served no social function, the same structure would move toward piton with captured legitimacy theater; the contested status keeps it in tangled_rope with a snare-ward omega. For the elite that could fix it, fixing would cost the regime's legitimacy basis, hence the prohibitive cost class.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'This constraint is one reading of the quran_hadith_substrate kernel (state_hybrid). What would the sibling readings change structurally, and where is the disagreement located?',
    'Compare the three reading constraints: traditionalist_taqlid assigns binding authority to madhhab consensus, reformist_ijtihad assigns it to contextual ethical reading, and state_hybrid assigns it to political sovereignty. Resolution is conceptual: which party is taken to be the kernel''s legitimate interpreter.',
    'If the kernel is read as a fixed deposit of rulings, this reading is extractive deviation; if it is read as a mandate for the state to administer justice (siyasa shar''iyya), the same arrangement is a legitimate coordination structure and the cs_structure authority_grounding would shift from extraction toward practice.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'One reading of the quran_hadith_substrate kernel among three; disagreement located at the locus of interpretive authority.').

omega_variable(
    legitimacy_source_ambiguity,
    'Is the political-sovereignty grounding of legitimacy a genuine substitute for doctrinal fidelity, or a doctrinal cover under which the state claims sharia while deciding by sovereign discretion?',
    'Comparative study of court decisions and codification histories: measure whether state courts defer to classical doctrine when it constrains state interests, comparing cases involving state interests with cases that do not.',
    'If sovereignty is a cover, the theater ratio is higher and extraction from traditionalists greater; if genuine, the arrangement is a coherent hybrid with lower extraction and the claim of tangled_rope is better supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(legitimacy_source_ambiguity, empirical, 'Whether sovereignty is a real grounding or a doctrinal cover.').

omega_variable(
    suppression_variability_across_state_contexts,
    'How much does suppression vary across state contexts, and is a single authored value representative of the class?',
    'Cross-context comparison of the same structural arrangement (Gulf monarchies, Pakistan, Indonesia, Turkey, Nigeria, Iran) on press freedom, judicial independence, and detention of critics.',
    'If variance is extreme, this story is one sample of a wide distribution and per-seat classifications should be read as context-conditional; the epsilon bin 0.25-0.45 is an average, not a type.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(suppression_variability_across_state_contexts, empirical, 'Cross-state variation in suppression for the same hybrid structure.').

omega_variable(
    coordination_extraction_separability,
    'Is the coordination delivered (unified courts, commercial certainty, family adjudication) substantial enough to make this a tangled rope rather than a snare?',
    'Compare legal-certainty and access-to-justice outcomes under this arrangement against hypothetical alternatives (purely secular codes, purely traditionalist adjudication) in matched societies.',
    'If coordination is thin, extraction dominates and the classification tends toward snare; if substantial, tangled_rope holds. The answer changes the claimed type, not the authored metrics.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether the coordination component is structurally separable from the extraction.').

omega_variable(
    family_law_exit_closure,
    'Can women subject to codified classical family law exit or contest the governing framework, or is the exit effectively identity-locked?',
    'Analysis of forum options (constitutional courts, alternative dispute resolution, civil marriage, migration) and their actual uptake.',
    'If exit is effectively closed, that seat''s directionality sits nearer the full-target end and the extractive character of the retained domains is stronger; if contestation exists, the seat''s structural position changes.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(family_law_exit_closure, empirical, 'Whether the family-law seat has any real exit or contestation route.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(quran_hadith_substrate__state_hybrid, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(qura_tr_t0, quran_hadith_substrate__state_hybrid, theater_ratio, 0, 0.28).
narrative_ontology:measurement(qura_tr_t8, quran_hadith_substrate__state_hybrid, theater_ratio, 8, 0.33).
narrative_ontology:measurement(qura_tr_t16, quran_hadith_substrate__state_hybrid, theater_ratio, 16, 0.37).
narrative_ontology:measurement(qura_tr_t24, quran_hadith_substrate__state_hybrid, theater_ratio, 24, 0.43).
narrative_ontology:measurement(qura_tr_t32, quran_hadith_substrate__state_hybrid, theater_ratio, 32, 0.41).
narrative_ontology:measurement(qura_tr_t40, quran_hadith_substrate__state_hybrid, theater_ratio, 40, 0.45).

% Extraction over time
narrative_ontology:measurement(qura_be_t0, quran_hadith_substrate__state_hybrid, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(qura_be_t8, quran_hadith_substrate__state_hybrid, base_extractiveness, 8, 0.32).
narrative_ontology:measurement(qura_be_t16, quran_hadith_substrate__state_hybrid, base_extractiveness, 16, 0.36).
narrative_ontology:measurement(qura_be_t24, quran_hadith_substrate__state_hybrid, base_extractiveness, 24, 0.4).
narrative_ontology:measurement(qura_be_t32, quran_hadith_substrate__state_hybrid, base_extractiveness, 32, 0.35).
narrative_ontology:measurement(qura_be_t40, quran_hadith_substrate__state_hybrid, base_extractiveness, 40, 0.38).

% Suppression requirement over time
narrative_ontology:measurement(qura_su_t0, quran_hadith_substrate__state_hybrid, suppression_requirement, 0, 0.48).
narrative_ontology:measurement(qura_su_t8, quran_hadith_substrate__state_hybrid, suppression_requirement, 8, 0.55).
narrative_ontology:measurement(qura_su_t16, quran_hadith_substrate__state_hybrid, suppression_requirement, 16, 0.61).
narrative_ontology:measurement(qura_su_t24, quran_hadith_substrate__state_hybrid, suppression_requirement, 24, 0.7).
narrative_ontology:measurement(qura_su_t32, quran_hadith_substrate__state_hybrid, suppression_requirement, 32, 0.56).
narrative_ontology:measurement(qura_su_t40, quran_hadith_substrate__state_hybrid, suppression_requirement, 40, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(quran_hadith_substrate__state_hybrid, enforcement_mechanism).
narrative_ontology:affects_constraint(quran_hadith_substrate__state_hybrid, quran_hadith_substrate__traditionalist_taqlid).
narrative_ontology:affects_constraint(quran_hadith_substrate__state_hybrid, quran_hadith_substrate__reformist_ijtihad).

% DUAL FORMULATION NOTE:
% Constraint family decomposed per the epsilon-invariance principle: one kernel (quran_hadith_substrate), three readings, three constraints. The state_hybrid reading has a different epsilon, beneficiary set, and victim set than either sibling, so it is modeled separately rather than as one story with an interpretive parameter. The state reading influences the traditionalist reading by subordinating its institutional domain, and coexists competitively with the reformist reading in the same interpretive field.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

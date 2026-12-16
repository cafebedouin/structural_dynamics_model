% ============================================================================
% CONSTRAINT STORY: usul_al_fiqh_method__hanafi_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_usul_al_fiqh_method__hanafi_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: usul_al_fiqh_method__hanafi_reading
 *   human_readable: Hanafi Usul: Expansive Qiyas, Ra'y, and Istihsan
 *   domain: religious/legal
 *
 * SUMMARY:
 *   The Hanafi reading of usul al-fiqh treats the Qur'an and authenticated
 *   reports as primary sources but denies that they exhaust the law. Where
 *   the texts are silent, qiyas applies expansively; where analogy reaches
 *   its limit or yields an unjust result, ra'y and istihsan supply the
 *   ruling, istihsan justified by the public interest the law is taken to
 *   serve. This is not mere theory: from the Kufan circle of Abu Hanifa
 *   through Ottoman appointment of Hanafi qadis and the Mecelle codification,
 *   it has been an operative, enforced method of legal administration. It
 *   genuinely coordinates: it lets a dispersed judiciary converge on outcomes
 *   for novel cases and gives the state a jurisprudence adjustable to
 *   circumstance. It also extracts: interpretive authority and its endowments
 *   accrue to the jurist class, rival schools and traditionists are kept from
 *   the bench, and litigants are governed by a discretion exercised in their
 *   name. The story is claimed as tangled_rope and authored with metrics
 *   describing the arrangement's actual operation; the claim and the metrics
 *   are independent facts and are not reconciled to each other.
 *
 * KEY AGENTS:
 *   - hanafi_jurist_class: agenda setter and beneficiary (institutional/constrained) â derives, administers, and reproduces the method; holds its endowments and offices
 *   - ruling_dynasty_courts: beneficiary-administrator (institutional/mobile) â appoints qadis, funds madrasas, and gains a jurisprudence adjustable to state need
 *   - ordinary_litigants: target and incidental beneficiary (powerless/constrained) â receive settled cases but bear discretion, fees, and delay
 *   - ahl_al_hadith_textualists: target (organized/constrained) â bear exclusion from office and the displacement of their textualist program
 *   - rival_school_jurists: excluded (organized/constrained) â shut out of the highest offices while their scholarship remains live
 *   - usul_al_fiqh_historians: analytical observer (analytical/analytical) â reconstruct the method's formation without collecting or paying
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(usul_al_fiqh_method__hanafi_reading, 0.58).
domain_priors:suppression_score(usul_al_fiqh_method__hanafi_reading, 0.6).
domain_priors:theater_ratio(usul_al_fiqh_method__hanafi_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(usul_al_fiqh_method__hanafi_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(usul_al_fiqh_method__hanafi_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(usul_al_fiqh_method__hanafi_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(usul_al_fiqh_method__hanafi_reading, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(usul_al_fiqh_method__hanafi_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(usul_al_fiqh_method__hanafi_reading, tangled_rope).
narrative_ontology:human_readable(usul_al_fiqh_method__hanafi_reading, "Hanafi Usul: Expansive Qiyas, Ra'y, and Istihsan").
narrative_ontology:topic_domain(usul_al_fiqh_method__hanafi_reading, "religious/legal").

domain_priors:requires_active_enforcement(usul_al_fiqh_method__hanafi_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(usul_al_fiqh_method__hanafi_reading, 'db337ccd-1d6d-424d-9967-97ea7654505b').
narrative_ontology:cs_kernel_codification('db337ccd-1d6d-424d-9967-97ea7654505b', formalized).
narrative_ontology:cs_authority_grounding('db337ccd-1d6d-424d-9967-97ea7654505b', lineage).
narrative_ontology:cs_interpretation_layer_present('db337ccd-1d6d-424d-9967-97ea7654505b').
narrative_ontology:cs_reading_relation('db337ccd-1d6d-424d-9967-97ea7654505b', usul_al_fiqh_method__shafii_reading, coexists_with).
narrative_ontology:cs_reading_relation('db337ccd-1d6d-424d-9967-97ea7654505b', usul_al_fiqh_method__maliki_reading, coexists_with).
narrative_ontology:cs_reading_relation('db337ccd-1d6d-424d-9967-97ea7654505b', usul_al_fiqh_method__hanbali_reading, influences).
narrative_ontology:cs_axiom('db337ccd-1d6d-424d-9967-97ea7654505b', foundational, reason_supplements_text_where_revelation_is_silent).
narrative_ontology:cs_axiom_status(reason_supplements_text_where_revelation_is_silent, holdable).
narrative_ontology:cs_axiom_grounding('db337ccd-1d6d-424d-9967-97ea7654505b', reason_supplements_text_where_revelation_is_silent, instrumental).
narrative_ontology:cs_axiom('db337ccd-1d6d-424d-9967-97ea7654505b', foundational, public_interest_permits_departure_from_strict_analogy).
narrative_ontology:cs_axiom_status(public_interest_permits_departure_from_strict_analogy, holdable).
narrative_ontology:cs_axiom_grounding('db337ccd-1d6d-424d-9967-97ea7654505b', public_interest_permits_departure_from_strict_analogy, instrumental).
narrative_ontology:cs_axiom('db337ccd-1d6d-424d-9967-97ea7654505b', secondary, istihsan_as_unconstrained_juristic_preference).
narrative_ontology:cs_axiom_status(istihsan_as_unconstrained_juristic_preference, overridden).
narrative_ontology:cs_axiom_grounding('db337ccd-1d6d-424d-9967-97ea7654505b', istihsan_as_unconstrained_juristic_preference, conventional).
narrative_ontology:cs_reference_frame('db337ccd-1d6d-424d-9967-97ea7654505b', jurist_centered_rationalist_usul).
narrative_ontology:cs_drift_state('db337ccd-1d6d-424d-9967-97ea7654505b', contemporary_codification_era, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('db337ccd-1d6d-424d-9967-97ea7654505b', '').
narrative_ontology:cs_kernel_id(usul_al_fiqh_method__hanafi_reading, usul_al_fiqh_method).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(usul_al_fiqh_method__hanafi_reading, hanafi_jurist_class).
narrative_ontology:constraint_beneficiary(usul_al_fiqh_method__hanafi_reading, ruling_dynasty_courts).
narrative_ontology:constraint_victim(usul_al_fiqh_method__hanafi_reading, ahl_al_hadith_textualists).
narrative_ontology:constraint_victim(usul_al_fiqh_method__hanafi_reading, ordinary_litigants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(usul_al_fiqh_method__hanafi_reading, ordinary_litigants).
narrative_ontology:constraint_vindicates(usul_al_fiqh_method__hanafi_reading, juristic_reason_as_independent_legal_source).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Trained in the madrasa through a chain of ijaza, they derive rulings from the Qur'an and hadith, extend the texts by analogy where they are silent, and depart from strict analogy by istihsan where the public interest requires it. They staff the qadi courts and mufti offices, hold the endowments that fund the schools, and reproduce the method in the next generation of students. Leaving the school means leaving the career, the endowment income, and the professional identity formed by the method itself; they bear the cost of maintaining a discipline that also carries their authority.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__hanafi_reading, hanafi_jurist_class, agenda_setter,
    institutional, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(usul_al_fiqh_method__hanafi_reading, hanafi_jurist_class, beneficiary).

% Appoints qadis, funds madrasas, and leans on the jurists for legitimacy. The Hanafi method's istihsan and its expansive ra'y let the court justify administrative measures that strict analogies would resist, and the court can and does patronize other schools when convenient. It collects the political dividend of a legal order that adapts to state need without appearing to legislate.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__hanafi_reading, ruling_dynasty_courts, beneficiary,
    institutional, generational, mobile, continental).
narrative_ontology:stakeholder_secondary_role(usul_al_fiqh_method__hanafi_reading, ruling_dynasty_courts, agenda_setter).

% Bring disputes over marriage, inheritance, contracts, and injury before the qadi and receive a resolved case. They do not participate in the usul debates that determine the outcome; they bear the uncertainty of jurist discretion, the fees and delays of the court, and rulings justified on their behalf by a public-interest calculus they did not author. Their only exit is another school's judge where one sits, or no resolution at all.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__hanafi_reading, ordinary_litigants, payer,
    powerless, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(usul_al_fiqh_method__hanafi_reading, ordinary_litigants, beneficiary).

% Insist that the Qur'an and authenticated hadith restrict legal reasoning, that qiyas be minimized where a report exists, and that ra'y and istihsan be rejected. They maintain their own circles and transmission networks but are shut out of the judicial offices and endowments the Hanafi method commands; their claim to limit innovation is displaced by the expansive method, and they carry the material and reputational cost of standing outside the official school.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__hanafi_reading, ahl_al_hadith_textualists, payer,
    organized, generational, constrained, continental).

% Practice the Shafi'i, Maliki, or Hanbali methods in their own madrasas and mosques. In Hanafi-administered jurisdictions they are rarely appointed to the highest judicial posts; they would contest the official school's monopoly on the bench and on imperial legal opinion, but the appointment structure keeps their readings out of the official conversation even while their scholarship remains live.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__hanafi_reading, rival_school_jurists, excluded,
    organized, generational, constrained, continental).

% Reconstruct the formation of the Hanafi method from manuscript evidence, legal-historical analysis, and comparison across the schools. They neither collect the authority rents nor bear the litigation costs; they can date the shift from Abu Hanifa's circle to the systematized usul and test whether the public-interest justification tracks the jurists' interests.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__hanafi_reading, usul_al_fiqh_historians, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(usul_al_fiqh_method__hanafi_reading, hanafi_jurist_class).
narrative_ontology:fixing_cost_class(usul_al_fiqh_method__hanafi_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a transmissible method for deciding novel cases when the Qur'an and hadith are silent: it lets a dispersed judiciary reach convergent, publicly defensible results, lets merchants and families plan around predictable rules, and gives the state a jurisprudence adjustable to changed circumstance without declaring new revelation.
% TRANSFER_FUNCTION: Moves interpretive authority and its material perquisites (qadi fees, madrasa endowments, waqf control, imperial opinion) from text-transmitters and rival schools to the Hanafi jurist class; in exchange it moves settled judgments to litigants and administrable legitimacy to the court.
% ABSENT_VOICES: Traditionist jurists and rival-school jurists would contest the expansiveness of ra'y and the istihsan departure if the official conversation admitted them; they are kept outside the bench and the imperial opinion. Lay litigants, on whose behalf istihsan is invoked, have no voice in usul at all. Lay subjects whose testimony the classical rules weight unequally, women among them, are absent from the derivation of those rules.
% DISAPPEARANCE_RATIONALE: If the Hanafi method vanished overnight, qadi rulings on contracts, marriage, and inheritance in the Ottoman lands would fall back to other schools' analogies or to state discretion; the endowments funding madrasas would lose their justification; the court would lose the istihsan device that lets it justify administrative measures as law; and litigants would face a different distribution of outcomes. The world of the legal schools would reorganize around the remaining readings.
% FOUNDING_PROBLEM: Seventh- and eighth-century Kufa faced a body of texts finite in extent and a society with novel contracts, a monetary economy, and imperial administration: how to decide cases not covered by revelation without dissolving into arbitrary opinion, and how to keep reasoning disciplined, transmissible, and publicly defensible.
% FOUNDING_PROBLEM_CORROBORATION: Rival-school and traditionist jurists attest that the problem of novel cases is real while disputing the method (al-Shafi'i's Risala is addressed to ra'y directly); modern legal historians (Schacht, Hallaq) reconstruct the formative debate from outside the Hanafi jurist class. No corroboration from lay litigants, who leave no usul treatises and whose interests are asserted on their behalf.
narrative_ontology:disappearance_verdict(usul_al_fiqh_method__hanafi_reading, world_rearranges).
narrative_ontology:founding_problem_status(usul_al_fiqh_method__hanafi_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(usul_al_fiqh_method__hanafi_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(usul_al_fiqh_method__hanafi_reading, 'none', 1).
narrative_ontology:epsilon_provenance(usul_al_fiqh_method__hanafi_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(usul_al_fiqh_method__hanafi_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(usul_al_fiqh_method__hanafi_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(usul_al_fiqh_method__hanafi_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.58 at 1800) is moderate: the method governs nearly every legal relation in the Hanafi lands, but its product (settled cases) is broadly consumed and the surplus accruing to the jurists is authority and endowment rather than a tithed transaction. Suppression (0.60) sits above it because persistence depends on appointment structures that keep rival readings off the bench and on a madrasa curriculum that reproduces one method. Theater (0.35) is moderate: the public-interest rhetoric of istihsan sometimes constrains the jurists and sometimes justifies a conclusion already chosen, and the ratio rises as the school's apparatus becomes self-justifying. Accessibility collapse (0.48) is middling: alternative schools and legal orders existed, but within an Ottoman jurisdiction exit from the qadi's court was practically unavailable. Resistance (0.60) reflects the sustained traditionist and rival-school critique, from al-Shafi'i's Risala to Ibn Taymiyya's attacks on istihsan and ra'y. The temporal series run on one shared grid (767, 900, 1050, 1200, 1450, 1800) so no metric is sampled on a different time base than another.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the arrangement is a hard-won discipline: a method that rescues the law from arbitrariness and answers new questions without new revelation. From the payer seats the same structure is a discretion exercised on their behalf: the litigant sees a judge who may depart from the plain analogy by a public-interest argument the litigant cannot inspect, and the traditionist sees a method that has displaced the textual constraint he holds to be the law's safeguard. The engine computes these per-seat differences from power and exit; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The Hanafi jurist class is the structural beneficiary: it holds the interpretive monopoly and the material perquisites (madrasa endowments, qadi fees), and its exit is constrained by its own formation. The ruling court is a beneficiary-administrator: it gains a legitimating, adjustable jurisprudence and can patronize other schools when convenient. Ordinary litigants are listed as victims because they bear the discretion's uncertainty and the court's costs without voice, but they are also beneficiaries of the resolution they receive, so their directionality should sit nearer the middle than a pure target's. The traditionists are the clearest targets: they bear exclusion from office and the displacement of their textualist program. Rival-school jurists are excluded rather than extracted from: their readings survive in their own institutions but are shut out of the official conversation. The institutional override sets d to 0.30 because derivation from beneficiary status alone would place both institutional seats at full-beneficiary (near 0.15), understating how far the jurists are bound by the discipline they administer and how far the court depends on juristic legitimacy; the override applies to both seats jointly, which is the coarseness of the power-atom granularity.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the method's coordination function has outlived its need. The founding problem (novel cases without text) is still live, so the honest verdict is not mandatrophy: this is not a zombie arrangement. The tangled_rope classification matters: calling it rope would accept the jurists' own account that ra'y expansion is purely service, and calling it snare would deny that it genuinely resolves cases and adapts the law. Tangled rope records both a real coordination function and an asymmetric capture of its authority. The R5 mismatch check reads founding_problem_status = live against disappearance_verdict = world_rearranges, which is coherent and not a capture flag.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement with the sibling readings sit structurally: the source hierarchy, the competence of the jurist, or the scope of public-interest reasoning?',
    'Compare the four readings'' axiom sets: if they differ only in the weight given to text versus reason, the contested element is the source hierarchy; if they differ on who may reason, it is juristic competence.',
    'If the disagreement is the source hierarchy, a sibling reading inverts the beneficiary set toward the traditionist class and lowers this reading''s epsilon from the jurist seat while raising it for lay litigants; if it is competence, the jurist class remains the beneficiary under every reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Records that this constraint is one reading (hanafi_reading) of kernel usul_al_fiqh_method and where sibling readings would diverge structurally.').

omega_variable(
    attributed_vs_systematized_doctrine,
    'Does the expansive ra''y recorded here describe Abu Hanifa''s own practice or the later systematized Hanafi usul of al-Sarakhsi and al-Bazdawi?',
    'Compare the earliest transmitted Hanafi texts (al-Shaybani, Abu Yusuf) against the fifth-century usul compendia for the treatment of istihsan and qiyas.',
    'If the expansive method is a later systematization, the extraction attributable to the founder is lower and the jurist class''s authority rent is more clearly a post-formative construction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(attributed_vs_systematized_doctrine, empirical, 'Whether the reading describes founding practice or its later codification.').

omega_variable(
    istihsan_discretion_boundary,
    'Is istihsan a disciplined public-interest mechanism or an open channel for jurist preference?',
    'Audit recorded istihsan departures for an articulated maslaha justification and compare outcomes with cases where strict analogy was retained.',
    'If istihsan is largely disciplined, the extractiveness measure overstates the jurist class''s discretionary rent; if it is preference, the tangled-rope classification collapses toward snare.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(istihsan_discretion_boundary, conceptual, 'Whether public-interest departure is a genuine coordination device or a discretion wrapper.').

omega_variable(
    beneficiary_class_identity,
    'Is the primary beneficiary of the method the jurist class or the lay litigants and state whose disputes it resolves?',
    'Compare the distribution of material perquisites (madrasa endowments, qadi fees, waqf control) against the distribution of settled cases.',
    'If the jurists capture the material surplus, the extraction side dominates; if the surplus is broadly consumed in dispute resolution, the classification shifts toward rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_class_identity, empirical, 'Whether authority or service is the dominant function.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(usul_al_fiqh_method__hanafi_reading, 750, 1800).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(usul_tr_t767, usul_al_fiqh_method__hanafi_reading, theater_ratio, 767, 0.15).
narrative_ontology:measurement(usul_tr_t900, usul_al_fiqh_method__hanafi_reading, theater_ratio, 900, 0.2).
narrative_ontology:measurement(usul_tr_t1050, usul_al_fiqh_method__hanafi_reading, theater_ratio, 1050, 0.25).
narrative_ontology:measurement(usul_tr_t1200, usul_al_fiqh_method__hanafi_reading, theater_ratio, 1200, 0.29).
narrative_ontology:measurement(usul_tr_t1450, usul_al_fiqh_method__hanafi_reading, theater_ratio, 1450, 0.33).
narrative_ontology:measurement(usul_tr_t1800, usul_al_fiqh_method__hanafi_reading, theater_ratio, 1800, 0.35).

% Extraction over time
narrative_ontology:measurement(usul_be_t767, usul_al_fiqh_method__hanafi_reading, base_extractiveness, 767, 0.4).
narrative_ontology:measurement(usul_be_t900, usul_al_fiqh_method__hanafi_reading, base_extractiveness, 900, 0.46).
narrative_ontology:measurement(usul_be_t1050, usul_al_fiqh_method__hanafi_reading, base_extractiveness, 1050, 0.51).
narrative_ontology:measurement(usul_be_t1200, usul_al_fiqh_method__hanafi_reading, base_extractiveness, 1200, 0.54).
narrative_ontology:measurement(usul_be_t1450, usul_al_fiqh_method__hanafi_reading, base_extractiveness, 1450, 0.57).
narrative_ontology:measurement(usul_be_t1800, usul_al_fiqh_method__hanafi_reading, base_extractiveness, 1800, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(usul_su_t767, usul_al_fiqh_method__hanafi_reading, suppression_requirement, 767, 0.38).
narrative_ontology:measurement(usul_su_t900, usul_al_fiqh_method__hanafi_reading, suppression_requirement, 900, 0.45).
narrative_ontology:measurement(usul_su_t1050, usul_al_fiqh_method__hanafi_reading, suppression_requirement, 1050, 0.52).
narrative_ontology:measurement(usul_su_t1200, usul_al_fiqh_method__hanafi_reading, suppression_requirement, 1200, 0.56).
narrative_ontology:measurement(usul_su_t1450, usul_al_fiqh_method__hanafi_reading, suppression_requirement, 1450, 0.59).
narrative_ontology:measurement(usul_su_t1800, usul_al_fiqh_method__hanafi_reading, suppression_requirement, 1800, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(usul_al_fiqh_method__hanafi_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(usul_al_fiqh_method__hanafi_reading, shafii_reading).
narrative_ontology:affects_constraint(usul_al_fiqh_method__hanafi_reading, maliki_reading).
narrative_ontology:affects_constraint(usul_al_fiqh_method__hanafi_reading, hanbali_reading).

% DUAL FORMULATION NOTE:
% usul_al_fiqh_method decomposes into four readings of one kernel. They share the referent (the standing arrangement of legal derivation under contest) but differ in the source hierarchy: this reading places jurist reasoning closest to the texts, the shafii reading gates qiyas on authentication, the maliki reading admits Medinan practice and unrestricted maslaha, and the hanbali reading maximizes textual restriction. Each is a separate epsilon; none averages into the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(usul_al_fiqh_method__hanafi_reading, institutional, 0.3).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

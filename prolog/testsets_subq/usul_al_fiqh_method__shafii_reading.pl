% ============================================================================
% CONSTRAINT STORY: usul_al_fiqh_method__shafii_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_usul_al_fiqh_method__shafii_reading, []).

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
 *   constraint_id: usul_al_fiqh_method__shafii_reading
 *   human_readable: Usul al-Fiqh Source Hierarchy (Shafi'i Reading)
 *   domain: religious/legal
 *
 * SUMMARY:
 *   A meta-discipline that ranks the sources of law, stated most sharply in
 *   al-Shafi'i's Risala (c. 820): a ruling may rest on the Quran, on an
 *   authenticated report of the Prophet's Sunna, on the consensus of the
 *   Companions, or on analogy (qiyas) only where authenticated hadith is
 *   absent. The constraint is the method rather than any single ruling: it
 *   governs what counts as a source, who may certify one, and how a jurist's
 *   argument is evaluated. It is one reading of the usul_al_fiqh_method
 *   kernel; the Hanafi, Maliki, and Hanbali readings admit different sources
 *   and rank them differently, and this story is only the Shafi'i reading.
 *   The method addressed a real problem, fragmented and unverifiable legal
 *   reasoning, and simultaneously transferred legal authority from jurists
 *   who reasoned by opinion to the specialists who authenticated
 *   transmission.
 *
 * KEY AGENTS:
 *   - shafii_legal_theorists: agenda setters (organized power, identity-locked exit) - administer the hierarchy and hold its credentials
 *   - hadith_transmission_specialists: primary beneficiaries (organized power, mobile exit) - certify reports; the transfer accrues to their gatekeeping authority
 *   - ahl_al_ray_jurists: payers (organized power, constrained exit) - Hanafi-leaning rationalists whose tools are deauthorized
 *   - mutazilite_rationalists: payers (powerful, constrained exit) - reason-first theologians whose procedure loses the name of derivation
 *   - qadi_courts: beneficiaries (moderate power, constrained exit) - apply the hierarchy to disputes and gain a defensible form
 *   - lay_litigants: excluded (powerless, trapped exit) - receive rulings and cannot contest the method
 *   - comparative_legal_historian: analytical observer (analytical power, analytical exit)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(usul_al_fiqh_method__shafii_reading, 0.6).
domain_priors:suppression_score(usul_al_fiqh_method__shafii_reading, 0.5).
domain_priors:theater_ratio(usul_al_fiqh_method__shafii_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(usul_al_fiqh_method__shafii_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(usul_al_fiqh_method__shafii_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(usul_al_fiqh_method__shafii_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(usul_al_fiqh_method__shafii_reading, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(usul_al_fiqh_method__shafii_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(usul_al_fiqh_method__shafii_reading, tangled_rope).
narrative_ontology:human_readable(usul_al_fiqh_method__shafii_reading, "Usul al-Fiqh Source Hierarchy (Shafi'i Reading)").
narrative_ontology:topic_domain(usul_al_fiqh_method__shafii_reading, "religious/legal").

domain_priors:requires_active_enforcement(usul_al_fiqh_method__shafii_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(usul_al_fiqh_method__shafii_reading, '87f5496b-bcbe-4aa1-b969-82722336306d').
narrative_ontology:cs_kernel_codification('87f5496b-bcbe-4aa1-b969-82722336306d', formalized).
narrative_ontology:cs_authority_grounding('87f5496b-bcbe-4aa1-b969-82722336306d', lineage).
narrative_ontology:cs_interpretation_layer_present('87f5496b-bcbe-4aa1-b969-82722336306d').
narrative_ontology:cs_reading_relation('87f5496b-bcbe-4aa1-b969-82722336306d', usul_al_fiqh_method__hanafi_reading, influences).
narrative_ontology:cs_reading_relation('87f5496b-bcbe-4aa1-b969-82722336306d', usul_al_fiqh_method__maliki_reading, coexists_with).
narrative_ontology:cs_reading_relation('87f5496b-bcbe-4aa1-b969-82722336306d', usul_al_fiqh_method__hanbali_reading, influences).
narrative_ontology:cs_axiom('87f5496b-bcbe-4aa1-b969-82722336306d', foundational, qiyas_only_absent_authenticated_text).
narrative_ontology:cs_axiom_status(qiyas_only_absent_authenticated_text, holdable).
narrative_ontology:cs_axiom_grounding('87f5496b-bcbe-4aa1-b969-82722336306d', qiyas_only_absent_authenticated_text, instrumental).
narrative_ontology:cs_axiom('87f5496b-bcbe-4aa1-b969-82722336306d', foundational, ijma_limited_to_companion_witnesses).
narrative_ontology:cs_axiom_status(ijma_limited_to_companion_witnesses, holdable).
narrative_ontology:cs_axiom_grounding('87f5496b-bcbe-4aa1-b969-82722336306d', ijma_limited_to_companion_witnesses, theological).
narrative_ontology:cs_axiom('87f5496b-bcbe-4aa1-b969-82722336306d', secondary, isnad_authentication_governs_legal_authority).
narrative_ontology:cs_axiom_status(isnad_authentication_governs_legal_authority, holdable).
narrative_ontology:cs_axiom_grounding('87f5496b-bcbe-4aa1-b969-82722336306d', isnad_authentication_governs_legal_authority, empirically_contingent).
narrative_ontology:cs_reference_frame('87f5496b-bcbe-4aa1-b969-82722336306d', isnad_authenticated_source_hierarchy).
narrative_ontology:cs_drift_state('87f5496b-bcbe-4aa1-b969-82722336306d', contemporary_pluralist_setting, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('87f5496b-bcbe-4aa1-b969-82722336306d', '').
narrative_ontology:cs_kernel_id(usul_al_fiqh_method__shafii_reading, usul_al_fiqh_method).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(usul_al_fiqh_method__shafii_reading, hadith_transmission_specialists).
narrative_ontology:constraint_beneficiary(usul_al_fiqh_method__shafii_reading, shafii_legal_theorists).
narrative_ontology:constraint_beneficiary(usul_al_fiqh_method__shafii_reading, qadi_courts).
narrative_ontology:constraint_victim(usul_al_fiqh_method__shafii_reading, ahl_al_ray_jurists).
narrative_ontology:constraint_victim(usul_al_fiqh_method__shafii_reading, mutazilite_rationalists).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Master the meta-discipline that ranks the sources and disciplines argument. They author the manuals, train the judges, and hold the credentials that make a ruling arguable at all. Their standing is fused with the method's correctness: to abandon the hierarchy is not a career move but a dissolution of the professional self, so exit is nearly unthinkable from inside.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__shafii_reading, shafii_legal_theorists, agenda_setter,
    organized, generational, identity_locked, continental).

% Travel to collect chains of transmission, assess the character and memory of each link, and certify which reports may ground a ruling. Under the hierarchy their certification becomes a precondition for legal argument, so their prestige and patronage grow with every question that turns on authentication. Their credentials travel between schools and cities, which makes their position portable.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__shafii_reading, hadith_transmission_specialists, beneficiary,
    organized, biographical, mobile, continental).

% Reason to a ruling from considered opinion, local practice, and juristic preference where texts are silent, as the Hanafi-leaning tradition does. Under the hierarchy their arguments must be re-justified as text-grounded or as strict analogy, and their distinctive tools are named as legislating by desire. They can keep their posts by rearguing in the new vocabulary, but the vocabulary's authority is not theirs.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__shafii_reading, ahl_al_ray_jurists, payer,
    organized, biographical, constrained, continental).

% Hold that reason can establish obligations independently of transmitted reports, and that the Quran alone suffices where traditions conflict. They have court access and theological weight, but the method's insistence on authenticated report as the gate to legal knowledge denies their procedure the name of derivation. They may keep their theological seats while losing legal authority.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__shafii_reading, mutazilite_rationalists, payer,
    powerful, generational, constrained, national).

% Apply the law to concrete disputes. The hierarchy gives their judgments a defensible form that survives review, and lets them point to a method rather than to personal preference when a powerful litigant objects. They do not set the method and must conform to it; appointment runs through patrons who expect the school's form to be respected.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__shafii_reading, qadi_courts, beneficiary,
    moderate, biographical, constrained, regional).

% Bring disputes to the courts and receive rulings generated by a method they did not author and cannot contest except through a jurist. They bear the outcome whatever the hierarchy decides, and they are absent from the usul literature's conversation about what counts as a source.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__shafii_reading, lay_litigants, excluded,
    powerless, immediate, trapped, local).

% Compares the Shafi'i settlement with Roman, Jewish, and later European legal method, and with the other Islamic schools. Takes no share of the transfer; reads the surviving texts to reconstruct which claims were load-bearing and which were ceremonial.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__shafii_reading, comparative_legal_historian, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(usul_al_fiqh_method__shafii_reading, hadith_transmission_specialists).
narrative_ontology:fixing_cost_class(usul_al_fiqh_method__shafii_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, transmissible hierarchy for resolving conflicts among legal sources so that jurists can reach defensible and predictable rulings, and so that unreliable transmissions can be criticized by a public criterion rather than by taste.
% TRANSFER_FUNCTION: Moves legal authority from jurists who reason by opinion, juristic preference, and regional practice to those who control authenticated textual transmission and the method's credentials; also moves the labor of justification from the judge's discretion to the transmission critic's authentication.
% ABSENT_VOICES: Lay litigants, who are bound by the hierarchy but have no seat in its conversation; the Hanafi and Mu'tazilite opponents of the formative period, who appear in later usul only as refuted positions; and the practice-based communities whose local authority the Companion-only consensus rule pushes out of the source list.
% DISAPPEARANCE_RATIONALE: If the source hierarchy vanished overnight, Sunni legal reasoning would lose its shared grammar: the schools would have no common terms for evaluating a claim, judges would fall back on local custom or the ruler's decree, and the transmission sciences would lose their legal function. The four schools would re-sort around different authorities and the qadi's judgment would become far more discretionary.
% FOUNDING_PROBLEM: In the formative second century, legal opinion was fragmented: jurists reasoned from local practice, unverified traditions, and personal preference, conflicting rulings had no shared court of appeal, and weak or fabricated reports circulated without systematic criticism.
% FOUNDING_PROBLEM_CORROBORATION: The Shafi'i school attests that the problem of deriving law from revelation without arbitrariness is permanent and still live. Outside the beneficiary set, legal historians attest that the systematization solved a real coherence problem while also creating a durable scholarly-class interest, and intra-tradition critics (Ibn Taymiyya and later Salafi reformers) attest that the problem is real but that the specific kalam-inflected solution serves the class rather than the problem. No corroboration of the strong claim that the hierarchy is the only possible solution exists outside the schools that administer it.
narrative_ontology:disappearance_verdict(usul_al_fiqh_method__shafii_reading, world_rearranges).
narrative_ontology:founding_problem_status(usul_al_fiqh_method__shafii_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(usul_al_fiqh_method__shafii_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(usul_al_fiqh_method__shafii_reading, 'none', 1).
narrative_ontology:epsilon_provenance(usul_al_fiqh_method__shafii_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(usul_al_fiqh_method__shafii_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(usul_al_fiqh_method__shafii_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(usul_al_fiqh_method__shafii_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type is tangled_rope: the hierarchy is a genuine coordination achievement (a shared grammar for source conflict, a public criterion for criticizing transmissions, a transmissible form of argument) and also an instrument of asymmetric transfer (authority moves from ra'y to authentication). Extractiveness 0.60: the method binds every argument in the Sunni legal field to its form, and a large share of a jurist's labor goes to authentication and conformity, though the rulings produced are not rents in the way a commission is. Suppression 0.50: no physical coercion, but a real disciplinary apparatus (appointment, the label of innovation, the requirement of a credentialed chain) that narrows what counts as an argument. Theater 0.30: the transmission sciences do real work, while some hierarchy claims are ceremonial, since the Companion-only consensus is honored in name while later consensus operates, and the qiyas-only-absent-hadith rule is observed in form while analogy fills the interstices. Accessibility collapse 0.58: once the method is understood, alternatives inside the Sunni field are hard to sustain, but outside it (Shi'i usul, Hanbali textualism, secular law) they persist. Resistance 0.55: the Hanafi, Maliki, and Hanbali readings resisted and were absorbed rather than defeated. The measurement grid runs on one shared time axis of twelve centuries from the Risala's composition, so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the shafii_legal_theorists' seat the same structure reads as discipline: a rule that makes legal argument checkable and protects the law from a judge's arbitrary opinion. From the ahl_al_ray_jurists' seat it reads as a credentialing gate: their reasoning is not refuted but renamed, and the authority to name it belongs to a competing class. From the hadith specialists' seat it is an opening: every legal question becomes a transmission question. From the qadi's seat it is cover and constraint at once. From the lay litigant's seat it is invisible: they see a ruling and a judge, not the hierarchy that produced them. The engine computes these per-seat types from power, exit, and role; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The hadith transmission specialists and the Shafi'i theorists are beneficiaries: the method makes authentication a prerequisite, so certification becomes a precondition of legal argument, and it makes the meta-discipline itself a credential. They sit near the beneficiary end. The ahl al-ra'y and the Mu'tazilite rationalists are targets: their authority base is exactly what the method renames as illegitimate, and their exit is constrained, since they may keep posts only by rearguing in a vocabulary that concedes the contest. They sit near the target end. The qadi courts are beneficiaries under a real constraint: defensible form in exchange for discretion. Lay litigants are excluded rather than coordinated or targeted within the juristic field: they bear outcomes but have no standing to contest the hierarchy. The historian is an analytical seat, neither collecting nor paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the hierarchy still does the work it was built for, or is maintained because the class that administers it cannot afford to let it go. The tangled-rope reading says both: the coordination function of resolving source conflict remains live and is exercised daily, while the extractive component, the authority of the authentication class and of the usul masters, has outlived any obvious epistemic justification for its scale. Calling it rope would hide the transfer; calling it snare would hide that the method genuinely constrains its own administrators, since the Shafi'i jurist is bound by the same authentication requirement as his opponent. The measurements show extractiveness rising faster than theater, the signature of an arrangement whose function is real but whose overhead is growing.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    sibling_reading_structural_location,
    'Where is the disagreement between the shafii reading and its siblings located: in the set of admitted sources, or in the ranking of a shared source set?',
    'Compare the source lists in each school''s usul literature (the Risala; Jassas and Sarakhsi for the Hanafis; the Muwatta and Maliki usul for the Malikis; Ibn Qudama and Hanbali usul works) and identify whether istihsan, ''amal, maslaha or ''urf are admitted as sources or only as modes of inference.',
    'If the source set differs, as this reading holds for the Hanafi and Maliki siblings, the readings are structurally distinct constraints with distinct extractiveness and beneficiary sets; if only ranking differs, the four readings are parameterizations of one constraint and should be linked as such rather than classified independently.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_reading_structural_location, conceptual, 'Whether the kernel''s readings differ in source inventory or only in source ranking.').

omega_variable(
    companion_ijma_restriction_effect,
    'Does restricting ijma to the Companions concentrate authority in the transmission class, or does it disperse authority by making consensus practically unavailable?',
    'Trace how later Shafi''i jurists justified consensus after the restriction: if they recovered a broader ijma through transmitted reports, madhhab consensus, or the argument that the umma cannot agree on error, the restriction functioned as a transfer of authority to transmission specialists.',
    'If the restriction concentrates authority, the extraction from the ahl al-ra''y is higher than the base metric suggests and the transmission specialists are a stronger beneficiary; if it disperses authority, the constraint is closer to genuine coordination and the tangled-rope reading weakens toward rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(companion_ijma_restriction_effect, empirical, 'The authority effect of the Companion-only consensus restriction.').

omega_variable(
    isnad_criticism_epistemic_reliability,
    'How reliable is isnad-chain criticism as an authentication procedure for the legal content of a report?',
    'Compare isnad verdicts against independent evidence of what the Prophet and Companions likely said (early legal documents, epigraphy, parallel sources) and examine the frequency of mutually conflicting hadith authenticated by the same criteria.',
    'If authentication only weakly tracks historical accuracy, the gate is a credentialing ritual as much as a knowledge procedure, raising theater_ratio and moving the constraint toward snare; if it tracks accuracy well, the tangled-rope reading is confirmed and the extraction is mostly the price of real epistemic coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(isnad_criticism_epistemic_reliability, empirical, 'Whether isnad authentication tracks historical accuracy.').

omega_variable(
    coordination_vs_scholarly_extraction,
    'Is usul al-fiqh primarily a coordination device for legal reasoning, or primarily the extraction apparatus of a credentialing scholarly class?',
    'Compare legal outcomes where the method was applied with outcomes where it was not, and examine whether the method''s refinements track improvements in predictability and rights-protection or track the interests of the schools'' masters.',
    'If extraction dominates, the constraint is a snare and the victim set expands to include lay litigants bound by the hierarchy; if coordination dominates, it is a rope and the ahl al-ra''y displacement is a transitional cost rather than extraction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_vs_scholarly_extraction, conceptual, 'The tangled-rope versus snare question for the usul discipline.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(usul_al_fiqh_method__shafii_reading, 0, 1200).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(usul_tr_t0, usul_al_fiqh_method__shafii_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(usul_tr_t200, usul_al_fiqh_method__shafii_reading, theater_ratio, 200, 0.16).
narrative_ontology:measurement(usul_tr_t400, usul_al_fiqh_method__shafii_reading, theater_ratio, 400, 0.2).
narrative_ontology:measurement(usul_tr_t600, usul_al_fiqh_method__shafii_reading, theater_ratio, 600, 0.24).
narrative_ontology:measurement(usul_tr_t800, usul_al_fiqh_method__shafii_reading, theater_ratio, 800, 0.27).
narrative_ontology:measurement(usul_tr_t1000, usul_al_fiqh_method__shafii_reading, theater_ratio, 1000, 0.29).
narrative_ontology:measurement(usul_tr_t1200, usul_al_fiqh_method__shafii_reading, theater_ratio, 1200, 0.3).

% Extraction over time
narrative_ontology:measurement(usul_be_t0, usul_al_fiqh_method__shafii_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(usul_be_t200, usul_al_fiqh_method__shafii_reading, base_extractiveness, 200, 0.36).
narrative_ontology:measurement(usul_be_t400, usul_al_fiqh_method__shafii_reading, base_extractiveness, 400, 0.43).
narrative_ontology:measurement(usul_be_t600, usul_al_fiqh_method__shafii_reading, base_extractiveness, 600, 0.49).
narrative_ontology:measurement(usul_be_t800, usul_al_fiqh_method__shafii_reading, base_extractiveness, 800, 0.54).
narrative_ontology:measurement(usul_be_t1000, usul_al_fiqh_method__shafii_reading, base_extractiveness, 1000, 0.57).
narrative_ontology:measurement(usul_be_t1200, usul_al_fiqh_method__shafii_reading, base_extractiveness, 1200, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(usul_su_t0, usul_al_fiqh_method__shafii_reading, suppression_requirement, 0, 0.15).
narrative_ontology:measurement(usul_su_t200, usul_al_fiqh_method__shafii_reading, suppression_requirement, 200, 0.24).
narrative_ontology:measurement(usul_su_t400, usul_al_fiqh_method__shafii_reading, suppression_requirement, 400, 0.32).
narrative_ontology:measurement(usul_su_t600, usul_al_fiqh_method__shafii_reading, suppression_requirement, 600, 0.4).
narrative_ontology:measurement(usul_su_t800, usul_al_fiqh_method__shafii_reading, suppression_requirement, 800, 0.46).
narrative_ontology:measurement(usul_su_t1000, usul_al_fiqh_method__shafii_reading, suppression_requirement, 1000, 0.5).
narrative_ontology:measurement(usul_su_t1200, usul_al_fiqh_method__shafii_reading, suppression_requirement, 1200, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(usul_al_fiqh_method__shafii_reading, information_standard).
narrative_ontology:affects_constraint(usul_al_fiqh_method__shafii_reading, usul_al_fiqh_method__hanafi_reading).
narrative_ontology:affects_constraint(usul_al_fiqh_method__shafii_reading, usul_al_fiqh_method__maliki_reading).
narrative_ontology:affects_constraint(usul_al_fiqh_method__shafii_reading, usul_al_fiqh_method__hanbali_reading).

% DUAL FORMULATION NOTE:
% The usul_al_fiqh_method kernel decomposes into four school readings, each a distinct constraint with its own source inventory, beneficiary set, and extractiveness. They are not one constraint measured four ways: adding istihsan or Medinan practice to the source list changes the structure, not the parameter. Family members share the usul_al_fiqh_method__ prefix and are linked as siblings rather than as parent and child.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

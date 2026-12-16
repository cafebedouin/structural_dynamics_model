% ============================================================================
% CONSTRAINT STORY: usul_al_fiqh_method__maliki_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_usul_al_fiqh_method__maliki_reading, []).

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
 *   constraint_id: usul_al_fiqh_method__maliki_reading
 *   human_readable: Maliki Source Hierarchy: Medinan Practice, Public Interest, and Custom as Legal Sources
 *   domain: legal/religious
 *
 * SUMMARY:
 *   The Maliki reading of usul al-fiqh treats the living practice of Medina
 *   as an evidentiary source with weight independent of isolated hadith
 *   reports, admits unrestricted public interest (maslaha mursala) as a
 *   ground of legislation where no text speaks, and integrates local custom
 *   ('urf) wherever it does not contradict a text. In operation this is a
 *   source hierarchy administered by a jurist class: they decide which
 *   reported practices count as authentic 'amal, which interests qualify as
 *   maslaha, and which customs are valid, and their decisions bind litigants
 *   who have no access to the reasoning. The method is claimed by its
 *   adherents as fidelity to the transmitted sunna, and it is experienced by
 *   those outside the school as a ranking that privileges one city's custom
 *   and one profession's discretion. This is one reading of a contested
 *   kernel, generated as a single constraint with its own epsilon.
 *
 * KEY AGENTS:
 *   - maliki_jurists: Primary agenda setter and beneficiary (organized/constrained) - administer the source hierarchy and capture its authority
 *   - medinan_scholarly_community: Beneficiary (moderate/constrained) - their transmitted practice carries independent evidentiary weight
 *   - local_customary_communities: Dual-positioned beneficiary and payer (powerless/constrained) - custom is validated, but only through jurist approval
 *   - universalist_textualists: Primary target (organized/mobile) - their textual arguments are overridden by appeals to practice and interest
 *   - non_medinan_regional_communities: Target (powerless/constrained) - their custom lacks Medinan standing
 *   - litigants_without_textual_recourse: Target (powerless/trapped) - bear an unreadable discretion
 *   - women_subject_to_customary_family_law: Excluded (powerless/trapped) - bound by customary norms they did not author
 *   - comparative_legal_historians: Analytical observer (analytical/analytical) - reconstruct the hierarchy without collecting or paying
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(usul_al_fiqh_method__maliki_reading, 0.42).
domain_priors:suppression_score(usul_al_fiqh_method__maliki_reading, 0.45).
domain_priors:theater_ratio(usul_al_fiqh_method__maliki_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(usul_al_fiqh_method__maliki_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(usul_al_fiqh_method__maliki_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(usul_al_fiqh_method__maliki_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(usul_al_fiqh_method__maliki_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(usul_al_fiqh_method__maliki_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(usul_al_fiqh_method__maliki_reading, tangled_rope).
narrative_ontology:human_readable(usul_al_fiqh_method__maliki_reading, "Maliki Source Hierarchy: Medinan Practice, Public Interest, and Custom as Legal Sources").
narrative_ontology:topic_domain(usul_al_fiqh_method__maliki_reading, "legal/religious").

domain_priors:requires_active_enforcement(usul_al_fiqh_method__maliki_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(usul_al_fiqh_method__maliki_reading, '3a14b593-cd27-4afe-a7d4-e8e15929cc6a').
narrative_ontology:cs_kernel_codification('3a14b593-cd27-4afe-a7d4-e8e15929cc6a', fixed_text).
narrative_ontology:cs_authority_grounding('3a14b593-cd27-4afe-a7d4-e8e15929cc6a', practice).
narrative_ontology:cs_interpretation_layer_present('3a14b593-cd27-4afe-a7d4-e8e15929cc6a').
narrative_ontology:cs_reading_relation('3a14b593-cd27-4afe-a7d4-e8e15929cc6a', usul_al_fiqh_method__hanafi_reading, coexists_with).
narrative_ontology:cs_reading_relation('3a14b593-cd27-4afe-a7d4-e8e15929cc6a', usul_al_fiqh_method__shafii_reading, influences).
narrative_ontology:cs_reading_relation('3a14b593-cd27-4afe-a7d4-e8e15929cc6a', usul_al_fiqh_method__hanbali_reading, coexists_with).
narrative_ontology:cs_axiom('3a14b593-cd27-4afe-a7d4-e8e15929cc6a', foundational, medinan_practice_is_independent_evidentiary_source).
narrative_ontology:cs_axiom_status(medinan_practice_is_independent_evidentiary_source, holdable).
narrative_ontology:cs_axiom_grounding('3a14b593-cd27-4afe-a7d4-e8e15929cc6a', medinan_practice_is_independent_evidentiary_source, empirically_contingent).
narrative_ontology:cs_axiom('3a14b593-cd27-4afe-a7d4-e8e15929cc6a', foundational, maslaha_mursala_grounds_legislation_without_text).
narrative_ontology:cs_axiom_status(maslaha_mursala_grounds_legislation_without_text, holdable).
narrative_ontology:cs_axiom_grounding('3a14b593-cd27-4afe-a7d4-e8e15929cc6a', maslaha_mursala_grounds_legislation_without_text, instrumental).
narrative_ontology:cs_axiom('3a14b593-cd27-4afe-a7d4-e8e15929cc6a', secondary, urf_binds_absent_textual_contradiction).
narrative_ontology:cs_axiom_status(urf_binds_absent_textual_contradiction, holdable).
narrative_ontology:cs_axiom_grounding('3a14b593-cd27-4afe-a7d4-e8e15929cc6a', urf_binds_absent_textual_contradiction, conventional).
narrative_ontology:cs_reference_frame('3a14b593-cd27-4afe-a7d4-e8e15929cc6a', transmitted_practice_as_operative_standard).
narrative_ontology:cs_drift_state('3a14b593-cd27-4afe-a7d4-e8e15929cc6a', modern_codification_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('3a14b593-cd27-4afe-a7d4-e8e15929cc6a', '').
narrative_ontology:cs_kernel_id(usul_al_fiqh_method__maliki_reading, usul_al_fiqh_method).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(usul_al_fiqh_method__maliki_reading, maliki_jurists).
narrative_ontology:constraint_beneficiary(usul_al_fiqh_method__maliki_reading, medinan_scholarly_community).
narrative_ontology:constraint_beneficiary(usul_al_fiqh_method__maliki_reading, local_customary_communities).
narrative_ontology:constraint_victim(usul_al_fiqh_method__maliki_reading, universalist_textualists).
narrative_ontology:constraint_victim(usul_al_fiqh_method__maliki_reading, non_medinan_regional_communities).
narrative_ontology:constraint_victim(usul_al_fiqh_method__maliki_reading, litigants_without_textual_recourse).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(usul_al_fiqh_method__maliki_reading, local_customary_communities).
narrative_ontology:constraint_vindicates(usul_al_fiqh_method__maliki_reading, practice_based_transmission_reliability).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Decide which reported practices count as authentic 'amal, which interests qualify as maslaha, and which customs are valid 'urf. Their rulings bind litigants and their standing depends on the school's method remaining authoritative; doctrine moves only through the hierarchy's slow deliberation. Leaving the method means leaving the profession, so they stay and argue inside it.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__maliki_reading, maliki_jurists, agenda_setter,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(usul_al_fiqh_method__maliki_reading, maliki_jurists, beneficiary).

% Their transmitted practice is treated as evidence with independent weight, so their local usage carries an authority no other city's usage carries. They do not administer the method: jurists decide which of their practices are authentic 'amal, and their standing rises and falls with the school's.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__maliki_reading, medinan_scholarly_community, beneficiary,
    moderate, generational, constrained, local).

% Their commercial, marital, and land practices are recognized as 'urf and can govern transactions without a text. Recognition is decided by jurists who may reshape or reject the custom, and once a custom is recorded as valid it binds members who never consented to it in that form.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__maliki_reading, local_customary_communities, beneficiary,
    powerless, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(usul_al_fiqh_method__maliki_reading, local_customary_communities, payer).

% Hold that only authenticated text and its strict implications bind. They argue 'amal is post-Prophetic custom retrojected onto the Prophet's city and that maslaha hands jurists legislative power with no text to audit. They bear the cost of having textual objections overruled by appeals to practice or interest, but they can carry the position to another school or a hadith-centered movement.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__maliki_reading, universalist_textualists, payer,
    organized, generational, mobile, global).

% Their long-standing local practices have no evidentiary weight comparable to Madinan practice, so their custom is valid only where a jurist approves it. They are governed by a hierarchy whose most authoritative empirical anchor is a city they do not live in.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__maliki_reading, non_medinan_regional_communities, payer,
    powerless, biographical, constrained, regional).

% Are judged by rulings justified under public interest or recognized custom rather than by a text they can read and cite. They cannot audit the jurist's reasoning, cannot appeal to the source hierarchy, and bear the outcome of a discretion they did not select.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__maliki_reading, litigants_without_textual_recourse, payer,
    powerless, biographical, trapped, local).

% Their maintenance, custody, and marriage terms are settled by rulings in which customary norms and juristic interest assessments carry weight. They are not parties to the deliberation that decides which customs are valid, and the method gives them no standing to contest a custom it recognizes.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__maliki_reading, women_subject_to_customary_family_law, excluded,
    powerless, biographical, trapped, local).

% Reconstruct the source hierarchy from texts, court records, and fatwa collections. They neither collect nor pay; they compare this method with other schools' methods and with secular legal theory, and their accounts can raise or lower the school's legitimacy in the eyes of the other seats.
narrative_ontology:constraint_stakeholder(usul_al_fiqh_method__maliki_reading, comparative_legal_historians, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(usul_al_fiqh_method__maliki_reading, maliki_jurists).
narrative_ontology:fixing_cost_class(usul_al_fiqh_method__maliki_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves the problem of legal determinacy in a community that inherits a finite revealed text plus a living body of practice: it gives jurists a shared, transmissible procedure for deciding which reports, practices, interests, and customs count, so rulings are predictable, defensible to the community, and reproducible by other jurists without a central legislator.
% TRANSFER_FUNCTION: Moves interpretive authority from laypeople and from text-only specialists to the jurist class, and moves legal validity from general regional custom to Madinan practice and to the customs and interests jurists ratify. Materially it moves appointments, fees, waqf income, and deference to the jurists, and it moves the cost of uncertain law onto litigants who cannot audit the reasoning.
% ABSENT_VOICES: Those bound by the method without a seat in its deliberation: litigants judged under maslaha with no text to cite, communities outside Medina whose custom carries less weight, women whose family arrangements are settled by customary norms they had no part in authoring, and hadith critics who reject 'amal as retrojected custom. The first three have no institutional channel at all; the fourth has a channel only by leaving the school.
% DISAPPEARANCE_RATIONALE: If the Maliki source hierarchy vanished overnight, Maliki judges and muftis would have to re-derive from text and analogy alone; family-law codes built on Maliki doctrine would lose their rationale; customary commercial arrangements validated as 'urf would need new legal footing; and the jurist class would lose the authority that rests on the method. The community would still have law, but not this law.
% FOUNDING_PROBLEM: How to derive law faithfully for a community that possessed living transmitted practice but a finite and ambiguous text, without either freezing on isolated reports or dissolving into unconstrained opinion.
% FOUNDING_PROBLEM_CORROBORATION: Maliki jurists attest that the problem is live and that 'amal is continuous Prophetic practice. Hadith-critical scholars and jurists of other schools attest from outside the beneficiary set that much 'amal is post-Prophetic customary sediment, that maslaha has become a general legislative warrant, and that the original problem was largely absorbed by the later science of hadith authentication. Legal historians record both positions and note that the school's persistence is also explained by institutional interest, not only by the problem's continuing force.
narrative_ontology:disappearance_verdict(usul_al_fiqh_method__maliki_reading, world_rearranges).
narrative_ontology:founding_problem_status(usul_al_fiqh_method__maliki_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(usul_al_fiqh_method__maliki_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(usul_al_fiqh_method__maliki_reading, 'none', 1).
narrative_ontology:epsilon_provenance(usul_al_fiqh_method__maliki_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(usul_al_fiqh_method__maliki_reading_tests).
:- end_tests(usul_al_fiqh_method__maliki_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored from the constraint's operation, not from the school's self-description. Extractiveness (0.42) is moderate because the method genuinely produces legal determinacy while concentrating interpretive authority in a jurist class and in one city's transmitted practice. Suppression (0.45) is moderate because conformity is secured by scholarly consensus, judicial appointment, and later statutory enforcement rather than by force against persons; dissent is survivable by leaving the school. Theater (0.30) is non-trivial and rising: the operative justification ('this is the Prophet's practice') does less work than the actual mechanism ('this is what our jurists have settled'), especially where maslaha supplies the reasoning and practice supplies the label. Accessibility collapse (0.55) reflects that a jurist inside the school faces a fully articulated method with no live alternative, while a litigant faces no alternative at all and a scholar outside the school faces several. Resistance (0.35) is real but mostly argumentative - hadith criticism, rival schools, modern codification - rather than obstructive. The claimed type is tangled_rope: a real coordination function (predictable, reproducible, community-legible law without a central legislator) together with real asymmetric extraction (authority and its perquisites flow to the jurists, the cost of unreadable discretion falls on litigants, the cost of devalued custom falls on non-Medinan communities). Active enforcement is required because the ranking of sources is maintained by a hierarchy of muftis, qadis, and later the state, which no single participant could sustain alone. Temporal series sit on one shared grid (0, 200, 400, 600, 800, 1000, 1200) and track enforcement-capacity change, which is why suppression_requirement is tracked temporally rather than left as a scalar: formative scholarly discipline, then state judiciaries, then modern codification. The final point of each series equals the authored base value.
 *
 * PERSPECTIVAL GAP:
 *   From the jurist seat the method appears as a solved coordination problem - a discipline that makes law possible and whose constraints are internal to the craft. From the litigant seat the same structure appears as unaccountable discretion: a ruling grounded in public interest or recognized custom that the person bound cannot audit or appeal. From the non-Medinan community it appears as a ranking that devalues their practice without their having entered any argument. From the textualist seat it appears as a license dressed as transmission. The engine computes these seats from power, exit, and role; the divergence is structural, not a difference of opinion.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the jurist class (authority, appointment, income, deference), the Medinan scholarly community (unique evidentiary standing), and customary communities (their practice acquires legal force). Targets: textualist scholars (their arguments are overridden, though their exit is mobile), non-Medinan communities (their custom is subordinate and they are constrained), and litigants (they bear rulings they cannot audit and are trapped). Women bound by customary family norms are excluded from the deliberation rather than seated in it. The jurists are dual-positioned - agenda setters and beneficiaries at once - which is why that seat carries a secondary role instead of being split into two agents.
 *
 * MANDATROPHY ANALYSIS:
 *   The open question is whether the source hierarchy still serves the problem it was built for or persists as identity. It is not resolved here: the 'amal premise is empirically contestable, the maslaha premise is conceptually contestable, and the founding problem is contested between the school and its critics. Classification does not depend on resolving them, because even on the most favorable reading the method coordinates, and even on the most favorable reading the jurist class captures the authority. That conjunction is what tangled_rope asserts, and the omegas record where the balance could shift. The receipt surface records that the gains accrue to the jurist seat and that fixing is prohibitive: whoever could change the source hierarchy is the class that benefits from it, and the cost of change - loss of legitimacy, of a long interpretive accumulation, of the school's institutional base - exceeds any benefit available to them.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement between this reading and its sibling readings sit structurally - in the ranking of shared sources, or in the source set itself?',
    'Place the four school readings on one axis (weight of authenticated text versus weight of living practice and juristic interest) and check whether each pair differs by ranking or by membership; examine whether a source accepted here (''amal, maslaha mursala) is rejected outright elsewhere or merely ranked lower.',
    'If the readings differ only by ranking, the family is one constraint with a parameter and this decomposition is over-fine; if they differ by source membership, they are distinct constraints with distinct epsilon values and the family decomposition stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-axis question: what structurally separates the Maliki reading from its sibling readings.').

omega_variable(
    amal_prophetic_continuity,
    'Is Medinan ''amal continuous transmitted Prophetic practice, or post-Prophetic customary sediment later attributed to the Prophet''s city?',
    'Compare early Muwatta'' reports against later ''amal claims and against hadith-critical dating of the practices involved; where a practice is attested earlier as local custom and later as sunna, treat it as sediment.',
    'If continuous, the practice channel is a genuine evidentiary source and the coordination story strengthens, lowering effective extraction; if sediment, ''amal is regional custom carrying extra legitimacy, which raises extraction and moves the constraint toward the snare end at the non-Medinan seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(amal_prophetic_continuity, empirical, 'Whether ''amal is transmitted sunna or retrojected local custom.').

omega_variable(
    maslaha_discretion_bound,
    'Is maslaha mursala bounded by a discernible legal logic, or does it transfer legislative discretion to jurists with no external check?',
    'Case-law analysis of Maliki maslaha rulings across court records and fatwa collections: measure consistency, reversibility, and whether rulings are constrained by the necessities framework or vary with the individual jurist''s judgment.',
    'Unbounded discretion strengthens the extraction reading at the litigant seat; a bounded and consistent practice supports the coordination reading. This changes the effective directionality of the litigant seat without changing the source hierarchy itself.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(maslaha_discretion_bound, conceptual, 'Whether maslaha is a disciplined method or an unaccountable warrant.').

omega_variable(
    urf_validity_criterion,
    'What makes a custom valid - only the absence of textual contradiction, or a further test of public interest and jurist approval?',
    'Collect rulings where a custom was rejected despite no textual contradiction, and rulings where it was accepted despite tension with a text; infer the operative criterion from the pattern.',
    'If the criterion is jurist approval rather than textual non-contradiction, the customary communities'' benefit is conditional, their directionality moves toward the target end, and the seat is better modeled as dual-positioned than as beneficiary.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(urf_validity_criterion, empirical, 'The operative test for ''urf validity, and therefore who really benefits from custom recognition.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(usul_al_fiqh_method__maliki_reading, 0, 1200).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(usul_tr_t0, usul_al_fiqh_method__maliki_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(usul_tr_t200, usul_al_fiqh_method__maliki_reading, theater_ratio, 200, 0.13).
narrative_ontology:measurement(usul_tr_t400, usul_al_fiqh_method__maliki_reading, theater_ratio, 400, 0.17).
narrative_ontology:measurement(usul_tr_t600, usul_al_fiqh_method__maliki_reading, theater_ratio, 600, 0.21).
narrative_ontology:measurement(usul_tr_t800, usul_al_fiqh_method__maliki_reading, theater_ratio, 800, 0.25).
narrative_ontology:measurement(usul_tr_t1000, usul_al_fiqh_method__maliki_reading, theater_ratio, 1000, 0.28).
narrative_ontology:measurement(usul_tr_t1200, usul_al_fiqh_method__maliki_reading, theater_ratio, 1200, 0.3).

% Extraction over time
narrative_ontology:measurement(usul_be_t0, usul_al_fiqh_method__maliki_reading, base_extractiveness, 0, 0.26).
narrative_ontology:measurement(usul_be_t200, usul_al_fiqh_method__maliki_reading, base_extractiveness, 200, 0.3).
narrative_ontology:measurement(usul_be_t400, usul_al_fiqh_method__maliki_reading, base_extractiveness, 400, 0.34).
narrative_ontology:measurement(usul_be_t600, usul_al_fiqh_method__maliki_reading, base_extractiveness, 600, 0.37).
narrative_ontology:measurement(usul_be_t800, usul_al_fiqh_method__maliki_reading, base_extractiveness, 800, 0.39).
narrative_ontology:measurement(usul_be_t1000, usul_al_fiqh_method__maliki_reading, base_extractiveness, 1000, 0.41).
narrative_ontology:measurement(usul_be_t1200, usul_al_fiqh_method__maliki_reading, base_extractiveness, 1200, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(usul_su_t0, usul_al_fiqh_method__maliki_reading, suppression_requirement, 0, 0.25).
narrative_ontology:measurement(usul_su_t200, usul_al_fiqh_method__maliki_reading, suppression_requirement, 200, 0.3).
narrative_ontology:measurement(usul_su_t400, usul_al_fiqh_method__maliki_reading, suppression_requirement, 400, 0.35).
narrative_ontology:measurement(usul_su_t600, usul_al_fiqh_method__maliki_reading, suppression_requirement, 600, 0.39).
narrative_ontology:measurement(usul_su_t800, usul_al_fiqh_method__maliki_reading, suppression_requirement, 800, 0.43).
narrative_ontology:measurement(usul_su_t1000, usul_al_fiqh_method__maliki_reading, suppression_requirement, 1000, 0.45).
narrative_ontology:measurement(usul_su_t1200, usul_al_fiqh_method__maliki_reading, suppression_requirement, 1200, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(usul_al_fiqh_method__maliki_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(usul_al_fiqh_method__maliki_reading, usul_al_fiqh_method__hanafi_reading).
narrative_ontology:affects_constraint(usul_al_fiqh_method__maliki_reading, usul_al_fiqh_method__shafii_reading).
narrative_ontology:affects_constraint(usul_al_fiqh_method__maliki_reading, usul_al_fiqh_method__hanbali_reading).

% DUAL FORMULATION NOTE:
% The kernel usul_al_fiqh_method is one commitment - derive law from revealed sources and transmitted authority - read four ways. Each reading is authored as its own constraint because the source set, and therefore epsilon, differs: this reading admits living practice, unrestricted public interest, and custom as independent sources, which the other readings admit at most as ranked-lower fallbacks. Treating them as one constraint with a measurement parameter would violate epsilon-invariance; the family network records the kinship instead.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

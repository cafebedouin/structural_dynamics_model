% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__symbol_survival_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__symbol_survival_reading, []).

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
 *   constraint_id: catastrophe_memory_survival__symbol_survival_reading
 *   human_readable: Ritual Continuity as Collective Survival (Practice-Continuity Reading)
 *   domain: religious studies / collective memory / ritual practice
 *
 * SUMMARY:
 *   A dispersed people carries catastrophic memory through ritual: calendar,
 *   liturgy, lifecycle, and mourning practice. This constraint is the reading
 *   that holds the symbolic register to be what preserves identity and
 *   boundary-norms, and holds that survival just is the continuity of that
 *   practice. The arrangement it describes has real parties: the authority
 *   that certifies continuity, the households that perform it, the
 *   institutions that finance it, those whose Jewishness is counted as loss
 *   because they do not perform it, those adjudicated at its boundary, the
 *   descendants who carry the memory work, and the scholars who study it from
 *   outside.
 *
 * KEY AGENTS:
 *   - rabbinic_interpretive_authority: boundary-defining seat (institutional/mobile) - certifies what counts as continuity; collects legitimacy
 *   - observant_ritual_households: practice carriers (moderate/constrained) - both subsidized and charged by the arrangement
 *   - diaspora_communal_federations: continuity infrastructure (organized/mobile) - finances and distributes the norms
 *   - secularized_jews: primary target (powerless/identity_locked) - defined as loss, unable to exit the identity
 *   - patrilineal_and_convert_descendants: boundary cases (moderate/constrained) - adjudicated by a body they do not sit on
 *   - survivor_descendant_generations: memory laborers (moderate/constrained) - inherit both meaning and burden
 *   - academic_studies_of_judaism: analytical observer (analytical/analytical) - documents effects without adjudicating self-definition
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__symbol_survival_reading, 0.62).
domain_priors:suppression_score(catastrophe_memory_survival__symbol_survival_reading, 0.55).
domain_priors:theater_ratio(catastrophe_memory_survival__symbol_survival_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__symbol_survival_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(catastrophe_memory_survival__symbol_survival_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(catastrophe_memory_survival__symbol_survival_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__symbol_survival_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(catastrophe_memory_survival__symbol_survival_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__symbol_survival_reading, tangled_rope).
narrative_ontology:human_readable(catastrophe_memory_survival__symbol_survival_reading, "Ritual Continuity as Collective Survival (Practice-Continuity Reading)").
narrative_ontology:topic_domain(catastrophe_memory_survival__symbol_survival_reading, "religious studies / collective memory / ritual practice").

domain_priors:requires_active_enforcement(catastrophe_memory_survival__symbol_survival_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__symbol_survival_reading, '5f875ccf-dc29-4eff-8027-4b41a6c4abff').
narrative_ontology:cs_kernel_codification('5f875ccf-dc29-4eff-8027-4b41a6c4abff', formalized).
narrative_ontology:cs_authority_grounding('5f875ccf-dc29-4eff-8027-4b41a6c4abff', lineage).
narrative_ontology:cs_interpretation_layer_present('5f875ccf-dc29-4eff-8027-4b41a6c4abff').
narrative_ontology:cs_reading_relation('5f875ccf-dc29-4eff-8027-4b41a6c4abff', catastrophe_memory_survival__competence_transmission_reading, coexists_with).
narrative_ontology:cs_reading_relation('5f875ccf-dc29-4eff-8027-4b41a6c4abff', catastrophe_memory_survival__hybrid_encoding_reading, influences).
narrative_ontology:cs_axiom('5f875ccf-dc29-4eff-8027-4b41a6c4abff', foundational, practice_continuity_constitutes_survival).
narrative_ontology:cs_axiom_status(practice_continuity_constitutes_survival, holdable).
narrative_ontology:cs_axiom_grounding('5f875ccf-dc29-4eff-8027-4b41a6c4abff', practice_continuity_constitutes_survival, conventional).
narrative_ontology:cs_axiom('5f875ccf-dc29-4eff-8027-4b41a6c4abff', secondary, symbolic_sufficiency_without_competence_transfer).
narrative_ontology:cs_axiom_status(symbolic_sufficiency_without_competence_transfer, holdable).
narrative_ontology:cs_axiom_grounding('5f875ccf-dc29-4eff-8027-4b41a6c4abff', symbolic_sufficiency_without_competence_transfer, empirically_contingent).
narrative_ontology:cs_reference_frame('5f875ccf-dc29-4eff-8027-4b41a6c4abff', practice_continuity_as_peoplehood).
narrative_ontology:cs_drift_state('5f875ccf-dc29-4eff-8027-4b41a6c4abff', contemporary_secularized_diaspora, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('5f875ccf-dc29-4eff-8027-4b41a6c4abff', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__symbol_survival_reading, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__symbol_survival_reading, rabbinic_interpretive_authority).
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__symbol_survival_reading, observant_ritual_households).
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__symbol_survival_reading, diaspora_communal_federations).
narrative_ontology:constraint_victim(catastrophe_memory_survival__symbol_survival_reading, secularized_jews).
narrative_ontology:constraint_victim(catastrophe_memory_survival__symbol_survival_reading, patrilineal_and_convert_descendants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__symbol_survival_reading, survivor_descendant_generations).
narrative_ontology:constraint_victim(catastrophe_memory_survival__symbol_survival_reading, observant_ritual_households).
narrative_ontology:constraint_victim(catastrophe_memory_survival__symbol_survival_reading, survivor_descendant_generations).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Determines what counts as authentic continuity: which observances are normative, who is recognized as a Jew, how conversion and patrilineal descent are adjudicated, and which mourning practices carry the catastrophe forward. Its legitimacy rests on an unbroken chain of transmission, so continuity of practice is its claim to authority. It collects no fee; it collects the power to certify what survives of the people it certifies.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__symbol_survival_reading, rabbinic_interpretive_authority, agenda_setter,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_survival__symbol_survival_reading, rabbinic_interpretive_authority, beneficiary).

% Live the calendar: Shabbat, dietary law, mourning, lifecycle rites. They receive a dense identity, mutual aid, and continuity of meaning across generations. They also carry the costs: time, money, restricted marriage pools, and the social price of leaving. Their children's observance is the measure by which the whole arrangement is judged.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__symbol_survival_reading, observant_ritual_households, beneficiary,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_survival__symbol_survival_reading, observant_ritual_households, payer).

% Are Jewish by descent and self-description but do not carry the practice that is the certified criterion of continuity. They cannot easily acquire the ritual competence that would make them count as transmitters, and they cannot leave the identity either, since antisemitism and family remain. In communal accounting they appear as the numerator of assimilation, the loss the institutions organize to prevent.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__symbol_survival_reading, secularized_jews, payer,
    powerless, biographical, identity_locked, national).

% Sit at the boundary the norms are designed to draw. Patrilineal descendants, converts, and would-be converts must be adjudicated by a body they do not sit on, under standards that vary by jurisdiction and can be refused outright. They bear the cost of the boundary's sharpness and are the ones with something to say who are not in the room where it is defined.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__symbol_survival_reading, patrilineal_and_convert_descendants, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_survival__symbol_survival_reading, patrilineal_and_convert_descendants, excluded).

% Inherit the catastrophe as memory work: they light candles, say kaddish for people they never met, staff museums and curricula, and answer for a past they did not live. They receive a vivid identity and community from this labor and carry its weight. Leaving would feel like abandoning the dead.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__symbol_survival_reading, survivor_descendant_generations, beneficiary,
    moderate, biographical, constrained, continental).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_survival__symbol_survival_reading, survivor_descendant_generations, payer).

% Run the continuity infrastructure: fundraising, schools, memorial institutions, demographic studies. Their budgets and standing track the perceived continuity crisis, so the crisis is the resource they administer. They do not define the norms, but they finance and distribute them.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__symbol_survival_reading, diaspora_communal_federations, beneficiary,
    organized, generational, mobile, national).

% Historicize and compare the ritual system from outside its authority: measuring observance rates, reconstructing when practices were instituted, arguing whether continuity is carried by practice, competence, or institutions. They cannot adjudicate the community's self-definition, but they can document its effects.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__symbol_survival_reading, academic_studies_of_judaism, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_memory_survival__symbol_survival_reading, rabbinic_interpretive_authority).
narrative_ontology:fixing_cost_class(catastrophe_memory_survival__symbol_survival_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared symbolic repertoire of calendar, liturgy, and lifecycle and mourning rites through which a dispersed population with no territorial center recognizes itself as one continuous community, coordinates membership boundaries, and carries catastrophic memory between generations.
% TRANSFER_FUNCTION: Moves interpretive authority and legitimacy from the laity as a whole to the institutions that certify continuity; moves the labor and cost of transmission onto households and descendants; and moves the cost of exclusion onto those whose Jewishness falls outside the certified practice form.
% ABSENT_VOICES: Secularized Jews, patrilineal and convert descendants, and women barred from authoritative interpretive seats would contest the equation of continuity-of-practice with survival-of-the-people. They are present as laity and as boundary cases, but absent from the bodies that define continuity.
% DISAPPEARANCE_RATIONALE: If the ritual system and its certifying authority vanished overnight, Jewish identity would not vanish with it. It would reorganize around other carriers: family memory, historiography, secular culture, the state of Israel, other religious movements. The coordination problem would be solved differently, and the seats that currently collect interpretive authority would lose their claim. That the people's persistence does not depend on this particular machinery is precisely what the practice-continuity reading asserts it does depend on.
% FOUNDING_PROBLEM: After the destruction of the Temple and repeated catastrophe, a dispersed people without a shared territory, language, or political center needed a portable, text-and-practice-based mechanism to preserve collective identity, mark membership boundaries, and transmit memory across rupture.
% FOUNDING_PROBLEM_CORROBORATION: The rabbinic authority attests the problem is live, citing assimilation and intermarriage. Historians of Judaism outside the benefiting institutions document the post-Temple formation of the portable practice system as a genuine solution to a real problem. Sociologists of contemporary Jewry and secular Jewish critics attest that continuity now persists through non-ritual channels, making the problem's status disputed. No outside party attests a settled verdict.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__symbol_survival_reading, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__symbol_survival_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__symbol_survival_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_memory_survival__symbol_survival_reading, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__symbol_survival_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__symbol_survival_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(catastrophe_memory_survival__symbol_survival_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(catastrophe_memory_survival__symbol_survival_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderately high (0.62 at interval end) because the arrangement's costs fall unevenly: the practice system demands conformity, restricted marriage pools, and interpretive submission while concentrating the authority to define continuity. Suppression is real but soft (0.55): communal boundary rules and status adjudication rather than state coercion. Theater rises across the interval (0.10 to 0.38) as memorial infrastructure professionalizes; symbolic output grows while practice rates fall. Accessibility collapse is moderate (0.40) because alternatives to the practice form remain visible and available. Resistance is substantial (0.50), from secular Jews, converts and patrilineal descendants, and historians who contest the continuity narrative. The three temporal series share one grid (1945, 1960, 1975, 1990, 2005, 2025), so every metric is authored at every measured point.
 *
 * PERSPECTIVAL GAP:
 *   From the rabbinic seat the arrangement is a coordination achievement: a portable identity preserved across two millennia of catastrophe, with the authority as its steward. From the secularized seat the same arrangement is a machine for counting them as loss, defining their Jewishness as deficit, and drawing legitimacy from the crisis it describes. Both perspectives are computed from the same structural data; this reading does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The interpretive authority is the structural beneficiary: it collects legitimacy and boundary-definition power without bearing transmission costs, with mobile exit (d near the beneficiary end). Observant households and federation institutions also benefit, but observant households pay for it with constrained exit and therefore sit nearer symmetric. Secularized Jews are the target: they bear the cost of being defined as lost and cannot exit the identity that defines them (identity_locked), so d sits near the full-target end. Patrilineal and convert descendants are target-plus-excluded: adjudicated by a body they do not sit on.
 *
 * MANDATROPHY ANALYSIS:
 *   The dangerous mislabel here runs both ways. Read as pure rope, the arrangement looks like benign community maintenance and its boundary costs disappear. Read as pure snare, the genuine coordination disappears: the ritual system does solve a real problem, and it demonstrably carries meaning for participants. The tangled-rope claim holds both at once, that is, real coordination and asymmetric extraction held together by active boundary enforcement. The omega variables keep the contested boundaries open instead of settling them by assertion.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'This constraint is one reading of the catastrophe_memory_survival kernel (symbol_survival_reading: ritual preserves identity and boundary-norms through symbolic experience; survival is continuity of practice). Is the symbolic register actually the carrier, or is survival carried by practical competence (competence_transmission_reading) or by both registers jointly (hybrid_encoding_reading)?',
    'Comparative historical analysis of communities that lost ritual form but retained practical knowledge, and of communities that retained form while competence faded; measure which carrier predicts group persistence across rupture.',
    'If competence transmission dominates, this reading''s extraction is over-attributed to the symbolic register and the constraint is closer to a rope; if practice continuity dominates, the interpretive authority''s role is load-bearing rather than extractive. The disagreement is located on the carrier question, not on whether catastrophe memory persists.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, empirical, 'Which register carries survival across catastrophe - the site where this reading and its siblings disagree.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression borne by secularized Jews structural (communal boundary rules, marriage and status restrictions) or internalized (the sense of being a deficient Jew, the authority''s definition absorbed as self-judgment)?',
    'Post-exit suppression trajectory: if the sense of deficiency persists after disaffiliation, the suppression is partly internalized rather than a product of the institution alone.',
    'If internalized, the effective suppression is higher than the structural measure, and the extraction is carried by the target after exit.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression of those outside practice-continuity.').

omega_variable(
    interpretive_authority_beneficiary_status,
    'Does the interpretive authority function as a genuine coordination service, adjudicating real boundary disputes for the community, or as rent collection on a monopoly over legitimacy?',
    'Compare communities with decentralized interpretive authority (several competing rabbinic bodies) against monopolistic ones on member welfare, dispute resolution, and cost of conversion.',
    'If monopolistic authority shows no coordination advantage, the beneficiary declaration is extraction-dominant and the seat''s directionality should move toward the target end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(interpretive_authority_beneficiary_status, conceptual, 'Whether interpretive control is coordination or extraction.').

omega_variable(
    secular_continuity_counterfactual,
    'Does Jewish identity persist across generations without the ritual system, i.e. is the practice-continuity reading''s criterion empirically true?',
    'Longitudinal demographic data on identity persistence among non-observant Jews, plus historical comparison with groups that lost their practice systems while retaining collective identity.',
    'If identity persists robustly without practice, the foundational claim is an overridden premise that serves the interpretive authority''s persistence more than the people''s.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(secular_continuity_counterfactual, empirical, 'Whether practice continuity is necessary for group survival.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__symbol_survival_reading, 1945, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t1945, catastrophe_memory_survival__symbol_survival_reading, theater_ratio, 1945, 0.1).
narrative_ontology:measurement(cata_tr_t1960, catastrophe_memory_survival__symbol_survival_reading, theater_ratio, 1960, 0.18).
narrative_ontology:measurement(cata_tr_t1975, catastrophe_memory_survival__symbol_survival_reading, theater_ratio, 1975, 0.25).
narrative_ontology:measurement(cata_tr_t1990, catastrophe_memory_survival__symbol_survival_reading, theater_ratio, 1990, 0.3).
narrative_ontology:measurement(cata_tr_t2005, catastrophe_memory_survival__symbol_survival_reading, theater_ratio, 2005, 0.35).
narrative_ontology:measurement(cata_tr_t2025, catastrophe_memory_survival__symbol_survival_reading, theater_ratio, 2025, 0.38).

% Extraction over time
narrative_ontology:measurement(cata_be_t1945, catastrophe_memory_survival__symbol_survival_reading, base_extractiveness, 1945, 0.48).
narrative_ontology:measurement(cata_be_t1960, catastrophe_memory_survival__symbol_survival_reading, base_extractiveness, 1960, 0.52).
narrative_ontology:measurement(cata_be_t1975, catastrophe_memory_survival__symbol_survival_reading, base_extractiveness, 1975, 0.55).
narrative_ontology:measurement(cata_be_t1990, catastrophe_memory_survival__symbol_survival_reading, base_extractiveness, 1990, 0.58).
narrative_ontology:measurement(cata_be_t2005, catastrophe_memory_survival__symbol_survival_reading, base_extractiveness, 2005, 0.6).
narrative_ontology:measurement(cata_be_t2025, catastrophe_memory_survival__symbol_survival_reading, base_extractiveness, 2025, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(cata_su_t1945, catastrophe_memory_survival__symbol_survival_reading, suppression_requirement, 1945, 0.4).
narrative_ontology:measurement(cata_su_t1960, catastrophe_memory_survival__symbol_survival_reading, suppression_requirement, 1960, 0.45).
narrative_ontology:measurement(cata_su_t1975, catastrophe_memory_survival__symbol_survival_reading, suppression_requirement, 1975, 0.48).
narrative_ontology:measurement(cata_su_t1990, catastrophe_memory_survival__symbol_survival_reading, suppression_requirement, 1990, 0.52).
narrative_ontology:measurement(cata_su_t2005, catastrophe_memory_survival__symbol_survival_reading, suppression_requirement, 2005, 0.55).
narrative_ontology:measurement(cata_su_t2025, catastrophe_memory_survival__symbol_survival_reading, suppression_requirement, 2025, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_memory_survival__symbol_survival_reading, identity_coordination).
narrative_ontology:affects_constraint(catastrophe_memory_survival__symbol_survival_reading, catastrophe_memory_survival__competence_transmission_reading).
narrative_ontology:affects_constraint(catastrophe_memory_survival__symbol_survival_reading, catastrophe_memory_survival__hybrid_encoding_reading).

% DUAL FORMULATION NOTE:
% This constraint is one of three readings of the catastrophe_memory_survival kernel. The family is decomposed because the readings yield different extraction values: this reading attributes survival to symbolic practice continuity, competence_transmission_reading attributes it to encoded practical knowledge, and hybrid_encoding_reading holds both registers. Each is a separate constraint with its own extraction value; they are linked here so contamination in one propagates to the analysis of the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

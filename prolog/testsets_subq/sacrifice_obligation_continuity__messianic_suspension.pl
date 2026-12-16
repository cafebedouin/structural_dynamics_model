% ============================================================================
% CONSTRAINT STORY: sacrifice_obligation_continuity__messianic_suspension
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_sacrifice_obligation_continuity__messianic_suspension, []).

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
 *   constraint_id: sacrifice_obligation_continuity__messianic_suspension
 *   human_readable: Sacrificial Obligation Held in Suspense Pending Messianic Restoration
 *   domain: religious/legal/ritual
 *
 * SUMMARY:
 *   The destruction of the Temple left a divinely commanded obligation that
 *   could not be performed and could not be declared void. This reading of
 *   the sacrifice_obligation_continuity kernel holds that the obligation is
 *   neither fulfilled nor violated but suspended, and that study of the
 *   sacrificial order maintains readiness for the messianic restoration that
 *   will resume it. It is one of four readings of the same kernel:
 *   study_as_performance holds that study itself fulfills, performance_only
 *   that physical performance is required and study is preparation,
 *   archival_preservation that the law is no longer binding and study
 *   preserves memory. Structurally the arrangement is transitional by its own
 *   account, since its sunset is restoration; it carries a real but diffuse
 *   readiness burden on households and hereditary restrictions on kohanim; it
 *   sustains an interpretive authority that cannot end the suspense without
 *   dissolving its own warrant; and it has no active sacrificial victim set.
 *   The claimed type is the transitional structure the reading asserts; the
 *   metrics describe a moderate, largely non-coercive burden whose
 *   performative share has grown across the interval. Claim and metrics are
 *   authored independently.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(sacrifice_obligation_continuity__messianic_suspension, 0.34).
domain_priors:suppression_score(sacrifice_obligation_continuity__messianic_suspension, 0.32).
domain_priors:theater_ratio(sacrifice_obligation_continuity__messianic_suspension, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(sacrifice_obligation_continuity__messianic_suspension, extractiveness, 0.34).
narrative_ontology:constraint_metric(sacrifice_obligation_continuity__messianic_suspension, suppression_requirement, 0.32).
narrative_ontology:constraint_metric(sacrifice_obligation_continuity__messianic_suspension, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(sacrifice_obligation_continuity__messianic_suspension, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(sacrifice_obligation_continuity__messianic_suspension, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(sacrifice_obligation_continuity__messianic_suspension, scaffold).
narrative_ontology:human_readable(sacrifice_obligation_continuity__messianic_suspension, "Sacrificial Obligation Held in Suspense Pending Messianic Restoration").
narrative_ontology:topic_domain(sacrifice_obligation_continuity__messianic_suspension, "religious/legal/ritual").

domain_priors:requires_active_enforcement(sacrifice_obligation_continuity__messianic_suspension).
narrative_ontology:has_sunset_clause(sacrifice_obligation_continuity__messianic_suspension).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(sacrifice_obligation_continuity__messianic_suspension, '52dff755-ad4f-4566-bb1e-e4fe0514a79d').
narrative_ontology:cs_kernel_codification('52dff755-ad4f-4566-bb1e-e4fe0514a79d', formalized).
narrative_ontology:cs_authority_grounding('52dff755-ad4f-4566-bb1e-e4fe0514a79d', lineage).
narrative_ontology:cs_interpretation_layer_present('52dff755-ad4f-4566-bb1e-e4fe0514a79d').
narrative_ontology:cs_reading_relation('52dff755-ad4f-4566-bb1e-e4fe0514a79d', sacrifice_obligation_continuity__archival_preservation, forecloses).
narrative_ontology:cs_reading_relation('52dff755-ad4f-4566-bb1e-e4fe0514a79d', sacrifice_obligation_continuity__study_as_performance, coexists_with).
narrative_ontology:cs_reading_relation('52dff755-ad4f-4566-bb1e-e4fe0514a79d', sacrifice_obligation_continuity__performance_only, influences).
narrative_ontology:cs_axiom('52dff755-ad4f-4566-bb1e-e4fe0514a79d', foundational, obligation_survives_suspension_unimpaired).
narrative_ontology:cs_axiom_status(obligation_survives_suspension_unimpaired, holdable).
narrative_ontology:cs_axiom_grounding('52dff755-ad4f-4566-bb1e-e4fe0514a79d', obligation_survives_suspension_unimpaired, deontological).
narrative_ontology:cs_axiom('52dff755-ad4f-4566-bb1e-e4fe0514a79d', foundational, restoration_requires_messianic_initiative).
narrative_ontology:cs_axiom_status(restoration_requires_messianic_initiative, holdable).
narrative_ontology:cs_axiom_grounding('52dff755-ad4f-4566-bb1e-e4fe0514a79d', restoration_requires_messianic_initiative, theological).
narrative_ontology:cs_axiom('52dff755-ad4f-4566-bb1e-e4fe0514a79d', secondary, restoration_timing_is_calculable).
narrative_ontology:cs_axiom_status(restoration_timing_is_calculable, overridden).
narrative_ontology:cs_axiom_grounding('52dff755-ad4f-4566-bb1e-e4fe0514a79d', restoration_timing_is_calculable, conventional).
narrative_ontology:cs_reference_frame('52dff755-ad4f-4566-bb1e-e4fe0514a79d', suspended_service_with_readiness_protocol).
narrative_ontology:cs_drift_state('52dff755-ad4f-4566-bb1e-e4fe0514a79d', post_emancipation_plurality, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('52dff755-ad4f-4566-bb1e-e4fe0514a79d', '').
narrative_ontology:cs_kernel_id(sacrifice_obligation_continuity__messianic_suspension, sacrifice_obligation_continuity).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(sacrifice_obligation_continuity__messianic_suspension, observant_households).
narrative_ontology:constraint_beneficiary(sacrifice_obligation_continuity__messianic_suspension, rabbinic_interpretive_authority).
narrative_ontology:constraint_beneficiary(sacrifice_obligation_continuity__messianic_suspension, kohanim_lineages).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(sacrifice_obligation_continuity__messianic_suspension, observant_households).
narrative_ontology:constraint_victim(sacrifice_obligation_continuity__messianic_suspension, kohanim_lineages).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Settles what suspended means. It rules that the obligation is neither annulled nor discharged, defines which studies count as readiness, and controls the practical questions: whether the Temple may be rebuilt by human hands, whether sacrifices could resume without the Messiah, who is eligible to serve. It collects deference, judicial authority, and institutional standing from administering the suspense, and it cannot declare the suspension permanent without dissolving its own warrant. Its exit from the role means abandoning the authority claim, not leaving a job.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__messianic_suspension, rabbinic_interpretive_authority, agenda_setter,
    institutional, generational, constrained, global).

% Study the sacrificial order, keep purity and dietary disciplines, and raise children inside a framework whose promised payoff is indefinitely deferred. They receive continuity, communal belonging, and a coherent account of why the obligation is unmet but unbreached; they pay in study hours, observance costs, and foreclosed options. Leaving is possible but would cost them family, community, and identity, so their exit is constrained rather than open.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__messianic_suspension, observant_households, beneficiary,
    moderate, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(sacrifice_obligation_continuity__messianic_suspension, observant_households, payer).

% Hold a hereditary status that cannot be shed. They receive honor (the first aliyah, the priestly blessing, redemption money) and bear restrictions (avoiding cemeteries and certain marriages, purity disciplines) in anticipation of a service they cannot perform. A kohen cannot cease to be one, though he can cease to observe, so exit is locked at the level of identity rather than blocked by force. Under restoration they would be the officiants; today they are the most concrete bearers of readiness and the most clearly frozen inside it.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__messianic_suspension, kohanim_lineages, beneficiary,
    moderate, civilizational, identity_locked, global).
narrative_ontology:stakeholder_secondary_role(sacrifice_obligation_continuity__messianic_suspension, kohanim_lineages, payer).

% Prepare concrete readiness: vessels, garments, trained kohanim, red heifers, and political lobbying for access to the site. They convert the suspended obligation into an active program and push the question of human initiative against the dominant view that restoration is divine. They receive donations and ideological energy; they bear the risk of being cast as provocateurs and of splitting the community. Their members can stop at any time, which makes them impatient with the suspense they claim to honor.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__messianic_suspension, temple_restoration_movements, agenda_setter,
    organized, biographical, mobile, national).

% Read the suspension framework as a post-destruction construction: the obligation was retained because abandoning it was unthinkable, and the messianic horizon functions as an indefinite deferral that protects the institution from ever being tested. Their arguments circulate in the academy and in heterodox movements but do not reach the seats that set halakhic terms. They are excluded from the conversation, and exit is easy for them: most are already outside the practice.
narrative_ontology:constraint_stakeholder(sacrifice_obligation_continuity__messianic_suspension, historical_textual_critics, excluded,
    analytical, biographical, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(sacrifice_obligation_continuity__messianic_suspension, diffuse).
narrative_ontology:fixing_cost_class(sacrifice_obligation_continuity__messianic_suspension, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Keeps a normatively binding obligation coherent when its performance conditions are absent: it preserves the legal corpus, the eligibility structure of priestly lineages, trained competence, and a shared account of why non-performance is neither guilt nor fulfillment. It coordinates study, liturgy, and identity around a single deferred event.
% TRANSFER_FUNCTION: Moves time, attention, money, and status. Households transfer study hours, observance costs, and child-rearing into the framework and receive continuity and belonging. The interpretive authority receives deference and institutional standing. Kohanim transfer purity restrictions and receive hereditary honor. Restoration movements transfer donations into material preparation. No sacrificial animal or offering currently changes hands.
% ABSENT_VOICES: The animals that would be the offerings have no seat and no advocate. Women and lineage-disqualified persons who would be barred from the restored service are not represented in the readiness conversation. The large majority of Jews who do not organize their lives around sacrificial readiness sit outside its institutions. Historical-critical scholars who dispute the framework's premise are excluded from halakhic decision-making.
% DISAPPEARANCE_RATIONALE: Overnight disappearance would force one of two impossible outcomes: declaring the obligation void, which dissolves the normative ground of the community's practice and the authority's warrant, or resuming performance, which is impossible without the Temple, the priesthood's conditions, and political control of the site. Study institutions, kohanic status, liturgy, and messianic expectation would all reorganize. The arrangement is what carries the obligation across the gap.
% FOUNDING_PROBLEM: The Temple's destruction left an eternally commanded obligation that could neither be performed nor declared void. The community needed a way to keep the command intact, the knowledge alive, and itself coherent without presuming either to fulfill or to annul it.
% FOUNDING_PROBLEM_CORROBORATION: The framework's own authorities and liturgy attest the problem as live, and restoration movements attest it in a practical register. Outside the benefiting parties: historians of religion document the post-destruction reconstruction of the cult around study and prayer; secular and heterodox critics argue the problem has been absorbed into a self-maintaining institution; archaeologists and political actors note that the site's conditions are unchanged. No single attestation settles it across the seats.
narrative_ontology:disappearance_verdict(sacrifice_obligation_continuity__messianic_suspension, world_rearranges).
narrative_ontology:founding_problem_status(sacrifice_obligation_continuity__messianic_suspension, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(sacrifice_obligation_continuity__messianic_suspension, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(sacrifice_obligation_continuity__messianic_suspension, 'none', 1).
narrative_ontology:epsilon_provenance(sacrifice_obligation_continuity__messianic_suspension, 0.34, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(sacrifice_obligation_continuity__messianic_suspension_tests).
:- end_tests(sacrifice_obligation_continuity__messianic_suspension_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.34: the readiness burden is real (study hours, purity and dietary discipline, foreclosed options, hereditary restrictions on kohanim) but diffuse, non-coercive, and largely accepted by the people who bear it. Suppression is 0.32: nothing forces performance of a suspended obligation; what constrains exit is identity and community rather than force. Theater is 0.44: study of a non-operable system has a substantial symbolic component, and that share has grown as the suspension lengthened, from 0.18 at the destruction to about 0.45 by 1800. Accessibility collapse is 0.55 and resistance 0.30: alternatives such as heterodox readings and secular exit exist and have grown, and the framework meets real internal and external resistance. All three temporal series share one grid (70, 500, 1000, 1500, 1800, 2025) so no point is silently filled with an end-state scalar. Extractiveness peaks around 1500 with the fully institutionalized communal order and falls with emancipation; suppression requirement rises to 0.60 with communal enforcement and falls to 0.32 as that enforcement erodes. The final time point matches the base scores.
 *
 * PERSPECTIVAL GAP:
 *   From the interpretive authority's seat the arrangement is faithful stewardship of an obligation that cannot be abandoned. From observant households it is a discipline carried without the fulfillment it prepares for. From the kohanim it is an identity locked to a service that cannot occur. From restoration movements it is an over-cautious delay of what it claims to await. From the critics it is an indefinite deferral that protects the institution from ever being tested. The engine computes each seat's type from power, exit, and role; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: observant households (continuity, belonging, meaning), the interpretive authority (deference and standing), and kohanim (hereditary honor). Household exit is constrained by community and family, and kohanic exit is identity-locked, which pushes their derived directionality toward the target end despite their beneficiary position. The interpretive authority is the strongest beneficiary in power terms, but its exit is constrained by the framework it administers: it cannot declare the suspension permanent without dissolving its own warrant. Restoration movements and critics sit outside the beneficiary set, the movements pushing against the suspense and the critics excluded from its decision process. No directionality overrides are declared; the beneficiary declarations plus exit options carry the derivation.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate is readiness for a restoration that has not come. Two mislabelings are possible. Calling the constraint pure extraction would be wrong: there is no coercion of the suspended obligation, the burden is accepted, and the coordination function of normative continuity, textual competence, and identity is genuine. Calling it pure coordination would also be wrong: the authority asymmetry is real, the theater ratio is substantial and has risen across the interval, and the receipt surface records diffuse gains alongside a prohibitive fixing cost, which is the inertial profile a transitional arrangement takes on after two millennia of deferral. The classification question is therefore not whether the arrangement is benign but whether its sunset is real; the omega on sunset indefiniteness records what the data cannot settle.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This is one reading of the sacrifice_obligation_continuity kernel; which structural element do the sibling readings actually disagree on?',
    'Compare the four readings'' victim sets and extractiveness on the shared referent, the standing arrangement without the Temple: whether study discharges the obligation, prepares for it, preserves memory, or merely maintains readiness.',
    'If study_as_performance is right, the obligation is being fulfilled and the readiness burden''s extractiveness is misdescribed; if archival_preservation is right, the normative force is gone and what remains is identity maintenance.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where this reading sits relative to its sibling readings.').

omega_variable(
    sunset_indefiniteness,
    'Is the messianic restoration a genuine sunset clause or an indefinitely deferred condition that functions as permanent structure?',
    'Examine whether the framework''s institutions would survive restoration, since the rabbinic order''s authority is premised on the suspension, and whether the community''s practice would welcome it; also check whether end-calculation practices survive despite their formal rejection.',
    'If indefinite, the transitional justification fails and the arrangement drifts toward inertial maintenance; if genuine, the claimed structure stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sunset_indefiniteness, conceptual, 'Whether the declared sunset is real or functional permanence.').

omega_variable(
    readiness_vs_identity_maintenance,
    'Does sacrificial study actually maintain operative readiness, or is it primarily identity maintenance?',
    'Assess whether the readiness corpus could support resumed service (trained officiants, vessels, site) and whether the community''s study is oriented to practice or to meaning; compare the restoration movements'' material preparation with mainstream study.',
    'The higher the identity-maintenance share, the higher the honest theater ratio and the closer the arrangement sits to inertial maintenance.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(readiness_vs_identity_maintenance, empirical, 'Whether readiness is operational or symbolic.').

omega_variable(
    victim_set_relocation,
    'Does the suspension eliminate the victim set, or relocate it onto human bearers such as kohanim under purity restrictions and households under the readiness burden?',
    'Inventory the burdens borne by hereditary and lay classes relative to their benefits; check whether the identity lock is experienced as cost or as privilege.',
    'If the burden is substantially relocated, the arrangement is hybrid coordination and extraction rather than transitional support; if the burden is accepted and diffuse, the claimed structure stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_set_relocation, conceptual, 'Whether the empty sacrificial victim set hides a human cost set.').

omega_variable(
    restoration_disruption_ambivalence,
    'Would the community actually welcome restoration, given that it would overturn the rabbinic order and the familiar practice?',
    'Observe responses to concrete restoration steps (site access, red heifer, priestly training) across the seats.',
    'Ambivalence would indicate that readiness is partly theater and that the arrangement prefers the deferred state.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(restoration_disruption_ambivalence, preference, 'Whether the community prefers the deferred state it says it wants to end.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(sacrifice_obligation_continuity__messianic_suspension, 70, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sacr_tr_t70, sacrifice_obligation_continuity__messianic_suspension, theater_ratio, 70, 0.18).
narrative_ontology:measurement(sacr_tr_t500, sacrifice_obligation_continuity__messianic_suspension, theater_ratio, 500, 0.26).
narrative_ontology:measurement(sacr_tr_t1000, sacrifice_obligation_continuity__messianic_suspension, theater_ratio, 1000, 0.34).
narrative_ontology:measurement(sacr_tr_t1500, sacrifice_obligation_continuity__messianic_suspension, theater_ratio, 1500, 0.4).
narrative_ontology:measurement(sacr_tr_t1800, sacrifice_obligation_continuity__messianic_suspension, theater_ratio, 1800, 0.45).
narrative_ontology:measurement(sacr_tr_t2025, sacrifice_obligation_continuity__messianic_suspension, theater_ratio, 2025, 0.44).

% Extraction over time
narrative_ontology:measurement(sacr_be_t70, sacrifice_obligation_continuity__messianic_suspension, base_extractiveness, 70, 0.3).
narrative_ontology:measurement(sacr_be_t500, sacrifice_obligation_continuity__messianic_suspension, base_extractiveness, 500, 0.33).
narrative_ontology:measurement(sacr_be_t1000, sacrifice_obligation_continuity__messianic_suspension, base_extractiveness, 1000, 0.36).
narrative_ontology:measurement(sacr_be_t1500, sacrifice_obligation_continuity__messianic_suspension, base_extractiveness, 1500, 0.38).
narrative_ontology:measurement(sacr_be_t1800, sacrifice_obligation_continuity__messianic_suspension, base_extractiveness, 1800, 0.36).
narrative_ontology:measurement(sacr_be_t2025, sacrifice_obligation_continuity__messianic_suspension, base_extractiveness, 2025, 0.34).

% Suppression requirement over time
narrative_ontology:measurement(sacr_su_t70, sacrifice_obligation_continuity__messianic_suspension, suppression_requirement, 70, 0.35).
narrative_ontology:measurement(sacr_su_t500, sacrifice_obligation_continuity__messianic_suspension, suppression_requirement, 500, 0.42).
narrative_ontology:measurement(sacr_su_t1000, sacrifice_obligation_continuity__messianic_suspension, suppression_requirement, 1000, 0.52).
narrative_ontology:measurement(sacr_su_t1500, sacrifice_obligation_continuity__messianic_suspension, suppression_requirement, 1500, 0.6).
narrative_ontology:measurement(sacr_su_t1800, sacrifice_obligation_continuity__messianic_suspension, suppression_requirement, 1800, 0.52).
narrative_ontology:measurement(sacr_su_t2025, sacrifice_obligation_continuity__messianic_suspension, suppression_requirement, 2025, 0.32).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(sacrifice_obligation_continuity__messianic_suspension, identity_coordination).
narrative_ontology:affects_constraint(sacrifice_obligation_continuity__messianic_suspension, sacrifice_obligation_continuity__study_as_performance).
narrative_ontology:affects_constraint(sacrifice_obligation_continuity__messianic_suspension, sacrifice_obligation_continuity__performance_only).
narrative_ontology:affects_constraint(sacrifice_obligation_continuity__messianic_suspension, sacrifice_obligation_continuity__archival_preservation).

% DUAL FORMULATION NOTE:
% This story is the messianic_suspension reading of the sacrifice_obligation_continuity kernel. The siblings share the referent, the standing arrangement of sacrificial obligation without the Temple, but author different epsilon and victim structure: study_as_performance treats study as fulfillment, which lowers the readiness-burden extractiveness but strengthens the claim on the obligation; performance_only keeps the demand for physical performance, which raises extractiveness and feeds restoration pressure; archival_preservation removes normative force, which lowers extractiveness but also lowers the coordination function. This reading keeps the obligation intact in suspense, so no sacrificial victim set is active, and the extractiveness is the readiness burden.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

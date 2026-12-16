% ============================================================================
% CONSTRAINT STORY: temple_sacrifice_obligation__study_as_occupation
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_temple_sacrifice_obligation__study_as_occupation, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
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
 *   constraint_id: temple_sacrifice_obligation__study_as_occupation
 *   human_readable: Study of Sacrificial Law as Legitimate Occupation of the Temple Service Obligation
 *   domain: religious/halakhic/commitment_systems
 *
 * SUMMARY:
 *   The Temple's destruction leaves the central obligatory service impossible
 *   to perform while the obligation itself is held to remain in force. This
 *   constraint is the halakhic arrangement by which the rabbinic interpretive
 *   class declares that study of the sacrificial laws is a legitimate
 *   occupation of the obligation: the study is not a memorial and not a mere
 *   placeholder but the authorized mode in which the obligation is discharged
 *   until the service is restored. It is one reading of the kernel
 *   temple_sacrifice_obligation; sibling readings are study_as_archiving
 *   (study preserves knowledge but does not discharge) and
 *   messianic_suspension (the obligation is suspended pending restoration).
 *   The reading's structural signature is that the authority structure
 *   absorbs the impossibility of performance without ever surfacing a
 *   revision of the obligation: the text stays fixed, the obligation stays
 *   binding, and the interpretive layer converts an unperformable duty into a
 *   performable one.
 *
 * KEY AGENTS:
 *   - rabbinic_authorities: agenda setter and administrator (institutional/constrained) â declares and reproduces the study-occupation equivalence; receives the interpretive deference the arrangement produces
 *   - kodashim_students: practitioner-beneficiary (moderate/constrained) â performs the study that occupies the obligation; receives merit and standing
 *   - observant_jewish_community: beneficiary (organized/constrained) â the obligation is discharged on its behalf; receives continuity and practice
 *   - temple_priesthood: excluded claimant (moderate/identity_locked) â hereditary service-holders with no rite to perform and no decision over the substitution
 *   - temple_rebuild_activists: excluded dissenter (organized/constrained) â reject study as a substitute; outside the halakhic room
 *   - historical_critical_scholars: analytical observer (analytical/analytical) â describe the substitution as a historical settlement of an impossible obligation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(temple_sacrifice_obligation__study_as_occupation, 0.15).
domain_priors:suppression_score(temple_sacrifice_obligation__study_as_occupation, 0.12).
domain_priors:theater_ratio(temple_sacrifice_obligation__study_as_occupation, 0.18).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__study_as_occupation, extractiveness, 0.15).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__study_as_occupation, suppression_requirement, 0.12).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__study_as_occupation, theater_ratio, 0.18).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(temple_sacrifice_obligation__study_as_occupation, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(temple_sacrifice_obligation__study_as_occupation, resistance, 0.25).

% --- Constraint claim ---
narrative_ontology:constraint_claim(temple_sacrifice_obligation__study_as_occupation, rope).
narrative_ontology:human_readable(temple_sacrifice_obligation__study_as_occupation, "Study of Sacrificial Law as Legitimate Occupation of the Temple Service Obligation").
narrative_ontology:topic_domain(temple_sacrifice_obligation__study_as_occupation, "religious/halakhic/commitment_systems").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(temple_sacrifice_obligation__study_as_occupation, '00ecc437-d025-436d-9855-edc357297f71').
narrative_ontology:cs_kernel_codification('00ecc437-d025-436d-9855-edc357297f71', fixed_text).
narrative_ontology:cs_authority_grounding('00ecc437-d025-436d-9855-edc357297f71', lineage).
narrative_ontology:cs_interpretation_layer_present('00ecc437-d025-436d-9855-edc357297f71').
narrative_ontology:cs_reading_relation('00ecc437-d025-436d-9855-edc357297f71', temple_sacrifice_obligation__study_as_archiving, forecloses).
narrative_ontology:cs_reading_relation('00ecc437-d025-436d-9855-edc357297f71', temple_sacrifice_obligation__messianic_suspension, coexists_with).
narrative_ontology:cs_axiom('00ecc437-d025-436d-9855-edc357297f71', foundational, study_is_authorized_mode_of_discharge).
narrative_ontology:cs_axiom_status(study_is_authorized_mode_of_discharge, holdable).
narrative_ontology:cs_axiom_grounding('00ecc437-d025-436d-9855-edc357297f71', study_is_authorized_mode_of_discharge, conventional).
narrative_ontology:cs_axiom('00ecc437-d025-436d-9855-edc357297f71', secondary, study_is_discharge_not_preparation).
narrative_ontology:cs_axiom_status(study_is_discharge_not_preparation, holdable).
narrative_ontology:cs_axiom_grounding('00ecc437-d025-436d-9855-edc357297f71', study_is_discharge_not_preparation, theological).
narrative_ontology:cs_reference_frame('00ecc437-d025-436d-9855-edc357297f71', study_as_authorized_service).
narrative_ontology:cs_drift_state('00ecc437-d025-436d-9855-edc357297f71', contemporary_secular_era, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('00ecc437-d025-436d-9855-edc357297f71', '').
narrative_ontology:cs_kernel_id(temple_sacrifice_obligation__study_as_occupation, temple_sacrifice_obligation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(temple_sacrifice_obligation__study_as_occupation, observant_jewish_community).
narrative_ontology:constraint_beneficiary(temple_sacrifice_obligation__study_as_occupation, rabbinic_authorities).
narrative_ontology:constraint_beneficiary(temple_sacrifice_obligation__study_as_occupation, kodashim_students).
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__study_as_occupation, study_equivalence_principle).
narrative_ontology:constraint_vindicates(temple_sacrifice_obligation__study_as_occupation, rabbinic_interpretive_authority).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold and transmit the interpretive authority that declares study of the sacrificial laws equivalent to their performance. They administer the curriculum, ordain scholars, and adjudicate which readings of the obligation are legitimate. Their office is sustained by the very substitution they administer, and leaving it would mean abandoning both the office and the community that supports it.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__study_as_occupation, rabbinic_authorities, agenda_setter,
    institutional, generational, constrained, global).

% Spend years mastering Seder Kodashim and its commentaries. The tradition assigns them merit and standing for the study, and the doctrine tells them the study is the service itself. Exit is possible but costly: the training is a career and an identity, and the merit claim only makes sense inside the structure.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__study_as_occupation, kodashim_students, beneficiary,
    moderate, biographical, constrained, global).

% The obligation is held to bind them, and the doctrine discharges it through study so that they are not left in violation while the Temple is absent. They receive continuity, liturgy, and a shared practice. Individual members can leave, but the social and identity costs are high, so most remain within the practice.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__study_as_occupation, observant_jewish_community, beneficiary,
    organized, generational, constrained, global).

% Hereditary priests whose service the obligation originally designated. With no Temple they have no rite to perform; they carry the same study obligation as everyone else while their distinctive service is held in abeyance. Their status is ascribed and cannot be resigned, and they do not decide the terms of the substitution.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__study_as_occupation, temple_priesthood, excluded,
    moderate, generational, identity_locked, global).

% Organizations that prepare priestly vessels, train priests, and advocate rebuilding the Temple and restoring the actual service. They argue that study is not a substitute for the commanded act. Mainstream halakhic authorities do not grant them agenda-setting power, so their objection is registered outside the room where the substitution is administered.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__study_as_occupation, temple_rebuild_activists, excluded,
    organized, generational, constrained, national).

% Study the rabbinic substitution as a historical development: the destruction of the Temple, the shift of authority to the rabbis, and the literary evidence for the equivalence doctrine. They neither perform the obligation nor administer it; they describe how the arrangement came to be and what it served.
narrative_ontology:constraint_stakeholder(temple_sacrifice_obligation__study_as_occupation, historical_critical_scholars, observer,
    analytical, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(temple_sacrifice_obligation__study_as_occupation, rabbinic_authorities).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Keeps a mandatory service obligation dischargeable, and a dispersed community organized around one practice, when the service itself cannot be performed: the study of the sacrificial laws supplies a shared authorized substitute, preserves the liturgical corpus and its expert class, and maintains calendrical, educational, and liturgical continuity.
% TRANSFER_FUNCTION: Moves devotional labor and merit from the altar to the study hall: performance of the obligation is transferred onto textual study, authority over its discharge is transferred to the rabbinic interpretive class, and merit and standing flow to the scholars who master the corpus.
% ABSENT_VOICES: The hereditary priesthood has no decision over the substitution; Temple-rebuild activists who reject study as a substitute are outside the halakhic room; the animals the actual rite would consume have no standing at all; and Jewish populations that reject the obligation's bindingness are neither consulted nor needed for the doctrine's continuation.
% DISAPPEARANCE_RATIONALE: Remove the doctrine overnight and the obligation stands unoccupied: the rabbinic class loses a central source of legitimacy, the Kodashim curriculum loses its halakhic rationale, the community's self-understanding as a people whose service continues would have to be rebuilt around something else, and the Temple movements' claim that only the actual rite counts would be strengthened.
% FOUNDING_PROBLEM: The Temple's destruction made the central obligatory service impossible to perform while the obligation itself was held to remain in force; the community needed a way to remain obligated without being able to perform.
% FOUNDING_PROBLEM_CORROBORATION: Outside the benefiting class, the historical record of the Temple's absence for two millennia, the priesthood's genealogical records, and the practical preparations of Temple movements all attest that the problem persists. No party outside the benefiting class attests that the obligation remains binding: secular historians attest the facts while denying the obligation, and the Temple movements attest the bindingness while denying that study satisfies it.
narrative_ontology:disappearance_verdict(temple_sacrifice_obligation__study_as_occupation, world_rearranges).
narrative_ontology:founding_problem_status(temple_sacrifice_obligation__study_as_occupation, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(temple_sacrifice_obligation__study_as_occupation, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(temple_sacrifice_obligation__study_as_occupation, 'none', 1).
narrative_ontology:epsilon_provenance(temple_sacrifice_obligation__study_as_occupation, 0.15, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(temple_sacrifice_obligation__study_as_occupation_tests).
:- end_tests(temple_sacrifice_obligation__study_as_occupation_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored low (0.15 at the end of the interval): the arrangement takes study labor and interpretive deference but treats no participant as a resource, and the obligation's bearer receives a discharge in return. Suppression is lower still (0.12): there is no coercive machinery, and the exits that matter (secularization, non-halakhic affiliation) are available and widely taken. Theater is low (0.18): the study is real textual work, and the performative element is confined to the legal declaration of equivalence, which is small relative to the work it authorizes. Accessibility collapse (0.35) and resistance (0.25) sit in the middle: within the observant community the doctrine closes off 'do nothing' by making study the only available discharge, while outside it alternatives persist and the doctrine is actively contested by Temple movements, historical critics, and non-halakhic movements. The measurement series are aligned on a single shared grid (0, 20, 40, 60, 80, 100) so every tracked metric is authored at every time point; the slow rise in both series models the increasing administrative weight of the substitution as the actual service recedes further into the past. The claimed type and the metrics are authored independently: rope is claimed because the arrangement is a genuine coordination with net beneficiaries and no victim set, and the metrics are what I believe descriptively true, not values tuned to produce that claim.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the arrangement is a textually grounded coordination that preserves a mandatory service and a community around it. From the student's seat it is a demanding practice that confers merit. From the priesthood's seat it is an ascribed service held in abeyance, with no rite to perform and no decision over the substitute. From the activists' seat it is a substitution that has hardened into an obstacle to the commanded act. From the analytical seat it is a historical settlement of an impossible obligation. The engine computes these as different seat classifications from the same structural data; the divergence is the measurement, not an inconsistency to be smoothed away.
 *
 * DIRECTIONALITY LOGIC:
 *   The clearest beneficiary seat is the observant community: the obligation is discharged on its behalf, so the constraint subsidizes it (low d). The rabbinic authorities are also beneficiaries in the structural sense: the authority to declare the equivalence is theirs and is reproduced by every discharge (low d), which is why they are named as the gain receipt. Students of Kodashim are beneficiaries with a genuine labor cost, sitting nearer the symmetric middle: they receive merit and standing but pay years of study. The excluded seats (the hereditary priesthood, Temple-rebuild activists, populations that reject the obligation) are neither beneficiaries nor victims in the reading's own terms, so their directionality comes from the fallback and from their exit modulation. No victim set is declared: the reading's structural claim is precisely that the obligation is fulfilled, not extracted from anyone. The archiving reading denies exactly this, which is why the no-victim structure is carried as an omega rather than asserted as settled.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate is not dead: the founding problem (no Temple, obligation still binding) persists, so founding_problem_status is live and the disappearance verdict is world_rearranges without a mismatch. The classification question is rather whether the study arrangement remains a live coordination or has atrophied into theatrical maintenance. It would read as inertial maintenance if the community kept studying while ceasing to treat the study as a discharge; it stays coordination while the discharge is believed and the practice is reproduced. The distinction matters because an inertial reading would mislabel a functioning coordination as pure inertia, while a coordination reading of a lapsed practice would mislabel inertia as coordination. The theater ratio is the diagnostic that separates them, and it is authored low but rising.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among this kernel''s readings located, and what would each sibling change structurally?',
    'Compare the readings'' claims about what study does to the obligation: discharge (occupation), preservation without discharge (archiving), or suspension pending restoration (suspension). The difference lies in the status assigned to study, not in the underlying text or the fact of the Temple''s absence.',
    'If study does not discharge (archiving), the arrangement is preservation labor and its extractiveness rises toward an inertial profile; if it discharges (occupation), extractiveness is low and the arrangement is coordination. The constraint''s classification depends on this.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the disagreement among the kernel''s readings.').

omega_variable(
    discharge_mechanism,
    'Does study genuinely discharge the obligation, or is the equivalence a legal fiction that absorbs impossibility without meeting it?',
    'Internal analysis of the Talmudic sources (Menachot 110a) and of the coherence of substitution within the halakhic system; no empirical test exists, since the obligation''s satisfaction is not observable.',
    'If the equivalence is a fiction, the constraint is closer to theatrical maintenance and its theater ratio should be read as higher; if genuine, the low extraction reading stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(discharge_mechanism, conceptual, 'Whether study discharges the obligation or is a legal fiction.').

omega_variable(
    victim_set_absence,
    'Is the absence of a victim set real, or are costs displaced onto parties the reading does not represent?',
    'Enumerate the parties who bear costs the reading does not count: the hereditary priesthood without a rite, the animals the actual service would consume, and those excluded from the scholarly elite. Compare with the victim sets the sibling readings would declare.',
    'If displaced costs are substantial, the constraint would classify as a hybrid coordination/extraction at the analytical seat; if they are interpretive artifacts, the coordination reading holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_set_absence, empirical, 'Whether the no-victim structure is real or an artifact of representation.').

omega_variable(
    archiving_relation_ambiguity,
    'Does the occupation reading foreclose the archiving reading or coexist with it?',
    'Test whether a single party can hold both: ''study discharges the obligation'' and ''study only preserves knowledge, it does not discharge'' cannot both be asserted as the same party''s account; but ''study discharges now and preserves for restoration'' can. The answer depends on whether the sibling''s denial clause is treated as core or incidental.',
    'Foreclosure versus coexistence changes the kernel''s foreclosure graph and the cs_axiom_contradiction computation for the family.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(archiving_relation_ambiguity, conceptual, 'Framing ambiguity in the relation between occupation and archiving.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(temple_sacrifice_obligation__study_as_occupation, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(temp_tr_t0, temple_sacrifice_obligation__study_as_occupation, theater_ratio, 0, 0.1).
narrative_ontology:measurement(temp_tr_t20, temple_sacrifice_obligation__study_as_occupation, theater_ratio, 20, 0.12).
narrative_ontology:measurement(temp_tr_t40, temple_sacrifice_obligation__study_as_occupation, theater_ratio, 40, 0.14).
narrative_ontology:measurement(temp_tr_t60, temple_sacrifice_obligation__study_as_occupation, theater_ratio, 60, 0.16).
narrative_ontology:measurement(temp_tr_t80, temple_sacrifice_obligation__study_as_occupation, theater_ratio, 80, 0.17).
narrative_ontology:measurement(temp_tr_t100, temple_sacrifice_obligation__study_as_occupation, theater_ratio, 100, 0.18).

% Extraction over time
narrative_ontology:measurement(temp_be_t0, temple_sacrifice_obligation__study_as_occupation, base_extractiveness, 0, 0.1).
narrative_ontology:measurement(temp_be_t20, temple_sacrifice_obligation__study_as_occupation, base_extractiveness, 20, 0.11).
narrative_ontology:measurement(temp_be_t40, temple_sacrifice_obligation__study_as_occupation, base_extractiveness, 40, 0.12).
narrative_ontology:measurement(temp_be_t60, temple_sacrifice_obligation__study_as_occupation, base_extractiveness, 60, 0.13).
narrative_ontology:measurement(temp_be_t80, temple_sacrifice_obligation__study_as_occupation, base_extractiveness, 80, 0.14).
narrative_ontology:measurement(temp_be_t100, temple_sacrifice_obligation__study_as_occupation, base_extractiveness, 100, 0.15).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(temple_sacrifice_obligation__study_as_occupation, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(temple_sacrifice_obligation__study_as_occupation, identity_coordination).
narrative_ontology:affects_constraint(temple_sacrifice_obligation__study_as_occupation, temple_sacrifice_obligation__study_as_archiving).
narrative_ontology:affects_constraint(temple_sacrifice_obligation__study_as_occupation, temple_sacrifice_obligation__messianic_suspension).

% DUAL FORMULATION NOTE:
% The kernel temple_sacrifice_obligation decomposes into three readings that share the same text and the same historical fact (no Temple) but assign different status to study: occupation (this story: study discharges), archiving (study preserves without discharging), and messianic suspension (the obligation is in abeyance). Their extractiveness values differ: occupation is low-extraction coordination; archiving shifts the arrangement toward preservation labor without discharge; suspension leaves the obligation unoccupied. They are linked as a family; no fixed upstream/downstream order is claimed because the readings are contemporary competitors rather than a validated sequence.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

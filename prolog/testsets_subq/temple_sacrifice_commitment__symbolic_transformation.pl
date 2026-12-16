% ============================================================================
% CONSTRAINT STORY: temple_sacrifice_commitment__symbolic_transformation
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_temple_sacrifice_commitment__symbolic_transformation, []).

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
 *   constraint_id: temple_sacrifice_commitment__symbolic_transformation
 *   human_readable: Temple Sacrifice Commitment Instantiated as Prayer and Study (Authorized Transformation Reading)
 *   domain: religious/legal/commitment_system
 *
 * SUMMARY:
 *   The sacrificial commitment of the Jewish tradition became unperformable
 *   with the destruction of the temple, and the community that held it as an
 *   eternal command had to decide what to do with it. The dominant answer,
 *   administered by the rabbinic authority structure, is that prayer and the
 *   study of the sacrificial orders are the new instantiation of the service,
 *   warranted by prophetic verse and Talmudic derivation: the daily liturgy
 *   is mapped onto the former offerings, and prayer itself is called avodah.
 *   This story is the symbolic_transformation reading of the kernel
 *   temple_sacrifice_commitment: it holds that the transformation is
 *   authorized continuation, not substitution for a suspended practice. The
 *   sibling readings are study_as_exercise, performance_only and
 *   hybrid_preparatory; they share this story's referent (the standing
 *   post-destruction arrangement) and differ on where the commitment is
 *   located and whether they accept the transformation's authorization. The
 *   metrics are authored independently of the claim: the constraint is
 *   claimed as tangled rope, a genuine coordination function carrying
 *   asymmetric extraction, and the measurements describe a moderately
 *   extractive, actively enforced arrangement whose extractiveness rises as
 *   its institutions thicken. Time is measured in years since the destruction
 *   (70 CE), so the interval 0-1950 ends in the present decade.
 *
 * KEY AGENTS:
 *   - rabbinic_authority_structure: Primary agenda-setter and beneficiary ([institutional]/[constrained])
 *   - observant_orthodox_communities: Coordination beneficiary and secondary payer ([organized]/[constrained])
 *   - temple_restoration_advocates: Excluded payer holding the material alternative ([moderate]/[identity_locked])
 *   - kohanim_lineages: Hereditary payer whose office is suspended and administered by others ([moderate]/[constrained])
 *   - women_in_orthodox_communities: Differential-obligation payer ([powerless]/[constrained])
 *   - non_orthodox_jewish_movements: Excluded holder of counter-readings ([organized]/[mobile])
 *   - israeli_state_authorities: Territorial co-administrator of access and funding ([institutional]/[constrained])
 *   - comparative_religion_scholars: Analytical observer ([analytical]/[analytical])
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(temple_sacrifice_commitment__symbolic_transformation, 0.52).
domain_priors:suppression_score(temple_sacrifice_commitment__symbolic_transformation, 0.58).
domain_priors:theater_ratio(temple_sacrifice_commitment__symbolic_transformation, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(temple_sacrifice_commitment__symbolic_transformation, extractiveness, 0.52).
narrative_ontology:constraint_metric(temple_sacrifice_commitment__symbolic_transformation, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(temple_sacrifice_commitment__symbolic_transformation, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(temple_sacrifice_commitment__symbolic_transformation, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(temple_sacrifice_commitment__symbolic_transformation, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(temple_sacrifice_commitment__symbolic_transformation, tangled_rope).
narrative_ontology:human_readable(temple_sacrifice_commitment__symbolic_transformation, "Temple Sacrifice Commitment Instantiated as Prayer and Study (Authorized Transformation Reading)").
narrative_ontology:topic_domain(temple_sacrifice_commitment__symbolic_transformation, "religious/legal/commitment_system").

domain_priors:requires_active_enforcement(temple_sacrifice_commitment__symbolic_transformation).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(temple_sacrifice_commitment__symbolic_transformation, '034ac997-11ce-4ab7-87be-8ec7f35d3693').
narrative_ontology:cs_kernel_codification('034ac997-11ce-4ab7-87be-8ec7f35d3693', fixed_text).
narrative_ontology:cs_authority_grounding('034ac997-11ce-4ab7-87be-8ec7f35d3693', lineage).
narrative_ontology:cs_interpretation_layer_present('034ac997-11ce-4ab7-87be-8ec7f35d3693').
narrative_ontology:cs_reading_relation('034ac997-11ce-4ab7-87be-8ec7f35d3693', temple_sacrifice_commitment__study_as_exercise, coexists_with).
narrative_ontology:cs_reading_relation('034ac997-11ce-4ab7-87be-8ec7f35d3693', temple_sacrifice_commitment__performance_only, forecloses).
narrative_ontology:cs_reading_relation('034ac997-11ce-4ab7-87be-8ec7f35d3693', temple_sacrifice_commitment__hybrid_preparatory, influences).
narrative_ontology:cs_axiom('034ac997-11ce-4ab7-87be-8ec7f35d3693', foundational, authorized_interpretation_extends_command).
narrative_ontology:cs_axiom_status(authorized_interpretation_extends_command, holdable).
narrative_ontology:cs_axiom_grounding('034ac997-11ce-4ab7-87be-8ec7f35d3693', authorized_interpretation_extends_command, conventional).
narrative_ontology:cs_axiom('034ac997-11ce-4ab7-87be-8ec7f35d3693', secondary, liturgical_service_preserves_sacrificial_essence).
narrative_ontology:cs_axiom_status(liturgical_service_preserves_sacrificial_essence, holdable).
narrative_ontology:cs_axiom_grounding('034ac997-11ce-4ab7-87be-8ec7f35d3693', liturgical_service_preserves_sacrificial_essence, theological).
narrative_ontology:cs_reference_frame('034ac997-11ce-4ab7-87be-8ec7f35d3693', liturgical_instantiation_of_avodah).
narrative_ontology:cs_drift_state('034ac997-11ce-4ab7-87be-8ec7f35d3693', contemporary_sovereignty_and_mount_access, gap(revival_pressure, substantial, true)).
narrative_ontology:cs_created_at('034ac997-11ce-4ab7-87be-8ec7f35d3693', '').
narrative_ontology:cs_kernel_id(temple_sacrifice_commitment__symbolic_transformation, temple_sacrifice_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(temple_sacrifice_commitment__symbolic_transformation, rabbinic_authority_structure).
narrative_ontology:constraint_beneficiary(temple_sacrifice_commitment__symbolic_transformation, observant_orthodox_communities).
narrative_ontology:constraint_victim(temple_sacrifice_commitment__symbolic_transformation, temple_restoration_advocates).
narrative_ontology:constraint_victim(temple_sacrifice_commitment__symbolic_transformation, kohanim_lineages).
narrative_ontology:constraint_victim(temple_sacrifice_commitment__symbolic_transformation, women_in_orthodox_communities).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(temple_sacrifice_commitment__symbolic_transformation, observant_orthodox_communities).
narrative_ontology:constraint_vindicates(temple_sacrifice_commitment__symbolic_transformation, liturgical_avodah_doctrine).
narrative_ontology:constraint_vindicates(temple_sacrifice_commitment__symbolic_transformation, rabbinic_interpretive_supremacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interprets the sacrificial corpus and rules on what counts as its continuation. Declares that prayer and the study of the orders instantiate the service, maps the daily liturgy onto the former offerings, and trains the next interpreters. Collects communal funding, deference, and the power to define the correspondence. Its exit is constrained: it cannot abandon the halakhic system without losing the basis of its own standing.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__symbolic_transformation, rabbinic_authority_structure, agenda_setter,
    institutional, civilizational, constrained, global).
narrative_ontology:stakeholder_secondary_role(temple_sacrifice_commitment__symbolic_transformation, rabbinic_authority_structure, beneficiary).

% Pray the temple-mapped liturgy three times daily, study the sacrificial orders, and fund the institutions that maintain them. Receive a shared calendar, a durable identity, and a workable practice in place of a rite they cannot perform. Bear the time and economic cost, and face communal rupture if they leave.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__symbolic_transformation, observant_orthodox_communities, beneficiary,
    organized, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(temple_sacrifice_commitment__symbolic_transformation, observant_orthodox_communities, payer).

% Prepare priestly vessels and garments, train priestly candidates, and press for access to the site, holding that the material rite is the command and cannot be discharged by liturgy. Barred from the mount by state policing and by rabbinic ban. Their program is the alternative against which the transformation's authority is maintained. Exit would mean abandoning the conviction that the command is material, which they cannot do without ceasing to be who they hold themselves to be.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__symbolic_transformation, temple_restoration_advocates, payer,
    moderate, generational, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(temple_sacrifice_commitment__symbolic_transformation, temple_restoration_advocates, excluded).

% Carry hereditary priestly status with its restrictions (marriage limits, corpse avoidance) but not its operative function: the service they were born to is suspended and redefined by others. Receive residual honors, such as blessing the congregation and the first aliyah, that partly compensate the loss. Their office is administered by an authority that is not theirs.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__symbolic_transformation, kohanim_lineages, payer,
    moderate, generational, constrained, global).

% Participate in the liturgical instantiation under a differentiated obligation structure (exemption from time-bound positive commandments, distinct access rules in the source material), while carrying much of the domestic and calendrical labor on which communal prayer depends. Absent from the decisor bodies that fix what counts as obligation. Exit means leaving the community's practice.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__symbolic_transformation, women_in_orthodox_communities, payer,
    powerless, biographical, constrained, global).

% Hold the same kernel under different readings (historical, ethical, or reconstructionist) and stand outside the halakhic authority structure that adjudicates the transformation. Would contest both the authorization claim and the obligation structure. Their distance from the halakhic frame is treated by the authority as confirming their non-standing.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__symbolic_transformation, non_orthodox_jewish_movements, excluded,
    organized, biographical, mobile, national).

% Administer access to the physical site, fund the recognized rabbinic institutions, and enforce the mount restrictions that keep the material option closed. Their authority over the arrangement is territorial and political rather than interpretive; they are constrained by coalition politics and by international and interreligious claims on the site.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__symbolic_transformation, israeli_state_authorities, agenda_setter,
    institutional, generational, constrained, national).

% Document the historical process by which a material rite becomes a liturgical and scholarly one, comparing it with similar transformations in other traditions. Neither collect from nor pay into the arrangement; their analyses are available to every party and authoritative to none.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__symbolic_transformation, comparative_religion_scholars, observer,
    analytical, civilizational, analytical, universal).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(temple_sacrifice_commitment__symbolic_transformation, rabbinic_authority_structure).
narrative_ontology:fixing_cost_class(temple_sacrifice_commitment__symbolic_transformation, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a single transmissible sacred order for a dispersed community across a period when its central material rite is unperformable: it supplies a shared liturgical calendar mapped onto the former offerings, a legal-study curriculum that keeps the corpus alive, and a common benchmark of membership and practice.
% TRANSFER_FUNCTION: Moves time, attention, money, and interpretive authority from the laity and the priestly lineages into the rabbinic institutions, and moves the sacrificial register itself from altar to speech and study, administered by the class that defines the correspondence.
% ABSENT_VOICES: Those who hold the material rite as non-negotiable are outside the halakhic conversation and barred from the site; the priestly lineages have no collective voice in defining what their suspended office now is; women are absent from the decisor bodies that fix the obligation structure; non-Orthodox movements stand outside the authority frame entirely. Each would contest the claim that the transformation is authorized rather than a fait accompli declared by its own administrators.
% DISAPPEARANCE_RATIONALE: If the liturgical instantiation and its authority structure vanished overnight, the daily and festival prayer cycle, the curriculum of the sacrificial orders, the rabbinic institutions, and the calendrical identity of Orthodox communities would all reorganize. Observant Jews would face the question of what to do with a command whose object is unavailable and whose authorized interpreter is gone, and the material-performance movements would gain a live claim. The kernel would remain contested in a different form, but the arrangement built on it would not survive unchanged.
% FOUNDING_PROBLEM: The central material rite of the tradition became unperformable with the destruction of the temple and the dispersion of the priesthood, while the command that established it was held to be eternal and the community still had to remain a community.
% FOUNDING_PROBLEM_CORROBORATION: The rabbinic authority attests that the problem is being answered by the authorized liturgy. Outside that beneficiary set: temple_restoration_advocates attest that the problem is unresolved and the transformation a usurpation; kohanim_lineages attest the suspension of their function; non_orthodox_jewish_movements attest the transformation while denying the authority that claims to have authorized it; comparative_religion_scholars document the historical process by which prayer and study acquired sacrificial valence without adjudicating its authorization. No single party attests both the problem and its solution.
narrative_ontology:disappearance_verdict(temple_sacrifice_commitment__symbolic_transformation, world_rearranges).
narrative_ontology:founding_problem_status(temple_sacrifice_commitment__symbolic_transformation, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(temple_sacrifice_commitment__symbolic_transformation, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(temple_sacrifice_commitment__symbolic_transformation, 'none', 1).
narrative_ontology:epsilon_provenance(temple_sacrifice_commitment__symbolic_transformation, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(temple_sacrifice_commitment__symbolic_transformation_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(temple_sacrifice_commitment__symbolic_transformation, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(temple_sacrifice_commitment__symbolic_transformation_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.52) is moderate: the arrangement demands daily liturgical time, study, and communal funding, and it forecloses the material path, but it also delivers a working practice and identity that participants value. Suppression (0.58) is moderate-high because the material alternative is closed both by halakhic consensus and by state access restrictions. Theater (0.35) is moderate-low: the liturgical correspondence does real work, but a growing share of the activity is re-enactment maintenance. Accessibility collapse (0.55) is middling: the temple path is effectively closed, while many other religious and secular options stay open. Resistance (0.45) is real but fragmented across restoration movements, non-Orthodox movements, and secular exit. The temporal series share one grid (seven points: 0, 200, 500, 900, 1300, 1700, 1950) so every metric is authored at every examined point. Extractiveness rises with institutional thickening. Suppression follows a U-shape: high at consolidation against temple remnants, falling as the transformation became consensus, rising again after the return of sovereignty made the material option politically live.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter's seat, the arrangement is authorized continuity and the liturgy is the fulfilment of an unchanged command. From the material-performance payer's seat, the same structure is an authority declaring its own authorization while barring the alternative it is declaring unauthorized. From the laity's seat, it is a working practice whose costs are diffuse and whose benefits are real. From the priestly lineages' seat, it is a suspension of their office administered by people who are not priests. The engine computes these divergences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The rabbinic authority structure collects authority and material support, so it sits near the beneficiary end despite being the administrator. The observant communities receive the coordination benefit and bear costs, so they sit nearer the middle. Temple restoration advocates, priestly lineages, and women are declared payers: they bear costs with limited exit, so they sit toward the target end, with the restoration advocates most strongly targeted because their exit is identity-locked. Non-Orthodox movements are excluded rather than targeted; the state is a co-administrator whose relation is territorial rather than interpretive; scholars are analytical.
 *
 * MANDATROPHY ANALYSIS:
 *   Two mislabelings are available here and the classification avoids both. Read as pure extraction, the arrangement would lose the real coordination it performs: a dispersed community kept a sacred order transmissible for two millennia without the rite that defined it. Read as pure coordination, it would lose the asymmetric costs: the material-performance holders are barred, the priestly lineages carry restrictions without function, and the obligation structure is fixed by bodies that exclude those who bear it most. If the liturgical function ever vanished while the authority remained, the mandate would be revealed as outlived; the contested status of the founding problem records that this has not been settled either way.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among the four readings of temple_sacrifice_commitment actually sit: in whether the transformation is authorized, in whether non-material practice occupies the commitment at all, or in whether the commitment is merely in suspension?',
    'Compare the readings on the same referent, the standing post-destruction arrangement. Locate each reading''s denial: symbolic_transformation denies suspension, performance_only denies occupation, hybrid_preparatory affirms suspension and preparation, study_as_exercise narrows occupation to study.',
    'If the disagreement is mainly about authorization, the constraint''s classification turns on the authority structure''s extractiveness. If it is about occupation, it turns on whether any non-material practice can instantiate the command, which no metric in this story settles.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'What the four sibling readings actually disagree about.').

omega_variable(
    unauthorized_drift_hypothesis,
    'Is the transformation of sacrifice into prayer and study authorized by the kernel''s own warrant and received chain, or is it drift that the authority structure has declared authorized after the fact?',
    'Historical and textual examination: when the substitution claims arise (prophetic verse, Talmudic derivation, post-destruction liturgical mapping), whether they are derived from the kernel or read back onto it, and whether communal consent was obtained or presumed.',
    'If unauthorized, this reading drifts toward snare characterization with high extractiveness, and the material-performance holders become the central victim set. If authorized, the arrangement is genuine coordination with asymmetric but bounded extraction.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(unauthorized_drift_hypothesis, empirical, 'Authorized transformation versus ex-post authorization of drift.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression of the material-performance path structural (halakhic rulings, state access bans, communal sanctions) or internalized (participants do not even entertain the option as live)?',
    'Post-lifting suppression trajectory: if participation in material-performance programs persists after the external bans and rulings are removed, the suppression was largely structural; if almost nobody moves even when allowed, it was largely internalized.',
    'If internalized, the constraint''s effective suppression is higher than the structural measure suggests, and the exit-option classification for the laity should shift toward identity_locked.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression of the material-performance alternative.').

omega_variable(
    material_restoration_counterfactual,
    'If the altar were restored, would the liturgical instantiation be superseded or retained alongside the material rite?',
    'Halakhic literature on the continuation of the additional service after restoration, and the observed behavior of communities under a restored temple. The tradition''s own statements on whether prayer continues after restoration are mixed.',
    'If superseded, this reading describes a temporary support rather than a permanent redefinition; if retained, it describes a genuine transformation of the command''s form.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(material_restoration_counterfactual, conceptual, 'Whether restoration would supersede or retain the liturgical instantiation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(temple_sacrifice_commitment__symbolic_transformation, 0, 1950).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(temp_tr_t0, temple_sacrifice_commitment__symbolic_transformation, theater_ratio, 0, 0.18).
narrative_ontology:measurement(temp_tr_t200, temple_sacrifice_commitment__symbolic_transformation, theater_ratio, 200, 0.21).
narrative_ontology:measurement(temp_tr_t500, temple_sacrifice_commitment__symbolic_transformation, theater_ratio, 500, 0.24).
narrative_ontology:measurement(temp_tr_t900, temple_sacrifice_commitment__symbolic_transformation, theater_ratio, 900, 0.27).
narrative_ontology:measurement(temp_tr_t1300, temple_sacrifice_commitment__symbolic_transformation, theater_ratio, 1300, 0.3).
narrative_ontology:measurement(temp_tr_t1700, temple_sacrifice_commitment__symbolic_transformation, theater_ratio, 1700, 0.33).
narrative_ontology:measurement(temp_tr_t1950, temple_sacrifice_commitment__symbolic_transformation, theater_ratio, 1950, 0.35).

% Extraction over time
narrative_ontology:measurement(temp_be_t0, temple_sacrifice_commitment__symbolic_transformation, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(temp_be_t200, temple_sacrifice_commitment__symbolic_transformation, base_extractiveness, 200, 0.38).
narrative_ontology:measurement(temp_be_t500, temple_sacrifice_commitment__symbolic_transformation, base_extractiveness, 500, 0.41).
narrative_ontology:measurement(temp_be_t900, temple_sacrifice_commitment__symbolic_transformation, base_extractiveness, 900, 0.44).
narrative_ontology:measurement(temp_be_t1300, temple_sacrifice_commitment__symbolic_transformation, base_extractiveness, 1300, 0.47).
narrative_ontology:measurement(temp_be_t1700, temple_sacrifice_commitment__symbolic_transformation, base_extractiveness, 1700, 0.5).
narrative_ontology:measurement(temp_be_t1950, temple_sacrifice_commitment__symbolic_transformation, base_extractiveness, 1950, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(temp_su_t0, temple_sacrifice_commitment__symbolic_transformation, suppression_requirement, 0, 0.65).
narrative_ontology:measurement(temp_su_t200, temple_sacrifice_commitment__symbolic_transformation, suppression_requirement, 200, 0.6).
narrative_ontology:measurement(temp_su_t500, temple_sacrifice_commitment__symbolic_transformation, suppression_requirement, 500, 0.55).
narrative_ontology:measurement(temp_su_t900, temple_sacrifice_commitment__symbolic_transformation, suppression_requirement, 900, 0.5).
narrative_ontology:measurement(temp_su_t1300, temple_sacrifice_commitment__symbolic_transformation, suppression_requirement, 1300, 0.5).
narrative_ontology:measurement(temp_su_t1700, temple_sacrifice_commitment__symbolic_transformation, suppression_requirement, 1700, 0.45).
narrative_ontology:measurement(temp_su_t1950, temple_sacrifice_commitment__symbolic_transformation, suppression_requirement, 1950, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(temple_sacrifice_commitment__symbolic_transformation, identity_coordination).
narrative_ontology:affects_constraint(temple_sacrifice_commitment__symbolic_transformation, temple_sacrifice_commitment__study_as_exercise).
narrative_ontology:affects_constraint(temple_sacrifice_commitment__symbolic_transformation, temple_sacrifice_commitment__performance_only).
narrative_ontology:affects_constraint(temple_sacrifice_commitment__symbolic_transformation, temple_sacrifice_commitment__hybrid_preparatory).

% DUAL FORMULATION NOTE:
% The four stories are one constraint family: a single kernel read four ways. They share the same referent, the standing post-destruction arrangement, but differ in epsilon, victim sets, and classification. This story is the symbolic_transformation reading; its epsilon is lower than the performance_only reading's would be, because it treats the liturgical arrangement as authorized coordination rather than archival displacement, and higher than a pure-coordination reading would give it, because the interpretive authority that authorizes the transformation is also its principal collector.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

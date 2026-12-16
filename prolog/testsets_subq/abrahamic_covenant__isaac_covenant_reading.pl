% ============================================================================
% CONSTRAINT STORY: abrahamic_covenant__isaac_covenant_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-20
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_abrahamic_covenant__isaac_covenant_reading, []).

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
 *   constraint_id: abrahamic_covenant__isaac_covenant_reading
 *   human_readable: Covenant Transmitted Through Isaac Alone (Genesis 17:19-21)
 *   domain: religious/institutional/interpretive
 *
 * SUMMARY:
 *   Genesis 17 records a covenant established with Abraham and his seed.
 *   Verses 19-21 distinguish Sarah's son from Hagar's: the covenant is
 *   established with Isaac and his seed for an everlasting covenant, while
 *   Ishmael receives blessing, fruitfulness, and a great nation of his own.
 *   This story models one reading of that kernel - the reading that the
 *   covenant is transmitted exclusively through Isaac's line, developed in
 *   rabbinic literature and carried by the institutions of Jewish communal
 *   continuity. Under it, Ishmael's descendants remain genealogically inside
 *   Abraham's household but outside the covenant, and the Islamic claim that
 *   prophecy continues through Ishmael to Muhammad is a rival reading of the
 *   same verses, not a variant of this one. The metrics describe the
 *   reading's operation as an arrangement rather than its self-description:
 *   it coordinates a real transgenerational identity, law, and membership
 *   system, and it excludes identifiable claimants asymmetrically.
 *
 * KEY AGENTS:
 *   - rabbinic_interpretive_authority: agenda setter and secondary beneficiary (institutional/constrained) - administers and transmits the exclusive reading
 *   - covenant_line_heirs: primary beneficiary (organized/identity_locked) - inherits covenant status and communal continuity
 *   - ishmaelite_line_claimants: primary target (organized/constrained) - inside Abraham's household by descent, outside the covenant by this reading
 *   - islamic_prophetic_succession_tradition: secondary target (institutional/identity_locked) - reads the covenant through Ishmael to Muhammad
 *   - christian_supersessionist_claimants: excluded rival claimant (institutional/constrained) - claims the promise is fulfilled in Christ
 *   - critical_biblical_scholarship: analytical observer (analytical/analytical) - supplies the genealogy all claimants cite
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(abrahamic_covenant__isaac_covenant_reading, 0.58).
domain_priors:suppression_score(abrahamic_covenant__isaac_covenant_reading, 0.45).
domain_priors:theater_ratio(abrahamic_covenant__isaac_covenant_reading, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(abrahamic_covenant__isaac_covenant_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(abrahamic_covenant__isaac_covenant_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(abrahamic_covenant__isaac_covenant_reading, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(abrahamic_covenant__isaac_covenant_reading, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(abrahamic_covenant__isaac_covenant_reading, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(abrahamic_covenant__isaac_covenant_reading, tangled_rope).
narrative_ontology:human_readable(abrahamic_covenant__isaac_covenant_reading, "Covenant Transmitted Through Isaac Alone (Genesis 17:19-21)").
narrative_ontology:topic_domain(abrahamic_covenant__isaac_covenant_reading, "religious/institutional/interpretive").

domain_priors:requires_active_enforcement(abrahamic_covenant__isaac_covenant_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(abrahamic_covenant__isaac_covenant_reading, 'ffd0e158-2728-4022-b36f-bbdd70404db6').
narrative_ontology:cs_kernel_codification('ffd0e158-2728-4022-b36f-bbdd70404db6', fixed_text).
narrative_ontology:cs_authority_grounding('ffd0e158-2728-4022-b36f-bbdd70404db6', lineage).
narrative_ontology:cs_interpretation_layer_present('ffd0e158-2728-4022-b36f-bbdd70404db6').
narrative_ontology:cs_reading_relation('ffd0e158-2728-4022-b36f-bbdd70404db6', abrahamic_covenant__ishmael_covenant_reading, forecloses).
narrative_ontology:cs_reading_relation('ffd0e158-2728-4022-b36f-bbdd70404db6', abrahamic_covenant__christian_supersessionist_reading, influences).
narrative_ontology:cs_reading_relation('ffd0e158-2728-4022-b36f-bbdd70404db6', abrahamic_covenant__land_promise_constraint, influences).
narrative_ontology:cs_axiom('ffd0e158-2728-4022-b36f-bbdd70404db6', foundational, covenant_line_isaac_alone).
narrative_ontology:cs_axiom_status(covenant_line_isaac_alone, holdable).
narrative_ontology:cs_axiom_grounding('ffd0e158-2728-4022-b36f-bbdd70404db6', covenant_line_isaac_alone, theological).
narrative_ontology:cs_axiom('ffd0e158-2728-4022-b36f-bbdd70404db6', foundational, ishmael_blessing_distinct_from_covenant).
narrative_ontology:cs_axiom_status(ishmael_blessing_distinct_from_covenant, holdable).
narrative_ontology:cs_axiom_grounding('ffd0e158-2728-4022-b36f-bbdd70404db6', ishmael_blessing_distinct_from_covenant, theological).
narrative_ontology:cs_axiom('ffd0e158-2728-4022-b36f-bbdd70404db6', secondary, descent_channel_defines_membership).
narrative_ontology:cs_axiom_status(descent_channel_defines_membership, holdable).
narrative_ontology:cs_axiom_grounding('ffd0e158-2728-4022-b36f-bbdd70404db6', descent_channel_defines_membership, conventional).
narrative_ontology:cs_reference_frame('ffd0e158-2728-4022-b36f-bbdd70404db6', covenant_election_through_isaac).
narrative_ontology:cs_drift_state('ffd0e158-2728-4022-b36f-bbdd70404db6', contemporary_pluralist_era, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('ffd0e158-2728-4022-b36f-bbdd70404db6', '').
narrative_ontology:cs_kernel_id(abrahamic_covenant__isaac_covenant_reading, abrahamic_covenant).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(abrahamic_covenant__isaac_covenant_reading, covenant_line_heirs).
narrative_ontology:constraint_beneficiary(abrahamic_covenant__isaac_covenant_reading, rabbinic_interpretive_authority).
narrative_ontology:constraint_victim(abrahamic_covenant__isaac_covenant_reading, ishmaelite_line_claimants).
narrative_ontology:constraint_victim(abrahamic_covenant__isaac_covenant_reading, islamic_prophetic_succession_tradition).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Curates and transmits the reading: cites Genesis 17 across midrash, Talmud, and liturgy, administers the conversion, marriage, and circumcision rules that decide who stands inside the covenant line, and derives its standing from being the authorized chain of transmission. It gathers legitimacy from the boundary it polices while carrying the cost of maintaining it.
narrative_ontology:constraint_stakeholder(abrahamic_covenant__isaac_covenant_reading, rabbinic_interpretive_authority, agenda_setter,
    institutional, civilizational, constrained, global).
narrative_ontology:stakeholder_secondary_role(abrahamic_covenant__isaac_covenant_reading, rabbinic_interpretive_authority, beneficiary).

% Inherits covenant status, communal membership, and a transgenerational identity; receives the obligations that accompany the status alongside its protections. Leaving would dissolve a self-conception rather than merely resign a membership, and a history of persecution has fused the identity with survival itself.
narrative_ontology:constraint_stakeholder(abrahamic_covenant__isaac_covenant_reading, covenant_line_heirs, beneficiary,
    organized, civilizational, identity_locked, global).

% Descendants assigned to Ishmael by the text's own genealogy. Genesis grants them blessing, multiplication, and a great nation, but not the covenant. They sit inside Abraham's household by descent and outside the covenant line by this reading, and bear the cost of being defined as the excluded branch. Abandoning the lineage claim is possible only at the price of self-description.
narrative_ontology:constraint_stakeholder(abrahamic_covenant__isaac_covenant_reading, ishmaelite_line_claimants, payer,
    organized, generational, constrained, continental).

% Reads Ishmael as the ancestor of Muhammad and the Abrahamic covenant as continuing through him; experiences the Isaac-exclusive reading as a delegitimation of its Abrahamic claim. The lineage claim is constitutive of its self-understanding, so conceding the exclusive reading would dissolve identity rather than merely settle an argument.
narrative_ontology:constraint_stakeholder(abrahamic_covenant__isaac_covenant_reading, islamic_prophetic_succession_tradition, payer,
    institutional, civilizational, identity_locked, global).

% Claim the Abrahamic promise is fulfilled in Christ and therefore supersedes both the Isaac-line and the Ishmael-line claims; this reading does not admit them to the covenant line. They are outside the conversation between the Jewish and Islamic readings, though historically they held the dominant institutional position in Christendom and turned the same typology against the synagogue.
narrative_ontology:constraint_stakeholder(abrahamic_covenant__isaac_covenant_reading, christian_supersessionist_claimants, excluded,
    institutional, civilizational, constrained, global).

% Analyzes the Genesis text's sources and redaction, the relation of the Isaac and Ishmael traditions, and the history of their interpretation. Collects neither covenant status nor cost from the constraint, but supplies the genealogy that all claimant traditions cite.
narrative_ontology:constraint_stakeholder(abrahamic_covenant__isaac_covenant_reading, critical_biblical_scholarship, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(abrahamic_covenant__isaac_covenant_reading, covenant_line_heirs).
narrative_ontology:fixing_cost_class(abrahamic_covenant__isaac_covenant_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a bounded, transgenerational community with a shared law, calendar, and membership criteria (descent, circumcision, conversion), solving the problem of identity continuity across diaspora and political dissolution without a territorial state.
% TRANSFER_FUNCTION: Moves covenant status, communal membership, and interpretive authority along Isaac's descent channel to the covenant community, while withholding covenant status from Ishmael's descendants, who receive a separate blessing; the same channel transfers legitimacy to the institutions that administer the boundary.
% ABSENT_VOICES: Ishmaelite claimants and Islamic exegetes are present as objects of the reading but outside the conversation that produces it; Christian supersessionists are excluded from its covenant line though they press a rival claim; Sarah and Hagar appear in the text as instruments of the lineage decision rather than parties to it. Critical scholarship speaks from outside the beneficiary set.
% DISAPPEARANCE_RATIONALE: If the exclusive reading vanished overnight, membership criteria, liturgy, conversion procedures, and the polemical relation to Islam and Christianity would reorganize around a different account of Abrahamic descent. The community would not vanish, since it has other anchors, but the arrangement this reading organizes would rearrange, and the rival readings would expand into the space.
% FOUNDING_PROBLEM: How to constitute a stable, bounded community around a promise-line when the founding household contains rival heirs (Isaac and Ishmael) and the community must persist without territory or sovereignty.
% FOUNDING_PROBLEM_CORROBORATION: From outside the beneficiary set: critical biblical scholarship attests the genealogical rivalry inside the text itself (Ishmael's twelve princes and the promise of a great nation in Gen 17:20 and 21:13-18); Islamic exegesis attests continuation through Ishmael; Christian exegesis attests a supersessionist reading. Within the beneficiary set, rabbinic literature attests the exclusive reading. The parties disagree on whether the founding problem is solved (Isaac's line established), redirected (superseded in Christ), or misread (corrected by the Quran).
narrative_ontology:disappearance_verdict(abrahamic_covenant__isaac_covenant_reading, world_rearranges).
narrative_ontology:founding_problem_status(abrahamic_covenant__isaac_covenant_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(abrahamic_covenant__isaac_covenant_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(abrahamic_covenant__isaac_covenant_reading, 'none', 1).
narrative_ontology:epsilon_provenance(abrahamic_covenant__isaac_covenant_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(abrahamic_covenant__isaac_covenant_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(abrahamic_covenant__isaac_covenant_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(abrahamic_covenant__isaac_covenant_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.58) is moderate-high: the arrangement transfers covenant status and communal authority along one descent channel and denies them to another, a genuine asymmetric transfer even though it is largely symbolic rather than material. Suppression (0.45) is the active force needed to hold the boundary - circumcision, marriage rules, conversion procedure, historically excommunication - not physical coercion of outsiders; the suppression series is authored because the record shows a real enforcement-capacity arc: communal enforcement hardening through the medieval period, then relaxing under emancipation and voluntarism. Theater (0.22) is low because the interpretive work is functionally alive, though liturgy and ritual recitation carry performative weight. Accessibility collapse (0.48) is middling: inside the covenant identity alternatives collapse subjectively (exit is identity-dissolving), but the Ishmaelite and supersessionist readings stay widely available in the surrounding world. Resistance (0.52) is real: rival Abrahamic readings actively contest exclusivity. Claim and metrics were authored independently; the engine computes the seats. The measurement series share one grid so every metric is asserted at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the covenant-line seat the reading is a received identity that orders life and is not experienced as extraction at all - d sits near the beneficiary end. From the Ishmaelite claimant seat the same verses are a denial of inheritance carried into centuries of legal and social subordination - d sits near the full-target end, amplified by identity lock. The rabbinic seat is dual: it administers the boundary and derives standing from it, so it is neither pure beneficiary nor pure target. The supersessionist claimant is a rival outside the transfer entirely, and the critical scholar is analytical, collecting neither status nor cost.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: covenant_line_heirs (collect covenant status and communal continuity; identity_locked exit but beneficiary, so d is low) and rabbinic_interpretive_authority (administers and collects legitimacy; d low). Victims: ishmaelite_line_claimants (genealogically included in Abraham's household, excluded from the covenant; constrained exit) and islamic_prophetic_succession_tradition (identity_locked, since the Ishmaelite lineage is constitutive of Islamic self-understanding; d high). Christian supersessionist claimants are neither beneficiaries nor victims of this transfer - they press a rival claim on the same inheritance - and critical scholarship is analytical. No overrides are declared because the beneficiary and victim declarations already separate the seats that share power atoms.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification this reading must not collapse into: pure rope would misdescribe it, because the exclusion is explicit in the text and there are identifiable claimants who bear it - the coordination story does not cover the whole structure, and active enforcement is required. Pure snare would misdescribe it in the other direction, because the community genuinely is coordinated (shared law, calendar, membership) and its participants are net beneficiaries rather than coerced marks. Piton is wrong because the interpretive work is not theatrical: the reading is actively maintained and contested, not an inert residue. Mountain is wrong because it meets organized resistance and has live alternatives. Tangled rope is the honest structural claim: genuine coordination and asymmetric extraction run through the same descent boundary. The mandate question - whether the founding problem of covenant continuity is live, dead, or contested - is answered contested, and the genealogy is corroborated from outside the beneficiary set by source-critical scholarship and by the rival exegetical traditions.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Is the covenant exclusion located in the Genesis text, in the rabbinic interpretive tradition that transmits it, or in the institutional interests of the transmitting authority?',
    'Compare per-reading epsilon and beneficiary sets across the kernel''s sibling readings (ishmael, christian supersessionist, land promise) against source-critical analysis of Gen 17:19-21 and 21:8-21.',
    'If the exclusion is institutional rather than textual, this constraint''s epsilon tracks communal boundary maintenance rather than the verse and should be re-weighted toward the tradition''s own agency; if textual, epsilon is intrinsic to the kernel.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the exclusion lives: text, tradition, or institution.').

omega_variable(
    covenant_vs_blessing_distinction,
    'Does Ishmael''s blessing (twelve princes, a great nation) constitute a genuine covenant, making the Isaac reading a distinction of rank rather than an exclusion?',
    'Comparative exegesis of the berit vocabulary in Gen 17 against Gen 21:13-18 and its usage in the Priestly source.',
    'If Ishmael holds a covenant, the exclusion is interpretive rather than textual and epsilon drops; if only a blessing, epsilon stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(covenant_vs_blessing_distinction, empirical, 'Whether Ishmael''s blessing is a covenant in the text.').

omega_variable(
    identity_lock_degree,
    'Is covenant-line membership identity-locked (constitutive of self) or merely constrained (exit possible at a cost)?',
    'Post-exit trajectories of those who leave the community (apostates, converts out, secularized descendants): does suppression persist after the constraint is removed?',
    'If identity-locked, effective extraction on covenant members is amplified and the Ishmaelite seat sits nearer the full-target end; if constrained, both are damped.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(identity_lock_degree, empirical, 'Whether membership is identity-locked or constrained.').

omega_variable(
    power_inversion_over_interval,
    'Does the Ishmaelite seat''s directionality invert across the interval, as the Islamic tradition moved from an excluded minority to sovereign institutional power while the covenant-line community moved from minority status to emancipation?',
    'Segment the interval and compute directionality per segment; compare medieval dhimmi arrangements with contemporary sovereign states.',
    'If the seat''s power inverts, a single-snapshot d misstates effective extraction across the interval and segment-wise classification is needed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(power_inversion_over_interval, empirical, 'Whether the seats'' power relations invert across three millennia.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(abrahamic_covenant__isaac_covenant_reading, 0, 3000).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(abra_tr_t0, abrahamic_covenant__isaac_covenant_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(abra_tr_t500, abrahamic_covenant__isaac_covenant_reading, theater_ratio, 500, 0.15).
narrative_ontology:measurement(abra_tr_t1000, abrahamic_covenant__isaac_covenant_reading, theater_ratio, 1000, 0.18).
narrative_ontology:measurement(abra_tr_t1500, abrahamic_covenant__isaac_covenant_reading, theater_ratio, 1500, 0.22).
narrative_ontology:measurement(abra_tr_t2000, abrahamic_covenant__isaac_covenant_reading, theater_ratio, 2000, 0.25).
narrative_ontology:measurement(abra_tr_t2500, abrahamic_covenant__isaac_covenant_reading, theater_ratio, 2500, 0.26).
narrative_ontology:measurement(abra_tr_t3000, abrahamic_covenant__isaac_covenant_reading, theater_ratio, 3000, 0.22).

% Extraction over time
narrative_ontology:measurement(abra_be_t0, abrahamic_covenant__isaac_covenant_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(abra_be_t500, abrahamic_covenant__isaac_covenant_reading, base_extractiveness, 500, 0.5).
narrative_ontology:measurement(abra_be_t1000, abrahamic_covenant__isaac_covenant_reading, base_extractiveness, 1000, 0.58).
narrative_ontology:measurement(abra_be_t1500, abrahamic_covenant__isaac_covenant_reading, base_extractiveness, 1500, 0.62).
narrative_ontology:measurement(abra_be_t2000, abrahamic_covenant__isaac_covenant_reading, base_extractiveness, 2000, 0.6).
narrative_ontology:measurement(abra_be_t2500, abrahamic_covenant__isaac_covenant_reading, base_extractiveness, 2500, 0.55).
narrative_ontology:measurement(abra_be_t3000, abrahamic_covenant__isaac_covenant_reading, base_extractiveness, 3000, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(abra_su_t0, abrahamic_covenant__isaac_covenant_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(abra_su_t500, abrahamic_covenant__isaac_covenant_reading, suppression_requirement, 500, 0.42).
narrative_ontology:measurement(abra_su_t1000, abrahamic_covenant__isaac_covenant_reading, suppression_requirement, 1000, 0.52).
narrative_ontology:measurement(abra_su_t1500, abrahamic_covenant__isaac_covenant_reading, suppression_requirement, 1500, 0.6).
narrative_ontology:measurement(abra_su_t2000, abrahamic_covenant__isaac_covenant_reading, suppression_requirement, 2000, 0.55).
narrative_ontology:measurement(abra_su_t2500, abrahamic_covenant__isaac_covenant_reading, suppression_requirement, 2500, 0.4).
narrative_ontology:measurement(abra_su_t3000, abrahamic_covenant__isaac_covenant_reading, suppression_requirement, 3000, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(abrahamic_covenant__isaac_covenant_reading, identity_coordination).
narrative_ontology:affects_constraint(abrahamic_covenant__isaac_covenant_reading, abrahamic_covenant__ishmael_covenant_reading).
narrative_ontology:affects_constraint(abrahamic_covenant__isaac_covenant_reading, abrahamic_covenant__christian_supersessionist_reading).
narrative_ontology:affects_constraint(abrahamic_covenant__isaac_covenant_reading, land_promise_constraint).

% DUAL FORMULATION NOTE:
% The Abrahamic covenant kernel decomposes into readings that share the Genesis text but differ in epsilon: the Isaac-exclusive reading models descent-based covenant with a victim set of Ishmaelite and Islamic claimants; the Ishmaelite reading inverts the beneficiary set; the supersessionist reading displaces the Isaac line itself; the land-promise reading centers the territorial grant. They are linked as a family rather than merged because their epsilon values, beneficiary sets, and failure modes differ.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

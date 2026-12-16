% ============================================================================
% CONSTRAINT STORY: plural_marriage_mandate__endogenous_reinterpretation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_plural_marriage_mandate__endogenous_reinterpretation_reading, []).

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
 *   constraint_id: plural_marriage_mandate__endogenous_reinterpretation_reading
 *   human_readable: 1890 Manifesto: Prophetic Suspension of Plural Marriage
 *   domain: religious/institutional
 *
 * SUMMARY:
 *   On 25 September 1890, Wilford Woodruff issued a statement that Latter-day
 *   Saints had ceased contracting plural marriages. Congress had criminalized
 *   polygamous cohabitation, disfranchised its practitioners, dissolved the
 *   church corporation, and placed its property in receivership; the church's
 *   temples, missionary work, and legal existence were at stake. This file is
 *   one reading of the plural_marriage_mandate kernel: the
 *   endogenous_reinterpretation_reading holds that the suspension was genuine
 *   prophetic reinterpretation - God disclosing that the temporal practice
 *   should stop while the eternal doctrine of D&C 132 remained - undertaken
 *   to preserve the church's salvific mission. The story models the
 *   constraint that reading instantiates: a covenant community coordinated by
 *   a shared authoritative interpretation, with the institutional center and
 *   compliant members as beneficiaries and plural households and
 *   fundamentalist adherents bearing the costs. It does not adjudicate the
 *   kernel; the sibling readings instantiate different constraints from the
 *   same events.
 *
 * KEY AGENTS:
 *   - latter_day_saint_church_institution: agenda setter and beneficiary (institutional/constrained) - administers the suspension and collects legal standing, property, and mission capacity
 *   - prophetic_leadership: agenda setter (institutional/constrained) - announces and defends the reinterpretation
 *   - mainstream_saints: beneficiary and payer (moderate/identity_locked) - receive ordinances and carry marital conformity
 *   - plural_wives_and_children: payer (powerless/identity_locked) - lose public standing and material claims
 *   - fundamentalist_adherents: payer (powerless/constrained) - excommunicated for maintaining the original reading
 *   - united_states_federal_authorities: agenda setter of the coercive environment (institutional/mobile) - prosecute, then verify compliance
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(plural_marriage_mandate__endogenous_reinterpretation_reading, 0.4).
domain_priors:suppression_score(plural_marriage_mandate__endogenous_reinterpretation_reading, 0.45).
domain_priors:theater_ratio(plural_marriage_mandate__endogenous_reinterpretation_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(plural_marriage_mandate__endogenous_reinterpretation_reading, extractiveness, 0.4).
narrative_ontology:constraint_metric(plural_marriage_mandate__endogenous_reinterpretation_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(plural_marriage_mandate__endogenous_reinterpretation_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(plural_marriage_mandate__endogenous_reinterpretation_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(plural_marriage_mandate__endogenous_reinterpretation_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(plural_marriage_mandate__endogenous_reinterpretation_reading, rope).
narrative_ontology:human_readable(plural_marriage_mandate__endogenous_reinterpretation_reading, "1890 Manifesto: Prophetic Suspension of Plural Marriage").
narrative_ontology:topic_domain(plural_marriage_mandate__endogenous_reinterpretation_reading, "religious/institutional").

domain_priors:requires_active_enforcement(plural_marriage_mandate__endogenous_reinterpretation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(plural_marriage_mandate__endogenous_reinterpretation_reading, '0ca698f4-3056-4958-8a83-07e960939e14').
narrative_ontology:cs_kernel_codification('0ca698f4-3056-4958-8a83-07e960939e14', fixed_text).
narrative_ontology:cs_authority_grounding('0ca698f4-3056-4958-8a83-07e960939e14', lineage).
narrative_ontology:cs_interpretation_layer_present('0ca698f4-3056-4958-8a83-07e960939e14').
narrative_ontology:cs_reading_relation('0ca698f4-3056-4958-8a83-07e960939e14', plural_marriage_mandate__exogenous_override_reading, coexists_with).
narrative_ontology:cs_reading_relation('0ca698f4-3056-4958-8a83-07e960939e14', plural_marriage_mandate__institutional_pragmatism_reading, influences).
narrative_ontology:cs_axiom('0ca698f4-3056-4958-8a83-07e960939e14', foundational, prophetic_suspension_preserves_eternal_doctrine).
narrative_ontology:cs_axiom_status(prophetic_suspension_preserves_eternal_doctrine, holdable).
narrative_ontology:cs_axiom_grounding('0ca698f4-3056-4958-8a83-07e960939e14', prophetic_suspension_preserves_eternal_doctrine, theological).
narrative_ontology:cs_axiom('0ca698f4-3056-4958-8a83-07e960939e14', foundational, salvific_mission_justifies_temporal_suspension).
narrative_ontology:cs_axiom_status(salvific_mission_justifies_temporal_suspension, holdable).
narrative_ontology:cs_axiom_grounding('0ca698f4-3056-4958-8a83-07e960939e14', salvific_mission_justifies_temporal_suspension, instrumental).
narrative_ontology:cs_reference_frame('0ca698f4-3056-4958-8a83-07e960939e14', prophetic_authority_over_temporal_practice).
narrative_ontology:cs_drift_state('0ca698f4-3056-4958-8a83-07e960939e14', contemporary_historiography, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('0ca698f4-3056-4958-8a83-07e960939e14', '').
narrative_ontology:cs_kernel_id(plural_marriage_mandate__endogenous_reinterpretation_reading, plural_marriage_mandate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(plural_marriage_mandate__endogenous_reinterpretation_reading, latter_day_saint_church_institution).
narrative_ontology:constraint_beneficiary(plural_marriage_mandate__endogenous_reinterpretation_reading, mainstream_saints).
narrative_ontology:constraint_victim(plural_marriage_mandate__endogenous_reinterpretation_reading, plural_wives_and_children).
narrative_ontology:constraint_victim(plural_marriage_mandate__endogenous_reinterpretation_reading, fundamentalist_adherents).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(plural_marriage_mandate__endogenous_reinterpretation_reading, mainstream_saints).
narrative_ontology:constraint_vindicates(plural_marriage_mandate__endogenous_reinterpretation_reading, continuing_revelation_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The First Presidency and Quorum of the Twelve issue and administer the suspension: they frame it as a revelatory directive, then enforce it through temple recommend interviews, membership councils, and excommunication. The institution collects what the suspension buys - legal standing, retained property, open temples, and a mission that can operate outside the United States. Its exit from the old practice was not free: federal statutes, escheat, and the imprisonment of its officers bounded what it could do, and openly continuing plural marriage threatened the institutional existence it is charged with preserving.
narrative_ontology:constraint_stakeholder(plural_marriage_mandate__endogenous_reinterpretation_reading, latter_day_saint_church_institution, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(plural_marriage_mandate__endogenous_reinterpretation_reading, latter_day_saint_church_institution, beneficiary).

% Wilford Woodruff and his successors hold the office that announces the reinterpretation and bears its doctrinal weight: they must reconcile D&C 132, which sanctions plural marriage eternally, with the Manifesto's temporal suspension, and defend that reconciliation against members who read it as apostasy. Their claim is that revelation, not federal power, closed the practice; their exposure is that the documentary record shows them weighing legal ruin in the same months.
narrative_ontology:constraint_stakeholder(plural_marriage_mandate__endogenous_reinterpretation_reading, prophetic_leadership, agenda_setter,
    institutional, generational, constrained, global).

% Ordinary members receive the Manifesto through the same channel as any other directive: they sustain it by uplifted hand, enter the temple, and raise families under a monogamous norm that now carries social acceptance. They also pay: women who entered plural households under prophetic sanction are left in ambiguous marital status, men lose the option of additional sealings, and every member's standing depends on conformity judged by local leaders. Leaving means forfeiting ordinances they believe are salvific, which is why exit is not practically available.
narrative_ontology:constraint_stakeholder(plural_marriage_mandate__endogenous_reinterpretation_reading, mainstream_saints, beneficiary,
    moderate, biographical, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(plural_marriage_mandate__endogenous_reinterpretation_reading, mainstream_saints, payer).

% Women sealed to husbands under an authority that had declared the sealing eternal find the public legitimacy of their households withdrawn by that same authority. Their material support is uncertain, their social standing becomes a liability, and their children's status depends on how the institution records the sealings. Their identity is fused with the covenant: leaving would forfeit the very exaltation they entered plural marriage to secure.
narrative_ontology:constraint_stakeholder(plural_marriage_mandate__endogenous_reinterpretation_reading, plural_wives_and_children, payer,
    powerless, biographical, identity_locked, regional).

% Members and communities who maintain that D&C 132 remains in force and that the Manifesto was a capitulation continue plural marriage under their own authority. They are excommunicated, their children are barred from ordinances, their property and custody are exposed, and they face state prosecution for cohabitation. They can leave their communities or leave their practice, but both exits are costly: one abandons salvation as they understand it, the other abandons community.
narrative_ontology:constraint_stakeholder(plural_marriage_mandate__endogenous_reinterpretation_reading, fundamentalist_adherents, payer,
    powerless, generational, constrained, regional).

% Congress, the courts, and Utah territorial officials prosecute the standing arrangement: the Edmunds and Edmunds-Tucker Acts criminalize cohabitation, disfranchise polygamists, dissolve the church corporation, and place its property in receivership. After 1890 they shift to verifying compliance, negotiating over property restoration, and eventually admitting Utah as a state. They collect a resolved conflict and a conforming territory, and they can choose how hard to press - which is why their pressure is a variable the church must read.
narrative_ontology:constraint_stakeholder(plural_marriage_mandate__endogenous_reinterpretation_reading, united_states_federal_authorities, agenda_setter,
    institutional, generational, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(plural_marriage_mandate__endogenous_reinterpretation_reading, latter_day_saint_church_institution).
narrative_ontology:fixing_cost_class(plural_marriage_mandate__endogenous_reinterpretation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies one authoritative interpretation of a contested marriage mandate for a global covenant community, so that members can share ordinances, sealings, and a common moral order without each household adjudicating for itself whether an eternal doctrine requires an illegal practice.
% TRANSFER_FUNCTION: Transfers marital legitimacy, property, and standing: plural wives' public claim on household status passes into the institution's legal standing; fundamentalists' membership, temple access, and community standing pass to the institutional center; compliant members transfer tithing and conformity and receive ordinances and communal identity.
% ABSENT_VOICES: Plural wives and children whose households were dissolved by the directive, and fundamentalist adherents who maintained the original reading, are not present when the Manifesto is framed, sustained, or interpreted. They would argue that the cost of the church's survival is being assigned to them, and that the doctrine retained in D&C 132 is the measure by which the suspension should be judged. Also absent are the dead, whose sealings are administered by proxy.
% DISAPPEARANCE_RATIONALE: Utah's legal settlement, the church's property, its temple work, and its global missionary presence were all organized around the suspension; if it vanished overnight, federal prosecution would resume, plural households would regain public legitimacy, the disciplinary basis for fundamentalist excommunication would disappear, and the institutional center would lose the boundary between covenant membership and dissent.
% FOUNDING_PROBLEM: A covenant community held that plural marriage was eternally required for exaltation while the surrounding state criminalized it and threatened to dissolve the church; the institution needed a way to preserve its saving ordinances and its mission without losing its legal existence.
% FOUNDING_PROBLEM_CORROBORATION: The institutional leadership attests that the problem was the conflict between doctrine and law and that revelation resolved it. Federal statutes, court records, and the trusteeship of church property attest the coercive half from outside the benefiting parties. Fundamentalist communities attest from outside the institution that the doctrine has not been resolved but only suppressed. No source outside the leadership attests to the revelation itself; that claim rests on the prophet's statement and the sustaining vote.
narrative_ontology:disappearance_verdict(plural_marriage_mandate__endogenous_reinterpretation_reading, world_rearranges).
narrative_ontology:founding_problem_status(plural_marriage_mandate__endogenous_reinterpretation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(plural_marriage_mandate__endogenous_reinterpretation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(plural_marriage_mandate__endogenous_reinterpretation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(plural_marriage_mandate__endogenous_reinterpretation_reading, 0.4, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(plural_marriage_mandate__endogenous_reinterpretation_reading_tests).
:- end_tests(plural_marriage_mandate__endogenous_reinterpretation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.40: the suspension's material and status costs fall on identifiable parties while its gains are institutional. Suppression is 0.45 - real but non-violent after 1890: membership councils, temple recommend withholding, and excommunication, layered on continuing federal prosecution of cohabitation. Theater is 0.35 because sanctioned plural sealings continued after the Manifesto until the 1904 second manifesto, so the public monogamy norm was partly performed while the doctrine was retained. Accessibility collapse is 0.50: exit from the covenant is formally available but identity-costly, and exit into fundamentalism is actively suppressed. Resistance is 0.40, from fundamentalist communities and dissenting members. The claimed type is rope because from this reading's own structure the constraint's function is coordination around an authoritative interpretation; the metrics are authored independently and are not tuned to that claim, so per-seat computation may diverge - that divergence is the measurement.
 *
 * PERSPECTIVAL GAP:
 *   The institutional and prophetic seats experience the Manifesto as a costly but successful coordination move that preserved temples, property, and mission. The plural wives' seat experiences the same directive as a withdrawal of legitimacy and support by the authority that had promised eternal exaltation. The fundamentalist seat experiences it as apostasy enforced by discipline. The federal seat experiences it as compliance delivered. Same events, four structural positions - which is why the constraint is classified per seat rather than once.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries - the institutional center and compliant members - sit toward the low-d end: the constraint subsidizes their standing and access. Victims - plural households and fundamentalists - sit toward the high-d end: the same structure costs them standing, community, and material claims, and their exit is identity-locked or constrained rather than mobile. Federal authorities are neither: they collect compliance but bear no covenant cost, so their directionality is near symmetric with a slight beneficiary tilt.
 *
 * MANDATROPHY ANALYSIS:
 *   The retained doctrine creates two opposite mislabel risks. One is to read the post-Manifesto arrangement as a piton - a vestigial mandate maintained theatrically - which the theater series and the continued sealing practice partially support but the continuing temple and sealing function contradicts. The other is to read the whole regime as a snare, which would erase the genuine coordination: members really do share ordinances and a moral order through this structure. Keeping the claim and the metrics independent, and holding the covenant-discipline-versus-extraction question in an omega rather than resolving it by fiat, lets the engine's per-seat computation locate where coordination ends and extraction begins.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    revelation_causation,
    'Did the 1890 Manifesto originate in revelation that was then ratified, or was it a political decision narrated as revelation after the fact?',
    'Compare the dating of Woodruff''s diary entries and the September 1890 meeting records against the sequence of federal pressure, including the 1890 Supreme Court decision upholding disincorporation, and check whether the doctrinal content - temporal suspension rather than abolition - appears in the earliest accounts.',
    'If the decision preceded and the revelation account followed, this reading''s core premise fails and the constraint shifts toward the exogenous override or institutional pragmatism readings; if the doctrinal content appears earliest, the endogenous reading gains support.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(revelation_causation, empirical, 'Causal ordering of revelation and political decision in the 1890 Manifesto.').

omega_variable(
    covenant_discipline_or_extraction,
    'Is the post-Manifesto disciplinary regime covenant maintenance that members accept, or asymmetric extraction that shifts the cost of institutional survival onto plural wives and fundamentalists?',
    'Track material support to plural households, the distribution of excommunications, and the sealing asymmetry - men may be sealed to multiple women, women may not be sealed to multiple men - across the interval.',
    'If the costs concentrate on parties who never consented to the reinterpretation and receive no compensating ordinance, the constraint computes as tangled rope or snare at those seats; if the discipline is symmetric and consensual, rope holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(covenant_discipline_or_extraction, empirical, 'Whether post-Manifesto discipline is covenant maintenance or asymmetric extraction.').

omega_variable(
    post_manifesto_practice,
    'How much plural marriage continued with leadership sanction after 1890, and what does that imply about the Manifesto''s status as a temporal suspension?',
    'Examine records of new plural sealings authorized between 1890 and 1904, including in Canada and Mexico, together with the 1904 second manifesto and the Senate hearings on Reed Smoot.',
    'Extensive sanctioned continuation supports the reading''s claim that doctrine was retained while practice was suspended, but raises the theater ratio; if the continuation was unauthorized, the enforcement record is stronger and the theater ratio lower.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(post_manifesto_practice, empirical, 'Scale and authorization of post-Manifesto plural marriages.').

omega_variable(
    kernel_reading_frame,
    'Where is the disagreement among the readings of the plural_marriage_mandate kernel located?',
    'Compare this reading with the exogenous_override and institutional_pragmatism readings on the same structural elements: the causal source of the Manifesto, the status of D&C 132 after 1890, and the beneficiary and victim assignment.',
    'The readings agree on the events and differ on causal and legitimacy structure; this constraint''s classification is valid only as one reading, never as a verdict on the kernel.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_frame, conceptual, 'Committer-frame omega: this is one reading of the plural_marriage_mandate kernel, not the kernel itself.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(plural_marriage_mandate__endogenous_reinterpretation_reading, 1890, 1910).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(plur_tr_t1890, plural_marriage_mandate__endogenous_reinterpretation_reading, theater_ratio, 1890, 0.45).
narrative_ontology:measurement(plur_tr_t1893, plural_marriage_mandate__endogenous_reinterpretation_reading, theater_ratio, 1893, 0.48).
narrative_ontology:measurement(plur_tr_t1896, plural_marriage_mandate__endogenous_reinterpretation_reading, theater_ratio, 1896, 0.44).
narrative_ontology:measurement(plur_tr_t1900, plural_marriage_mandate__endogenous_reinterpretation_reading, theater_ratio, 1900, 0.42).
narrative_ontology:measurement(plur_tr_t1904, plural_marriage_mandate__endogenous_reinterpretation_reading, theater_ratio, 1904, 0.35).
narrative_ontology:measurement(plur_tr_t1907, plural_marriage_mandate__endogenous_reinterpretation_reading, theater_ratio, 1907, 0.38).
narrative_ontology:measurement(plur_tr_t1910, plural_marriage_mandate__endogenous_reinterpretation_reading, theater_ratio, 1910, 0.35).

% Extraction over time
narrative_ontology:measurement(plur_be_t1890, plural_marriage_mandate__endogenous_reinterpretation_reading, base_extractiveness, 1890, 0.5).
narrative_ontology:measurement(plur_be_t1893, plural_marriage_mandate__endogenous_reinterpretation_reading, base_extractiveness, 1893, 0.46).
narrative_ontology:measurement(plur_be_t1896, plural_marriage_mandate__endogenous_reinterpretation_reading, base_extractiveness, 1896, 0.42).
narrative_ontology:measurement(plur_be_t1900, plural_marriage_mandate__endogenous_reinterpretation_reading, base_extractiveness, 1900, 0.42).
narrative_ontology:measurement(plur_be_t1904, plural_marriage_mandate__endogenous_reinterpretation_reading, base_extractiveness, 1904, 0.44).
narrative_ontology:measurement(plur_be_t1907, plural_marriage_mandate__endogenous_reinterpretation_reading, base_extractiveness, 1907, 0.42).
narrative_ontology:measurement(plur_be_t1910, plural_marriage_mandate__endogenous_reinterpretation_reading, base_extractiveness, 1910, 0.4).

% Suppression requirement over time
narrative_ontology:measurement(plur_su_t1890, plural_marriage_mandate__endogenous_reinterpretation_reading, suppression_requirement, 1890, 0.5).
narrative_ontology:measurement(plur_su_t1893, plural_marriage_mandate__endogenous_reinterpretation_reading, suppression_requirement, 1893, 0.45).
narrative_ontology:measurement(plur_su_t1896, plural_marriage_mandate__endogenous_reinterpretation_reading, suppression_requirement, 1896, 0.4).
narrative_ontology:measurement(plur_su_t1900, plural_marriage_mandate__endogenous_reinterpretation_reading, suppression_requirement, 1900, 0.42).
narrative_ontology:measurement(plur_su_t1904, plural_marriage_mandate__endogenous_reinterpretation_reading, suppression_requirement, 1904, 0.48).
narrative_ontology:measurement(plur_su_t1907, plural_marriage_mandate__endogenous_reinterpretation_reading, suppression_requirement, 1907, 0.46).
narrative_ontology:measurement(plur_su_t1910, plural_marriage_mandate__endogenous_reinterpretation_reading, suppression_requirement, 1910, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(plural_marriage_mandate__endogenous_reinterpretation_reading, identity_coordination).
narrative_ontology:affects_constraint(plural_marriage_mandate__endogenous_reinterpretation_reading, plural_marriage_mandate__exogenous_override_reading).
narrative_ontology:affects_constraint(plural_marriage_mandate__endogenous_reinterpretation_reading, plural_marriage_mandate__institutional_pragmatism_reading).

% DUAL FORMULATION NOTE:
% The plural_marriage_mandate kernel decomposes into three readings that share the same events and differ in the causal and legitimacy structure they attribute to the 1890 Manifesto. This reading treats the suspension as endogenous prophetic reinterpretation with doctrinal continuity; the exogenous override reading locates the cause outside the institution; the institutional pragmatism reading treats the revelation narrative as legitimating cover. They are separate constraints because the same observable record yields different structural accounts of who acted and why.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

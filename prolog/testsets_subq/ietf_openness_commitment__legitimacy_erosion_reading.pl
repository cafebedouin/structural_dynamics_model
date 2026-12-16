% ============================================================================
% CONSTRAINT STORY: ietf_openness_commitment__legitimacy_erosion_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ietf_openness_commitment__legitimacy_erosion_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: ietf_openness_commitment__legitimacy_erosion_reading
 *   human_readable: IETF Rough Consensus Process as Legitimacy-Extraction Mechanism
 *   domain: technology governance / internet standards / institutional economics
 *
 * SUMMARY:
 *   The IETF sets internet standards by rough consensus: open mailing lists,
 *   no voting, no membership fee, chairs who judge whether objections are
 *   sustained, and appeals up through the IESG to the LLC board. This
 *   constraint is the legitimacy_erosion_reading of the
 *   ietf_openness_commitment kernel. It holds that the consensus mechanism
 *   itself is contested and vulnerable to organized capture despite those
 *   safeguards: well-resourced vendors can staff every working group, draft
 *   most documents, and supply many chairs, and procedural legitimacy then
 *   ratifies outcomes that serve the participants who could afford to be
 *   present. The epsilon referent is the standing arrangement as it operates,
 *   not a reformed alternative. The reading does not deny that usable
 *   standards are produced; it denies that production is the whole function.
 *
 * KEY AGENTS:
 *   - well_resourced_vendor_bloc: Primary beneficiary (powerful/mobile) - collects legitimacy ratification and standards outcomes aligned with its product lines
 *   - working_group_chairs: Agenda setter (organized/constrained) - judges consensus with no vote to count
 *   - iesg_area_directors: Agenda setter (institutional/constrained) - approves documents, appoints chairs, hears appeals
 *   - ietf_llc_board: Observer / oversight (institutional/analytical) - legal and administrative integrity, final appeal
 *   - unaffiliated_participants: Primary target (powerless/constrained) - bears the cost of documents they did not write
 *   - open_source_implementers: Secondary target (moderate/constrained) - must implement whatever is published
 *   - end_users_of_internet_protocols: Excluded seat (powerless/trapped) - bears consequences, has no voice
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ietf_openness_commitment__legitimacy_erosion_reading, 0.72).
domain_priors:suppression_score(ietf_openness_commitment__legitimacy_erosion_reading, 0.55).
domain_priors:theater_ratio(ietf_openness_commitment__legitimacy_erosion_reading, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ietf_openness_commitment__legitimacy_erosion_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(ietf_openness_commitment__legitimacy_erosion_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(ietf_openness_commitment__legitimacy_erosion_reading, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ietf_openness_commitment__legitimacy_erosion_reading, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(ietf_openness_commitment__legitimacy_erosion_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ietf_openness_commitment__legitimacy_erosion_reading, tangled_rope).
narrative_ontology:human_readable(ietf_openness_commitment__legitimacy_erosion_reading, "IETF Rough Consensus Process as Legitimacy-Extraction Mechanism").
narrative_ontology:topic_domain(ietf_openness_commitment__legitimacy_erosion_reading, "technology governance / internet standards / institutional economics").

domain_priors:requires_active_enforcement(ietf_openness_commitment__legitimacy_erosion_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ietf_openness_commitment__legitimacy_erosion_reading, '0ae1b8a6-59f3-4769-9a79-be0e78a8fd62').
narrative_ontology:cs_kernel_codification('0ae1b8a6-59f3-4769-9a79-be0e78a8fd62', formalized).
narrative_ontology:cs_authority_grounding('0ae1b8a6-59f3-4769-9a79-be0e78a8fd62', extraction).
narrative_ontology:cs_interpretation_layer_present('0ae1b8a6-59f3-4769-9a79-be0e78a8fd62').
narrative_ontology:cs_reading_relation('0ae1b8a6-59f3-4769-9a79-be0e78a8fd62', ietf_openness_commitment__commons_stewardship_reading, coexists_with).
narrative_ontology:cs_reading_relation('0ae1b8a6-59f3-4769-9a79-be0e78a8fd62', ietf_openness_commitment__capture_substrate_reading, influences).
narrative_ontology:cs_axiom('0ae1b8a6-59f3-4769-9a79-be0e78a8fd62', foundational, rough_consensus_capturable_despite_safeguards).
narrative_ontology:cs_axiom_status(rough_consensus_capturable_despite_safeguards, holdable).
narrative_ontology:cs_axiom_grounding('0ae1b8a6-59f3-4769-9a79-be0e78a8fd62', rough_consensus_capturable_despite_safeguards, empirically_contingent).
narrative_ontology:cs_axiom('0ae1b8a6-59f3-4769-9a79-be0e78a8fd62', secondary, consensus_credibility_is_a_held_in_trust_commons).
narrative_ontology:cs_axiom_status(consensus_credibility_is_a_held_in_trust_commons, holdable).
narrative_ontology:cs_axiom_grounding('0ae1b8a6-59f3-4769-9a79-be0e78a8fd62', consensus_credibility_is_a_held_in_trust_commons, deontological).
narrative_ontology:cs_reference_frame('0ae1b8a6-59f3-4769-9a79-be0e78a8fd62', rough_consensus_running_code_norm).
narrative_ontology:cs_drift_state('0ae1b8a6-59f3-4769-9a79-be0e78a8fd62', contemporary, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('0ae1b8a6-59f3-4769-9a79-be0e78a8fd62', '').
narrative_ontology:cs_kernel_id(ietf_openness_commitment__legitimacy_erosion_reading, ietf_openness_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ietf_openness_commitment__legitimacy_erosion_reading, well_resourced_vendor_bloc).
narrative_ontology:constraint_victim(ietf_openness_commitment__legitimacy_erosion_reading, unaffiliated_participants).
narrative_ontology:constraint_victim(ietf_openness_commitment__legitimacy_erosion_reading, open_source_implementers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Employs many of the engineers who write drafts and chair working groups, hosts meetings, and funds fellowships, so it can keep people in every room and on every list. It does not run the process, but the standards that emerge tend to fit its product lines, and it can afford IPR counsel and multi-year appeals. Its exit is easy: if a standard goes against it, it can still ship a de facto alternative.
narrative_ontology:constraint_stakeholder(ietf_openness_commitment__legitimacy_erosion_reading, well_resourced_vendor_bloc, beneficiary,
    powerful, generational, mobile, global).

% Judge whether rough consensus exists. There is no vote to count, so the chair decides when a document is ready and whether an objection is sustained. Chairs are volunteers who usually hold jobs at the same companies that participate most, and the pool of people with time to chair is drawn from employers who can spare them. They absorb the blame for contested calls.
narrative_ontology:constraint_stakeholder(ietf_openness_commitment__legitimacy_erosion_reading, working_group_chairs, agenda_setter,
    organized, biographical, constrained, global).

% Approve or reject documents, appoint chairs, and hear the first appeals. They are accountable to the community through the nominations process, but the pool of eligible nominees comes from the same participant base. They carry a heavy review load and own the judgment that a published standard represents community consent.
narrative_ontology:constraint_stakeholder(ietf_openness_commitment__legitimacy_erosion_reading, iesg_area_directors, agenda_setter,
    institutional, generational, constrained, global).

% Oversees the legal, financial, and administrative side and hears the last appeal. It can change process rules when the community reaches consensus to do so, but it is charged with the institution's legal integrity rather than the technical legitimacy of any particular consensus call.
narrative_ontology:constraint_stakeholder(ietf_openness_commitment__legitimacy_erosion_reading, ietf_llc_board, observer,
    institutional, generational, analytical, national).

% Self-funded volunteers. They read the lists on their own time, cannot attend every interim, and fall behind on document volume. Their sustained objections can be judged unpersuasive by a chair who works for a company with an interest in the outcome. Leaving means giving up on standards they depend on.
narrative_ontology:constraint_stakeholder(ietf_openness_commitment__legitimacy_erosion_reading, unaffiliated_participants, payer,
    powerless, biographical, constrained, global).

% Must implement whatever the process publishes. Their interoperability interest is the main practical check on the process, but they have no formal weight beyond the list, and network effects bind them to the resulting registries. They can fork or implement alternatives, at the cost of not interoperating.
narrative_ontology:constraint_stakeholder(ietf_openness_commitment__legitimacy_erosion_reading, open_source_implementers, payer,
    moderate, biographical, constrained, global).

% Live with the consequences of protocol choices (privacy, security, market structure) but have no seat in the discussion. Their interests appear only when someone else chooses to carry them. Exit is not available: they cannot opt out of the internet's shared protocols.
narrative_ontology:constraint_stakeholder(ietf_openness_commitment__legitimacy_erosion_reading, end_users_of_internet_protocols, excluded,
    powerless, generational, trapped, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ietf_openness_commitment__legitimacy_erosion_reading, well_resourced_vendor_bloc).
narrative_ontology:fixing_cost_class(ietf_openness_commitment__legitimacy_erosion_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Produces shared, royalty-free technical specifications that independent implementers can adopt without permission, by aggregating expertise from anyone on an open mailing list and publishing one authoritative text per protocol; it also administers shared registries and an IPR-disclosure process so that the internet does not fragment into incompatible private dialects.
% TRANSFER_FUNCTION: Moves procedural legitimacy (the presumption that a published standard expresses the internet community's will rather than a faction's) from the participant commons to the well-resourced factions whose engineers author most texts and chair most groups; alongside it, moves volunteer engineering labor into documents that resourced implementers ship first, and allocates implementation advantage to whoever can staff every working group.
% ABSENT_VOICES: End users, who bear privacy, security, and market consequences, have no seat. Self-funded participants outside the main employer ecosystem cannot sustain presence across interims and mailing-list volume. Dissenters whose sustained objections were judged unpersuasive often leave rather than appeal. They would object that rough consensus is declared rather than measured.
% DISAPPEARANCE_RATIONALE: If the rough consensus mechanism vanished overnight, the mailing lists, working groups, RFC publication, and registry administration would have to reorganize; standards would be set by de facto vendor dominance or other standards bodies, interoperability would shift toward whatever the largest implementers ship, and the legitimacy claim that a standard is open and permissionless would lose its institutional carrier. The mechanism's outputs are widely adopted, so many arrangements depend on it.
% FOUNDING_PROBLEM: How to produce interoperable internet standards without a royalty-bearing gatekeeper, given that no one is obliged to adopt them: aggregate voluntary technical expertise across competing organizations and publish specifications that any implementer can adopt.
% FOUNDING_PROBLEM_CORROBORATION: The IETF's own process documents and leadership attest the founding problem is live: security, privacy, and interoperability still need a neutral forum. Outside the benefiting parties, open-source implementers who must ship the resulting protocols and academic analysts of standards capture attest that the interoperability problem is substantially solved and that the process now mainly allocates who gets to define the terms. No beneficiary-independent source attests that the mechanism currently functions exactly as designed.
narrative_ontology:disappearance_verdict(ietf_openness_commitment__legitimacy_erosion_reading, world_rearranges).
narrative_ontology:founding_problem_status(ietf_openness_commitment__legitimacy_erosion_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ietf_openness_commitment__legitimacy_erosion_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ietf_openness_commitment__legitimacy_erosion_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ietf_openness_commitment__legitimacy_erosion_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ietf_openness_commitment__legitimacy_erosion_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ietf_openness_commitment__legitimacy_erosion_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ietf_openness_commitment__legitimacy_erosion_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.72) because the mechanism converts participation into authority over shared technical infrastructure while the costs fall on those without employer support; it is not maximal because the outputs remain public, royalty-free, and adoptable by outsiders. Suppression (0.55) is procedural rather than coercive: sustained objections can be judged unpersuasive, appeals consume years, and meeting schedules exclude self-funded participants. Theater (0.52) rises over the interval as transparency and appeal machinery grows while authorship and chairing concentrate. Accessibility collapse (0.48) is moderate: alternative standards bodies and de facto open-source implementations exist, but network effects keep implementers bound to the IETF's registries. Resistance (0.55) is real: dissent on lists, appeals, and external critique. The claimed type is tangled_rope because a genuine coordination function (one interoperable standard) and asymmetric extraction (credibility taken by resourced factions) operate through the same structure; if the coordination output were merely cover, the constraint would be a snare. The metrics are authored independently of the claim.
 *
 * PERSPECTIVAL GAP:
 *   From the vendor bloc's seat the process is civic participation plus technical leadership; from the unaffiliated participant's seat the same process looks like a ratification machine whose consensus calls arrive after the text is written. Chairs experience themselves as neutral judges of dissent, while dissenters experience the same judgment as the decision. The engine computes these seats separately from the structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The vendor bloc is declared a beneficiary: it collects the legitimacy of a published standard and can sustain presence everywhere, so its d sits near the beneficiary end. Unaffiliated participants and open-source implementers are declared victims: they bear the cost of documents they did not write and cannot outlast, so their d sits near the target end, modulated by constrained exit. IESG members and the LLC board are neither declared: the one override (institutional, d=0.4) records that the administrative seats depend on the mechanism's credibility while their composition is drawn from the same resourced ecosystem, so a neutral derivation would overstate their distance from the beneficiaries. Chairs (organized power) sit near symmetric: they administer the judgment but also absorb its legitimacy risk, with employment ties pulling them toward the beneficiary side.
 *
 * MANDATROPHY ANALYSIS:
 *   The mechanism's founding mandate is to produce interoperable standards without gatekeepers. The mandate is not dead: standards are still produced and adopted. But the ratification function has partly outlived the deliberative function it was meant to serve: documents arrive largely written, consensus calls ratify them, and appeals rarely reverse. That is not a piton, because the coordination output remains real and the safeguards are not purely theatrical; it is a tangled rope whose extraction is concentrated in the credibility commons. The founding-problem status (contested) with disappearance verdict world_rearranges is a live dispute rather than the dead-mandate zombie signature: the arrangement is load-bearing even if its justification has drifted.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_legitimacy_erosion,
    'This constraint is one reading of the ietf_openness_commitment kernel: is the rough consensus mechanism''s legitimacy produced by genuine open deliberation, or extracted from a credibility commons by organized factions? The sibling readings (commons_stewardship_reading, capture_substrate_reading) answer differently.',
    'Compare the three readings'' predictions on the same evidence: employment and authorship distributions of document editors, chair appointment paths, appeal outcomes, and whether objections from unaffiliated participants are sustained at the same rate as objections from resourced participants.',
    'If legitimacy is produced rather than extracted, this reading collapses toward the commons_stewardship reading; if extraction dominates, the capture_substrate reading''s gatekeeping account is confirmed and the mechanism is a snare rather than a tangled rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_legitimacy_erosion, conceptual, 'Kernel location: legitimacy produced versus extracted across the three readings.').

omega_variable(
    vendor_expertise_vs_capture,
    'Is the well-resourced bloc''s dominance explained by genuine technical labor and expertise, or by resource-enabled agenda control?',
    'Measure document authorship share against implementation-market share; test whether working-group outcomes systematically favor the employers of chairs and editors; compare with standards bodies that cap employer concentration.',
    'If expertise explains it, extractiveness is lower and the coordination component larger; if agenda control explains it, the constraint is closer to a snare with credibility as the victim.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(vendor_expertise_vs_capture, empirical, 'Whether vendor dominance is expertise or capture.').

omega_variable(
    consensus_judgment_measurability,
    'Rough consensus is judged, not counted: does chair judgment aggregate dissent or suppress it?',
    'Audit sustained-objection decisions against the objector''s affiliation and against later implementation outcomes; compare with recorded dissent registries or voting experiments.',
    'If judgment suppresses dissent, suppression is higher than authored and the safeguards are theater; if it aggregates, suppression is lower and the mechanism is closer to a rope.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(consensus_judgment_measurability, conceptual, 'Whether unmeasured consensus judgment aggregates or suppresses dissent.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ietf_openness_commitment__legitimacy_erosion_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ietf_tr_t0, ietf_openness_commitment__legitimacy_erosion_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(ietf_tr_t6, ietf_openness_commitment__legitimacy_erosion_reading, theater_ratio, 6, 0.26).
narrative_ontology:measurement(ietf_tr_t12, ietf_openness_commitment__legitimacy_erosion_reading, theater_ratio, 12, 0.33).
narrative_ontology:measurement(ietf_tr_t18, ietf_openness_commitment__legitimacy_erosion_reading, theater_ratio, 18, 0.4).
narrative_ontology:measurement(ietf_tr_t24, ietf_openness_commitment__legitimacy_erosion_reading, theater_ratio, 24, 0.46).
narrative_ontology:measurement(ietf_tr_t30, ietf_openness_commitment__legitimacy_erosion_reading, theater_ratio, 30, 0.52).

% Extraction over time
narrative_ontology:measurement(ietf_be_t0, ietf_openness_commitment__legitimacy_erosion_reading, base_extractiveness, 0, 0.48).
narrative_ontology:measurement(ietf_be_t6, ietf_openness_commitment__legitimacy_erosion_reading, base_extractiveness, 6, 0.54).
narrative_ontology:measurement(ietf_be_t12, ietf_openness_commitment__legitimacy_erosion_reading, base_extractiveness, 12, 0.6).
narrative_ontology:measurement(ietf_be_t18, ietf_openness_commitment__legitimacy_erosion_reading, base_extractiveness, 18, 0.65).
narrative_ontology:measurement(ietf_be_t24, ietf_openness_commitment__legitimacy_erosion_reading, base_extractiveness, 24, 0.69).
narrative_ontology:measurement(ietf_be_t30, ietf_openness_commitment__legitimacy_erosion_reading, base_extractiveness, 30, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(ietf_su_t0, ietf_openness_commitment__legitimacy_erosion_reading, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(ietf_su_t6, ietf_openness_commitment__legitimacy_erosion_reading, suppression_requirement, 6, 0.41).
narrative_ontology:measurement(ietf_su_t12, ietf_openness_commitment__legitimacy_erosion_reading, suppression_requirement, 12, 0.45).
narrative_ontology:measurement(ietf_su_t18, ietf_openness_commitment__legitimacy_erosion_reading, suppression_requirement, 18, 0.48).
narrative_ontology:measurement(ietf_su_t24, ietf_openness_commitment__legitimacy_erosion_reading, suppression_requirement, 24, 0.52).
narrative_ontology:measurement(ietf_su_t30, ietf_openness_commitment__legitimacy_erosion_reading, suppression_requirement, 30, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ietf_openness_commitment__legitimacy_erosion_reading, information_standard).
narrative_ontology:affects_constraint(ietf_openness_commitment__legitimacy_erosion_reading, ietf_openness_commitment__commons_stewardship_reading).
narrative_ontology:affects_constraint(ietf_openness_commitment__legitimacy_erosion_reading, ietf_openness_commitment__capture_substrate_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the ietf_openness_commitment kernel: three readings of one persisting commitment, each a separate constraint with its own epsilon. This reading (legitimacy_erosion) treats the consensus mechanism's credibility as the extracted good; commons_stewardship treats the openness commitment as public interoperability infrastructure; capture_substrate treats the process as a coordination substrate that converts resource advantage into encoded gatekeeping. The readings share a referent (the standing IETF consensus arrangement) but disagree on what it produces and for whom, so they are linked rather than merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(ietf_openness_commitment__legitimacy_erosion_reading, institutional, 0.4).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

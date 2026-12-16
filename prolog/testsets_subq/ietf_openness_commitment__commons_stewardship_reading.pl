% ============================================================================
% CONSTRAINT STORY: ietf_openness_commitment__commons_stewardship_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ietf_openness_commitment__commons_stewardship_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: ietf_openness_commitment__commons_stewardship_reading
 *   human_readable: IETF Open Standards Process as Public Interoperability Infrastructure
 *   domain: technology_governance/internet_standards/institutional_economics
 *
 * SUMMARY:
 *   The IETF standards process is a commitment whose kernel is openness:
 *   anyone may participate, and the specification it produces is publicly
 *   documented and implementable without permission. This story instantiates
 *   the commons_stewardship_reading of that kernel: the commitment as public
 *   infrastructure that preserves interoperability for every implementer,
 *   large or small. The reading does not deny that participation is costly
 *   and unevenly funded; it holds that the artifact remains non-excludable
 *   and that the constraint it imposes runs symmetrically toward
 *   interoperability rather than toward any implementer's advantage. The same
 *   kernel has other readings: capture_substrate_reading treats the process
 *   as a coordination substrate where resource advantage becomes encoded
 *   gatekeeping, and legitimacy_erosion_reading treats rough consensus itself
 *   as contested and vulnerable despite procedural safeguards. Each reading
 *   is a separate constraint with its own epsilon over the same referent (the
 *   standing arrangement): this reading authors epsilon of 0.18 because it
 *   scores the arrangement by what the artifact excludes, while a capture
 *   reading would author materially higher extraction because it scores the
 *   same process by whose agenda prevails. The readings are linked by
 *   reading_relations, not merged.
 *
 * KEY AGENTS:
 *   - ietf_leadership: agenda setter (institutional/constrained) - administers the process, approves standards, charters groups; no revenue capture
 *   - working_group_chairs: agenda setter (organized/constrained) - judge rough consensus and shape what reaches the agenda
 *   - large_vendor_implementers: beneficiary (powerful/mobile) - receive the non-excludable specification and can shape it; can exit to proprietary work or other consortia
 *   - independent_implementers: beneficiary (moderate/constrained) - implement from the text, cannot sustain attendance, bear conformance costs
 *   - internet_end_users: beneficiary (moderate/constrained) - receive interoperability and bear downstream protocol effects without a seat
 *   - volunteer_contributors: payer (moderate/mobile) - supply drafts and review; receive reputation and influence
 *   - resource_constrained_participants: excluded (powerless/constrained) - implement but cannot attend; their objections arrive late or not at all
 *   - internet_historians: analytical observer (analytical/analytical) - outside corroboration of the founding problem and of the process's self-account
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ietf_openness_commitment__commons_stewardship_reading, 0.18).
domain_priors:suppression_score(ietf_openness_commitment__commons_stewardship_reading, 0.2).
domain_priors:theater_ratio(ietf_openness_commitment__commons_stewardship_reading, 0.25).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ietf_openness_commitment__commons_stewardship_reading, extractiveness, 0.18).
narrative_ontology:constraint_metric(ietf_openness_commitment__commons_stewardship_reading, suppression_requirement, 0.2).
narrative_ontology:constraint_metric(ietf_openness_commitment__commons_stewardship_reading, theater_ratio, 0.25).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ietf_openness_commitment__commons_stewardship_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(ietf_openness_commitment__commons_stewardship_reading, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ietf_openness_commitment__commons_stewardship_reading, rope).
narrative_ontology:human_readable(ietf_openness_commitment__commons_stewardship_reading, "IETF Open Standards Process as Public Interoperability Infrastructure").
narrative_ontology:topic_domain(ietf_openness_commitment__commons_stewardship_reading, "technology_governance/internet_standards/institutional_economics").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ietf_openness_commitment__commons_stewardship_reading, 'd36b34e0-fd73-45c1-83ba-444045bd6a17').
narrative_ontology:cs_kernel_codification('d36b34e0-fd73-45c1-83ba-444045bd6a17', formalized).
narrative_ontology:cs_authority_grounding('d36b34e0-fd73-45c1-83ba-444045bd6a17', practice).
narrative_ontology:cs_interpretation_layer_present('d36b34e0-fd73-45c1-83ba-444045bd6a17').
narrative_ontology:cs_reading_relation('d36b34e0-fd73-45c1-83ba-444045bd6a17', ietf_openness_commitment__capture_substrate_reading, coexists_with).
narrative_ontology:cs_reading_relation('d36b34e0-fd73-45c1-83ba-444045bd6a17', ietf_openness_commitment__legitimacy_erosion_reading, influences).
narrative_ontology:cs_axiom('d36b34e0-fd73-45c1-83ba-444045bd6a17', foundational, specification_value_is_non_excludable).
narrative_ontology:cs_axiom_status(specification_value_is_non_excludable, holdable).
narrative_ontology:cs_axiom_grounding('d36b34e0-fd73-45c1-83ba-444045bd6a17', specification_value_is_non_excludable, empirically_contingent).
narrative_ontology:cs_axiom('d36b34e0-fd73-45c1-83ba-444045bd6a17', foundational, open_participation_grounds_legitimacy).
narrative_ontology:cs_axiom_status(open_participation_grounds_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('d36b34e0-fd73-45c1-83ba-444045bd6a17', open_participation_grounds_legitimacy, conventional).
narrative_ontology:cs_reference_frame('d36b34e0-fd73-45c1-83ba-444045bd6a17', open_standards_as_public_infrastructure).
narrative_ontology:cs_drift_state('d36b34e0-fd73-45c1-83ba-444045bd6a17', contemporary_2025, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('d36b34e0-fd73-45c1-83ba-444045bd6a17', '').
narrative_ontology:cs_kernel_id(ietf_openness_commitment__commons_stewardship_reading, ietf_openness_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ietf_openness_commitment__commons_stewardship_reading, large_vendor_implementers).
narrative_ontology:constraint_beneficiary(ietf_openness_commitment__commons_stewardship_reading, independent_implementers).
narrative_ontology:constraint_beneficiary(ietf_openness_commitment__commons_stewardship_reading, internet_end_users).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(ietf_openness_commitment__commons_stewardship_reading, volunteer_contributors).
narrative_ontology:constraint_victim(ietf_openness_commitment__commons_stewardship_reading, large_vendor_implementers).
narrative_ontology:constraint_victim(ietf_openness_commitment__commons_stewardship_reading, independent_implementers).
narrative_ontology:constraint_victim(ietf_openness_commitment__commons_stewardship_reading, volunteer_contributors).
narrative_ontology:constraint_vindicates(ietf_openness_commitment__commons_stewardship_reading, rough_consensus_principle).
narrative_ontology:constraint_vindicates(ietf_openness_commitment__commons_stewardship_reading, running_code_principle).
narrative_ontology:constraint_vindicates(ietf_openness_commitment__commons_stewardship_reading, nonproprietary_specification_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Approves standards-track documents, charters working groups, appoints chairs, and manages the secretariat and the standards development organization's finances. Positions are unpaid and accountable to the participant community through appeals, recalls, and re-appointment. The leadership sets the agenda for what can become a standard but does not collect revenue from implementers. Exit looks like stepping down or being recalled, not losing a livelihood.
narrative_ontology:constraint_stakeholder(ietf_openness_commitment__commons_stewardship_reading, ietf_leadership, agenda_setter,
    institutional, generational, constrained, global).

% Judge whether rough consensus exists in a working group, schedule the discussion, and decide when a draft is ready for review. They are drawn from the same participant pool, funded by their employers or themselves, and can be replaced when their groups lose confidence. Their power is procedural: they shape what reaches the agenda and what stalls.
narrative_ontology:constraint_stakeholder(ietf_openness_commitment__commons_stewardship_reading, working_group_chairs, agenda_setter,
    organized, biographical, constrained, global).

% Ship protocol implementations in products at scale and can fund sustained participation, multiple standards-body strategies, and legal review. They receive the same non-excludable specification as everyone else but have early sight of it and greater influence over its direction. Exit is real: they can ship proprietary extensions, join another consortium, or interoperate through gateways if a standard does not suit them.
narrative_ontology:constraint_stakeholder(ietf_openness_commitment__commons_stewardship_reading, large_vendor_implementers, beneficiary,
    powerful, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(ietf_openness_commitment__commons_stewardship_reading, large_vendor_implementers, payer).

% Small companies, open-source projects, and individual developers who implement from the published text to reach users. They depend on interoperability for market access and cannot usually sustain meeting attendance, so they learn about decisions after they are made. They bear conformance and re-implementation costs. Exit means leaving the interoperable network or reverse-engineering what large implementations actually do.
narrative_ontology:constraint_stakeholder(ietf_openness_commitment__commons_stewardship_reading, independent_implementers, beneficiary,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(ietf_openness_commitment__commons_stewardship_reading, independent_implementers, payer).

% Use the products built on the standards and receive the resulting interoperability, addressing stability, and security properties. They have no direct seat in the process and bear the effects of protocol choices, such as privacy defaults, metadata exposure, and lock-in, as costs that arrive after adoption. Their exit is choosing among products, not among protocols.
narrative_ontology:constraint_stakeholder(ietf_openness_commitment__commons_stewardship_reading, internet_end_users, beneficiary,
    moderate, biographical, constrained, global).

% Individual engineers and researchers who write drafts, review documents, and argue positions on mailing lists. They give labor and attention and receive reputation, technical influence, and a professional network. They can leave at any time, though leaving forfeits the influence they have accumulated.
narrative_ontology:constraint_stakeholder(ietf_openness_commitment__commons_stewardship_reading, volunteer_contributors, payer,
    moderate, biographical, mobile, global).
narrative_ontology:stakeholder_secondary_role(ietf_openness_commitment__commons_stewardship_reading, volunteer_contributors, beneficiary).

% Engineers, researchers, and implementers, often in low-resource settings, non-English-speaking regions, or distant time zones, who implement the standards but cannot attend meetings or sustain mailing-list participation. Their objections reach the agenda late or not at all. They are not seated where consensus is judged, and their absence makes consensus look broader than it is.
narrative_ontology:constraint_stakeholder(ietf_openness_commitment__commons_stewardship_reading, resource_constrained_participants, excluded,
    powerless, biographical, constrained, global).

% Study the process from archival records, interviews, and deployment data. They neither collect from nor pay into the constraint. Their work is the outside check on the story the process tells about itself, including whether the founding problem is still live.
narrative_ontology:constraint_stakeholder(ietf_openness_commitment__commons_stewardship_reading, internet_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ietf_openness_commitment__commons_stewardship_reading, diffuse).
narrative_ontology:fixing_cost_class(ietf_openness_commitment__commons_stewardship_reading, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Stable, publicly documented protocol specifications and registries let independently built systems exchange traffic without bilateral negotiation or a single owner: implementers agree on wire formats, semantics, and assigned numbers once, and every implementation can then interoperate with every other.
% TRANSFER_FUNCTION: Moves engineering labor, review attention, and implementation experience from participants into a shared public specification, and distributes the resulting interoperability to every implementer and user. There is no significant monetary transfer: the specification is non-excludable, so benefits are not rationed by the process.
% ABSENT_VOICES: Implementers who cannot afford meeting fees, travel, or the right time zone; users of the affected networks; and future implementers who inherit the protocols without a seat. Civil-society and accessibility advocates are largely outside the working-group process. If present, they would object to participation asymmetry and to protocol choices with diffuse downstream effects, not to the openness of the output.
% DISAPPEARANCE_RATIONALE: Protocol evolution would fall to vendor consortia, proprietary ecosystems, or bilateral interconnection agreements. Independent implementers would need permission or reverse engineering to interoperate, registries would fragment, and the addressing, routing, mail, and transport layers would reorganize around whoever owned the remaining specifications. The internet's ability to interconnect without a central owner is the arrangement that would have to be rebuilt.
% FOUNDING_PROBLEM: Independently developed computer systems needed to exchange traffic without a single owner dictating the protocol, and any solution had to be implementable by parties that did not trust each other or share a vendor.
% FOUNDING_PROBLEM_CORROBORATION: IETF participants and leadership attest it from inside the process, which by itself would be a self-serving account. Outside the benefiting set: internet historians document the interoperability problem from archival evidence; independent open-source implementations built solely from the published text attest that the specification is sufficient; and the two sibling readings of this kernel, capture_substrate_reading and legitimacy_erosion_reading, agree the problem is live while disputing whether the process serves it fairly. No party argues the founding problem is dead.
narrative_ontology:disappearance_verdict(ietf_openness_commitment__commons_stewardship_reading, world_rearranges).
narrative_ontology:founding_problem_status(ietf_openness_commitment__commons_stewardship_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ietf_openness_commitment__commons_stewardship_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ietf_openness_commitment__commons_stewardship_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ietf_openness_commitment__commons_stewardship_reading, 0.18, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ietf_openness_commitment__commons_stewardship_reading_tests).
:- end_tests(ietf_openness_commitment__commons_stewardship_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics were authored as descriptive judgments of how the arrangement operates from this reading's seat, independent of the claimed type. Extractiveness 0.18: the process takes labor, review, and conformance effort but does not ration the output, and no seat collects a transfer from another. Suppression 0.20: participation is voluntary, several standards venues and proprietary ecosystems exist, and the pressure to conform is network-effect gravity rather than coercion. Theater ratio 0.25: the rituals of consensus calls, last calls, and appeals mostly track real disagreement and real implementation experience, though document overhead has grown since the 1990s. Accessibility collapse 0.45: once an implementer understands the landscape, leaving the shared protocol is costly but possible, so alternatives are only partly collapsed. Resistance 0.30: implementers resist by not implementing, by shipping extensions, and by disputing consensus, and participants appeal chair decisions. The measurement series run on one shared grid (1992, 1998, 2004, 2010, 2016, 2022, 2025) for both tracked metrics: extractiveness drifts upward slowly as professionalization and IPR review add overhead, and the theater ratio rises with process formalization before flattening. The claimed type is rope, authored from the reading's structural account, and the metrics were not tuned to it; a reading that found the process captured would author higher extraction and suppression, and the engine would compute a different type. Gain flow is recorded as diffuse because the interoperability produced is non-excludable and no seat captures it, and fixing cost as cheap because the identified defects are procedural remedies available to leadership, such as fee waivers, remote participation, and time-zone rotation, whose cost is low relative to the benefit of broader input; if the fix required redistributing agenda power, the honest rating would be prohibitive, which is the capture reading's position.
 *
 * PERSPECTIVAL GAP:
 *   Seats compute differently. From ietf_leadership the process is scarce volunteer attention administered for a public good, with no revenue to capture. From independent_implementers the same process is a stream of conformance requirements delivered without a seat at the table. From large_vendor_implementers it is one venue among several where their engineers already have early sight and voice. From resource_constrained_participants the room is elsewhere entirely. The engine computes per-seat classifications from power and exit; this reading predicts that all seats receive the same non-excludable artifact even where their influence over it differs sharply.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the implementers and users who receive the non-excludable specification: large vendors sit nearest the beneficiary end (mobile exit, high influence), independent implementers sit higher (constrained exit, conformance costs without voice), and end users sit higher still in cost terms while receiving the same good. Payers are the contributors who supply labor: volunteer contributors sit near the middle because their costs buy reputation and influence. Resource-constrained participants sit highest: they bear conformance costs without a voice. Leadership sits near the middle: gatekeeping power without revenue capture. These are structural relationships, not moral rankings; the declarations feed the engine's directionality derivation and no override is needed.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem, interoperability without a central owner, is live, so this is not a mandatrophy: the process is still doing the work it was built for. The theater ratio is below the range where maintenance is mostly performance, and the low extraction means the coordination account is not a cover for rent. What would change the verdict: if the founding problem were solved elsewhere and the process persisted, diffuse gains plus rising ceremony would make it a piton; if a class converted participation into encoded exclusion, it would be a snare behind a coordination story. The sibling readings press exactly those cases, which is why they are separate constraints rather than parameters of this one.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'Which reading of the IETF openness commitment does the evidence support: commons stewardship, capture substrate, or legitimacy erosion?',
    'Compare each reading''s predictions against measured participation-to-influence ratios, implementation-outcome distributions, and licensing terms. This story is the commons_stewardship_reading of kernel ietf_openness_commitment; the sibling readings are separate constraints with their own epsilon values over the same referent.',
    'If capture evidence dominates, the constraint reclassifies toward tangled_rope or snare with a named beneficiary; if erosion evidence dominates, toward a degraded or scaffold-like profile. This reading claims rope with low extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Committer-axis uncertainty: which kernel reading the evidence favors.').

omega_variable(
    beneficiary_class_existence,
    'Is there a structural beneficiary class that captures the gains of the standards process, or are the benefits symmetric and non-excludable?',
    'Measure the correlation between participation resources (employer funding, meeting attendance, draft authorship) and agenda outcomes, alongside the distribution of implementation market share and patent licensing terms.',
    'If one class systematically converts participation into encoded advantage, this reading fails and capture_substrate_reading is favored: the constraint becomes tangled_rope with a named beneficiary and victims among excluded implementers.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_class_existence, empirical, 'Whether the reading''s no-beneficiary-class claim holds.').

omega_variable(
    participation_asymmetry_scope,
    'How much of the measured low extraction reflects genuine symmetry rather than the exclusion of would-be participants from the measurement itself?',
    'Compare draft authorship, meeting attendance, and dissent records across employer size and funding; survey implementers who never attend.',
    'If the excluded seat is large, suppression and extraction are understated, accessibility collapse rises, and the constraint moves toward the capture reading.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(participation_asymmetry_scope, empirical, 'Whether the absence of victims is real or an artifact of who is counted.').

omega_variable(
    ipr_encumbrance_effect,
    'Do patent disclosures and licensing commitments keep the specification non-excludable for all implementers, or do they reintroduce exclusion for smaller implementers?',
    'Audit IPR disclosures for adopted standards and the licensing terms actually obtained by small implementers; compare royalty-free outcomes with RAND-only outcomes.',
    'Substantial encumbrance would raise extraction for independent_implementers and contradict the non-excludable-output axiom, moving the reading toward capture_substrate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ipr_encumbrance_effect, empirical, 'Whether formal openness survives IPR encumbrance.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ietf_openness_commitment__commons_stewardship_reading, 1992, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ietf_tr_t1992, ietf_openness_commitment__commons_stewardship_reading, theater_ratio, 1992, 0.1).
narrative_ontology:measurement(ietf_tr_t1998, ietf_openness_commitment__commons_stewardship_reading, theater_ratio, 1998, 0.14).
narrative_ontology:measurement(ietf_tr_t2004, ietf_openness_commitment__commons_stewardship_reading, theater_ratio, 2004, 0.18).
narrative_ontology:measurement(ietf_tr_t2010, ietf_openness_commitment__commons_stewardship_reading, theater_ratio, 2010, 0.22).
narrative_ontology:measurement(ietf_tr_t2016, ietf_openness_commitment__commons_stewardship_reading, theater_ratio, 2016, 0.24).
narrative_ontology:measurement(ietf_tr_t2022, ietf_openness_commitment__commons_stewardship_reading, theater_ratio, 2022, 0.26).
narrative_ontology:measurement(ietf_tr_t2025, ietf_openness_commitment__commons_stewardship_reading, theater_ratio, 2025, 0.25).

% Extraction over time
narrative_ontology:measurement(ietf_be_t1992, ietf_openness_commitment__commons_stewardship_reading, base_extractiveness, 1992, 0.1).
narrative_ontology:measurement(ietf_be_t1998, ietf_openness_commitment__commons_stewardship_reading, base_extractiveness, 1998, 0.11).
narrative_ontology:measurement(ietf_be_t2004, ietf_openness_commitment__commons_stewardship_reading, base_extractiveness, 2004, 0.13).
narrative_ontology:measurement(ietf_be_t2010, ietf_openness_commitment__commons_stewardship_reading, base_extractiveness, 2010, 0.15).
narrative_ontology:measurement(ietf_be_t2016, ietf_openness_commitment__commons_stewardship_reading, base_extractiveness, 2016, 0.16).
narrative_ontology:measurement(ietf_be_t2022, ietf_openness_commitment__commons_stewardship_reading, base_extractiveness, 2022, 0.18).
narrative_ontology:measurement(ietf_be_t2025, ietf_openness_commitment__commons_stewardship_reading, base_extractiveness, 2025, 0.18).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(ietf_openness_commitment__commons_stewardship_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ietf_openness_commitment__commons_stewardship_reading, information_standard).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

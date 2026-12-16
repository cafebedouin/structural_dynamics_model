% ============================================================================
% CONSTRAINT STORY: speech_harm_boundary__absolutist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_speech_harm_boundary__absolutist_reading, []).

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
 *   constraint_id: speech_harm_boundary__absolutist_reading
 *   human_readable: Near-Absolute Speech Protection with an Extremely High Harm-Override Threshold
 *   domain: constitutional_law/communication_ethics
 *
 * SUMMARY:
 *   This constraint is the absolutist reading of the speech-harm boundary:
 *   expression is protected near-absolutely, and the threshold at which
 *   demonstrated harm overrides that protection is set extremely high. The
 *   unprotected set is correspondingly narrow and harm-shaped (incitement,
 *   true threats, defamation, obscenity). Structurally the rule is a
 *   constitutional governance mechanism administered by courts, and it does
 *   two things at once: it removes the state's power to punish expression for
 *   its content, which is a genuine coordination function, and it reallocates
 *   the costs of harmful speech from the state and the speaker onto the
 *   people the speech targets, which is asymmetric extraction concentrated on
 *   parties who are usually not in the courtroom. The rule is maintained by
 *   active judicial enforcement against legislatures, not by the absence of
 *   alternatives. This story is one reading of the speech_harm_boundary
 *   kernel and does not average over its siblings: the harm_balancing reading
 *   would lower the override threshold and generalize proportionality, and
 *   the dignity reading would make personhood-denying speech categorically
 *   unprotected. The disagreement is located at the threshold and at the
 *   shape of the unprotected set.
 *
 * KEY AGENTS:
 *   - apex_court: agenda setter (institutional/constrained) - administers the boundary and defines the narrow exceptions
 *   - media_institutions: beneficiary (powerful/mobile) - largest reach, repeat litigant, converts the subsidy into influence
 *   - dissident_speakers: beneficiary (powerless/constrained) - protected against the state, without reach
 *   - targets_of_harmful_speech: payer (powerless/constrained) - bears harms, usually absent from the litigation
 *   - targeted_minority_communities: payer (powerless/trapped) - recurring object of protected degradation, no remedy path
 *   - comparative_human_rights_bodies: analytical observer (institutional/analytical) - external counter-analysis
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(speech_harm_boundary__absolutist_reading, 0.55).
domain_priors:suppression_score(speech_harm_boundary__absolutist_reading, 0.42).
domain_priors:theater_ratio(speech_harm_boundary__absolutist_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(speech_harm_boundary__absolutist_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(speech_harm_boundary__absolutist_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(speech_harm_boundary__absolutist_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(speech_harm_boundary__absolutist_reading, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(speech_harm_boundary__absolutist_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(speech_harm_boundary__absolutist_reading, tangled_rope).
narrative_ontology:human_readable(speech_harm_boundary__absolutist_reading, "Near-Absolute Speech Protection with an Extremely High Harm-Override Threshold").
narrative_ontology:topic_domain(speech_harm_boundary__absolutist_reading, "constitutional_law/communication_ethics").

domain_priors:requires_active_enforcement(speech_harm_boundary__absolutist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(speech_harm_boundary__absolutist_reading, '109e89aa-b9b7-45c3-abf9-0b92f8e95a85').
narrative_ontology:cs_kernel_codification('109e89aa-b9b7-45c3-abf9-0b92f8e95a85', fixed_text).
narrative_ontology:cs_authority_grounding('109e89aa-b9b7-45c3-abf9-0b92f8e95a85', lineage).
narrative_ontology:cs_interpretation_layer_present('109e89aa-b9b7-45c3-abf9-0b92f8e95a85').
narrative_ontology:cs_reading_relation('109e89aa-b9b7-45c3-abf9-0b92f8e95a85', speech_harm_boundary__harm_balancing_reading, coexists_with).
narrative_ontology:cs_reading_relation('109e89aa-b9b7-45c3-abf9-0b92f8e95a85', speech_harm_boundary__dignity_reading, influences).
narrative_ontology:cs_axiom('109e89aa-b9b7-45c3-abf9-0b92f8e95a85', foundational, content_discrimination_presumptively_void).
narrative_ontology:cs_axiom_status(content_discrimination_presumptively_void, holdable).
narrative_ontology:cs_axiom_grounding('109e89aa-b9b7-45c3-abf9-0b92f8e95a85', content_discrimination_presumptively_void, deontological).
narrative_ontology:cs_axiom('109e89aa-b9b7-45c3-abf9-0b92f8e95a85', secondary, harm_override_requires_imminent_specific_danger).
narrative_ontology:cs_axiom_status(harm_override_requires_imminent_specific_danger, holdable).
narrative_ontology:cs_axiom_grounding('109e89aa-b9b7-45c3-abf9-0b92f8e95a85', harm_override_requires_imminent_specific_danger, instrumental).
narrative_ontology:cs_reference_frame('109e89aa-b9b7-45c3-abf9-0b92f8e95a85', near_absolute_protection_framework).
narrative_ontology:cs_drift_state('109e89aa-b9b7-45c3-abf9-0b92f8e95a85', contemporary_platform_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('109e89aa-b9b7-45c3-abf9-0b92f8e95a85', '').
narrative_ontology:cs_kernel_id(speech_harm_boundary__absolutist_reading, speech_harm_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(speech_harm_boundary__absolutist_reading, media_institutions).
narrative_ontology:constraint_beneficiary(speech_harm_boundary__absolutist_reading, dissident_speakers).
narrative_ontology:constraint_victim(speech_harm_boundary__absolutist_reading, targets_of_harmful_speech).
narrative_ontology:constraint_victim(speech_harm_boundary__absolutist_reading, targeted_minority_communities).
narrative_ontology:constraint_vindicates(speech_harm_boundary__absolutist_reading, marketplace_of_ideas).
narrative_ontology:constraint_vindicates(speech_harm_boundary__absolutist_reading, anti_orthodoxy_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the near-absolute rule. It decides which categories remain unprotected, reviews every content-based statute, and authorizes the narrow exceptions (incitement, true threats, defamation, obscenity). It collects nothing from the arrangement and bears none of the speech harms directly, but its legitimacy is the currency it spends: it can narrow or widen the exceptions, yet it cannot abandon the framework without a legitimacy crisis. Its own precedent constrains it as much as the constitutional text does.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__absolutist_reading, apex_court, agenda_setter,
    institutional, generational, constrained, national).

% Operate at the largest scale the rule protects. Their reach converts the speech subsidy into revenue, attention, and political influence, and they are repeat players in the litigation that defines the boundary: they rarely defend themselves as targets of the rule, they litigate to strike down regulation. A change of doctrine would cost them, but their platforms and portfolios let them relocate the business or adapt to a new boundary faster than anyone else.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__absolutist_reading, media_institutions, beneficiary,
    powerful, biographical, mobile, global).

% Rely on the rule against the state that would otherwise prosecute, enjoin, or license them. They are the rule's strongest defenders and its weakest beneficiaries: they gain the right to speak but not the reach or resources to be heard, and they are the ones most exposed when the exception categories widen. Their exit from the constraint is constrained because the same protection is the only thing standing between them and the state.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__absolutist_reading, dissident_speakers, beneficiary,
    powerless, biographical, constrained, national).

% Bear the reputational, psychological, and sometimes physical costs of protected speech, while their remedy paths are constitutionally foreclosed in most cases. They are ordinarily not parties to the litigation that defines the rule: the court hears the speaker and the state. They can pursue defamation only inside the narrow exception, or rely on counter-speech and private platform moderation, neither of which they control.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__absolutist_reading, targets_of_harmful_speech, payer,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(speech_harm_boundary__absolutist_reading, targets_of_harmful_speech, excluded).

% Are the recurring object of protected degrading speech. They cannot exit the identity that makes them targets, and the absolutist rule denies group-based remedies almost entirely. Their costs accumulate across generations while the rule treats each utterance as an isolated exercise of speaker autonomy. They have no litigation seat, no remedy path, and no exit other than assimilation or endurance.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__absolutist_reading, targeted_minority_communities, payer,
    powerless, generational, trapped, national).

% Read the regime from outside. International human rights bodies and peer constitutional courts accept a harm- and dignity-based threshold that the absolutist reading rejects, document the targets' costs, and press the regime to justify its exceptions. Their assessments carry no domestic force, but they supply the counter-analysis and the comparative evidence about chilling effects and victim outcomes.
narrative_ontology:constraint_stakeholder(speech_harm_boundary__absolutist_reading, comparative_human_rights_bodies, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(speech_harm_boundary__absolutist_reading, diffuse).
narrative_ontology:fixing_cost_class(speech_harm_boundary__absolutist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a common public sphere in which the state cannot punish expression for its content, so that criticism of whoever governs, minority religious and political voice, and the flow of information do not require permission from the people currently in power.
% TRANSFER_FUNCTION: Moves the cost of harmful speech off the state (which would otherwise have to adjudicate content) and onto the targets of the speech, while transferring a protection subsidy to speakers. Because the subsidy scales with reach, more of it flows to speakers who already have large audiences.
% ABSENT_VOICES: The targets of harmful speech, and the communities repeatedly made its object, are ordinarily not parties to the litigation that defines the boundary: the court hears the speaker and the state. They would argue that the rule externalizes the cost of speech onto them and that the narrow exceptions do not reach their harms. They appear only as amici, as legislators, or in comparative human rights fora.
% DISAPPEARANCE_RATIONALE: If the near-absolute rule vanished overnight, legislatures would pass content restrictions within days, platform moderation policies would acquire legal liability, and prosecutions for sedition, blasphemy, and insult would return. The media and political landscape would reorganize around whoever administers the new boundary. The targets' situation would change fastest and the media institutions' second.
% FOUNDING_PROBLEM: State prosecution of expression: sedition and blasphemy prosecutions, prior restraint and licensing, and punishment of unpopular minorities for what they said.
% FOUNDING_PROBLEM_CORROBORATION: The historical record outside the benefiting parties (sedition prosecutions, licensing regimes, the litigation over offensive marches) corroborates the founding problem itself. Its status is where the readings part: the absolutist reading says the problem is still live because state actors keep attempting content regulation, while the balancing and dignity readings, together with comparative constitutional practice, attest that state censorship is largely solved and what remains is the migration of harm to private platforms and the costs borne by targets.
narrative_ontology:disappearance_verdict(speech_harm_boundary__absolutist_reading, world_rearranges).
narrative_ontology:founding_problem_status(speech_harm_boundary__absolutist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(speech_harm_boundary__absolutist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(speech_harm_boundary__absolutist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(speech_harm_boundary__absolutist_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(speech_harm_boundary__absolutist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(speech_harm_boundary__absolutist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(speech_harm_boundary__absolutist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. The claimed type is tangled_rope: the arrangement has a real coordination function (it secures the public sphere against content-based state power) and real asymmetric extraction (targets bear the harm while the remedy set is constitutionally closed to them), and it persists through active enforcement by courts. Extractiveness 0.55 is the extraction of the standing arrangement under contest as it actually operates, not as the absolutist reading describes itself: the protection is genuine, but the harm costs are externalized and the protective benefit scales with reach. Suppression 0.42: the rule suppresses state censorship but also suppresses the remedial alternatives available to targets, so the coercion it carries points at legislatures and plaintiffs rather than at speakers. Accessibility collapse 0.48: once the doctrine is understood, legal remedies for most speech harms are foreclosed, but non-state alternatives (counter-speech, platform moderation, private norms) remain open. Resistance 0.55: the reading meets active resistance from dignitarian and balancing movements, from legislatures, and from comparative human rights bodies. Theater ratio 0.35: near-absolute is partly rhetorical, since the exception set is real and has grown in harm-shaped directions. The measurement series runs on one shared six-point grid so no metric is sampled where another is not; base_extractiveness rises as the doctrine consolidates and the protective subsidy compounds with media scale, and theater_ratio rises more slowly as the rhetoric of absoluteness outruns the exception set's narrowing.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda setter's seat the rule looks like a principled protection of a public sphere. From the payer seats the same structure looks like an enforced transfer of risk onto people who cannot litigate. From the media seat it looks like the condition of business as usual. The engine computes these per-seat classifications from the structural data, and the authored claim does not adjudicate them. The gap is structural rather than merely attitudinal: the same enforcement machinery that protects the dissident speaker also closes the courtroom door on the target.
 *
 * DIRECTIONALITY LOGIC:
 *   Directionality follows the structural relationship, not the constitutional label. media_institutions and dissident_speakers are declared beneficiaries: the constraint subsidizes their speaking, giving them a directionality near the beneficiary end, though the subsidy is worth far more to the institution with reach than to the speaker without it. targets_of_harmful_speech and targeted_minority_communities are declared victims: they absorb the harms and face a constitutionally narrowed exit, putting them near the target end, with the minority communities further along because their exit is not merely constrained but unavailable. The apex court is the agenda setter: it collects no subsidy and bears no speech harms, but it administers the boundary and spends legitimacy on it. Comparative human rights bodies are the analytical seat, seeing the whole structure from outside with no stake in the domestic allocation.
 *
 * MANDATROPHY ANALYSIS:
 *   The failure mode here is mislabeling in both directions. The absolutist reading presents itself as a pure coordination structure protecting everyone, and the critical view presents it as pure extraction serving incumbent speakers. tangled_rope is the honest classification because both are partly true at once: the coordination function is real, since states do try to suppress, and the extraction is real, since targets do bear the costs and the benefit is capture-weighted. The classification blocks the rope mislabel by requiring named victims, and blocks the snare mislabel by requiring that the coordination function be stated. The R5 genealogy is contested rather than dead: the founding problem is corroborated by the historical record outside the benefiting parties, but its status is exactly where the readings disagree. The receipt is diffuse on the benefit side and concentrated on the cost side, which is why the arrangement persists: everyone gains a little protection, a few bear a lot of harm, and the cost of fixing it falls on a court whose authority rests on not being seen to reallocate.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story is one reading of kernel speech_harm_boundary: where exactly do the absolutist, harm-balancing, and dignity readings diverge structurally?',
    'Compare the three constraint stories on the same kernel: harm-override thresholds, definitions of the unprotected set, beneficiary and victim sets, and extractiveness values.',
    'If the readings differ only in stated threshold, they share the victim set and differ only slightly in extraction. If the absolutist reading''s unprotected set is harm-shaped while the dignity reading''s is status-shaped, the victim sets and directionalities diverge substantially.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the absolutist reading sits relative to its sibling readings of the speech_harm_boundary kernel.').

omega_variable(
    speech_subsidy_capture,
    'Does the near-absolute rule distribute its protection evenly across speakers, or does it compound the advantage of speakers who already have reach?',
    'Measure the distribution of effective speaking capacity (audience reach, litigation resources, platform access) across the interval; track who litigates and who prevails under the rule.',
    'If protection is capture-weighted, the coordination story is partly cover for a subsidy to incumbents, raising the extraction estimate. If protection is disproportionate for the powerless, because they are the only ones the state actually targets, the coordination function is confirmed.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(speech_subsidy_capture, empirical, 'Whether the speech subsidy is broadly distributed or captured by already-powerful speakers.').

omega_variable(
    harm_threshold_calibration,
    'Is the extreme harm-override threshold a principled judgment about chilling effects and administrability, or an institutional preference of courts for avoiding contestable value judgments?',
    'Compare jurisdictions with comparable protective commitments but lower thresholds (proportionality regimes) on chilling effects, self-censorship rates, and victim outcomes.',
    'If the high threshold mainly reflects judicial administrability rather than a substantive theory of harm, the coordination function is weaker than the reading asserts and the extraction from targets is better characterized as institutional convenience.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(harm_threshold_calibration, empirical, 'Whether the near-unreachable harm override is principled or institutional.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(speech_harm_boundary__absolutist_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(spee_tr_t0, speech_harm_boundary__absolutist_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(spee_tr_t20, speech_harm_boundary__absolutist_reading, theater_ratio, 20, 0.22).
narrative_ontology:measurement(spee_tr_t40, speech_harm_boundary__absolutist_reading, theater_ratio, 40, 0.26).
narrative_ontology:measurement(spee_tr_t60, speech_harm_boundary__absolutist_reading, theater_ratio, 60, 0.3).
narrative_ontology:measurement(spee_tr_t80, speech_harm_boundary__absolutist_reading, theater_ratio, 80, 0.33).
narrative_ontology:measurement(spee_tr_t100, speech_harm_boundary__absolutist_reading, theater_ratio, 100, 0.35).

% Extraction over time
narrative_ontology:measurement(spee_be_t0, speech_harm_boundary__absolutist_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(spee_be_t20, speech_harm_boundary__absolutist_reading, base_extractiveness, 20, 0.36).
narrative_ontology:measurement(spee_be_t40, speech_harm_boundary__absolutist_reading, base_extractiveness, 40, 0.45).
narrative_ontology:measurement(spee_be_t60, speech_harm_boundary__absolutist_reading, base_extractiveness, 60, 0.52).
narrative_ontology:measurement(spee_be_t80, speech_harm_boundary__absolutist_reading, base_extractiveness, 80, 0.55).
narrative_ontology:measurement(spee_be_t100, speech_harm_boundary__absolutist_reading, base_extractiveness, 100, 0.55).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(speech_harm_boundary__absolutist_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(speech_harm_boundary__absolutist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(speech_harm_boundary__absolutist_reading, speech_harm_boundary__harm_balancing_reading).
narrative_ontology:affects_constraint(speech_harm_boundary__absolutist_reading, speech_harm_boundary__dignity_reading).

% DUAL FORMULATION NOTE:
% Constraint family: speech_harm_boundary decomposes into three structurally distinct readings linked here. The absolutist reading sets the harm-override threshold extremely high with a narrow harm-shaped unprotected set; the harm_balancing reading makes protection presumptive but yields to demonstrated harm through proportionality; the dignity reading subordinates speech to human dignity and treats personhood-denying speech as categorically unprotected. They share a kernel but differ in extractiveness, victim set, and directionality, so each is authored as its own constraint rather than as one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

% ============================================================================
% CONSTRAINT STORY: npt_treaty_1970__withdrawal_sovereignty_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_npt_treaty_1970__withdrawal_sovereignty_reading, []).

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
    narrative_ontology:stakeholder_non_agent/2,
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
 *   constraint_id: npt_treaty_1970__withdrawal_sovereignty_reading
 *   human_readable: NPT Article X Withdrawal Right (Sovereignty Reading)
 *   domain: international_law/nuclear_nonproliferation/regime_theory
 *
 * SUMMARY:
 *   The Non-Proliferation Treaty is a single persisting commitment that
 *   different parties read differently, and this story is one reading of that
 *   kernel: the reading that treats Article X's withdrawal right as a
 *   legitimate exercise of sovereignty and the rest of the treaty's
 *   obligations as contingent on the security environment. On this reading
 *   the treaty is a revocable contract among sovereigns rather than a binding
 *   legal order: a party's own judgment that extraordinary events have
 *   jeopardized its supreme interests is the operative condition, the text
 *   names no adjudicator above it, and what follows a notice is political
 *   reaction rather than legal review. The reading does not deny the treaty's
 *   coordination function. It says the function is assurance and information
 *   sharing, and that the asymmetries of the bargain, five recognized
 *   arsenals against near-universal safeguards, are what make exit credible
 *   for some parties and unusable for others. The same kernel is read by
 *   sibling constraints: oligopoly_enforcement_reading treats Articles I-II
 *   as the primary binding obligation with Article VI aspirational, and
 *   reciprocal_disarmament_reading treats Article VI as a binding obligation
 *   with temporal urgency. This reading fixes the opposite pole, Article X as
 *   the operative clause. Extractiveness is moderate rather than negligible
 *   because the arrangement distributes real benefits and real costs, and
 *   rather than maximal because the assurance it provides is genuine: a
 *   tangled rope whose coordination and extraction run through the same
 *   structure. Structural delta documented here: the regime stability norm
 *   enters the victim set because exit-threat credibility undermines
 *   compliance incentives, threshold states gain option value, and
 *   obligations become revocable rather than binding.
 *
 * KEY AGENTS:
 *   - p5_nuclear_weapon_states: agenda setter and beneficiary (institutional/mobile) â enforces the regime and holds the recognized arsenals
 *   - threshold_states_with_exit_option: beneficiary (moderate/constrained) â gains option value from the credibility of Article X
 *   - compliant_non_nuclear_states: primary payer (organized/constrained) â forgoes weapons, carries verification costs, absorbs assurance loss from others' exit threats
 *   - north_korea: payer and precedent (moderate/trapped) â the only state to have exercised Article X, then held inside the sanctions apparatus
 *   - regime_stability_norm: non-agent bearer (analytical/analytical) â the shared expectation of compliance depreciated by every credible exit threat
 *   - non_party_nuclear_armed_states: excluded (powerful/arbitrage) â hold the outside option that prices the exit threat
 *   - iaea_secretariat: verification administrator (institutional/constrained) â mandate depends entirely on the parties it reports to
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(npt_treaty_1970__withdrawal_sovereignty_reading, 0.55).
domain_priors:suppression_score(npt_treaty_1970__withdrawal_sovereignty_reading, 0.6).
domain_priors:theater_ratio(npt_treaty_1970__withdrawal_sovereignty_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(npt_treaty_1970__withdrawal_sovereignty_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(npt_treaty_1970__withdrawal_sovereignty_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(npt_treaty_1970__withdrawal_sovereignty_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(npt_treaty_1970__withdrawal_sovereignty_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(npt_treaty_1970__withdrawal_sovereignty_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(npt_treaty_1970__withdrawal_sovereignty_reading, tangled_rope).
narrative_ontology:human_readable(npt_treaty_1970__withdrawal_sovereignty_reading, "NPT Article X Withdrawal Right (Sovereignty Reading)").
narrative_ontology:topic_domain(npt_treaty_1970__withdrawal_sovereignty_reading, "international_law/nuclear_nonproliferation/regime_theory").

domain_priors:requires_active_enforcement(npt_treaty_1970__withdrawal_sovereignty_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(npt_treaty_1970__withdrawal_sovereignty_reading, 'b6ea2354-7ad8-442c-9188-cfcf44abbdf6').
narrative_ontology:cs_kernel_codification('b6ea2354-7ad8-442c-9188-cfcf44abbdf6', fixed_text).
narrative_ontology:cs_authority_grounding('b6ea2354-7ad8-442c-9188-cfcf44abbdf6', practice).
narrative_ontology:cs_interpretation_layer_present('b6ea2354-7ad8-442c-9188-cfcf44abbdf6').
narrative_ontology:cs_reading_relation('b6ea2354-7ad8-442c-9188-cfcf44abbdf6', npt_treaty_1970__oligopoly_enforcement_reading, coexists_with).
narrative_ontology:cs_reading_relation('b6ea2354-7ad8-442c-9188-cfcf44abbdf6', npt_treaty_1970__reciprocal_disarmament_reading, influences).
narrative_ontology:cs_axiom('b6ea2354-7ad8-442c-9188-cfcf44abbdf6', foundational, article_x_withdrawal_is_sovereign_not_breach).
narrative_ontology:cs_axiom_status(article_x_withdrawal_is_sovereign_not_breach, holdable).
narrative_ontology:cs_axiom_grounding('b6ea2354-7ad8-442c-9188-cfcf44abbdf6', article_x_withdrawal_is_sovereign_not_breach, conventional).
narrative_ontology:cs_axiom('b6ea2354-7ad8-442c-9188-cfcf44abbdf6', foundational, treaty_obligations_contingent_on_security_environment).
narrative_ontology:cs_axiom_status(treaty_obligations_contingent_on_security_environment, holdable).
narrative_ontology:cs_axiom_grounding('b6ea2354-7ad8-442c-9188-cfcf44abbdf6', treaty_obligations_contingent_on_security_environment, empirically_contingent).
narrative_ontology:cs_reference_frame('b6ea2354-7ad8-442c-9188-cfcf44abbdf6', sovereign_equality_under_article_x).
narrative_ontology:cs_drift_state('b6ea2354-7ad8-442c-9188-cfcf44abbdf6', post_indefinite_extension_enforcement_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('b6ea2354-7ad8-442c-9188-cfcf44abbdf6', '').
narrative_ontology:cs_kernel_id(npt_treaty_1970__withdrawal_sovereignty_reading, npt_treaty_1970).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(npt_treaty_1970__withdrawal_sovereignty_reading, p5_nuclear_weapon_states).
narrative_ontology:constraint_beneficiary(npt_treaty_1970__withdrawal_sovereignty_reading, threshold_states_with_exit_option).
narrative_ontology:constraint_victim(npt_treaty_1970__withdrawal_sovereignty_reading, compliant_non_nuclear_states).
narrative_ontology:constraint_victim(npt_treaty_1970__withdrawal_sovereignty_reading, regime_stability_norm).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(npt_treaty_1970__withdrawal_sovereignty_reading, north_korea).
narrative_ontology:constraint_vindicates(npt_treaty_1970__withdrawal_sovereignty_reading, revocability_of_sovereign_commitments).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the five recognized nuclear arsenals under Article IX's 1967 cutoff, sit permanently on the Security Council, and administer the regime's enforcement: IAEA referrals, sanctions on defectors, and the political price attached to an Article X notice. Their own Article VI obligations are the most contested element of the bargain. Withdrawal is legally available to them exactly as to anyone, but they are the least exposed to the constraint's costs and the most able to leave without losing anything they cannot replace, which is why the stigma on exit is enforced hardest by the seats that need it least.
narrative_ontology:constraint_stakeholder(npt_treaty_1970__withdrawal_sovereignty_reading, p5_nuclear_weapon_states, agenda_setter,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(npt_treaty_1970__withdrawal_sovereignty_reading, p5_nuclear_weapon_states, beneficiary).

% States with the technical capability to move toward weapons that stay inside the treaty while extracting concessions from the credible possibility of leaving. They gain option value from Article X: the three-month notice is a bargaining chip that fully compliant states cannot use. Exercising it, as North Korea did, converts the option into enforcement costs, so the value is real mainly while the threat stays unexercised.
narrative_ontology:constraint_stakeholder(npt_treaty_1970__withdrawal_sovereignty_reading, threshold_states_with_exit_option, beneficiary,
    moderate, generational, constrained, national).

% The large majority of parties that forgo nuclear weapons, accept IAEA safeguards, and carry the verification and export-control costs of the regime. They receive negative security assurances and peaceful-use access in exchange, but no enforceable counterpart to the retained arsenals. When another state exercises Article X, the assurance they purchased depreciates without their consent. They are organized enough, through NAM and review-conference blocs, to object collectively, and not organized enough to prevent a withdrawal.
narrative_ontology:constraint_stakeholder(npt_treaty_1970__withdrawal_sovereignty_reading, compliant_non_nuclear_states, payer,
    organized, generational, constrained, global).

% Gave the three months' notice in 2003 and is the only state to have exercised Article X. The legal record is clean: no treaty body rejected the notice, and safeguards were simply terminated. The enforcement record is the operative precedent: IAEA referral, Security Council resolutions, and sustained sanctions. It demonstrates that exit from the treaty is available while exit from the constraint is not, which is exactly the fact the sovereignty reading and the enforcement reading dispute.
narrative_ontology:constraint_stakeholder(npt_treaty_1970__withdrawal_sovereignty_reading, north_korea, payer,
    moderate, generational, trapped, national).

% Not an actor: the shared expectation that treaty commitments hold absent extraordinary events and that exit is a last resort rather than a routine option. It bears the cost of every credible withdrawal threat, because each one reduces the assurance that remaining parties can treat compliance as the default. Listed as a non-agent per the structural delta of this reading; it collects nothing, can exit nowhere, and is excluded from directionality by construction.
narrative_ontology:constraint_stakeholder(npt_treaty_1970__withdrawal_sovereignty_reading, regime_stability_norm, payer,
    analytical, civilizational, analytical, global).
narrative_ontology:stakeholder_non_agent(npt_treaty_1970__withdrawal_sovereignty_reading, regime_stability_norm).

% India, Pakistan, and Israel never joined, so Article X is not even available to them. They hold the outside option that gives exit threats their meaning: a state can leave the treaty, or never enter it, and still trade, still build, and still be treated as a partner by most parties. They would argue the treaty is a cartel of the 1967 possessors. They are not in the treaty conversation, and their existence sets its price.
narrative_ontology:constraint_stakeholder(npt_treaty_1970__withdrawal_sovereignty_reading, non_party_nuclear_armed_states, excluded,
    powerful, generational, arbitrage, regional).

% Administers safeguards, inspections, and the referrals that give the treaty operational content. It has no enforcement power of its own: it reports to a Board of member states and to the Security Council, and its budget and access depend on the parties' goodwill. A withdrawal removes its mandate in that state overnight, which makes the apparatus structurally interested in a narrow reading of Article X, though saying so out loud would be read as political rather than technical.
narrative_ontology:constraint_stakeholder(npt_treaty_1970__withdrawal_sovereignty_reading, iaea_secretariat, agenda_setter,
    institutional, generational, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(npt_treaty_1970__withdrawal_sovereignty_reading, p5_nuclear_weapon_states).
narrative_ontology:fixing_cost_class(npt_treaty_1970__withdrawal_sovereignty_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves a shared information and assurance problem: states cannot verify each other's nuclear intentions bilaterally, so the treaty supplies a common declaration standard, a third-party inspectorate, and a norm that lets any party treat non-compliance as legible. It also coordinates the peaceful-use market by distinguishing safeguarded from unsafeguarded transfers.
% TRANSFER_FUNCTION: Moves restraint and transparency from non-nuclear parties, who accept safeguards and forgo the weapons option, to the nuclear-armed parties, who keep their arsenals and receive nonproliferation of everyone else. Article X moves the reverse option back: it lets a party reclaim sovereign freedom of action, which transfers assurance away from the states that stayed.
% ABSENT_VOICES: Non-parties are outside the room and would argue the treaty is a cartel of the 1967 possessors. Populations that would bear the consequences of a treaty collapse are not represented at all. States that might genuinely need to withdraw are represented only as objects of stigma. The compliance constituencies of non-nuclear states are heard through NAM blocs but never through an enforcement channel.
% DISAPPEARANCE_RATIONALE: If the NPT vanished overnight, the IAEA's safeguards mandate, the nuclear suppliers' export controls, the political taboo on acquisition, and the P5's legitimacy story would all lose their legal anchor; several states would reassess their programs within weeks, and the verification apparatus would persist only in improvised form. What would not change is the arsenals themselves, which is why the withdrawal reading's partisans say the treaty's disappearance costs the non-nuclear states the most.
% FOUNDING_PROBLEM: In 1968 there were five nuclear-armed states and a live expectation of dozens: the treaty was built to stop the spread to others, to codify a commitment to eventual disarmament, and to keep the peaceful-use market open.
% FOUNDING_PROBLEM_CORROBORATION: The IAEA's safeguards record and near-universal membership corroborate that the nonproliferation function is live. The disarmament half is corroborated as unfulfilled from outside the beneficiary set by the ICJ's 1996 advisory opinion, by the 2017 Treaty on the Prohibition of Nuclear Weapons adopted by 122 states, and by every failed review conference since 2015. The P5 attest, from the beneficiary seat, that the regime is functioning as designed; that attestation is the least independent account available.
narrative_ontology:disappearance_verdict(npt_treaty_1970__withdrawal_sovereignty_reading, world_rearranges).
narrative_ontology:founding_problem_status(npt_treaty_1970__withdrawal_sovereignty_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(npt_treaty_1970__withdrawal_sovereignty_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(npt_treaty_1970__withdrawal_sovereignty_reading, 'none', 1).
narrative_ontology:epsilon_provenance(npt_treaty_1970__withdrawal_sovereignty_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(npt_treaty_1970__withdrawal_sovereignty_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(npt_treaty_1970__withdrawal_sovereignty_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(npt_treaty_1970__withdrawal_sovereignty_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type is tangled_rope, authored from the structure and not from the metrics. Extractiveness is 0.55: the arrangement moves real value, compliance and transparency and forgone weapons options, from non-nuclear parties toward the nuclear-armed ones, but it also delivers real assurance, so the extraction is not total. Suppression is 0.60: exit is legally available on three months' notice yet politically expensive, and the suppression lives in the enforcement that follows a notice rather than in the text. Theater is 0.42: review conferences, Article VI ritual, and repeated reaffirmation are partly performative, while the safeguards work is not. Accessibility collapse is 0.50: alternatives exist (non-party status, withdrawal, alternative arrangements) but each is costly, so the option set is narrowed rather than closed. Resistance is 0.50: active resistance comes from threshold states, non-parties, and the disarmament constituency that regards the bargain as one-sided. The temporal series is authored on one shared grid (1970 entry into force, 1995 indefinite extension, 2003 North Korean notice, 2017 TPNW adoption, 2022 failed review conference, 2026 present) so every metric has an authored value at every examined point; extraction and suppression rise together after 2003, the signature of enforcement hardening rather than coordination growth.
 *
 * PERSPECTIVAL GAP:
 *   From the P5 seat the arrangement is coordination that works: a shared standard, a functional inspectorate, and a safety valve that keeps membership voluntary. From the compliant non-nuclear seat the same structure is a bargain whose counterpart is unenforced, binding for them and revocable for others, with the safety valve protecting the parties who least need protection. From the threshold seat it is a bargaining chip. From the North Korean seat it is a trapdoor that led into a sanctions regime. The engine should compute these divergences from the structural data; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   The P5 sit nearest the beneficiary end: they hold legal arsenals, control the enforcement machinery, and have the least exposure to costs the treaty imposes on everyone else. Threshold states sit just below them, gaining option value from Article X without paying the price of using it, though that value is hostage to the enforcement that follows an actual notice. Compliant non-nuclear states sit nearest the target end: they forgo the weapons option, accept safeguards, and absorb assurance depreciation caused by other parties' exit threats without any consent over it. North Korea sits at the far target end of the enforcement rather than of the treaty: having exercised the right, it remains inside the sanctions apparatus, which is the strongest evidence that withdrawal exits the treaty but not the constraint. Non-party nuclear-armed states are outside the derivation, the outside option made visible. The IAEA secretariat is an agenda setter without enforcement power, structurally dependent on the parties it reports to. The regime stability norm is a non-agent and is excluded from directionality by construction: it is listed because the structural delta names it as a bearer of cost, not because a norm can collect or pay.
 *
 * MANDATROPHY ANALYSIS:
 *   The nonproliferation mandate is live: safeguards run, membership is near-universal, and no state since North Korea has given notice. The disarmament mandate is the classic mandatrophy case: the function has atrophied, the ritual persists, and the parties who benefit from the ritual's persistence are exactly the ones who would bear the cost of restoring the function. Theater ratio 0.42 measures that split rather than a single verdict. The classification question this reading forces is whether the withdrawal right is the safety valve that keeps the live half alive or the mechanism that makes the dead half unfixable. Fixing the constraint would require either disarmament (prohibitive for the P5) or a genuine adjudicator over the supreme-interests condition (prohibitive for the sovereignty reading's partisans), which is why the metrics stay consistent with both readings and why the contingency is authored as an omega rather than resolved.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    withdrawal_reading_kernel_relation,
    'Which structural element of the NPT kernel does the withdrawal reading fix, and what would the sibling readings change?',
    'Read the three stories together: they share one treaty text but assign the primary binding obligation to different articles (I-II for oligopoly_enforcement, VI for reciprocal_disarmament, X here), which moves the beneficiary set, the victim set, and extractiveness independently of any new evidence.',
    'Under the oligopoly reading the victims are would-be proliferators and the regime''s extractiveness falls; under the disarmament reading the nuclear-weapon states become the primary targets; under this reading the victims are compliant non-nuclear states plus the regime stability norm, because exit-threat credibility is what depreciates their assurance.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(withdrawal_reading_kernel_relation, conceptual, 'Committer structure: this is one reading of the NPT kernel; siblings change the beneficiary/victim structure, not the facts.').

omega_variable(
    security_environment_contingency_adjudication,
    'Is the security-environment contingency a legal condition with content, a political justification, or an unfalsifiable cover for any party that wants the option?',
    'Check whether any Article X notice has ever been rejected as failing the supreme-interests standard; the treaty names no adjudicator, and the Security Council has only ever reacted after the fact.',
    'If the contingency is unfalsifiable, the reading''s coordination story collapses into pure sovereign discretion, the extraction from compliant states is the whole account, and the claimed tangled_rope should compute nearer snare for those seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(security_environment_contingency_adjudication, conceptual, 'Whether the security-environment contingency constrains anything.').

omega_variable(
    dprk_precedent_meaning,
    'Does the North Korean case establish that Article X is usable, or that it is punished into unusability?',
    'Compare the legal record (a valid three months'' notice, no treaty-body rejection) against the enforcement record (safeguards terminated, Security Council resolutions, sustained sanctions), and observe whether any other party has since given notice.',
    'If exit is legally clean but politically fatal, the sovereignty reading describes the law and the enforcement reading describes the practice, and the threshold-state seat shifts from beneficiary (option value) toward target (option is illusory).',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(dprk_precedent_meaning, empirical, 'Whether the only Article X precedent shows option value or option penalty.').

omega_variable(
    threshold_option_value_measurement,
    'Does the withdrawal threat actually yield concessions to threshold states, or is option value realized only by states that never use it?',
    'Measure concessions obtained by states that hint at exit against penalties paid by states that exercise it; the sample is small (Iran''s leverage against North Korea''s outcome).',
    'If option value is real, threshold states are beneficiaries and the reading''s distributional claim holds; if it is illusory, the beneficiary set shrinks toward the P5 alone and the constraint becomes more purely extractive.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(threshold_option_value_measurement, empirical, 'Whether exit-threat credibility transfers value to threshold states.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(npt_treaty_1970__withdrawal_sovereignty_reading, 1970, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(npt__tr_t1970, npt_treaty_1970__withdrawal_sovereignty_reading, theater_ratio, 1970, 0.2).
narrative_ontology:measurement(npt__tr_t1995, npt_treaty_1970__withdrawal_sovereignty_reading, theater_ratio, 1995, 0.28).
narrative_ontology:measurement(npt__tr_t2003, npt_treaty_1970__withdrawal_sovereignty_reading, theater_ratio, 2003, 0.33).
narrative_ontology:measurement(npt__tr_t2017, npt_treaty_1970__withdrawal_sovereignty_reading, theater_ratio, 2017, 0.37).
narrative_ontology:measurement(npt__tr_t2022, npt_treaty_1970__withdrawal_sovereignty_reading, theater_ratio, 2022, 0.4).
narrative_ontology:measurement(npt__tr_t2026, npt_treaty_1970__withdrawal_sovereignty_reading, theater_ratio, 2026, 0.42).

% Extraction over time
narrative_ontology:measurement(npt__be_t1970, npt_treaty_1970__withdrawal_sovereignty_reading, base_extractiveness, 1970, 0.4).
narrative_ontology:measurement(npt__be_t1995, npt_treaty_1970__withdrawal_sovereignty_reading, base_extractiveness, 1995, 0.42).
narrative_ontology:measurement(npt__be_t2003, npt_treaty_1970__withdrawal_sovereignty_reading, base_extractiveness, 2003, 0.48).
narrative_ontology:measurement(npt__be_t2017, npt_treaty_1970__withdrawal_sovereignty_reading, base_extractiveness, 2017, 0.52).
narrative_ontology:measurement(npt__be_t2022, npt_treaty_1970__withdrawal_sovereignty_reading, base_extractiveness, 2022, 0.54).
narrative_ontology:measurement(npt__be_t2026, npt_treaty_1970__withdrawal_sovereignty_reading, base_extractiveness, 2026, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(npt__su_t1970, npt_treaty_1970__withdrawal_sovereignty_reading, suppression_requirement, 1970, 0.3).
narrative_ontology:measurement(npt__su_t1995, npt_treaty_1970__withdrawal_sovereignty_reading, suppression_requirement, 1995, 0.38).
narrative_ontology:measurement(npt__su_t2003, npt_treaty_1970__withdrawal_sovereignty_reading, suppression_requirement, 2003, 0.52).
narrative_ontology:measurement(npt__su_t2017, npt_treaty_1970__withdrawal_sovereignty_reading, suppression_requirement, 2017, 0.55).
narrative_ontology:measurement(npt__su_t2022, npt_treaty_1970__withdrawal_sovereignty_reading, suppression_requirement, 2022, 0.58).
narrative_ontology:measurement(npt__su_t2026, npt_treaty_1970__withdrawal_sovereignty_reading, suppression_requirement, 2026, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(npt_treaty_1970__withdrawal_sovereignty_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(npt_treaty_1970__withdrawal_sovereignty_reading, npt_treaty_1970__oligopoly_enforcement_reading).
narrative_ontology:affects_constraint(npt_treaty_1970__withdrawal_sovereignty_reading, npt_treaty_1970__reciprocal_disarmament_reading).

% DUAL FORMULATION NOTE:
% Constraint family over the npt_treaty_1970 kernel. One treaty text, three structurally distinct constraints: oligopoly_enforcement_reading (Articles I-II binding, extractiveness low for the P5 but high for would-be proliferators), reciprocal_disarmament_reading (Article VI binding, the nuclear-weapon states as primary targets), and withdrawal_sovereignty_reading (Article X operative, obligations revocable, compliant non-nuclear states and the regime stability norm as victims). The readings are linked rather than merged because their extractiveness values, victim sets, and failure modes differ; per the epsilon-invariance principle each gets its own story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

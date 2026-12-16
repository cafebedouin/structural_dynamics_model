% ============================================================================
% CONSTRAINT STORY: westphalia_sovereignty__absolute_non_intervention
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_westphalia_sovereignty__absolute_non_intervention, []).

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
 *   constraint_id: westphalia_sovereignty__absolute_non_intervention
 *   human_readable: Categorical Territorial Inviolability (Absolute Non-Intervention Reading of Sovereignty)
 *   domain: international_law/political_theory
 *
 * SUMMARY:
 *   The absolute non-intervention reading holds that territorial authority is
 *   categorical: external parties have no standing to judge or act on
 *   internal conduct, however grave. This is one reading of the
 *   westphalia_sovereignty kernel; the sibling readings are
 *   conditional_responsibility and graded_sovereignty, and the disagreement
 *   is located at one structural point, whether anything about a state's
 *   internal conduct or capacity conditions jurisdictional inviolability. The
 *   reading has a genuine coordination face (mutual recognition limits
 *   interstate war and protects weak states from strong ones) and a genuine
 *   extractive face (the same rule converts atrocity into a domestic matter
 *   and assigns impunity to whoever holds the territory). The measurement
 *   interval is the Charter era (1945-2025); the norm's earlier consolidation
 *   is treated as prior history outside the measured window.
 *
 * KEY AGENTS:
 *   - incumbent_state_governments: generalized territorial governments, the seat that collects the immunity and reproduces it by reciprocity (institutional/constrained)
 *   - great_power_governments: the subset with the capacity to breach the norm cheaply while invoking it (institutional/arbitrage)
 *   - atrocity_affected_populations: the seat the categorical bar abandons to domestic jurisdiction (powerless/trapped)
 *   - minority_and_secessionist_communities: the seat whose external standing is foreclosed by the territorial-integrity rule (powerless/trapped)
 *   - humanitarian_protection_organizations: the seat whose access is a function of consent (moderate/constrained)
 *   - exiled_opposition_and_diaspora: the seat structurally denied voice by the domestic-jurisdiction settlement (powerless/constrained)
 *   - international_law_scholars: analytical observer of which reading carries authority (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(westphalia_sovereignty__absolute_non_intervention, 0.62).
domain_priors:suppression_score(westphalia_sovereignty__absolute_non_intervention, 0.71).
domain_priors:theater_ratio(westphalia_sovereignty__absolute_non_intervention, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(westphalia_sovereignty__absolute_non_intervention, extractiveness, 0.62).
narrative_ontology:constraint_metric(westphalia_sovereignty__absolute_non_intervention, suppression_requirement, 0.71).
narrative_ontology:constraint_metric(westphalia_sovereignty__absolute_non_intervention, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(westphalia_sovereignty__absolute_non_intervention, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(westphalia_sovereignty__absolute_non_intervention, resistance, 0.56).

% --- Constraint claim ---
narrative_ontology:constraint_claim(westphalia_sovereignty__absolute_non_intervention, tangled_rope).
narrative_ontology:human_readable(westphalia_sovereignty__absolute_non_intervention, "Categorical Territorial Inviolability (Absolute Non-Intervention Reading of Sovereignty)").
narrative_ontology:topic_domain(westphalia_sovereignty__absolute_non_intervention, "international_law/political_theory").

domain_priors:requires_active_enforcement(westphalia_sovereignty__absolute_non_intervention).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(westphalia_sovereignty__absolute_non_intervention, 'f5dea84e-9cfa-415a-876e-bd03eb8be2f3').
narrative_ontology:cs_kernel_codification('f5dea84e-9cfa-415a-876e-bd03eb8be2f3', fixed_text).
narrative_ontology:cs_authority_grounding('f5dea84e-9cfa-415a-876e-bd03eb8be2f3', lineage).
narrative_ontology:cs_interpretation_layer_present('f5dea84e-9cfa-415a-876e-bd03eb8be2f3').
narrative_ontology:cs_reading_relation('f5dea84e-9cfa-415a-876e-bd03eb8be2f3', westphalia_sovereignty__conditional_responsibility, forecloses).
narrative_ontology:cs_reading_relation('f5dea84e-9cfa-415a-876e-bd03eb8be2f3', westphalia_sovereignty__graded_sovereignty, coexists_with).
narrative_ontology:cs_axiom('f5dea84e-9cfa-415a-876e-bd03eb8be2f3', foundational, conduct_irrelevance_to_sovereign_standing).
narrative_ontology:cs_axiom_status(conduct_irrelevance_to_sovereign_standing, holdable).
narrative_ontology:cs_axiom_grounding('f5dea84e-9cfa-415a-876e-bd03eb8be2f3', conduct_irrelevance_to_sovereign_standing, deontological).
narrative_ontology:cs_axiom('f5dea84e-9cfa-415a-876e-bd03eb8be2f3', secondary, charter_domestic_jurisdiction_bar).
narrative_ontology:cs_axiom_status(charter_domestic_jurisdiction_bar, holdable).
narrative_ontology:cs_axiom_grounding('f5dea84e-9cfa-415a-876e-bd03eb8be2f3', charter_domestic_jurisdiction_bar, conventional).
narrative_ontology:cs_reference_frame('f5dea84e-9cfa-415a-876e-bd03eb8be2f3', equal_territorial_inviolability_regardless_of_conduct).
narrative_ontology:cs_drift_state('f5dea84e-9cfa-415a-876e-bd03eb8be2f3', contemporary_post_r2p, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('f5dea84e-9cfa-415a-876e-bd03eb8be2f3', '').
narrative_ontology:cs_kernel_id(westphalia_sovereignty__absolute_non_intervention, westphalia_sovereignty).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(westphalia_sovereignty__absolute_non_intervention, incumbent_state_governments).
narrative_ontology:constraint_beneficiary(westphalia_sovereignty__absolute_non_intervention, great_power_governments).
narrative_ontology:constraint_victim(westphalia_sovereignty__absolute_non_intervention, atrocity_affected_populations).
narrative_ontology:constraint_victim(westphalia_sovereignty__absolute_non_intervention, minority_and_secessionist_communities).
narrative_ontology:constraint_victim(westphalia_sovereignty__absolute_non_intervention, humanitarian_protection_organizations).
narrative_ontology:constraint_vindicates(westphalia_sovereignty__absolute_non_intervention, article_2_4_non_use_of_force).
narrative_ontology:constraint_vindicates(westphalia_sovereignty__absolute_non_intervention, domestic_jurisdiction_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold the territorial seat the norm protects. Each government collects immunity from external review of its internal governance and, in exchange, recognizes the same immunity for every other government. Exit is not available in any ordinary sense: a government cannot leave the system and keep recognition, so it is locked into reciprocity. What flows to it is jurisdictional autonomy; what flows from it is the same recognition to peers. It administers the rule through diplomatic practice and reciprocity rather than through any enforcement machinery it controls alone.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__absolute_non_intervention, incumbent_state_governments, beneficiary,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(westphalia_sovereignty__absolute_non_intervention, incumbent_state_governments, agenda_setter).

% Operate the enforcement architecture (Security Council practice, sanctions, recognition decisions) and are also the states for which breaching the norm is cheapest: no-fly zones, humanitarian interventions, arms transfers, and recognition of breakaway territories are all available to them at costs that weaker states cannot bear. The norm secures their spheres and their own internal arrangements, while their capacity lets them decide where it does not apply. They collect both the stability and the exceptions.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__absolute_non_intervention, great_power_governments, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(westphalia_sovereignty__absolute_non_intervention, great_power_governments, beneficiary).

% Bear the cost of the categorical bar directly. Whatever their government does to them is, by this reading, a matter of domestic jurisdiction that outside parties have no standing to address or even to judge. Their available exits are the ones their own state permits, plus flight, and flight removes them from the territory without restoring any avenue of redress. They receive nothing from the arrangement and have no seat in the fora where it is administered.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__absolute_non_intervention, atrocity_affected_populations, payer,
    powerless, biographical, trapped, local).

% Their claims to separate standing are foreclosed by the same territorial-integrity rule that protects their government: external support or recognition on their behalf is characterized as interference, and their own state speaks for the territory in every relevant forum. They pay with the loss of any external avenue, and the norm's beneficiaries are precisely the governments whose authority they are contesting. Their claims persist across generations while their access to any adjudicating body does not.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__absolute_non_intervention, minority_and_secessionist_communities, payer,
    powerless, generational, trapped, regional).

% Cross-border access is a function of host-state consent, so when consent is withdrawn they bear expulsion, denial of access, and in the worst cases the loss of staff. They are not beneficiaries of the norm, though they frequently invoke its consent requirement themselves as a shield once inside. The alternative, unauthorized cross-border operation, is legally characterized as interference, which is exactly what the norm forbids. Their situation is genuinely dual: the norm is both their entry condition and their ceiling.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__absolute_non_intervention, humanitarian_protection_organizations, payer,
    moderate, biographical, constrained, global).

% Have left the territory and therefore have no standing in the domestic-jurisdiction settlement: the norm assigns the voice of the territory to the government holding it, regardless of who actually lives there or what that government does. They argue that the government speaking for the territory no longer speaks for the population, but their objection is structurally inadmissible rather than merely ignored. They carry the cost of exclusion without being a named target of any rule.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__absolute_non_intervention, exiled_opposition_and_diaspora, excluded,
    powerless, generational, constrained, global).

% Analyze whether the norm is best described as a categorical prohibition, a rebuttable presumption, or a practice of selective enforcement, and their doctrinal work shapes which reading carries authority in the other seats. They neither collect the extraction nor pay it, though they can see the full structure that each seated party sees only from its own position.
narrative_ontology:constraint_stakeholder(westphalia_sovereignty__absolute_non_intervention, international_law_scholars, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(westphalia_sovereignty__absolute_non_intervention, incumbent_state_governments).
narrative_ontology:fixing_cost_class(westphalia_sovereignty__absolute_non_intervention, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes mutual recognition of territorial jurisdiction so that competing claims about who governs where can be settled withoutæ¯ dispute becoming a cross-border war. It gives states a stable baseline of competence within which diplomacy, treaty-making, commerce, and internal governance can operate, and it gives weak states a legal shield against stronger neighbors that does not depend on their ability to defend it.
% TRANSFER_FUNCTION: Moves jurisdictional autonomy and impunity from the international community to whoever holds the territory, and correspondingly moves the costs of misrule onto the populations inside that territory. It also redistributes protection from strong to weak states, which is the same transfer seen from the other side: the shield that covers the atrocity victim's government is the shield that covers the small state's.
% ABSENT_VOICES: Populations under authoritarian rule, secessionist and minority communities, and atrocity victims would object that their protection was traded for the inviolability of their rulers; they are structurally absent from the diplomatic fora where the norm is administered, and their absence is codified rather than accidental (domestic jurisdiction bars their standing). Exiled opposition and diaspora groups are also outside the conversation. Humanitarian organizations are present but only on consent.
% DISAPPEARANCE_RATIONALE: If territorial inviolability vanished overnight, the system would reorganize around capacity and alliance: weak states would lose their principal legal shield, great powers would expand into spheres of influence within weeks, humanitarian access would become a function of military capability rather than consent, and recognition practice, treaty stability, and the entire UN Charter order would have to be reconstituted on a different principle. The people who would gain most immediately are intervention-capable states and populations facing imminent atrocity; the people who would lose most immediately are incumbents of weak states and populations in contested regions.
% FOUNDING_PROBLEM: The religious and dynastic wars of the sixteenth and seventeenth centuries: no principle delimited who had jurisdiction where, so confessional and dynastic claims generated continuous war. The arrangement was built to establish mutual jurisdictional recognition so that differences could be pursued without universal war.
% FOUNDING_PROBLEM_CORROBORATION: The beneficiaries (state governments) attest the founding problem is still live, citing continuing interstate war and the risk of escalation spirals. Outside the benefiting set: revisionist international-relations historians (Osiander, Krasner, Teschke) attest that the settlement was originally about dynastic and imperial rights rather than a war-limitation doctrine; atrocity-prevention advocates (the ICISS architects, human rights organizations, the ICC's Office of the Prosecutor) attest that the war-limitation problem is substantially solved while a different problem, protection, was never addressed by the norm at all; and populations under authoritarian rule have no standing to attest anything, which is itself the structural fact the norm creates.
narrative_ontology:disappearance_verdict(westphalia_sovereignty__absolute_non_intervention, world_rearranges).
narrative_ontology:founding_problem_status(westphalia_sovereignty__absolute_non_intervention, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(westphalia_sovereignty__absolute_non_intervention, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(westphalia_sovereignty__absolute_non_intervention, 'none', 1).
narrative_ontology:epsilon_provenance(westphalia_sovereignty__absolute_non_intervention, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(westphalia_sovereignty__absolute_non_intervention_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(westphalia_sovereignty__absolute_non_intervention, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(westphalia_sovereignty__absolute_non_intervention_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored from the constraint's actual operation, not from the reading's self-description. Extractiveness (0.62) is high but not extreme: the norm delivers a real public good, mutual jurisdictional recognition that reduces interstate war and shields weak states, which is why this is not a pure snare; but the same rule transfers impunity to incumbents and removes external redress for populations, which is why it is not a rope. Suppression (0.71) is high because the norm does not merely permit non-interference, it forecloses the alternatives: humanitarian access requires consent, support for secession is characterized as interference, and accountability mechanisms are routed through state consent. Accessibility collapse (0.58) is moderate: alternatives (Chapter VII enforcement, R2P, ICC jurisdiction, recognized intervention) exist and are used selectively, so the collapse is substantial but not complete. Resistance (0.56) comes from the conditional-responsibility reading, from populations who flee or resist, from humanitarian organizations, and from human-rights constituencies. Theater (0.44) is moderate-high: the norm is proclaimed categorically while enforcement is selective and great-power breaches are tolerated, so a substantial fraction of activity is the performance of categoricality rather than its application. The temporal series are authored on a single shared grid (1945, 1960, 1975, 1990, 2005, 2025) so every metric is specified at every point; the 1975 peak records post-colonial consolidation of the norm, the 1990-2005 trough records the interventionist and R2P period, and the 2025 rebound records renewed absolutist assertion.
 *
 * PERSPECTIVAL GAP:
 *   From the incumbent government's seat the norm is the substance of order: it is what makes a state a state, and intervention talk threatens the whole system. From the atrocity-affected population's seat the same norm is the legal form of abandonment: the barrier that prevents anyone from acting is experienced as a wall, not as an order. From the great power's seat it is a default that can be set aside when convenient. From the humanitarian organization's seat it is a consent regime that converts access into a bargaining chip. The identical legal structure computes as protection, as prison, as instrument, and as obstacle depending on where you sit, and that divergence is produced by the structural data rather than asserted.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: incumbent state governments (immunity from external review, constrained exit, low d) and great-power governments (immunity plus arbitrage, lowest d because their capacity converts the norm into an optional constraint). Victims: atrocity-affected populations (trapped, high d), minority and secessionist communities (trapped, high d), and humanitarian protection organizations (constrained rather than trapped, moderate-high d because consent withdrawal is a real cost but they can operate elsewhere). Exiled opposition is excluded rather than targeted: the norm denies standing rather than imposing a direct cost, though exclusion is experienced as a cost. The international-law scholar is analytical, neither collecting nor paying. No directionality override is authored: the derivation from beneficiary/victim declaration plus exit options already distinguishes the arbitrage seat from the constrained seats at the same nominal power level.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the norm's coordination function is still live. If it is, the arrangement is a tangled rope: real coordination plus asymmetric extraction through the same structure. If the war-limitation function has atrophied while the immunity function continues, the arrangement is closer to a snare with a legitimating story. The authored claim is tangled_rope because interstate war remains substantially constrained by the norm and weak states remain substantially protected by it; the extraction rides on the coordination rather than replacing it. The theater ratio (0.44) records the pressure toward the snare reading: a substantial share of the norm's activity is the ritual assertion of categoricality that no seat, including its beneficiaries, treats as unconditional. The distinction matters for remedies: if the coordination is genuine, reform should preserve it while redistributing the extraction (which is what the conditional reading claims to do); if it is cover, only dismantling redistributes anything.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_commitment_absolute_non_intervention,
    'This story instantiates one reading of the westphalia_sovereignty kernel (absolute_non_intervention). Where is the disagreement with its siblings located, and what would change if a different reading were adopted?',
    'Cross-reading comparison of the three compiled constraint stories on the same referent, the standing arrangement of territorial jurisdiction: compare epsilon, beneficiary and victim sets, and claimed types across absolute_non_intervention, conditional_responsibility, and graded_sovereignty.',
    'If the disagreement is located only in the normative premise (does conduct condition standing?), the readings should share a referent and differ mainly in beneficiary and victim assignment. If epsilon differs sharply across readings, they are not measuring the same arrangement and the kernel decomposition needs revision.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(reading_commitment_absolute_non_intervention, conceptual, 'Committer-frame: this constraint is one reading of the sovereignty kernel.').

omega_variable(
    sibling_conditional_responsibility_delta,
    'What would the conditional_responsibility reading change structurally in this story?',
    'Author the sibling story and compare: its beneficiary set should include populations under authoritarian control as direct beneficiaries of intervention legitimacy, its incumbent-government immunity claim should be sharply reduced, and its suppression metric should describe suppression of atrocity rather than suppression of intervention.',
    'If the conditional reading''s epsilon over the same referent is much lower, the difference is exactly the extraction the absolute reading adds by excluding those populations from the victim set. If it is similar, the readings differ in distribution rather than in quantity.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_conditional_responsibility_delta, conceptual, 'Structural delta to the conditional_responsibility sibling.').

omega_variable(
    sibling_graded_sovereignty_delta,
    'What would the graded_sovereignty reading change structurally in this story?',
    'Author the sibling story and compare: authority is capacity-calibrated, so its beneficiary set should include intervention-capable states more openly, its victim set should include populations in low-capacity territories penetrated at will, and its power distribution should be more differentiated than this reading''s flat equality.',
    'Graded sovereignty would relocate the extraction from populations excluded from standing to populations in weak states penetrated at will. Total extraction may be similar while its distribution differs sharply, which is the substantive difference between the readings.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_graded_sovereignty_delta, conceptual, 'Structural delta to the graded_sovereignty sibling.').

omega_variable(
    coordination_extraction_boundary,
    'Does categorical non-intervention primarily limit interstate war (coordination), or primarily secure incumbent rule (extraction)?',
    'Comparative historical analysis of interstate war rates against internal repression levels across periods of strong and weak non-intervention norms, plus the natural experiments where the norm was suspended (Kosovo 1999, Iraq 2003, Libya 2011) and consequences measured for both war and protection.',
    'If coordination dominates, the constraint is closer to rope and the extraction is a contingent distributional choice. If extraction dominates, the constraint is closer to snare and the war-limitation story is cover. This drives the tangled_rope versus snare classification directly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_boundary, empirical, 'Whether the norm''s coordination function or its extraction function is primary.').

omega_variable(
    victim_set_boundary,
    'Should populations under authoritarian control be counted as victims of this constraint, or as parties external to it?',
    'Assess causal attribution: would their position be materially different under a conditional or graded reading? Note that the reading''s own defenders hold that atrocity victims are harmed by their government, not by the norm, and that the norm merely declines to add a second harm.',
    'If they are victims, epsilon rises and the constraint is substantially extractive for them. If they are external, epsilon falls and the extraction is confined to the diplomatic costs of would-be interveners. Authored as a preference because the answer depends on whether ''victim'' means harmed-by or failed-to-be-protected-by.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_set_boundary, preference, 'Whether populations under authoritarian rule are inside or outside the victim set.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(westphalia_sovereignty__absolute_non_intervention, 1945, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(west_tr_t1945, westphalia_sovereignty__absolute_non_intervention, theater_ratio, 1945, 0.2).
narrative_ontology:measurement(west_tr_t1960, westphalia_sovereignty__absolute_non_intervention, theater_ratio, 1960, 0.26).
narrative_ontology:measurement(west_tr_t1975, westphalia_sovereignty__absolute_non_intervention, theater_ratio, 1975, 0.33).
narrative_ontology:measurement(west_tr_t1990, westphalia_sovereignty__absolute_non_intervention, theater_ratio, 1990, 0.38).
narrative_ontology:measurement(west_tr_t2005, westphalia_sovereignty__absolute_non_intervention, theater_ratio, 2005, 0.47).
narrative_ontology:measurement(west_tr_t2025, westphalia_sovereignty__absolute_non_intervention, theater_ratio, 2025, 0.44).

% Extraction over time
narrative_ontology:measurement(west_be_t1945, westphalia_sovereignty__absolute_non_intervention, base_extractiveness, 1945, 0.45).
narrative_ontology:measurement(west_be_t1960, westphalia_sovereignty__absolute_non_intervention, base_extractiveness, 1960, 0.52).
narrative_ontology:measurement(west_be_t1975, westphalia_sovereignty__absolute_non_intervention, base_extractiveness, 1975, 0.58).
narrative_ontology:measurement(west_be_t1990, westphalia_sovereignty__absolute_non_intervention, base_extractiveness, 1990, 0.53).
narrative_ontology:measurement(west_be_t2005, westphalia_sovereignty__absolute_non_intervention, base_extractiveness, 2005, 0.5).
narrative_ontology:measurement(west_be_t2025, westphalia_sovereignty__absolute_non_intervention, base_extractiveness, 2025, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(west_su_t1945, westphalia_sovereignty__absolute_non_intervention, suppression_requirement, 1945, 0.48).
narrative_ontology:measurement(west_su_t1960, westphalia_sovereignty__absolute_non_intervention, suppression_requirement, 1960, 0.6).
narrative_ontology:measurement(west_su_t1975, westphalia_sovereignty__absolute_non_intervention, suppression_requirement, 1975, 0.72).
narrative_ontology:measurement(west_su_t1990, westphalia_sovereignty__absolute_non_intervention, suppression_requirement, 1990, 0.68).
narrative_ontology:measurement(west_su_t2005, westphalia_sovereignty__absolute_non_intervention, suppression_requirement, 2005, 0.63).
narrative_ontology:measurement(west_su_t2025, westphalia_sovereignty__absolute_non_intervention, suppression_requirement, 2025, 0.71).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(westphalia_sovereignty__absolute_non_intervention, identity_coordination).
narrative_ontology:affects_constraint(westphalia_sovereignty__absolute_non_intervention, westphalia_sovereignty__conditional_responsibility).
narrative_ontology:affects_constraint(westphalia_sovereignty__absolute_non_intervention, westphalia_sovereignty__graded_sovereignty).

% DUAL FORMULATION NOTE:
% Constraint family for the westphalia_sovereignty kernel. The three readings share one referent (the standing arrangement of territorial jurisdiction) and one kernel commitment, and differ on the single structural premise of whether conduct or capacity conditions inviolability. This reading is the upstream, most codified member (Charter text plus customary practice) and is cited as evidence by both siblings, since the conditional reading argues from within the non-intervention regime's exceptions and the graded reading describes the regime's actual operation. Family members are linked via affects_constraints so contamination analysis propagates across the decomposition.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

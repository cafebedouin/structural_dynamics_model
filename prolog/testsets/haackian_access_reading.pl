% ============================================================================
% CONSTRAINT STORY: haackian_access_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_haackian_access_reading, []).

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
 *   constraint_id: haackian_access_reading
 *   human_readable: Haackian Access/Justification Split (Sociology-of-Discovery Reading of the Objectivity Ideal)
 *   domain: epistemology/philosophy_of_social_science
 *
 * SUMMARY:
 *   This story instantiates the Haackian reading of the contested
 *   'objectivity ideal' kernel. The kernel asks what it would mean for
 *   inquiry to be objective in the face of standpoint theory's challenge that
 *   social position shapes knowledge. This reading — following Susan Haack's
 *   distinction between the context of discovery and the context of
 *   justification — holds that position determines who is likely to find and
 *   record evidence, but has zero bearing on what justifies a belief once
 *   found. 'Objectivity' talk about seats is, on this reading, at most
 *   sociology of discovery and must not be conflated with epistemology of
 *   justification. This collapses what standpoint theorists present as a deep
 *   epistemological claim into something much weaker: an uncontroversial
 *   observation about who tends to notice what, carrying no implications for
 *   how claims should be weighted once on the table. Sibling readings
 *   (convergentist_reading, practice_reading,
 *   standpoint_emancipatory_reading) are NOT part of this story; they are
 *   separate constraints linked via network.affects_constraints, each with
 *   its own epsilon and stakeholder structure.
 *
 * KEY AGENTS:
 *   - analytic_epistemologists_defending_warrant_neutrality: institutional/analytical — beneficiary of the split, gains a clean defense against standpoint challenges
 *   - disciplinary_gatekeepers_in_evidence_based_fields: institutional/arbitrage — beneficiary, uses the split to process contested claims without adjudicating standpoint metaphysics
 *   - marginalized_knowers_in_evidence_poor_domains: powerless/trapped — payer, bears the cost of having privileged access stripped of epistemic weight
 *   - standpoint_theorists: organized/constrained — excluded, their strongest formulations are not engaged on this reading's own terms
 *   - philosophy_of_science_adjudicators: analytical/analytical — observer, assesses whether the split is genuine clarification or definitional foreclosure
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(haackian_access_reading, 0.22).
domain_priors:suppression_score(haackian_access_reading, 0.18).
domain_priors:theater_ratio(haackian_access_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(haackian_access_reading, extractiveness, 0.22).
narrative_ontology:constraint_metric(haackian_access_reading, suppression_requirement, 0.18).
narrative_ontology:constraint_metric(haackian_access_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(haackian_access_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(haackian_access_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(haackian_access_reading, rope).
narrative_ontology:human_readable(haackian_access_reading, "Haackian Access/Justification Split (Sociology-of-Discovery Reading of the Objectivity Ideal)").
narrative_ontology:topic_domain(haackian_access_reading, "epistemology/philosophy_of_social_science").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(haackian_access_reading, 'dd2ce518-5338-4312-b08a-247ca63aafb5').
narrative_ontology:cs_kernel_codification('dd2ce518-5338-4312-b08a-247ca63aafb5', distributed).
narrative_ontology:cs_authority_grounding('dd2ce518-5338-4312-b08a-247ca63aafb5', expertise).
narrative_ontology:cs_interpretation_layer_present('dd2ce518-5338-4312-b08a-247ca63aafb5').
narrative_ontology:cs_reading_relation('dd2ce518-5338-4312-b08a-247ca63aafb5', haackian_access_reading__standpoint_emancipatory_reading, coexists_with).
narrative_ontology:cs_reading_relation('dd2ce518-5338-4312-b08a-247ca63aafb5', haackian_access_reading__convergentist_reading, influences).
narrative_ontology:cs_reading_relation('dd2ce518-5338-4312-b08a-247ca63aafb5', haackian_access_reading__practice_reading, coexists_with).
narrative_ontology:cs_axiom('dd2ce518-5338-4312-b08a-247ca63aafb5', foundational, justification_is_position_independent).
narrative_ontology:cs_axiom_status(justification_is_position_independent, holdable).
narrative_ontology:cs_axiom_grounding('dd2ce518-5338-4312-b08a-247ca63aafb5', justification_is_position_independent, conventional).
narrative_ontology:cs_axiom('dd2ce518-5338-4312-b08a-247ca63aafb5', secondary, discovery_sociology_carries_no_warrant_premium).
narrative_ontology:cs_axiom_status(discovery_sociology_carries_no_warrant_premium, holdable).
narrative_ontology:cs_axiom_grounding('dd2ce518-5338-4312-b08a-247ca63aafb5', discovery_sociology_carries_no_warrant_premium, instrumental).
narrative_ontology:cs_reference_frame('dd2ce518-5338-4312-b08a-247ca63aafb5', warrant_neutral_justification_tradition).
narrative_ontology:cs_drift_state('dd2ce518-5338-4312-b08a-247ca63aafb5', post_standpoint_theory_challenge, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('dd2ce518-5338-4312-b08a-247ca63aafb5', '').
narrative_ontology:cs_kernel_id(haackian_access_reading, objectivity_ideal).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(haackian_access_reading, analytic_epistemologists_defending_warrant_neutrality).
narrative_ontology:constraint_beneficiary(haackian_access_reading, disciplinary_gatekeepers_in_evidence_based_fields).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(haackian_access_reading, marginalized_knowers_in_evidence_poor_domains).
narrative_ontology:constraint_vindicates(haackian_access_reading, justification_is_position_independent).
narrative_ontology:constraint_vindicates(haackian_access_reading, standpoint_access_is_sociological_not_epistemic).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold and teach the position that warrant is adjudicated by evidential relations alone, independent of the knower's social position. The access/justification split vindicates their existing framework and requires no revision to standard theories of justification (foundherentism, reliabilism, coherentism) in light of standpoint theory's challenge.
narrative_ontology:constraint_stakeholder(haackian_access_reading, analytic_epistemologists_defending_warrant_neutrality, beneficiary,
    institutional, civilizational, analytical, global).

% Journal editors, grant reviewers, and tenure committees in fields where standpoint-based claims to epistemic authority (e.g. 'my position gives my testimony special evidential weight') are treated with suspicion. The reading licenses them to accept the sociological fact of differential access while declining to grant any resulting differential weight in adjudicating competing claims.
narrative_ontology:constraint_stakeholder(haackian_access_reading, disciplinary_gatekeepers_in_evidence_based_fields, beneficiary,
    institutional, generational, arbitrage, national).

% Occupy social positions (e.g., within abusive institutions, under surveillance regimes, inside occupational hazards) that give them first or privileged causal access to evidence others cannot easily obtain. Under this reading, their privileged access generates no corresponding epistemic premium once their testimony reaches adjudication — it must compete on ordinary evidential terms, stripped of any standpoint-conferred warrant boost, even though gathering the evidence may have cost them disproportionately in risk, labor, or credibility exposure.
narrative_ontology:constraint_stakeholder(haackian_access_reading, marginalized_knowers_in_evidence_poor_domains, payer,
    powerless, biographical, trapped, national).

% Argue that social position does more than determine who finds evidence first — it can constitute a distinctive epistemic vantage that alters what counts as salient, crediblle, or even visible as evidence. This reading treats their central claim as, at best, a confused restatement of discovery sociology and does not engage their strongest formulations (e.g. strong objectivity, situated knowledge) as live epistemological challenges.
narrative_ontology:constraint_stakeholder(haackian_access_reading, standpoint_theorists, excluded,
    organized, generational, constrained, global).

% Assess competing readings of the objectivity ideal kernel. Can evaluate whether the access/justification split is a genuine conceptual clarification or a move that quietly forecloses standpoint theory's strongest claims by definitional fiat.
narrative_ontology:constraint_stakeholder(haackian_access_reading, philosophy_of_science_adjudicators, observer,
    analytical, civilizational, analytical, universal).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a disciplinary vocabulary distinguishing the sociology of who discovers evidence from the epistemology of what justifies belief, allowing fields to process claims from differently-positioned knowers without having to adjudicate contested metaphysical claims about situated knowledge on a case-by-case basis.
% TRANSFER_FUNCTION: Moves interpretive authority over contested evidence claims toward standard warrant-neutral adjudication procedures and away from standpoint-indexed credibility claims; moves the burden of proof onto marginalized knowers to translate privileged access into warrant-neutral evidence rather than to claim epistemic standing from position.
% ABSENT_VOICES: Standpoint theorists whose strongest formulations (strong objectivity, situated/partial knowledge, epistemic privilege arguments) are treated as already-answered rather than engaged; marginalized knowers whose testimony is evaluated purely on reconstructed evidential merit, discounting the costs and risks of occupying the position that generated the access.
% DISAPPEARANCE_RATIONALE: Gatekeepers and analytic epistemologists would say little changes materially — adjudication procedures already function this way in practice. Standpoint theorists and marginalized knowers would say its disappearance would reopen space for position-indexed epistemic claims to be taken seriously as warrant-relevant, not merely as sociology, changing which claims get heard and how they are weighted.
% FOUNDING_PROBLEM: Responds to standpoint theory's challenge that who you are and where you stand shapes not just what evidence you encounter but what counts as evidence and how claims should be weighted — a challenge perceived by analytic epistemologists as threatening to collapse justification into identity politics or make warrant itself position-relative.
% FOUNDING_PROBLEM_CORROBORATION: Analytic epistemologists within the tradition attest the split preserves a needed distinction and resolves a confusion in the standpoint literature. Standpoint theorists and several philosophers of science working outside the analytic tradition (e.g. feminist epistemologists, science studies scholars) attest the split does not resolve their argument but rather re-describes it in terms that assume the conclusion — no corroboration from a source outside the reading's own camp has been identified that validates the split as a genuine resolution rather than a restatement of the contested premise.
narrative_ontology:disappearance_verdict(haackian_access_reading, contested).
narrative_ontology:founding_problem_status(haackian_access_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(haackian_access_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-07',
    'unspecified', 'agent/example_platform_commission.json',
    'claude-sonnet-5', 'unspecified').
narrative_ontology:story_seed(haackian_access_reading, 'none', 1).
narrative_ontology:epsilon_provenance(haackian_access_reading, 0.22, 'claude-sonnet-5', 'seated_skepticism_2026_20261207_230032', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(haackian_access_reading_tests).
:- end_tests(haackian_access_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is kept low (0.22 at interval end) because this reading is primarily a conceptual move, not an enforced institutional mechanism — no one is coerced into accepting the discovery/justification split, and the cost it imposes on marginalized knowers is diffuse and indirect (a missed epistemic premium, not a direct transfer). Suppression is similarly low (0.18): the split does not actively prevent standpoint theorists from arguing their position, it simply declines to grant it special status once articulated. Theater ratio is moderate (0.3) reflecting that some of the split's rhetorical force — presenting itself as settling rather than re-describing the dispute — is performative relative to its actual argumentative content. Accessibility collapse is modest (0.3): standpoint theorists remain free to contest the split in the literature; it has not foreclosed the debate, only reframed its terms in one camp's favor. Resistance is substantial (0.55) because standpoint theorists and allied philosophers of science actively contest this framing as question-begging.
 *
 * DIRECTIONALITY LOGIC:
 *   Analytic epistemologists and disciplinary gatekeepers are coded as beneficiaries: the split vindicates a framework they already hold and relieves them of the burden of engaging standpoint theory's strongest claims as live epistemological challenges. Marginalized knowers are coded as payers: they do the work of occupying costly, risky, or surveilled positions that generate privileged access to evidence, and this reading ensures that access converts to zero epistemic premium at the point of adjudication — the costs of position are borne, but the standpoint-specific epistemic benefit is denied. Standpoint theorists are excluded rather than payers in the direct sense: their argument is not defeated on its own terms but redescribed as something weaker, which structurally excludes their strongest formulations from the conversation this reading permits.
 *
 * MANDATROPHY ANALYSIS:
 *   The discovery/justification split was originally a genuine conceptual clarification addressing a real problem: some standpoint theory rhetoric did conflate 'I noticed this because of where I stand' with 'my standing makes my claim more true.' To the extent that conflation persists in some standpoint arguments, this reading's founding problem remains partly live. But to the extent that standpoint theory's stronger formulations (strong objectivity, situated knowledge as partially constitutive of what counts as evidence) were never guilty of that conflation, the split's continued deployment against those formulations is a mandatrophied use of a tool built for a narrower problem — it now does work (foreclosing a live epistemological debate) beyond what its founding justification (clarifying a logical distinction) licenses.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    discovery_justification_boundary_stability,
    'Is the discovery/justification distinction a stable, principled line, or does it quietly presuppose the very warrant-neutrality that standpoint theory contests — i.e., does drawing the line this way already assume the conclusion that position cannot bear on justification?',
    'Close analysis of cases where evidential salience (what counts as evidence at all, not merely what is found) appears shaped by position — if such cases exist and survive scrutiny, the discovery/justification line cannot be drawn as cleanly as this reading requires.',
    'If the boundary is unstable, this reading collapses into a restatement of its own conclusion rather than a resolution of the standpoint challenge, and the classification should shift toward recognizing genuine unresolved contest rather than settled clarification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(discovery_justification_boundary_stability, conceptual, 'Whether the discovery/justification split is a neutral distinction or a question-begging redescription.').

omega_variable(
    sibling_reading_foreclosure_scope,
    'Does adopting the Haackian reading merely compete with the standpoint_emancipatory_reading, or does it structurally foreclose the possibility of strong objectivity claims within any single coherent epistemological framework?',
    'Examine whether a philosopher could coherently hold both ''justification is strictly position-independent'' and ''social position is partially constitutive of epistemic warrant'' simultaneously, or whether these are logically incompatible within one framework.',
    'If logically incompatible, the reading_relations entry to standpoint_emancipatory_reading should be forecloses rather than coexists_with; this omega documents why coexists_with was chosen instead (different parties hold the two readings, and no single party is shown to hold both, which is the coexists_with criterion, but the tension is closer to the foreclosure boundary than most coexisting pairs).',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sibling_reading_foreclosure_scope, conceptual, 'Whether this reading logically forecloses or merely competes with the standpoint_emancipatory_reading.').

omega_variable(
    beneficiary_identification_contestability,
    'Is it accurate to code analytic epistemologists and disciplinary gatekeepers as ''beneficiaries'' of a conceptual distinction, or does this impute motive (defending institutional turf) where the honest account is simply that they find the argument correct?',
    'Survey argumentative practice: do defenders of the split primarily argue it on its logical merits independent of institutional consequence, or does the argument correlate strongly with institutional position in a way that suggests motivated reasoning?',
    'If the split is argued purely on logical merits independent of institutional stake, the beneficiary coding overstates self-interest in what may be a good-faith philosophical position; if correlated with institutional stake, the coding is apt and the FSM-adjacent dynamic (presenting a contested philosophical move as a settled logical point) is live.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_identification_contestability, empirical, 'Whether beneficiary coding of the split''s defenders reflects genuine self-interest or imputes motive onto a good-faith philosophical position.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(haackian_access_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(haac_tr_t0, haackian_access_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(haac_tr_t8, haackian_access_reading, theater_ratio, 8, 0.25).
narrative_ontology:measurement(haac_tr_t16, haackian_access_reading, theater_ratio, 16, 0.27).
narrative_ontology:measurement(haac_tr_t24, haackian_access_reading, theater_ratio, 24, 0.28).
narrative_ontology:measurement(haac_tr_t32, haackian_access_reading, theater_ratio, 32, 0.29).
narrative_ontology:measurement(haac_tr_t40, haackian_access_reading, theater_ratio, 40, 0.3).

% Extraction over time
narrative_ontology:measurement(haac_be_t0, haackian_access_reading, base_extractiveness, 0, 0.16).
narrative_ontology:measurement(haac_be_t8, haackian_access_reading, base_extractiveness, 8, 0.18).
narrative_ontology:measurement(haac_be_t16, haackian_access_reading, base_extractiveness, 16, 0.19).
narrative_ontology:measurement(haac_be_t24, haackian_access_reading, base_extractiveness, 24, 0.2).
narrative_ontology:measurement(haac_be_t32, haackian_access_reading, base_extractiveness, 32, 0.21).
narrative_ontology:measurement(haac_be_t40, haackian_access_reading, base_extractiveness, 40, 0.22).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(haackian_access_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(haackian_access_reading, identity_coordination).
narrative_ontology:affects_constraint(haackian_access_reading, convergentist_reading).
narrative_ontology:affects_constraint(haackian_access_reading, practice_reading).
narrative_ontology:affects_constraint(haackian_access_reading, standpoint_emancipatory_reading).

% DUAL FORMULATION NOTE:
% This constraint is one of four stories decomposing the single natural-language concept 'the objectivity ideal' (kernel_id: objectivity_ideal) into structurally distinct readings, per the epsilon-invariance principle. haackian_access_reading (this story) treats standpoint as sociology of discovery only, low extraction, rope-adjacent. standpoint_emancipatory_reading treats standpoint as partially constitutive of warrant, higher extraction from the dominant-position perspective. convergentist_reading and practice_reading locate objectivity in aggregation and disciplined practice respectively. Each story carries its own epsilon, stakeholders, and classification; they are linked here rather than merged because measuring 'objectivity' through each reading's lens yields materially different extraction profiles — exactly the signal that indicates separate constraints rather than one observer-relative constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

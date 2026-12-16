% ============================================================================
% CONSTRAINT STORY: remonstrance_authority__magistrate_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [HISTORICAL]
% ============================================================================

:- module(constraint_remonstrance_authority__magistrate_reading, []).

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
 *   constraint_id: remonstrance_authority__magistrate_reading
 *   human_readable: Right of Remonstrance of the Sovereign Courts (Magistrate Reading)
 *   domain: constitutional_history/political_economy/legal_authority
 *
 * SUMMARY:
 *   In the ancien rÃ©gime, royal edicts had to be registered by the sovereign
 *   courts, and the parlements could refuse and address remonstrances to the
 *   king; the crown could compel registration in a lit de justice, exile the
 *   magistrates, or (Maupeou, 1771) abolish the courts outright. This story
 *   instantiates the magistrate reading of the remonstrance-authority kernel:
 *   the right as a fundamental constitutional mechanism preserving ancient
 *   liberties against arbitrary innovation. The structural data records what
 *   the reading's own framing understates: the magistracy that exercises the
 *   check is tax-exempt, its offices are venal property, and fiscal edicts
 *   blocked by the courts left the burden on the non-exempt. Îµ's referent is
 *   the standing remonstrance arrangement, not the reading's endorsed
 *   alternative.
 *
 * KEY AGENTS:
 *   - parlement_magistrates: exercises the remonstrance, benefits from tax exemption and venal offices, bears royal override (powerful/identity_locked)
 *   - bourbon_crown: sets the fiscal agenda and the terms of the check, bears the revenue loss (institutional/constrained)
 *   - taille_payers: bears the fiscal incidence the veto preserves (powerless/trapped)
 *   - patriot_public: benefits from the liberty discourse, supports the courts without controlling them (organized/constrained)
 *   - estates_general: excluded representative body, dormant since 1614 (powerless/trapped)
 *   - constitutional_historians: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(remonstrance_authority__magistrate_reading, 0.82).
domain_priors:suppression_score(remonstrance_authority__magistrate_reading, 0.68).
domain_priors:theater_ratio(remonstrance_authority__magistrate_reading, 0.65).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(remonstrance_authority__magistrate_reading, extractiveness, 0.82).
narrative_ontology:constraint_metric(remonstrance_authority__magistrate_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(remonstrance_authority__magistrate_reading, theater_ratio, 0.65).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(remonstrance_authority__magistrate_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(remonstrance_authority__magistrate_reading, resistance, 0.7).

% --- Constraint claim ---
narrative_ontology:constraint_claim(remonstrance_authority__magistrate_reading, tangled_rope).
narrative_ontology:human_readable(remonstrance_authority__magistrate_reading, "Right of Remonstrance of the Sovereign Courts (Magistrate Reading)").
narrative_ontology:topic_domain(remonstrance_authority__magistrate_reading, "constitutional_history/political_economy/legal_authority").

domain_priors:requires_active_enforcement(remonstrance_authority__magistrate_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(remonstrance_authority__magistrate_reading, 'a64871d6-6576-42cd-ac14-cd844563425a').
narrative_ontology:cs_kernel_codification('a64871d6-6576-42cd-ac14-cd844563425a', formalized).
narrative_ontology:cs_authority_grounding('a64871d6-6576-42cd-ac14-cd844563425a', lineage).
narrative_ontology:cs_interpretation_layer_present('a64871d6-6576-42cd-ac14-cd844563425a').
narrative_ontology:cs_reading_relation('a64871d6-6576-42cd-ac14-cd844563425a', remonstrance_authority__crown_reading, coexists_with).
narrative_ontology:cs_axiom('a64871d6-6576-42cd-ac14-cd844563425a', foundational, ancient_liberties_bind_crown).
narrative_ontology:cs_axiom_status(ancient_liberties_bind_crown, holdable).
narrative_ontology:cs_axiom_grounding('a64871d6-6576-42cd-ac14-cd844563425a', ancient_liberties_bind_crown, deontological).
narrative_ontology:cs_axiom('a64871d6-6576-42cd-ac14-cd844563425a', foundational, registration_is_validity_condition).
narrative_ontology:cs_axiom_status(registration_is_validity_condition, holdable).
narrative_ontology:cs_axiom_grounding('a64871d6-6576-42cd-ac14-cd844563425a', registration_is_validity_condition, conventional).
narrative_ontology:cs_reference_frame('a64871d6-6576-42cd-ac14-cd844563425a', ancient_constitution_fundamental_law).
narrative_ontology:cs_drift_state('a64871d6-6576-42cd-ac14-cd844563425a', pre_revolutionary_crisis, gap(authority_erosion, severe, false)).
narrative_ontology:cs_created_at('a64871d6-6576-42cd-ac14-cd844563425a', '').
narrative_ontology:cs_kernel_id(remonstrance_authority__magistrate_reading, remonstrance_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(remonstrance_authority__magistrate_reading, parlement_magistrates).
narrative_ontology:constraint_victim(remonstrance_authority__magistrate_reading, taille_payers).
narrative_ontology:constraint_victim(remonstrance_authority__magistrate_reading, parlement_magistrates).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(remonstrance_authority__magistrate_reading, patriot_public).
narrative_ontology:constraint_vindicates(remonstrance_authority__magistrate_reading, fundamental_laws_doctrine).
narrative_ontology:constraint_vindicates(remonstrance_authority__magistrate_reading, registration_as_validity_condition).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Magistrates of the sovereign courts who examine royal edicts, refuse registration, and draft remonstrances. Their offices are venal property and their status carries tax exemption, so the check they administer also protects what they hold. When the crown overrides them in a lit de justice, exiles them, or abolishes the courts (Maupeou, 1771), they bear that cost directly; exit is locked because office, professional identity, and family fortune are one thing.
narrative_ontology:constraint_stakeholder(remonstrance_authority__magistrate_reading, parlement_magistrates, payer,
    powerful, biographical, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(remonstrance_authority__magistrate_reading, parlement_magistrates, beneficiary).

% The king's council and its fiscal ministers (Machault, Turgot, Necker, Brienne) who must have edicts registered to levy revenue. They can compel registration, exile magistrates, or remake the courts, but each override spends legitimacy and provincial support. Their horizon is dynastic solvency; exit is constrained because governing without the courts means abandoning the legal forms through which the monarchy rules.
narrative_ontology:constraint_stakeholder(remonstrance_authority__magistrate_reading, bourbon_crown, agenda_setter,
    institutional, generational, constrained, national).

% Non-privileged taxpayers (peasants, artisans, and roturiers subject to the taille and war taxes) who carry the burden that blocked fiscal edicts leave unequally distributed. They have no seat in the courts that speak for the nation and no way out of the taxable base; their condition changes only if exemptions are shared or an assembly is convened.
narrative_ontology:constraint_stakeholder(remonstrance_authority__magistrate_reading, taille_payers, payer,
    powerless, biographical, trapped, national).

% Parisian and provincial publics who read the printed remonstrances and rally to the magistrates as defenders of liberty. They gain a political language and a channel of opposition, but they do not control the courts, and their support is drawn on when it suits the magistrates.
narrative_ontology:constraint_stakeholder(remonstrance_authority__magistrate_reading, patriot_public, beneficiary,
    organized, biographical, constrained, national).

% The representative assembly of the kingdom, dormant since 1614. It would claim the representative function the parlements exercise without election; it cannot convene itself and must be summoned by the crown, so it has no seat in the constitutional conversation until 1789.
narrative_ontology:constraint_stakeholder(remonstrance_authority__magistrate_reading, estates_general, excluded,
    powerless, generational, trapped, national).

% Analytical seat: historians and legal scholars who reconstruct the remonstrance's operation from court registers, ministerial papers, and fiscal records, neither collecting nor paying.
narrative_ontology:constraint_stakeholder(remonstrance_authority__magistrate_reading, constitutional_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(remonstrance_authority__magistrate_reading, parlement_magistrates).
narrative_ontology:fixing_cost_class(remonstrance_authority__magistrate_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Registration and public deliberation of royal legislation: an edict becomes law only after the sovereign courts have examined it against the kingdom's customs and fundamental laws and returned their remonstrances. The crown gets structured feedback and a publication channel, the governed get notice of what binds them, and the courts get a seat in the legislative process.
% TRANSFER_FUNCTION: Moves the incidence of taxation and the location of political authority: blocked or delayed fiscal edicts keep the burden on the non-exempt (taille and vingtiÃ¨me payers) while preserving the value of venal offices and tax exemptions; successful remonstrances shift authority from the crown's council to the sovereign courts.
% ABSENT_VOICES: The non-privileged taxpayers who carry the burden the veto preserves have no seat in the parlement; the Protestant and Jansenist subjects the courts condemned appear as objects of the courts' justice, not as parties; the dormant estates_general would claim the representative function the magistrates exercise without election. The parlements spoke for 'the nation' without convening it.
% DISAPPEARANCE_RATIONALE: The Maupeou experiment (1771-74) is the natural experiment: with the parlements abolished and remonstrance suspended, the crown registered and levied what it had wanted; restoration in 1774 reintroduced the blockage that produced the 1787-88 crisis and the summoning of the Estates-General. Both configurations yield a different fiscal and constitutional trajectory, so arrangements demonstrably depend on this constraint.
% FOUNDING_PROBLEM: How to make royal legislation lawful and known after the religious wars and the Fronde: the crown governed through the sovereign courts, which claimed to test edicts against the kingdom's fundamental laws. The right of remonstrance before registration was restored in 1715 by the Regency, which needed parlement support.
% FOUNDING_PROBLEM_CORROBORATION: The magistrates attest the problem as live (liberty against despotism); the crown's ministers (Machault, Maupeou, Turgot, Brienne) attest a different problem from outside the magistracy (registration as an administrative formality obstructed by a corps claiming to represent the nation); historians of the ancien rÃ©gime document the fiscal blockage without adopting either party's reading.
narrative_ontology:disappearance_verdict(remonstrance_authority__magistrate_reading, world_rearranges).
narrative_ontology:founding_problem_status(remonstrance_authority__magistrate_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(remonstrance_authority__magistrate_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(remonstrance_authority__magistrate_reading, 'none', 1).
narrative_ontology:epsilon_provenance(remonstrance_authority__magistrate_reading, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(remonstrance_authority__magistrate_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(remonstrance_authority__magistrate_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(remonstrance_authority__magistrate_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored for the standing arrangement on one shared time grid (1715, 1732, 1749, 1756, 1764, 1771, 1774, 1788). Base extractiveness rises from 0.35 to 0.82 as the fiscal conflict intensifies (the vingtiÃ¨me of 1749, wartime taxes, the 1787-88 crisis), with a dip at 1771 when the parlements were abolished and remonstrance suspended: the check was not operating, so the extraction it performs on the fisc dropped even as the magistracy's privileges persisted. Suppression requirement peaks at 1771 (0.85) and stands at 0.68 in 1788 because the crown's override machinery (lit de justice, exile, abolition) is what holds the arrangement. Theater rises to 0.65: remonstrances were printed and read as public political literature, and 'ancient liberties' discourse increasingly performed work that the courts' actual leverage could not. The claim is authored independently of these numbers: I judge the constraint a tangled_rope (a genuine registration and deliberation function plus asymmetric protection of fiscal privilege), not the rope the reading asserts.
 *
 * PERSPECTIVAL GAP:
 *   From the magistrates' seat the arrangement is a constitutional safeguard administered at personal risk; from the taxpayers' seat it is a privileged veto that keeps the burden on those with no seat; from the crown's seat it is an obstruction to be overridden. The engine computes each seat's type from the structural data; the divergence is the measurement, and the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: parlement_magistrates (tax exemption, venal office value, political authority). Victims: taille_payers (the fiscal incidence the veto preserves) and parlement_magistrates themselves in the override phase (lit de justice, exile, abolition). The crown is an agenda_setter seat but not a beneficiary: it bears the revenue loss and pays the legitimacy cost of overriding.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (lawful, known legislation) remains live; what has shifted is the function the check serves. The contested status marks that this classification does not decide whether the remonstrance is a constitutional check or a privilege cartel; the R5 consumer reads status x disappearance_verdict only, and world_rearranges with contested raises no zombie flag.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_committer_axis,
    'Which reading of the remonstrance-authority kernel holds: the magistrate reading (the right as constitutional check) or the crown reading (the right as minoritarian privilege veto)?',
    'Compare the sibling readings'' structural outputs over the same referent: the crown reading inverts the beneficiary/victim structure and treats the magistracy as extractor rather than guardian.',
    'Under the crown reading the magistracy is the sole beneficiary and the public the victim; under the magistrate reading the magistracy is also the instrument of liberty and a victim of royal override. Îµ stays reading-indexed over the same standing arrangement.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_committer_axis, conceptual, 'Kernel contest location: the legitimacy of the registration check.').

omega_variable(
    fiscal_incidence_ambiguity,
    'Does the remonstrance check reduce arbitrary taxation or protect fiscal privilege?',
    'Incidence analysis of the specific edicts blocked (vingtiÃ¨me, subvention, corvÃ©e, Brienne''s land tax) against the exemptions preserved for the magistracy and the exempt orders.',
    'If privilege-protective, effective extraction is high and taille_payers are the victims; if liberty-protective, the taxpayers are beneficiaries of the check and extraction is low.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(fiscal_incidence_ambiguity, empirical, 'Whether the fiscal veto served the exempt or the taxed.').

omega_variable(
    maupeou_counterfactual,
    'Would abolishing the remonstrance have enabled fiscal reform without destroying the constitutional order?',
    'The Maupeou experiment (1771-74): the reformed courts registered the edicts, but the reform was reversed within months of Louis XV''s death, and the restored parlements blocked the 1787-88 reforms.',
    'If reform was feasible, the constraint''s extraction dominates its coordination; if reform was politically unsustainable without the courts'' consent, the coordination function is real and the extraction is the price of consent.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(maupeou_counterfactual, empirical, 'Counterfactual fiscal reform under suppressed remonstrance.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(remonstrance_authority__magistrate_reading, 1715, 1789).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(remo_tr_t1715, remonstrance_authority__magistrate_reading, theater_ratio, 1715, 0.25).
narrative_ontology:measurement(remo_tr_t1732, remonstrance_authority__magistrate_reading, theater_ratio, 1732, 0.3).
narrative_ontology:measurement(remo_tr_t1749, remonstrance_authority__magistrate_reading, theater_ratio, 1749, 0.35).
narrative_ontology:measurement(remo_tr_t1756, remonstrance_authority__magistrate_reading, theater_ratio, 1756, 0.45).
narrative_ontology:measurement(remo_tr_t1764, remonstrance_authority__magistrate_reading, theater_ratio, 1764, 0.5).
narrative_ontology:measurement(remo_tr_t1771, remonstrance_authority__magistrate_reading, theater_ratio, 1771, 0.6).
narrative_ontology:measurement(remo_tr_t1774, remonstrance_authority__magistrate_reading, theater_ratio, 1774, 0.55).
narrative_ontology:measurement(remo_tr_t1788, remonstrance_authority__magistrate_reading, theater_ratio, 1788, 0.65).

% Extraction over time
narrative_ontology:measurement(remo_be_t1715, remonstrance_authority__magistrate_reading, base_extractiveness, 1715, 0.35).
narrative_ontology:measurement(remo_be_t1732, remonstrance_authority__magistrate_reading, base_extractiveness, 1732, 0.38).
narrative_ontology:measurement(remo_be_t1749, remonstrance_authority__magistrate_reading, base_extractiveness, 1749, 0.5).
narrative_ontology:measurement(remo_be_t1756, remonstrance_authority__magistrate_reading, base_extractiveness, 1756, 0.55).
narrative_ontology:measurement(remo_be_t1764, remonstrance_authority__magistrate_reading, base_extractiveness, 1764, 0.62).
narrative_ontology:measurement(remo_be_t1771, remonstrance_authority__magistrate_reading, base_extractiveness, 1771, 0.45).
narrative_ontology:measurement(remo_be_t1774, remonstrance_authority__magistrate_reading, base_extractiveness, 1774, 0.68).
narrative_ontology:measurement(remo_be_t1788, remonstrance_authority__magistrate_reading, base_extractiveness, 1788, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(remo_su_t1715, remonstrance_authority__magistrate_reading, suppression_requirement, 1715, 0.3).
narrative_ontology:measurement(remo_su_t1732, remonstrance_authority__magistrate_reading, suppression_requirement, 1732, 0.35).
narrative_ontology:measurement(remo_su_t1749, remonstrance_authority__magistrate_reading, suppression_requirement, 1749, 0.42).
narrative_ontology:measurement(remo_su_t1756, remonstrance_authority__magistrate_reading, suppression_requirement, 1756, 0.48).
narrative_ontology:measurement(remo_su_t1764, remonstrance_authority__magistrate_reading, suppression_requirement, 1764, 0.55).
narrative_ontology:measurement(remo_su_t1771, remonstrance_authority__magistrate_reading, suppression_requirement, 1771, 0.85).
narrative_ontology:measurement(remo_su_t1774, remonstrance_authority__magistrate_reading, suppression_requirement, 1774, 0.45).
narrative_ontology:measurement(remo_su_t1788, remonstrance_authority__magistrate_reading, suppression_requirement, 1788, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(remonstrance_authority__magistrate_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(remonstrance_authority__magistrate_reading, remonstrance_authority__crown_reading).

% DUAL FORMULATION NOTE:
% The remonstrance-authority kernel decomposes into two readings over one standing arrangement: the crown reading treats the right as a minoritarian veto protecting particularist privilege, the magistrate reading treats it as a constitutional mechanism preserving ancient liberties. They differ in beneficiary structure and in whether registration is constitutive of legality; Îµ is reading-indexed over the shared referent.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

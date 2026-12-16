% ============================================================================
% CONSTRAINT STORY: remonstrance_authority__crown_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2025-06-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_remonstrance_authority__crown_reading, []).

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
 *   constraint_id: remonstrance_authority__crown_reading
 *   human_readable: Remonstrance Veto over Royal Registration (Crown Reading)
 *   domain: legal/political/constitutional_history
 *
 * SUMMARY:
 *   The remonstrance right was the procedure by which the sovereign courts of
 *   the French monarchy examined royal edicts before registering them,
 *   presenting remonstrances that could delay, amend, or refuse a law. What
 *   had been a duty of publication became, by the eighteenth century, the
 *   practical veto that decided whether a new tax existed: the Crown could
 *   compel registration with a lit de justice, but the magistrates could
 *   reply with iteratives, strikes, and public protest, and each coercive
 *   victory tended to be reversed. This story is one reading of the
 *   remonstrance_authority kernel: the crown_reading, which holds that the
 *   procedure had become an illegitimate minoritarian veto protecting
 *   particularist privileges - corporate tax exemptions, venal office values,
 *   provincial immunities - against the fiscal authority the monarchy needed
 *   to avoid insolvency. The arrangement is not a pure swindle: the courts
 *   registered law, administered justice, and gave the taxed and the exempt a
 *   channel of counsel. But in the same structure the veto transferred
 *   effective consent over taxation from the Crown to a self-selecting
 *   corporation and the orders it represented.
 *
 * KEY AGENTS:
 *   - sovereign_crown: primary target (institutional/constrained) - bears the blocked revenue and the reversal of every coercive exit
 *   - parlement_magistrates: primary beneficiary and administrator of the veto (organized/constrained) - registers or refuses, holds office as property
 *   - privileged_orders: beneficiary (organized/mobile) - tax-exempt orders shielded by the veto
 *   - provincial_estates_and_pays_detats: beneficiary (organized/constrained) - provincial immunities defended through the courts
 *   - taxpaying_commoners: target without voice (powerless/trapped) - carries debt service and shifted burdens
 *   - crown_reform_ministers: excluded (powerful/constrained) - their fiscal programmes are refused and their careers end
 *   - constitutional_historians: analytical observer (analytical/analytical) - reconstructs both claims without adjudicating
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(remonstrance_authority__crown_reading, 0.78).
domain_priors:suppression_score(remonstrance_authority__crown_reading, 0.68).
domain_priors:theater_ratio(remonstrance_authority__crown_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(remonstrance_authority__crown_reading, extractiveness, 0.78).
narrative_ontology:constraint_metric(remonstrance_authority__crown_reading, suppression_requirement, 0.68).
narrative_ontology:constraint_metric(remonstrance_authority__crown_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(remonstrance_authority__crown_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(remonstrance_authority__crown_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(remonstrance_authority__crown_reading, tangled_rope).
narrative_ontology:human_readable(remonstrance_authority__crown_reading, "Remonstrance Veto over Royal Registration (Crown Reading)").
narrative_ontology:topic_domain(remonstrance_authority__crown_reading, "legal/political/constitutional_history").

domain_priors:requires_active_enforcement(remonstrance_authority__crown_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(remonstrance_authority__crown_reading, '89a9d243-5df0-416c-aabb-6eeffbf63a92').
narrative_ontology:cs_kernel_codification('89a9d243-5df0-416c-aabb-6eeffbf63a92', distributed).
narrative_ontology:cs_authority_grounding('89a9d243-5df0-416c-aabb-6eeffbf63a92', extraction).
narrative_ontology:cs_interpretation_layer_present('89a9d243-5df0-416c-aabb-6eeffbf63a92').
narrative_ontology:cs_reading_relation('89a9d243-5df0-416c-aabb-6eeffbf63a92', remonstrance_authority__magistrate_reading, coexists_with).
narrative_ontology:cs_axiom('89a9d243-5df0-416c-aabb-6eeffbf63a92', foundational, registration_is_ministerial_duty_not_consent).
narrative_ontology:cs_axiom_status(registration_is_ministerial_duty_not_consent, holdable).
narrative_ontology:cs_axiom_grounding('89a9d243-5df0-416c-aabb-6eeffbf63a92', registration_is_ministerial_duty_not_consent, conventional).
narrative_ontology:cs_axiom('89a9d243-5df0-416c-aabb-6eeffbf63a92', secondary, corporate_veto_serves_particularist_privilege).
narrative_ontology:cs_axiom_status(corporate_veto_serves_particularist_privilege, holdable).
narrative_ontology:cs_axiom_grounding('89a9d243-5df0-416c-aabb-6eeffbf63a92', corporate_veto_serves_particularist_privilege, instrumental).
narrative_ontology:cs_reference_frame('89a9d243-5df0-416c-aabb-6eeffbf63a92', plenary_royal_legislative_sovereignty).
narrative_ontology:cs_drift_state('89a9d243-5df0-416c-aabb-6eeffbf63a92', late_ancien_regime_fiscal_crisis, gap(authority_erosion, severe, true)).
narrative_ontology:cs_created_at('89a9d243-5df0-416c-aabb-6eeffbf63a92', '').
narrative_ontology:cs_kernel_id(remonstrance_authority__crown_reading, remonstrance_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(remonstrance_authority__crown_reading, parlement_magistrates).
narrative_ontology:constraint_beneficiary(remonstrance_authority__crown_reading, privileged_orders).
narrative_ontology:constraint_beneficiary(remonstrance_authority__crown_reading, provincial_estates_and_pays_detats).
narrative_ontology:constraint_victim(remonstrance_authority__crown_reading, sovereign_crown).
narrative_ontology:constraint_victim(remonstrance_authority__crown_reading, taxpaying_commoners).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the throne and claims the sole legislative will of the kingdom, yet cannot give an edict legal force without registration by the parlements. Bears the cost when registration is refused: revenue blocked, reforms stalled, authority contested in public. Can answer with a lit de justice, lettres de jussion, exile of the courts, or outright abolition, but the coercive victory of 1771 was reversed in 1774 and the second attempt in 1788 collapsed within months. Also depends on the robe for the ordinary administration of justice.
narrative_ontology:constraint_stakeholder(remonstrance_authority__crown_reading, sovereign_crown, payer,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(remonstrance_authority__crown_reading, sovereign_crown, agenda_setter).

% Hereditary and venal officeholders of the sovereign courts who examine, amend, or refuse the king's edicts before registering them. Refusal is backed by corporate solidarity, suspension of judicial business, and wide public support during fiscal crises. Their offices are property and carry tax exemptions and social standing, and they speak in the language of ancient liberties and fundamental laws. Office, family strategy, and corporate identity tie them to the courts; leaving means selling out.
narrative_ontology:constraint_stakeholder(remonstrance_authority__crown_reading, parlement_magistrates, beneficiary,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(remonstrance_authority__crown_reading, parlement_magistrates, agenda_setter).

% The nobility and higher clergy, largely exempt from the taille and other direct taxes. They do not sit in the parlements, but the exemptions they hold are what the veto protects when new direct taxes are blocked. They support the magistrates in crises and can be separated from them by court favour, pensions, or a well-managed assembly of notables.
narrative_ontology:constraint_stakeholder(remonstrance_authority__crown_reading, privileged_orders, beneficiary,
    organized, generational, mobile, national).

% The provincial assemblies of the pays d'etats such as Brittany, Languedoc, Burgundy, and Provence, which negotiate their own tax contributions and defend provincial immunities. Their consent is needed for some levies, and they use the parlements' refusals as cover while the parlements use their privileges as examples of what is at stake. Their interest is in the province's exemption rather than in the kingdom's fiscal capacity.
narrative_ontology:constraint_stakeholder(remonstrance_authority__crown_reading, provincial_estates_and_pays_detats, beneficiary,
    organized, generational, constrained, regional).

% The taxable population: peasants, artisans, and the non-exempt third estate subject to the taille, the gabelle, and seigneurial dues. They have no seat in the courts and no standing to remonstrate, but they carry the state's debt service and the shifted burden that follows from blocked reform. When the Crown cannot tax the exempt it borrows and raises indirect levies, and when it cannot borrow it calls an assembly in which the exempt speak first.
narrative_ontology:constraint_stakeholder(remonstrance_authority__crown_reading, taxpaying_commoners, payer,
    powerless, biographical, trapped, local).

% Turgot, Necker, Calonne, Brienne and their staffs, charged with closing the fiscal gap by taxing the exempt or by borrowing. Their programmes are refused registration, and they are dismissed or disgraced when the courts and the privileged orders prevail. They would argue that the veto drives the monarchy toward insolvency, but their voice is excluded from the settlement the courts and the orders accept.
narrative_ontology:constraint_stakeholder(remonstrance_authority__crown_reading, crown_reform_ministers, excluded,
    powerful, biographical, constrained, national).

% Scholars and jurists who reconstruct the constitutional claims of Crown and parlements from remonstrances, edicts, and litigation. They take no side in the fiscal dispute and can compare the rival readings against the archival record. They can see both the consent claim and the privilege claim at once, and can date when each became dominant.
narrative_ontology:constraint_stakeholder(remonstrance_authority__crown_reading, constitutional_historians, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(remonstrance_authority__crown_reading, parlement_magistrates).
narrative_ontology:fixing_cost_class(remonstrance_authority__crown_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Publishes and registers royal law so that it is known, enforceable, and uniform across the kingdom, and provides a standing forum in which the Crown's fiscal demands can be examined, amended, and made acceptable to the corporate bodies that must pay them. The parlements also carry the ordinary administration of justice in their jurisdictions.
% TRANSFER_FUNCTION: Moves effective consent over taxation and legislative registration from the Crown to the robe magistracy, and with it the material advantages that ride on the veto: the value of venal office, corporate tax exemptions, and the bargaining position of the privileged orders. The Crown pays in blocked revenue and lost authority; the taxable mass pays in debt and in the shifted burden.
% ABSENT_VOICES: The taxpaying commoners, who bear the debt and the taille, have no seat in the courts and no standing to remonstrate; peasants, rural communities, and non-exempt towns would object that the ancient liberties defended are the liberties of the exempt. Religious dissenters subject to the courts' criminal jurisdiction would likewise object. The reforming ministers are present but excluded from the settlement.
% DISAPPEARANCE_RATIONALE: Without the remonstrance veto the Crown would register direct taxes on the exempt orders and the parlements would lose their central political role. The robe would remain a court but not a constitutional actor, the discourse of fundamental laws would migrate to the Estates-General or to a new settlement, and the fiscal crisis would be met by taxation of privilege or by a very different path toward representation.
% FOUNDING_PROBLEM: In a composite monarchy without a standing representative assembly, royal legislation needed authoritative publication, and new taxation needed the acquiescence of the corporate bodies that actually paid. The registration procedure was the practical device for both: it gave the Crown a court of record and gave the taxed and the privileged a channel for counsel and consent.
% FOUNDING_PROBLEM_CORROBORATION: The Crown and its ministers attest that the problem is dead or has outlived its device: the courts now use the procedure to veto necessary taxation, and the Crown repeatedly tried to abolish or reform them (Maupeou 1771, Lamoignon 1788). The magistrates attest that it is live and is the only barrier to arbitrary taxation. Outside the benefiting parties, reforming ministers such as Turgot, Calonne, and Brienne and pamphleteers such as Mirabeau attest the Crown's view, while other pamphleteers and later constitutional historians attest the magistrates' view. No single outside source settles the status.
narrative_ontology:disappearance_verdict(remonstrance_authority__crown_reading, world_rearranges).
narrative_ontology:founding_problem_status(remonstrance_authority__crown_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(remonstrance_authority__crown_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(remonstrance_authority__crown_reading, 'none', 1).
narrative_ontology:epsilon_provenance(remonstrance_authority__crown_reading, 0.78, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(remonstrance_authority__crown_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(remonstrance_authority__crown_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(remonstrance_authority__crown_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is tangled_rope. The registration procedure performs genuine coordination - it publishes royal law, gives the Crown a court of record, and provides the only standing forum in which fiscal demands could be examined and negotiated - and in the same structure it protects concrete particular interests: the tax exemptions of the orders, the value and standing of venal office, provincial immunities. Extractiveness is 0.78 because by 1787-88 the veto regularly refused direct taxation of the exempt while debt service consumed a growing share of revenue. Suppression is 0.68: the arrangement is held from below by corporate solidarity, judicial strikes, and public opinion, and from above by the Crown's coercive apparatus, which is itself evidence that the arrangement is enforced rather than merely accepted. Theater is 0.55: the language of ancient liberties increasingly covers the defence of exemptions, though registration and adjudication are not merely decorative. Accessibility collapse is 0.50 because absolutism, the Maupeou courts, provincial assemblies, and the Estates-General were all live alternatives, each costly. Resistance is 0.62: the Crown fought the arrangement repeatedly and part of the public blamed the courts for the fiscal crisis. All three tracked metrics share one time grid, so every metric is authored at every point; the series oscillates with the confrontation cycle rather than drifting monotonically, and the 1771 trough in extractiveness records the temporary suspension of the veto after the Maupeou abolition, not a structural change.
 *
 * PERSPECTIVAL GAP:
 *   From the Crown seat the veto is obstruction by a corporation that taxes without mandate. From the magistrates seat it is the only barrier to arbitrary taxation. From the taxpayer seat it is ambiguous: the courts resist the king, but what they resist is often the only tax that would reach the exempt, and the state borrows instead. The engine computes these seats from the structural data; this reading does not settle them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary and victim declarations drive directionality. parlement_magistrates, privileged_orders, and provincial_estates_and_pays_detats are beneficiaries and should derive near the beneficiary end, with the magistrates less so than the orders because they bear the costs of confrontation (exile, abolition) and have constrained exit. sovereign_crown is a declared payer with constrained exit; despite institutional power it should derive toward the target end, because every coercive exit it attempted was reversed. taxpaying_commoners is powerless and trapped, the furthest toward the target end. crown_reform_ministers and constitutional_historians are in neither list and fall back to their power and exit atoms.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was dual: authoritative publication of royal law and acquiescence in taxation by those who paid. The question is whether the consent function is still served or has atrophied into privilege protection. This story claims tangled_rope rather than piton because a concentrated beneficiary coalition still draws real advantages and defends them actively; a piton would have diffuse costs with no one gaining enough to maintain it. The 1771 abolition and 1774 restoration are the test case: the Maupeou courts did register taxes, yet the old courts were restored under pressure from robe, orders, and public opinion. That is a live beneficiary coalition, not inertia. The rising theater ratio after 1787 records the shift from adjudication to constitutional claim-making.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between the crown_reading and the magistrate_reading actually located - in the legal status of remonstrance (grace versus right), in its fiscal consequence (blocked taxation versus consent), or in who is identified as the beneficiary?',
    'Compare the two readings'' structural data: victim and beneficiary sets, claimed type, directionality, and extractiveness.',
    'If the disagreement is legal status, the readings differ mainly in authority grounding; if fiscal consequence, mainly in extractiveness and directionality; if beneficiary identity, the sets should invert.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the kernel disagreement between crown and magistrate readings.').

omega_variable(
    coordination_extraction_boundary,
    'Is the registration-and-consent function separable from the veto, or was the veto the only means by which consent was ever effective?',
    'Compare with other ancien regime bodies that consented to taxation without a parlement veto: provincial estates, the Assembly of Notables, the Estates-General.',
    'If separable, the veto is an extractive layer on a real coordination function (tangled_rope); if inseparable, much of the measured extraction is the cost of coordination itself and extractiveness should fall.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_boundary, conceptual, 'Whether the remonstrance veto is coordination or extraction.').

omega_variable(
    fiscal_blockage_causal_weight,
    'How much of the monarchy''s fiscal collapse was caused by parlementary refusal, as against war debt, tax farming, and the Crown''s own credit management?',
    'Compare registered and refused fiscal edicts, borrowing costs, and debt service across 1740-1789.',
    'If blockage was decisive, extractiveness is high and the Crown''s victim status is well founded; if not, the reading attributes to the veto a failure it did not cause and extractiveness should fall.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(fiscal_blockage_causal_weight, empirical, 'Causal weight of the veto in the fiscal crisis.').

omega_variable(
    magistrate_motive,
    'Were the magistrates acting from corporate privilege and office interest, from constitutional principle, or from both at once?',
    'Compare remonstrance and voting patterns with the magistrates'' material interests (office values, exemptions, family strategies) and with cases where they defended litigants without privilege.',
    'If privilege dominates, tangled_rope is nearer a snare; if principle dominates, the coordination component is larger and extractiveness should fall.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(magistrate_motive, empirical, 'Magistrate motive: privilege, principle, or both.').

omega_variable(
    crown_victim_status,
    'Can the sovereign, which can hold a lit de justice and abolish the courts, be a victim of the veto?',
    'Compare the outcomes of coercive attempts (1771, 1788) with the outcomes of negotiation.',
    'If coercion succeeds cheaply, the Crown''s directionality is nearer arbitrage and the victim declaration should be revised; if coercion is repeatedly reversed, the declaration stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(crown_victim_status, empirical, 'Whether the Crown is structurally a target of the veto.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(remonstrance_authority__crown_reading, 1715, 1789).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(remo_tr_t1715, remonstrance_authority__crown_reading, theater_ratio, 1715, 0.22).
narrative_ontology:measurement(remo_tr_t1753, remonstrance_authority__crown_reading, theater_ratio, 1753, 0.35).
narrative_ontology:measurement(remo_tr_t1763, remonstrance_authority__crown_reading, theater_ratio, 1763, 0.32).
narrative_ontology:measurement(remo_tr_t1771, remonstrance_authority__crown_reading, theater_ratio, 1771, 0.3).
narrative_ontology:measurement(remo_tr_t1774, remonstrance_authority__crown_reading, theater_ratio, 1774, 0.38).
narrative_ontology:measurement(remo_tr_t1787, remonstrance_authority__crown_reading, theater_ratio, 1787, 0.52).
narrative_ontology:measurement(remo_tr_t1788, remonstrance_authority__crown_reading, theater_ratio, 1788, 0.58).
narrative_ontology:measurement(remo_tr_t1789, remonstrance_authority__crown_reading, theater_ratio, 1789, 0.55).

% Extraction over time
narrative_ontology:measurement(remo_be_t1715, remonstrance_authority__crown_reading, base_extractiveness, 1715, 0.5).
narrative_ontology:measurement(remo_be_t1753, remonstrance_authority__crown_reading, base_extractiveness, 1753, 0.64).
narrative_ontology:measurement(remo_be_t1763, remonstrance_authority__crown_reading, base_extractiveness, 1763, 0.6).
narrative_ontology:measurement(remo_be_t1771, remonstrance_authority__crown_reading, base_extractiveness, 1771, 0.54).
narrative_ontology:measurement(remo_be_t1774, remonstrance_authority__crown_reading, base_extractiveness, 1774, 0.66).
narrative_ontology:measurement(remo_be_t1787, remonstrance_authority__crown_reading, base_extractiveness, 1787, 0.74).
narrative_ontology:measurement(remo_be_t1788, remonstrance_authority__crown_reading, base_extractiveness, 1788, 0.8).
narrative_ontology:measurement(remo_be_t1789, remonstrance_authority__crown_reading, base_extractiveness, 1789, 0.78).

% Suppression requirement over time
narrative_ontology:measurement(remo_su_t1715, remonstrance_authority__crown_reading, suppression_requirement, 1715, 0.3).
narrative_ontology:measurement(remo_su_t1753, remonstrance_authority__crown_reading, suppression_requirement, 1753, 0.62).
narrative_ontology:measurement(remo_su_t1763, remonstrance_authority__crown_reading, suppression_requirement, 1763, 0.55).
narrative_ontology:measurement(remo_su_t1771, remonstrance_authority__crown_reading, suppression_requirement, 1771, 0.8).
narrative_ontology:measurement(remo_su_t1774, remonstrance_authority__crown_reading, suppression_requirement, 1774, 0.35).
narrative_ontology:measurement(remo_su_t1787, remonstrance_authority__crown_reading, suppression_requirement, 1787, 0.68).
narrative_ontology:measurement(remo_su_t1788, remonstrance_authority__crown_reading, suppression_requirement, 1788, 0.82).
narrative_ontology:measurement(remo_su_t1789, remonstrance_authority__crown_reading, suppression_requirement, 1789, 0.68).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(remonstrance_authority__crown_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(remonstrance_authority__crown_reading, remonstrance_authority__magistrate_reading).

% DUAL FORMULATION NOTE:
% The remonstrance_authority kernel decomposes into structurally distinct readings with different extractiveness, beneficiary sets, and directionalities. This story is the crown_reading; its sibling is the magistrate_reading. They are not the same constraint viewed from two angles: they disagree on the identity of the victims, on the location of authority, and on whether registration is coordination or extraction. Each is authored as a clean epsilon-invariant constraint and linked here as a family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

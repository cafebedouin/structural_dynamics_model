% ============================================================================
% CONSTRAINT STORY: border_legitimacy__freedom_of_movement_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_border_legitimacy__freedom_of_movement_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: border_legitimacy__freedom_of_movement_reading
 *   human_readable: Border Legitimacy (Freedom of Movement Reading)
 *   domain: political/philosophical/legal
 *
 * SUMMARY:
 *   This story is one reading of the border_legitimacy kernel: the
 *   freedom-of-movement reading. The standing arrangement under contest is
 *   the contemporary state border regime, the combination of visa controls,
 *   entry bars, detention, deportation, and externalized enforcement that
 *   governs who may cross, work, and settle. The reading holds that freedom
 *   of movement is a human right and that border restrictions are
 *   presumptively illegitimate, so the burden of proof falls on the
 *   restriction rather than on the person who wants to move. Its
 *   extractiveness is assessed for that standing arrangement as this reading
 *   sees it, not for the open-movement alternative the reading favors: the
 *   reading says the existing regime extracts heavily from people born
 *   outside wealthy states, and it adds that citizens who are displaced
 *   workers or welfare recipients are told they benefit while actually
 *   bearing costs. Defenders answer that bounded membership is what makes
 *   law, welfare, and democratic consent possible. Both are descriptions of
 *   the same structure; they differ on who bears the burden of justification.
 *
 * KEY AGENTS:
 *   - territorial_states: agenda setter and beneficiary (institutional power, constrained exit) - set admission rules and capture the sovereignty rent
 *   - border_enforcement_apparatus: agenda setter and beneficiary (institutional, constrained) - administers detention, deportation, and processing
 *   - capital_in_segmented_labor_markets: beneficiary (organized, mobile) - draws on legally vulnerable labor
 *   - protected_incumbent_workers: beneficiary (moderate, constrained) - shielded wages and credentials
 *   - would_be_migrants: payer and excluded (powerless, trapped) - bear the restriction without a vote
 *   - displaced_workers: payer (moderate, constrained) - promised protection, given immobility
 *   - welfare_recipients: payer (powerless, constrained) - policed membership, little voice
 *   - human_rights_interpretive_bodies: observer (institutional, analytical) - interpret the rights texts without enforcement power
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(border_legitimacy__freedom_of_movement_reading, 0.85).
domain_priors:suppression_score(border_legitimacy__freedom_of_movement_reading, 0.87).
domain_priors:theater_ratio(border_legitimacy__freedom_of_movement_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(border_legitimacy__freedom_of_movement_reading, extractiveness, 0.85).
narrative_ontology:constraint_metric(border_legitimacy__freedom_of_movement_reading, suppression_requirement, 0.87).
narrative_ontology:constraint_metric(border_legitimacy__freedom_of_movement_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(border_legitimacy__freedom_of_movement_reading, accessibility_collapse, 0.68).
narrative_ontology:constraint_metric(border_legitimacy__freedom_of_movement_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(border_legitimacy__freedom_of_movement_reading, tangled_rope).
narrative_ontology:human_readable(border_legitimacy__freedom_of_movement_reading, "Border Legitimacy (Freedom of Movement Reading)").
narrative_ontology:topic_domain(border_legitimacy__freedom_of_movement_reading, "political/philosophical/legal").

domain_priors:requires_active_enforcement(border_legitimacy__freedom_of_movement_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(border_legitimacy__freedom_of_movement_reading, '0edf7412-4e69-493c-9ec6-2f4d0542eea3').
narrative_ontology:cs_kernel_codification('0edf7412-4e69-493c-9ec6-2f4d0542eea3', fixed_text).
narrative_ontology:cs_authority_grounding('0edf7412-4e69-493c-9ec6-2f4d0542eea3', lineage).
narrative_ontology:cs_interpretation_layer_present('0edf7412-4e69-493c-9ec6-2f4d0542eea3').
narrative_ontology:cs_reading_relation('0edf7412-4e69-493c-9ec6-2f4d0542eea3', border_legitimacy__sovereignty_reading, forecloses).
narrative_ontology:cs_reading_relation('0edf7412-4e69-493c-9ec6-2f4d0542eea3', border_legitimacy__humanitarian_obligation_reading, influences).
narrative_ontology:cs_axiom('0edf7412-4e69-493c-9ec6-2f4d0542eea3', foundational, freedom_of_movement_is_a_basic_right).
narrative_ontology:cs_axiom_status(freedom_of_movement_is_a_basic_right, holdable).
narrative_ontology:cs_axiom_grounding('0edf7412-4e69-493c-9ec6-2f4d0542eea3', freedom_of_movement_is_a_basic_right, deontological).
narrative_ontology:cs_axiom('0edf7412-4e69-493c-9ec6-2f4d0542eea3', foundational, birthplace_is_morally_arbitrary).
narrative_ontology:cs_axiom_status(birthplace_is_morally_arbitrary, holdable).
narrative_ontology:cs_axiom_grounding('0edf7412-4e69-493c-9ec6-2f4d0542eea3', birthplace_is_morally_arbitrary, deontological).
narrative_ontology:cs_created_at('0edf7412-4e69-493c-9ec6-2f4d0542eea3', '').
narrative_ontology:cs_kernel_id(border_legitimacy__freedom_of_movement_reading, border_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(border_legitimacy__freedom_of_movement_reading, territorial_states).
narrative_ontology:constraint_beneficiary(border_legitimacy__freedom_of_movement_reading, border_enforcement_apparatus).
narrative_ontology:constraint_beneficiary(border_legitimacy__freedom_of_movement_reading, capital_in_segmented_labor_markets).
narrative_ontology:constraint_beneficiary(border_legitimacy__freedom_of_movement_reading, protected_incumbent_workers).
narrative_ontology:constraint_victim(border_legitimacy__freedom_of_movement_reading, would_be_migrants).
narrative_ontology:constraint_victim(border_legitimacy__freedom_of_movement_reading, displaced_workers).
narrative_ontology:constraint_victim(border_legitimacy__freedom_of_movement_reading, welfare_recipients).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Set admission rules, define citizenship, issue or refuse visas, and decide who may enter, work, or stay. They collect fees, control access to territory and labor markets, and convert the power to admit into diplomatic and economic leverage. Their justification is that a bounded people must consent to who joins it; their constraint is that no state can open unilaterally without bearing costs its rivals escape.
narrative_ontology:constraint_stakeholder(border_legitimacy__freedom_of_movement_reading, territorial_states, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(border_legitimacy__freedom_of_movement_reading, territorial_states, beneficiary).

% Patrols, detains, deports, screens, and processes claims. Its budgets, staffing, technology contracts, and institutional standing grow with the volume and visibility of enforcement, and its failures are punished politically more than its successes are rewarded. Individual officers bear little personal cost from a detention that a migrant bears for years.
narrative_ontology:constraint_stakeholder(border_legitimacy__freedom_of_movement_reading, border_enforcement_apparatus, agenda_setter,
    institutional, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(border_legitimacy__freedom_of_movement_reading, border_enforcement_apparatus, beneficiary).

% Employers in agriculture, construction, logistics, domestic service, and high-skill technology draw on labor pools whose legal vulnerability is produced by the same rules. A worker without status can be paid less, disciplined more easily, and removed by deportation, so the restriction converts into wage savings and bargaining power for the employer. Employers do not write the rules, but they are their most reliable clients, and they can shift operations across jurisdictions far more easily than workers can.
narrative_ontology:constraint_stakeholder(border_legitimacy__freedom_of_movement_reading, capital_in_segmented_labor_markets, beneficiary,
    organized, biographical, mobile, global).

% Workers in licensed professions and unionized sectors whose wages and conditions are shielded from global labor supply by the same admission rules. They are told the border protects them, and some of them are indeed protected, though the protection is concentrated in credentials and ownership rather than in the median wage. They cannot easily move abroad themselves, and they cannot opt out of the national labor market.
narrative_ontology:constraint_stakeholder(border_legitimacy__freedom_of_movement_reading, protected_incumbent_workers, beneficiary,
    moderate, biographical, constrained, national).

% People born outside wealthy states who want to move, work, or join family. They face visa queues, consular refusals, detention, dangerous crossings, and deportation, and they have no vote in the states that decide whether they may enter. The alternative to staying is usually irregular movement, which exposes them to employers and smugglers. For them the restriction is not a rule they can negotiate but a barrier with armed enforcement behind it.
narrative_ontology:constraint_stakeholder(border_legitimacy__freedom_of_movement_reading, would_be_migrants, payer,
    powerless, biographical, trapped, global).
narrative_ontology:stakeholder_secondary_role(border_legitimacy__freedom_of_movement_reading, would_be_migrants, excluded).

% Citizens in declining regions and sectors whose jobs have moved or vanished. They are told the border protects their wages, but they are also immobile: the same regime gives them no legal path to the places where demand is growing, and the regional rents that remain are captured by owners and credential-holders. Whether restriction raises or lowers their wages is disputed; what is not disputed is that the protection they are promised is delivered mainly to others, while they carry the costs of a labor market they cannot leave.
narrative_ontology:constraint_stakeholder(border_legitimacy__freedom_of_movement_reading, displaced_workers, payer,
    moderate, biographical, constrained, national).

% People who depend on public transfers and services. Restriction is justified in their name, on the claim that open movement would strain or dissolve redistribution. They are also policed by the same membership apparatus that polices eligibility, they have little say over admissions policy, and the benefits they receive are small relative to the labor-market gains that accrue to employers and consumers.
narrative_ontology:constraint_stakeholder(border_legitimacy__freedom_of_movement_reading, welfare_recipients, payer,
    powerless, biographical, constrained, national).

% Treaty bodies, regional courts, UN special rapporteurs, and rights organizations read the border regime against the human-rights texts. They issue general comments, hear individual petitions, and name states. They hold no enforcement power over admissions, and their interpretations of what counts as a legitimate restriction both constrain the regime and domesticate the right to move.
narrative_ontology:constraint_stakeholder(border_legitimacy__freedom_of_movement_reading, human_rights_interpretive_bodies, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(border_legitimacy__freedom_of_movement_reading, territorial_states).
narrative_ontology:fixing_cost_class(border_legitimacy__freedom_of_movement_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Assigns every person to a jurisdiction legally answerable for them, and maintains a bounded membership on which taxation, redistribution, political representation, and public-health screening are organized. It also coordinates admission decisions that states would otherwise make in conflicting ways.
% TRANSFER_FUNCTION: Moves the capacity to move, work, and belong. Labor, wages, and opportunity flow from would-be migrants toward destination-state employers and protected incumbents; legal status, security, and membership are allocated by birthplace; and the costs fall both on those denied entry and on the immobile citizens who are told the arrangement protects them.
% ABSENT_VOICES: The global poor who would move are absent from every destination-state electorate, as are people in detention and refugees in camps. They sit at consulates, on waiting lists, behind fences, and in removal proceedings; they can speak only through advocacy organizations that have no vote either. The reading argues that any citizen consensus about border policy is manufactured by excluding exactly the people whose interests would overturn it.
% DISAPPEARANCE_RATIONALE: If the restriction vanished overnight, labor markets would reorganize quickly: wages would compress in some rich-country sectors and rise in others, employers dependent on vulnerable labor would lose their advantage, consular and detention bureaucracies would lose their function, and hundreds of millions of people would move over a generation. Welfare and representation would face real strain, which is why the parties dispute how the rearrangement would go, but its disappearance would clearly not be a no-op.
% FOUNDING_PROBLEM: How to keep bounded political communities that can enforce law, raise taxes, provide public goods, and absorb arrivals without chaos, after the era of mass displacement and total war had discredited unrestricted state discretion over population.
% FOUNDING_PROBLEM_CORROBORATION: States and border agencies attest that the problem is still live, citing security, public health, and welfare strain. From outside the beneficiary set: UNHCR and treaty bodies attest that the right to leave is universal while the right to enter is nowhere guaranteed; migration economists document the large wage gaps that restriction preserves; open-borders theorists and migrant-rights organizations attest that the protective function is largely achievable by less coercive means. No beneficiary attests that the problem is dead.
narrative_ontology:disappearance_verdict(border_legitimacy__freedom_of_movement_reading, world_rearranges).
narrative_ontology:founding_problem_status(border_legitimacy__freedom_of_movement_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(border_legitimacy__freedom_of_movement_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(border_legitimacy__freedom_of_movement_reading, 'none', 1).
narrative_ontology:epsilon_provenance(border_legitimacy__freedom_of_movement_reading, 0.85, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(border_legitimacy__freedom_of_movement_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(border_legitimacy__freedom_of_movement_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(border_legitimacy__freedom_of_movement_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness is high (0.85) because the restriction reaches a person's whole life prospects: a would-be migrant cannot legally move to a richer labor market, and the resulting wage gap is among the largest welfare losses in the global economy. Suppression is higher still (0.87) because the regime is coercive at its edge: detention, deportation, fences, interdiction, and visa refusal are backed by armed force, and no legal path exists for most people who want to move. Theater is moderate (0.42): screening and public-health functions are real, but a growing share of enforcement is performed for domestic political audiences, and the deterrent effect claimed for walls and detention is largely unverified. Accessibility collapse (0.68) is high but not total: wealthy-state citizens hold multiple passports and move with little friction, while most of the world faces near-complete closure of legal alternatives. Resistance (0.50) is substantial but fragmented: caravans, sanctuary jurisdictions, litigation, and rights organizations contest the regime without threatening its operation. The series on one shared grid records the post-war ratchet as recruitment programs ended, visa regimes universalized, walls spread, and enforcement was externalized.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge sharply. From the agenda-setter seat (territorial states and their enforcement apparatus) the arrangement is a legitimate admission system that coordinates jurisdiction and protects a demos; from the would-be migrant seat it is a coercive barrier that assigns life chances by birthplace. Protected incumbents experience it as a wage shield, while displaced workers and welfare recipients are promised the same shield and receive much less of it. The engine can compute these differences from the declared roles and exit options; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: territorial states (admission monopoly, revenue, leverage), the border enforcement apparatus (budgets, authority), employers in segmented labor markets (captive labor), and protected incumbent workers (wage protection). Victims: would-be migrants (excluded, detained, deported), displaced workers (immobile and under-protected despite the promise), and welfare recipients (policed by the same membership apparatus and given little voice). Beneficiaries sit near the full-subsidy end; victims near the full-target end, with would-be migrants nearest to it because their exit is trapped rather than merely constrained.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is coordination, hybrid, or pure extraction. The membership function is real: if it vanished, taxation, representation, and welfare would have to be rebuilt. But the extraction is also real: the people excluded are not parties to the arrangement, and the gains concentrate in the seats that set it. Treating the regime as pure coordination would accept the cover story; treating it as pure extraction would ignore the genuine membership work. The genealogy is where the pressure shows: the founding problem has contested status, and the corroboration splits between states on one side and treaty bodies, migration economists, and migrant organizations on the other.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_border_legitimacy,
    'Where is the disagreement between this reading and its sibling readings located?',
    'Compare the three readings'' declarations: the sovereignty reading grounds legitimacy in territorial authority and treats exclusion as a right; the humanitarian reading accepts state discretion but limits it with duties to the persecuted; this reading places the burden of justification on the restriction itself. Resolution comes from examining which premise each reading treats as foundational.',
    'If the disagreement is about the scope of the right rather than its existence, this reading and the humanitarian reading may be closer than the declared relations suggest; if it is about who holds authority, this reading rules out sovereignty.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location_border_legitimacy, conceptual, 'This constraint is one reading of kernel border_legitimacy: the freedom_of_movement reading. Sibling readings would invert the beneficiary/victim structure and relocate legitimacy in territorial consent or in humanitarian duty.').

omega_variable(
    welfare_incidence_under_open_movement,
    'Do welfare recipients and displaced workers gain or lose from border restriction?',
    'Fiscal incidence studies of immigrant contributions and service use; labor-market studies across sectors; natural experiments from free-movement regimes such as the EU.',
    'If they gain net, this reading''s claim that they are victims is weakened and the protective rationale is strengthened; if they lose net, the victim set stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(welfare_incidence_under_open_movement, empirical, 'Whether lower-income current citizens are victims or beneficiaries of restriction.').

omega_variable(
    coordination_vs_cover_membership,
    'Is the membership-coordination function of borders separable from exclusion, or is exclusion constitutive of it?',
    'Comparative study of welfare states with varying openness; proposals for open movement with membership regimes; historical cases of open borders (pre-1914, ECOWAS).',
    'If separable, the regime is closer to pure extraction dressed as coordination; if not, the coordination component is genuine and the arrangement is a hybrid.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_vs_cover_membership, conceptual, 'Whether the coordination served by borders requires the exclusion.').

omega_variable(
    surviving_legitimate_restriction_scope,
    'If movement is a human right, which restrictions survive justification (public health, security screening, orderly admission)?',
    'Proportionality jurisprudence; comparison with EU free-movement derogations and public-health measures.',
    'Determines whether this reading collapses into immediate open borders or into a rights-based admission regime with narrow exceptions, and so how large the coordination component of the claimed type is.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(surviving_legitimate_restriction_scope, conceptual, 'How much restriction the right to move can accommodate.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(border_legitimacy__freedom_of_movement_reading, 0, 72).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bord_tr_t0, border_legitimacy__freedom_of_movement_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(bord_tr_t12, border_legitimacy__freedom_of_movement_reading, theater_ratio, 12, 0.18).
narrative_ontology:measurement(bord_tr_t24, border_legitimacy__freedom_of_movement_reading, theater_ratio, 24, 0.22).
narrative_ontology:measurement(bord_tr_t36, border_legitimacy__freedom_of_movement_reading, theater_ratio, 36, 0.28).
narrative_ontology:measurement(bord_tr_t48, border_legitimacy__freedom_of_movement_reading, theater_ratio, 48, 0.33).
narrative_ontology:measurement(bord_tr_t60, border_legitimacy__freedom_of_movement_reading, theater_ratio, 60, 0.38).
narrative_ontology:measurement(bord_tr_t72, border_legitimacy__freedom_of_movement_reading, theater_ratio, 72, 0.42).

% Extraction over time
narrative_ontology:measurement(bord_be_t0, border_legitimacy__freedom_of_movement_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(bord_be_t12, border_legitimacy__freedom_of_movement_reading, base_extractiveness, 12, 0.6).
narrative_ontology:measurement(bord_be_t24, border_legitimacy__freedom_of_movement_reading, base_extractiveness, 24, 0.68).
narrative_ontology:measurement(bord_be_t36, border_legitimacy__freedom_of_movement_reading, base_extractiveness, 36, 0.74).
narrative_ontology:measurement(bord_be_t48, border_legitimacy__freedom_of_movement_reading, base_extractiveness, 48, 0.79).
narrative_ontology:measurement(bord_be_t60, border_legitimacy__freedom_of_movement_reading, base_extractiveness, 60, 0.83).
narrative_ontology:measurement(bord_be_t72, border_legitimacy__freedom_of_movement_reading, base_extractiveness, 72, 0.85).

% Suppression requirement over time
narrative_ontology:measurement(bord_su_t0, border_legitimacy__freedom_of_movement_reading, suppression_requirement, 0, 0.45).
narrative_ontology:measurement(bord_su_t12, border_legitimacy__freedom_of_movement_reading, suppression_requirement, 12, 0.52).
narrative_ontology:measurement(bord_su_t24, border_legitimacy__freedom_of_movement_reading, suppression_requirement, 24, 0.6).
narrative_ontology:measurement(bord_su_t36, border_legitimacy__freedom_of_movement_reading, suppression_requirement, 36, 0.68).
narrative_ontology:measurement(bord_su_t48, border_legitimacy__freedom_of_movement_reading, suppression_requirement, 48, 0.76).
narrative_ontology:measurement(bord_su_t60, border_legitimacy__freedom_of_movement_reading, suppression_requirement, 60, 0.82).
narrative_ontology:measurement(bord_su_t72, border_legitimacy__freedom_of_movement_reading, suppression_requirement, 72, 0.87).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(border_legitimacy__freedom_of_movement_reading, identity_coordination).
narrative_ontology:affects_constraint(border_legitimacy__freedom_of_movement_reading, border_legitimacy__sovereignty_reading).
narrative_ontology:affects_constraint(border_legitimacy__freedom_of_movement_reading, border_legitimacy__humanitarian_obligation_reading).

% DUAL FORMULATION NOTE:
% The border_legitimacy kernel decomposes into three readings. This freedom_of_movement reading treats movement as the right and restriction as the thing needing justification; the sovereignty reading reverses the presumption; the humanitarian reading accepts state discretion but carves out duties to the persecuted. Their extractiveness values differ because each reading assesses the same standing arrangement by different lights: this reading sees heavy extraction in restriction, the sovereignty reading sees a legitimate admission system whose extraction is the price of coordination.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

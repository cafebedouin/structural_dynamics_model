% ============================================================================
% CONSTRAINT STORY: border_normative_status__sovereignty_primary
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_border_normative_status__sovereignty_primary, []).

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
 *   constraint_id: border_normative_status__sovereignty_primary
 *   human_readable: Territorial Boundary as Instrument of Collective Self-Determination
 *   domain: political/legal/migration
 *
 * SUMMARY:
 *   The constraint is the standing border-and-exclusion arrangement of the
 *   state system: territorial boundaries that allocate jurisdiction, define
 *   membership, and authorize refusal of entry. This story assesses it from
 *   the sovereignty_primary seat of the border_normative_status kernel, which
 *   holds that the boundary is a legitimate instrument of collective
 *   self-determination and that the state's exclusion authority is
 *   foundational rather than derived from individual rights. Structurally it
 *   is authored as tangled_rope: it performs a real coordination function
 *   (settling who governs whom, sustaining a bounded demos for
 *   self-government and redistribution, coordinating mutual recognition among
 *   states) while distributing its costs asymmetrically onto non-members,
 *   admitted-but-rightless labor, and residents of the regions where
 *   enforcement concentrates. The reading's own position is that this
 *   asymmetry is the legitimate price of self-government; the metrics record
 *   what the arrangement does rather than what the reading says about it, and
 *   are authored independently of the claim.
 *
 * KEY AGENTS:
 *   - territorial_state: Primary agenda-setter (institutional/arbitrage) â defines membership and administers exclusion
 *   - settled_citizen_body: Primary beneficiary (organized/constrained) â collects the membership premium
 *   - aspiring_migrants: Primary target (powerless/trapped) â bears exclusion and is absent from the deliberation
 *   - asylum_seekers: Target with formal standing (powerless/constrained) â bears the gap between right and administration
 *   - undocumented_labor_migrants: Target and labor source (powerless/trapped) â admitted as work, excluded as person
 *   - border_region_residents: Incidental payer (moderate/constrained) â hosts enforcement's local costs
 *   - employers_of_immigrant_labor: Secondary beneficiary (powerful/mobile) â buys discounted labor
 *   - smuggling_networks: Manufactured beneficiary (organized/mobile) â sells the irregular route the barrier creates
 *   - nonmember_humanity: Excluded constituency (powerless/trapped) â governed, unrepresented
 *   - migration_law_scholars: Analytical observer (analytical/analytical) â describes and defends without bearing
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(border_normative_status__sovereignty_primary, 0.55).
domain_priors:suppression_score(border_normative_status__sovereignty_primary, 0.7).
domain_priors:theater_ratio(border_normative_status__sovereignty_primary, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(border_normative_status__sovereignty_primary, extractiveness, 0.55).
narrative_ontology:constraint_metric(border_normative_status__sovereignty_primary, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(border_normative_status__sovereignty_primary, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(border_normative_status__sovereignty_primary, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(border_normative_status__sovereignty_primary, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(border_normative_status__sovereignty_primary, tangled_rope).
narrative_ontology:human_readable(border_normative_status__sovereignty_primary, "Territorial Boundary as Instrument of Collective Self-Determination").
narrative_ontology:topic_domain(border_normative_status__sovereignty_primary, "political/legal/migration").

domain_priors:requires_active_enforcement(border_normative_status__sovereignty_primary).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(border_normative_status__sovereignty_primary, '241ecca3-24b3-4bd4-8855-8182ebc690b8').
narrative_ontology:cs_kernel_codification('241ecca3-24b3-4bd4-8855-8182ebc690b8', formalized).
narrative_ontology:cs_authority_grounding('241ecca3-24b3-4bd4-8855-8182ebc690b8', practice).
narrative_ontology:cs_interpretation_layer_present('241ecca3-24b3-4bd4-8855-8182ebc690b8').
narrative_ontology:cs_reading_relation('241ecca3-24b3-4bd4-8855-8182ebc690b8', border_normative_status__freedom_primary, forecloses).
narrative_ontology:cs_reading_relation('241ecca3-24b3-4bd4-8855-8182ebc690b8', border_normative_status__qualified_sovereignty, influences).
narrative_ontology:cs_axiom('241ecca3-24b3-4bd4-8855-8182ebc690b8', foundational, collective_self_determination_grounds_exclusion_authority).
narrative_ontology:cs_axiom_status(collective_self_determination_grounds_exclusion_authority, holdable).
narrative_ontology:cs_axiom_grounding('241ecca3-24b3-4bd4-8855-8182ebc690b8', collective_self_determination_grounds_exclusion_authority, deontological).
narrative_ontology:cs_axiom('241ecca3-24b3-4bd4-8855-8182ebc690b8', secondary, admission_is_sovereign_prerogative_not_individual_entitlement).
narrative_ontology:cs_axiom_status(admission_is_sovereign_prerogative_not_individual_entitlement, holdable).
narrative_ontology:cs_axiom_grounding('241ecca3-24b3-4bd4-8855-8182ebc690b8', admission_is_sovereign_prerogative_not_individual_entitlement, conventional).
narrative_ontology:cs_reference_frame('241ecca3-24b3-4bd4-8855-8182ebc690b8', westphalian_territorial_sovereignty).
narrative_ontology:cs_drift_state('241ecca3-24b3-4bd4-8855-8182ebc690b8', contemporary_globalized_migration_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('241ecca3-24b3-4bd4-8855-8182ebc690b8', '').
narrative_ontology:cs_kernel_id(border_normative_status__sovereignty_primary, border_normative_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(border_normative_status__sovereignty_primary, settled_citizen_body).
narrative_ontology:constraint_beneficiary(border_normative_status__sovereignty_primary, employers_of_immigrant_labor).
narrative_ontology:constraint_beneficiary(border_normative_status__sovereignty_primary, smuggling_networks).
narrative_ontology:constraint_victim(border_normative_status__sovereignty_primary, aspiring_migrants).
narrative_ontology:constraint_victim(border_normative_status__sovereignty_primary, asylum_seekers).
narrative_ontology:constraint_victim(border_normative_status__sovereignty_primary, undocumented_labor_migrants).
narrative_ontology:constraint_victim(border_normative_status__sovereignty_primary, border_region_residents).
narrative_ontology:constraint_vindicates(border_normative_status__sovereignty_primary, territorial_integrity_principle).
narrative_ontology:constraint_vindicates(border_normative_status__sovereignty_primary, collective_self_determination_doctrine).
narrative_ontology:constraint_vindicates(border_normative_status__sovereignty_primary, constitutional_independence_of_states).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the boundary: legislates admission categories, issues or refuses visas, patrols, detains, deports, and decides who counts as a member. It is the seat that both enforces the exclusion and can unilaterally alter it, which is why its exit is arbitrage rather than constraint. It justifies the authority as the necessary condition of a bounded political community, and it collects the legitimacy, the tax base, and the labor supply the boundary produces. Its own enforcement apparatus is not subject to the review it applies to entrants.
narrative_ontology:constraint_stakeholder(border_normative_status__sovereignty_primary, territorial_state, agenda_setter,
    institutional, generational, arbitrage, global).

% Collects the membership premium: secure residence, welfare eligibility, political voice, legal standing, and the option to exclude others from these. It also carries costs of the arrangement (housing competition, fiscal burden, cultural change) and is internally divided about them. Its exit is constrained because citizenship is not portable: leaving forfeits the premium the boundary protects. It is the body whose self-determination the boundary is said to serve, and it never deliberates as a single agent.
narrative_ontology:constraint_stakeholder(border_normative_status__sovereignty_primary, settled_citizen_body, beneficiary,
    organized, generational, constrained, national).

% Would enter if permitted. They face an apparatus built to refuse them: visa requirements priced against their passports, carrier sanctions, walls, maritime pushback, detention. Many are absorbed into a labor market that buys their work while denying their status. Their exit is trapped: the constraint follows them wherever they go, and the only routes around it are irregular and lethal. They are governed by the rules and absent from the deliberation that makes them.
narrative_ontology:constraint_stakeholder(border_normative_status__sovereignty_primary, aspiring_migrants, payer,
    powerless, biographical, trapped, global).
narrative_ontology:stakeholder_secondary_role(border_normative_status__sovereignty_primary, aspiring_migrants, excluded).

% Hold a formal legal protection against return that states have accepted on paper. In practice they meet detention, offshore processing, expedited removal, and long adjudication queues with no right to work. Their exit is constrained rather than trapped because the non-refoulement norm gives them a genuine if thin lever that undocumented workers lack. They bear the cost of the gap between the formal right and its administration.
narrative_ontology:constraint_stakeholder(border_normative_status__sovereignty_primary, asylum_seekers, payer,
    powerless, biographical, constrained, global).

% Live and work inside the boundary without legal standing. Their labor is bought at a discount created by the possibility of deportation, and their standing is too thin to contest wages, safety, or housing. They are the clearest case where the arrangement admits the work while excluding the person. Their exit is trapped: returning means abandoning income, children, and community; staying means permanent vulnerability to the enforcement apparatus that the same state that profits from their labor operates.
narrative_ontology:constraint_stakeholder(border_normative_status__sovereignty_primary, undocumented_labor_migrants, payer,
    powerless, biographical, trapped, national).

% Citizens who live where the boundary is enforced: they host the checkpoints, walls, surveillance systems, detention facilities, and the traffic in people and emergency services that enforcement concentrates. They bear property, privacy, and demographic costs, and they receive the security and employment enforcement also brings. They are not counted in the exclusion account, which treats their costs as an externality of a national public good; many of them support the arrangement that costs them.
narrative_ontology:constraint_stakeholder(border_normative_status__sovereignty_primary, border_region_residents, payer,
    moderate, biographical, constrained, local).

% Buy labor whose price is suppressed by the worker's legal vulnerability. They gain from the boundary in two directions: it supplies a workforce that cannot bargain, and it lets production relocate wherever labor is cheapest. Their exit is mobile because capital crosses the boundary far more easily than the people whose labor it hires. Their gains are direct and measurable even though the political-community account attributes the boundary's benefit elsewhere.
narrative_ontology:constraint_stakeholder(border_normative_status__sovereignty_primary, employers_of_immigrant_labor, beneficiary,
    powerful, biographical, mobile, global).

% Collect rents generated by the barrier itself: where legal entry is unavailable they sell the irregular route, and where enforcement tightens their price rises. They are a beneficiary the arrangement manufactures rather than intends, and their interest lies in the barrier's persistence, not its removal. They are often the only actors who move people across, which entangles them with the migrants' survival.
narrative_ontology:constraint_stakeholder(border_normative_status__sovereignty_primary, smuggling_networks, beneficiary,
    organized, immediate, mobile, continental).

% The overwhelming majority of people born outside any given state, who are subject to its exclusion rules and have no standing to contest them: they cannot vote, litigate, or speak in the community whose boundary determines their access to most of the planet's land and opportunity. Their situation is the background condition of the whole arrangement rather than an incident of it. They are the constituency most affected and least represented.
narrative_ontology:constraint_stakeholder(border_normative_status__sovereignty_primary, nonmember_humanity, excluded,
    powerless, generational, trapped, global).

% Study the doctrine and its effects, usually from universities, often advising courts, states, or advocacy organizations. They are neither the people who set the rules nor the people who bear them, though their work shapes how the rules are described and defended. Their exit is analytical: they can change frames at no cost, which is exactly why their classifications are testimony rather than measurement.
narrative_ontology:constraint_stakeholder(border_normative_status__sovereignty_primary, migration_law_scholars, observer,
    analytical, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(border_normative_status__sovereignty_primary, settled_citizen_body).
narrative_ontology:fixing_cost_class(border_normative_status__sovereignty_primary, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles which political community governs which territory and which persons, resolving conflicts of jurisdiction without a world state; sustains a bounded demos for democratic self-government and for redistribution that requires a defined membership; and coordinates mutual recognition among states.
% TRANSFER_FUNCTION: Moves labor and the surplus it produces from non-members toward members and toward employers of migrant labor; moves the membership premium (territory access, welfare, legal standing, physical security) toward settled citizens; moves remittances from receiving economies back to sending regions; and moves the costs of enforcement onto border-region residents and would-be entrants.
% ABSENT_VOICES: Non-members have no standing in the deliberation that sets the rules applying to them: the excluded constituency is most of humanity, and aspiring migrants, people who died at the boundary, and citizens of sending states have no vote, no representation, and little litigation access in the communities whose boundaries determine their access to the planet's land and opportunity.
% DISAPPEARANCE_RATIONALE: If the exclusion authority vanished overnight, territorial jurisdiction, welfare eligibility, labor markets, and the composition of every demos would lose their operative boundary at once; large-scale movement would follow within months; and political community would have to be reconstituted on non-territorial grounds or not at all.
% FOUNDING_PROBLEM: After the collapse of empire and of religious political unity, how can plural and formally equal political communities coexist without a single hegemonic sovereign, and who is responsible for whom? The exclusion authority answers that each community governs its own territory, is responsible first for its own members, and owes non-members only what its own commitments extend.
% FOUNDING_PROBLEM_CORROBORATION: The receiving states' own instruments restate the problem from inside the beneficiary set: the UN Charter's sovereign-equality clause, the ICJ's territorial-integrity jurisprudence, and the Refugee Convention's pairing of a right of asylum with a state's control of admission. No party outside the state system attests the self-determination genealogy in those terms. Sources outside the beneficiary set attest a different founding problem: migrant-rights organizations, UN treaty bodies, and labor economists describe an arrangement built to regulate labor supply and preserve a location premium rather than to protect political community. The European Union's abolition of internal borders among twenty-seven states is the strongest internal counter-evidence that the coexistence half can be solved without the exclusion apparatus.
narrative_ontology:disappearance_verdict(border_normative_status__sovereignty_primary, world_rearranges).
narrative_ontology:founding_problem_status(border_normative_status__sovereignty_primary, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(border_normative_status__sovereignty_primary, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(border_normative_status__sovereignty_primary, 'none', 1).
narrative_ontology:epsilon_provenance(border_normative_status__sovereignty_primary, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(border_normative_status__sovereignty_primary_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(border_normative_status__sovereignty_primary, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(border_normative_status__sovereignty_primary_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the claim. Extractiveness 0.55: the arrangement delivers real benefits (jurisdiction, demos, security) while imposing substantial asymmetric costs on non-members and on admitted-but-rightless labor; it is not near zero, because exclusion is a cost borne by identifiable people, and not near total, because the coordination function is genuine and goods, capital, and information cross the boundary freely. Suppression 0.70: persistence depends on physical barriers, detention, deportation, carrier sanctions, criminal penalties, and the denial of legal standing to the excluded; it is high but not maximal, because the state must also maintain a measure of legitimacy and because internal free-movement regimes demonstrate that borders can be dissolved where political will exists. Theater 0.30: part of the enforcement is functional (the labor market's demand for rightless workers is real and met) and part is staged (the symbolic wall, the airport ritual); the ratio is moderate because the apparatus delivers much of what it promises even while performing the security narrative. Accessibility collapse 0.55: alternatives exist and are practiced at scale (intra-EU free movement, resettlement, regularization), yet none is available to the excluded individual, for whom collapse is near-total. Resistance 0.50: advocacy, litigation, sanctuary practices, and evasion networks resist the regime, while majorities in receiving states resist its loosening; the net is a contested middle. All three temporal series share one seven-point grid (1945, 1960, 1975, 1990, 2005, 2015, 2025) so no metric is sampled on a different clock; the series show accumulation from the postwar consolidation of the passport regime through the Schengen harmonization, post-1994 militarization, post-2001 securitization, and the 2015-onward externalization plateau.
 *
 * PERSPECTIVAL GAP:
 *   Seats should compute differently. For territorial_state and settled_citizen_body the constraint is largely coordination: it secures self-government and the welfare state, their exit is arbitrage or constrained, and their directionality sits near the beneficiary end. For aspiring_migrants and undocumented_labor_migrants it is near-total extraction with trapped exit, so their directionality sits near the full-target end and their per-seat classification should be the most extractive in the story. border_region_residents sit between: moderate power, constrained exit, real but non-maximal cost. The gap between the state's seat and the migrant's seat is the structural fact the kernel is about: the same boundary is the condition of one seat's self-government and the barrier of the other's.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (settled_citizen_body, employers_of_immigrant_labor, smuggling_networks) derive low directionality and damped effective extraction: the constraint subsidizes them. Victims (aspiring_migrants, asylum_seekers, undocumented_labor_migrants, border_region_residents) derive high directionality and amplified effective extraction, with the trapped seats nearest the full-target end and the constrained ones behind them. territorial_state sits at the agenda-setter's ambiguous point: it is the source of the constraint, so it is neither full beneficiary nor target, though it collects legitimacy and labor from the operation. nonmember_humanity is excluded in role yet maximally targeted in practice: no voice in the deliberation, full application of its rules. No directionality override is authored, because the structural derivation from beneficiary/victim declarations plus exit options already distinguishes these seats, and overrides here are per power atom rather than per agent, which would flatten exactly the distinctions the story depends on. Note that directionality is not moral desert: employers score as beneficiaries because they collect, not because the arrangement endorses them.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the boundary's coordinating mandate has outlived its function while the exclusion apparatus persists. The arrangement was founded on the problem of plural communities coexisting without a hegemonic sovereign; that half is substantially solved among states (the EU's internal abolition is the strongest demonstration), while the exclusion half has expanded. If the founding problem were dead and the arrangement persisted, the mismatched genealogy would mark it as captured. This story leaves the status contested rather than dead: bounded political community is not obviously obsolete as a coordinating good, and the welfare state has no demonstrated substitute at open scale. The tangling of genuine coordination with asymmetric distribution is exactly what blocks both a clean rope verdict (which would ignore the victims) and a clean snare verdict (which would ignore the demos).
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_locus,
    'Where does the disagreement among readings of the border_normative_status kernel sit: on whether the kernel contains an individual rights floor at all, or on how much weight that floor carries against the state''s authority?',
    'Cross-reading comparison of the beneficiary/victim structure each reading authors over the shared referent: if the readings disagree about whether non-members hold any claim, the divergence is at the kernel''s content; if they agree a claim exists and differ only on its weight against state interests, the divergence is at the proportionality stage.',
    'If the disagreement is about existence, the readings emit structurally distinct constraints with substantially different extraction values. If it is about weight, they share most of their structure and the difference is confined to the directionality of the excluded seats.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_locus, conceptual, 'Locates where this reading diverges from its siblings on the kernel.').

omega_variable(
    membership_premium_nature,
    'Is the benefit settled citizens receive from exclusion a genuine coordination good (a viable demos for self-government and redistribution) or a cartel rent on land and opportunity?',
    'Compare welfare-state sustainability and democratic quality across jurisdictions with very different degrees of openness (intra-EU free movement versus closed labor regimes), and decompose the citizen premium into a location component and an institutions component.',
    'If coordination, the arrangement sits nearer rope and most of the measured extraction is the cost of the coordination itself. If rent, the arrangement sits nearer snare and the self-determination story is cover for the capture of the location premium.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(membership_premium_nature, empirical, 'Whether the membership premium is a coordination good or a cartel rent.').

omega_variable(
    labor_rights_separability,
    'Can labor be admitted without the rightlessness that makes it cheap, or is the denial of political and legal standing structurally required by admission?',
    'Compare wages, safety outcomes, and bargaining power across guest-worker regimes, regularized populations, and free-movement areas; test whether the wage differential tracks legal status rather than productivity.',
    'If separable, a large share of the measured extraction is pure extraction layered onto a coordination function, and the sovereignty reading''s legitimacy claim covers less of the arrangement than it asserts.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(labor_rights_separability, empirical, 'Whether status-based labor extraction is separable from admission.').

omega_variable(
    enforcement_externalities,
    'Are the costs enforcement imposes on border-region residents genuine extraction, or are they a legitimate security public good?',
    'Measure property values, demographic turnover, civil-liberties incidents, and fiscal transfers in border regions relative to comparable interior regions.',
    'If they are net costs, the victim set extends beyond non-members and the arrangement''s beneficiary structure is narrower than the reading implies. If they are a public good, those residents belong in the beneficiary set instead.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(enforcement_externalities, empirical, 'Whether enforcement''s local costs are extraction or public good.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(border_normative_status__sovereignty_primary, 1945, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bord_tr_t1945, border_normative_status__sovereignty_primary, theater_ratio, 1945, 0.08).
narrative_ontology:measurement(bord_tr_t1960, border_normative_status__sovereignty_primary, theater_ratio, 1960, 0.1).
narrative_ontology:measurement(bord_tr_t1975, border_normative_status__sovereignty_primary, theater_ratio, 1975, 0.14).
narrative_ontology:measurement(bord_tr_t1990, border_normative_status__sovereignty_primary, theater_ratio, 1990, 0.19).
narrative_ontology:measurement(bord_tr_t2005, border_normative_status__sovereignty_primary, theater_ratio, 2005, 0.24).
narrative_ontology:measurement(bord_tr_t2015, border_normative_status__sovereignty_primary, theater_ratio, 2015, 0.28).
narrative_ontology:measurement(bord_tr_t2025, border_normative_status__sovereignty_primary, theater_ratio, 2025, 0.3).

% Extraction over time
narrative_ontology:measurement(bord_be_t1945, border_normative_status__sovereignty_primary, base_extractiveness, 1945, 0.35).
narrative_ontology:measurement(bord_be_t1960, border_normative_status__sovereignty_primary, base_extractiveness, 1960, 0.4).
narrative_ontology:measurement(bord_be_t1975, border_normative_status__sovereignty_primary, base_extractiveness, 1975, 0.46).
narrative_ontology:measurement(bord_be_t1990, border_normative_status__sovereignty_primary, base_extractiveness, 1990, 0.5).
narrative_ontology:measurement(bord_be_t2005, border_normative_status__sovereignty_primary, base_extractiveness, 2005, 0.53).
narrative_ontology:measurement(bord_be_t2015, border_normative_status__sovereignty_primary, base_extractiveness, 2015, 0.55).
narrative_ontology:measurement(bord_be_t2025, border_normative_status__sovereignty_primary, base_extractiveness, 2025, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(bord_su_t1945, border_normative_status__sovereignty_primary, suppression_requirement, 1945, 0.3).
narrative_ontology:measurement(bord_su_t1960, border_normative_status__sovereignty_primary, suppression_requirement, 1960, 0.36).
narrative_ontology:measurement(bord_su_t1975, border_normative_status__sovereignty_primary, suppression_requirement, 1975, 0.44).
narrative_ontology:measurement(bord_su_t1990, border_normative_status__sovereignty_primary, suppression_requirement, 1990, 0.54).
narrative_ontology:measurement(bord_su_t2005, border_normative_status__sovereignty_primary, suppression_requirement, 2005, 0.63).
narrative_ontology:measurement(bord_su_t2015, border_normative_status__sovereignty_primary, suppression_requirement, 2015, 0.69).
narrative_ontology:measurement(bord_su_t2025, border_normative_status__sovereignty_primary, suppression_requirement, 2025, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(border_normative_status__sovereignty_primary, identity_coordination).
narrative_ontology:affects_constraint(border_normative_status__sovereignty_primary, border_normative_status__freedom_primary).
narrative_ontology:affects_constraint(border_normative_status__sovereignty_primary, border_normative_status__qualified_sovereignty).

% DUAL FORMULATION NOTE:
% One kernel, three readings: each story instantiates one reading and authors its own extraction value over the shared referent (the standing border-and-exclusion arrangement). They are linked as a family so contamination and cross-reading analysis can propagate; they are not interchangeable measurements of a single constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

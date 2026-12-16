% ============================================================================
% CONSTRAINT STORY: imperial_mandate__loyalist_restoration_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_imperial_mandate__loyalist_restoration_reading, []).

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
 *   constraint_id: imperial_mandate__loyalist_restoration_reading
 *   human_readable: Imperial Mandate as Unmediated Sovereignty (Loyalist Restoration Reading)
 *   domain: political/constitutional
 *
 * SUMMARY:
 *   The loyalist restoration reading holds that the imperial mandate is a
 *   mandate to govern: sovereignty cannot be delegated to a shogun, and a
 *   ruler who does not actively govern is not legitimately ruling. In the
 *   Bakumatsu crisis this reading turned the court's long-secluded ritual
 *   authority into a political weapon, because if the mandate requires
 *   unmediated exercise then the Tokugawa commission is usurpation and
 *   treaty-making, defense, and reform all require explicit imperial
 *   initiative. This story is one member of the imperial_mandate family. Its
 *   sibling reading treats the emperor's legitimacy-conferring function as
 *   separable from administration and would author a far lower extractiveness
 *   for the same 1853 arrangement, since from that seat mediated rule is
 *   successful coordination rather than capture. Both readings share one
 *   referent, the standing arrangement under contest, and disagree about what
 *   that arrangement is; per the epsilon-invariance principle each is
 *   authored separately with its own beneficiaries, victims, and metrics.
 *
 * KEY AGENTS:
 *   - imperial_throne: nominal sovereign (institutional/identity_locked) - source of the mandate, beneficiary of restored authority, structurally constrained by it
 *   - satsuma_choshu_oligarchs: primary agenda setter (organized/arbitrage) - weaponized the direct-rule claim, staffed the restored government
 *   - tokugawa_shogunate_retainers: primary payer (organized/constrained) - administered the realm under imperial commission, then lost it
 *   - samurai_estate: payer (moderate/constrained) - stipends commuted, swords abolished, revolt crushed
 *   - rural_taxpayers: payer (powerless/trapped) - fixed cash land tax and conscription
 *   - kyoto_court_nobility: beneficiary (moderate/constrained) - consolidated rank and stipend, displaced from power
 *   - daimyo_domains: payer (organized/constrained) - hereditary autonomy abolished in 1871
 *   - freedom_and_peoples_rights_movement: excluded (organized/constrained) - argues direct rule implies representative accountability
 *   - comparative_constitutional_historians: analytical observer - sees the gap between the claim and the practice
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(imperial_mandate__loyalist_restoration_reading, 0.62).
domain_priors:suppression_score(imperial_mandate__loyalist_restoration_reading, 0.58).
domain_priors:theater_ratio(imperial_mandate__loyalist_restoration_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(imperial_mandate__loyalist_restoration_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(imperial_mandate__loyalist_restoration_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(imperial_mandate__loyalist_restoration_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(imperial_mandate__loyalist_restoration_reading, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(imperial_mandate__loyalist_restoration_reading, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(imperial_mandate__loyalist_restoration_reading, tangled_rope).
narrative_ontology:human_readable(imperial_mandate__loyalist_restoration_reading, "Imperial Mandate as Unmediated Sovereignty (Loyalist Restoration Reading)").
narrative_ontology:topic_domain(imperial_mandate__loyalist_restoration_reading, "political/constitutional").

domain_priors:requires_active_enforcement(imperial_mandate__loyalist_restoration_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(imperial_mandate__loyalist_restoration_reading, '7a1b9c00-041a-40cd-ae74-084af3d5e155').
narrative_ontology:cs_kernel_codification('7a1b9c00-041a-40cd-ae74-084af3d5e155', fixed_text).
narrative_ontology:cs_authority_grounding('7a1b9c00-041a-40cd-ae74-084af3d5e155', lineage).
narrative_ontology:cs_interpretation_layer_present('7a1b9c00-041a-40cd-ae74-084af3d5e155').
narrative_ontology:cs_reading_relation('7a1b9c00-041a-40cd-ae74-084af3d5e155', imperial_mandate__bakufu_delegation_reading, coexists_with).
narrative_ontology:cs_axiom('7a1b9c00-041a-40cd-ae74-084af3d5e155', foundational, unmediated_imperial_sovereignty).
narrative_ontology:cs_axiom_status(unmediated_imperial_sovereignty, holdable).
narrative_ontology:cs_axiom_grounding('7a1b9c00-041a-40cd-ae74-084af3d5e155', unmediated_imperial_sovereignty, theological).
narrative_ontology:cs_axiom('7a1b9c00-041a-40cd-ae74-084af3d5e155', foundational, legitimacy_inseparable_from_active_governance).
narrative_ontology:cs_axiom_status(legitimacy_inseparable_from_active_governance, holdable).
narrative_ontology:cs_axiom_grounding('7a1b9c00-041a-40cd-ae74-084af3d5e155', legitimacy_inseparable_from_active_governance, deontological).
narrative_ontology:cs_axiom('7a1b9c00-041a-40cd-ae74-084af3d5e155', secondary, kuge_court_administration_of_restored_government).
narrative_ontology:cs_axiom_status(kuge_court_administration_of_restored_government, overridden).
narrative_ontology:cs_axiom_grounding('7a1b9c00-041a-40cd-ae74-084af3d5e155', kuge_court_administration_of_restored_government, conventional).
narrative_ontology:cs_reference_frame('7a1b9c00-041a-40cd-ae74-084af3d5e155', unmediated_imperial_sovereignty).
narrative_ontology:cs_drift_state('7a1b9c00-041a-40cd-ae74-084af3d5e155', bakumatsu_foreign_pressure, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('7a1b9c00-041a-40cd-ae74-084af3d5e155', '').
narrative_ontology:cs_kernel_id(imperial_mandate__loyalist_restoration_reading, imperial_mandate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(imperial_mandate__loyalist_restoration_reading, imperial_throne).
narrative_ontology:constraint_beneficiary(imperial_mandate__loyalist_restoration_reading, kyoto_court_nobility).
narrative_ontology:constraint_beneficiary(imperial_mandate__loyalist_restoration_reading, satsuma_choshu_oligarchs).
narrative_ontology:constraint_victim(imperial_mandate__loyalist_restoration_reading, tokugawa_shogunate_retainers).
narrative_ontology:constraint_victim(imperial_mandate__loyalist_restoration_reading, daimyo_domains).
narrative_ontology:constraint_victim(imperial_mandate__loyalist_restoration_reading, samurai_estate).
narrative_ontology:constraint_victim(imperial_mandate__loyalist_restoration_reading, rural_taxpayers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(imperial_mandate__loyalist_restoration_reading, daimyo_domains).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The emperor and the court institution that carries the mandate. In the Tokugawa order the throne granted legitimacy and received stipends while being excluded from decision; after 1868 it issued the rescripts that dissolved the old order, received imperial estates, and became constitutionally sovereign in 1889. Its occupant cannot decline the mandate, cannot leave the office, and cannot act publicly without ministers who draft and countersign the texts issued in its name.
narrative_ontology:constraint_stakeholder(imperial_mandate__loyalist_restoration_reading, imperial_throne, beneficiary,
    institutional, civilizational, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(imperial_mandate__loyalist_restoration_reading, imperial_throne, agenda_setter).

% Hereditary court nobles whose rank and income depended on proximity to the throne. They promoted restoration, received consolidated stipends and patents of nobility, and were largely displaced from policy-making by the domain-based leaders within a few years. Their exit is constrained: their status depends on the mandate continuing, and they hold no independent territorial or military base.
narrative_ontology:constraint_stakeholder(imperial_mandate__loyalist_restoration_reading, kyoto_court_nobility, beneficiary,
    moderate, generational, constrained, national).

% Mid-ranking samurai from Satsuma and Choshu who took up the direct-imperial-rule claim to displace the bakufu, fought the Boshin War in the emperor's name, and then staffed the council of state, the ministries, and the army. They draft the rescripts, choose the emperor's advisors, and hold both the policy agenda and the revenues of the new state. Their exit is arbitrage: they can move between domain service, court service, and state office.
narrative_ontology:constraint_stakeholder(imperial_mandate__loyalist_restoration_reading, satsuma_choshu_oligarchs, agenda_setter,
    organized, biographical, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(imperial_mandate__loyalist_restoration_reading, satsuma_choshu_oligarchs, beneficiary).

% The Tokugawa house and its retainers administered the realm under imperial commission for more than two centuries. After 1867 they returned the governing authority they had exercised, and after the 1868 campaign they surrendered Edo, gave up their domains, and were relocated to Shizuoka at reduced rank. Their exit is constrained: they negotiated surrender rather than being destroyed, but they cannot recover the offices or revenues they held.
narrative_ontology:constraint_stakeholder(imperial_mandate__loyalist_restoration_reading, tokugawa_shogunate_retainers, payer,
    organized, generational, constrained, national).

% The hereditary lords of the some hundreds of domains, each with its own administration, troops, and rice revenue. They were converted into governors in 1869 and abolished as domains in 1871, receiving peerage titles, Tokyo residences, and state bonds in exchange for hereditary authority. They pay with autonomy, revenue, and military capacity; they collect in protected personal wealth and state assumption of domain debts.
narrative_ontology:constraint_stakeholder(imperial_mandate__loyalist_restoration_reading, daimyo_domains, payer,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(imperial_mandate__loyalist_restoration_reading, daimyo_domains, beneficiary).

% The hereditary warrior class, whose stipends were paid in rice by the domains and who held the monopoly on arms. Within a decade the government commuted stipends into bonds, abolished the carrying of swords, ended caste distinctions, and introduced conscription for commoners. Many fell into poverty, and the Satsuma Rebellion of 1877 was their armed attempt to reverse the settlement; it failed. Their exit is constrained: they can seek employment in the new administration, police, or army, but their inherited position no longer exists.
narrative_ontology:constraint_stakeholder(imperial_mandate__loyalist_restoration_reading, samurai_estate, payer,
    moderate, biographical, constrained, national).

% Cultivators who pay the land tax that funds the state. The 1873 reform fixed the assessment in cash on registered land value, so the state's revenue no longer fell with rice prices while cultivators carried the price risk; conscription removes sons from the household. They have petitioned, rioted, and organized locally, but they hold no legal voice in the settlement and their exit is effectively none.
narrative_ontology:constraint_stakeholder(imperial_mandate__loyalist_restoration_reading, rural_taxpayers, payer,
    powerless, biographical, trapped, national).

% Journalists, former samurai, landlords, and village leaders who argue that direct imperial rule implies a written constitution, a representative assembly, and ministers accountable to an elected body. They are subject to press ordinances, fines, and imprisonment, and are not admitted to the councils that draft the constitution or select the emperor's advisors. They obtained the 1881 rescript promising a constitution, but not the government they wanted.
narrative_ontology:constraint_stakeholder(imperial_mandate__loyalist_restoration_reading, freedom_and_peoples_rights_movement, excluded,
    organized, biographical, constrained, national).

% Scholars outside the beneficiary set who study the Bakumatsu-to-Meiji settlement comparatively: the German constitutional borrowings, the survival of the imperial institution after 1945, and the gap between the direct-rule claim and the genro's practice. They neither collect from nor bear the mandate; their seat consists of archival access and distance from the claimants.
narrative_ontology:constraint_stakeholder(imperial_mandate__loyalist_restoration_reading, comparative_constitutional_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(imperial_mandate__loyalist_restoration_reading, satsuma_choshu_oligarchs).
narrative_ontology:fixing_cost_class(imperial_mandate__loyalist_restoration_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a single recognized locus of legitimacy for a polity of hundreds of autonomous domains, so that succession, treaty ratification, and the transfer of governing authority can be settled without a war over each question. The mandate is what makes the Japanese realm one thing rather than a set of separate domains, and the 1868 settlement ended the sovereignty split between court and bakufu without a dynastic war.
% TRANSFER_FUNCTION: Moves rice, labor, and obedience upward from rural cultivators through domain and bakufu administration, and after 1868 through the Meiji state, to the holders of governing office; bestows legitimacy downward from the throne onto whoever exercises power in its name. After 1868 it also moves hereditary rank and stipend from the warrior estate into state bonds, offices, and a peerage.
% ABSENT_VOICES: Rural commoners and the people's rights movement would object that direct imperial rule was used to justify a state that taxed them at fixed cash rates, conscripted their sons, and suppressed their assemblies; treaty-power ministers would object that unmediated sovereignty made ratification and diplomatic responsibility unpredictable. The excluded seats are ordinary subjects and the foreign negotiators, neither of whom is admitted to the councils that settle what the mandate means.
% DISAPPEARANCE_RATIONALE: If the imperial mandate vanished, the Meiji settlement would lose its basis: the constitutional sovereignty articles, the armed services' direct imperial command, the peerage, and the state's claim to obedience would all have to be rebuilt on another foundation. Even the postwar constitution of 1947 retained the emperor as the symbol of the state and of the unity of the people rather than abolishing the institution, which indicates how much of the political order depends on it.
% FOUNDING_PROBLEM: The Bakumatsu crisis: armed foreign pressure, treaties concluded without imperial authorization, and a sovereignty split between the secluded court in Kyoto and the bakufu in Edo that made a unified response impossible and left every political decision vulnerable to a legitimacy veto.
% FOUNDING_PROBLEM_CORROBORATION: The bakufu's own memorials and its request for imperial ratification of the 1858 treaty attest that the problem was real and attributed to the split; the loyalist position is attested by the shishi memorials and the 1868 Charter Oath. Comparative constitutional historians, outside the beneficiary set, attest that the problem was substantially redefined rather than solved after 1868, since the restored government immediately reproduced mediated decision-making through the genro, the Privy Council, and the imperial household ministry.
narrative_ontology:disappearance_verdict(imperial_mandate__loyalist_restoration_reading, world_rearranges).
narrative_ontology:founding_problem_status(imperial_mandate__loyalist_restoration_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(imperial_mandate__loyalist_restoration_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(imperial_mandate__loyalist_restoration_reading, 'none', 1).
narrative_ontology:epsilon_provenance(imperial_mandate__loyalist_restoration_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(imperial_mandate__loyalist_restoration_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(imperial_mandate__loyalist_restoration_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(imperial_mandate__loyalist_restoration_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The reading's own description of the Tokugawa order is extraction, and extractiveness closes the interval at 0.62: the mandate's authority was consumed by an administrative class that paid the court in rice and ritual while governing in its name. The metrics are authored independently of the claim. Extractiveness is substantial because the restored arrangement the reading authorized also transferred: the land tax, fixed in cash from 1873, carried the state's revenue; stipends were commuted to bonds; domains were abolished; and conscription took young men. Suppression is real but not total at 0.58: the Ansei Purge, the press ordinances of 1875 and 1887, police administration, and the defeat of the Satsuma Rebellion were all needed to hold the interpretation, yet the rights movement obtained the 1881 rescript promising a constitution and a Diet. Theater rises across the interval to 0.42 because the 1889 settlement formalized a sovereign who reigned while a small council of elders governed. Accessibility collapse is moderate at 0.48: bakufu confederation, domain federalism, and popular sovereignty all remained thinkable and were argued. Resistance is 0.52: the Satsuma Rebellion, peasant uprisings, and the rights movement.
 *
 * PERSPECTIVAL GAP:
 *   From the throne's seat the mandate is a demand rather than a possession: the emperor must be seen, must issue rescripts, cannot decline, and cannot leave, and the identity lock is the point. From the oligarchs' seat the same mandate is an instrument they wield because they draft the texts the emperor issues, so they sit near the beneficiary end. From the samurai estate's seat the restoration arrived as dispossession: the class that had been the mandate's armed bearer lost stipends, swords, and status within a decade, and its revolt was put down in the emperor's name. From the rural taxpayer's seat the mandate is fiscal extraction enforced by a conscripting state. The engine computes these divergences from the declared roles and exits; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the oligarchs (offices and the direction of policy), the court nobility (consolidated rank and stipends), and the throne (restored revenue and public sovereignty). Victims: Tokugawa retainers (confiscated domains, defeated armies), daimyo domains (autonomy abolished in 1871), the samurai estate (hereditary stipends commuted, warrior privileges abolished), and rural taxpayers (land tax and conscription). One override is declared for the institutional power atom at d=0.40: the throne is listed as a beneficiary because it gained revenue and authority, but a derivation from beneficiary status alone would understate the cost side, since the throne's exit is identity_locked and its occupant bears the mandate's demands rather than controlling them. No other override is needed: the oligarchs' arbitrage exit, the daimyo and samurai constrained exits, and the taxpayers' trapped exit already differentiate the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two mislabels. Treating the mandate as pure coordination would ignore that the restoration transferred rank, revenue, and office asymmetrically, and that the class which had borne the mandate's military burden was destroyed in its name; the coordination is real but not shared. Treating it as pure extraction would ignore that the mandate solves a genuine problem, namely how a polity of hundreds of autonomous domains can settle succession, treaty ratification, and the transfer of power without a war over each question, and that the settlement ended the sovereignty split without a dynastic war. The tangled-rope reading holds both: real coordination with an asymmetric distribution of its costs. The mandate's own history adds a twist, since the loyalist claim that intermediaries are usurpers produced new intermediaries in the genro, the Privy Council, and the imperial household ministry. Because the founding-problem status is contested while the disappearance verdict is world_rearranges, no capture or zombie inference is warranted: the arrangement is load-bearing, and the live question is who directs it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    committer_reading_relation,
    'This is one reading of the imperial_mandate kernel; what would the sibling bakufu_delegation_reading change structurally?',
    'Compare the two readings'' beneficiary and victim declarations: the sibling places the Tokugawa house among legitimate beneficiaries and the court among protected parties, yielding a much lower extractiveness for the same 1853 arrangement.',
    'If the sibling reading is correct, the extraction measured here is the price of a working delegation rather than usurpation, and the tangled-rope classification would move toward rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(committer_reading_relation, conceptual, 'Kernel-reading relation: committer structure for the imperial_mandate kernel.').

omega_variable(
    mediation_persistence,
    'Did unmediated imperial rule actually eliminate intermediaries, or did it substitute genro, Privy Council, and household officials for the bakufu?',
    'Archival study of who drafted the imperial rescripts and who controlled access to the throne between 1881 and 1889, together with the constitutional articles establishing ministerial countersignature.',
    'If mediation persisted, this reading''s own constraint operates as legitimating cover for a new delegation, raising theater and supporting an extraction-flavored computation for the throne''s seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(mediation_persistence, empirical, 'Whether direct imperial rule removed intermediaries or replaced them.').

omega_variable(
    constitutional_domestication,
    'Does the 1889 Constitution vindicate the loyalist reading by combining the rights of sovereignty in the emperor, or domesticate it through ministerial countersignature, the Privy Council, and a household ministry insulated from the cabinet?',
    'Textual and institutional comparison of the constitutional articles with the actual operation of the genro and the household, plus counterfactual analysis of crises in which the emperor''s unmediated preference was overridden.',
    'If domesticated, the constraint''s principal beneficiaries are the oligarchy rather than the throne and the direct-rule claim is partly theater; if vindicated, the throne sits nearer the target end of the directionality scale than declared.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(constitutional_domestication, conceptual, 'Whether the constitutional settlement realizes or absorbs the unmediated-sovereignty claim.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(imperial_mandate__loyalist_restoration_reading, 0, 36).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(impe_tr_t0, imperial_mandate__loyalist_restoration_reading, theater_ratio, 0, 0.3).
narrative_ontology:measurement(impe_tr_t6, imperial_mandate__loyalist_restoration_reading, theater_ratio, 6, 0.34).
narrative_ontology:measurement(impe_tr_t12, imperial_mandate__loyalist_restoration_reading, theater_ratio, 12, 0.38).
narrative_ontology:measurement(impe_tr_t18, imperial_mandate__loyalist_restoration_reading, theater_ratio, 18, 0.34).
narrative_ontology:measurement(impe_tr_t24, imperial_mandate__loyalist_restoration_reading, theater_ratio, 24, 0.38).
narrative_ontology:measurement(impe_tr_t30, imperial_mandate__loyalist_restoration_reading, theater_ratio, 30, 0.41).
narrative_ontology:measurement(impe_tr_t36, imperial_mandate__loyalist_restoration_reading, theater_ratio, 36, 0.42).

% Extraction over time
narrative_ontology:measurement(impe_be_t0, imperial_mandate__loyalist_restoration_reading, base_extractiveness, 0, 0.52).
narrative_ontology:measurement(impe_be_t6, imperial_mandate__loyalist_restoration_reading, base_extractiveness, 6, 0.56).
narrative_ontology:measurement(impe_be_t12, imperial_mandate__loyalist_restoration_reading, base_extractiveness, 12, 0.6).
narrative_ontology:measurement(impe_be_t18, imperial_mandate__loyalist_restoration_reading, base_extractiveness, 18, 0.66).
narrative_ontology:measurement(impe_be_t24, imperial_mandate__loyalist_restoration_reading, base_extractiveness, 24, 0.68).
narrative_ontology:measurement(impe_be_t30, imperial_mandate__loyalist_restoration_reading, base_extractiveness, 30, 0.65).
narrative_ontology:measurement(impe_be_t36, imperial_mandate__loyalist_restoration_reading, base_extractiveness, 36, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(impe_su_t0, imperial_mandate__loyalist_restoration_reading, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(impe_su_t6, imperial_mandate__loyalist_restoration_reading, suppression_requirement, 6, 0.55).
narrative_ontology:measurement(impe_su_t12, imperial_mandate__loyalist_restoration_reading, suppression_requirement, 12, 0.5).
narrative_ontology:measurement(impe_su_t18, imperial_mandate__loyalist_restoration_reading, suppression_requirement, 18, 0.45).
narrative_ontology:measurement(impe_su_t24, imperial_mandate__loyalist_restoration_reading, suppression_requirement, 24, 0.65).
narrative_ontology:measurement(impe_su_t30, imperial_mandate__loyalist_restoration_reading, suppression_requirement, 30, 0.6).
narrative_ontology:measurement(impe_su_t36, imperial_mandate__loyalist_restoration_reading, suppression_requirement, 36, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(imperial_mandate__loyalist_restoration_reading, identity_coordination).
narrative_ontology:affects_constraint(imperial_mandate__loyalist_restoration_reading, imperial_mandate__bakufu_delegation_reading).

% DUAL FORMULATION NOTE:
% The imperial_mandate family decomposes into two readings of one kernel: loyalist_restoration (unmediated sovereignty, high extractiveness for the mediated order) and bakufu_delegation (separable legitimacy, low extractiveness for the same order). They are separate constraints because their extractiveness differs under the same observable, per the epsilon-invariance principle.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(imperial_mandate__loyalist_restoration_reading, institutional, 0.4).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

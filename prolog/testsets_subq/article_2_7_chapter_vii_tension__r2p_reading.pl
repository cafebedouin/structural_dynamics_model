% ============================================================================
% CONSTRAINT STORY: article_2_7_chapter_vii_tension__r2p_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_article_2_7_chapter_vii_tension__r2p_reading, []).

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
 *   constraint_id: article_2_7_chapter_vii_tension__r2p_reading
 *   human_readable: Responsibility to Protect Reading of the Article 2(7)/Chapter VII Tension
 *   domain: international_law/political_philosophy/security
 *
 * SUMMARY:
 *   Article 2(7) of the UN Charter bars UN intervention in matters
 *   'essentially within the domestic jurisdiction' of a state, while its
 *   second clause exempts Chapter VII enforcement. This constraint is the R2P
 *   reading of that kernel: sovereignty is conditional on a state's
 *   protection of its population, and systematic atrocity triggers an
 *   international responsibility to protect that passes to the international
 *   community when the state is 'manifestly failing'. The reading was
 *   institutionalized by the ICISS report (2001), the 2005 World Summit
 *   Outcome Document (paras. 138-140) and Security Council practice
 *   (Resolution 1973 on Libya, the Darfur and Libya referrals, the Joint
 *   Office). Its sibling reading holds the domestic-jurisdiction bar as the
 *   rule and confines Chapter VII intervention to inter-state aggression or
 *   explicit consent. The readings share one text and one standing
 *   arrangement; they differ over where the domestic-jurisdiction boundary
 *   lies, and therefore over who bears the extraction.
 *
 * KEY AGENTS:
 *   - persecuted_populations: primary beneficiary (powerless/trapped) - the population the norm is written for
 *   - targeted_states: primary payer (moderate/constrained) - sovereignty overridden when the Council authorizes
 *   - sovereignty_as_shield_norm: non-agent payer (institutional/civilizational) - the absolute non-intervention principle eroded by the exception
 *   - intervening_humanitarian_coalition: agenda-setter and secondary beneficiary (institutional/mobile) - executes the mandate and captures the outcome
 *   - security_council_veto_holders: agenda-setter (institutional/arbitrage) - the gate; no permanent member is ever a target
 *   - un_secretariat_r2p_machinery: agenda-setter (organized/constrained) - the Special Adviser, joint office and annual reports that fix the norm's content
 *   - veto_sheltered_populations: excluded (powerless/trapped) - populations whose perpetrators a permanent member protects
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(article_2_7_chapter_vii_tension__r2p_reading, 0.62).
domain_priors:suppression_score(article_2_7_chapter_vii_tension__r2p_reading, 0.6).
domain_priors:theater_ratio(article_2_7_chapter_vii_tension__r2p_reading, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(article_2_7_chapter_vii_tension__r2p_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(article_2_7_chapter_vii_tension__r2p_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(article_2_7_chapter_vii_tension__r2p_reading, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(article_2_7_chapter_vii_tension__r2p_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(article_2_7_chapter_vii_tension__r2p_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(article_2_7_chapter_vii_tension__r2p_reading, tangled_rope).
narrative_ontology:human_readable(article_2_7_chapter_vii_tension__r2p_reading, "Responsibility to Protect Reading of the Article 2(7)/Chapter VII Tension").
narrative_ontology:topic_domain(article_2_7_chapter_vii_tension__r2p_reading, "international_law/political_philosophy/security").

domain_priors:requires_active_enforcement(article_2_7_chapter_vii_tension__r2p_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(article_2_7_chapter_vii_tension__r2p_reading, '6f79ed8a-6f86-4e69-8be9-07d5c95921f2').
narrative_ontology:cs_kernel_codification('6f79ed8a-6f86-4e69-8be9-07d5c95921f2', fixed_text).
narrative_ontology:cs_authority_grounding('6f79ed8a-6f86-4e69-8be9-07d5c95921f2', practice).
narrative_ontology:cs_interpretation_layer_present('6f79ed8a-6f86-4e69-8be9-07d5c95921f2').
narrative_ontology:cs_reading_relation('6f79ed8a-6f86-4e69-8be9-07d5c95921f2', article_2_7_chapter_vii_tension__sovereignty_first_reading, influences).
narrative_ontology:cs_axiom('6f79ed8a-6f86-4e69-8be9-07d5c95921f2', foundational, sovereignty_conditional_on_population_protection).
narrative_ontology:cs_axiom_status(sovereignty_conditional_on_population_protection, holdable).
narrative_ontology:cs_axiom_grounding('6f79ed8a-6f86-4e69-8be9-07d5c95921f2', sovereignty_conditional_on_population_protection, deontological).
narrative_ontology:cs_axiom('6f79ed8a-6f86-4e69-8be9-07d5c95921f2', foundational, atrocity_crimes_trigger_international_responsibility).
narrative_ontology:cs_axiom_status(atrocity_crimes_trigger_international_responsibility, holdable).
narrative_ontology:cs_axiom_grounding('6f79ed8a-6f86-4e69-8be9-07d5c95921f2', atrocity_crimes_trigger_international_responsibility, instrumental).
narrative_ontology:cs_reference_frame('6f79ed8a-6f86-4e69-8be9-07d5c95921f2', sovereignty_as_conditional_trusteeship).
narrative_ontology:cs_drift_state('6f79ed8a-6f86-4e69-8be9-07d5c95921f2', contemporary_post_libya, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('6f79ed8a-6f86-4e69-8be9-07d5c95921f2', '').
narrative_ontology:cs_kernel_id(article_2_7_chapter_vii_tension__r2p_reading, article_2_7_chapter_vii_tension).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(article_2_7_chapter_vii_tension__r2p_reading, persecuted_populations).
narrative_ontology:constraint_beneficiary(article_2_7_chapter_vii_tension__r2p_reading, intervening_humanitarian_coalition).
narrative_ontology:constraint_victim(article_2_7_chapter_vii_tension__r2p_reading, targeted_states).
narrative_ontology:constraint_victim(article_2_7_chapter_vii_tension__r2p_reading, sovereignty_as_shield_norm).
narrative_ontology:constraint_vindicates(article_2_7_chapter_vii_tension__r2p_reading, sovereignty_as_responsibility_doctrine).
narrative_ontology:constraint_vindicates(article_2_7_chapter_vii_tension__r2p_reading, chapter_vii_primacy_over_domestic_jurisdiction).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Are the population the norm is written for: those facing genocide, war crimes, ethnic cleansing or crimes against humanity at the hands of their own state or of armed groups the state cannot or will not control. They have no exit from the state that persecutes them and no seat in the body that decides whether they are protected. What flows to them is protection when a Council-authorized mission actually deploys, and statements otherwise. Their protection is the justification for overriding another state's sovereignty.
narrative_ontology:constraint_stakeholder(article_2_7_chapter_vii_tension__r2p_reading, persecuted_populations, beneficiary,
    powerless, immediate, trapped, national).

% Are the states whose domestic conduct becomes the object of Council action. When a determination is made they face sanctions, ICC referral, arms embargoes, no-fly zones or force, and lose control over their internal affairs for the duration. They can contest through the sovereignty-first reading, seek a patron among the permanent members, comply, or resist. Their exit from the norm is bounded: the norm reaches them but not the states that authorize it.
narrative_ontology:constraint_stakeholder(article_2_7_chapter_vii_tension__r2p_reading, targeted_states, payer,
    moderate, biographical, constrained, national).

% The Article 2(7) domestic-jurisdiction shield itself, as a norm rather than an actor. Under this reading it loses its absolute character and becomes conditional on protection, so its authority is the price paid for the R2P exception. It has no exit from that erosion except the counter-reading. Listed for completeness as a non-agent entity: it collects nothing and cannot itself be a target.
narrative_ontology:constraint_stakeholder(article_2_7_chapter_vii_tension__r2p_reading, sovereignty_as_shield_norm, payer,
    institutional, civilizational, trapped, universal).
narrative_ontology:stakeholder_non_agent(article_2_7_chapter_vii_tension__r2p_reading, sovereignty_as_shield_norm).

% Are the states and regional organizations that execute an authorized mandate (NATO in Libya and Kosovo, France in CÃ´te d'Ivoire, the coalition in the Yazidi case). They interpret the mandate's scope in operational practice, which is where regime change can enter through a protection authorization. They gain strategic position, domestic political credit and a say in the target's post-intervention settlement, and they sometimes deliver protection. Their exit is mobile: they can decline the mission at any point.
narrative_ontology:constraint_stakeholder(article_2_7_chapter_vii_tension__r2p_reading, intervening_humanitarian_coalition, agenda_setter,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(article_2_7_chapter_vii_tension__r2p_reading, intervening_humanitarian_coalition, beneficiary).

% Hold the authorization gate: five permanent members, each able to stop a resolution. No permanent member is ever a target, and their own territories are outside the norm's reach. They trade protection against strategic accommodation: Russia and China have blocked action on Syria and Myanmar, the United States on Israel and on the Kosovo bypass of the Council. They set the agenda, and the arrangement's selectivity runs through them.
narrative_ontology:constraint_stakeholder(article_2_7_chapter_vii_tension__r2p_reading, security_council_veto_holders, agenda_setter,
    institutional, generational, arbitrage, global).

% Is the administrative infrastructure of the norm: the Special Adviser on the Responsibility to Protect, the Joint Office on Genocide Prevention, the Secretary-General's annual reports and the informal Group of Friends. It fixes the norm's content by classification ('R2P situation', 'atrocity crimes'), briefs the Council and produces the doctrine's textual record. It holds no coercive power and is constrained by what the Council will tolerate, but it is the layer that absorbs drift without surfacing revision.
narrative_ontology:constraint_stakeholder(article_2_7_chapter_vii_tension__r2p_reading, un_secretariat_r2p_machinery, agenda_setter,
    organized, biographical, constrained, global).

% Live under perpetrators whose conduct is documented and classified but never reaches binding action because a permanent member protects the perpetrator or blocks the response. They hear the norm invoked in statements and see it not applied. They are not in the conversation: no seat, no vote, no briefing that changes the veto arithmetic. Their cost is the norm's absence rather than a transfer through it.
narrative_ontology:constraint_stakeholder(article_2_7_chapter_vii_tension__r2p_reading, veto_sheltered_populations, excluded,
    powerless, immediate, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(article_2_7_chapter_vii_tension__r2p_reading, intervening_humanitarian_coalition).
narrative_ontology:fixing_cost_class(article_2_7_chapter_vii_tension__r2p_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared threshold and a division of labor for responding to atrocity crimes: the state holds the primary responsibility to protect its population, the international community assists, and it responds 'timely and decisively' through the Security Council. It coordinates expectations among states, gives the General Assembly and regional organizations a role, and supplies a normative alternative to either unilateral intervention or pure paralysis.
% TRANSFER_FUNCTION: Moves sovereign prerogative from the target state to the Security Council's authorization gate and to whichever coalition executes; moves protection (sometimes), political credit and strategic position to the intervening coalition; moves moral and legal authority from the absolute non-intervention shield to the conditional-sovereignty doctrine. Material resources flow from the intervening states' militaries and from sanctions into the target's economy.
% ABSENT_VOICES: Populations under a veto-sheltered perpetrator have no seat: no permanent member is ever the target, and affected populations are heard, at most, through briefings. Elected Council members hold a seat without the veto. The General Assembly is largely bypassed under Chapter VII. The target state's population is nominally represented by a government that may itself be the perpetrator.
% DISAPPEARANCE_RATIONALE: If the R2P reading vanished overnight and the Charter were read as barring internal intervention without consent, the atrocity-related Council referrals, the Joint Office's classifications, the normative grounds for sanctions and ICC referrals on atrocity grounds, and the legitimacy vocabulary of humanitarian intervention would all lose their frame. Interventions would still occur, but under other justifications (counter-terrorism, regional mandates, consent), and the sovereignty-first reading would become the operative settlement.
% FOUNDING_PROBLEM: The 1990s exposed a gap: mass atrocity inside a state produced paralysis (Rwanda, Srebrenica), while Kosovo showed unilateral intervention. Post-colonial states and humanitarian advocates both needed a framework reconciling the Charter's non-intervention bar with the protection of populations; the ICISS commission (2001) proposed reframing sovereignty as responsibility.
% FOUNDING_PROBLEM_CORROBORATION: The ICISS report (2001) and the 2005 World Summit Outcome Document attest the original framing from outside any single state's interest. Brazil's 'responsibility while protecting' proposal (2011), the Non-Aligned Movement's reservations, and Russian and Chinese statements after Libya attest from outside the Western beneficiary set that the founding problem has become a legitimacy dispute. R2P advocates (the Global Centre, the Special Adviser) attest it remains live; the populations under veto-sheltered perpetrators attest that in practice it is dead.
narrative_ontology:disappearance_verdict(article_2_7_chapter_vii_tension__r2p_reading, world_rearranges).
narrative_ontology:founding_problem_status(article_2_7_chapter_vii_tension__r2p_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(article_2_7_chapter_vii_tension__r2p_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(article_2_7_chapter_vii_tension__r2p_reading, 'none', 1).
narrative_ontology:epsilon_provenance(article_2_7_chapter_vii_tension__r2p_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(article_2_7_chapter_vii_tension__r2p_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(article_2_7_chapter_vii_tension__r2p_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(article_2_7_chapter_vii_tension__r2p_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as the interval's end state (t=25). Extraction 0.62: the R2P reading legitimizes the override of a state's domestic authority and the erosion of the non-intervention shield, and it routes that override through a gate no great power is subject to. Suppression 0.60: the norm's coercive edge is Chapter VII (sanctions, referrals, no-fly zones, force), tempered by the veto. Theater 0.50: the norm's declaratory output (presidential statements, annual reports, summit language) tracks its operative output only weakly after 2011, which is why the series rises from 0.15 to 0.50 as the vocabulary spread while delivery became selective. Accessibility collapse 0.45: alternatives (the sibling reading, the veto, forum-shopping to regional organizations) remain available, so the constraint does not close the space. Resistance 0.60: the sovereignty-first coalition, target states and post-colonial critics actively contest it. The temporal series shares one six-point grid. Extractiveness and suppression_requirement diverge after t=15: normative expectation hardened while enforcement capacity decayed under the veto, the signature of a norm whose authority outruns its machinery.
 *
 * PERSPECTIVAL GAP:
 *   From the intervening coalition's seat (and the Council's) the constraint is an achievement: a doctrine that finally permits timely response to atrocity, with real cases (Kenya mediation 2008, CÃ´te d'Ivoire 2011, the Darfur referral, Libya 2011, the Yazidi referral in Iraq). From the targeted state's seat it is a sovereignty override that arrives with a humanitarian vocabulary and leaves regime change; from the sovereignty-first seat it is the shield's erosion; from the veto-sheltered populations' seat it is the same paralysis in new language. The engine computes these seat differences from the structural data; the claimed type does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations drive d low for persecuted populations (the norm's protected class) and for the intervening coalition (which executes and captures the outcome). Victim declarations drive d high for targeted states (sovereignty overridden, constrained exit) and for the sovereignty-as-shield norm, which is listed as a non-agent payer for completeness and is excluded from the derivation and from directionality by the agent-hood gate. The veto holders are not declared as beneficiaries even though no permanent member is ever a target, so the derivation leaves them near symmetric; the asymmetry is real, but a power-atom-level override on 'institutional' would also contaminate the coalition's seat, so no override is authored and the asymmetry is recorded here instead. Veto-sheltered populations carry 'excluded' rather than 'payer' because their cost is the absence of the constraint's operation, not a transfer through it.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether R2P is coordination with extraction (tangled rope) or extraction with a coordination cover (snare), and whether the norm has atrophied into a piton. Tangled rope is supported by real coordination: the norm supplies a shared threshold and an agreed channel, and non-forcible instruments (mediation, ICC referral, arms embargoes, monitoring) have delivered without war. Snare is supported by the selection pattern: action tracks strategic interest more than atrocity severity (Libya acted; Syria and Myanmar vetoed; Sri Lanka never reached the agenda). Piton is supported by the post-2011 record, where the theatrical half dominates. The constraint is not fully mandatrophied because the normative framework still constrains how states justify inaction, but the founding problem is genuinely contested between live and dead. founding_problem_status=contested against disappearance_verdict=world_rearranges is a dispute record, not a capture verdict.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is one reading (r2p_reading) of kernel article_2_7_chapter_vii_tension: what would the sibling reading change structurally, and where is the disagreement located?',
    'Side-by-side comparison of the two readings'' constraint stories. The sibling locates authority in explicit consent or Chapter VII findings confined to inter-state aggression, so the same Charter text yields a different beneficiary/victim structure (the target state as beneficiary of the shield, the persecuted population as payer) and a different epsilon for the same standing arrangement.',
    'If the sibling reading is adopted, the domestic-jurisdiction shield reinstates itself as the baseline and the extraction falls on persecuted populations rather than on the target state and the sovereignty shield; the arrangement then classifies closer to a rope for states and a snare for populations.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'The kernel contest: where the domestic-jurisdiction boundary lies, and who bears the extraction under each reading.').

omega_variable(
    selective_enforcement_attribution,
    'Is the observed pattern of R2P action explained by atrocity severity or by the strategic interests of veto holders and intervening coalitions?',
    'Comparative case analysis holding severity roughly constant across cases with varying strategic salience (Libya acted, Syria vetoed, Myanmar vetoed, Darfur referred without force, Kenya mediated).',
    'If strategic interest dominates, the constraint sits nearer the snare pole with humanitarian cover and the coordination function is largely nominal; if severity dominates, it sits nearer the rope pole.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(selective_enforcement_attribution, empirical, 'Whether R2P''s activation pattern tracks atrocity or great-power interest.').

omega_variable(
    sovereignty_erosion_cost_or_correction,
    'Is the erosion of the sovereignty-as-shield norm a cost of the R2P reading or the coordination benefit itself?',
    'Assessment of whether the pluralist non-intervention order protects small states from great-power intervention generally, or merely protects perpetrators from accountability, by comparing intervention rates for strategic versus atrocity motives.',
    'If erosion is a cost, the R2P reading extracts from a genuine coordination good (the pluralist order) and the victim declaration for the shield is correct. If it is a correction, the shield was never a coordination good for most states and the victim declaration overstates the loss.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sovereignty_erosion_cost_or_correction, conceptual, 'Whether the sovereignty shield''s weakening should be scored as extraction or as repair.').

omega_variable(
    protection_outcome_attribution,
    'Do R2P-authorized interventions improve protection outcomes for the populations they claim to protect, relative to the counterfactual?',
    'Post-intervention protection data compared with matched non-intervention cases (Libya''s aftermath, Mali spillover, Kosovo, CÃ´te d''Ivoire, Kenya).',
    'If outcomes do not improve, persecuted populations are nominal rather than real beneficiaries and the declared beneficiary structure should move them toward the payer side; if they do, the coordination function is measured as substantial.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(protection_outcome_attribution, empirical, 'Whether the norm''s protected class actually receives protection.').

omega_variable(
    mandate_capture_degree,
    'How much of the executed mandate exceeded the protection purpose, as in Libya''s slide to regime change and Kosovo''s bypass of the Council?',
    'Operational record against the authorizing text: Resolution 1973''s civilian-protection language versus the air campaign''s targets and the arming of opposition forces.',
    'If the mandate was substantially exceeded, the capture of the intervention by the coalition is established and the gain_flow to that seat is confirmed; if not, the humanitarian framing of the execution holds and the capture claim weakens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(mandate_capture_degree, empirical, 'Whether authorized protection missions are captured for regime-change ends.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(article_2_7_chapter_vii_tension__r2p_reading, 0, 25).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(arti_tr_t0, article_2_7_chapter_vii_tension__r2p_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(arti_tr_t5, article_2_7_chapter_vii_tension__r2p_reading, theater_ratio, 5, 0.2).
narrative_ontology:measurement(arti_tr_t10, article_2_7_chapter_vii_tension__r2p_reading, theater_ratio, 10, 0.28).
narrative_ontology:measurement(arti_tr_t15, article_2_7_chapter_vii_tension__r2p_reading, theater_ratio, 15, 0.4).
narrative_ontology:measurement(arti_tr_t20, article_2_7_chapter_vii_tension__r2p_reading, theater_ratio, 20, 0.46).
narrative_ontology:measurement(arti_tr_t25, article_2_7_chapter_vii_tension__r2p_reading, theater_ratio, 25, 0.5).

% Extraction over time
narrative_ontology:measurement(arti_be_t0, article_2_7_chapter_vii_tension__r2p_reading, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(arti_be_t5, article_2_7_chapter_vii_tension__r2p_reading, base_extractiveness, 5, 0.45).
narrative_ontology:measurement(arti_be_t10, article_2_7_chapter_vii_tension__r2p_reading, base_extractiveness, 10, 0.52).
narrative_ontology:measurement(arti_be_t15, article_2_7_chapter_vii_tension__r2p_reading, base_extractiveness, 15, 0.6).
narrative_ontology:measurement(arti_be_t20, article_2_7_chapter_vii_tension__r2p_reading, base_extractiveness, 20, 0.62).
narrative_ontology:measurement(arti_be_t25, article_2_7_chapter_vii_tension__r2p_reading, base_extractiveness, 25, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(arti_su_t0, article_2_7_chapter_vii_tension__r2p_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(arti_su_t5, article_2_7_chapter_vii_tension__r2p_reading, suppression_requirement, 5, 0.42).
narrative_ontology:measurement(arti_su_t10, article_2_7_chapter_vii_tension__r2p_reading, suppression_requirement, 10, 0.5).
narrative_ontology:measurement(arti_su_t15, article_2_7_chapter_vii_tension__r2p_reading, suppression_requirement, 15, 0.68).
narrative_ontology:measurement(arti_su_t20, article_2_7_chapter_vii_tension__r2p_reading, suppression_requirement, 20, 0.64).
narrative_ontology:measurement(arti_su_t25, article_2_7_chapter_vii_tension__r2p_reading, suppression_requirement, 25, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(article_2_7_chapter_vii_tension__r2p_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(article_2_7_chapter_vii_tension__r2p_reading, article_2_7_chapter_vii_tension__sovereignty_first_reading).

% DUAL FORMULATION NOTE:
% Constraint family: article_2_7_chapter_vii_tension decomposes into two readings because the same Charter text yields different epsilon values under different assessments of the domestic-jurisdiction boundary. This story (r2p_reading) measures extraction against the protected population and the sovereignty shield; the sibling (sovereignty_first_reading) measures it against the sovereign state's prerogative. Each reading is cited as evidence for the other's failure modes, so the influence edge runs both ways in the family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

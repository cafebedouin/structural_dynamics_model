% ============================================================================
% CONSTRAINT STORY: herem_command_dt7__contextual_supersession_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_herem_command_dt7__contextual_supersession_reading, []).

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
 *   constraint_id: herem_command_dt7__contextual_supersession_reading
 *   human_readable: Deuteronomic Herem as Historically Bounded and Morally Superseded
 *   domain: religious/biblical_hermeneutics
 *
 * SUMMARY:
 *   Deuteronomy 7:1-6 commands Israel to devote the Canaanite nations to
 *   destruction (herem) and forbids intermarriage or covenant with them;
 *   Deuteronomy 20:16-18 repeats the command for the towns within the land, 1
 *   Samuel 15 narrates its execution, and Joshua distributes its outcome.
 *   This story instantiates the contextual_supersession_reading of the
 *   contested kernel herem_command_dt7: the directive was addressed to a
 *   specific settlement-period situation and is morally superseded by the
 *   tradition's own prophetic universalism (Isaiah 19:24-25, Jonah, Ruth's
 *   Moabite ancestress) and by Christian covenant theology. Under this
 *   reading the arrangement that remains is a scaffold whose transition is
 *   complete: intermarriage extraction is removed or relocated to consent and
 *   belief rather than ethnicity, the victim set is narrow (those coerced by
 *   residual fundamentalist enforcement), and the violence is delegitimated.
 *   The story is one reading only; sibling readings instantiate structurally
 *   different constraints (see network.dual_formulation_note and the
 *   kernel_reading_underdetermination omega).
 *
 * KEY AGENTS:
 *   - canonical_tradition_authorities: agenda setter (institutional/constrained) - administer the text and its interpretation
 *   - residual_enforcement_congregations: agenda setter and secondary beneficiary (organized/constrained) - keep the literal mandate operative in a pocket
 *   - coerced_community_members: primary target (powerless/trapped) - bear the residual costs
 *   - mixed_heritage_partners: target (moderate/constrained) - pay in estrangement and refused sacraments
 *   - mainstream_covenant_communities: beneficiary (organized/mobile) - keep canon and identity with little enforcement cost
 *   - critical_biblical_scholars: analytical observer (analytical/analytical) - reconstruct history and reception
 *   - ancient_ban_targets: excluded seat (powerless/trapped) - the historical object of the ban, with no present voice
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(herem_command_dt7__contextual_supersession_reading, 0.36).
domain_priors:suppression_score(herem_command_dt7__contextual_supersession_reading, 0.48).
domain_priors:theater_ratio(herem_command_dt7__contextual_supersession_reading, 0.6).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(herem_command_dt7__contextual_supersession_reading, extractiveness, 0.36).
narrative_ontology:constraint_metric(herem_command_dt7__contextual_supersession_reading, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(herem_command_dt7__contextual_supersession_reading, theater_ratio, 0.6).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(herem_command_dt7__contextual_supersession_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(herem_command_dt7__contextual_supersession_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(herem_command_dt7__contextual_supersession_reading, scaffold).
narrative_ontology:human_readable(herem_command_dt7__contextual_supersession_reading, "Deuteronomic Herem as Historically Bounded and Morally Superseded").
narrative_ontology:topic_domain(herem_command_dt7__contextual_supersession_reading, "religious/biblical_hermeneutics").

domain_priors:requires_active_enforcement(herem_command_dt7__contextual_supersession_reading).
narrative_ontology:has_sunset_clause(herem_command_dt7__contextual_supersession_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(herem_command_dt7__contextual_supersession_reading, '2f621435-fafb-46ef-9248-e2f561be5d2f').
narrative_ontology:cs_kernel_codification('2f621435-fafb-46ef-9248-e2f561be5d2f', fixed_text).
narrative_ontology:cs_authority_grounding('2f621435-fafb-46ef-9248-e2f561be5d2f', lineage).
narrative_ontology:cs_interpretation_layer_present('2f621435-fafb-46ef-9248-e2f561be5d2f').
narrative_ontology:cs_reading_relation('2f621435-fafb-46ef-9248-e2f561be5d2f', herem_command_dt7__durable_separation_reading, forecloses).
narrative_ontology:cs_reading_relation('2f621435-fafb-46ef-9248-e2f561be5d2f', herem_command_dt7__allegorical_displacement_reading, coexists_with).
narrative_ontology:cs_axiom('2f621435-fafb-46ef-9248-e2f561be5d2f', foundational, historically_bounded_command_authority).
narrative_ontology:cs_axiom_status(historically_bounded_command_authority, holdable).
narrative_ontology:cs_axiom_grounding('2f621435-fafb-46ef-9248-e2f561be5d2f', historically_bounded_command_authority, theological).
narrative_ontology:cs_axiom('2f621435-fafb-46ef-9248-e2f561be5d2f', foundational, prophetic_ethics_override_conquest_mandate).
narrative_ontology:cs_axiom_status(prophetic_ethics_override_conquest_mandate, holdable).
narrative_ontology:cs_axiom_grounding('2f621435-fafb-46ef-9248-e2f561be5d2f', prophetic_ethics_override_conquest_mandate, deontological).
narrative_ontology:cs_axiom('2f621435-fafb-46ef-9248-e2f561be5d2f', secondary, intermarriage_relocated_to_consent_and_belief).
narrative_ontology:cs_axiom_status(intermarriage_relocated_to_consent_and_belief, holdable).
narrative_ontology:cs_axiom_grounding('2f621435-fafb-46ef-9248-e2f561be5d2f', intermarriage_relocated_to_consent_and_belief, conventional).
narrative_ontology:cs_reference_frame('2f621435-fafb-46ef-9248-e2f561be5d2f', prophetic_universalism_trajectory).
narrative_ontology:cs_drift_state('2f621435-fafb-46ef-9248-e2f561be5d2f', post_holocaust_critical_era, gap(axiom_overriding, substantial, true)).
narrative_ontology:cs_created_at('2f621435-fafb-46ef-9248-e2f561be5d2f', '').
narrative_ontology:cs_kernel_id(herem_command_dt7__contextual_supersession_reading, herem_command_dt7).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(herem_command_dt7__contextual_supersession_reading, mainstream_covenant_communities).
narrative_ontology:constraint_beneficiary(herem_command_dt7__contextual_supersession_reading, residual_enforcement_congregations).
narrative_ontology:constraint_victim(herem_command_dt7__contextual_supersession_reading, coerced_community_members).
narrative_ontology:constraint_victim(herem_command_dt7__contextual_supersession_reading, mixed_heritage_partners).
narrative_ontology:constraint_vindicates(herem_command_dt7__contextual_supersession_reading, prophetic_ethical_universalism).
narrative_ontology:constraint_vindicates(herem_command_dt7__contextual_supersession_reading, moral_supersession_of_conquest_mandates).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Denominational assemblies, rabbinic courts, and seminaries that hold the canonical text and the authority to interpret it. Under this reading they have already relocated the herem's demand into historical context and moral repudiation while keeping the text's authority intact. They administer liturgy, marriage rules, and doctrine. Exit would mean leaving the institution that gives their office meaning; they can reinterpret the canon, but cannot disavow it without dissolving their own mandate.
narrative_ontology:constraint_stakeholder(herem_command_dt7__contextual_supersession_reading, canonical_tradition_authorities, agenda_setter,
    institutional, generational, constrained, global).

% Congregations and local courts that still read the herem material literally or semi-literally: they set marriage rules, discipline members, and in some places teach that designated enemies warrant no moral restraint. Compliance, deference, and boundary-maintained membership flow to them. Their members' entire social world sits inside the community, so leaving would cost family, status, and in some cases safety.
narrative_ontology:constraint_stakeholder(herem_command_dt7__contextual_supersession_reading, residual_enforcement_congregations, agenda_setter,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(herem_command_dt7__contextual_supersession_reading, residual_enforcement_congregations, beneficiary).

% People raised inside enforcing communities: women under arranged or pressured marriages, gay and dissenting members, children of mixed marriages. Shunning, loss of family, and in some settings beatings or threats of honor violence fall on them. Exit means losing family and salvation-status at once; internal dissent is disciplined, so from the inside the arrangement looks inescapable.
narrative_ontology:constraint_stakeholder(herem_command_dt7__contextual_supersession_reading, coerced_community_members, payer,
    powerless, biographical, trapped, local).

% Couples whose marriage is condemned under residual endogamy teaching: Jewish-Christian, Muslim-Christian, and similar pairs. Those with means can relocate and live outside the community, but they pay in estrangement, refused weddings and funerals, and disputes over children's religious status. Their options are real and costly rather than closed.
narrative_ontology:constraint_stakeholder(herem_command_dt7__contextual_supersession_reading, mixed_heritage_partners, payer,
    moderate, biographical, constrained, local).

% Laity and clergy in traditions that have formally superseded the mandate. They keep a coherent moral identity, a canon, and continuity with ancestors while distancing themselves from the text's violence. They can move among denominations or to secular life with little loss, and they carry almost none of the residual coercion. The canon's benefits flow to them without enforcement.
narrative_ontology:constraint_stakeholder(herem_command_dt7__contextual_supersession_reading, mainstream_covenant_communities, beneficiary,
    organized, generational, mobile, global).

% Historians, archaeologists, and comparative religion scholars who reconstruct the herem's composition history and reception. They see the narrative's ideological function, the tradition's transformations, and the gap between text and use. They can describe and publish but do not administer anything.
narrative_ontology:constraint_stakeholder(herem_command_dt7__contextual_supersession_reading, critical_biblical_scholars, observer,
    analytical, generational, analytical, global).

% The Canaanite populations named in the herem narratives. Whether or not the conquest occurred as narrated, they are the ones on whom the text's moral weight falls, and they hold no seat in any later conversation about its meaning: interpretation is conducted entirely by the traditions that inherited the text. This reading treats their destruction as the moral fact that drives supersession.
narrative_ontology:constraint_stakeholder(herem_command_dt7__contextual_supersession_reading, ancient_ban_targets, excluded,
    powerless, generational, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(herem_command_dt7__contextual_supersession_reading, residual_enforcement_congregations).
narrative_ontology:fixing_cost_class(herem_command_dt7__contextual_supersession_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a trans-generational covenant community with a shared canon, calendar, legal tradition, and charitable network across diaspora conditions: it solves the problem of how a dispersed people keeps a common identity, ethical vocabulary, and dispute-resolution framework without a territorial state. The herem material historically served the boundary-formation side of that coordination during a settlement period; in the present the same canon coordinates moral identity and communal continuity.
% TRANSFER_FUNCTION: Moves deference, legitimacy, and moral authority from lay members to interpretive institutions, and in the residual-enforcement pocket moves social standing, marriage options, and in some settings safety from coerced members to their communities. Historically the herem directive also moved land, labor, and life from the conquered populations to the settler community.
% ABSENT_VOICES: The populations named as herem targets have no seat in the interpretation: they are dead, dispersed, or assimilated with no corporate voice. Women in strictly enforcing communities are generally excluded from the bodies that decide the mandate's scope. Lay dissenters who reject herem-derived teaching typically leave or are silenced before reaching the table. Each would contest the arrangement's self-presentation if seated.
% DISAPPEARANCE_RATIONALE: Enforcers hold that the community's moral order depends on the mandate's continuing authority, so its removal would rearrange their world; supersessionists hold that the operative function is already gone in mainstream communities, so little would rearrange there. The asymmetry is real: residual-enforcement communities would reorganize their boundary markers and the coerced would be released, while mainstream denominations would adjust liturgy and commentary with little structural change. Hence contested rather than either pole.
% FOUNDING_PROBLEM: How a small, newly settled covenant people should resist absorption into surrounding cultures at a moment when intermarriage meant the end of the community as then constituted.
% FOUNDING_PROBLEM_CORROBORATION: Attested as dead by the tradition's own prophetic and wisdom corpus (Ruth's Moabite ancestress, Jonah, Isaiah 19:24-25), by critical scholarship on Deuteronomy's composition history (the herem laws are widely dated to the late monarchic or exilic period, after the settlement they narrate), and by archaeology, which finds no wholesale destruction layer matching the conquest account. Enforcing congregations contest the status, attesting the identity-preservation problem as permanently live; no corroboration for the live status comes from outside the benefiting parties.
narrative_ontology:disappearance_verdict(herem_command_dt7__contextual_supersession_reading, contested).
narrative_ontology:founding_problem_status(herem_command_dt7__contextual_supersession_reading, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(herem_command_dt7__contextual_supersession_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(herem_command_dt7__contextual_supersession_reading, 'none', 1).
narrative_ontology:epsilon_provenance(herem_command_dt7__contextual_supersession_reading, 0.36, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(herem_command_dt7__contextual_supersession_reading_tests).
:- end_tests(herem_command_dt7__contextual_supersession_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored low (0.36) because under this reading the operative constraint no longer governs most participants' marriages, beliefs, or safety: the coercive machinery is confined to a residual pocket. It is not zero because that pocket is real and the canonical text still supplies warrant to it. Suppression (0.48) is the coercion the arrangement still requires: ecclesial discipline, family pressure, and in some jurisdictions legal or honor-based violence. Theater (0.60) is high because canon-wide activity is mostly performative maintenance: liturgy, commentary, and boundary rhetoric cited after the operative function has moved to other texts and institutions. Accessibility collapse is low (0.35): alternatives (other traditions, secular life, internal reform, prophetic counter-readings inside the canon itself) remain widely available, which is precisely what makes the supersession claim plausible. Resistance (0.50) is split between resistance TO the constraint (critical scholarship, post-Holocaust theology, queer and feminist critique, ex-fundamentalist movements) and resistance FROM enforcers to supersession. The temporal series runs on one shared grid (0 is roughly 1200 BCE, 3200 roughly 2000 CE): extractiveness and suppression requirement decline from the conquest-and-monarchy peak, with a coercion bump at imperial establishment (1800, roughly 600 CE) where state power replaced community warfare, and theater rises monotonically as the operative function atrophies into performance. The series is monotone with one suppression bump, not cyclical.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seats the arrangement reads as a moral tradition carrying a difficult canon responsibly: they administer texts, care for communities, and have already done the interpretive work of supersession. From the payer seats the same structure reads as an identity system whose boundary costs are paid by people inside it: the coerced member cannot appeal to the very prophetic universalism the mainstream says has won, because local enforcement does not recognize that appeal. The beneficiary seat in mainstream communities experiences neither the coercion nor the text's violence as live: for them the constraint is a memory. The engine computes this divergence from power and exit: trapped payers near full-target directionality, mobile beneficiaries near the beneficiary end.
 *
 * DIRECTIONALITY LOGIC:
 *   Mainstream covenant communities are beneficiaries with easy exit: the canon gives them identity and continuity at almost no enforcement cost, so d sits near the beneficiary end. Residual enforcement congregations collect compliance and deference and administer the rules, so they too sit on the beneficiary side despite bearing maintenance costs. Coerced community members are the pure target case: powerless, trapped, identity-fused with the community that extracts from them, so d approaches 1. Mixed-heritage partners are targets with real but costly exit (they can leave the community if they accept estrangement), so d is high but modulated downward from trapped. Critical scholars are an analytical seat, neither collecting nor paying. The ancient ban targets are seated as excluded rather than as directionality payers: their costs are historical and they have no present structural relation to the constraint, so the story documents them instead of scoring them.
 *
 * MANDATROPHY ANALYSIS:
 *   The R5 interview keeps the classification honest in both directions. Read only from the tradition's self-description ('we love the stranger'), residual enforcement would be invisible and the constraint would look like a cooperative arrangement. Read only from the conquest text, the tradition's genuine coordination and its own internal supersession would be invisible and it would look like pure extraction. The reading's structure is that the founding problem (settlement-era identity under absorption pressure) is dead while the disappearance verdict is contested: enforcers hold that the world would rearrange if the mandate vanished, supersessionists hold that the mainstream world would barely notice because the operative function is already elsewhere. Status dead with a contested verdict does not trigger the capture signature; had the verdict been world_rearranges with a dead founding problem, that mismatch would be the zombie/capture flag. On the receipt surface, the residual gains land on residual_enforcement_congregations (they collect the compliance), and fixing the residue is prohibitive for whoever could fix it: the enforcers' identity is fused with the mandate, and the authorities' cost in schism exceeds the benefit they would realize, even though the mainstream fix was historically cheap once undertaken.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'Which reading of kernel herem_command_dt7 best fits the text''s continuing normative force: contextual supersession, durable separation, or allegorical displacement?',
    'Compare each reading''s structural predictions against reception history: which reading has actually governed community practice across the tradition''s lifespan, and which best explains the text''s own internal trajectory (prophetic critique, universalist strands)?',
    'Reading choice governs extractiveness. Durable separation would raise present extractiveness and widen the victim set to categorically excluded outsiders; allegorical displacement would shrink the ethnic victim set to near zero while redirecting extraction inward onto internal ''enemies''. This story''s scaffold claim and low present extractiveness hold only under the supersession reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Kernel-reading under-determination: sibling readings instantiate structurally different constraints.').

omega_variable(
    intermarriage_removed_or_relocated,
    'Has the intermarriage constraint actually been removed, or has it been relocated to consent-and-belief criteria that still exclude?',
    'Track marriage norms in supersessionist communities: if conversion requirements, doctrinal assent tests, and clergy refusal rates exclude the same populations at the same rates as the ethnic rule did, the constraint was relocated rather than removed.',
    'If relocated, present extractiveness should rise toward the middle range and the victim set widens; if genuinely removed, the low value is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(intermarriage_removed_or_relocated, empirical, 'Whether supersession removed the endogamy costs or relocated them.').

omega_variable(
    supersessionist_structure_critique,
    'Does the supersession reading itself reproduce a supersessionist theological structure that displaces living Jewish interpretation, so that some declared beneficiaries are actually paying?',
    'Post-Holocaust and Jewish-Christian dialogue critique: assess whether the reading''s narrative (''particularist violence superseded by universal ethics'') assigns the violent role to the superseded other and the ethical role to the inheriting community.',
    'If the critique holds, the mainstream beneficiary seat''s directionality should be overridden upward (partly captured by a self-serving structure) and the beneficiary structure of the story changes.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(supersessionist_structure_critique, conceptual, 'Whether ethical supersession carries an unacknowledged supersessionist cost.').

omega_variable(
    historical_boundedness_vs_permanence,
    'Is the herem''s authority genuinely bounded by its historical setting, or does the text''s canonical form carry a claim to permanence that the supersession reading understates?',
    'Reception-history analysis: how have communities handled commands whose circumstances ended (cities of refuge, monarchy laws)? Compare with the herem''s treatment in liturgy and legal codes.',
    'If permanence is better supported, residual enforcement is normative rather than residue and extractiveness rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(historical_boundedness_vs_permanence, conceptual, 'Whether boundedness is a feature of the command or a modern projection.').

omega_variable(
    victim_set_scope,
    'Is the victim set really narrow, or does continued canonicity of the herem material harm wider populations through the legitimation of political violence (Amalek rhetoric, land claims, war blessings)?',
    'Document cases where herem-adjacent rhetoric is invoked to legitimate contemporary violence and estimate the affected populations.',
    'If broad, extractiveness and the victim set both rise substantially and the scaffold claim weakens toward a hybrid or extractive classification.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_set_scope, empirical, 'Whether the costs are confined to residual-enforcement targets.').

omega_variable(
    narrative_historicity,
    'Was the herem executed at the narrated scale, and how much does the answer change the reading''s moral structure?',
    'Archaeological survey of Late Bronze-Iron I destruction layers and critical literary analysis of the Deuteronomistic history''s composition.',
    'If the conquest was largely ideological retrospection, the historical victim magnitude falls but the text''s continuing ideological function (and its present costs) is unaffected; if executed as narrated, the historical peak is confirmed and the supersession argument gains moral force.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(narrative_historicity, empirical, 'The historicity question behind the historical extractiveness peak.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(herem_command_dt7__contextual_supersession_reading, 0, 3200).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(here_tr_t0, herem_command_dt7__contextual_supersession_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(here_tr_t600, herem_command_dt7__contextual_supersession_reading, theater_ratio, 600, 0.22).
narrative_ontology:measurement(here_tr_t1200, herem_command_dt7__contextual_supersession_reading, theater_ratio, 1200, 0.34).
narrative_ontology:measurement(here_tr_t1800, herem_command_dt7__contextual_supersession_reading, theater_ratio, 1800, 0.46).
narrative_ontology:measurement(here_tr_t2400, herem_command_dt7__contextual_supersession_reading, theater_ratio, 2400, 0.54).
narrative_ontology:measurement(here_tr_t3200, herem_command_dt7__contextual_supersession_reading, theater_ratio, 3200, 0.6).

% Extraction over time
narrative_ontology:measurement(here_be_t0, herem_command_dt7__contextual_supersession_reading, base_extractiveness, 0, 0.9).
narrative_ontology:measurement(here_be_t600, herem_command_dt7__contextual_supersession_reading, base_extractiveness, 600, 0.74).
narrative_ontology:measurement(here_be_t1200, herem_command_dt7__contextual_supersession_reading, base_extractiveness, 1200, 0.62).
narrative_ontology:measurement(here_be_t1800, herem_command_dt7__contextual_supersession_reading, base_extractiveness, 1800, 0.56).
narrative_ontology:measurement(here_be_t2400, herem_command_dt7__contextual_supersession_reading, base_extractiveness, 2400, 0.48).
narrative_ontology:measurement(here_be_t3200, herem_command_dt7__contextual_supersession_reading, base_extractiveness, 3200, 0.36).

% Suppression requirement over time
narrative_ontology:measurement(here_su_t0, herem_command_dt7__contextual_supersession_reading, suppression_requirement, 0, 0.95).
narrative_ontology:measurement(here_su_t600, herem_command_dt7__contextual_supersession_reading, suppression_requirement, 600, 0.8).
narrative_ontology:measurement(here_su_t1200, herem_command_dt7__contextual_supersession_reading, suppression_requirement, 1200, 0.72).
narrative_ontology:measurement(here_su_t1800, herem_command_dt7__contextual_supersession_reading, suppression_requirement, 1800, 0.76).
narrative_ontology:measurement(here_su_t2400, herem_command_dt7__contextual_supersession_reading, suppression_requirement, 2400, 0.7).
narrative_ontology:measurement(here_su_t3200, herem_command_dt7__contextual_supersession_reading, suppression_requirement, 3200, 0.48).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(herem_command_dt7__contextual_supersession_reading, identity_coordination).
narrative_ontology:affects_constraint(herem_command_dt7__contextual_supersession_reading, herem_command_dt7__durable_separation_reading).
narrative_ontology:affects_constraint(herem_command_dt7__contextual_supersession_reading, herem_command_dt7__allegorical_displacement_reading).

% DUAL FORMULATION NOTE:
% Constraint family herem_command_dt7 decomposes one contested kernel into three readings: durable_separation_reading (timeless bounded-membership mandate: high present extractiveness, wide victim set of categorically excluded outsiders, boundary-maintaining institutions as beneficiaries), contextual_supersession_reading (this story: historically bounded and superseded, low present extractiveness, narrow victim set, scaffold claim), and allegorical_displacement_reading (typological nations: near-zero ethnic victim set, costs redirected inward onto internal 'enemies'). They differ in extractiveness because they differ in what the standing arrangement IS under each reading's own lights; each is internally invariant. Edges are declared across the family so contamination analysis can propagate between readings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

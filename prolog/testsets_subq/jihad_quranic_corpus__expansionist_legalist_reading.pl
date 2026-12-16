% ============================================================================
% CONSTRAINT STORY: jihad_quranic_corpus__expansionist_legalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jihad_quranic_corpus__expansionist_legalist_reading, []).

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
 *   constraint_id: jihad_quranic_corpus__expansionist_legalist_reading
 *   human_readable: Classical Legalist Doctrine of Expansionary Jihad under Imam Authority
 *   domain: religious/legal/political
 *
 * SUMMARY:
 *   The classical legal doctrine that armed struggle to extend the domain of
 *   Islamic governance is a collective obligation of the Muslim polity,
 *   discharged under the authority of the imam after an invitation to the
 *   targeted people, and bounded by rules of proportionality and
 *   non-combatant treatment. Elaborated by the juristic schools and
 *   administered by caliphal and sultanic states, it supplied the legal form
 *   for conquest, tribute, and the government of subject communities, and it
 *   persists as a normative claim after the caliphate's abolition. This story
 *   measures the standing arrangement as implemented, assessed by this
 *   reading's own lights: its extractiveness records what the arrangement
 *   takes from those it governs, not what critics would prefer in its place.
 *   It is one reading of a shared corpus; the reading-level context is
 *   recorded in kernel_context and in the omega on kernel location.
 *
 * KEY AGENTS:
 *   - caliphal_imamate: agenda setter (institutional/constrained) - declares and commands campaigns, collects tribute and legitimacy
 *   - military_commanders: beneficiary (powerful/mobile) - lead campaigns, receive land, spoils, and office
 *   - court_jurists: agenda setter and beneficiary (organized/constrained) - specify the conditions and adjudicate disputes
 *   - dhimmi_communities: payer (powerless/constrained) - pay the poll tax and bear legal subordination
 *   - captive_and_displaced_populations: payer (powerless/trapped) - distributed or enslaved, no standing to refuse
 *   - ordinary_muslim_subjects: payer and beneficiary (powerless/constrained) - liable for service, share merit and spoils
 *   - non_muslim_polities_targeted: excluded (powerful/constrained) - receive the invitation, no standing in its terms
 *   - comparative_legal_historian: observer (analytical/analytical) - reconstructs the doctrine from records
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jihad_quranic_corpus__expansionist_legalist_reading, 0.66).
domain_priors:suppression_score(jihad_quranic_corpus__expansionist_legalist_reading, 0.78).
domain_priors:theater_ratio(jihad_quranic_corpus__expansionist_legalist_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jihad_quranic_corpus__expansionist_legalist_reading, extractiveness, 0.66).
narrative_ontology:constraint_metric(jihad_quranic_corpus__expansionist_legalist_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(jihad_quranic_corpus__expansionist_legalist_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jihad_quranic_corpus__expansionist_legalist_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(jihad_quranic_corpus__expansionist_legalist_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jihad_quranic_corpus__expansionist_legalist_reading, tangled_rope).
narrative_ontology:human_readable(jihad_quranic_corpus__expansionist_legalist_reading, "Classical Legalist Doctrine of Expansionary Jihad under Imam Authority").
narrative_ontology:topic_domain(jihad_quranic_corpus__expansionist_legalist_reading, "religious/legal/political").

domain_priors:requires_active_enforcement(jihad_quranic_corpus__expansionist_legalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jihad_quranic_corpus__expansionist_legalist_reading, '107dae76-eb7a-4ee3-aba2-b7afbf573d2b').
narrative_ontology:cs_kernel_codification('107dae76-eb7a-4ee3-aba2-b7afbf573d2b', fixed_text).
narrative_ontology:cs_authority_grounding('107dae76-eb7a-4ee3-aba2-b7afbf573d2b', lineage).
narrative_ontology:cs_interpretation_layer_present('107dae76-eb7a-4ee3-aba2-b7afbf573d2b').
narrative_ontology:cs_reading_relation('107dae76-eb7a-4ee3-aba2-b7afbf573d2b', jihad_quranic_corpus__defensive_spiritual_reading, coexists_with).
narrative_ontology:cs_reading_relation('107dae76-eb7a-4ee3-aba2-b7afbf573d2b', jihad_quranic_corpus__revolutionary_vanguard_reading, forecloses).
narrative_ontology:cs_axiom('107dae76-eb7a-4ee3-aba2-b7afbf573d2b', foundational, imam_authority_monopolizes_jihad_declaration).
narrative_ontology:cs_axiom_status(imam_authority_monopolizes_jihad_declaration, holdable).
narrative_ontology:cs_axiom_grounding('107dae76-eb7a-4ee3-aba2-b7afbf573d2b', imam_authority_monopolizes_jihad_declaration, conventional).
narrative_ontology:cs_axiom('107dae76-eb7a-4ee3-aba2-b7afbf573d2b', foundational, offensive_campaign_permitted_to_establish_islamic_governance).
narrative_ontology:cs_axiom_status(offensive_campaign_permitted_to_establish_islamic_governance, holdable).
narrative_ontology:cs_axiom_grounding('107dae76-eb7a-4ee3-aba2-b7afbf573d2b', offensive_campaign_permitted_to_establish_islamic_governance, theological).
narrative_ontology:cs_axiom('107dae76-eb7a-4ee3-aba2-b7afbf573d2b', secondary, invitation_procedure_precedes_combat).
narrative_ontology:cs_axiom_status(invitation_procedure_precedes_combat, holdable).
narrative_ontology:cs_axiom_grounding('107dae76-eb7a-4ee3-aba2-b7afbf573d2b', invitation_procedure_precedes_combat, conventional).
narrative_ontology:cs_reference_frame('107dae76-eb7a-4ee3-aba2-b7afbf573d2b', unified_caliphal_jihad_authority).
narrative_ontology:cs_drift_state('107dae76-eb7a-4ee3-aba2-b7afbf573d2b', post_caliphate_contemporary, gap(authority_erosion, severe, true)).
narrative_ontology:cs_created_at('107dae76-eb7a-4ee3-aba2-b7afbf573d2b', '').
narrative_ontology:cs_kernel_id(jihad_quranic_corpus__expansionist_legalist_reading, jihad_quranic_corpus).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jihad_quranic_corpus__expansionist_legalist_reading, caliphal_imamate).
narrative_ontology:constraint_beneficiary(jihad_quranic_corpus__expansionist_legalist_reading, military_commanders).
narrative_ontology:constraint_beneficiary(jihad_quranic_corpus__expansionist_legalist_reading, court_jurists).
narrative_ontology:constraint_victim(jihad_quranic_corpus__expansionist_legalist_reading, dhimmi_communities).
narrative_ontology:constraint_victim(jihad_quranic_corpus__expansionist_legalist_reading, captive_and_displaced_populations).
narrative_ontology:constraint_victim(jihad_quranic_corpus__expansionist_legalist_reading, ordinary_muslim_subjects).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(jihad_quranic_corpus__expansionist_legalist_reading, ordinary_muslim_subjects).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the office that declares and commands campaigns and governs conquered territory. Legitimacy, tribute, land, and a share of spoils flow to the office; in return it is bound by the doctrine's conditions (invitation, proportionality, consultation with jurists) and loses standing if it fails to wage the obligation. Its exit is to abdicate the office, which surrenders the claims that constitute it.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__expansionist_legalist_reading, caliphal_imamate, agenda_setter,
    institutional, generational, constrained, continental).

% Amirs and field commanders who lead campaigns and receive land grants, spoils, and provincial posts. They can move between rulers and theaters, and the doctrine gives their violence a legal form they could not claim alone. Their gains are direct and personal; the risks and costs fall on the soldiers and the conquered.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__expansionist_legalist_reading, military_commanders, beneficiary,
    powerful, biographical, mobile, regional).

% Scholars of the court schools who specify who may declare, against whom, under what conditions, and who adjudicate disputes over spoils, treaties, and tribute. Their standing depends on the tradition's coherence and the ruler's patronage; dissent is possible within rival schools, but a jurist who denies the obligation loses position.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__expansionist_legalist_reading, court_jurists, agenda_setter,
    organized, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(jihad_quranic_corpus__expansionist_legalist_reading, court_jurists, beneficiary).

% Non-Muslim communities that accepted submission and the poll tax instead of war or conversion. They keep their religion and communal leadership under a contract that marks them as subordinate: a tax, restrictions on public display, and terms that can be tightened. Conversion, emigration, or resistance are the exits, each costly.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__expansionist_legalist_reading, dhimmi_communities, payer,
    powerless, biographical, constrained, local).

% Captives taken in war and families displaced from conquered land, distributed, sold, ransomed, or enslaved, with manumission possible. The law regulates their status but gives them no standing to refuse it; their exit depends entirely on their holders.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__expansionist_legalist_reading, captive_and_displaced_populations, payer,
    powerless, biographical, trapped, local).

% Common Muslims liable for service, war taxes, and casualties, who share the merit and spoils the doctrine distributes. They gain standing as members of the conquering community but pay in labor, taxes, and lives; refusal is a legal offense and emigration is costly.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__expansionist_legalist_reading, ordinary_muslim_subjects, payer,
    powerless, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(jihad_quranic_corpus__expansionist_legalist_reading, ordinary_muslim_subjects, beneficiary).

% Rival rulers and their states who receive the formal invitation to accept Islam, pay tribute, or face war. They are the doctrine's addressee but not a participant in defining its terms; their political categories have no standing in the juristic framework.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__expansionist_legalist_reading, non_muslim_polities_targeted, excluded,
    powerful, generational, constrained, regional).

% An academic seat reconstructing the doctrine from chronicles, legal texts, and tax records. It neither collects nor pays; its claims are testable against documents but carry no authority inside the tradition.
narrative_ontology:constraint_stakeholder(jihad_quranic_corpus__expansionist_legalist_reading, comparative_legal_historian, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jihad_quranic_corpus__expansionist_legalist_reading, caliphal_imamate).
narrative_ontology:fixing_cost_class(jihad_quranic_corpus__expansionist_legalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Creates a single authorized chain of command for armed collective action and a legal framework that decides who may fight, whom they may fight, what may be done to persons and property, how treaties and tribute are administered, and how conquered territory is governed. It also coordinates the community's identity by assigning a common authority and a common jurisdiction.
% TRANSFER_FUNCTION: Moves sovereignty over conquered territory, tax revenue (poll tax, land tax, spoils), military labor, and religious authority: from conquered populations and ordinary Muslim subjects toward the caliphal court, the military elite, and the juristic establishment; legitimacy flows back from the doctrine to those who administer it.
% ABSENT_VOICES: The conquered peoples' own jurists and rulers are addressed only through the invitation and have no standing in the deliberation that sets its terms; quietist, Sufi, and defensive-reading scholars who disputed the obligation were marginalized from the court schools; women, children, and captives of the conquered lands bear the consequences without a seat.
% DISAPPEARANCE_RATIONALE: If the doctrine and its institutions vanished overnight, the tribute systems, military commands, and juristic authorities built around them would reorganize: subject communities would renegotiate their status, soldiers and scholars would lose the roles the framework defines, and successor states would have to ground their legitimacy elsewhere. A substantial governance apparatus is organized around the obligation, so the world would not be unchanged.
% FOUNDING_PROBLEM: How to authorize, unify, and limit armed collective action in a community making universal claims, in a world of rival empires: how to bind fighters to one command, distinguish lawful war from raiding and private vengeance, regulate the treatment of the defeated, and administer conquests once taken.
% FOUNDING_PROBLEM_CORROBORATION: The benefiting institutions attest the problem is still live wherever Muslim governance is absent. Historians of the conquests, non-Muslim subject communities' own records, and jurists of the quietist and reformist traditions attest from outside the benefiting set that the problem the doctrine originally solved (defense of the early polity, unification of command) has been transformed, and that what remains is a legal apparatus whose execution is claimed rather than discharged.
narrative_ontology:disappearance_verdict(jihad_quranic_corpus__expansionist_legalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(jihad_quranic_corpus__expansionist_legalist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jihad_quranic_corpus__expansionist_legalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jihad_quranic_corpus__expansionist_legalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jihad_quranic_corpus__expansionist_legalist_reading, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jihad_quranic_corpus__expansionist_legalist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(jihad_quranic_corpus__expansionist_legalist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(jihad_quranic_corpus__expansionist_legalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored high (0.66) because the arrangement moves sovereignty, tribute, land, and labor from subject populations and ordinary soldiers to the ruling institutions, and the transfer is not proportionate to any service rendered to those who pay it. Suppression is higher (0.78) because persistence rests on coercive capacity: the poll tax and status restrictions, apostasy rules, military discipline, and the absence of any exit except conversion, flight, or revolt. Theater is moderate (0.45) and rises across the interval: the legal ceremony (invitation, proportionality, consultation) does real work in some periods, but an increasing share of activity is the maintenance of a claim without the institutional capacity to discharge it, especially after the caliphate's abolition. Accessibility collapse is moderate (0.55): subject peoples had real alternatives (conversion, dhimma, migration, resistance) and dissenting readings existed within the tradition, so alternatives are not nearly closed. Resistance is substantial (0.60): conquered populations revolted, subject communities contested terms, and rival readings disputed the doctrine. The three tracked metrics share one time grid so every value is asserted at every examined point. Fixing cost is authored prohibitive because the imamate's legitimacy and revenue are constituted by the arrangement: abandoning the obligation would surrender the office's claims and the jurists' authority with it, while the benefit of fixing is diffuse and long-term.
 *
 * PERSPECTIVAL GAP:
 *   From the imam's seat the arrangement is the discharge of a collective obligation and the ordinary government of a plural society: tribute funds protection, courts, and defense, and the conquered are admitted to a legal status rather than annihilated. From the dhimmi or captive seat the same arrangement is a standing threat: terms can be tightened, status is marked, and exit requires abandoning one's religion or home. From the ordinary Muslim soldier's seat it is both at once: membership and merit, and the obligation to die in wars he did not choose. The engine computes these differences from power, exit, and directionality; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the seats that collect from the arrangement without bearing its costs proportionally: the caliphal imamate (sovereignty, tribute, legitimacy), the military commanders (land, spoils, office), and the court jurists (authority and patronage). Victims are the seats that bear costs: the dhimmi communities (poll tax, status restrictions, constrained exit), the captive and displaced (trapped, no standing), and ordinary Muslim subjects (service, taxes, casualties). The powerful atom aggregates two opposed seats - the commanders who gain and the targeted polities who are excluded - so any single directionality value for 'powerful' will be a poor average for one of them; this is a limitation of atom-level derivation, noted rather than papered over with an override that would also land on the other seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was the authorization, unification, and limitation of armed collective action in a community with universal claims. The mandate's discharge depended on an imamate that no longer exists; after its abolition the obligation is asserted by jurists and movements without the institutional authority the doctrine itself requires. Whether this is atrophy or a live claim is contested: the benefiting institutions and movement jurists attest the obligation remains, while historians and non-Muslim subject communities attest the function has shifted toward identity coordination and the legitimation of political claims. The claim/metric independence matters here - the doctrine describes itself as a bounded duty, while the metrics describe an enforced transfer - and the engine, not this commentary, measures the divergence.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location_jihad_corpus,
    'This constraint is the expansionist_legalist_reading of the kernel jihad_quranic_corpus. Where exactly do the readings of this kernel diverge structurally, and what would a sibling reading change?',
    'Compare the sibling constraints'' authority locus, victim sets, and epsilon values: the readings share the scriptural corpus but disagree on the referent of jihad (inward struggle versus armed obligation), the authority to declare it (imam versus individual versus none), and the permissibility of offensive campaigns.',
    'If the kernel is the corpus rather than the doctrine, the defensive reading would lower extractiveness by restricting force to response, and the revolutionary reading would relocate the beneficiary set from the imamate to the vanguard; this reading''s per-seat classifications would shift accordingly.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location_jihad_corpus, conceptual, 'Kernel-reading location: what the sibling readings would change structurally.').

omega_variable(
    invitation_limits_violence_or_legitimates_it,
    'Does the invitation procedure (Islam, tribute, or war) genuinely constrain the violence that follows, or does it legitimate whatever the commander decides?',
    'Compare the actual terms imposed on polities that submitted by treaty with the terms promised in the invitation, using treaty texts, tax registers, and chronicles.',
    'If the procedure mainly legitimates, the theater ratio is understated and the arrangement sits nearer its extractive pole; if it genuinely limits, the coordination component is larger.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(invitation_limits_violence_or_legitimates_it, empirical, 'Whether the invitation is a limiting procedure or a legitimating form.').

omega_variable(
    dhimma_contract_protection_or_fiscal_extraction,
    'Were the dhimma terms administered as a protective contract or as fiscal and status extraction?',
    'Tax registers showing poll-tax rates against revenue totals, chronicles of restrictions enforced or ignored, and court opinions on when terms could be tightened.',
    'If administered as protection, the dhimmi seat moves toward symmetric directionality; if as extraction, it moves toward full target and the extractiveness measure rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(dhimma_contract_protection_or_fiscal_extraction, empirical, 'Protective contract versus extraction in the dhimma terms.').

omega_variable(
    imamate_monopoly_coordination_or_capture,
    'Is the imam-authority condition a genuine coordination device (one decision, enforceable treaties, a chain of command) or a legitimating monopoly that captures the gains of war?',
    'Compare periods of strong imamate authority with periods when local powers declared and waged campaigns independently; check whether treaty enforcement and restraint improved under the monopoly.',
    'If it is genuine coordination, the arrangement has a real coordination component alongside its extraction; if it is capture, the same structure is closer to pure extraction from every seat but the imam''s.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(imamate_monopoly_coordination_or_capture, conceptual, 'Whether the imam monopoly coordinates or captures.').

omega_variable(
    modern_obligation_authority_status,
    'After the abolition of the caliphate, is the offensive obligation still held and dischargeable by any living authority, or is its persistence rhetorical?',
    'Survey contemporary fatwas and movement claims, and check whether any polity authorizes campaigns under the classical procedure (imam, invitation, proportionality).',
    'If no authority can discharge it, the modern segment''s theater ratio rises and the mandate may count as atrophied; if some authority claims it, the mandate remains live and contested.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(modern_obligation_authority_status, empirical, 'Whether the obligation remains dischargeable or is rhetorical after the caliphate.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jihad_quranic_corpus__expansionist_legalist_reading, 0, 1400).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(jiha_tr_t0, jihad_quranic_corpus__expansionist_legalist_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(jiha_tr_t200, jihad_quranic_corpus__expansionist_legalist_reading, theater_ratio, 200, 0.22).
narrative_ontology:measurement(jiha_tr_t400, jihad_quranic_corpus__expansionist_legalist_reading, theater_ratio, 400, 0.27).
narrative_ontology:measurement(jiha_tr_t600, jihad_quranic_corpus__expansionist_legalist_reading, theater_ratio, 600, 0.32).
narrative_ontology:measurement(jiha_tr_t800, jihad_quranic_corpus__expansionist_legalist_reading, theater_ratio, 800, 0.35).
narrative_ontology:measurement(jiha_tr_t1000, jihad_quranic_corpus__expansionist_legalist_reading, theater_ratio, 1000, 0.38).
narrative_ontology:measurement(jiha_tr_t1200, jihad_quranic_corpus__expansionist_legalist_reading, theater_ratio, 1200, 0.42).
narrative_ontology:measurement(jiha_tr_t1400, jihad_quranic_corpus__expansionist_legalist_reading, theater_ratio, 1400, 0.45).

% Extraction over time
narrative_ontology:measurement(jiha_be_t0, jihad_quranic_corpus__expansionist_legalist_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(jiha_be_t200, jihad_quranic_corpus__expansionist_legalist_reading, base_extractiveness, 200, 0.5).
narrative_ontology:measurement(jiha_be_t400, jihad_quranic_corpus__expansionist_legalist_reading, base_extractiveness, 400, 0.55).
narrative_ontology:measurement(jiha_be_t600, jihad_quranic_corpus__expansionist_legalist_reading, base_extractiveness, 600, 0.59).
narrative_ontology:measurement(jiha_be_t800, jihad_quranic_corpus__expansionist_legalist_reading, base_extractiveness, 800, 0.62).
narrative_ontology:measurement(jiha_be_t1000, jihad_quranic_corpus__expansionist_legalist_reading, base_extractiveness, 1000, 0.63).
narrative_ontology:measurement(jiha_be_t1200, jihad_quranic_corpus__expansionist_legalist_reading, base_extractiveness, 1200, 0.65).
narrative_ontology:measurement(jiha_be_t1400, jihad_quranic_corpus__expansionist_legalist_reading, base_extractiveness, 1400, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(jiha_su_t0, jihad_quranic_corpus__expansionist_legalist_reading, suppression_requirement, 0, 0.45).
narrative_ontology:measurement(jiha_su_t200, jihad_quranic_corpus__expansionist_legalist_reading, suppression_requirement, 200, 0.55).
narrative_ontology:measurement(jiha_su_t400, jihad_quranic_corpus__expansionist_legalist_reading, suppression_requirement, 400, 0.63).
narrative_ontology:measurement(jiha_su_t600, jihad_quranic_corpus__expansionist_legalist_reading, suppression_requirement, 600, 0.68).
narrative_ontology:measurement(jiha_su_t800, jihad_quranic_corpus__expansionist_legalist_reading, suppression_requirement, 800, 0.72).
narrative_ontology:measurement(jiha_su_t1000, jihad_quranic_corpus__expansionist_legalist_reading, suppression_requirement, 1000, 0.74).
narrative_ontology:measurement(jiha_su_t1200, jihad_quranic_corpus__expansionist_legalist_reading, suppression_requirement, 1200, 0.77).
narrative_ontology:measurement(jiha_su_t1400, jihad_quranic_corpus__expansionist_legalist_reading, suppression_requirement, 1400, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jihad_quranic_corpus__expansionist_legalist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(jihad_quranic_corpus__expansionist_legalist_reading, jihad_quranic_corpus__defensive_spiritual_reading).
narrative_ontology:affects_constraint(jihad_quranic_corpus__expansionist_legalist_reading, jihad_quranic_corpus__revolutionary_vanguard_reading).

% DUAL FORMULATION NOTE:
% This constraint is one member of the jihad_quranic_corpus family: three readings of a shared scriptural and juristic commitment, each instantiating a different constraint with its own epsilon. This reading (expansionist_legalist) is the classical state-authorized doctrine; the defensive_spiritual reading centers inward struggle and defensive war; the revolutionary_vanguard reading transfers the obligation to individuals bypassing state authority. The family is linked so that influence and contamination can propagate between readings.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

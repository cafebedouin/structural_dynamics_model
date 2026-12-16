% ============================================================================
% CONSTRAINT STORY: treaty_authority_cession__retrospective_snare_exposure
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_treaty_authority_cession__retrospective_snare_exposure, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: treaty_authority_cession__retrospective_snare_exposure
 *   human_readable: Treaty Text Divergence as Extraction Mechanism (Retrospective Snare Reading)
 *   domain: constitutional/indigenous_rights/colonial_history
 *
 * SUMMARY:
 *   The Treaty of Waitangi / Te Tiriti o Waitangi was signed in 1840 in a
 *   MÄori text and an English text that say structurally different things:
 *   the MÄori text guarantees tino rangatiratanga to the chiefs and grants
 *   the Crown kÄwanatanga, while the English text cedes 'all rights and
 *   powers of sovereignty' and gives the Crown exclusive pre-emption over
 *   land. This constraint is the retrospective_snare_exposure reading of the
 *   treaty_authority_cession kernel: the divergence is not an accident of
 *   translation but the operating mechanism through which land and authority
 *   passed without the assent the record appears to show. The Crown
 *   land-purchasing apparatus is the beneficiary, MÄori signatories and
 *   descendants are the victims, and the Waitangi Tribunal's findings are the
 *   site where the mechanism becomes visible after the fact.
 *
 * KEY AGENTS:
 *   - rangatira_signatories: primary target (organized/constrained) â signed Te Tiriti and bore the land and authority transfer
 *   - maori_signatory_descendants: primary target (powerless/constrained) â inherited the dispossession without exit
 *   - crown_land_purchasing_apparatus: primary beneficiary (institutional/arbitrage) â administered purchases and collected land and authority
 *   - colonial_legislature: agenda setter (institutional/mobile) â enacted the legislative override
 *   - settler_economy: indirect beneficiary (organized/mobile) â received the land and secure title
 *   - waitangi_tribunal: analytical observer (institutional/analytical) â retrospective interpreter of the text divergence
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(treaty_authority_cession__retrospective_snare_exposure, 0.78).
domain_priors:suppression_score(treaty_authority_cession__retrospective_snare_exposure, 0.6).
domain_priors:theater_ratio(treaty_authority_cession__retrospective_snare_exposure, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(treaty_authority_cession__retrospective_snare_exposure, extractiveness, 0.78).
narrative_ontology:constraint_metric(treaty_authority_cession__retrospective_snare_exposure, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(treaty_authority_cession__retrospective_snare_exposure, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(treaty_authority_cession__retrospective_snare_exposure, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(treaty_authority_cession__retrospective_snare_exposure, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(treaty_authority_cession__retrospective_snare_exposure, snare).
narrative_ontology:human_readable(treaty_authority_cession__retrospective_snare_exposure, "Treaty Text Divergence as Extraction Mechanism (Retrospective Snare Reading)").
narrative_ontology:topic_domain(treaty_authority_cession__retrospective_snare_exposure, "constitutional/indigenous_rights/colonial_history").

domain_priors:requires_active_enforcement(treaty_authority_cession__retrospective_snare_exposure).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(treaty_authority_cession__retrospective_snare_exposure, '526a5dba-051a-4d53-b580-f837b944a062').
narrative_ontology:cs_kernel_codification('526a5dba-051a-4d53-b580-f837b944a062', fixed_text).
narrative_ontology:cs_authority_grounding('526a5dba-051a-4d53-b580-f837b944a062', extraction).
narrative_ontology:cs_interpretation_layer_present('526a5dba-051a-4d53-b580-f837b944a062').
narrative_ontology:cs_reading_relation('526a5dba-051a-4d53-b580-f837b944a062', treaty_authority_cession__crown_cession_reading, forecloses).
narrative_ontology:cs_reading_relation('526a5dba-051a-4d53-b580-f837b944a062', treaty_authority_cession__rangatiratanga_retention_reading, influences).
narrative_ontology:cs_axiom('526a5dba-051a-4d53-b580-f837b944a062', foundational, signed_text_defines_assent).
narrative_ontology:cs_axiom_status(signed_text_defines_assent, holdable).
narrative_ontology:cs_axiom_grounding('526a5dba-051a-4d53-b580-f837b944a062', signed_text_defines_assent, conventional).
narrative_ontology:cs_axiom('526a5dba-051a-4d53-b580-f837b944a062', foundational, textual_divergence_is_extraction_mechanism).
narrative_ontology:cs_axiom_status(textual_divergence_is_extraction_mechanism, holdable).
narrative_ontology:cs_axiom_grounding('526a5dba-051a-4d53-b580-f837b944a062', textual_divergence_is_extraction_mechanism, empirically_contingent).
narrative_ontology:cs_created_at('526a5dba-051a-4d53-b580-f837b944a062', '').
narrative_ontology:cs_kernel_id(treaty_authority_cession__retrospective_snare_exposure, treaty_authority_cession).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(treaty_authority_cession__retrospective_snare_exposure, crown_land_purchasing_apparatus).
narrative_ontology:constraint_beneficiary(treaty_authority_cession__retrospective_snare_exposure, settler_economy).
narrative_ontology:constraint_victim(treaty_authority_cession__retrospective_snare_exposure, rangatira_signatories).
narrative_ontology:constraint_victim(treaty_authority_cession__retrospective_snare_exposure, maori_signatory_descendants).
narrative_ontology:constraint_vindicates(treaty_authority_cession__retrospective_snare_exposure, contra_proferentem_interpretation).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers Crown purchases and later the conversion of customary title, acquiring land and the authority to govern it. It can proceed under the English text when asserting sovereignty and under the MÄori text when bargaining with chiefs over land. The arrangement yields land and secure title to it, and its exit is arbitrage between the two texts.
narrative_ontology:constraint_stakeholder(treaty_authority_cession__retrospective_snare_exposure, crown_land_purchasing_apparatus, beneficiary,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(treaty_authority_cession__retrospective_snare_exposure, crown_land_purchasing_apparatus, agenda_setter).

% Passes the Native Land Acts, confiscation statutes, and treaty-related law; its sovereignty is not legally limitable by either treaty text. It sets the terms the other seats live under and can change them at will, so its position is mobile where the signatories' and descendants' positions are constrained.
narrative_ontology:constraint_stakeholder(treaty_authority_cession__retrospective_snare_exposure, colonial_legislature, agenda_setter,
    institutional, generational, mobile, national).

% Signed the MÄori text in 1840, understanding kÄwanatanga as a limited governorship while retaining rangatiratanga over land and people. Their alternatives were bounded by settler influx, trade dependence, and the Crown's military and economic weight; the English text's sovereignty claim was not put to them. They and their hapÅ« lost land and authority over the following decades.
narrative_ontology:constraint_stakeholder(treaty_authority_cession__retrospective_snare_exposure, rangatira_signatories, payer,
    organized, generational, constrained, regional).

% Inherited the loss of land and authority. They can claim through the Tribunal, litigate, protest, organize through iwi and hapÅ«, or settle, but settlements cap and extinguish claims and leave the constitutional arrangement in place. Exit from the arrangement is not available; the only exits are procedural, and collective organization is the main source of leverage.
narrative_ontology:constraint_stakeholder(treaty_authority_cession__retrospective_snare_exposure, maori_signatory_descendants, payer,
    powerless, generational, constrained, national).

% Hears claims and reports on Crown acts against the treaty, documenting the divergence between the texts retrospectively. Its findings do not bind the Crown and do not alter the arrangement, though they make the mechanism visible and provide the record on which claimants rely.
narrative_ontology:constraint_stakeholder(treaty_authority_cession__retrospective_snare_exposure, waitangi_tribunal, observer,
    institutional, generational, analytical, national).

% Holds and works land that passed out of MÄori ownership and enjoys the security of Crown title. It benefits from the arrangement without administering it, and its members can move within the economy that the treaty's interpretation secured.
narrative_ontology:constraint_stakeholder(treaty_authority_cession__retrospective_snare_exposure, settler_economy, beneficiary,
    organized, generational, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(treaty_authority_cession__retrospective_snare_exposure, crown_land_purchasing_apparatus).
narrative_ontology:fixing_cost_class(treaty_authority_cession__retrospective_snare_exposure, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a single governing framework between the British Crown and MÄori rangatira, letting a settler state operate under agreed terms while purporting to guarantee MÄori authority over their own affairs.
% TRANSFER_FUNCTION: Moves land, sovereignty, and regulatory authority from MÄori signatories and their descendants to the Crown and the settler economy through purchase, confiscation, and legislative override, under the interpretive cover of the English text.
% ABSENT_VOICES: Rangatira and hapÅ« who did not sign, women, and the signatories' descendants had no authoritative seat in the institutions that fixed the meaning of the text; the MÄori-language text has never had an authoritative interpreter within the Crown's legal system.
% DISAPPEARANCE_RATIONALE: If the treaty-based settlement of authority disappeared, Crown sovereignty's legal foundation, land titles across the country, the settlement process, and the Tribunal would reorganize around a different constitutional basis.
% FOUNDING_PROBLEM: In 1840 the British Crown sought a lawful basis for governing British subjects arriving in New Zealand and for acquiring land; MÄori rangatira sought alliance, trade, protection from external threats, and the retention of their own authority.
% FOUNDING_PROBLEM_CORROBORATION: The Crown attests the problem as live and addressed through settlements and treaty-principles policy. Independent historians and MÄori claimants attest unresolved breaches from outside the beneficiary set; the Waitangi Tribunal, a Crown body whose findings repeatedly run against the Crown, adds institutional corroboration, and the Crown's own settlement deeds acknowledge historical breaches.
narrative_ontology:disappearance_verdict(treaty_authority_cession__retrospective_snare_exposure, world_rearranges).
narrative_ontology:founding_problem_status(treaty_authority_cession__retrospective_snare_exposure, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(treaty_authority_cession__retrospective_snare_exposure, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(treaty_authority_cession__retrospective_snare_exposure, 'none', 1).
narrative_ontology:epsilon_provenance(treaty_authority_cession__retrospective_snare_exposure, 0.78, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(treaty_authority_cession__retrospective_snare_exposure_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(treaty_authority_cession__retrospective_snare_exposure, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(treaty_authority_cession__retrospective_snare_exposure_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.78) because what moves is land and governing authority, not a service fee: the arrangement's yield is the surplus of a colonial transfer. Suppression is moderate (0.60): the coercive phase (confiscations after 1865, the Native Land Acts, the treaty-nullity doctrine of Wi Parata in 1877) was overt, and the present phase is legal-form management in which parliamentary sovereignty is undiminished while overt force is retired. Theater is 0.52: the treaty is ceremonially central (Waitangi Day, partnership language, settlements) while the Crown's authority remains legally unlimited, so commemoration and operation diverge. Accessibility collapse is 0.70: the alternative reading that the MÄori text controls has been institutionally available mainly in advisory forums. Resistance is 0.60: from petitions and Kingitanga to land marches, litigation, and Treaty Principles debates, the arrangement has never been uncontested. The measurement series runs on one shared grid (1840, 1865, 1877, 1940, 1985, 2024): extraction peaks after the 1865 Native Land Act and the 1877 nullity doctrine, falls modestly after the Tribunal was empowered in 1975 and Treaty principles entered statute in the mid-1980s, and rises again to 0.78 at 2024 as settlements cap and extinguish claims while the text question is relitigated. These are authored judgments, not instrument readings.
 *
 * PERSPECTIVAL GAP:
 *   From the Crown apparatus's seat the treaty is a constitutional founding document and a settlement framework, and the divergence is a historical defect being remedied; from the rangatira signatories' seat the text they signed has never governed; from the descendants' seat the settlement process converts unresolved claims into final releases. The engine computes per-seat classifications from power and exit: the institutional beneficiary with arbitrage exit sits near the subsidy end, the powerless payer seats sit near the full-target end, and the Tribunal sits neutral because it neither collects nor pays.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations drive the Crown land-purchasing apparatus and the settler economy toward the beneficiary end: they collect land and security of title without bearing the constraint's costs. Victim declarations drive rangatira signatories and descendants toward the target end: they bear the transfer with constrained exit. The signatories are the more powerful victims (organized, regional) while descendants are the less powerful (powerless, national), so the engine should compute a stronger target position for descendants despite their weaker formal power. The Tribunal is an observer with analytical exit: it interprets the arrangement without collecting or paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's mandate was the exchange of governance for protection. The reading's claim is that the exchange has outlived its function for MÄori while the arrangement persists for the Crown. The classification question is whether this is a tangled rope with a fixable translation defect or a snare whose divergence was functional. The reading's answer: honoring the MÄori text would not merely correct a translation but reallocate authority, which is why the Crown's apparatus has never accepted MÄori-text primacy; the omega text_primacy_legal_effect tests exactly this. The retrospective exposure through the Tribunal is what distinguishes a snare from a merely degraded rope: the extraction is visible only after the fact because assent was recorded in one text while the transfer operated in another. Fixing cost is prohibitive because the seat that could fix it (the legislature) would have to return authority and land it currently holds.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among the readings of the treaty_authority_cession kernel located, and what changes structurally across readings?',
    'Compare the three readings'' structural declarations: crown_cession_reading takes the English text as the operative instrument of cession; rangatiratanga_retention_reading applies contra proferentem to the MÄori text and derives a partnership requiring ongoing consent; this reading treats the divergence between the texts as itself the extraction mechanism.',
    'Under crown_cession_reading the beneficiary set collapses to the Crown as legitimate sovereign and the victim set nearly empties; under rangatiratanga_retention_reading extraction is a breach of a partnership rather than the arrangement''s nature; under this reading the signatories are victims of a structurally manufactured misapprehension.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: this story is the retrospective_snare_exposure reading of kernel treaty_authority_cession; sibling readings are crown_cession_reading and rangatiratanga_retention_reading.').

omega_variable(
    translation_misapprehension_degree,
    'How much of the English text''s sovereignty claim could the rangatira signatories have understood when they signed the MÄori text?',
    'Comparative textual analysis of kÄwanatanga and rangatiratanga against sovereignty and possession; contemporaneous accounts (Hobson''s and Williams''s statements at Waitangi, Colenso''s questions, signatory testimony); Waitangi Tribunal findings on the texts.',
    'If comprehension was substantial the snare characterization weakens toward a negotiated but unequal cession; if comprehension was minimal the misapprehension is structural and the snare reading strengthens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(translation_misapprehension_degree, empirical, 'How far the signatories'' assent was to a text whose meaning differed from the English instrument.').

omega_variable(
    signatory_authority_scope,
    'Could the rangatira who signed cede rangatiratanga held by hapÅ« and non-signatory chiefs?',
    'MÄori customary authority analysis: rangatiratanga is hapÅ«-specific and relational; compare the signing record (some regions and many hapÅ« never signed) with the territorial scope of the sovereignty claim.',
    'If no chief could cede others'' authority, the cession fails for a second independent reason and the victim set extends to non-signatory hapÅ«; if collective chiefly consent could bind, the question rests on the text and comprehension alone.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(signatory_authority_scope, conceptual, 'Whether the signing chiefs had authority over the rangatiratanga the Crown claimed.').

omega_variable(
    settlement_remedy_or_completion,
    'Does the retrospective exposure (Tribunal findings, settlements) remediate the extraction or complete it?',
    'Track land returned relative to land alienated, settlement fiscal caps, and whether settlement deeds extinguish claims grounded in the MÄori text.',
    'If settlements extinguish the claims this reading identifies, exposure becomes the final stage of extraction; if they reopen the text question, the arrangement is contested rather than closed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(settlement_remedy_or_completion, preference, 'Whether the retrospective settlement process remedies or finalizes the dispossession.').

omega_variable(
    text_primacy_legal_effect,
    'Would MÄori-text primacy change the operative allocation of sovereignty, or only the interpretive story?',
    'Apply contra proferentem to the MÄori text in the courts and compare jurisdictions where indigenous-language texts control, observing whether outcomes on land and authority change.',
    'If primacy changes only the narrative while sovereignty remains with Parliament, the extraction is carried by the institutional arrangement rather than the text; if primacy reallocates authority, the text divergence is the operative mechanism.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(text_primacy_legal_effect, empirical, 'Whether text primacy would alter the allocation of authority or only its justification.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(treaty_authority_cession__retrospective_snare_exposure, 1840, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(trea_tr_t1840, treaty_authority_cession__retrospective_snare_exposure, theater_ratio, 1840, 0.12).
narrative_ontology:measurement(trea_tr_t1865, treaty_authority_cession__retrospective_snare_exposure, theater_ratio, 1865, 0.22).
narrative_ontology:measurement(trea_tr_t1877, treaty_authority_cession__retrospective_snare_exposure, theater_ratio, 1877, 0.35).
narrative_ontology:measurement(trea_tr_t1940, treaty_authority_cession__retrospective_snare_exposure, theater_ratio, 1940, 0.45).
narrative_ontology:measurement(trea_tr_t1985, treaty_authority_cession__retrospective_snare_exposure, theater_ratio, 1985, 0.4).
narrative_ontology:measurement(trea_tr_t2024, treaty_authority_cession__retrospective_snare_exposure, theater_ratio, 2024, 0.52).

% Extraction over time
narrative_ontology:measurement(trea_be_t1840, treaty_authority_cession__retrospective_snare_exposure, base_extractiveness, 1840, 0.52).
narrative_ontology:measurement(trea_be_t1865, treaty_authority_cession__retrospective_snare_exposure, base_extractiveness, 1865, 0.84).
narrative_ontology:measurement(trea_be_t1877, treaty_authority_cession__retrospective_snare_exposure, base_extractiveness, 1877, 0.88).
narrative_ontology:measurement(trea_be_t1940, treaty_authority_cession__retrospective_snare_exposure, base_extractiveness, 1940, 0.82).
narrative_ontology:measurement(trea_be_t1985, treaty_authority_cession__retrospective_snare_exposure, base_extractiveness, 1985, 0.7).
narrative_ontology:measurement(trea_be_t2024, treaty_authority_cession__retrospective_snare_exposure, base_extractiveness, 2024, 0.78).

% Suppression requirement over time
narrative_ontology:measurement(trea_su_t1840, treaty_authority_cession__retrospective_snare_exposure, suppression_requirement, 1840, 0.25).
narrative_ontology:measurement(trea_su_t1865, treaty_authority_cession__retrospective_snare_exposure, suppression_requirement, 1865, 0.78).
narrative_ontology:measurement(trea_su_t1877, treaty_authority_cession__retrospective_snare_exposure, suppression_requirement, 1877, 0.72).
narrative_ontology:measurement(trea_su_t1940, treaty_authority_cession__retrospective_snare_exposure, suppression_requirement, 1940, 0.6).
narrative_ontology:measurement(trea_su_t1985, treaty_authority_cession__retrospective_snare_exposure, suppression_requirement, 1985, 0.45).
narrative_ontology:measurement(trea_su_t2024, treaty_authority_cession__retrospective_snare_exposure, suppression_requirement, 2024, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(treaty_authority_cession__retrospective_snare_exposure, enforcement_mechanism).
narrative_ontology:affects_constraint(treaty_authority_cession__retrospective_snare_exposure, treaty_authority_cession__crown_cession_reading).
narrative_ontology:affects_constraint(treaty_authority_cession__retrospective_snare_exposure, treaty_authority_cession__rangatiratanga_retention_reading).

% DUAL FORMULATION NOTE:
% Constraint family treaty_authority_cession. The three readings are not one constraint viewed from different angles: each has a different Îµ, a different beneficiary/victim structure, and a different type. crown_cession_reading is a low-extraction constitutional foundation; rangatiratanga_retention_reading is a contested partnership claim; retrospective_snare_exposure is the extraction account. Sibling IDs are projected from the kernel naming convention and should be reconciled against the sibling files when they are compiled.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

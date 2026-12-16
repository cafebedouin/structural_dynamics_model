% ============================================================================
% CONSTRAINT STORY: us_constitution_interpretive__originalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_us_constitution_interpretive__originalist_reading, []).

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
 *   constraint_id: us_constitution_interpretive__originalist_reading
 *   human_readable: Originalist Constitutional Interpretation (ratification-fixed meaning; fidelity to original public meaning)
 *   domain: legal/constitutional/political
 *
 * SUMMARY:
 *   The United States Constitution is a single persisting commitment that
 *   different parties read differently, and this story is one reading of that
 *   kernel: the originalist reading, which holds that constitutional meaning
 *   was fixed at ratification and that interpretive authority derives from
 *   fidelity to that meaning (framers' intent or, in its modern dominant
 *   form, original public meaning). The constraint is the operative
 *   discipline this reading instantiates in adjudication: the text means what
 *   it meant, and a court's job is recovery rather than updating. Siblings
 *   are us_constitution_interpretive__living_constitution_reading (meaning
 *   evolves with societal values) and
 *   us_constitution_interpretive__popular_constitutionalism_reading (meaning
 *   is shaped by popular contestation); all three are distinct constraints
 *   over the same kernel, linked through network.affects_constraints. Note
 *   the deliberate claim/metric independence: the reading's self-presentation
 *   is closest to a mountain (the meaning is simply there to be found), while
 *   the authored metrics describe an actively maintained institution with a
 *   lopsided distribution of winners. The claimed type is tangled_rope: a
 *   genuine coordination function (a publicly checkable standard of
 *   constitutional content) combined with asymmetric extraction (claims
 *   outside the ratified meaning are foreclosed, and payers are not randomly
 *   distributed).
 *
 * KEY AGENTS:
 *   - article_iii_judiciary: agenda setter (institutional/constrained) â decides which constitutional claims are arguable
 *   - originalist_legal_movement: agenda setter with beneficiary surplus (organized/mobile) â produces and maintains the method
 *   - state_sovereignty_advocates: beneficiary (organized/mobile) â federalism claims become cognizable
 *   - religious_liberty_claimants_under_original_understanding: beneficiary (organized/constrained) â historical-scope religion claims
 *   - property_rights_defenders: beneficiary (powerful/mobile) â vested-rights and takings claims
 *   - unenumerated_rights_claimants: payer (moderate/constrained) â claims outside ratified meaning foreclosed
 *   - federal_regulatory_agencies: payer (institutional/constrained) â enumerated-powers and deference limits
 *   - ratification_era_excluded_populations: excluded (powerless/trapped) â no voice in the meaning that binds them
 *   - historical_linguists_and_constitutional_historians: observer (analytical/analytical) â supply and contest the evidence of original meaning
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(us_constitution_interpretive__originalist_reading, 0.52).
domain_priors:suppression_score(us_constitution_interpretive__originalist_reading, 0.45).
domain_priors:theater_ratio(us_constitution_interpretive__originalist_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(us_constitution_interpretive__originalist_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(us_constitution_interpretive__originalist_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(us_constitution_interpretive__originalist_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(us_constitution_interpretive__originalist_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(us_constitution_interpretive__originalist_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(us_constitution_interpretive__originalist_reading, tangled_rope).
narrative_ontology:human_readable(us_constitution_interpretive__originalist_reading, "Originalist Constitutional Interpretation (ratification-fixed meaning; fidelity to original public meaning)").
narrative_ontology:topic_domain(us_constitution_interpretive__originalist_reading, "legal/constitutional/political").

domain_priors:requires_active_enforcement(us_constitution_interpretive__originalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(us_constitution_interpretive__originalist_reading, 'c1c4a105-c266-4d99-b772-01e40e6b104f').
narrative_ontology:cs_kernel_codification('c1c4a105-c266-4d99-b772-01e40e6b104f', fixed_text).
narrative_ontology:cs_authority_grounding('c1c4a105-c266-4d99-b772-01e40e6b104f', lineage).
narrative_ontology:cs_interpretation_layer_present('c1c4a105-c266-4d99-b772-01e40e6b104f').
narrative_ontology:cs_reading_relation('c1c4a105-c266-4d99-b772-01e40e6b104f', us_constitution_interpretive__living_constitution_reading, forecloses).
narrative_ontology:cs_reading_relation('c1c4a105-c266-4d99-b772-01e40e6b104f', us_constitution_interpretive__popular_constitutionalism_reading, influences).
narrative_ontology:cs_axiom('c1c4a105-c266-4d99-b772-01e40e6b104f', foundational, original_public_meaning_is_authoritative).
narrative_ontology:cs_axiom_status(original_public_meaning_is_authoritative, holdable).
narrative_ontology:cs_axiom_grounding('c1c4a105-c266-4d99-b772-01e40e6b104f', original_public_meaning_is_authoritative, conventional).
narrative_ontology:cs_axiom('c1c4a105-c266-4d99-b772-01e40e6b104f', foundational, judicial_authority_limited_to_enacted_text).
narrative_ontology:cs_axiom_status(judicial_authority_limited_to_enacted_text, holdable).
narrative_ontology:cs_axiom_grounding('c1c4a105-c266-4d99-b772-01e40e6b104f', judicial_authority_limited_to_enacted_text, deontological).
narrative_ontology:cs_axiom('c1c4a105-c266-4d99-b772-01e40e6b104f', secondary, framers_subjective_intent_controls).
narrative_ontology:cs_axiom_status(framers_subjective_intent_controls, overridden).
narrative_ontology:cs_axiom_grounding('c1c4a105-c266-4d99-b772-01e40e6b104f', framers_subjective_intent_controls, empirically_contingent).
narrative_ontology:cs_reference_frame('c1c4a105-c266-4d99-b772-01e40e6b104f', ratification_fixed_public_meaning).
narrative_ontology:cs_drift_state('c1c4a105-c266-4d99-b772-01e40e6b104f', contemporary_doctrinal_order, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('c1c4a105-c266-4d99-b772-01e40e6b104f', '').
narrative_ontology:cs_kernel_id(us_constitution_interpretive__originalist_reading, us_constitution_interpretive).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(us_constitution_interpretive__originalist_reading, state_sovereignty_advocates).
narrative_ontology:constraint_beneficiary(us_constitution_interpretive__originalist_reading, religious_liberty_claimants_under_original_understanding).
narrative_ontology:constraint_beneficiary(us_constitution_interpretive__originalist_reading, property_rights_defenders).
narrative_ontology:constraint_victim(us_constitution_interpretive__originalist_reading, unenumerated_rights_claimants).
narrative_ontology:constraint_victim(us_constitution_interpretive__originalist_reading, federal_regulatory_agencies).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(us_constitution_interpretive__originalist_reading, originalist_legal_movement).
narrative_ontology:constraint_vindicates(us_constitution_interpretive__originalist_reading, written_constitution_supremacy).
narrative_ontology:constraint_vindicates(us_constitution_interpretive__originalist_reading, ratification_as_the_sovereign_interpretive_act).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the final interpretive say over the constitutional text. Its members decide which constitutional claims are even arguable, and their methodological commitments become the operative meaning of the document. No single justice can adopt or discard a method at will: precedent, the need for five votes, and institutional legitimacy bind each one.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__originalist_reading, article_iii_judiciary, agenda_setter,
    institutional, generational, constrained, national).

% Produces and maintains the method: scholarship, historical research, litigation strategy, and the vetting of judicial nominees. Its members convert a theory of reading into appointments, doctrine, and professional standing. Any individual can walk away from the theory, but the institutions' investment in it is durable and self-reproducing.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__originalist_reading, originalist_legal_movement, agenda_setter,
    organized, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(us_constitution_interpretive__originalist_reading, originalist_legal_movement, beneficiary).

% State governments and their attorneys general who press claims that the federal government exceeds its enumerated powers. When federal authority is fixed to its 1787-91 understanding, their claims become cognizable and their reserved powers expand. They do not administer the method; they collect from it, and they can also route around it through federalism legislation and interstate compacts.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__originalist_reading, state_sovereignty_advocates, beneficiary,
    organized, generational, mobile, national).

% Religious organizations and individuals whose free-exercise and establishment claims fit the historical scope of the religion clauses. They gain when the clauses mean what they meant at ratification, while claimants whose theories depend on later doctrinal expansion do not. Their exit is constrained: they litigate inside the constitutional order or seek political accommodation.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__originalist_reading, religious_liberty_claimants_under_original_understanding, beneficiary,
    organized, biographical, constrained, national).

% Owners, developers, and their counsel pressing takings, due-process, and contracts claims. Their positions strengthen when constitutional meaning is tied to founding-era understandings of vested rights and limited government. With resources and alternative fora (state courts, contract design, legislative influence), they can absorb an adverse interpretive regime better than most claimants.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__originalist_reading, property_rights_defenders, beneficiary,
    powerful, biographical, mobile, national).

% Individuals and organizations whose claims rest on rights the text does not name: privacy, sexual autonomy, expansive equality, disability accommodation. Under a method that limits meaning to what was ratified, these claims are not merely likely to lose; they are framed as unsupported in principle. They can pursue legislative remedies but cannot exit the constitutional order that defines their claims this way.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__originalist_reading, unenumerated_rights_claimants, payer,
    moderate, biographical, constrained, national).

% Administrative agencies whose statutory reach rests on broad readings of enumerated powers and on judicial deference. Narrow construction of both constrains what they can do. They cannot leave the constitutional order; they defend their authority under a method that doubts it, or wait for a different Court.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__originalist_reading, federal_regulatory_agencies, payer,
    institutional, generational, constrained, national).

% Women, enslaved and formerly enslaved people, Native nations, and the propertyless, none of whom could take part in the ratification that is said to have fixed the meaning now binding the polity. They are not present in the conversation about what 1787-91 meaning was; their descendants' claims are read by courts and historians out of a record they had no hand in making.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__originalist_reading, ratification_era_excluded_populations, excluded,
    powerless, generational, trapped, national).

% The scholars who supply the evidence of original public meaning: corpus linguistics, founding-era dictionaries, ratification debates, archival research. Their findings count only insofar as the method accepts them as authoritative, and they disagree substantially among themselves about what the evidence shows.
narrative_ontology:constraint_stakeholder(us_constitution_interpretive__originalist_reading, historical_linguists_and_constitutional_historians, observer,
    analytical, biographical, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(us_constitution_interpretive__originalist_reading, diffuse).
narrative_ontology:fixing_cost_class(us_constitution_interpretive__originalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a single, publicly checkable criterion for what the constitutional text authorizes, so that courts, legislatures, states, and litigants can coordinate on the same legal content without first agreeing on contested contemporary moral or policy views. It also coordinates across time, letting later actors know what earlier ones enacted.
% TRANSFER_FUNCTION: Moves final authority over constitutional meaning from sitting judges' contemporary judgment to a historical linguistic fact (ratified public meaning), and thereby shifts legal outcomes toward claims groundable in 1787-91 understanding (enumerated rights, state sovereignty, vested property, historical religious accommodation) and away from claims that depend on later doctrinal elaboration (unenumerated rights, broad regulatory authority).
% ABSENT_VOICES: The ratification-era electorate excluded women, enslaved people, Native nations, and the propertyless; they had no voice in the meaning now treated as binding, and no seat in the conversation about what that meaning was. Contemporary democratic majorities whose preferences rest on non-original understandings are also structurally absent: the conversation is conducted among lawyers, historians, and judges rather than in the legislature.
% DISAPPEARANCE_RATIONALE: If the method vanished overnight, a large slice of current doctrine would become re-arguable within a term: deference doctrine, unenumerated rights, establishment-clause jurisprudence, and enumerated-powers limits would all shift. The institutions built around it (the movement's scholarship, the judicial-vetting apparatus, the historical-evidence industry, and the litigation strategies of states, religious claimants, and property owners) would lose their organizing purpose and reorganize around whatever replaced it.
% FOUNDING_PROBLEM: Constitutional adjudication had drifted toward judges imposing contested contemporary values under the guise of interpretation, leaving the enacted compact without operative authority and the losing political coalition without democratic recourse. Originalism was built to re-anchor meaning in the text as ratified and thereby restore the legitimacy of judicial review by unelected judges.
% FOUNDING_PROBLEM_CORROBORATION: Originalists themselves attest the problem, citing Roe and Warren-era decisions in the movement's own founding narratives. Outside the benefiting set, legal historians dispute the premise that pre-originalist adjudication was unconstrained policy-making, noting that many contested decisions were formally grounded in text and structure, and empirical studies of judicial outcomes find originalist and non-originalist judges reaching similar results in many cases. No party outside the benefiting coalition attests that the founding problem is either solved or still live in the form originalists state it.
narrative_ontology:disappearance_verdict(us_constitution_interpretive__originalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(us_constitution_interpretive__originalist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(us_constitution_interpretive__originalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(us_constitution_interpretive__originalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(us_constitution_interpretive__originalist_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(us_constitution_interpretive__originalist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(us_constitution_interpretive__originalist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(us_constitution_interpretive__originalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The interval runs in years since ratification (0 = 1788, 236 = 2024) on one shared seven-point grid so every metric is authored at every examined time point. Extractiveness ends at 0.52: substantial but not maximal, because the constraint genuinely supplies a determinate standard and not everything it costs is rent. Suppression is 0.45: there is no physical coercion, but alternatives are made legally unavailable rather than merely expensive, which is a real suppression of claim space. Theater is 0.40 and peaks in the formalist era (0.36 at year 80), dips during the mid-twentieth-century ascendancy of rival methods (0.24 at year 160), and rises again as the method becomes a public legitimating vocabulary: the appeal to original meaning does its heaviest performative work precisely where the historical record is thinnest. Accessibility collapse is 0.50 because rival methods remain live in the academy and in the profession; resistance is 0.60 because living constitutionalists, popular constitutionalists, and many historians actively contest the method's premises. None of these values was tuned toward any target: the claim (tangled_rope) and the metrics are separately authored.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seats (the judiciary and the movement) the constraint is a fidelity discipline: the Court is bound, not empowered, and the point is to prevent judges from reading their preferences into the document. From the payer seats the same structure appears as an unaccountable freezing of the polity's self-understanding at a moment when most of the governed could not participate. From the excluded seat it is neither: it is a binding by strangers, where the interpretive question 'what did they mean?' is asked about a 'they' that excluded the askers' ancestors. The engine should compute these seats differently because their exit options and beneficiary/victim positions differ structurally, not because they disagree rhetorically.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the low-d end: state sovereignty advocates, historical-scope religious claimants, and property defenders collect legal outcomes from the arrangement without administering it, and the first and third have real exit (political routes, alternative fora), which pushes them further toward the beneficiary pole. Victims sit near the high-d end: unenumerated-rights claimants face foreclosure of their central claims with constrained exit, and regulatory agencies face institutional erosion with no exit at all. The judiciary and the movement sit in between: they administer the constraint, but the movement also accrues institutional gain, which is why it is authored as a dual-positioned seat rather than a pure agenda setter.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (judicial updating without democratic warrant) is contested, not dead, and the disappearance verdict is world_rearranges, so the mismatch consumer produces no capture or zombie flag. The risk this classification guards against runs both ways: reading the constraint as pure rope would mistake a distributionally loaded method for a neutral coordination device, while reading it as pure snare would mistake a genuine solution to the determinacy problem for mere cover. Tangled rope keeps both facts visible. If the founding problem were established as dead while the apparatus persisted on its own momentum, the honest reclassification would move toward piton, and the moderate theater ratio (0.40) rather than a high one is what would have to be re-examined first.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_structure,
    'Given that all three stories instantiate the same kernel (us_constitution_interpretive), what would a sibling reading change structurally?',
    'Compare the sibling stories'' structural fields: the living reading relocates the reference frame from ratification to contemporary reasoned elaboration, which should shift beneficiaries toward unenumerated-rights claimants and regulatory authority and shift payers toward state-sovereignty and property claimants; the popular-constitutionalism reading relocates it to popular contestation, which should move the agenda-setter seat from the judiciary toward political movements.',
    'If the readings differ only in reference frame and not in epsilon, the kernel decomposition is under-determined and the family should be re-examined; if they differ in both, the three stories are genuinely epsilon-distinct constraints and the family links are correct.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_structure, conceptual, 'Records that this is the originalist reading of the us_constitution_interpretive kernel; siblings are living_constitution_reading and popular_constitutionalism_reading.').

omega_variable(
    fixation_vs_construction_under_determination,
    'Is ratified meaning a determinate fact that constrains interpretation regardless of who enforces it, or is the appeal to original meaning itself the locus of discretionary construction?',
    'Case-level study of whether originalist outcomes are compelled by historical evidence or whether the record permits multiple outcomes, combined with replication of key founding-era usages by independent corpus-linguistic analysis.',
    'If determinate, the constraint''s extractiveness is largely an artifact of the text''s own content and classification moves toward mountain; if under-determined, selection of historical evidence is the extraction mechanism and the tangled-rope characterization strengthens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(fixation_vs_construction_under_determination, conceptual, 'Whether fixed meaning is a constraint on interpretation or a vocabulary for construction.').

omega_variable(
    cs_authority_grounding_framing,
    'Does originalist authority ground itself in lineage (fidelity to the founding text and its chain of transmission) or in extraction (authority profits from denying that the kernel has drifted)?',
    'Institutional analysis of who accrues power when revision is denied: appointments, professional standing, and outcome distribution, compared against the self-described fiducial account.',
    'If extraction is the better framing, authority_grounding should be re-authored and the constraint sharpens toward capture; if lineage, the interpretation layer is doing legitimate transmission work rather than denial.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cs_authority_grounding_framing, conceptual, 'Under-determination between lineage and extraction as the authority grounding of the originalist reading.').

omega_variable(
    distributional_profile_contest,
    'Do the declared beneficiaries and victims actually capture the outcome distribution of originalist decisions?',
    'Systematic coding of decided cases by claim type under originalist versus non-originalist opinions, with attention to counterexamples (Second Amendment, Fourth Amendment, criminal procedure, speech).',
    'If the outcome profile is unstable, the beneficiary/victim declaration is a claim about ideology rather than structure, and the directionality values should be revised.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(distributional_profile_contest, empirical, 'Whether the declared beneficiary/victim sets match the actual distribution of originalist outcomes.').

omega_variable(
    gain_receipt_diffuseness,
    'Are the gains from originalist interpretation genuinely diffuse across a coalition, or captured by the originalist legal movement?',
    'Trace appointments, litigation funding, professional returns, and judicial outcomes by beneficiary group over time.',
    'If captured by the movement, gain_flow should name that seat and the constraint acquires a capture profile; if diffuse, the receipt surface stays as authored.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gain_receipt_diffuseness, empirical, 'Whether the extraction''s receipt is diffuse or concentrated in the movement''s institutional seat.').

omega_variable(
    dead_hand_normative_bindingness,
    'Is a meaning fixed by an electorate that excluded most of the polity normatively binding on those it excluded?',
    'Not empirically resolvable; depends on the theory of constitutional legitimacy adopted (consent, amendment, living practice, or sovereignty).',
    'If not binding, the constraint''s foreclosure of excluded populations'' claims is extraction without coordination warrant for those seats; if binding, it is a coordination cost of constitutional settlement.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(dead_hand_normative_bindingness, preference, 'The dead-hand question: normative authority of an exclusionary ratification over the later polity.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(us_constitution_interpretive__originalist_reading, 0, 236).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(us_c_tr_t0, us_constitution_interpretive__originalist_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(us_c_tr_t40, us_constitution_interpretive__originalist_reading, theater_ratio, 40, 0.2).
narrative_ontology:measurement(us_c_tr_t80, us_constitution_interpretive__originalist_reading, theater_ratio, 80, 0.36).
narrative_ontology:measurement(us_c_tr_t120, us_constitution_interpretive__originalist_reading, theater_ratio, 120, 0.3).
narrative_ontology:measurement(us_c_tr_t160, us_constitution_interpretive__originalist_reading, theater_ratio, 160, 0.24).
narrative_ontology:measurement(us_c_tr_t200, us_constitution_interpretive__originalist_reading, theater_ratio, 200, 0.33).
narrative_ontology:measurement(us_c_tr_t236, us_constitution_interpretive__originalist_reading, theater_ratio, 236, 0.4).

% Extraction over time
narrative_ontology:measurement(us_c_be_t0, us_constitution_interpretive__originalist_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(us_c_be_t40, us_constitution_interpretive__originalist_reading, base_extractiveness, 40, 0.33).
narrative_ontology:measurement(us_c_be_t80, us_constitution_interpretive__originalist_reading, base_extractiveness, 80, 0.44).
narrative_ontology:measurement(us_c_be_t120, us_constitution_interpretive__originalist_reading, base_extractiveness, 120, 0.47).
narrative_ontology:measurement(us_c_be_t160, us_constitution_interpretive__originalist_reading, base_extractiveness, 160, 0.53).
narrative_ontology:measurement(us_c_be_t200, us_constitution_interpretive__originalist_reading, base_extractiveness, 200, 0.56).
narrative_ontology:measurement(us_c_be_t236, us_constitution_interpretive__originalist_reading, base_extractiveness, 236, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(us_c_su_t0, us_constitution_interpretive__originalist_reading, suppression_requirement, 0, 0.15).
narrative_ontology:measurement(us_c_su_t40, us_constitution_interpretive__originalist_reading, suppression_requirement, 40, 0.22).
narrative_ontology:measurement(us_c_su_t80, us_constitution_interpretive__originalist_reading, suppression_requirement, 80, 0.3).
narrative_ontology:measurement(us_c_su_t120, us_constitution_interpretive__originalist_reading, suppression_requirement, 120, 0.35).
narrative_ontology:measurement(us_c_su_t160, us_constitution_interpretive__originalist_reading, suppression_requirement, 160, 0.42).
narrative_ontology:measurement(us_c_su_t200, us_constitution_interpretive__originalist_reading, suppression_requirement, 200, 0.38).
narrative_ontology:measurement(us_c_su_t236, us_constitution_interpretive__originalist_reading, suppression_requirement, 236, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(us_constitution_interpretive__originalist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(us_constitution_interpretive__originalist_reading, us_constitution_interpretive__living_constitution_reading).
narrative_ontology:affects_constraint(us_constitution_interpretive__originalist_reading, us_constitution_interpretive__popular_constitutionalism_reading).

% DUAL FORMULATION NOTE:
% Family decomposition of the us_constitution_interpretive kernel into three epsilon-distinct readings. This reading (originalist) fixes meaning at ratification; the living reading locates authoritative meaning in contemporary elaboration; the popular-constitutionalism reading locates it in democratic contestation. Each is authored as a clean, epsilon-invariant constraint on its own; the decomposition exists because measuring the kernel under different theories of meaning yields different extraction profiles, which by the epsilon-invariance principle means they are different constraints, not one constraint viewed from several angles.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

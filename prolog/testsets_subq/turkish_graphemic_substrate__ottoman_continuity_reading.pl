% ============================================================================
% CONSTRAINT STORY: turkish_graphemic_substrate__ottoman_continuity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_turkish_graphemic_substrate__ottoman_continuity_reading, []).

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
 *   constraint_id: turkish_graphemic_substrate__ottoman_continuity_reading
 *   human_readable: State Latin-Script Monopoly over the Turkish Graphemic Substrate (Ottoman-Continuity Reading)
 *   domain: political_linguistics/state_formation/cultural_engineering
 *
 * SUMMARY:
 *   Turkish is written in a script it adopted by law in 1928. This story is
 *   the ottoman_continuity_reading of the kernel turkish_graphemic_substrate:
 *   it holds that Turkish linguistic identity is continuous with
 *   Ottoman-Islamic civilization and that Arabic script is the legitimate
 *   graphemic substrate. Per the epsilon-referent rule, the constraint
 *   assessed here is the standing arrangement under contest - the state
 *   Latin-script monopoly and its enforcement - not the arrangement this
 *   reading would put in place; judged by the reading's own lights, that
 *   arrangement is highly extractive. The story is therefore not a defense of
 *   the Ottoman order but an account, from the continuity seat, of what the
 *   Latin regime cost and what it coordinated. The sibling readings
 *   (secular_nationalist, gradual_transition) are separate constraints in the
 *   same family, linked through network.affects_constraints.
 *
 * KEY AGENTS:
 *   - kemalist_state_and_military_elite: agenda setter and principal gain recipient (institutional/arbitrage) - administers the script regime and captures its legitimacy gains
 *   - medrese_trained_ulema: primary target (moderate/trapped) - bears the loss of institutional standing and readership
 *   - quran_course_instructors: target (powerless/constrained) - bears enforcement of the script rule on religious practice
 *   - sufi_order_networks: target (moderate/identity_locked) - bears prohibition of transmission in the inherited script
 *   - imam_hatip_students_and_graduates: target (powerless/constrained) - bears admission penalties tied to religious-substrate education
 *   - republican_professional_class: beneficiary (organized/mobile) - staffs and transmits the new script
 *   - diyanet_isleri_baskanligi: dual seat, agenda setter and payer (institutional/constrained) - administers religious text production inside the script regime
 *   - ottomanist_philologists_and_archivists: analytical observer (moderate/analytical) - sees the corpus and the state's rules together
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(turkish_graphemic_substrate__ottoman_continuity_reading, 0.8).
domain_priors:suppression_score(turkish_graphemic_substrate__ottoman_continuity_reading, 0.64).
domain_priors:theater_ratio(turkish_graphemic_substrate__ottoman_continuity_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(turkish_graphemic_substrate__ottoman_continuity_reading, extractiveness, 0.8).
narrative_ontology:constraint_metric(turkish_graphemic_substrate__ottoman_continuity_reading, suppression_requirement, 0.64).
narrative_ontology:constraint_metric(turkish_graphemic_substrate__ottoman_continuity_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(turkish_graphemic_substrate__ottoman_continuity_reading, accessibility_collapse, 0.72).
narrative_ontology:constraint_metric(turkish_graphemic_substrate__ottoman_continuity_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(turkish_graphemic_substrate__ottoman_continuity_reading, tangled_rope).
narrative_ontology:human_readable(turkish_graphemic_substrate__ottoman_continuity_reading, "State Latin-Script Monopoly over the Turkish Graphemic Substrate (Ottoman-Continuity Reading)").
narrative_ontology:topic_domain(turkish_graphemic_substrate__ottoman_continuity_reading, "political_linguistics/state_formation/cultural_engineering").

domain_priors:requires_active_enforcement(turkish_graphemic_substrate__ottoman_continuity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(turkish_graphemic_substrate__ottoman_continuity_reading, 'f07d0684-a497-41e8-876e-ec9f208a5702').
narrative_ontology:cs_kernel_codification('f07d0684-a497-41e8-876e-ec9f208a5702', fixed_text).
narrative_ontology:cs_authority_grounding('f07d0684-a497-41e8-876e-ec9f208a5702', lineage).
narrative_ontology:cs_interpretation_layer_present('f07d0684-a497-41e8-876e-ec9f208a5702').
narrative_ontology:cs_reading_relation('f07d0684-a497-41e8-876e-ec9f208a5702', turkish_graphemic_substrate__secular_nationalist_reading, forecloses).
narrative_ontology:cs_reading_relation('f07d0684-a497-41e8-876e-ec9f208a5702', turkish_graphemic_substrate__gradual_transition_reading, influences).
narrative_ontology:cs_axiom('f07d0684-a497-41e8-876e-ec9f208a5702', foundational, graphemic_substrate_is_inherited_trust).
narrative_ontology:cs_axiom_status(graphemic_substrate_is_inherited_trust, holdable).
narrative_ontology:cs_axiom_grounding('f07d0684-a497-41e8-876e-ec9f208a5702', graphemic_substrate_is_inherited_trust, deontological).
narrative_ontology:cs_axiom('f07d0684-a497-41e8-876e-ec9f208a5702', secondary, sacred_text_legibility_is_generational_obligation).
narrative_ontology:cs_axiom_status(sacred_text_legibility_is_generational_obligation, holdable).
narrative_ontology:cs_axiom_grounding('f07d0684-a497-41e8-876e-ec9f208a5702', sacred_text_legibility_is_generational_obligation, theological).
narrative_ontology:cs_reference_frame('f07d0684-a497-41e8-876e-ec9f208a5702', ottoman_arabic_graphemic_continuity).
narrative_ontology:cs_drift_state('f07d0684-a497-41e8-876e-ec9f208a5702', post_1928_republican_consolidation, gap(practice_drift, severe, true)).
narrative_ontology:cs_created_at('f07d0684-a497-41e8-876e-ec9f208a5702', '').
narrative_ontology:cs_kernel_id(turkish_graphemic_substrate__ottoman_continuity_reading, turkish_graphemic_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(turkish_graphemic_substrate__ottoman_continuity_reading, kemalist_state_and_military_elite).
narrative_ontology:constraint_beneficiary(turkish_graphemic_substrate__ottoman_continuity_reading, republican_professional_class).
narrative_ontology:constraint_beneficiary(turkish_graphemic_substrate__ottoman_continuity_reading, republican_press_and_publishers).
narrative_ontology:constraint_beneficiary(turkish_graphemic_substrate__ottoman_continuity_reading, mass_schooling_cohorts).
narrative_ontology:constraint_victim(turkish_graphemic_substrate__ottoman_continuity_reading, medrese_trained_ulema).
narrative_ontology:constraint_victim(turkish_graphemic_substrate__ottoman_continuity_reading, quran_course_instructors).
narrative_ontology:constraint_victim(turkish_graphemic_substrate__ottoman_continuity_reading, sufi_order_networks).
narrative_ontology:constraint_victim(turkish_graphemic_substrate__ottoman_continuity_reading, late_ottoman_literati).
narrative_ontology:constraint_victim(turkish_graphemic_substrate__ottoman_continuity_reading, imam_hatip_students_and_graduates).
narrative_ontology:constraint_victim(turkish_graphemic_substrate__ottoman_continuity_reading, kurdish_arabic_script_speakers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(turkish_graphemic_substrate__ottoman_continuity_reading, diyanet_isleri_baskanligi).
narrative_ontology:constraint_victim(turkish_graphemic_substrate__ottoman_continuity_reading, mass_schooling_cohorts).
narrative_ontology:constraint_vindicates(turkish_graphemic_substrate__ottoman_continuity_reading, phonemic_orthography_teachability).
narrative_ontology:constraint_vindicates(turkish_graphemic_substrate__ottoman_continuity_reading, script_secularization_as_state_instrument).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Controls parliament, the ministry of education, the officer corps, and the courts that set and enforce the official script. It passed the 1928 alphabet law, ran the national schools campaign, and has adjusted the regime when the political cost rose: the Arabic call to prayer was restored in 1950 and Ottoman Turkish was made a school elective in 2014. Its members are promoted, publish, and justify the Republic in the script it chose, so the script is part of the state's own self-description.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__ottoman_continuity_reading, kemalist_state_and_military_elite, agenda_setter,
    institutional, generational, arbitrage, national).

% The state's religious administration, founded in 1924. It has produced and licensed Qur'ans and religious books, issuing Turkish Qur'an translations in Latin script while Arabic-script printing was restricted, and later printing in Arabic script once the restriction eased. It sits inside the state that made the script rule while serving the community most attached to the older substrate, so it administers the compromise and is criticized from both directions.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__ottoman_continuity_reading, diyanet_isleri_baskanligi, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(turkish_graphemic_substrate__ottoman_continuity_reading, diyanet_isleri_baskanligi, payer).

% Teachers, lawyers, physicians, engineers, and civil servants trained in the new schools. They read and write the official script fluently, staff the institutions that transmit it, and gained standing as the Ottoman learned classes lost theirs. Their careers and cultural capital are denominated in the new script.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__ottoman_continuity_reading, republican_professional_class, beneficiary,
    organized, biographical, mobile, national).

% Newspapers and publishing houses in Istanbul and Ankara that argued for the alphabet change, retooled their presses for Latin type, and expanded their readership as the Ottoman-reading public was replaced. They carry the practical work of mass print in the new substrate and profit from the widened market.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__ottoman_continuity_reading, republican_press_and_publishers, beneficiary,
    organized, biographical, mobile, national).

% Children and adults who passed through the national schools and the 1928-29 people's schools, learning to read and write in a phonemic alphabet in months rather than years. Most gained a literacy their parents did not have, and their literacy is bounded by the new substrate: they cannot read what their grandparents wrote.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__ottoman_continuity_reading, mass_schooling_cohorts, beneficiary,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(turkish_graphemic_substrate__ottoman_continuity_reading, mass_schooling_cohorts, payer).

% Graduates of the religious colleges closed by the 1924 unification of education. Their professional competence was reading, composing, and transmitting texts in Arabic script; after 1928 that skill had no official market, their institutions were gone, and their students were redirected to state schools. Many went on teaching privately, and much of their authority passed to state institutions.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__ottoman_continuity_reading, medrese_trained_ulema, payer,
    moderate, generational, trapped, national).

% Teachers of Qur'an memorization and recitation in licensed or unlicensed courses. Their subject is intrinsically in Arabic script, and their teaching was restricted, supervised, or banned at various times; the Arabic call to prayer was prohibited between 1932 and 1950. Many taught in private homes and faced prosecution or closure.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__ottoman_continuity_reading, quran_course_instructors, payer,
    powerless, biographical, constrained, national).

% Naqshbandi, Nurcu, and other networks banned in 1925 that continued clandestinely. They reproduce Ottoman-Islamic texts by hand-copying in Arabic script; followers of the Risale-i Nur copied and hid manuscripts and were prosecuted for it. Their identity is fused with the transmitted text and its script, which makes abandoning it unthinkable for them and their practice illegal.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__ottoman_continuity_reading, sufi_order_networks, payer,
    moderate, generational, identity_locked, national).

% Poets, essayists, and journalists formed in the Ottoman literary canon. Some welcomed the reform; all lost their readers as new generations could not read them. Their own works became inaccessible to the public within a generation, and they had to transliterate or be forgotten.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__ottoman_continuity_reading, late_ottoman_literati, payer,
    moderate, biographical, identity_locked, national).

% Students of the religious secondary schools reopened in 1949. Arabic-script Ottoman and classical Arabic are part of their training, and they have faced university admission penalties (the coefficient system, late 1990s to 2011) and the 1997 closure of their middle-school sections, narrowing their paths precisely because their education runs through the older substrate.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__ottoman_continuity_reading, imam_hatip_students_and_graduates, payer,
    powerless, biographical, constrained, national).

% Kurdish- and Arabic-speaking citizens for whom Arabic script was the established vehicle of their own languages. The reform gave them an alphabet fitted to Turkish phonology, while written Kurdish in Arabic script was banned outright, and Kurdish in any script was restricted until 1991. Their orthographic inheritance was displaced twice.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__ottoman_continuity_reading, kurdish_arabic_script_speakers, payer,
    powerless, generational, trapped, regional).

% Members of the Ottoman dynasty and the caliphal household expelled in 1924. They embodied the continuity this reading affirms, had no standing in the Republic, and lived abroad while the state repudiated their claim to speak for the tradition. They were not consulted about the script change that closed their inheritance.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__ottoman_continuity_reading, exiled_ottoman_dynasty_and_caliphate_household, excluded,
    powerless, generational, trapped, continental).

% Scholars in Turkish and foreign universities and in the state archives who read Ottoman texts professionally. They keep the corpus usable for specialists, and their standing depends on the corpus's continued value; they are not the mass of readers and not the ones the rule was aimed at, and they see the archive and the state's rules together.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__ottoman_continuity_reading, ottomanist_philologists_and_archivists, observer,
    moderate, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(turkish_graphemic_substrate__ottoman_continuity_reading, kemalist_state_and_military_elite).
narrative_ontology:fixing_cost_class(turkish_graphemic_substrate__ottoman_continuity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: A single agreed graphemic substrate lets a speech community write, print, teach, index, and administer text: type foundries, school primers, dictionaries, and offices all coordinate on one encoding. The Latin reform also disambiguated Turkish vowels and linked Turkish print to European type technology.
% TRANSFER_FUNCTION: Moves legibility and cultural capital from the Ottoman literate and religious classes to a new secular literate class; moves the cost of relearning onto one generation of readers; moves the symbolic authority of the written word from the religious canon to the national vernacular; and moves the Ottoman corpus from public use into archives and specialist scholarship.
% ABSENT_VOICES: Seated here but absent from the decision: the medrese ulema, the Qur'an-course instructors, Kurdish speakers, and the exiled Ottoman household had no vote on the 1928 law. Their argument would have been that a vowel-marked Arabic orthography, or a managed transition, could have kept the corpus readable; the commission that designed the alphabet was appointed by the state and answered to Mustafa Kemal.
% DISAPPEARANCE_RATIONALE: If the Latin-script monopoly vanished overnight, every school, court, newspaper, sign, and database would have to change substrate, and mass literacy would collapse until a new substrate was taught. The Ottoman corpus would become immediately readable to those who kept it. The professional class's cultural capital and the state's legitimating script would both lose value, so the reorganization would be broad and not merely symbolic.
% FOUNDING_PROBLEM: Ottoman Turkish in Arabic script represented Turkish vowels poorly, required many ligatures for typesetting, and was mastered by a small literate class: literacy stood at roughly one in ten in 1928, printing was slow and costly, and written knowledge was held by scribal and religious elites. A new state seeking mass schooling, a modern press, and administrative standardization needed a learnable vernacular script.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the Kemalist beneficiary set: the Soviet Turkic Latinization movement (Baku Turkological Congress, 1926), Albanian's Latin adoption (Manastir, 1908), and the Latin-script trial columns run by Istanbul papers during the 1920s debate all attest that the printing-and-teachability problem was real. Counter-attestation comes from medrese circles and Ottomanists: a vowel-marked Arabic orthography could have been standardized, and the loss of corpus access is a cost the reformers never counted. Neither attestation comes from the state that made the change.
narrative_ontology:disappearance_verdict(turkish_graphemic_substrate__ottoman_continuity_reading, world_rearranges).
narrative_ontology:founding_problem_status(turkish_graphemic_substrate__ottoman_continuity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(turkish_graphemic_substrate__ottoman_continuity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(turkish_graphemic_substrate__ottoman_continuity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(turkish_graphemic_substrate__ottoman_continuity_reading, 0.8, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(turkish_graphemic_substrate__ottoman_continuity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(turkish_graphemic_substrate__ottoman_continuity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(turkish_graphemic_substrate__ottoman_continuity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as the interval end-state (1928-2018; time points are years since the law) and are independent of the claimed type. Extractiveness is high (0.80) because the reading's central loss - the transfer of the written inheritance into archives and specialist use - never reversed; suppression is 0.64 because coercion against the alternative substrate peaked in the single-party era (0.88 at t=15, with the call-to-prayer ban and the closure of religious education) and then partially relaxed without the monopoly itself ending. Accessibility collapse (0.72) is high because alternatives were closed in public life for decades; resistance (0.62) is real but episodic (the 1950 call-to-prayer restoration, religious-school growth, Ottoman studies). Theater ratio rises from 0.15 to 0.42 as the reform's functional work (teaching a phonemic script) becomes routine while its ideological maintenance - the claim that the older script is inherently unusable or elitist - requires more demonstrative activity. All three series share one time grid so no metric is sampled on a different schedule.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently. From the state elite's seat the same structure is a completed coordination success that legitimizes the Republic; from the medrese and Sufi seats it is a dispossession that closed their institutions and made their competence unmarketable; from the mass-schooling seat it is a subsidy with a hidden debit - literacy gained, inheritance lost - which is why that seat is authored as beneficiary with a payer secondary role. The Kurdish seat is displaced twice, since the new alphabet served Turkish phonology while Kurdish writing was banned in both scripts. The Diyanet seat experiences both sides at once, as administrator and as bound party.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries get low directionality: the Kemalist state elite administers the rule (institutional power, arbitrage exit), and the professional class, the press, and the school cohorts collect its benefits. Victims get high directionality: the medrese ulema and the Sufi networks are identity-locked to the transmitted text, the Qur'an instructors and Kurdish speakers are constrained or trapped, and the late Ottoman literati lost their readership entirely. The Diyanet is the genuinely dual seat - it administers religious text production inside the script regime and is also bound by it - and is authored with an agenda_setter role and a payer secondary role. No directionality overrides are declared: overrides are keyed to power atoms, and an institutional override that raised d for the Diyanet would also wrongly raise it for the Kemalist elite, whose structural position is near the beneficiary end. The dual seat is documented here rather than forced through a blunt override.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint's founding function - teaching a phonemic script to a low-literacy population - is still live in the schools, so this is not a mandate that has simply outlived itself. What has drifted is the justification: the claim that the older substrate is inherently unusable has been weakened by Ottoman studies, by elective Ottoman Turkish courses, and by the persistence of Arabic-script religious transmission. The R5 interview is answered contested rather than dead, so no zombie or capture mismatch is claimed: the problem is genuinely disputed between the state (which says the older script is unsuited to Turkish) and this reading (which says corpus loss is the unmeasured cost). Where a mandate's function persists but its justification is contested, the honest shape is hybrid coordination-with-extraction rather than pure extraction, and the claimed type is authored accordingly while the metrics are left to speak for themselves.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_structure,
    'This story is one reading of kernel turkish_graphemic_substrate; where is the disagreement with the sibling readings located, and what would the siblings change structurally?',
    'Compare the three readings'' structural deltas: this reading preserves corpus accessibility, religious education, pan-Islamic identity, and generational literacy continuity; the secular-nationalist reading aligns the substrate with European modernity and mass vernacular literacy; the gradual-transition reading keeps both scripts for a 5-15 year managed window to protect intergenerational transfer. The disagreement is located in the legitimacy of the substrate, not in the fact of the 1928 statute.',
    'If the disagreement is purely normative, the readings share structural data and differ mainly in directionality assignments; if it is empirical (corpus access versus literacy), the readings diverge in epsilon and must never be averaged into one constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_structure, conceptual, 'Where the ottoman_continuity reading disagrees with its siblings').

omega_variable(
    vowel_marked_orthography_counterfactual,
    'Could a vowel-marked or otherwise reformed Arabic orthography for Turkish have delivered the literacy gains the Latin reform delivered?',
    'Reading-speed and learning studies on Turkish in Arabic script with full vowel notation, plus evidence from Ottoman telegraphic and military notation and from other Turkic literacy programs that used Arabic-script Turkish with vowel marks.',
    'If yes, a large share of the measured extraction was separable from the coordination function and the arrangement is closer to pure extraction; if no, the extraction is entangled with a genuine coordination benefit and the hybrid classification holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(vowel_marked_orthography_counterfactual, empirical, 'Whether Arabic-script Turkish could have been made learnable').

omega_variable(
    corpus_accessibility_counterfactual,
    'How much of the Ottoman literary corpus would remain in general use under the continuity reading''s arrangement?',
    'Measure reading proficiency of Ottoman texts among ordinary high-school graduates under a continuity syllabus, and compare with the present elective Ottoman Turkish courses.',
    'Determines whether corpus accessibility is a real structural delta of this reading or only an aspiration; if accessibility stays low even under continuity, the reading''s coordination benefit is smaller than it claims.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(corpus_accessibility_counterfactual, empirical, 'Whether continuity actually preserves corpus access').

omega_variable(
    script_sacrality_boundary,
    'Is the Arabic script constitutive of Islamic practice or only a historical vehicle for it?',
    'Positions within Islamic law on transliterating the Qur''an, and the practice record in Turkey - Latin-script Qur''an translations printed during the restriction era, Arabic script restored in 1950.',
    'If the script is constitutive, the Latin monopoly extracts from a protected practice and suppression is more severe than the scalar shows; if it is only a vehicle, the extraction is cultural rather than sacral.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(script_sacrality_boundary, conceptual, 'Whether sacrality attaches to the script itself').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(turkish_graphemic_substrate__ottoman_continuity_reading, 0, 90).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(turk_tr_t0, turkish_graphemic_substrate__ottoman_continuity_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(turk_tr_t15, turkish_graphemic_substrate__ottoman_continuity_reading, theater_ratio, 15, 0.2).
narrative_ontology:measurement(turk_tr_t30, turkish_graphemic_substrate__ottoman_continuity_reading, theater_ratio, 30, 0.26).
narrative_ontology:measurement(turk_tr_t45, turkish_graphemic_substrate__ottoman_continuity_reading, theater_ratio, 45, 0.31).
narrative_ontology:measurement(turk_tr_t60, turkish_graphemic_substrate__ottoman_continuity_reading, theater_ratio, 60, 0.36).
narrative_ontology:measurement(turk_tr_t75, turkish_graphemic_substrate__ottoman_continuity_reading, theater_ratio, 75, 0.39).
narrative_ontology:measurement(turk_tr_t90, turkish_graphemic_substrate__ottoman_continuity_reading, theater_ratio, 90, 0.42).

% Extraction over time
narrative_ontology:measurement(turk_be_t0, turkish_graphemic_substrate__ottoman_continuity_reading, base_extractiveness, 0, 0.78).
narrative_ontology:measurement(turk_be_t15, turkish_graphemic_substrate__ottoman_continuity_reading, base_extractiveness, 15, 0.86).
narrative_ontology:measurement(turk_be_t30, turkish_graphemic_substrate__ottoman_continuity_reading, base_extractiveness, 30, 0.82).
narrative_ontology:measurement(turk_be_t45, turkish_graphemic_substrate__ottoman_continuity_reading, base_extractiveness, 45, 0.79).
narrative_ontology:measurement(turk_be_t60, turkish_graphemic_substrate__ottoman_continuity_reading, base_extractiveness, 60, 0.81).
narrative_ontology:measurement(turk_be_t75, turkish_graphemic_substrate__ottoman_continuity_reading, base_extractiveness, 75, 0.82).
narrative_ontology:measurement(turk_be_t90, turkish_graphemic_substrate__ottoman_continuity_reading, base_extractiveness, 90, 0.8).

% Suppression requirement over time
narrative_ontology:measurement(turk_su_t0, turkish_graphemic_substrate__ottoman_continuity_reading, suppression_requirement, 0, 0.72).
narrative_ontology:measurement(turk_su_t15, turkish_graphemic_substrate__ottoman_continuity_reading, suppression_requirement, 15, 0.88).
narrative_ontology:measurement(turk_su_t30, turkish_graphemic_substrate__ottoman_continuity_reading, suppression_requirement, 30, 0.65).
narrative_ontology:measurement(turk_su_t45, turkish_graphemic_substrate__ottoman_continuity_reading, suppression_requirement, 45, 0.56).
narrative_ontology:measurement(turk_su_t60, turkish_graphemic_substrate__ottoman_continuity_reading, suppression_requirement, 60, 0.6).
narrative_ontology:measurement(turk_su_t75, turkish_graphemic_substrate__ottoman_continuity_reading, suppression_requirement, 75, 0.68).
narrative_ontology:measurement(turk_su_t90, turkish_graphemic_substrate__ottoman_continuity_reading, suppression_requirement, 90, 0.64).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(turkish_graphemic_substrate__ottoman_continuity_reading, information_standard).
narrative_ontology:affects_constraint(turkish_graphemic_substrate__ottoman_continuity_reading, turkish_graphemic_substrate__secular_nationalist_reading).
narrative_ontology:affects_constraint(turkish_graphemic_substrate__ottoman_continuity_reading, turkish_graphemic_substrate__gradual_transition_reading).

% DUAL FORMULATION NOTE:
% Constraint family turkish_graphemic_substrate: the Ottoman-continuity reading (this story), the secular-nationalist reading, and the gradual-transition reading are three structurally distinct constraints generated from one kernel. They share the referent - the standing script arrangement - but not epsilon: by the continuity reading's lights the arrangement is highly extractive, by the secular-nationalist reading's lights it is largely coordination. Decomposed rather than averaged, per the epsilon-invariance principle.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */

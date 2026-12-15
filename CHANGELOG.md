# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/).

## [Unreleased]

### Added

### Fixed
- Feil i eksisterende pipeline: USN 1-7 og 5-10 er byttet om i process_usn() (#17)

### Changed
- Dataset: column has_pdf (open PDF in NVA), shown in the browser (#71)
- Dekning under ~0,8 der signalene finnes: upublisert eller uklassifisert? (#20)
- Dataset: treat embargo notices as missing abstracts? (needs user decision) (#61)
- Browser: stray vertical scrollbar beside the view tabs (#67)
- Browser: remove 'Oppgaver per år' under the year filter and the data version beside the title (#66)
- Browser: friendlier self-hosted font (#65)
- Browser: friendlier look, softer dark mode (#64)
- Browser: tab Utvalg renamed Sjekk søket; sample texts without 'utvalg' (#63)
- Browser: search and filters on every view (workspace with tabs) (#62)
- Reinvent the master's browser (#37)
- Docs and publishing setup (#58)
- Quality pass: accessibility, phone, performance, smoke test (#57)
- Term lists: YAML list -> term x year / institution heatmap (#55)
- Front page: voices wall, random thesis, examples (#56)
- Compare lens: A vs B with distinctive words (#54)
- Screening lens: seeded sample, i/e/m tags, precision (#50)
- Export: ZIP with manifest and rebuild.R; RIS, BibTeX, QDA (#49)
- More like this and meaning search (#53)
- Map lens (#52)
- Embeddings: vectors, neighbours, map layout and clusters (#51)
- Trends lens: share per year, with coverage (#48)
- About page: the data, coverage and citation (#47)
- List lens and thesis page (#46)
- Filters with live counts, all in the URL (#45)
- Search: Norwegian stemming, BM25, query syntax, word-forms panel, snippets (#44)
- App skeleton: Svelte 5 + Vite in app/browser (replaces Shiny) (#43)
- Data: data-raw/browser_data.R writes the browser's data files (#42)
- Data: carry supervisors, department and keywords into the output (#41)
- Plan: implementation issues with subissues and blocking (#40)
- Study the emneplan browser in ../TEPS_course_content_harvest/ (#39)
- Brainstorm: what would make a theses browser genuinely useful and cool? (#38)
- Gjør kodebasen lettere å forstå (#30)
- Dokumentasjon: kart over koden i README, CLAUDE.md, funksjonsnavn i methods.qmd (#36)
- Rydd: library_requests.R ut av R/, appen leser institusjonsnavn fra CSV (#35)
- Tester som viser reglene med eksempler (#34)
- Skript for DBH-uttrekket (tabell 104, 208, 347) (#33)
- Ett ordforråd: programme / unknown / other i stedet for GLU (#32)
- Del R/nva.R i én fil per trinn, i pipeline-rekkefølge (#31)
- Dokumenter MF, NIH (LUPE), NLA og Steiner i methods.qmd (#29)
- Dokumenter metode og beslutninger for forskningsdataene i methods.qmd (#26)
- Erstatt process_masters.R med en liten leser: Brage-eksport → handle + program (#27)
- UiT: skill toårig M-FAGDID fra femårig GLU (LER-3912 m.fl.) (#21)
- Mastere feilregistrert som DegreeBachelor i NVA (#18)
- DBH-oppslag per oppgaveår (NMBU M30-LUN faller ut i dag) (#28)
- Implementer NVA-pipeline: mastere fra femårig lærerutdanning 2022→ (#4)
- Rapport: dekning mot DBH 104 og enighet med Brage 2022–24 (#11)
- Output i masters.RDS-format med pdf_url (#10)
- Dedup: én post per student for gruppeoppgaver (#9)
- Klassifisering: Brage-handle, emnekode, filnavn, tags, eksamens-flow (#8)
- Høsting: DegreeMaster per institusjon fra NVA til cache (#6)
- DBH-oppslag: emne-/programkode → lærerutdanningstype (#7)
- Institusjonstabell (CSV): Cristin-org, publisher-UUID-er, DBH-institusjonskoder (#5)
- Planlegg kodebasen for NVA-mastere: lesbar, lett å vedlikeholde, uten unødvendig abstraksjon (#1)
- Avgjør: hvor lagres høstet NVA-cache (~230k poster, flere hundre MB rds)? (#3)
- Avgjør: skal NVA-dataene erstatte eller supplere Brage-CSV-ene for 2022–24? (#2)

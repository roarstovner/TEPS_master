# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/).

## [Unreleased]

### Added

### Fixed
- Feil i eksisterende pipeline: USN 1-7 og 5-10 er byttet om i process_usn() (#17)

### Changed
- Høsting: DegreeMaster per institusjon fra NVA til cache (#6)
- DBH-oppslag: emne-/programkode → lærerutdanningstype (#7)
- Institusjonstabell (CSV): Cristin-org, publisher-UUID-er, DBH-institusjonskoder (#5)
- Planlegg kodebasen for NVA-mastere: lesbar, lett å vedlikeholde, uten unødvendig abstraksjon (#1)
- Avgjør: hvor lagres høstet NVA-cache (~230k poster, flere hundre MB rds)? (#3)
- Avgjør: skal NVA-dataene erstatte eller supplere Brage-CSV-ene for 2022–24? (#2)

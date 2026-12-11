# eForms SDK 1.13.3 (excerpt)

Official eForms definitions published by the Publications Office of the EU,
copied unmodified from <https://github.com/OP-TED/eForms-SDK> at tag `1.13.3`
(licence: CC BY 4.0, see `LICENSE`). Documentation:
<https://docs.ted.europa.eu/eforms/latest/schema/index.html>.

- `schemas/` — the XSDs (`maindoc/UBL-ContractAwardNotice-2.3.xsd`,
  `UBL-ContractNotice-2.3.xsd`, `UBL-PriorInformationNotice-2.3.xsd`, plus the
  `common/EFORMS-Extension*.xsd` eForms extensions).
- `fields/fields.json` — every field (`BT-23-Procedure`, …) with its absolute XPath
  and code list. This is the reference for the paths used in `EFormsXmlParser`.
- `codelists/` — only the Genericode lists the parser and CSV service rely on.

SDK minor versions are backwards compatible; the XPaths of the fields used by the
parser are identical in 1.13.3 and 1.14.2.

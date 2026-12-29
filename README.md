[![Donate](https://img.shields.io/badge/Donate-PayPal-green.svg)](https://www.paypal.com/cgi-bin/webscr?cmd=_s-xclick&hosted_button_id=5V8N3XFTU495G)

# XRechnung-for-Delphi

Elektronische Rechnungen **schreiben und lesen** – in Delphi und FreePascal, ohne externe Werkzeuge.
Auch die in ein ZUGFeRD-/Factur-X-PDF eingebettete Rechnung holt die Bibliothek selbst heraus, ohne
Mustang, PDFtk oder Java.

> **Nachfolgebibliothek:** [EInvoice-for-Pascal](https://github.com/LandrixSoftware/EInvoice-for-Pascal)
> vereint XRechnung, ZUGFeRD / Factur-X und Peppol BIS Billing in einer Bibliothek für Delphi 6 bis 13 und
> Free Pascal und prüft Rechnungen ohne Java gegen die KoSIT-Konfigurationen. XRechnung-for-Delphi bleibt
> verfügbar und wird gepflegt; der Umstieg ist im
> [Leitfaden](https://github.com/LandrixSoftware/EInvoice-for-Pascal/blob/main/docs/de/compat-xrechnung.md)
> beschrieben, bestehender Code läuft über eine Kompatibilitäts-Unit weiter.
> *Successor library: EInvoice-for-Pascal; this library stays available and maintained
> ([migration guide](https://github.com/LandrixSoftware/EInvoice-for-Pascal/blob/main/docs/compat-xrechnung.md)).*

## Formate und Versionen

| Format | schreiben | lesen |
|---|:---:|:---:|
| XRechnung 3.0.2 – UBL (Universal Business Language) | ja | ja |
| XRechnung 3.0.2 – CII (Cross Industry Invoice) | ja | ja |
| ZUGFeRD 2.6 / Factur-X 1.10 – EN16931 (auch 2.5.2 / 1.09.2) | ja | ja |
| ZUGFeRD 2.6 / Factur-X 1.10 – EXTENDED (auch 2.5.2 / 1.09.2) | ja | ja |
| Peppol BIS Billing 3.0 | ja | ja |
| ältere XRechnung (1.2 bis 2.3) und fremde EN16931-CIUS | – | ja |
| ZUGFeRD 1.0 (`rsm:CrossIndustryDocument`) | – | – |

Seit dem 1.2.2024 darf nur noch als XRechnung 3.0.x geschrieben werden; ältere Stände lassen sich
weiterhin einlesen, die Feldstruktur ist dieselbe. Die Zuordnung der BT-/BG-Nummern zu den Feldern
des Datenmodells steht als Kommentar in [intf.Invoice.pas](intf.Invoice.pas), eine Übersicht der
Pflichtfelder findet sich unter [xeinkauf.de](https://xeinkauf.de/xrechnung/versionen-und-bundles/).

## Plattformen

- **Delphi** XE7 oder neuer, Win32 und Win64 – XML über MSXML
- **FreePascal** 3.2.2 / Lazarus mit `{$MODE DELPHIUNICODE}`, Windows und Linux – XML über `fcl-xml`
- **Delphi 6**: eigene Fassung im Verzeichnis [Delphi6/](Delphi6/), ohne die optionale
  ZUGFeRD-for-Delphi-Anbindung

Der Lese- und Schreibcode ist für beide Compiler derselbe; unter FreePascal liegt mit
[intf.XRechnungXmlShim.pas](intf.XRechnungXmlShim.pas) eine Anpassungsschicht darunter.

## Einbindung

Die Units des Wurzelverzeichnisses in den Suchpfad legen – weitere Abhängigkeiten gibt es nicht.

| Unit | Rolle |
|---|---|
| [intf.Invoice.pas](intf.Invoice.pas) | Datenmodell: `TInvoice`, `TInvoiceLine`, Codelisten |
| [intf.XRechnung.pas](intf.XRechnung.pas) | Fassade: `TXRechnungInvoiceAdapter`, Versionserkennung |
| [intf.XRechnung_3_0.pas](intf.XRechnung_3_0.pas) | Lesen und Schreiben von UBL und CII |
| [intf.XRechnungHelper.pas](intf.XRechnungHelper.pas) | XPath-Lesehelfer |
| [intf.XRechnungPdfExtract.pas](intf.XRechnungPdfExtract.pas) | Anhangsextraktion aus PDF |
| [intf.XRechnungXmlShim.pas](intf.XRechnungXmlShim.pas) | nur FreePascal |
| [intf.XRechnungValidationHelperJava.pas](intf.XRechnungValidationHelperJava.pas) | optional: Aufruf von Validator und Visualisierung |

## Rechnung schreiben

```delphi
uses
  intf.Invoice, intf.XRechnung;

var
  inv : TInvoice;
begin
  inv := TInvoice.Create;
  try
    inv.InvoiceNumber := 'R2026-0815';
    inv.InvoiceIssueDate := EncodeDate(2026,9,3);
    inv.InvoiceDueDate := EncodeDate(2026,10,1);
    inv.InvoiceTypeCode := itc_CommercialInvoice;
    inv.InvoiceCurrencyCode := 'EUR';
    inv.TaxCurrencyCode := 'EUR';
    inv.BuyerReference := TInvoiceEmptyLeitwegID.NON_EXISTENT;   //B2B ohne Leitweg-ID

    with inv.AccountingSupplierParty do
    begin
      RegistrationName := 'Verkaeufer GmbH';
      Address.StreetName := 'Hauptstrasse 1';
      Address.City := 'Verkaeuferstadt';
      Address.PostalZone := '01234';
      Address.CountryCode := 'DE';
      VATCompanyID := 'DE123456788';
      ContactName := 'Meier';
      ContactTelephone := '030 0815';
      ContactElectronicMail := 'meier@verkaeufer.de';
      ElectronicAddressSellerBuyer := 'rechnung@verkaeufer.de';   //BT-34
      ElectronicAddressSellerBuyerSchemeID := 'EM';
    end;

    with inv.AccountingCustomerParty do
    begin
      RegistrationName := 'Kaeufer AG';
      Address.StreetName := 'Nebenweg 2';
      Address.City := 'Kaeuferstadt';
      Address.PostalZone := '05678';
      Address.CountryCode := 'DE';
      ElectronicAddressSellerBuyer := 'rechnung@kaeufer.de';      //BT-49
      ElectronicAddressSellerBuyerSchemeID := 'EM';
    end;

    inv.DeliveryInformation.ActualDeliveryDate := EncodeDate(2026,9,1);

    with inv.PaymentTypes.AddPaymentType do
    begin
      PaymentMeansCode := ipmc_SEPACreditTransfer;
      FinancialAccount := 'DE75512108001245126199';
      FinancialAccountName := 'Verkaeufer GmbH';
    end;
    inv.PaymentTermsType := iptt_Net;
    inv.PaymentTermNetNote := 'Zahlbar bis zum 01.10.2026 ohne Abzug.';

    with inv.InvoiceLines.AddInvoiceLine do
    begin
      ID := '1';
      Name := 'Beratungsleistung';
      Quantity := 2;
      UnitCode := iuc_hour;
      NetPriceAmount := 100;
      LineAmount := 200;
      TaxPercent := 19.0;
      TaxCategory := idtfcc_S_StandardRate;
    end;

    with inv.TaxAmountSubtotals.AddTaxAmount do
    begin
      TaxPercent := 19.0;
      TaxCategory := idtfcc_S_StandardRate;
      TaxableAmount := 200.00;
      TaxAmount := 38.00;
    end;
    inv.TaxAmountTotal := 38.00;

    inv.LineAmount := 200.00;
    inv.TaxExclusiveAmount := 200.00;
    inv.TaxInclusiveAmount := 238.00;
    inv.PayableAmount := 238.00;

    TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,'rechnung-ubl.xml');
  finally
    inv.Free;
  end;
end;
```

Dieses Beispiel erzeugt eine gegen den KoSIT-Validator gültige XRechnung 3.0.2. Für ein anderes
Zielformat genügt es, die Version zu wechseln: `XRechnungVersion_30x_UNCEFACT` (CII),
`ZUGFeRDEN16931Version_250`, `ZUGFeRDExtendedVersion_250` oder `PeppolBillingVersion_30`. Neben
`SaveToFile` gibt es `SaveToStream` und `SaveToXMLStr`.

Ob eine Rechnung ins Zielprofil passt, beantwortet vorab:

```delphi
if not TXRechnungInvoiceAdapter.ConsistencyCheck(inv,XRechnungVersion_30x_UBL,errorCode) then
  //enthält Werte, die dieses Profil nicht erlaubt - errorCode sagt welche
```

Die Prüfung ist nicht vollständig und wird laufend erweitert.

### Sammelrechnung: Lieferschein je Position – nur ZUGFeRD/Factur-X EXTENDED

> **Nur im Profil EXTENDED** (`ZUGFeRDExtendedVersion_250`). EN16931, XRechnung (UBL und CII) und
> Peppol kennen keine Lieferangaben auf Positionsebene, dort gibt es den Lieferschein nur einmal für
> die ganze Rechnung. In allen anderen Profilen werden die folgenden Felder beim Schreiben
> **weggelassen**; `ConsistencyCheck` meldet das vorab mit `ccLineDeliveryOnlyExtended` (10).

```delphi
with inv.InvoiceLines.AddInvoiceLine do
begin
  ID := '1';
  Name := 'Hydraulikoel HLP 46';
  Quantity := 200;
  UnitCode := iuc_litre;
  NetPriceAmount := 15.50;
  LineAmount := 3100.00;
  TaxPercent := 19.0;
  TaxCategory := idtfcc_S_StandardRate;
  DeliveryNoteNumber := 'LS-2026-88741';       //BT-X-92 Lieferscheinnummer
  DeliveryNoteLineID := '1';                   //BT-X-93 Position auf dem Lieferschein
  DeliveryNoteDate := EncodeDate(2026,9,12);   //BT-X-94 Lieferscheindatum
  ActualDeliveryDate := EncodeDate(2026,9,12); //tatsächliches Lieferdatum der Position
end;
...
TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,'sammelrechnung.xml');
```

Ausgegeben wird das unter `ram:SpecifiedLineTradeDelivery` der Position. Beim Einlesen werden die Felder
unabhängig vom Profil gefüllt, sobald sie in der Datei stehen. Das vollständige Beispiel steht in
`TInvoiceTestCases.SammelrechnungLieferscheineJePosition` (Samples/XRechnungUnit2TestCases.pas). Die
erzeugten Dateien liegen unter `ValidXMLExamples/SammelrechnungLieferscheine-*.xml`; die
EN16931-Fassung dort zeigt, dass die Angaben außerhalb von EXTENDED fehlen.

Ohne EXTENDED bleibt nur ein Behelf, der in allen Profilen gültig ist: die Lieferscheinnummer in
die Positionsbemerkung (`Note`, BT-127) schreiben und das Lieferdatum als Leistungszeitraum der
Position angeben (`InvoiceLinePeriodStartDate`/`EndDate`, BT-134/135). Ob die Empfängersoftware das
als Lieferschein erkennt, hängt von ihr ab.

### Titel/Positionsgruppen (Unterpositionen)

Unterpositionen hängen an `TInvoiceLine.SubInvoiceLines` und können beliebig tief geschachtelt sein.
Die Formate rechnen sie unterschiedlich:

| Format | Abbildung | Was zählt in die Summe der Positionen (BT-106) |
|---|---|---|
| XRechnung UBL, Peppol | `cac:SubInvoiceLine` (Extension) | nur die Oberposition |
| ZUGFeRD/Factur-X EXTENDED | flache Positionen mit `ParentLineID` (BT-X-304) und Untertyp (BT-X-8) | nur die `DETAIL`-Positionen |
| XRechnung CII, ZUGFeRD EN16931 | – | nicht möglich, `ConsistencyCheck` meldet `ccSubInvoiceLinesNotSupported` (11) |

In EXTENDED muss eine Oberposition deshalb genau die Summe ihrer `DETAIL`- und `GROUP`-Unterpositionen
tragen (BR-FXEXT-08), und jede `DETAIL`-Unterposition ist eine vollständige Position mit Menge, Nettopreis
und Steuerkategorie. `ConsistencyCheck` prüft die Beträge auf den geschriebenen Centbeträgen und meldet
sonst `ccSubInvoiceLineAmountMismatch` (12).

Den Untertyp leitet die Bibliothek aus der Struktur ab (Oberposition `GROUP`, Unterposition `DETAIL`);
über `LineStatusReasonCode` lässt er sich setzen, etwa `ilsrc_Information` für eine Zeile, die nur
informiert und nicht mitgezählt wird (nur EXTENDED; als Unterposition ist sie auch in UBL möglich,
dort zählen Unterpositionen ohnehin nicht). Wer eine Oberposition ausdrücklich auf `ilsrc_Detail`
setzt, zählt Ober- und Unterpositionen beide in die Summe – das ist gültig, aber selten gewollt, und
lässt sich nicht nach UBL übertragen (`ccSubInvoiceLinesNotSupported`).

Eine `GROUP`- oder `INFORMATION`-Zeile darf in EXTENDED ohne Steuerkategorie bleiben, und das ist
auch die sichere Wahl: Die Schematron-Regeln zur Steueraufschlüsselung (z.B. BR-FXEXT-Z-01) werten
die Kategorie jeder Zeile aus, also auch die von Zwischensummen. Eine Kategorie, die in der
Aufschlüsselung (BG-23) nicht vorkommt, macht die Rechnung ungültig.

Beim Einlesen wird die Hierarchie aus `ParentLineID` wieder aufgebaut und der Untertyp übernommen.
Eine CII-Oberposition ohne Untertyp gilt wie im Schematron als `DETAIL` (ihre Unterpositionen tragen
dort immer einen Untertyp); stammen die Unterpositionen aus UBL, bleibt die Oberposition ohne Untertyp
und wird in EXTENDED als `GROUP` geschrieben. Eine `GROUP`-Zeile ohne
Betrag bekommt die Summe ihrer Unterpositionen. Das gilt auch mit `{$DEFINE ZUGFeRD_Support}`, wenn
CII über die ZUGFeRD-Bibliothek gelesen wird.
Beispiele: `TInvoiceTestCases.TitelPositionsgruppen` und `TitelPositionsgruppenExtended`, Dateien
`ValidXMLExamples/TitelPositionsgruppen*-*.xml`; über drei Ebenen mit negativer Differenzzeile
`UnterpositionenMehrstufig`. Ausführlich, mit Regeln für Kalkulationen (absolute Mengen, Summen je
Ebene, negative Werte), in [Documentation/Unterpositionen.md](Documentation/Unterpositionen.md).

### Rohstoff- und Metallzuschläge

Kupfer-, Messing- oder Silberzuschläge (aus Datanorm oder per IDS übernommen) kommen als eigener
Positionszuschlag in die Rechnung: der Grundpreis (Rohstoff zur Basisnotierung) in `NetPriceAmount`,
die Differenz zur Tagesnotierung als Eintrag in `AllowanceCharges` mit `ChargeIndicator := true` und
dem Grund als Text (UNTDID 7161 hat keinen Code dafür), die Berechnungsgrundlage (Gewicht,
Tagesnotierung, Basis je Datanorm-Rohstoffmerker) als `ItemAttributes`. Beispiel: `TInvoiceTestCases.Metallzuschlag`, ausführlich in
[Documentation/Metallzuschlag.md](Documentation/Metallzuschlag.md).

### Abweichender Zahlungsempfänger (BG-10)

Ist der Zahlungsempfänger nicht der Verkäufer (z.B. bei Factoring), wird er in `TInvoice.PayeeParty`
angegeben: `Name` (BT-59, Pflicht sobald BG-10 vorhanden ist, BR-17), `Identifier` mit optionalem
`IdentifierSchemeID` (BT-60) und `CompanyID` mit optionalem `CompanyIDSchemeID`
(BT-61, benannt wie die Registernummer `CompanyID` bei Verkäufer und Käufer). Geschrieben wird `cac:PayeeParty` (UBL) bzw. `ram:PayeeTradeParty` (CII) nur, wenn eines
der Felder belegt ist. In CII steht BT-60 ohne Schema in `ram:ID`, mit Schema in `ram:GlobalID`.
Die Bankverbindung des Zahlungsempfängers kommt wie gewohnt in `PaymentTypes`, eine SEPA-Gläubiger-ID
(BT-90) in `AccountingSupplierParty.BankAssignedCreditorIdentifier`, nicht in `PayeeParty`. Beim Lesen
landet eine `cac:PayeeParty/cac:PartyIdentification/cbc:ID` mit `schemeID="SEPA"` dort.
Beispiel: `TInvoiceTestCases.Zahlungsempfaenger`.

### Lieferort-Kennung ohne Schema (BT-71)

`DeliveryInformation.LocationIdentifierSchemeID` steht nach `Clear` auf `0088` (GLN). Für eine
Kennung, die zu keinem Schema gehört (z.B. eine interne Lieferstellennummer), das Schema leeren:
UBL schreibt dann `cac:DeliveryLocation/cbc:ID` ohne `schemeID`, CII `ram:ShipToTradeParty/ram:ID`
statt `ram:GlobalID`. Beim Lesen liefert eine Kennung ohne Schema ein leeres Schema, nicht `0088`.
Beispiel: `TInvoiceTestCases.LieferortOhneSchema`.

### Kontakt des Verkäufers ohne Telefon oder E-Mail (BG-6)

Unter XRechnung sind Name, Telefon und E-Mail des Verkäuferkontakts Pflicht (BR-DE-5/6/7); die
Bibliothek schreibt sie dort immer. In ZUGFeRD/Factur-X und Peppol sind sie optional: Leere Felder
(`ContactName`, `ContactTelephone`, `ContactElectronicMail`) werden dann weggelassen, sind alle
drei leer, entfällt der Kontakt ganz (vorher entstanden leere Elemente). Peppol verlangt Telefon
und E-Mail trotzdem, wenn Verkäufer und Käufer in Deutschland sitzen (DE-R-006/007).
Beispiel: `TInvoiceTestCases.KontaktVerkaeuferOhneTelefonEmail`.

### Mengeneinheiten außerhalb von TInvoiceUnitCode (BT-130, BT-150)

`TInvoiceUnitCode` kennt nur eine Auswahl der Einheiten aus UN/ECE Rec 20 und Rec 21. Für jede
andere Einheit (z.B. `E48` service unit, `XBX` box) gibt es `TInvoiceLine.UnitCodeText` und
`TInvoiceLine.BaseQuantityUnitCodeText`: Ist der Text gesetzt, wird er statt des Enum-Werts
geschrieben; der Enum-Wert darf dann `iuc_None` bleiben. Die Bibliothek prüft den Code nicht
gegen die Codeliste (BR-CL-23).

Beim Lesen landet ein Code, den `TInvoiceUnitCode` nicht kennt, in diesen Feldern; `UnitCode`
bzw. `BaseQuantityUnitCode` ist dann wie bisher `iuc_one` (C62). Wer eingehende Rechnungen
auswertet, sollte daher zuerst den Text prüfen. Beim Weiterverarbeiten gilt: Der Text hat
Vorrang, wer die Einheit über das Enum ändern will, muss den Text leeren.
Beispiel: `TInvoiceTestCases.MengeneinheitAlsText`.

### Menge und Einzelpreise mit vielen Nachkommastellen

Menge (BT-129) und Einzelpreise (BT-146, BT-147, BT-148) sind `double` und werden ohne feste
Stellenzahl geschrieben: höchstens 15 signifikante Stellen, Nullen am Ende gekürzt, mindestens 4
Stellen bei der Menge und 2 bzw. 4 beim Preis (`0.175` → `0.1750`, `0.012345678` → `0.012345678`).
Beträge wie BT-131 und alle Summen bleiben bei 2 Nachkommastellen.

Bis Issue #102 waren die Preisfelder `Currency` und rundeten schon bei der Zuweisung auf 4 Stellen.
Das macht die Bibliothek nicht mehr: `NetPriceAmount := 100/1.19` ergibt jetzt `84.0336134453782`.
Wer Brutto, Rabatt und Netto selbst berechnet, rundet alle drei vor der Zuweisung auf dieselbe
Stellenzahl, damit Brutto − Rabatt = Netto auch im geschriebenen Text aufgeht.
Beispiel: `TInvoiceTestCases.MengeEinzelpreisNachkommastellen`.

## Rechnung lesen

Derselbe Aufruf nimmt XML und PDF entgegen; erst der letzte Parameter erlaubt den PDF-Weg:

```delphi
var
  inv : TInvoice;
  error : String;
begin
  inv := TInvoice.Create;
  try
    if TXRechnungInvoiceAdapter.LoadFromFile(inv,'rechnung.pdf',error,true) then
      //gelesen - egal ob XML oder ZUGFeRD-/Factur-X-PDF
  finally
    inv.Free;
  end;
```

Dazu passend gibt es `LoadFromStream`, `LoadFromXMLStr` sowie
`TXRechnungValidationHelper.GetXRechnungVersion`, das ein Format erkennt, bevor man es einliest.

Ausdrücklich aus einem PDF liest `LoadFromPdfFile` / `LoadFromPdfStream` – sie liefern zusätzlich den
Namen des Anhangs (`factur-x.xml`, `xrechnung.xml`, `ZUGFeRD-invoice.xml`, …). Sämtliche Anhänge eines
PDFs, auch Beilagen nach BG-24, bekommt man über `TXRechnungPdfExtractor.ExtractAllFromFile`. Die
Extraktion ist vollständig in Pascal geschrieben: eigener PDF-Objektparser mit xref-, XRef- und
Object-Streams. Verschlüsselte PDFs mit leerem Benutzerpasswort (reines Berechtigungspasswort) werden
gelesen; AES-verschlüsselte und passwortgeschützte PDFs werden gemeldet, nicht geraten. Details unter
[Tests/PdfExtract/README.md](Tests/PdfExtract/README.md).

## Validierung und Visualisierung

Im Verzeichnis [Distribution/](Distribution/) richtet `installtools.ps1` die Werkzeuge ein: den
KoSIT-Validator mit den Konfigurationen für XRechnung, Peppol BIS und ZUGFeRD, dazu Saxon, eine JRE,
Apache FOP, Mustang und beide Visualisierungen – die der KoSIT (HTML und PDF, deutsch) und das
offizielle OpenPEPPOL-Stylesheet für Peppol BIS Billing 3.0. Angesprochen werden sie über
[intf.XRechnungValidationHelperJava.pas](intf.XRechnungValidationHelperJava.pas); Einzelheiten stehen
in [Distribution/README.md](Distribution/README.md).

## Beispiele und Tests

- [Samples/](Samples/) – VCL-Demo zum Erzeugen, Validieren und Visualisieren. Die Testfälle in
  `XRechnungUnit2TestCases.pas` decken vom Minimalbeispiel bis zu Skonto, Differenzbesteuerung und
  Reverse-Charge alles ab, was die Bibliothek kann.
- [ValidXMLExamples/](ValidXMLExamples/) – 142 aus diesen Testfällen erzeugte Rechnungen, alle gegen
  den KoSIT-Validator geprüft (Schema, Schematron, Acceptance).
- [Tests/FreePascal/](Tests/FreePascal/) – Schreib-Parität und Lese-Roundtrip unter FreePascal gegen
  dieselben 142 Dateien.
- [Tests/PdfExtract/](Tests/PdfExtract/) – Test der PDF-Anhangsextraktion unter Delphi und FreePascal.
- [Tests/ZUGFeRDAdapter/](Tests/ZUGFeRDAdapter/) – Test des optionalen ZUGFeRD-Lesepfads
  (`ZUGFeRD_Support`, Delphi Win32/Win64): Zahlungsbedingungen, Zahlungsempfänger, Nachkommastellen,
  Mengeneinheiten als Text.

## Sicherheit und Cyber Resilience Act / Security and Cyber Resilience Act

**Deutsch:** Hinweise zu vertraulichen Schwachstellenmeldungen und zum dokumentierten Supportstand
stehen in [SECURITY.md](SECURITY.md#deutsch). Die [CRA-Dokumentation](Documentation/Cyber-Resilience-Act.md#deutsch)
beschreibt die Einordnung, Komponenten und Vorbereitungsschritte für Hersteller, die diese Bibliothek
einsetzen. Die Konformität erzeugter Rechnungen mit einem Rechnungsformat ist kein Nachweis der
CRA-Konformität der Bibliothek oder der Anwendung.

**English:** See [SECURITY.md](SECURITY.md#english) for private vulnerability reporting and the
documented support status. The [CRA documentation](Documentation/Cyber-Resilience-Act.md#english)
describes the context, components and preparation steps for manufacturers integrating this library.
Conformance of generated invoices to an invoice format does not demonstrate CRA compliance of the
library or the application.

## Weitere Themen

- [Kennungen der Parteien (BT-29 / BT-46)](Documentation/Parteikennungen-BT-29-BT-46.md) – wann eine
  Kreditor-Nummer und wann eine GLN geschrieben wird, und warum in UBL nur eine von beiden ankommt.
  **Enthält einen Migrationshinweis für Anwendungen bis Version 3.0.2.7.**
- [Unterpositionen](Documentation/Unterpositionen.md) – welche Formate sie kennen, mehrere Ebenen,
  Summenregeln, negative Werte und Abschläge, Unterschiede zwischen den Versionen.
- [Rohstoff- und Metallzuschläge](Documentation/Metallzuschlag.md) – Kupfer, Messing, Silber und
  andere Rohstoffe aus Datanorm oder IDS als Positionszuschlag mit nachrechenbarer Grundlage.
- [Optionaler ZUGFeRD-Lesepfad](Documentation/ZUGFeRD-Support.md) – Anbindung von
  [ZUGFeRD-for-Delphi](https://github.com/LandrixSoftware/ZUGFeRD-for-Delphi) über den Schalter
  `ZUGFeRD_Support`, um an Profil-Inhalte jenseits des XRechnungs-Modells zu kommen.

## Weiterführende Links

- [Peppol BIS Billing 3.0 – UBL-Syntax](https://docs.peppol.eu/poacc/billing/3.0/syntax/ubl-invoice)
- [xeinkauf.de – XRechnung-Versionen und Bundles](https://xeinkauf.de/xrechnung/versionen-und-bundles/)
- [KoSIT auf GitHub – Validator, Konfiguration, Visualisierung](https://github.com/itplr-kosit)
- [GEFEG-Profilbrowser – CII / Factur-X](https://portal3.gefeg.com/invoice/tthome/index/617afdc4-623f-44e0-a05b-5b878840e508)
- Online validieren: [ecosio](https://ecosio.com/de/peppol-und-xml-dokumente-online-validieren/) · [portinvoice](https://www.portinvoice.com/) · [valitool](https://valitool.org/) · [XML Invoice Converter](https://xmlinvoiceconverter.com/de/xrechnung-validator/)

## Lizenz / License

english version below

Die Bibliothek "XRechnung-for-Delphi" unterliegt eine Doppellizenz. Sie können sie kostenlos und
 ohne Einschränkungen unter der [GPL v3.0](https://www.gnu.org/licenses/gpl-3.0.en.html) verwenden, oder Sie erwerben
eine Lizenz zur kommerziellen Nutzung unter der [Landrix Software Commercial License](commercial.license.md)

Eine kommerzielle Lizenz gewährt Ihnen das Recht, XRechnung-for-Delphi 
in Ihren eigenen Anwendungen zu verwenden. Lizenzfrei und ohne Verpflichtung zur 
Offenlegung Ihres Quellcodes oder Änderungen an die Landrix Software oder einer anderen Partei. 
Eine kommerzielle Lizenz gilt auf Dauer und berechtigt Sie kostenlos zu allen zukünftigen Updates.

Jede Firma, die Anwendungen mit der Bibliothek XRechnung-for-Delphi entwickelt, benötigt eine Lizenz.
Die Kosten dafür betragen 950,00 EUR zzgl. MwSt. pro Firma.

Die kommerzielle Lizenz gilt für XRechnung-for-Delphi und
[EInvoice-for-Pascal](https://github.com/LandrixSoftware/EInvoice-for-Pascal), die Nachfolgebibliothek für
XRechnung, ZUGFeRD / Factur-X und Peppol, gemeinsam: Firmen mit einer kommerziellen Lizenz für eine der beiden
Bibliotheken dürfen auch die andere ohne weitere Zahlung verwenden.

Bitte senden Sie eine E-Mail an info@landrix.de, um eine Rechnung mit den Zahlungsinformationen anzufordern.

Support- und Erweiterungsanfragen von lizensierten Benutzern werden bevorzugt behandelt. 
Neue Entwicklungen können abhängig von der für die Implementierung erforderlichen Zeit zusätzliche Kosten verursachen.

english version

The "XRechnung-for-Delphi" library is dual-licensed. You may choose to use it under the restrictions of 
the [GPL v3.0](https://www.gnu.org/licenses/gpl-3.0.en.html) at no cost to you, or you may purchase 
for user under the [Landrix Software Commercial License](./commercial.license.md)

A commercial licence grants you the right to use XRechnung-for-Delphi in your own applications, 
royalty free, and without any requirement to disclose your source code nor any modifications to
Landrix Software to any other party. A commercial licence lasts into perpetuity, and 
entitles you to all future updates, free of charge.

A commercial licence is sold per company developing applications that use XRechnung-for-Delphi. 
The cost is 950,00 EUR plus VAT per company.

The commercial licence covers XRechnung-for-Delphi and
[EInvoice-for-Pascal](https://github.com/LandrixSoftware/EInvoice-for-Pascal), the successor library for
XRechnung, ZUGFeRD / Factur-X and Peppol, together: companies holding a commercial licence for either library may
also use the other one without further payment.

Please send an e-mail to info@landrix.de to request an invoice which will contain the bank details.

Support and enhancement requests submitted by users that pay for 
support will be prioritised. New developments may incur additional costs depending on time required for implementation.

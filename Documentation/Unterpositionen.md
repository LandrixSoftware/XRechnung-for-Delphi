# Unterpositionen (Titel, Positionsgruppen, Stücklisten)

Unterpositionen hängen an `TInvoiceLine.SubInvoiceLines` und lassen sich beliebig tief schachteln,
etwa Position → Modul → Modulbestandteil. Ob und wie sie in der Rechnung ankommen, hängt vom Format ab.

## Welche Formate Unterpositionen kennen

| Format | Unterpositionen | Abbildung | Was in die Summe der Positionen (BT-106) zählt |
|---|---|---|---|
| XRechnung UBL | ja (XRechnung-Extension) | `cac:SubInvoiceLine`, geschachtelt | nur die Positionen der obersten Ebene |
| Peppol BIS Billing 3.0 | ja | `cac:SubInvoiceLine`, geschachtelt | nur die Positionen der obersten Ebene |
| ZUGFeRD/Factur-X EXTENDED | ja | flache Positionen mit `ParentLineID` (BT-X-304) und Untertyp (BT-X-8) | nur die `DETAIL`-Positionen |
| ZUGFeRD/Factur-X EN16931 | nein | – | – |
| XRechnung CII | nein | – | – |

Die Norm EN 16931 kennt keine Unterpositionen. Möglich sind sie nur in Formaten, die über die Norm
hinausgehen: auf der CII-Seite im Profil EXTENDED, auf der UBL-Seite über die XRechnung-Extension.
Für EN16931 und XRechnung CII lehnt die Bibliothek sie ab. `ConsistencyCheck` meldet dann
`ccSubInvoiceLinesNotSupported` (11), der Schreibcode wirft eine Exception.

In XRechnung UBL deklariert die Bibliothek die Extension automatisch in der `CustomizationID`, sobald
Unterpositionen vorkommen (`…#conformant#urn:xeinkauf.de:kosit:extension:xrechnung_3.0`). Eine
UBL-Gutschrift (`CreditNote`) kann keine Unterpositionen enthalten, sie werden dort nicht geschrieben.

## Mehrere Ebenen

Alle Formate mit Unterpositionen erlauben mehrere Ebenen. In EXTENDED zeigt eine Unterposition mit
`ParentLineID` auf eine Position, die selbst wieder eine Unterposition sein kann. In UBL steckt
`cac:SubInvoiceLine` in `cac:SubInvoiceLine`. Die Bibliothek schreibt und liest beides rekursiv.

## Regeln, die eine Kalkulation einhalten muss

**Jede Ebene trägt eigene, absolute Mengen und Beträge.** Mengen werden nicht vererbt. Steht ein
Modul mit der Menge 2 in der Rechnung, tragen seine Bestandteile die doppelte Menge und den doppelten
Betrag. Die Rechnung „Hauptmenge × Kindmenge“ führt die Anwendung vor dem Schreiben selbst aus.

**Der Betrag einer Oberposition ist die Summe ihrer direkten Unterpositionen**, auf jeder Ebene
centgenau. In EXTENDED prüft das die Regel BR-FXEXT-08 (Summe der `DETAIL`- und `GROUP`-Zeilen der
nächsttieferen Ebene). `ConsistencyCheck` rechnet mit den geschriebenen Centbeträgen nach und meldet
sonst `ccSubInvoiceLineAmountMismatch` (12). Ein Rundungscent auf einer Ebene genügt für eine
Ablehnung.

**Positionsnummern sind in der ganzen Rechnung eindeutig.** In EXTENDED verweist `ParentLineID` auf
die Nummer der Oberposition. Hierarchische Nummern wie `01`, `01.01`, `01.01.01` sind die einfachste
Lösung. Fortlaufende Nummern, die unter jeder Gruppe wieder bei 1 beginnen, funktionieren nicht.

**Jede Unterposition ist eine vollständige Position**, mit Menge, Einheit, Nettopreis, Betrag und
Steuerkategorie.

## Untertypen in EXTENDED (BT-X-8)

| Wert | Bedeutung | Zählt in BT-106 |
|---|---|---|
| `ilsrc_Detail` | reguläre Position | ja |
| `ilsrc_Group` | Zwischensumme über ihre Unterpositionen | nein |
| `ilsrc_Information` | reine Information, z. B. „Montage im Preis enthalten“ | nein |

Bleibt `LineStatusReasonCode` auf `ilsrc_None`, leitet die Bibliothek den Wert aus der Struktur ab:
Eine Position mit Unterpositionen wird `GROUP`, eine Unterposition `DETAIL`. Eine `GROUP`-Zeile darf
ohne Steuerkategorie bleiben (`idtfcc_None`). Das ist die sichere Wahl, weil die Schematron-Regeln zur
Steueraufschlüsselung die Kategorie jeder Zeile auswerten, also auch die von Zwischensummen.

## Negative Werte, Abschläge, Kalkulationsdifferenzen

Negative **Preise** sind in allen Formaten verboten: BR-27 für den Nettopreis (BT-146), BR-28 für den
Bruttopreis (BT-148). Das gilt auch in EXTENDED und in der XRechnung-Extension.

Ein negativer **Positionsbetrag** (BT-131) ist dagegen erlaubt. Ein Abschlag, etwa die Differenz
zwischen Katalogpreis und kalkuliertem Modulpreis, wird deshalb als eigene Unterposition mit
**negativer Menge und positivem Preis** geschrieben:

```delphi
//Kalkulationsdifferenz: Menge -1, Preis 2372.90, Betrag -2372.90
with modul.SubInvoiceLines.AddInvoiceLine do
begin
  ID := '01.01.06';
  Name := 'Kalkulationsdifferenz zum Katalogpreis';
  Quantity := -1;
  UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc);
  TaxPercent := 19.0;
  TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
  GrossPriceAmount := 2372.90;
  NetPriceAmount := 2372.90;
  LineAmount := -2372.90;
end;
```

Die Zeile ist in EXTENDED eine `DETAIL`-Position und zählt wie jede andere in die Summe ihrer Gruppe.

Gleichwertige Alternativen, die ohne negative Menge auskommen:

- ein Nachlass auf den Bruttopreis (`DiscountOnTheGrossPrice`, BT-147), wenn der Abschlag zu genau
  einer Position gehört;
- ein Positionsabschlag (`AllowanceCharges` der Position, BG-27).

## Beispiel

Der Testfall `TInvoiceTestCases.UnterpositionenMehrstufig` in `Samples/XRechnungUnit2TestCases.pas`
bildet eine Kalkulation über drei Ebenen ab:

```
01        Waschrinne                    1 x 5.838,10 =  5.838,10   GROUP
01.01       Modul 999                   1 x 1.912,80 =  1.912,80   GROUP
01.01.01      Einfachkante              1 x 1.255,70 =  1.255,70
01.01.02      Schuerze buendig          1 x   556,95 =    556,95
01.01.03      Waschbecken               1 x 2.429,05 =  2.429,05
01.01.04      Unterbau                  1 x     0,00 =      0,00
01.01.05      Bohrung                   2 x    22,00 =     44,00
01.01.06      Kalkulationsdifferenz    -1 x 2.372,90 = -2.372,90
01.02       Modul 999                   2 x 1.912,80 =  3.825,60   GROUP
01.02.01      Einfachkante              2 x 1.255,70 =  2.511,40
              … (Bestandteile mit doppelter Menge)
01.02.06      Kalkulationsdifferenz    -2 x 2.372,90 = -4.745,80
01.03       Konsole verzinkt 400 mm     3 x    12,50 =     37,50
01.04       Konsole verzinkt 550 mm     3 x    14,80 =     44,40
01.05       Aluwinkel                   2 x     8,90 =     17,80
02        Verpackung/Transport          1 x   150,00 =    150,00
```

Summe der Positionen: 5.988,10 EUR, in UBL über die Positionen `01` und `02`, in EXTENDED über alle
`DETAIL`-Zeilen. Die erzeugten Dateien liegen unter `ValidXMLExamples/UnterpositionenMehrstufig-*.xml`:

| Datei | KoSIT-Validator |
|---|---|
| `UnterpositionenMehrstufig-ubl-30x.xml` | ACCEPTABLE, Warnung UBL-CR-646 (siehe unten) |
| `UnterpositionenMehrstufig-ciiextended-25.xml` | ACCEPTABLE, ohne Befund |
| `UnterpositionenMehrstufig-ubl-peppol.xml` | Bericht „accept“, Warnung UBL-CR-646 |

Ein einfacheres Beispiel mit zwei Ebenen ist `TitelPositionsgruppen` bzw.
`TitelPositionsgruppenExtended` (mit `GROUP` ohne Steuerkategorie und einer `INFORMATION`-Zeile).

## Hinweise zur Validierung

- **UBL-CR-646** („A UBL invoice should not include the InvoiceLine SubInvoiceLine“) ist eine
  Warnung aus den EN16931-Regeln für UBL. Sie erscheint bei jeder Rechnung mit Unterpositionen, weil
  die Norm sie nicht kennt, und verhindert die Annahme nicht.
- Beim Peppol-Szenario meldet die Kommandozeilen-Zusammenfassung des KoSIT-Validators bei dieser
  Warnung trotzdem `REJECT`, der Prüfbericht selbst bewertet die Datei mit „accept“.
- Unterpositionen sind ein Format-Feature, kein Verarbeitungsversprechen. Ob die Software des
  Empfängers die Hierarchie anzeigt oder nur die oberste Ebene verbucht, entscheidet der Empfänger.

## Lesen

Beim Einlesen baut die Bibliothek die Hierarchie wieder auf: aus der Schachtelung in UBL, aus
`ParentLineID` in EXTENDED. Der Untertyp wird übernommen. Eine CII-Oberposition ohne Untertyp gilt
wie im Schematron als `DETAIL`. Eine `GROUP`-Zeile ohne Betrag bekommt die Summe ihrer
Unterpositionen.

## Versionen

| Version | Stand |
|---|---|
| bis 3.0.2.7 | Unterpositionen in XRechnung UBL schreiben. Die Extension wird bei jeder Rechnung mit Positionen deklariert, auch ohne Extension-Inhalte. In CII nicht unterstützt. |
| 3.0.2.8 | Unterpositionen in ZUGFeRD/Factur-X EXTENDED (schreiben und lesen), Untertypen BT-X-8. Die Extension wird in UBL nur noch bei tatsächlichen Extension-Inhalten deklariert. |
| nach 3.0.2.8 | Lesen von UBL-Unterpositionen ab drei Ebenen korrigiert: Vorher wurden Unterpositionen der dritten Ebene zusätzlich bei der Oberposition eingelesen. Angaben auf Positionsebene (Hinweis, Leistungszeitraum, Preisnachlass usw.) werden nur noch aus der Position selbst gelesen, nicht aus ihren Unterpositionen. |

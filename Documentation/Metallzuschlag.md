# Rohstoff- und Metallzuschläge (Kupfer, Messing, Silber …)

Elektro- und SHK-Betriebe berechnen viele Artikel zu einem Grundpreis, der den Rohstoff nur zu einer
festen Basisnotierung enthält (etwa Kupferbasis 150 €/100 kg), und schlagen die Differenz zur
Tagesnotierung auf: Kabel und Leitungen nach Kupferzahl, Kupferrohr, Messingarmaturen, Silberlot.
Dieses Dokument zeigt, wie so ein Zuschlag in einer E-Rechnung ankommt, sodass der Empfänger ihn
maschinell lesen und nachrechnen kann.

Beispiel: `TInvoiceTestCases.Metallzuschlag`, Dateien `ValidXMLExamples/Metallzuschlag-*.xml`
(XRechnung UBL und CII, ZUGFeRD EN16931 und EXTENDED, Peppol), alle gegen den KoSIT-Validator
geprüft.

## Woher die Daten kommen

**Datanorm.** Der Großhandel liefert die Rohstoffangaben je Artikel mit:

- im **B-Satz** (Datanorm 4) das Kupfergewicht, bezogen auf die Mengeneinheiten, die der
  Kupfergewichtsmerker angibt (z. B. je 100 oder je 1000), und die Kupferkennzahl, also die im
  Grundpreis schon enthaltene Basisnotierung;
- im **Z-Satz** (Datanorm 4 und 5) Rohstoff-Zu- und -Abschlagssätze für weitere Rohstoffe, jeweils
  mit Rohstoffmerker, Gewicht und Bezugspreisbasis.

Rohstoffmerker in Datanorm:

| Merker | Rohstoff | Merker | Rohstoff | Merker | Rohstoff |
|---|---|---|---|---|---|
| `AL` | Aluminium | `CU` | Kupfer | `PL` | Platin |
| `PB` | Blei | `MG` | Magnesium | `AG` | Silber |
| `CR` | Chrom | `MS` | Messing | `W` | Wolfram |
| `AU` | Gold | `NI` | Nickel | `ZN` | Zink |
| `GM` | Gummi | `CD` | Cadmium | `SN` | Zinn |

Die Tagesnotierung (für Kupfer die Kupfernotierung, die der Lieferant zugrunde legt) gilt am Liefer-
oder Rechnungstag und kommt nicht aus dem Artikelstamm.

**IDS.** Über die IDS-Schnittstelle übernimmt der Betrieb Artikel und Preise aus dem Warenkorb des
Großhändlers. Ob dieser Preis den Rohstoffzuschlag schon enthält oder ihn getrennt ausweist, hängt
vom Großhändler ab. Enthält er ihn, darf er in der Rechnung nicht noch einmal aufgeschlagen werden;
weist er ihn getrennt aus, wird er wie unten als eigener Zuschlag übernommen.

## Drei Möglichkeiten

| Variante | Abbildung | Maschinell lesbar | Bewertung |
|---|---|---|---|
| A | Zuschlag im Nettopreis, Hinweis im Text der Position | nein | immer gültig, aber der Empfänger sieht nur einen Preis |
| **B** | **Positionszuschlag (BG-28), Berechnungsgrundlage als Artikelattribute (BG-32)** | **ja** | **empfohlen** |
| C | eigene Rechnungsposition „Metallzuschlag“ | teilweise | einfach, verliert aber die Zuordnung zum Artikel |

Über die Preisdetails (BT-147/BT-148) geht es nicht: EN 16931 kennt dort nur Abschläge vom
Bruttopreis, keine Zuschläge.

## Variante B im Einzelnen

**Grundpreis.** `NetPriceAmount` ist der Grundpreis aus dem Artikelstamm. Er enthält den Rohstoff zur
Basisnotierung, aber nicht die Differenz zur Tagesnotierung. Ist die Basis 0 (häufig bei
Edelmetallen), enthält er keinen Rohstoff.

**Zuschlag.** Ein Eintrag in `TInvoiceLine.AllowanceCharges` mit `ChargeIndicator := true`, dem Grund
als Text (`Reason`, BT-144, z. B. „Metallzuschlag Kupfer (CU)“) und dem Betrag (`Amount`, BT-141, zwei
Nachkommastellen):

    Zuschlag = Rohstoffgewicht × (Tagesnotierung − Basisnotierung)

auf den Cent gerundet. Ist die Basis 0, ist das der ganze Rohstoffwert.

**Kein Code.** Die Codeliste für Zuschlagsgründe (UNTDID 7161) hat keinen Code für Metall- oder
Rohstoffzuschläge. Der Grund als Text genügt (BR-CO-24: Grund oder Code). Codes, die man dafür
findet, etwa `AAJ`, stehen nicht in der Liste; der KoSIT-Validator weist sie ab (BR-CL-20 in
XRechnung, FX-SCH-A-000624 in ZUGFeRD EN16931, FX-SCH-A-001139 in ZUGFeRD EXTENDED).

**Berechnungsgrundlage.** Als Artikelattribute (`ItemAttributes`, BT-160/BT-161) an der Position,
drei je Rohstoff. Der Datanorm-Rohstoffmerker steht im Namen, damit jedes Attribut seinem Zuschlag
zugeordnet bleibt, auch wenn eine Position mehrere Rohstoffe trägt; der Grund des Zuschlags nennt
denselben Merker:

| Name | Beispielwert |
|---|---|
| `Rohstoffgewicht CU` | `4,3 kg je 100 m` |
| `Rohstoffnotierung CU` | `812,34 EUR/100 kg vom 29.08.2026` |
| `Rohstoffbasis CU` | `150,00 EUR/100 kg` |

Die Werte sind Text. Wer sie automatisch auswerten will, muss das Format mit dem Empfänger
vereinbaren; ohne Vereinbarung dienen sie dem Nachvollziehen. Für weitere Rohstoffe ändern sich nur
der Grund, der Merker und die Werte.

**Positionsbetrag.** `LineAmount` (BT-131) = Menge × Grundpreis / Basismenge (BT-149) − Nachlässe +
Zuschläge der Position.

**Rabatte.** Gilt ein Rabatt nur für den Grundpreis, ist er ein eigener Positionsnachlass (BG-27) auf
den Grundbetrag; der Zuschlag bleibt ungekürzt. Ein Rabatt *auf* den Zuschlag lässt sich nicht an den
Zuschlag hängen, er ist ein weiterer Nachlass mit eigenem Text.

**Gutschrift und Storno.** In einer Gutschrift (Rechnungsart 381) bleiben Preise, Nachlässe und
Zuschläge positiv. Wer stattdessen mit negativer Menge storniert, muss Nachlass *und* Zuschlag
umkehren: Für die Kabelposition des Beispiels ergibt das −85,00 + 8,50 − 28,48 = −104,98 €; wer nur
Menge und Zuschlag umkehrt, kommt auf −121,98 €. Trägt der Nachlass Basisbetrag und Prozentsatz, muss
auch der Basisbetrag negativ werden (−85,00 × 10 % = −8,50); sonst lehnt XRechnung die Rechnung mit
PEPPOL-EN16931-R040 ab (Betrag = Basisbetrag × Prozentsatz / 100). So eine Rechnung vor dem Einsatz
mit dem Validator prüfen.

## Das Beispiel

| Pos. | Artikel | Grundbetrag | Zuschlag | Positionsbetrag |
|---|---|---|---|---|
| 1 | 100 m NYM-J 3x1,5, 10 % Rabatt auf den Grundpreis | 85,00 − 8,50 | Kupfer: 4,3 kg × (812,34 − 150,00) €/100 kg = 28,48 | 104,98 |
| 2 | 25 m Kupferrohr 15 x 1 mm | 102,50 | Kupfer: 9,775 kg × (812,34 − 150,00) €/100 kg = 64,74 | 167,24 |
| 3 | 10 Kugelhähne DN 20 Messing | 184,00 | Messing: 3,5 kg × (520,00 − 280,00) €/100 kg = 8,40 | 192,40 |
| 4 | 1 kg Silberhartlot L-Ag45 | 85,00 | Silber: 450 g × 0,95 €/g = 427,50 (Basis 0) | 512,50 |

Summe 977,12 €, 19 % USt 185,65 €, zu zahlen 1.162,77 €. Die Notierungen sind erfunden und auf den
Liefertag des Beispiels datiert.

## Was der Validator nachrechnet

Den Positionsbetrag (BT-131) prüft die Regel PEPPOL-EN16931-R120: Menge × Nettopreis / Basismenge,
plus Zuschläge, minus Nachlässe der Position. Wie streng, hängt von der Konfiguration ab; nachgestellt
mit den Beispieldateien und einem um 1,52 € zu hohen Kupferzuschlag bei unverändertem Positionsbetrag:

| Konfiguration | Ergebnis |
|---|---|
| Peppol BIS Billing | abgelehnt (R120) |
| XRechnung UBL und CII | angenommen, mit Warnung R120 |
| ZUGFeRD | angenommen, ohne Meldung |

Ein falsch gerechneter Zuschlag kann also eine gültige Rechnung ergeben; die Anwendung muss ihn
selbst richtig rechnen. Die Beispieldateien bestehen alle drei Konfigurationen ohne Meldung.

## Steuerliche Hinweise

Nur zur Einordnung, keine steuerliche Prüfung; das Beispiel zeigt den Regelsteuersatz.

- Wird das Edelmetall selbst verkauft (Feingold, Dentallegierung nach Gewicht), ist es eine eigene
  Position mit Menge in Gramm, kein Zuschlag.
- Lieferungen der Metalle aus Anlage 4 UStG zwischen Unternehmern können unter die
  Steuerschuldnerschaft des Leistungsempfängers fallen (§ 13b Abs. 2 Nr. 11 UStG, ab 5.000 € Entgelt
  je wirtschaftlichem Vorgang); dann ändert sich die Steuerkategorie der Position.
- Anlagegold ist nach § 25c UStG steuerfrei, unter bestimmten Voraussetzungen kann zur Steuerpflicht
  optiert werden.

Ob das im Einzelfall zutrifft, ist steuerlich zu klären.

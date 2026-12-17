{
Copyright (C) 2026 Landrix Software GmbH & Co. KG
Sven Harazim, info@landrix.de
Version 3.0.2

License
This file is not official part of the package XRechnung-for-Delphi.

This is provided as is, expressly without a warranty of any kind.
You use it at your own risc.
}

unit XRechnungUnit2TestCases;

{$IFDEF FPC}
  {$MODE DELPHIUNICODE}
  {$H+}
  {$codepage utf8}
{$ENDIF}

interface

//skonto zugferd
//[BR-CO-25]-Im Falle eines positiven Zahlbetrags Amount due for payment (BT-115) muss entweder das Element F�lligkeitsdatum �Payment due date� (BT-9) oder das Element Zahlungsbedingungen �Payment terms� (BT-20) vorhanden sein.

uses
  {$IFDEF FPC}
  SysUtils, Classes, StrUtils, Math,
  intf.Invoice;
  {$ELSE}
  Winapi.Windows, Winapi.Messages, System.SysUtils, System.Variants,
  System.Classes,System.IOUtils,System.Win.COMObj,System.UITypes,
  System.StrUtils,Vcl.Forms,
  intf.Invoice, System.Math;
  {$ENDIF}

type
  TInvoiceTestCases = class(TObject)
  private class var
    InvoiceIssueDate : TDate;
    InvoiceDueDate : TDate;
    InvoicePeriodStartDate : TDate;
    InvoicePeriodEndDate : TDate;
  public
    // Basisverzeichnis fuer die Beispiel-Anhaenge (attachment.pdf etc.).
    // Leer => Delphi nutzt Application.ExeName, FPC nutzt ParamStr(0).
    class var AttachmentBasePath : String;
    class function AttachmentDir : String;
  public
    class procedure Gesamtbeispiel(inv : TInvoice; Zahlungsbedingung : Integer;
                       NachlaesseZuschlaegeVerwenden, AbschlagsrechnungAbziehen,
                       AnhaengeVerwenden, LieferanschriftAusgeben : Boolean;
                       //true fuer alle CII-Ausgaben (XRechnung CII und ZUGFeRD): die
                       //EN16931-Syntaxbindung an CII D16B kennt Einschraenkungen, die es in UBL nicht gibt
                       XRechnungCII : Boolean = false);
    class procedure Kleinunternehmerregelung(inv : TInvoice);
    class procedure Paragr13b(inv : TInvoice);
    class procedure Austauschteilesteuer(inv : TInvoice);
    class procedure Differenzbesteuerung(inv : TInvoice);
    class procedure TitelPositionsgruppen(inv : TInvoice);
    class procedure TitelPositionsgruppenExtended(inv : TInvoice); //nur ZUGFeRD/Factur-X EXTENDED
    class procedure UnterpositionenMehrstufig(inv : TInvoice); //XRechnung UBL, Peppol und ZUGFeRD/Factur-X EXTENDED
    class procedure Metallzuschlag(inv : TInvoice); //Rohstoffzuschlaege (Kupfer, Messing, Silber) als Positionszuschlag
    class procedure Zahlungsempfaenger(inv : TInvoice); //BG-10 abweichender Zahlungsempfaenger (Factoring)
    class procedure LieferortOhneSchema(inv : TInvoice); //BT-71 Lieferort-Kennung ohne Schema (Diskussion #105)
    class procedure KontaktVerkaeuferOhneTelefonEmail(inv : TInvoice); //BG-6 ohne BT-42/BT-43, nur ZUGFeRD und Peppol
    class procedure MengeneinheitAlsText(inv : TInvoice); //BT-130/BT-150 Einheiten ausserhalb von TInvoiceUnitCode (PR #106)
    class procedure MinimalbeispielB2BOhneLeitwegID(inv : TInvoice);
    class procedure Rechnungskorrektur(inv : TInvoice);
    class procedure Gutschrift(inv : TInvoice);
    class procedure PreiseinheitGroesser1(inv : TInvoice);
    class procedure Lastschrift(inv : TInvoice);
    class procedure InnergemeinschaftlicheLieferungEUohneMehrwertsteuer(inv : TInvoice);
    class procedure PayPalOderAndereOnlinezahlungsdienstleister(inv : TInvoice);
    class procedure Kreditkarte(inv : TInvoice);
    class procedure LeistungszeitraumJePosition(inv : TInvoice);
    class procedure SammelrechnungLieferscheineJePosition(inv : TInvoice); //nur ZUGFeRD/Factur-X EXTENDED
    class procedure ThirdPartyPaymentBGDEX09(inv : TInvoice; //Durchlaufender Posten
                       NachlaesseZuschlaegeVerwenden : Boolean);
    class procedure VierNachkommastellen(inv : TInvoice);
    //Preiseinheit BT-149 mit mehr als 2 Nachkommastellen (0.001 m3), frueher auf 0.00 gerundet
    class procedure BasismengeNachkommastellen(inv : TInvoice);
    //Menge BT-129 und Einzelpreise BT-146/BT-148 mit mehr als 4 Nachkommastellen (#102)
    class procedure MengeEinzelpreisNachkommastellen(inv : TInvoice);
    //Elektronische Adressen BT-34/BT-49 mit frei waehlbarem Schema: unter Peppol ist
    //weder 'EM' noch ein leeres Schema zulaessig, die XRechnung-Profile ersetzen ein
    //leeres Schema dagegen weiterhin durch 'EM'
    class procedure PeppolEndpointSchemeID(inv : TInvoice;
                       const SchemeIDVerkaeufer, SchemeIDKaeufer : String);
    //Kennungen BT-29/BT-46: die Kennung wird in UBL ohne schemeID ausgegeben, eine GLN
    //gehoert in GlobalIdentifierSellerBuyer. In UBL ist je Partei nur eine Kennung zulaessig
    //(UBL-SR-16, VD-Valitool-23), in CII beim Kaeufer (CII-SR-450) - dort hat die GLN Vorrang,
    //ausser unter ZUGFeRD-Extended
    class procedure PartyIdentifierGLN(inv : TInvoice;
                       KennungVerwenden, GLNVerwenden, GlaeubigerIDVerwenden : Boolean);
  end;

implementation

{ TInvoiceTestCases }

class function TInvoiceTestCases.AttachmentDir : String;
begin
  if AttachmentBasePath <> '' then
    Result := IncludeTrailingPathDelimiter(AttachmentBasePath)
  else
    {$IFDEF FPC}
    Result := ExtractFilePath(ExtractFileDir(ExtractFileDir(ParamStr(0))));
    {$ELSE}
    Result := ExtractFilePath(ExtractFileDir(ExtractFileDir(Application.ExeName)));
    {$ENDIF}
end;

class procedure TInvoiceTestCases.Austauschteilesteuer(inv: TInvoice);
var
  suc : Boolean;
begin
  //https://www.comarch.de/produkte/datenaustausch-und-dokumentenmanagement/altteilsteuer-in-der-xrechnung/
  inv.InvoiceNumber := 'R2020-0815';
  inv.InvoiceIssueDate := TInvoiceTestCases.InvoiceIssueDate;          //Rechnungsdatum
  inv.InvoiceDueDate := TInvoiceTestCases.InvoiceDueDate;         //Faelligkeitsdatum
  inv.InvoicePeriodStartDate := TInvoiceTestCases.InvoicePeriodStartDate;
  inv.InvoicePeriodEndDate := TInvoiceTestCases.InvoicePeriodEndDate;
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CommercialInvoice; //Schlussrechnung
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := '991-01484-64'; //Leitweg-ID - wird vom Rechnungsempfaenger dem Rechnungsersteller zur Verfuegung gestellt
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Geschaeftsfuehrer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;
  with inv.Notes.AddNote do
  begin
    Content := 'Rechnung enthaelt 100 EUR (Umsatz)Steuer auf Altteile gem. Abschn. 10.5 Abs. 3 UStAE';
    SubjectCode := insc_TXD;
  end;

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  '';
  inv.AccountingSupplierParty.Address.StreetName := 'Verkaeuferstrasse 1';
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  //BT-34 Gibt die elektronische Adresse des Verkaeufers an, an die die Antwort auf eine Rechnung gesendet werden kann.
  //Aktuell nur Unterstuetzung fuer schemeID=EM ElectronicMail
  //Weitere Codes auf Anfrage
  //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:eas_4#version
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := 'Kaeuferstrasse 1';
  inv.AccountingCustomerParty.Address.City := 'Kaeuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'DE';
  //bei AccountingCustomerParty nur eine VAT von beiden
  //Die EN16931 laesst ausschliesslich die UStID zu
  inv.AccountingCustomerParty.VATCompanyID := 'DE123456788';
  //inv.AccountingCustomerParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingCustomerParty.ContactName := 'Mueller';
  inv.AccountingCustomerParty.ContactTelephone := '030 1508';
  inv.AccountingCustomerParty.ContactElectronicMail := 'mueller@kunde.de';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  inv.PaymentID := 'Verwendungszweck der Ueberweisung...R2020-0815';
  with inv.PaymentTypes.AddPaymentType do
  begin
    PaymentMeansCode := ipmc_SEPACreditTransfer; //Ueberweisung
    FinancialAccount := 'DE75512108001245126199'; //dies ist eine nicht existerende aber valide IBAN als test dummy
    FinancialAccountName := 'Fa. XY';
    //inv.PayeeFinancialInstitutionBranch := 'DEU...'; //BIC
  end;

  inv.PaymentTermsType := iptt_Net;
  inv.PaymentTermNetNote := Format('Zahlbar bis zum %s ohne Abzug.',[FormatDateTime('dd.mm.yyyy',inv.InvoiceDueDate)]);

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '01'; //Positionsnummer
    Name := 'Austauschteil'; //Kurztext
    Description := 'Langtext Austauschteil'+#13#10+'Zeile 2'+#13#10+'Zeile 3'; //Laengere Beschreibung
    Quantity := 1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    SellersItemIdentification := 'A0815'; //Artikelnummer
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 1000; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 1000; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit 0 = wird nicht ausgegeben, entspricht default = 1
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 1000;
  end;
  //10% AT-Steuer auf das Austauschteil
  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '02'; //Positionsnummer
    Name := 'Bemessungsgrundlage und Umsatzsteuer auf Altteil'; //Kurztext
    Description := 'Bemessungsgrundlage und Umsatzsteuer auf Altteil'; //Laengere Beschreibung
    Quantity := 1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 100; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 100; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit 0 = wird nicht ausgegeben, entspricht default = 1
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 100;
  end;
  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '03'; //Positionsnummer
    Name := 'Korrektur/Stornierung Bemessungsgrundlage der Umsatzsteuer auf Altteil'; //Kurztext
    Description := 'Korrektur/Stornierung Bemessungsgrundlage der Umsatzsteuer auf Altteil'; //Laengere Beschreibung
    Quantity := -1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    TaxPercent := 0.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_Z_ZeroRatedGoods;
    GrossPriceAmount := 100; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 100; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit 0 = wird nicht ausgegeben, entspricht default = 1
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := -100;
  end;
  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '04'; //Positionsnummer
    Name := 'Montage'; //Kurztext
    Description := 'Montage'; //Laengere Beschreibung
    Quantity := 1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Std',suc); //Mengeneinheit
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 500; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 500; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit 0 = wird nicht ausgegeben, entspricht default = 1
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 500;
  end;

  inv.TaxAmountTotal := 304.00; //Summe der gesamten MwSt
  //2 MwSt-Saetze
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    TaxExemptionReason := '';
    TaxableAmount := 1000.00+100.00+500.00;
    TaxAmount     := 190.00 +19.00 +95.00;
  end;
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 0.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_Z_ZeroRatedGoods;
    TaxExemptionReason := '';
    TaxableAmount := -100.0;
    TaxAmount := 0.0;
  end;

  inv.LineAmount := 1000.00+100.00-100.00+500.00;         //Summe
  inv.TaxExclusiveAmount := 1000.00+100.00-100.00+500.00; //Summe ohne MwSt
  inv.TaxInclusiveAmount := inv.TaxExclusiveAmount + 190.00 +19.00 +95.00; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 1804.00;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.Differenzbesteuerung(inv: TInvoice);
var
  suc : Boolean;
begin
  //Das Beispiel fuer eine Differenzbesteuerung ist ein Vorschlag und wurde offiziell nicht validiert.
  //https://www.comarch.de/produkte/datenaustausch-und-dokumentenmanagement/altteilsteuer-in-der-xrechnung/
  inv.InvoiceNumber := 'R2020-0815';
  inv.InvoiceIssueDate := TInvoiceTestCases.InvoiceIssueDate;          //Rechnungsdatum
  inv.InvoiceDueDate := TInvoiceTestCases.InvoiceDueDate;         //Faelligkeitsdatum
  inv.InvoicePeriodStartDate := TInvoiceTestCases.InvoicePeriodStartDate;
  inv.InvoicePeriodEndDate := TInvoiceTestCases.InvoicePeriodEndDate;
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CommercialInvoice; //Schlussrechnung
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := '991-01484-64'; //Leitweg-ID - wird vom Rechnungsempfaenger dem Rechnungsersteller zur Verfuegung gestellt
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Geschaeftsfuehrer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;
  with inv.Notes.AddNote do
  begin
    Content := 'Das Fahrzeug/der Artikel ist differenzbesteuert nach Paragraph 25a UStG Sonderregelung fuer Gebrauchtgegenstaende';
    SubjectCode := insc_TXD;
  end;

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  '';
  inv.AccountingSupplierParty.Address.StreetName := 'Verkaeuferstrasse 1';
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  //BT-34 Gibt die elektronische Adresse des Verkaeufers an, an die die Antwort auf eine Rechnung gesendet werden kann.
  //Aktuell nur Unterstuetzung fuer schemeID=EM ElectronicMail
  //Weitere Codes auf Anfrage
  //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:eas_4#version
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := 'Kaeuferstrasse 1';
  inv.AccountingCustomerParty.Address.City := 'Kaeuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'DE';
  //bei AccountingCustomerParty nur eine VAT von beiden
  //Die EN16931 laesst ausschliesslich die UStID zu
  inv.AccountingCustomerParty.VATCompanyID := 'DE123456788';
  //inv.AccountingCustomerParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingCustomerParty.ContactName := 'Mueller';
  inv.AccountingCustomerParty.ContactTelephone := '030 1508';
  inv.AccountingCustomerParty.ContactElectronicMail := 'mueller@kunde.de';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  inv.PaymentID := 'Verwendungszweck der Ueberweisung...R2020-0815';
  with inv.PaymentTypes.AddPaymentType do
  begin
    PaymentMeansCode := ipmc_SEPACreditTransfer; //Ueberweisung
    FinancialAccount := 'DE75512108001245126199'; //dies ist eine nicht existerende aber valide IBAN als test dummy
    FinancialAccountName := 'Fa. XY';
  end;

  inv.PaymentTermsType := iptt_Net;
  inv.PaymentTermNetNote := Format('Zahlbar bis zum %s ohne Abzug.',[FormatDateTime('dd.mm.yyyy',inv.InvoiceDueDate)]);

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '01'; //Positionsnummer
    Name := 'Fahrzeug mit Differenzbesteuerung'; //Kurztext
    Description := 'Fahrzeug mit Differenzbesteuerung'+#13#10+'Einkauf 4000,00 EUR'+#13#10+
                   'Marge 840,34 EUR'+#13#10+
                   'Verkauf Brutto 5000,00 EUR'+#13#10+
                   'Enthaltene MwSt. 159,66'; //Laengere Beschreibung
    Quantity := 1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    TaxPercent := 0.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_E_ExemptFromTax;
    TaxExemptionReason := 'Differenzbesteuerung'; //!! Muss gleich TaxExemptionReason unten sein in ZUGFeRD Extented
    GrossPriceAmount := 5000; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 5000; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit 0 = wird nicht ausgegeben, entspricht default = 1
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 5000;
  end;

  inv.TaxAmountTotal := 0.00; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 0.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_E_ExemptFromTax;
    TaxExemptionReason := 'Differenzbesteuerung';
    TaxableAmount := 5000.00;
    TaxAmount     := 00.00;
  end;

  inv.LineAmount := 5000.00;         //Summe
  inv.TaxExclusiveAmount := 5000.00; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 5000.00; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 5000.00;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.Gesamtbeispiel(inv: TInvoice;
  Zahlungsbedingung: Integer; NachlaesseZuschlaegeVerwenden,
  AbschlagsrechnungAbziehen, AnhaengeVerwenden,
  LieferanschriftAusgeben: Boolean; XRechnungCII : Boolean = false);
var
  suc : Boolean;
begin
  inv.InvoiceNumber := 'R2020-0815';
  inv.InvoiceIssueDate := TInvoiceTestCases.InvoiceIssueDate;          //Rechnungsdatum
  inv.InvoiceDueDate := TInvoiceTestCases.InvoiceDueDate;         //Faelligkeitsdatum
  inv.InvoicePeriodStartDate := TInvoiceTestCases.InvoicePeriodStartDate; //Leistungs-/Lieferzeitpunkt Beginn
  inv.InvoicePeriodEndDate := TInvoiceTestCases.InvoicePeriodEndDate;    //Leistungs-/Lieferzeitpunkt Ende
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CommercialInvoice; //Schlussrechnung
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := '991-01484-64'; //Leitweg-ID - wird vom Rechnungsempfaenger dem Rechnungsersteller zur Verfuegung gestellt
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Geschäftsführer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;
  inv.PurchaseOrderReference := 'B0815'; //Bestell-Nr. optional
  inv.SellerOrderReference := 'A0815';
  inv.ProjectReference := 'PR456789';
  inv.ReceiptDocumentReference := 'RDR456789';
  inv.ContractDocumentReference := 'V876543210';
  inv.DeliveryReceiptNumber := 'Versandanzeige123'; //BT-16 ist die Versandanzeige, nicht der Lieferschein
  inv.DeliveryReceiptDate := inv.InvoiceIssueDate-5;
  inv.DeliveryReceiptNumberExtended := 'Lieferschein123'; //Falls man es benötigt unter ZUGFeRD-Extended
  inv.DeliveryReceiptDateExtended := inv.InvoiceIssueDate-5; //Falls man es benötigt unter ZUGFeRD-Extended
  inv.BuyerAccountingReference := '1234';

  inv.AccountingSupplierParty.Name := 'Verkäufername'; //wenn von RegistrationName abweichend
  inv.AccountingSupplierParty.RegistrationName := 'VerkäuferRegistrationName'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  '';
  inv.AccountingSupplierParty.Address.StreetName := 'Verkäuferstraße 1';
  inv.AccountingSupplierParty.Address.AdditionalStreetName := 'Hinterhaus'; //optional
  inv.AccountingSupplierParty.Address.City := 'Verkäuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountrySubentity := 'Sachsen';     //optional
  inv.AccountingSupplierParty.Address.AddressLine := 'Gate 64';  //optional
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  //BT-34 Gibt die elektronische Adresse des Verkaeufers an, an die die Antwort auf eine Rechnung gesendet werden kann.
  //Aktuell nur Unterstuetzung fuer schemeID=EM ElectronicMail
  //Weitere Codes auf Anfrage
  //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:eas_4#version
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Käufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := 'Käuferstraße 1';
  inv.AccountingCustomerParty.Address.City := 'Käuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'DE';
  //bei AccountingCustomerParty nur eine VAT von beiden
  //Die EN16931 laesst ausschliesslich die UStID zu
  inv.AccountingCustomerParty.VATCompanyID := 'DE123456788';
  //inv.AccountingCustomerParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingCustomerParty.ContactName := 'Müller';
  inv.AccountingCustomerParty.ContactTelephone := '030 1508';
  inv.AccountingCustomerParty.ContactElectronicMail := 'mueller@kunde.de';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //Eine Gruppe von Informationselementen, die Informationen ueber die Anschrift liefern, an die
  //die Waren geliefert oder an der die Dienstleistungen erbracht werden. Die Gruppe ist nur zu
  //verwenden, wenn die Lieferanschrift von der Erwerberanschrift abweicht. Wenn die Waren
  //abgeholt werden, ist die Abholadresse die Lieferadresse. Eine vollstaendige gueltige Anschrift
  //ist anzugeben.
  if LieferanschriftAusgeben then
  begin
    inv.DeliveryInformation.Name := 'Firma die es bekommt';
    inv.DeliveryInformation.LocationIdentifier := '4005998000007';
    inv.DeliveryInformation.Address.StreetName := 'Lieferstraße 1';
    inv.DeliveryInformation.Address.City := 'Lieferstadt';
    inv.DeliveryInformation.Address.PostalZone := '05678';
    inv.DeliveryInformation.Address.CountryCode := 'DE';
  end;

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  //Zwei Zahlungswege
  inv.PaymentID := 'Verwendungszweck R2020-0815';
  with inv.PaymentTypes.AddPaymentType do
  begin
    PaymentMeansCode := ipmc_SEPACreditTransfer; //Ueberweisung
    FinancialAccount := 'DE75512108001245126199'; //dies ist eine nicht existerende aber valide IBAN als test dummy
    FinancialAccountName := 'Fa. XY';
  end;
  with inv.PaymentTypes.AddPaymentType do
  begin
    PaymentMeansCode := ipmc_SEPACreditTransfer; //Ueberweisung
    FinancialAccount := 'DE02100500000054540402'; //dies ist eine nicht existerende aber valide IBAN als test dummy
    FinancialAccountName := 'Fa. XY';
  end;

  //verschiedene Zahlungsbedingungen, Verzugszinsen fehlt noch
  case Zahlungsbedingung of
    1 :
    begin
      inv.PaymentTermsType := iptt_Net;
      inv.PaymentTermNetNote := Format('Zahlbar bis zum %s ohne Abzug.',[FormatDateTime('dd.mm.yyyy',inv.InvoiceDueDate)]);
    end;
    2 :
    begin
      inv.PaymentTermsType := iptt_CashDiscount1;
      inv.PaymentTermCashDiscount1Days := 7;
      inv.PaymentTermCashDiscount1Percent := 4.25;
      inv.PaymentTermCashDiscount1Base := 226; //optional auf welchen Betrag bezieht sich Skonto - Pflichtfeld bei ZUGFeRD/Factur-X
      inv.PaymentTermCashDiscount1ActualAmount := SimpleRoundTo(inv.PaymentTermCashDiscount1Base * (inv.PaymentTermCashDiscount1Percent / 100)); //Nur ZUGFeRD/Factur-X: Muss immer Basis * Prozent ergeben
    end;
    3 :
    begin
      inv.PaymentTermsType := iptt_CashDiscount2;
      inv.PaymentTermCashDiscount1Days := 7;
      inv.PaymentTermCashDiscount1Percent := 4.25;
      inv.PaymentTermCashDiscount1Base := 0; //optional auf welchen Betrag bezieht sich Skonto
      inv.PaymentTermCashDiscount2Days := 14;
      inv.PaymentTermCashDiscount2Percent := 3;
      inv.PaymentTermCashDiscount2Base := 0; //optional auf welchen Betrag bezieht sich Skonto
    end;
    4 :
    begin
      inv.PaymentTermsType := iptt_CashDiscount3;
      inv.PaymentTermCashDiscount1Days := 7;
      inv.PaymentTermCashDiscount1Percent := 4.25;
      inv.PaymentTermCashDiscount1Base := 0; //optional auf welchen Betrag bezieht sich Skonto
      inv.PaymentTermCashDiscount2Days := 14;
      inv.PaymentTermCashDiscount2Percent := 3;
      inv.PaymentTermCashDiscount2Base := 0; //optional auf welchen Betrag bezieht sich Skonto
      inv.PaymentTermCashDiscount3Days := 15;
      inv.PaymentTermCashDiscount3Percent := 2;
      inv.PaymentTermCashDiscount3Base := 0; //optional auf welchen Betrag bezieht sich Skonto
    end;
    else
      inv.PaymentTermsType := iptt_None;
  end;

  //Gegenbeispiel zu BT-17: ein Eintrag ohne Kennung wird beim Schreiben uebersprungen,
  //der erste Eintrag mit Kennung wird ausgegeben, jeder weitere wird verworfen -
  //BT-17 ist nur einmal zulaessig (UBL cac:OriginatorDocumentReference 0..1, CII-SR-457)
  with inv.Attachments.AddAttachment(TInvoiceAttachmentType.iat_application_None) do
  begin
    ID := ''; //ohne Kennung
    TypeCode := iatc_50;
  end;
  with inv.Attachments.AddAttachment(TInvoiceAttachmentType.iat_application_None) do
  begin
    ID := 'BT-17 12345';
    TypeCode := iatc_50; //BT-17 "Price/sales catalogue response" wird benutzt, um die Ausschreibung oder das Los zu referenzieren.
  end;
  with inv.Attachments.AddAttachment(TInvoiceAttachmentType.iat_application_None) do
  begin
    ID := 'BT-17 67890'; //zweite Ausschreibungs-/Losreferenz
    TypeCode := iatc_50;
  end;
  //Gegenbeispiel zu BT-18 analog BT-17: nur der erste Eintrag mit Kennung wird ausgegeben
  //(UBL-SR-04, CII-SR-458)
  with inv.Attachments.AddAttachment(TInvoiceAttachmentType.iat_application_None) do
  begin
    ID := 'BT-18 12345';
    TypeCode := iatc_130; //BT-18 "Rechnungsdatenblatt" wird benutzt, um eine vom Verkäufer angegebene Kennung für ein Objekt zu referenzieren.
  end;
  with inv.Attachments.AddAttachment(TInvoiceAttachmentType.iat_application_None) do
  begin
    ID := 'BT-18 67890'; //zweite Objektkennung
    TypeCode := iatc_130;
  end;
  //Validator für XRechnung UBL meckert BT-122 an, aber eigentlich ist es korrekt
  //Validator validool.org validiert korrekt
  //with inv.Attachments.AddAttachment(TInvoiceAttachmentType.iat_application_None) do
  //begin
  //  ID := 'BT-122 12345';
  //  TypeCode := iatc_916; //BT-122 "Referenzpapier" wird benutzt, um die Kennung der rechnungsbegründenden Unterlage zu referenzieren.
  //end;

  // Der Dateiname des angehaengten Dokuments muss innerhalb einer
  //Rechnung eindeutig sein (nicht case-sensitiv). Die Dateinamenserweiterung (extension), in der meist der Typ der
  //Datei angegeben wird, ist dabei Teil des Dateinamens und wird bei der Bestimmung der Eindeutigkeit einbezogen.

  //Sofern das Binaerobjekt vom Typ XML ist, darf das angehaengte XML keine Elemente beinhalten, welche
  //wiederum ein eigenstaendiges XML-Dokument beinhaltet. Rechnungssteller und Rechnungsempfaenger sollten sich
  //zur Sicherstellung der Verarbeitung bzgl. des zu nutzenden XML vorab abstimmen.
  if AnhaengeVerwenden then
  begin
    with inv.Attachments.AddAttachment(TInvoiceAttachmentType.iat_application_pdf) do
    begin
      ID := 'attachment.pdf';
      DocumentDescription := 'Eine PDF';
      Filename := 'attachment.pdf';
      EmbedDataFromFile(AttachmentDir +'attachment.pdf');
    end;
    with inv.Attachments.AddAttachment(TInvoiceAttachmentType.iat_image_png) do
    begin
      ID := 'attachment.png';
      Filename := 'attachment.png';
      EmbedDataFromFile(AttachmentDir +'attachment.png');
    end;
    with inv.Attachments.AddAttachment(TInvoiceAttachmentType.iat_image_jpeg) do
    begin
      ID := 'attachment.jpg';
      Filename := 'attachment.jpg';
      EmbedDataFromFile(AttachmentDir +'attachment.jpg');
    end;
    with inv.Attachments.AddAttachment(TInvoiceAttachmentType.iat_text_csv) do
    begin
      ID := 'attachment.csv';
      Filename := 'attachment.csv';
      EmbedDataFromFile(AttachmentDir +'attachment.csv');
    end;
  end;

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '001'; //Positionsnummer
    GlobalID_EAN_GTIN := '4006381333931'; //EAN
    //Note : String; //Hinweis
    ObjectIdentifier := '4500123456'; //BT-128 Objektkennung der Position
    ObjectIdentifierSchemeID := 'ON'; //BT-128-1 UNTDID 1153, ON = Bestellnummer des Kaeufers
    Name := 'Kurzinfo Artikel 1'; //Kurztext
    Description := 'Langtext Artikel'+#13#10+'Zeile 2'+#13#10+'Zeile 3'; //Laengere Beschreibung
    Quantity := 2; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    SellersItemIdentification := 'A0815'; //Artikelnummer Verkaeufer
    BuyersItemIdentification := 'B0815'; //Artikelnummer Kaeufer
    BuyerAccountingReference := '6171175.1';
    OrderNumber := '0815'; //Bestellnummer BT-X-21 nur ZUGFeRD/Factur-X
    OrderLineReference := '6171175.1';
    TaxPercent := 7.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 50; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 50; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit 0 = wird nicht ausgegeben, entspricht default = 1
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 100;

    with ItemAttributes.AddItemAttribute do
    begin
      Name := 'Key1';
      Value := 'xyz';
    end;
    with ItemAttributes.AddItemAttribute do
    begin
      Name := 'Key2';
      Value := '123';
    end;
    //BT-158 Kennung der Artikelklassifizierung, z.B. Kennzeichnung als Frachtartikel
    with ItemClassifications.AddItemClassification do
    begin
      ClassCode := 'FRACHT'; //BT-158
      ListID := 'GB'; //BT-158-1 Pflichtangabe
    end;
    OriginTradeCountry := 'DE';
  end;
  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '002'; //Positionsnummer
    //Note : String; //Hinweis
    Name := 'Kurzinfo Artikel 2'; //Kurztext
    Description := 'Langtext Artikel 2'+#13#10+'Zeile 2'+#13#10+'Zeile 3'; //Laengere Beschreibung
    Quantity := 1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    SellersItemIdentification := 'A0816'; //Artikelnummer
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;

    //Rabatt auf den Bruttopreis generieren
    if NachlaesseZuschlaegeVerwenden then
    begin
      GrossPriceAmount := 150; //Brutto-Einzelpreis
      DiscountOnTheGrossPrice := 50; //50 EUR Rabatt
    end else
    begin
      GrossPriceAmount := 100; //Brutto-Einzelpreis
      DiscountOnTheGrossPrice := 0;
    end;
    NetPriceAmount := 100; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit 0 = wird nicht ausgegeben, entspricht default = 1
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 100;
    //BT-158 mit Version des Klassifizierungsschemas,
    //ClassificationName wird nur im Profil ZUGFeRD/Factur-X EXTENDED ausgegeben
    with ItemClassifications.AddItemClassification do
    begin
      ClassCode := '23456789123'; //BT-158
      ListID := 'HS'; //BT-158-1 Harmonisiertes System
      ListVersionID := '2022'; //BT-158-2
      ClassificationName := 'Zolltarifnummer';
    end;
    OriginTradeCountry := 'DE';

    //Nachlass zur Position generieren
    if NachlaesseZuschlaegeVerwenden then
    begin
      with AllowanceCharges.AddAllowanceCharge do
      begin
        ChargeIndicator := false;
        ReasonCodeAllowance := TInvoiceAllowanceOrChargeIdentCode.iacic_Discount;
        BaseAmount := 50.00;
        MultiplierFactorNumeric := 5; //5 Prozent auf 50 EUR
        Amount := 2.50;
        //Nicht erforderlich TaxPercent := 19.0;
        //Nicht erforderlich TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
        LineAmount := LineAmount - Amount; //Positionssumme um Nachlass reduzieren
      end;
      with AllowanceCharges.AddAllowanceCharge do
      begin
        ChargeIndicator := false;
        ReasonCodeAllowance := TInvoiceAllowanceOrChargeIdentCode.iacic_Discount;
        BaseAmount := 0;
        MultiplierFactorNumeric := 0;
        Amount := 2.50;
        LineAmount := LineAmount - Amount; //Positionssumme um Nachlass reduzieren
      end;
    end;
  end;

  //Nachlaesse oder Zuschlaege zur Rechnung generieren
  if NachlaesseZuschlaegeVerwenden then
  begin
    with inv.AllowanceCharges.AddAllowanceCharge do
    begin
      //Haeufig genutzte Gruende

      //41 Bonus for works ahead of schedule - Bonus fuer fruehzeitig erfuellte Aufgaben
      //42 Other bonus - sonstiger Bonus
      //60 Manufacturer s consumer discount - Verbrauchernachlass des Herstellers
      //62 Due to military status - Wegen militaerischem Status
      //63 Due to work accident - Wegen Arbeitsunfall
      //64 Special agreement - Sondervereinbarung
      //65 Production error discount - Nachlass wegen Produktionsmangel
      //66 New outlet discount - Nachlass fuer neue Vertriebsstelle
      //67 Sample discount - Musternachlass
      //68 End of range discount - Nachlass fuer Auslaufsortiment
      //70 Incoterm discount - Incoterm Nachlass
      //71 Point of sales threshold allowance - Freibetrag fuer Umsaetze zum Verkaufszeitpunkt
      //88 Material surcharge/deduction - Materialzuschlag/-Nachlass
      //95 Discount - Nachlass
      //100 Special rebate - Sonderarbatt
      //102 Fixed long term - Feste Laufzeit
      //103 Temporary - Vorlaeufig
      //104 Standard - Regulaer
      ChargeIndicator := false;
      ReasonCodeAllowance := TInvoiceAllowanceOrChargeIdentCode.iacic_Discount;
      Reason := 'Nachlass 1';
      BaseAmount := 50.00;
      MultiplierFactorNumeric := 10; //10 Prozent auf 50 EUR
      Amount := 5.00;
      TaxPercent := 19.0;
      TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    end;
    with inv.AllowanceCharges.AddAllowanceCharge do
    begin
      ChargeIndicator := false;
      ReasonCodeAllowance := TInvoiceAllowanceOrChargeIdentCode.iacic_Discount;
      Reason := 'Nachlass 2 ohne Angabe von Basisbetrag und Nachlassprozente.';
      BaseAmount := 0.00;
      MultiplierFactorNumeric := 0;
      Amount := 5.00;
      TaxPercent := 19.0;
      TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    end;
    with inv.AllowanceCharges.AddAllowanceCharge do
    begin
      ChargeIndicator := true;
      ReasonCodeCharge := TInvoiceSpecialServiceDescriptionCode.issdc_AAA_Telecommunication;
      Reason := 'Zuschlag für Kommunikation';
      BaseAmount := 10.00;
      MultiplierFactorNumeric := 10; //10 Prozent auf 10 EUR
      Amount := 1.00;
      TaxPercent := 19.0;
      TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    end;
    with inv.AllowanceCharges.AddAllowanceCharge do
    begin
      ChargeIndicator := false;
      ReasonCodeAllowance := TInvoiceAllowanceOrChargeIdentCode.iacic_Discount;
      Reason := 'Nachlass mit Nachlassprozente 4 Nachkommastellen.';
      BaseAmount := 4174.45;
      MultiplierFactorNumeric := 0.3255;
      Amount := 13.59;
      TaxPercent := 19.0;
      TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    end;
  end;

  inv.TaxAmountTotal := 26.0; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 7.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    TaxableAmount := 100.0;
    TaxAmount := 7.0;
  end;
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    TaxableAmount := 100.0;
    TaxAmount := 19.0;
  end;

  inv.LineAmount := 200.0;         //Summe
  inv.TaxExclusiveAmount := 200.00; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 226.00; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 226.00;      //Summe Zahlbar MwSt

  //Wenn Nachlaesse oder Zuschlaege zur Rechnung vorhanden sind
  //Rechnungssummen anpassen
  if NachlaesseZuschlaegeVerwenden then
  begin
    inv.LineAmount := inv.LineAmount - 5.00; //Nachlass aller Positionen abziehen
    inv.AllowanceTotalAmount := 5.00 + 5.00 + 13.59;
    inv.ChargeTotalAmount := 1.00;
    inv.TaxAmountSubtotals[1].TaxableAmount := inv.TaxAmountSubtotals[1].TaxableAmount - 5.00 - 5.00 - 5.00 + 1.00 - 13.59;
    inv.TaxAmountSubtotals[1].TaxAmount := inv.TaxAmountSubtotals[1].TaxAmount - 0.95 - 0.95 - 0.95 + 0.19 - 2.58;
    inv.TaxAmountTotal := inv.TaxAmountTotal - 0.95 - 0.95 - 0.95 + 0.19 - 2.58;
    inv.TaxExclusiveAmount := inv.TaxExclusiveAmount - inv.AllowanceTotalAmount + inv.ChargeTotalAmount - 5.00;
    inv.TaxInclusiveAmount := inv.TaxInclusiveAmount - 5.00 - 0.95 - 5.00 - 0.95 - 5.00 - 0.95 + 1.00 + 0.19 - 13.59 - 2.58;
    inv.PayableAmount := inv.TaxInclusiveAmount;
  end;

  //Abschlagszahlungen abziehen
  //Hinweise: Evtl koennte man noch die Abschlagsrechnungen als Anhang anhaengen
  if AbschlagsrechnungAbziehen then
  begin
    //Im CII-ZUGFeRD-Format ist hier nur maximal eine Referenz moeglich
    with inv.PrecedingInvoiceReferences.AddPrecedingInvoiceReference do
    begin
      ID := 'R2020-0001';
      IssueDate := EncodeDate(2024,8,27); //Rechnungsdatum
    end;
    if not XRechnungCII then
    with inv.PrecedingInvoiceReferences.AddPrecedingInvoiceReference do
    begin
      ID := 'R2020-0002';
      IssueDate := EncodeDate(2024,10,16); //Rechnungsdatum
    end;
    inv.PrepaidAmount := 100.00; //Euro angezahlt
    inv.PayableAmount := inv.PayableAmount - inv.PrepaidAmount; //Vom Zahlbetrag abziehen
  end;
end;

class procedure TInvoiceTestCases.Gutschrift(inv: TInvoice);
var
  suc : Boolean;
begin
  inv.InvoiceNumber := 'R2020-0815';
  inv.InvoiceIssueDate := TInvoiceTestCases.InvoiceIssueDate;          //Rechnungsdatum
  inv.InvoiceDueDate := 0; //Kein Faelligkeitsdatum
  inv.InvoicePeriodStartDate := TInvoiceTestCases.InvoicePeriodStartDate;
  inv.InvoicePeriodEndDate := TInvoiceTestCases.InvoicePeriodEndDate;
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CreditNote; //Gutschrift
  //BT-11 wird in der Gutschrift als cac:AdditionalDocumentReference mit DocumentTypeCode 50 ausgegeben
  inv.ProjectReference := 'PR-123';
  with inv.Attachments.AddAttachment(TInvoiceAttachmentType.iat_application_None) do
  begin
    ID := 'BT-17 12345';
    TypeCode := iatc_50; //BT-17 steht in der Gutschrift hinter cac:AdditionalDocumentReference
  end;
  inv.InvoiceCurrencyCode := 'EUR';
  inv.Notes.AddNote.Content := 'Notiz zur Gutschrift';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := '991-01484-64'; //Leitweg-ID - wird vom Rechnungsempfaenger dem Rechnungsersteller zur Verfuegung gestellt
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Geschaeftsfuehrer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  '';
  inv.AccountingSupplierParty.Address.StreetName := 'Verkaeuferstrasse 1';
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  inv.AccountingSupplierParty.AdditionalLegalInformationSeller := 'Keine Ausweisung der Umsatzsteuer, da Kleinunternehmer gemaess Paragraph 19 UStG';
  //BT-34 Gibt die elektronische Adresse des Verkaeufers an, an die die Antwort auf eine Rechnung gesendet werden kann.
  //Aktuell nur Unterstuetzung fuer schemeID=EM ElectronicMail
  //Weitere Codes auf Anfrage
  //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:eas_4#version
  //Pflichtangabe
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := 'Kaeuferstrasse 1';
  inv.AccountingCustomerParty.Address.City := 'Kaeuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'DE';
  //bei AccountingCustomerParty nur eine VAT von beiden
  //Die EN16931 laesst ausschliesslich die UStID zu
  inv.AccountingCustomerParty.VATCompanyID := 'DE123456788';
  //inv.AccountingCustomerParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingCustomerParty.ContactName := 'Mueller';
  inv.AccountingCustomerParty.ContactTelephone := '030 1508';
  inv.AccountingCustomerParty.ContactElectronicMail := 'mueller@kunde.de';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  inv.PaymentID := 'Verwendungszweck der Ueberweisung...R2020-0815';
  with inv.PaymentTypes.AddPaymentType do
  begin
    PaymentMeansCode := ipmc_SEPACreditTransfer; //Ueberweisung
    FinancialAccount := 'DE75512108001245126199'; //dies ist eine nicht existerende aber valide IBAN als test dummy
    FinancialAccountName := 'Fa. XY';
  end;

  inv.PaymentTermsType := iptt_Net;
  inv.PaymentTermNetNote := Format('Zahlbar bis zum %s ohne Abzug.',[FormatDateTime('dd.mm.yyyy',inv.InvoiceDueDate)]);

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '01'; //Positionsnummer
    ObjectIdentifier := 'OBJ-4711'; //BT-128 ohne Schema-Kennung
    Name := 'Provision'; //Kurztext
    Description := 'Provision'; //Laengere Beschreibung
    Quantity := 1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    TaxPercent := 0.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_E_ExemptFromTax;
    TaxExemptionReason := 'Keine Ausweisung der Umsatzsteuer, da Kleinunternehmer gemaess Paragraph 19 UStG';
    GrossPriceAmount := 500; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 500; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit 0 = wird nicht ausgegeben, entspricht default = 1
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 500;
  end;

  inv.TaxAmountTotal := 0.00; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 0.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_E_ExemptFromTax;
    TaxExemptionReason := 'Keine Ausweisung der Umsatzsteuer, da Kleinunternehmer gemaess Paragraph 19 UStG';
    TaxableAmount := 500.00;
    TaxAmount     := 00.00;
  end;

  inv.LineAmount := 500.00;         //Summe
  inv.TaxExclusiveAmount := 500.00; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 500.00; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 500.00;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.InnergemeinschaftlicheLieferungEUohneMehrwertsteuer(
  inv: TInvoice);
var
  suc : Boolean;
begin
  inv.InvoiceNumber := 'R2020-0815';
  inv.InvoiceIssueDate := TInvoiceTestCases.InvoiceIssueDate;          //Rechnungsdatum
  inv.InvoiceDueDate := TInvoiceTestCases.InvoiceDueDate;         //Faelligkeitsdatum
  inv.InvoicePeriodStartDate := TInvoiceTestCases.InvoicePeriodStartDate;
  inv.InvoicePeriodEndDate := TInvoiceTestCases.InvoicePeriodEndDate;
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CommercialInvoice; //Schlussrechnung
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := TInvoiceEmptyLeitwegID.NON_EXISTENT; //B2B ohne Leitweg-ID
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Geschaeftsfuehrer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  '';
  inv.AccountingSupplierParty.Address.StreetName := 'Verkaeuferstrasse 1';
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  inv.AccountingSupplierParty.AdditionalLegalInformationSeller := 'Keine Ausweisung der Umsatzsteuer, da Kleinunternehmer gemaess Paragraph 19 UStG';
  //BT-34 Gibt die elektronische Adresse des Verkaeufers an, an die die Antwort auf eine Rechnung gesendet werden kann.
  //Aktuell nur Unterstuetzung fuer schemeID=EM ElectronicMail
  //Weitere Codes auf Anfrage
  //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:eas_4#version
  //Pflichtangabe
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := 'Kaeuferstrasse 1';
  inv.AccountingCustomerParty.Address.City := 'Kaeuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'AT';
  inv.AccountingCustomerParty.VATCompanyID := 'ATU12345675';
  inv.AccountingCustomerParty.ContactName := 'Mueller';
  inv.AccountingCustomerParty.ContactTelephone := '030 1508';
  inv.AccountingCustomerParty.ContactElectronicMail := 'mueller@kunde.at';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.at'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  inv.DeliveryInformation.Name := 'Firma die es bekommt';
  inv.DeliveryInformation.Address.StreetName := 'Lieferstrasse 1';
  inv.DeliveryInformation.Address.City := 'Lieferstadt';
  inv.DeliveryInformation.Address.PostalZone := '05678';
  inv.DeliveryInformation.Address.CountryCode := 'AT';
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  inv.PaymentID := 'Verwendungszweck der Ueberweisung...R2020-0815';
  with inv.PaymentTypes.AddPaymentType do
  begin
    PaymentMeansCode := ipmc_SEPACreditTransfer; //Ueberweisung
    FinancialAccount := 'DE75512108001245126199'; //dies ist eine nicht existerende aber valide IBAN als test dummy
    FinancialAccountName := 'Fa. XY';
  end;

  inv.PaymentTermsType := iptt_Net;
  inv.PaymentTermNetNote := Format('Zahlbar bis zum %s ohne Abzug.',[FormatDateTime('dd.mm.yyyy',inv.InvoiceDueDate)]);

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '01'; //Positionsnummer
    Name := 'Homepage erstellt'; //Kurztext
    Description := 'Homepage erstellt'; //Laengere Beschreibung
    Quantity := 1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    TaxPercent := 0.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_K_VATExemptForEEAIntracommunitySupplyOfGoodsAndServices;
    TaxExemptionReason := 'Keine Ausweisung der Umsatzsteuer - innergemeinschaftliche Lieferung EU';
    //Text und Code muessen in ZUGFeRD EXTENDED mit der Steueraufschluesselung
    //uebereinstimmen (BR-FXEXT-IC-08rev)
    TaxExemptionReasonCode := 'VATEX-EU-IC';
    GrossPriceAmount := 5000; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 5000; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit 0 = wird nicht ausgegeben, entspricht default = 1
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 5000;
  end;

  //Nachlass auf Dokumentebene, ebenfalls steuerbefreit (Issue #100)
  with inv.AllowanceCharges.AddAllowanceCharge do
  begin
    ChargeIndicator := false;
    ReasonCodeAllowance := TInvoiceAllowanceOrChargeIdentCode.iacic_Discount;
    Reason := 'Treuerabatt';
    BaseAmount := 5000.00;
    MultiplierFactorNumeric := 2; //2 Prozent auf 5000 EUR
    Amount := 100.00;
    TaxPercent := 0.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_K_VATExemptForEEAIntracommunitySupplyOfGoodsAndServices;
    //Nur ZUGFeRD EXTENDED schreibt den Befreiungsgrund am Nachlass, er muss dem der
    //Steueraufschluesselung entsprechen
    TaxExemptionReason := 'Keine Ausweisung der Umsatzsteuer - innergemeinschaftliche Lieferung EU';
    TaxExemptionReasonCode := 'VATEX-EU-IC';
  end;

  inv.TaxAmountTotal := 0.00; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 0.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_K_VATExemptForEEAIntracommunitySupplyOfGoodsAndServices;
    TaxExemptionReason := 'Keine Ausweisung der Umsatzsteuer - innergemeinschaftliche Lieferung EU';
    TaxExemptionReasonCode := 'VATEX-EU-IC'; //BT-121, optional neben dem Text (BR-IC-10)
    TaxableAmount := 4900.00;
    TaxAmount     := 00.00;
  end;

  inv.LineAmount := 5000.00;         //Summe
  inv.TaxExclusiveAmount := 4900.00; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 4900.00; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 100.00; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 4900.00;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.Kleinunternehmerregelung(inv: TInvoice);
var
  suc : Boolean;
begin
  //https://github.com/ZUGFeRD/mustangproject/issues/609
  inv.InvoiceNumber := 'R2020-0815';
  inv.InvoiceIssueDate := TInvoiceTestCases.InvoiceIssueDate;          //Rechnungsdatum
  inv.InvoiceDueDate := TInvoiceTestCases.InvoiceDueDate;         //Faelligkeitsdatum
  inv.InvoicePeriodStartDate := TInvoiceTestCases.InvoicePeriodStartDate;
  inv.InvoicePeriodEndDate := TInvoiceTestCases.InvoicePeriodEndDate;
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CommercialInvoice; //Schlussrechnung
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := '991-01484-64'; //Leitweg-ID - wird vom Rechnungsempfaenger dem Rechnungsersteller zur Verfuegung gestellt
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Kleinunternehmer Herr Meier';
    SubjectCode := insc_REG;
  end;

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  'non-existent';
  inv.AccountingSupplierParty.Address.StreetName := 'Verkaeuferstrasse 1';
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  //inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  inv.AccountingSupplierParty.AdditionalLegalInformationSeller := 'Keine Ausweisung der Umsatzsteuer, da Kleinunternehmer gemaess Paragraph 19 UStG';
  //BT-34 Gibt die elektronische Adresse des Verkaeufers an, an die die Antwort auf eine Rechnung gesendet werden kann.
  //Aktuell nur Unterstuetzung fuer schemeID=EM ElectronicMail
  //Weitere Codes auf Anfrage
  //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:eas_4#version
  //Pflichtangabe
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := 'Kaeuferstrasse 1';
  inv.AccountingCustomerParty.Address.City := 'Kaeuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'DE';
  //bei AccountingCustomerParty nur eine VAT von beiden
  //Die EN16931 laesst ausschliesslich die UStID zu
  inv.AccountingCustomerParty.VATCompanyID := 'DE123456788';
  //inv.AccountingCustomerParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingCustomerParty.ContactName := 'Mueller';
  inv.AccountingCustomerParty.ContactTelephone := '030 1508';
  inv.AccountingCustomerParty.ContactElectronicMail := 'mueller@kunde.de';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  inv.PaymentID := 'Verwendungszweck der Ueberweisung...R2020-0815';
  with inv.PaymentTypes.AddPaymentType do
  begin
    PaymentMeansCode := ipmc_SEPACreditTransfer; //Ueberweisung
    FinancialAccount := 'DE75512108001245126199'; //dies ist eine nicht existerende aber valide IBAN als test dummy
    FinancialAccountName := 'Fa. XY';
  end;

  inv.PaymentTermsType := iptt_Net;
  inv.PaymentTermNetNote := Format('Zahlbar bis zum %s ohne Abzug.',[FormatDateTime('dd.mm.yyyy',inv.InvoiceDueDate)]);

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '01'; //Positionsnummer
    Name := 'Homepage erstellt'; //Kurztext
    Description := 'Homepage erstellt'; //Laengere Beschreibung
    Quantity := 1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    TaxPercent := 0.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_E_ExemptFromTax;
    TaxExemptionReason := 'Keine Ausweisung der Umsatzsteuer, da Kleinunternehmer gemaess Paragraph 19 UStG'; //!! Muss gleich TaxExemptionReason unten sein in ZUGFeRD Extented
    GrossPriceAmount := 5000; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 5000; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit 0 = wird nicht ausgegeben, entspricht default = 1
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 5000;
  end;

  inv.TaxAmountTotal := 0.00; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 0.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_E_ExemptFromTax;
    TaxExemptionReason := 'Keine Ausweisung der Umsatzsteuer, da Kleinunternehmer gemaess Paragraph 19 UStG';
    TaxableAmount := 5000.00;
    TaxAmount     := 00.00;
  end;

  inv.LineAmount := 5000.00;         //Summe
  inv.TaxExclusiveAmount := 5000.00; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 5000.00; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 5000.00;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.Kreditkarte(inv: TInvoice);
var
  suc : Boolean;
begin
  inv.InvoiceNumber := 'R2020-0815';
  inv.InvoiceIssueDate := TInvoiceTestCases.InvoiceIssueDate;          //Rechnungsdatum
  inv.InvoiceDueDate := TInvoiceTestCases.InvoiceDueDate;         //Faelligkeitsdatum
  inv.InvoicePeriodStartDate := TInvoiceTestCases.InvoicePeriodStartDate;
  inv.InvoicePeriodEndDate := TInvoiceTestCases.InvoicePeriodEndDate;
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CommercialInvoice; //Schlussrechnung
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := TInvoiceEmptyLeitwegID.NON_EXISTENT; //B2B ohne Leitweg-ID
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Geschaeftsfuehrer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  '';
  inv.AccountingSupplierParty.Address.StreetName := 'Verkaeuferstrasse 1';
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  //BT-34 Gibt die elektronische Adresse des Verkaeufers an, an die die Antwort auf eine Rechnung gesendet werden kann.
  //Aktuell nur Unterstuetzung fuer schemeID=EM ElectronicMail
  //Weitere Codes auf Anfrage
  //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:eas_4#version
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := 'Kaeuferstrasse 1';
  inv.AccountingCustomerParty.Address.City := 'Kaeuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'DE';
  //bei AccountingCustomerParty nur eine VAT von beiden
  //Die EN16931 laesst ausschliesslich die UStID zu
  inv.AccountingCustomerParty.VATCompanyID := 'DE123456788';
  //inv.AccountingCustomerParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  inv.PaymentID := 'Verwendungszweck ...R2020-0815';
  with inv.PaymentTypes.AddPaymentType do
  begin
    PaymentMeansCode := ipmc_CreditCard; //Kreditkarte
    //HINWEIS
    //In Uebereinstimmung mit den Sicherheitsstandards f�r Kartenzahlungen
    //sollte eine Rechnung niemals eine vollstaendige Hauptkontonummer der
    //Karte (BT-87) enthalten. Im Moment hat ist festgelegt, dass die
    //letzten 6 Ziffern die maximale Anzahl der Ziffern sind, die angezeigt
    //werden sollen.
    FinancialAccount := '454556'; //dies ist eine nicht existerende aber valide Kreditkartennummer als test dummy
    FinancialAccountName := 'Robert Mustermann'; //Karteninhaber
  end;

  inv.PaymentTermsType := iptt_None;

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '01'; //Positionsnummer
    Name := 'Kurzinfo Artikel 1'; //Kurztext
    Description := 'Langtext Artikel'+#13#10+'Zeile 2'+#13#10+'Zeile 3'; //Laengere Beschreibung
    Quantity := 1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 360; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 360; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 360;
  end;

  inv.TaxAmountTotal := 68.40; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    TaxableAmount := 360.0;
    TaxAmount := 68.40;
  end;

  inv.LineAmount := 360.0;         //Summe
  inv.TaxExclusiveAmount := 360.00; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 428.40; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 428.40;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.Lastschrift(inv: TInvoice);
var
  suc : Boolean;
begin
  inv.InvoiceNumber := 'R2020-0815';
  inv.InvoiceIssueDate := TInvoiceTestCases.InvoiceIssueDate;          //Rechnungsdatum
  inv.InvoiceDueDate := TInvoiceTestCases.InvoiceDueDate;         //Faelligkeitsdatum
  inv.InvoicePeriodStartDate := TInvoiceTestCases.InvoicePeriodStartDate;
  inv.InvoicePeriodEndDate := TInvoiceTestCases.InvoicePeriodEndDate;
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CommercialInvoice; //Schlussrechnung
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := TInvoiceEmptyLeitwegID.NON_EXISTENT; //B2B ohne Leitweg-ID
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Geschaeftsfuehrer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  '';
  inv.AccountingSupplierParty.Address.StreetName := 'Verkaeuferstrasse 1';
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  //BT-34 Gibt die elektronische Adresse des Verkaeufers an, an die die Antwort auf eine Rechnung gesendet werden kann.
  //Aktuell nur Unterstuetzung fuer schemeID=EM ElectronicMail
  //Weitere Codes auf Anfrage
  //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:eas_4#version
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := 'Kaeuferstrasse 1';
  inv.AccountingCustomerParty.Address.City := 'Kaeuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'DE';
  //bei AccountingCustomerParty nur eine VAT von beiden
  //Die EN16931 laesst ausschliesslich die UStID zu
  inv.AccountingCustomerParty.VATCompanyID := 'DE123456788';
  //inv.AccountingCustomerParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  inv.PaymentID := 'Verwendungszweck der Ueberweisung...R2020-0815';
  with inv.PaymentTypes.AddPaymentType do
  begin
    PaymentMeansCode := ipmc_SEPADirectDebit; //Lastschrift
    FinancialAccount := 'DE75512108001245126199'; //dies ist eine nicht existerende aber valide IBAN als test dummy
  end;
  inv.PaymentMandateID := 'MANDATID'; //Mandats-ID
  inv.AccountingSupplierParty.BankAssignedCreditorIdentifier := '111111'; //Glaeubiger-ID

  inv.PaymentTermsType := iptt_None;

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '01'; //Positionsnummer
    Name := 'Kurzinfo Artikel 1'; //Kurztext
    Description := 'Langtext Artikel'+#13#10+'Zeile 2'+#13#10+'Zeile 3'; //Laengere Beschreibung
    Quantity := 1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 360; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 360; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 360;
  end;

  inv.TaxAmountTotal := 68.40; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    TaxableAmount := 360.0;
    TaxAmount := 68.40;
  end;

  inv.LineAmount := 360.0;         //Summe
  inv.TaxExclusiveAmount := 360.00; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 428.40; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 428.40;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.LeistungszeitraumJePosition(inv: TInvoice);
var
  suc : Boolean;
begin
  inv.InvoiceNumber := 'R2020-0815';
  inv.InvoiceIssueDate := EncodeDate(2024,10,1); //Rechnungsdatum
  inv.InvoiceDueDate := EncodeDate(2024,11,1);   //Faelligkeitsdatum
  //WICHTIG, Gesamtleistungszeitraum muss Zeitraeume aller Positionen abdecken
  inv.InvoicePeriodStartDate := EncodeDate(2024,10,1);
  inv.InvoicePeriodEndDate := EncodeDate(2025,9,30);
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CommercialInvoice; //Schlussrechnung
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := TInvoiceEmptyLeitwegID.NON_EXISTENT; //B2B ohne Leitweg-ID
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Geschaeftsfuehrer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  '';
  inv.AccountingSupplierParty.Address.StreetName := 'Verkaeuferstrasse 1';
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  //BT-34 Gibt die elektronische Adresse des Verkaeufers an, an die die Antwort auf eine Rechnung gesendet werden kann.
  //Aktuell nur Unterstuetzung fuer schemeID=EM ElectronicMail
  //Weitere Codes auf Anfrage
  //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:eas_4#version
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := 'Kaeuferstrasse 1';
  inv.AccountingCustomerParty.Address.City := 'Kaeuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'DE';
  //bei AccountingCustomerParty nur eine VAT von beiden
  //Die EN16931 laesst ausschliesslich die UStID zu
  inv.AccountingCustomerParty.VATCompanyID := 'DE123456788';
  //inv.AccountingCustomerParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := inv.InvoicePeriodEndDate;

  inv.PaymentTypes.AddPaymentType.PaymentMeansCode := ipmc_InstrumentNotDefined;

  inv.PaymentTermsType := iptt_None;

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '01'; //Positionsnummer
    Name := 'Kurzinfo Artikel 1'; //Kurztext
    Quantity := 1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 360; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 360; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 360;
    //Leistungszeitraum je Position
    InvoiceLinePeriodStartDate := EncodeDate(2024,10,2);
    InvoiceLinePeriodEndDate := EncodeDate(2025,9,29);
  end;
  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '02'; //Positionsnummer
    Name := 'Kurzinfo Artikel 2'; //Kurztext
    Quantity := 1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 360; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 360; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 360;
    //Leistungszeitraum je Position
    InvoiceLinePeriodStartDate := EncodeDate(2024,10,2);
    InvoiceLinePeriodEndDate := EncodeDate(2024,12,30);
  end;

  inv.TaxAmountTotal := 136.80; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    TaxableAmount := 720.0;
    TaxAmount := 136.80;
  end;

  inv.LineAmount := 720.0;         //Summe
  inv.TaxExclusiveAmount := 720.00; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 856.80; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 856.80;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.SammelrechnungLieferscheineJePosition(inv: TInvoice);
var
  suc : Boolean;
begin
  //Sammelrechnung ueber mehrere Lieferscheine: Lieferscheinnummer, Lieferscheindatum und
  //Lieferdatum werden je Position angegeben.
  //ACHTUNG: Das geht NUR im Profil ZUGFeRD/Factur-X EXTENDED. EN16931, XRechnung (UBL und CII)
  //und Peppol kennen keine Lieferangaben auf Positionsebene; dort werden DeliveryNoteNumber,
  //DeliveryNoteDate und ActualDeliveryDate der Positionen beim Schreiben ignoriert.
  inv.InvoiceNumber := 'R2026-0930';
  inv.InvoiceIssueDate := EncodeDate(2026,9,30); //Rechnungsdatum
  inv.InvoiceDueDate := EncodeDate(2026,10,30);  //Faelligkeitsdatum
  //Abrechnungszeitraum der Sammelrechnung, deckt alle Lieferungen ab
  inv.InvoicePeriodStartDate := EncodeDate(2026,9,1);
  inv.InvoicePeriodEndDate := EncodeDate(2026,9,30);
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CommercialInvoice;
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := TInvoiceEmptyLeitwegID.NON_EXISTENT; //B2B ohne Leitweg-ID
  with inv.Notes.AddNote do
  begin
    Content := 'Geschaeftsfuehrer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername';
  inv.AccountingSupplierParty.CompanyID :=  '';
  inv.AccountingSupplierParty.Address.StreetName := 'Verkaeuferstrasse 1';
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername';
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := 'Kaeuferstrasse 1';
  inv.AccountingCustomerParty.Address.City := 'Kaeuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'DE';
  inv.AccountingCustomerParty.VATCompanyID := 'DE123456788';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //Lieferanschrift rechnungsweit (BG-13), in allen Profilen zulaessig. Ohne Lieferdatum im
  //Kopf (BT-72) verlangt BR-FX-EN-04 mindestens das Lieferland (BT-80).
  inv.DeliveryInformation.Name := 'Kaeufername Werk 2';
  inv.DeliveryInformation.Address.StreetName := 'Werkstrasse 5';
  inv.DeliveryInformation.Address.City := 'Kaeuferstadt';
  inv.DeliveryInformation.Address.PostalZone := '05679';
  inv.DeliveryInformation.Address.CountryCode := 'DE';

  inv.PaymentTypes.AddPaymentType.PaymentMeansCode := ipmc_InstrumentNotDefined;

  inv.PaymentTermsType := iptt_None;

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '1';
    Name := 'Hydraulikoel HLP 46';
    Quantity := 200;
    UnitCode := TInvoiceUnitCode.iuc_litre;
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 15.50;
    NetPriceAmount := 15.50;
    LineAmount := 3100.00;
    //nur ZUGFeRD/Factur-X EXTENDED
    DeliveryNoteNumber := 'LS-2026-88741';       //BT-X-92 Lieferscheinnummer
    DeliveryNoteLineID := '1';                   //BT-X-93 Position auf dem Lieferschein
    DeliveryNoteDate := EncodeDate(2026,9,12);   //BT-X-94 Lieferscheindatum
    ActualDeliveryDate := EncodeDate(2026,9,12); //Tatsaechliches Lieferdatum der Position
  end;
  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '2';
    Name := 'Schmierfett 400 g';
    Quantity := 10;
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc);
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 24.90;
    NetPriceAmount := 24.90;
    LineAmount := 249.00;
    //nur ZUGFeRD/Factur-X EXTENDED, zweiter Lieferschein, spaeter zugestellt
    DeliveryNoteNumber := 'LS-2026-88902';
    DeliveryNoteLineID := '1';
    DeliveryNoteDate := EncodeDate(2026,9,19);
    ActualDeliveryDate := EncodeDate(2026,9,22);
  end;
  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '3';
    Name := 'Oelfilter';
    Quantity := 5;
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc);
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 12.00;
    NetPriceAmount := 12.00;
    LineAmount := 60.00;
    //nur ZUGFeRD/Factur-X EXTENDED, derselbe Lieferschein wie Position 2
    DeliveryNoteNumber := 'LS-2026-88902';
    DeliveryNoteLineID := '2';
    DeliveryNoteDate := EncodeDate(2026,9,19);
    ActualDeliveryDate := EncodeDate(2026,9,22);
  end;

  inv.TaxAmountTotal := 647.71; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    TaxableAmount := 3409.00;
    TaxAmount := 647.71;
  end;

  inv.LineAmount := 3409.00;         //Summe
  inv.TaxExclusiveAmount := 3409.00; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 4056.71; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0;
  inv.ChargeTotalAmount := 0;
  inv.PrepaidAmount := 0;
  inv.PayableAmount := 4056.71;      //Summe Zahlbar
end;

class procedure TInvoiceTestCases.MinimalbeispielB2BOhneLeitwegID(
  inv: TInvoice);
var
  suc : Boolean;
begin
  inv.InvoiceNumber := 'R2020-0815';
  inv.InvoiceIssueDate := TInvoiceTestCases.InvoiceIssueDate;          //Rechnungsdatum
  inv.InvoiceDueDate := TInvoiceTestCases.InvoiceDueDate;         //Faelligkeitsdatum
  inv.InvoicePeriodStartDate := TInvoiceTestCases.InvoicePeriodStartDate;
  inv.InvoicePeriodEndDate := TInvoiceTestCases.InvoicePeriodEndDate;
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CommercialInvoice; //Schlussrechnung
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := TInvoiceEmptyLeitwegID.NON_EXISTENT; //B2B ohne Leitweg-ID
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Geschaeftsfuehrer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  '';
  inv.AccountingSupplierParty.Address.StreetName := ''; //Nicht wirklich Pflicht
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  //inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  //BT-34 Gibt die elektronische Adresse des Verkaeufers an, an die die Antwort auf eine Rechnung gesendet werden kann.
  //Aktuell nur Unterstuetzung fuer schemeID=EM ElectronicMail
  //Weitere Codes auf Anfrage
  //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:eas_4#version
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';
  //Um valide Rechnung zu erzeugen, weil keine UStID vorhanden ist
  if (inv.AccountingSupplierParty.VATCompanyID = '') and
     (inv.AccountingSupplierParty.CompanyID = '') then
    inv.AccountingSupplierParty.CompanyID := TInvoiceEmptyLeitwegID.NON_EXISTENT;

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := ''; //Nicht wirklich Pflicht
  inv.AccountingCustomerParty.Address.City := 'Kaeuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'DE';
  //bei AccountingCustomerParty nur eine VAT von beiden
  //Die EN16931 laesst ausschliesslich die UStID zu
  //Wenn nur die VATCompanyNumber angegeben wird, liefert die Validierung gegen ZUGFeRD einen Fehler
  inv.AccountingCustomerParty.VATCompanyID := 'DE123456788';
  //inv.AccountingCustomerParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  inv.PaymentTypes.AddPaymentType.PaymentMeansCode := ipmc_InstrumentNotDefined;

  inv.PaymentTermsType := iptt_None;

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '01'; //Positionsnummer
    Name := 'Kurzinfo Artikel 1'; //Kurztext
    Description := 'Langtext Artikel'+#13#10+'Zeile 2'+#13#10+'Zeile 3'; //Laengere Beschreibung
    Quantity := 1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 360; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 360; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 360;
  end;

  inv.TaxAmountTotal := 68.40; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    TaxableAmount := 360.0;
    TaxAmount := 68.40;
  end;

  inv.LineAmount := 360.0;         //Summe
  inv.TaxExclusiveAmount := 360.00; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 428.40; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 428.40;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.Paragr13b(inv: TInvoice);
var
  suc : Boolean;
begin
  inv.InvoiceNumber := 'R2020-0815';
  inv.InvoiceIssueDate := TInvoiceTestCases.InvoiceIssueDate;          //Rechnungsdatum
  inv.InvoiceDueDate := TInvoiceTestCases.InvoiceDueDate;         //Faelligkeitsdatum
  inv.InvoicePeriodStartDate := TInvoiceTestCases.InvoicePeriodStartDate;
  inv.InvoicePeriodEndDate := TInvoiceTestCases.InvoicePeriodEndDate;
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CommercialInvoice; //Schlussrechnung
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := TInvoiceEmptyLeitwegID.NON_EXISTENT; //Leitweg-ID - wird vom Rechnungsempfaenger dem Rechnungsersteller zur Verfuegung gestellt
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Geschaeftsfuehrer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  TInvoiceEmptyLeitwegID.NON_EXISTENT;
  inv.AccountingSupplierParty.Address.StreetName := 'Verkaeuferstrasse 1';
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  inv.AccountingSupplierParty.VATCompanyID := '';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  //BT-34 Gibt die elektronische Adresse des Verkaeufers an, an die die Antwort auf eine Rechnung gesendet werden kann.
  //Aktuell nur Unterstuetzung fuer schemeID=EM ElectronicMail
  //Weitere Codes auf Anfrage
  //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:eas_4#version
  //Pflichtangabe
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := 'Kaeuferstrasse 1';
  inv.AccountingCustomerParty.Address.City := 'Kaeuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'DE';
  //Bei AccountingCustomerParty nur eine VAT von beiden
  //Aber eine ist Pflicht
  //Die EN16931 laesst ausschliesslich die UStID zu
  //Bei dieser Rechnungsart muss man besonders aufpassen
  inv.AccountingCustomerParty.VATCompanyID := 'DE123456788';
  //inv.AccountingCustomerParty.VATCompanyNumber := '222/111/4444'; //Nur bei XRechnung moeglich
  inv.AccountingCustomerParty.ContactName := 'Mueller';
  inv.AccountingCustomerParty.ContactTelephone := '030 1508';
  inv.AccountingCustomerParty.ContactElectronicMail := 'mueller@kunde.de';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  inv.PaymentID := 'Verwendungszweck der Ueberweisung...R2020-0815';
  with inv.PaymentTypes.AddPaymentType do
  begin
    PaymentMeansCode := ipmc_SEPACreditTransfer; //Ueberweisung
    FinancialAccount := 'DE75512108001245126199'; //dies ist eine nicht existerende aber valide IBAN als test dummy
    FinancialAccountName := 'Fa. XY';
  end;

  inv.PaymentTermsType := iptt_Net;
  inv.PaymentTermNetNote := Format('Zahlbar bis zum %s ohne Abzug.',[FormatDateTime('dd.mm.yyyy',inv.InvoiceDueDate)]);

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '01.01'; //Positionsnummer
    Name := 'Kurzinfo Artikel 1'; //Kurztext
    Description := 'Langtext Artikel'+#13#10+'Zeile 2'+#13#10+'Zeile 3'; //Laengere Beschreibung
    Quantity := 4.00; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    SellersItemIdentification := 'A0815'; //Artikelnummer
    TaxPercent := 0.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_AE_VATReverseCharge;
    TaxExemptionReason := 'Hiermit erlaube ich mir folgende Rechnung fuer Bauleistungen zu stellen. Die Umsatzsteuer fuer diese Leistung schuldet nach Paragraph 13b UStG der Leistungsempfaenger.'; //!! Muss gleich TaxExemptionReason unten sein in ZUGFeRD Extented
    TaxExemptionReasonCode := 'VATEX-EU-AE'; //!! Muss gleich TaxExemptionReasonCode unten sein in ZUGFeRD Extented (BR-FXEXT-AE-08rev)
    GrossPriceAmount := 50; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 50; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit 0 = wird nicht ausgegeben, entspricht default = 1
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 200.00;
  end;

  inv.TaxAmountTotal := 0.0; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_AE_VATReverseCharge;
    TaxExemptionReason := 'Hiermit erlaube ich mir folgende Rechnung fuer Bauleistungen zu stellen. Die Umsatzsteuer fuer diese Leistung schuldet nach Paragraph 13b UStG der Leistungsempfaenger.';
    TaxExemptionReasonCode := 'VATEX-EU-AE'; //BT-121, optional neben dem Text (BR-AE-10)
    TaxableAmount := 200.0;
    TaxAmount := 0.0;
  end;

  inv.LineAmount := 200.0;         //Summe
  inv.TaxExclusiveAmount := 200.00; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 200.00; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 200.00;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.PayPalOderAndereOnlinezahlungsdienstleister(inv: TInvoice);
var
  suc : Boolean;
begin
  inv.InvoiceNumber := 'R2020-0815';
  inv.InvoiceIssueDate := TInvoiceTestCases.InvoiceIssueDate;          //Rechnungsdatum
  inv.InvoiceDueDate := TInvoiceTestCases.InvoiceDueDate;         //Faelligkeitsdatum
  inv.InvoicePeriodStartDate := TInvoiceTestCases.InvoicePeriodStartDate;
  inv.InvoicePeriodEndDate := TInvoiceTestCases.InvoicePeriodEndDate;
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CommercialInvoice; //Schlussrechnung
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := TInvoiceEmptyLeitwegID.NON_EXISTENT; //B2B ohne Leitweg-ID
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Geschaeftsfuehrer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  '';
  inv.AccountingSupplierParty.Address.StreetName := 'Verkaeuferstrasse 1';
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  //BT-34 Gibt die elektronische Adresse des Verkaeufers an, an die die Antwort auf eine Rechnung gesendet werden kann.
  //Aktuell nur Unterstuetzung fuer schemeID=EM ElectronicMail
  //Weitere Codes auf Anfrage
  //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:eas_4#version
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := 'Kaeuferstrasse 1';
  inv.AccountingCustomerParty.Address.City := 'Kaeuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'DE';
  //bei AccountingCustomerParty nur eine VAT von beiden
  //Die EN16931 laesst ausschliesslich die UStID zu
  inv.AccountingCustomerParty.VATCompanyID := 'DE123456788';
  //inv.AccountingCustomerParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  inv.PaymentID := 'Verwendungszweck ...R2020-0815';
  with inv.PaymentTypes.AddPaymentType do
  begin
    //PaymentMeansCode := ipmc_CreditTransfer; //auch moeglich
    //PaymentMeansCode := ipmc_MutuallyDefined; //auch moeglich
    PaymentMeansCode := ipmc_OnlinePaymentService;
    PaymentMeansInformation := 'https://mypaymentgateway.example.com/resource meine@paypaladresse.de';
  end;

  inv.PaymentTermsType := iptt_None;

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '01'; //Positionsnummer
    Name := 'Kurzinfo Artikel 1'; //Kurztext
    Description := 'Langtext Artikel'+#13#10+'Zeile 2'+#13#10+'Zeile 3'; //Laengere Beschreibung
    Quantity := 1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 360; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 360; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 360;
  end;

  inv.TaxAmountTotal := 68.40; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    TaxableAmount := 360.0;
    TaxAmount := 68.40;
  end;

  inv.LineAmount := 360.0;         //Summe
  inv.TaxExclusiveAmount := 360.00; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 428.40; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 428.40;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.PreiseinheitGroesser1(inv: TInvoice);
var
  suc : Boolean;
begin
  inv.InvoiceNumber := 'R2020-0815';
  inv.InvoiceIssueDate := TInvoiceTestCases.InvoiceIssueDate;          //Rechnungsdatum
  inv.InvoiceDueDate := TInvoiceTestCases.InvoiceDueDate;         //Faelligkeitsdatum
  inv.InvoicePeriodStartDate := TInvoiceTestCases.InvoicePeriodStartDate;
  inv.InvoicePeriodEndDate := TInvoiceTestCases.InvoicePeriodEndDate;
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CommercialInvoice; //Schlussrechnung
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := TInvoiceEmptyLeitwegID.NON_EXISTENT; //B2B ohne Leitweg-ID
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Geschaeftsfuehrer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  '';
  inv.AccountingSupplierParty.Address.StreetName := 'Verkaeuferstrasse 1';
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  //BT-34 Gibt die elektronische Adresse des Verkaeufers an, an die die Antwort auf eine Rechnung gesendet werden kann.
  //Aktuell nur Unterstuetzung fuer schemeID=EM ElectronicMail
  //Weitere Codes auf Anfrage
  //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:eas_4#version
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := 'Kaeuferstrasse 1';
  inv.AccountingCustomerParty.Address.City := 'Kaeuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'DE';
  //bei AccountingCustomerParty nur eine VAT von beiden
  //Die EN16931 laesst ausschliesslich die UStID zu
  inv.AccountingCustomerParty.VATCompanyID := 'DE123456788';
  //inv.AccountingCustomerParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  inv.PaymentTypes.AddPaymentType.PaymentMeansCode := ipmc_InstrumentNotDefined; //Nicht definiert

  inv.PaymentTermsType := iptt_None;

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '01'; //Positionsnummer
    Name := 'Kurzinfo Artikel 1'; //Kurztext
    Description := 'Langtext Artikel'+#13#10+'Zeile 2'+#13#10+'Zeile 3'; //Laengere Beschreibung
    Quantity := 1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 360; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 360; //Netto-Einzelpreis
    BaseQuantity := 10; //Preiseinheit
    BaseQuantityUnitCode := UnitCode; //Preiseinheit Mengeneinheit
    LineAmount := 36;
  end;

  inv.TaxAmountTotal := 6.84; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    TaxableAmount := 36.0;
    TaxAmount := 6.84;
  end;

  inv.LineAmount := 36.0;         //Summe
  inv.TaxExclusiveAmount := 36.00; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 42.84; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 42.84;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.Rechnungskorrektur(inv: TInvoice);
var
  suc : Boolean;
begin
  inv.InvoiceNumber := 'R2020-0815';
  //Korrektur bezieht sich auf Rechnung xxx
  with inv.PrecedingInvoiceReferences.AddPrecedingInvoiceReference do
  begin
    ID := 'R2020-0814';
    IssueDate := TInvoiceTestCases.InvoiceIssueDate-40;
  end;
  inv.InvoiceIssueDate := TInvoiceTestCases.InvoiceIssueDate;          //Rechnungsdatum
  inv.InvoiceDueDate := TInvoiceTestCases.InvoiceDueDate;         //Faelligkeitsdatum
  inv.InvoicePeriodStartDate := TInvoiceTestCases.InvoicePeriodStartDate;
  inv.InvoicePeriodEndDate := TInvoiceTestCases.InvoicePeriodEndDate;
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CorrectedInvoice; //Storno/Rechnungskorrektur
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := TInvoiceEmptyLeitwegID.NON_EXISTENT; //B2B ohne Leitweg-ID
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Geschaeftsfuehrer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  '';
  inv.AccountingSupplierParty.Address.StreetName := 'Verkaeuferstrasse 1';
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  //BT-34 Gibt die elektronische Adresse des Verkaeufers an, an die die Antwort auf eine Rechnung gesendet werden kann.
  //Aktuell nur Unterstuetzung fuer schemeID=EM ElectronicMail
  //Weitere Codes auf Anfrage
  //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:eas_4#version
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := 'Kaeuferstrasse 1';
  inv.AccountingCustomerParty.Address.City := 'Kaeuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'DE';
  //bei AccountingCustomerParty nur eine VAT von beiden
  //Die EN16931 laesst ausschliesslich die UStID zu
  inv.AccountingCustomerParty.VATCompanyID := 'DE123456788';
  //inv.AccountingCustomerParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  inv.PaymentTypes.AddPaymentType.PaymentMeansCode := ipmc_InstrumentNotDefined; //Nicht definiert

  inv.PaymentTermsType := iptt_None;

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '01'; //Positionsnummer
    Name := 'Kurzinfo Artikel 1'; //Kurztext
    Description := 'Langtext Artikel'+#13#10+'Zeile 2'+#13#10+'Zeile 3'; //Laengere Beschreibung
    Quantity := -1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 360; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 360; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := -360;
  end;

  inv.TaxAmountTotal := -68.40; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    TaxableAmount := -360.0;
    TaxAmount := -68.40;
  end;

  inv.LineAmount := -360.0;         //Summe
  inv.TaxExclusiveAmount := -360.00; //Summe ohne MwSt
  inv.TaxInclusiveAmount := -428.40; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := -428.40;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.ThirdPartyPaymentBGDEX09(inv: TInvoice;
  NachlaesseZuschlaegeVerwenden : Boolean);
var
  suc : Boolean;
begin
  inv.InvoiceNumber := 'R2020-0815';
  inv.InvoiceIssueDate := TInvoiceTestCases.InvoiceIssueDate;          //Rechnungsdatum
  inv.InvoiceDueDate := TInvoiceTestCases.InvoiceDueDate;         //Faelligkeitsdatum
  inv.InvoicePeriodStartDate := TInvoiceTestCases.InvoicePeriodStartDate;
  inv.InvoicePeriodEndDate := TInvoiceTestCases.InvoicePeriodEndDate;
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CommercialInvoice; //Schlussrechnung
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := TInvoiceEmptyLeitwegID.NON_EXISTENT; //B2B ohne Leitweg-ID
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Geschaeftsfuehrer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  '';
  inv.AccountingSupplierParty.Address.StreetName := ''; //Nicht wirklich Pflicht
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  //inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  //BT-34 Gibt die elektronische Adresse des Verkaeufers an, an die die Antwort auf eine Rechnung gesendet werden kann.
  //Aktuell nur Unterstuetzung fuer schemeID=EM ElectronicMail
  //Weitere Codes auf Anfrage
  //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:eas_4#version
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';
  //Um valide Rechnung zu erzeugen, weil keine UStID vorhanden ist
  if (inv.AccountingSupplierParty.VATCompanyID = '') and
     (inv.AccountingSupplierParty.CompanyID = '') then
    inv.AccountingSupplierParty.CompanyID := TInvoiceEmptyLeitwegID.NON_EXISTENT;

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := ''; //Nicht wirklich Pflicht
  inv.AccountingCustomerParty.Address.City := 'Kaeuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'DE';
  //bei AccountingCustomerParty nur eine VAT von beiden
  //Die EN16931 laesst ausschliesslich die UStID zu
  //Wenn nur die VATCompanyNumber angegeben wird, liefert die Validierung gegen ZUGFeRD einen Fehler
  inv.AccountingCustomerParty.VATCompanyID := 'DE123456788';
  //inv.AccountingCustomerParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  inv.PaymentTypes.AddPaymentType.PaymentMeansCode := ipmc_InstrumentNotDefined;

  inv.PaymentTermsType := iptt_None;

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '01'; //Positionsnummer
    Name := 'Kurzinfo Artikel 1'; //Kurztext
    Description := 'Langtext Artikel'+#13#10+'Zeile 2'+#13#10+'Zeile 3'; //Laengere Beschreibung
    Quantity := 1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 360; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 360; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 360;
  end;

  if NachlaesseZuschlaegeVerwenden then
  with inv.AllowanceCharges.AddAllowanceCharge do
  begin
    ChargeIndicator := true;
    ReasonCodeCharge := TInvoiceSpecialServiceDescriptionCode.issdc_AAA_Telecommunication;
    Reason := 'Zuschlag fuer Kommunikation';
    BaseAmount := 10.00;
    MultiplierFactorNumeric := 10; //10 Prozent auf 10 EUR
    Amount := 1.00;
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
  end;

  //BG-DEX-09 THIRD PARTY PAYMENT
  //Alle Werte muessen ausgefuellt werden.
  //Summe aller PrepaidPayments muss inv.PayableAmount hinzugefuegt werden
  //!!! gibt aktuell Validierungsprobleme
  with inv.PrepaidPayments.AddPrepaidPayment do
  begin
    ID := 'MobilesBezahlen'; //BT-DEX-001
    PaidAmount := 19.96; //BT-DEX-002
    PaidAmountCurrencyID := 'EUR';
    InstructionID := 'Mobiles Bezahlen (Brutto-Forderung für Fremdleistungen)'; //BT-DEX-003
  end;

  inv.TaxAmountTotal := 68.40; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    TaxableAmount := 360.0;
    TaxAmount := 68.40;
  end;

  inv.LineAmount := 360.0;         //Summe
  inv.TaxExclusiveAmount := 360.00; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 428.40; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 428.40 + 19.96;      //Summe Zahlbar MwSt zzgl. Summe inv.PrepaidPayments

  if NachlaesseZuschlaegeVerwenden then
  begin
    inv.ChargeTotalAmount := 1.00;
    inv.TaxAmountSubtotals[0].TaxableAmount := inv.TaxAmountSubtotals[0].TaxableAmount + 1.00;
    inv.TaxAmountSubtotals[0].TaxAmount := inv.TaxAmountSubtotals[0].TaxAmount+ 0.19;
    inv.TaxAmountTotal := inv.TaxAmountTotal + 0.19;
    inv.TaxExclusiveAmount := inv.TaxExclusiveAmount - inv.AllowanceTotalAmount + inv.ChargeTotalAmount;
    inv.TaxInclusiveAmount := inv.TaxInclusiveAmount + 1.00 + 0.19;
    inv.PayableAmount := inv.PayableAmount + 1.00 + 0.19;
  end;
end;

class procedure TInvoiceTestCases.TitelPositionsgruppen(inv: TInvoice);
var
  suc : Boolean;
begin
  //Die Validierungswarnung scheint derzeit noch normal zu sein.
  //[UBL-CR-646]-A UBL invoice should not include the InvoiceLine SubInvoiceLine

  inv.InvoiceNumber := 'R2020-0815';
  inv.InvoiceIssueDate := TInvoiceTestCases.InvoiceIssueDate;          //Rechnungsdatum
  inv.InvoiceDueDate := TInvoiceTestCases.InvoiceDueDate;         //Faelligkeitsdatum
  inv.InvoicePeriodStartDate := TInvoiceTestCases.InvoicePeriodStartDate;
  inv.InvoicePeriodEndDate := TInvoiceTestCases.InvoicePeriodEndDate;
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CommercialInvoice; //Schlussrechnung
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := '991-01484-64'; //Leitweg-ID - wird vom Rechnungsempfaenger dem Rechnungsersteller zur Verfuegung gestellt
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Geschaeftsfuehrer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  '';
  inv.AccountingSupplierParty.Address.StreetName := 'Verkaeuferstrasse 1';
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  //BT-34 Gibt die elektronische Adresse des Verkaeufers an, an die die Antwort auf eine Rechnung gesendet werden kann.
  //Aktuell nur Unterstuetzung fuer schemeID=EM ElectronicMail
  //Weitere Codes auf Anfrage
  //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:eas_4#version
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := 'Kaeuferstrasse 1';
  inv.AccountingCustomerParty.Address.City := 'Kaeuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'DE';
  //bei AccountingCustomerParty nur eine VAT von beiden
  //Die EN16931 laesst ausschliesslich die UStID zu
  inv.AccountingCustomerParty.VATCompanyID := 'DE123456788';
  //inv.AccountingCustomerParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingCustomerParty.ContactName := 'Mueller';
  inv.AccountingCustomerParty.ContactTelephone := '030 1508';
  inv.AccountingCustomerParty.ContactElectronicMail := 'mueller@kunde.de';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  inv.PaymentID := 'Verwendungszweck der Ueberweisung...R2020-0815';
  with inv.PaymentTypes.AddPaymentType do
  begin
    PaymentMeansCode := ipmc_SEPACreditTransfer; //Ueberweisung
    FinancialAccount := 'DE75512108001245126199'; //dies ist eine nicht existerende aber valide IBAN als test dummy
    FinancialAccountName := 'Fa. XY';
  end;

  inv.PaymentTermsType := iptt_Net;
  inv.PaymentTermNetNote := Format('Zahlbar bis zum %s ohne Abzug.',[FormatDateTime('dd.mm.yyyy',inv.InvoiceDueDate)]);

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '01'; //Positionsnummer
    //Note : String; //Hinweis
    Name := 'Kurzinfo Titel'; //Kurztext
    Quantity := 1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 400; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 400; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 400;

    with SubInvoiceLines.AddInvoiceLine do
    begin
      ID := '01.01'; //Positionsnummer
      Name := 'Kurzinfo Artikel 1'; //Kurztext
      Description := 'Langtext Artikel'+#13#10+'Zeile 2'+#13#10+'Zeile 3'; //Laengere Beschreibung
      Quantity := 4; //Menge
      UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
      SellersItemIdentification := 'A0815'; //Artikelnummer
      TaxPercent := 19.0; //MwSt
      TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
      GrossPriceAmount := 50; //Brutto-Einzelpreis
      DiscountOnTheGrossPrice := 0;
      NetPriceAmount := 50; //Netto-Einzelpreis
      BaseQuantity := 0; //Preiseinheit 0 = wird nicht ausgegeben, entspricht default = 1
      BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
      LineAmount := 200;
    end;
    with SubInvoiceLines.AddInvoiceLine do
    begin
      ID := '01.02'; //Positionsnummer
      Name := 'Kurzinfo Artikel 2'; //Kurztext
      Description := 'Langtext Artikel'+#13#10+'Zeile 2'+#13#10+'Zeile 3'; //Laengere Beschreibung
      Quantity := 4; //Menge
      UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
      SellersItemIdentification := 'A0816'; //Artikelnummer
      TaxPercent := 19.0; //MwSt
      TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
      GrossPriceAmount := 50; //Brutto-Einzelpreis
      DiscountOnTheGrossPrice := 0;
      NetPriceAmount := 50; //Netto-Einzelpreis
      BaseQuantity := 0; //Preiseinheit 0 = wird nicht ausgegeben, entspricht default = 1
      BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
      LineAmount := 200;
    end;
    //Nachlass
//    with AllowanceCharges.AddAllowanceCharge do
//    begin
//      ChargeIndicator := false;
//      ReasonCodeAllowance := TInvoiceAllowanceOrChargeIdentCode.iacic_Discount;
//      BaseAmount := 400.00;
//      MultiplierFactorNumeric := 10; //10 Prozent auf 400 EUR
//      Amount := 40.00;
//      LineAmount := LineAmount - Amount; //Gesamtsumme der oberen InvoiceLine reduzieren
//    end;
  end;

  inv.TaxAmountTotal := 76.00; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    TaxableAmount := 400.0;
    TaxAmount := 76.00;
  end;

  inv.LineAmount := 400.0;         //Summe
  inv.TaxExclusiveAmount := 400.00; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 476.00; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 476.00;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.TitelPositionsgruppenExtended(inv: TInvoice);
var
  suc : Boolean;
begin
  //Titel/Positionsgruppen wie oben, dazu die Untertypen aus ZUGFeRD/Factur-X EXTENDED
  //(BT-X-8): der Titel ist eine reine Zwischensumme ohne Steuerkategorie, eine
  //zusaetzliche Unterposition ist nur Information und zaehlt nicht in die Summen
  TitelPositionsgruppen(inv);
  inv.InvoiceLines[0].TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_None;
  inv.InvoiceLines[0].TaxPercent := 0;
  with inv.InvoiceLines[0].SubInvoiceLines.AddInvoiceLine do
  begin
    ID := '01.03'; //Positionsnummer
    LineStatusReasonCode := ilsrc_Information; //zaehlt nicht in BT-106 und nicht in den Titelbetrag
    Name := 'Montage (im Preis enthalten)'; //Kurztext
    Quantity := 1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 50; //Brutto-Einzelpreis
    NetPriceAmount := 50; //Netto-Einzelpreis
    LineAmount := 50;
  end;
end;

class procedure TInvoiceTestCases.UnterpositionenMehrstufig(inv: TInvoice);
var
  pos1,modul : TInvoiceLine;

  //Legt eine Position mit Menge, Einzelpreis und Betrag an. Negative Preise sind
  //verboten (BR-27/BR-28), ein Abschlag wird deshalb als negative Menge mit
  //positivem Preis geschrieben, der Positionsbetrag (BT-131) ist dann negativ.
  function AddLine(_Lines : TInvoiceLines; const _ID,_Name,_ArtNr : String;
    _Quantity : double; _Price,_Amount : Currency) : TInvoiceLine;
  var
    suc : Boolean;
  begin
    Result := _Lines.AddInvoiceLine;
    Result.ID := _ID;
    Result.Name := _Name;
    Result.SellersItemIdentification := _ArtNr;
    Result.Quantity := _Quantity;
    Result.UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc);
    Result.TaxPercent := 19.0;
    Result.TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    Result.GrossPriceAmount := _Price;
    Result.NetPriceAmount := _Price;
    Result.LineAmount := _Amount;
  end;

begin
  //Unterpositionen ueber drei Ebenen (Position, Modul, Modulbestandteil), wie sie
  //eine Kalkulation mit Artikelmodulen erzeugt. Moeglich in XRechnung UBL
  //(Extension), Peppol und ZUGFeRD/Factur-X EXTENDED.
  //- Jede Ebene traegt ihre eigene, absolute Menge: Modul 01.02 hat die Menge 2,
  //  seine Bestandteile stehen deshalb mit doppelter Menge darunter.
  //- Der Betrag jeder Oberposition ist die Summe ihrer direkten Unterpositionen
  //  (BR-FXEXT-08 je Ebene).
  //- Die Kalkulationsdifferenz zum Katalogpreis ist eine eigene Unterposition mit
  //  negativer Menge und positivem Preis.
  //- Positionsnummern sind rechnungsweit eindeutig, weil CII die Oberposition ueber
  //  ihre Nummer referenziert (BT-X-304).
  TitelPositionsgruppen(inv);
  inv.InvoiceLines.Clear;
  inv.TaxAmountSubtotals.Clear;

  pos1 := AddLine(inv.InvoiceLines,'01','Waschrinne','',1,5838.10,5838.10);

  modul := AddLine(pos1.SubInvoiceLines,'01.01','Modul Waschrinne','999',1,1912.80,1912.80);
  AddLine(modul.SubInvoiceLines,'01.01.01','Einfachkante','C-K01-3',1,1255.70,1255.70);
  AddLine(modul.SubInvoiceLines,'01.01.02','Schuerze buendig','C-WTS0000-3',1,556.95,556.95);
  AddLine(modul.SubInvoiceLines,'01.01.03','Waschbecken','C-FIVE0800-3',1,2429.05,2429.05);
  AddLine(modul.SubInvoiceLines,'01.01.04','Unterbau','FI00861',1,0,0);
  AddLine(modul.SubInvoiceLines,'01.01.05','Bohrung','SE00100',2,22.00,44.00);
  AddLine(modul.SubInvoiceLines,'01.01.06','Kalkulationsdifferenz zum Katalogpreis','',-1,2372.90,-2372.90);

  modul := AddLine(pos1.SubInvoiceLines,'01.02','Modul Waschrinne','999',2,1912.80,3825.60);
  AddLine(modul.SubInvoiceLines,'01.02.01','Einfachkante','C-K01-3',2,1255.70,2511.40);
  AddLine(modul.SubInvoiceLines,'01.02.02','Schuerze buendig','C-WTS0000-3',2,556.95,1113.90);
  AddLine(modul.SubInvoiceLines,'01.02.03','Waschbecken','C-FIVE0800-3',2,2429.05,4858.10);
  AddLine(modul.SubInvoiceLines,'01.02.04','Unterbau','FI00861',2,0,0);
  AddLine(modul.SubInvoiceLines,'01.02.05','Bohrung','SE00100',4,22.00,88.00);
  AddLine(modul.SubInvoiceLines,'01.02.06','Kalkulationsdifferenz zum Katalogpreis','',-2,2372.90,-4745.80);

  AddLine(pos1.SubInvoiceLines,'01.03','Konsole verzinkt 400 mm','0016039-0',3,12.50,37.50);
  AddLine(pos1.SubInvoiceLines,'01.04','Konsole verzinkt 550 mm','0016041-0',3,14.80,44.40);
  AddLine(pos1.SubInvoiceLines,'01.05','Aluwinkel','0016049-0',2,8.90,17.80);

  AddLine(inv.InvoiceLines,'02','Verpackung/Transport','VERSAND40',1,150.00,150.00);

  //UBL zaehlt die Oberpositionen der obersten Ebene, CII EXTENDED die DETAIL-Positionen,
  //beides ergibt 5838,10 + 150,00
  inv.TaxAmountTotal := 1137.74; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    TaxableAmount := 5988.10;
    TaxAmount := 1137.74;
  end;

  inv.LineAmount := 5988.10;         //Summe
  inv.TaxExclusiveAmount := 5988.10; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 7125.84; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 7125.84;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.Metallzuschlag(inv: TInvoice);
var
  zeile : TInvoiceLine;

  //Legt eine Position an: Grundpreis (enthaelt den Rohstoff zur
  //Basisnotierung), Betrag inklusive Nachlaessen und Zuschlaegen (BT-131)
  function AddLine(const _ID,_Name,_ArtNr : String; _Quantity : double;
    _UnitCode : TInvoiceUnitCode; _Price,_Amount : Currency) : TInvoiceLine;
  begin
    Result := inv.InvoiceLines.AddInvoiceLine;
    Result.ID := _ID;
    Result.Name := _Name;
    Result.SellersItemIdentification := _ArtNr;
    Result.Quantity := _Quantity;
    Result.UnitCode := _UnitCode;
    Result.TaxPercent := 19.0;
    Result.TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    Result.GrossPriceAmount := _Price;
    Result.NetPriceAmount := _Price;
    Result.LineAmount := _Amount;
  end;

  //Rohstoffzuschlag als Positionszuschlag (BG-28) mit der Berechnungsgrundlage
  //als Artikelattribute (BG-32, BT-160/BT-161). Die Codeliste UNTDID 7161 hat
  //keinen Code fuer Metall- oder Rohstoffzuschlaege (AAJ ist dort nicht
  //enthalten, BR-CL-20), deshalb nur der Grund als Text (BT-144). Der
  //Datanorm-Rohstoffmerker (CU, MS, AG ...) steht im Grund und in den
  //Attributnamen, damit jedes Attribut seinem Zuschlag zugeordnet bleibt, auch
  //wenn eine Position mehrere Rohstoffe traegt.
  procedure AddRohstoffzuschlag(_Line : TInvoiceLine; const _Reason,_Merker,_Gewicht,
    _Notierung,_Basis : String; _Amount : Currency);

    procedure AddAttribute(const _Name,_Value : String);
    begin
      with _Line.ItemAttributes.AddItemAttribute do
      begin
        Name := _Name;
        Value := _Value;
      end;
    end;

  begin
    with _Line.AllowanceCharges.AddAllowanceCharge do
    begin
      ChargeIndicator := true;
      Reason := _Reason;
      Amount := _Amount;
    end;
    AddAttribute('Rohstoffgewicht '+_Merker,_Gewicht);
    AddAttribute('Rohstoffnotierung '+_Merker,_Notierung);
    AddAttribute('Rohstoffbasis '+_Merker,_Basis);
  end;

begin
  //Rohstoff- bzw. Metallzuschlaege, wie sie Elektro- und SHK-Betriebe aus
  //Datanorm (Kupfergewicht und Kupferbasis im B-Satz, Rohstoff-Zuschlagssaetze
  //im Z-Satz) oder aus dem Grosshandel per IDS uebernehmen.
  //- Der Positionspreis ist der Grundpreis; er enthaelt den Rohstoff zur
  //  Basisnotierung (z. B. Kupferbasis 150 EUR/100 kg).
  //- Der Zuschlag deckt die Differenz zur Tagesnotierung und ist ein eigener
  //  Positionszuschlag (BG-28): Rohstoffgewicht x (Tagesnotierung - Basisnotierung).
  //- Die Berechnungsgrundlage steht als Artikelattribut an der Position, damit
  //  der Empfaenger den Zuschlag nachrechnen kann.
  //- Ein Rabatt gilt nur fuer den Grundpreis und ist ein eigener
  //  Positionsnachlass (BG-27).
  //- Fuer andere Rohstoffe (Aluminium, Blei, Zink, Nickel, Gold ...) aendern
  //  sich nur Text, Merker und Werte.
  TitelPositionsgruppen(inv);
  inv.InvoiceLines.Clear;
  inv.TaxAmountSubtotals.Clear;

  //Elektro: 100 m Mantelleitung, Kupferzahl 43 kg/km = 4,3 kg je 100 m;
  //(812,34 - 150,00) EUR/100 kg x 4,3 kg = 28,48 EUR; 10 % Rabatt nur auf
  //den Grundpreis (85,00 EUR)
  zeile := AddLine('1','Mantelleitung NYM-J 3x1,5 mm2','NYM-J3X1,5',100,TInvoiceUnitCode.iuc_metre,0.85,104.98);
  with zeile.AllowanceCharges.AddAllowanceCharge do
  begin
    ChargeIndicator := false;
    ReasonCodeAllowance := TInvoiceAllowanceOrChargeIdentCode.iacic_Discount;
    Reason := 'Rabatt auf den Grundpreis (ohne Metallzuschlag)';
    BaseAmount := 85.00;
    MultiplierFactorNumeric := 10;
    Amount := 8.50;
  end;
  AddRohstoffzuschlag(zeile,'Metallzuschlag Kupfer (CU)','CU','4,3 kg je 100 m',
    '812,34 EUR/100 kg vom 29.08.2026','150,00 EUR/100 kg',28.48);

  //SHK: 25 m Kupferrohr 15 x 1 mm, 39,1 kg je 100 m = 9,775 kg;
  //(812,34 - 150,00) EUR/100 kg x 9,775 kg = 64,74 EUR
  zeile := AddLine('2','Kupferrohr 15 x 1 mm, Stange 5 m','CU15X1',25,TInvoiceUnitCode.iuc_metre,4.10,167.24);
  AddRohstoffzuschlag(zeile,'Metallzuschlag Kupfer (CU)','CU','39,1 kg je 100 m',
    '812,34 EUR/100 kg vom 29.08.2026','150,00 EUR/100 kg',64.74);

  //SHK: 10 Kugelhaehne aus Messing, je 0,35 kg = 3,5 kg;
  //(520,00 - 280,00) EUR/100 kg x 3,5 kg = 8,40 EUR
  zeile := AddLine('3','Kugelhahn DN 20 Messing','KH-DN20-MS',10,TInvoiceUnitCode.iuc_piece,18.40,192.40);
  AddRohstoffzuschlag(zeile,'Metallzuschlag Messing (MS)','MS','0,35 kg je Stk',
    'MS 58 520,00 EUR/100 kg vom 29.08.2026','280,00 EUR/100 kg',8.40);

  //SHK: 1 kg Silberhartlot mit 45 % Silber = 450 g; die Basis ist 0, der
  //Grundpreis enthaelt kein Silber: 0,95 EUR/g x 450 g = 427,50 EUR
  zeile := AddLine('4','Silberhartlot L-Ag45, 2 mm','AG45-2',1,TInvoiceUnitCode.iuc_kilogram,85.00,512.50);
  AddRohstoffzuschlag(zeile,'Edelmetallzuschlag Silber (AG)','AG','450 g je kg (45 %)',
    '950,00 EUR/kg vom 29.08.2026','0,00 EUR/kg',427.50);

  //104,98 + 167,24 + 192,40 + 512,50 = 977,12
  inv.TaxAmountTotal := 185.65; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    TaxableAmount := 977.12;
    TaxAmount := 185.65;
  end;

  inv.LineAmount := 977.12;         //Summe
  inv.TaxExclusiveAmount := 977.12; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 1162.77; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 1162.77;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.Zahlungsempfaenger(inv: TInvoice);
var
  suc : Boolean;
begin
  inv.InvoiceNumber := 'R2020-0815';
  inv.InvoiceIssueDate := TInvoiceTestCases.InvoiceIssueDate;          //Rechnungsdatum
  inv.InvoiceDueDate := TInvoiceTestCases.InvoiceDueDate;         //Faelligkeitsdatum
  inv.InvoicePeriodStartDate := TInvoiceTestCases.InvoicePeriodStartDate;
  inv.InvoicePeriodEndDate := TInvoiceTestCases.InvoicePeriodEndDate;
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CommercialInvoice; //Schlussrechnung
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := TInvoiceEmptyLeitwegID.NON_EXISTENT; //B2B ohne Leitweg-ID
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Geschaeftsfuehrer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;
  with inv.Notes.AddNote do
    Content := 'Die Forderung aus dieser Rechnung wurde an die Factoring GmbH abgetreten. Zahlungen mit befreiender Wirkung nur an die Factoring GmbH.';

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  '';
  inv.AccountingSupplierParty.Address.StreetName := 'Verkaeuferstrasse 1';
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := 'Kaeuferstrasse 1';
  inv.AccountingCustomerParty.Address.City := 'Kaeuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'DE';
  inv.AccountingCustomerParty.VATCompanyID := 'DE123456788';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //BG-10 Zahlungsempfaenger, abweichend vom Verkaeufer (Factoring)
  inv.PayeeParty.Name := 'Factoring GmbH'; //BT-59, Pflicht wenn BG-10 vorhanden (BR-17)
  inv.PayeeParty.Identifier := '4000001000005'; //BT-60 GLN
  inv.PayeeParty.IdentifierSchemeID := '0088'; //BT-60-1, ohne Schema in CII als ram:ID
  inv.PayeeParty.CompanyID := 'HRB 12345'; //BT-61 Handelsregisternummer
  inv.PayeeParty.CompanyIDSchemeID := ''; //BT-61-1 optional

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  inv.PaymentID := 'Verwendungszweck ...R2020-0815';
  with inv.PaymentTypes.AddPaymentType do
  begin
    PaymentMeansCode := ipmc_SEPACreditTransfer; //Ueberweisung auf das Konto des Zahlungsempfaengers
    FinancialAccount := 'DE75512108001245126199'; //dies ist eine nicht existerende aber valide IBAN als test dummy
    FinancialAccountName := 'Factoring GmbH';
  end;

  inv.PaymentTermsType := iptt_None;

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '01'; //Positionsnummer
    Name := 'Kurzinfo Artikel 1'; //Kurztext
    Description := 'Langtext Artikel'; //Laengere Beschreibung
    Quantity := 1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 360; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 360; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 360;
  end;

  inv.TaxAmountTotal := 68.40; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    TaxableAmount := 360.0;
    TaxAmount := 68.40;
  end;

  inv.LineAmount := 360.0;         //Summe
  inv.TaxExclusiveAmount := 360.00; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 428.40; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 428.40;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.LieferortOhneSchema(inv: TInvoice);
var
  suc : Boolean;
begin
  inv.InvoiceNumber := 'R2020-0815';
  inv.InvoiceIssueDate := TInvoiceTestCases.InvoiceIssueDate;          //Rechnungsdatum
  inv.InvoiceDueDate := TInvoiceTestCases.InvoiceDueDate;         //Faelligkeitsdatum
  inv.InvoicePeriodStartDate := TInvoiceTestCases.InvoicePeriodStartDate;
  inv.InvoicePeriodEndDate := TInvoiceTestCases.InvoicePeriodEndDate;
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CommercialInvoice; //Schlussrechnung
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := TInvoiceEmptyLeitwegID.NON_EXISTENT; //B2B ohne Leitweg-ID
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Geschaeftsfuehrer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  '';
  inv.AccountingSupplierParty.Address.StreetName := 'Verkaeuferstrasse 1';
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := 'Kaeuferstrasse 1';
  inv.AccountingCustomerParty.Address.City := 'Kaeuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'DE';
  inv.AccountingCustomerParty.VATCompanyID := 'DE123456788';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //BG-13/BG-15 Lieferort mit eigener Kennung BT-71, die keinem Schema angehoert
  //(z.B. eine interne Lieferstellennummer). BT-71-1 ist optional: ein leeres Schema
  //schreibt UBL ohne schemeID und CII als ram:ID statt ram:GlobalID.
  //Ohne Zuweisung bleibt die Vorgabe 0088 (GLN).
  inv.DeliveryInformation.Name := 'Baustelle Nord'; //BT-70
  inv.DeliveryInformation.LocationIdentifier := 'LS-4711'; //BT-71
  inv.DeliveryInformation.LocationIdentifierSchemeID := ''; //BT-71-1, hier bewusst leer
  inv.DeliveryInformation.Address.StreetName := 'Lieferstrasse 1';
  inv.DeliveryInformation.Address.City := 'Lieferstadt';
  inv.DeliveryInformation.Address.PostalZone := '05678';
  inv.DeliveryInformation.Address.CountryCode := 'DE';

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  inv.PaymentID := 'Verwendungszweck ...R2020-0815';
  with inv.PaymentTypes.AddPaymentType do
  begin
    PaymentMeansCode := ipmc_SEPACreditTransfer; //Ueberweisung
    FinancialAccount := 'DE75512108001245126199'; //dies ist eine nicht existerende aber valide IBAN als test dummy
    FinancialAccountName := 'Verkaeufername';
  end;

  inv.PaymentTermsType := iptt_None;

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '01'; //Positionsnummer
    Name := 'Kurzinfo Artikel 1'; //Kurztext
    Description := 'Langtext Artikel'; //Laengere Beschreibung
    Quantity := 1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 360; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 360; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 360;
  end;

  inv.TaxAmountTotal := 68.40; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    TaxableAmount := 360.0;
    TaxAmount := 68.40;
  end;

  inv.LineAmount := 360.0;         //Summe
  inv.TaxExclusiveAmount := 360.00; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 428.40; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 428.40;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.KontaktVerkaeuferOhneTelefonEmail(inv: TInvoice);
var
  suc : Boolean;
begin
  inv.InvoiceNumber := 'R2020-0815';
  inv.InvoiceIssueDate := TInvoiceTestCases.InvoiceIssueDate;          //Rechnungsdatum
  inv.InvoiceDueDate := TInvoiceTestCases.InvoiceDueDate;         //Faelligkeitsdatum
  inv.InvoicePeriodStartDate := TInvoiceTestCases.InvoicePeriodStartDate;
  inv.InvoicePeriodEndDate := TInvoiceTestCases.InvoicePeriodEndDate;
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CommercialInvoice; //Schlussrechnung
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := TInvoiceEmptyLeitwegID.NON_EXISTENT; //B2B ohne Leitweg-ID
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Geschaeftsfuehrer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  '';
  inv.AccountingSupplierParty.Address.StreetName := 'Verkaeuferstrasse 1';
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  //BG-6 ohne Telefon (BT-42) und E-Mail (BT-43): ausserhalb von XRechnung (BR-DE-6/7)
  //optional. Die Bibliothek laesst die leeren Elemente dann weg.
  inv.AccountingSupplierParty.ContactTelephone := '';
  inv.AccountingSupplierParty.ContactElectronicMail := '';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := 'Kaeuferstrasse 1';
  inv.AccountingCustomerParty.Address.City := 'Wien';
  //Kaeufer im Ausland: Peppol verlangt Telefon und E-Mail des Verkaeufers,
  //wenn Verkaeufer und Kaeufer beide in Deutschland sitzen (DE-R-006/007)
  inv.AccountingCustomerParty.Address.PostalZone := '1010';
  inv.AccountingCustomerParty.Address.CountryCode := 'AT';
  inv.AccountingCustomerParty.VATCompanyID := 'ATU12345678';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  inv.PaymentID := 'Verwendungszweck ...R2020-0815';
  with inv.PaymentTypes.AddPaymentType do
  begin
    PaymentMeansCode := ipmc_SEPACreditTransfer; //Ueberweisung
    FinancialAccount := 'DE75512108001245126199'; //dies ist eine nicht existerende aber valide IBAN als test dummy
    FinancialAccountName := 'Verkaeufername';
  end;

  inv.PaymentTermsType := iptt_None;

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '01'; //Positionsnummer
    Name := 'Kurzinfo Artikel 1'; //Kurztext
    Description := 'Langtext Artikel'; //Laengere Beschreibung
    Quantity := 1; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 360; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 360; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 360;
  end;

  inv.TaxAmountTotal := 68.40; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    TaxableAmount := 360.0;
    TaxAmount := 68.40;
  end;

  inv.LineAmount := 360.0;         //Summe
  inv.TaxExclusiveAmount := 360.00; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 428.40; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 428.40;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.MengeneinheitAlsText(inv: TInvoice);
begin
  inv.InvoiceNumber := 'R2020-0815';
  inv.InvoiceIssueDate := TInvoiceTestCases.InvoiceIssueDate;          //Rechnungsdatum
  inv.InvoiceDueDate := TInvoiceTestCases.InvoiceDueDate;         //Faelligkeitsdatum
  inv.InvoicePeriodStartDate := TInvoiceTestCases.InvoicePeriodStartDate;
  inv.InvoicePeriodEndDate := TInvoiceTestCases.InvoicePeriodEndDate;
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CommercialInvoice; //Schlussrechnung
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := TInvoiceEmptyLeitwegID.NON_EXISTENT; //B2B ohne Leitweg-ID
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Geschaeftsfuehrer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  '';
  inv.AccountingSupplierParty.Address.StreetName := 'Verkaeuferstrasse 1';
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := 'Kaeuferstrasse 1';
  inv.AccountingCustomerParty.Address.City := 'Kaeuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'DE';
  inv.AccountingCustomerParty.VATCompanyID := 'DE123456788';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  inv.PaymentID := 'Verwendungszweck ...R2020-0815';
  with inv.PaymentTypes.AddPaymentType do
  begin
    PaymentMeansCode := ipmc_SEPACreditTransfer; //Ueberweisung
    FinancialAccount := 'DE75512108001245126199'; //dies ist eine nicht existerende aber valide IBAN als test dummy
    FinancialAccountName := 'Verkaeufername';
  end;

  inv.PaymentTermsType := iptt_None;

  //Mengeneinheiten, die TInvoiceUnitCode nicht kennt, werden als Text uebergeben.
  //Ist UnitCodeText bzw. BaseQuantityUnitCodeText gesetzt, wird dieser Code statt des
  //Enum-Werts geschrieben; der Enum-Wert darf dann iuc_None bleiben.
  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '01'; //Positionsnummer
    Name := 'Wartung Serveranlage'; //Kurztext
    Quantity := 3; //Menge
    UnitCode := TInvoiceUnitCode.iuc_None;
    UnitCodeText := 'E48'; //BT-130 service unit (UN/ECE Rec 20)
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 120; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 120; //Netto-Einzelpreis
    BaseQuantity := 1; //Preiseinheit
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None;
    BaseQuantityUnitCodeText := 'E48'; //BT-150, auch ohne Enum-Wert
    LineAmount := 360;
  end;
  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '02'; //Positionsnummer
    Name := 'Schrauben M6, Karton'; //Kurztext
    Quantity := 2; //Menge
    UnitCode := TInvoiceUnitCode.iuc_None;
    UnitCodeText := 'XBX'; //BT-130 box (UN/ECE Rec 21 mit X davor)
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 25; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 25; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 50;
  end;

  inv.TaxAmountTotal := 77.90; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    TaxableAmount := 410.0;
    TaxAmount := 77.90;
  end;

  inv.LineAmount := 410.0;         //Summe
  inv.TaxExclusiveAmount := 410.00; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 487.90; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 487.90;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.VierNachkommastellen(inv: TInvoice);
var
  suc : Boolean;
begin
  inv.InvoiceNumber := 'R2020-0815';
  inv.InvoiceIssueDate := TInvoiceTestCases.InvoiceIssueDate;          //Rechnungsdatum
  inv.InvoiceDueDate := TInvoiceTestCases.InvoiceDueDate;         //Faelligkeitsdatum
  inv.InvoicePeriodStartDate := TInvoiceTestCases.InvoicePeriodStartDate;
  inv.InvoicePeriodEndDate := TInvoiceTestCases.InvoicePeriodEndDate;
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CommercialInvoice; //Schlussrechnung
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := TInvoiceEmptyLeitwegID.NON_EXISTENT; //B2B ohne Leitweg-ID
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Geschaeftsfuehrer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  '';
  inv.AccountingSupplierParty.Address.StreetName := ''; //Nicht wirklich Pflicht
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  //inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  //BT-34 Gibt die elektronische Adresse des Verkaeufers an, an die die Antwort auf eine Rechnung gesendet werden kann.
  //Aktuell nur Unterstuetzung fuer schemeID=EM ElectronicMail
  //Weitere Codes auf Anfrage
  //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:eas_4#version
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';
  //Um valide Rechnung zu erzeugen, weil keine UStID vorhanden ist
  if (inv.AccountingSupplierParty.VATCompanyID = '') and
     (inv.AccountingSupplierParty.CompanyID = '') then
    inv.AccountingSupplierParty.CompanyID := TInvoiceEmptyLeitwegID.NON_EXISTENT;

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := ''; //Nicht wirklich Pflicht
  inv.AccountingCustomerParty.Address.City := 'Kaeuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'DE';
  //bei AccountingCustomerParty nur eine VAT von beiden
  //Die EN16931 laesst ausschliesslich die UStID zu
  //Wenn nur die VATCompanyNumber angegeben wird, liefert die Validierung gegen ZUGFeRD einen Fehler
  inv.AccountingCustomerParty.VATCompanyID := 'DE123456788';
  //inv.AccountingCustomerParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  inv.PaymentTypes.AddPaymentType.PaymentMeansCode := ipmc_InstrumentNotDefined;

  inv.PaymentTermsType := iptt_None;

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '01'; //Positionsnummer
    Name := 'Kurzinfo Artikel 1'; //Kurztext
    Description := 'Langtext Artikel'+#13#10+'Zeile 2'+#13#10+'Zeile 3'; //Laengere Beschreibung
    Quantity := 2; //Menge
    UnitCode := TInvoiceUnitCodeHelper.MapUnitOfMeasure('Stk',suc); //Mengeneinheit
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 4.1235; //Brutto-Einzelpreis
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 4.1235; //Netto-Einzelpreis
    BaseQuantity := 0; //Preiseinheit
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_None; //Preiseinheit Mengeneinheit
    LineAmount := 8.25;
  end;

  inv.TaxAmountTotal := 1.57; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    TaxableAmount := 8.25;
    TaxAmount := 1.57;
  end;

  inv.LineAmount := 8.25;         //Summe
  inv.TaxExclusiveAmount := 8.25; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 9.82; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 9.82;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.BasismengeNachkommastellen(inv: TInvoice);
var
  suc : Boolean;
begin
  inv.InvoiceNumber := 'R2020-0815';
  inv.InvoiceIssueDate := TInvoiceTestCases.InvoiceIssueDate;          //Rechnungsdatum
  inv.InvoiceDueDate := TInvoiceTestCases.InvoiceDueDate;         //Faelligkeitsdatum
  inv.InvoicePeriodStartDate := TInvoiceTestCases.InvoicePeriodStartDate;
  inv.InvoicePeriodEndDate := TInvoiceTestCases.InvoicePeriodEndDate;
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CommercialInvoice; //Schlussrechnung
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := TInvoiceEmptyLeitwegID.NON_EXISTENT; //B2B ohne Leitweg-ID
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Geschaeftsfuehrer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  '';
  inv.AccountingSupplierParty.Address.StreetName := ''; //Nicht wirklich Pflicht
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  //inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  //BT-34 Gibt die elektronische Adresse des Verkaeufers an, an die die Antwort auf eine Rechnung gesendet werden kann.
  //Aktuell nur Unterstuetzung fuer schemeID=EM ElectronicMail
  //Weitere Codes auf Anfrage
  //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:eas_4#version
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';
  //Um valide Rechnung zu erzeugen, weil keine UStID vorhanden ist
  if (inv.AccountingSupplierParty.VATCompanyID = '') and
     (inv.AccountingSupplierParty.CompanyID = '') then
    inv.AccountingSupplierParty.CompanyID := TInvoiceEmptyLeitwegID.NON_EXISTENT;

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := ''; //Nicht wirklich Pflicht
  inv.AccountingCustomerParty.Address.City := 'Kaeuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'DE';
  //bei AccountingCustomerParty nur eine VAT von beiden
  //Die EN16931 laesst ausschliesslich die UStID zu
  //Wenn nur die VATCompanyNumber angegeben wird, liefert die Validierung gegen ZUGFeRD einen Fehler
  inv.AccountingCustomerParty.VATCompanyID := 'DE123456788';
  //inv.AccountingCustomerParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  inv.PaymentTypes.AddPaymentType.PaymentMeansCode := ipmc_InstrumentNotDefined;

  inv.PaymentTermsType := iptt_None;

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '01'; //Positionsnummer
    Name := 'Kurzinfo Artikel 1'; //Kurztext
    Description := 'Langtext Artikel'+#13#10+'Zeile 2'+#13#10+'Zeile 3'; //Laengere Beschreibung
    Quantity := 4; //Menge in Kubikmeter
    UnitCode := TInvoiceUnitCode.iuc_cubic_metre; //Mengeneinheit
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 0.05; //Brutto-Einzelpreis je 0.001 m3
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 0.05; //Netto-Einzelpreis je 0.001 m3
    BaseQuantity := 0.001; //Preiseinheit mit 3 Nachkommastellen
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_cubic_metre; //wie UnitCode (PEPPOL-EN16931-R130)
    LineAmount := 200.00; //4 * 0.05 / 0.001 (PEPPOL-EN16931-R120)
  end;

  inv.TaxAmountTotal := 38.00; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    TaxableAmount := 200.00;
    TaxAmount := 38.00;
  end;

  inv.LineAmount := 200.00;        //Summe
  inv.TaxExclusiveAmount := 200.00; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 238.00; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 238.00;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.MengeEinzelpreisNachkommastellen(inv: TInvoice);
begin
  inv.InvoiceNumber := 'R2020-0815';
  inv.InvoiceIssueDate := TInvoiceTestCases.InvoiceIssueDate;          //Rechnungsdatum
  inv.InvoiceDueDate := TInvoiceTestCases.InvoiceDueDate;         //Faelligkeitsdatum
  inv.InvoicePeriodStartDate := TInvoiceTestCases.InvoicePeriodStartDate;
  inv.InvoicePeriodEndDate := TInvoiceTestCases.InvoicePeriodEndDate;
  inv.InvoiceTypeCode := TInvoiceTypeCode.itc_CommercialInvoice; //Schlussrechnung
  inv.InvoiceCurrencyCode := 'EUR';
  inv.TaxCurrencyCode := 'EUR';
  inv.BuyerReference := TInvoiceEmptyLeitwegID.NON_EXISTENT; //B2B ohne Leitweg-ID
  with inv.Notes.AddNote do //Sollte ausgefuellt werden
  begin
    Content := 'Geschaeftsfuehrer Herr Meier - HRB 789';
    SubjectCode := insc_REG;
  end;

  inv.AccountingSupplierParty.Name := '';
  inv.AccountingSupplierParty.RegistrationName := 'Verkaeufername'; //Sollte ausgefuellt werden
  inv.AccountingSupplierParty.CompanyID :=  '';
  inv.AccountingSupplierParty.Address.StreetName := ''; //Nicht wirklich Pflicht
  inv.AccountingSupplierParty.Address.City := 'Verkaeuferstadt';
  inv.AccountingSupplierParty.Address.PostalZone := '01234';
  inv.AccountingSupplierParty.Address.CountryCode := 'DE';
  //inv.AccountingSupplierParty.VATCompanyID := 'DE123456788';
  inv.AccountingSupplierParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingSupplierParty.ContactName := 'Meier';
  inv.AccountingSupplierParty.ContactTelephone := '030 0815';
  inv.AccountingSupplierParty.ContactElectronicMail := 'meier@company.com';
  //BT-34 Gibt die elektronische Adresse des Verkaeufers an, an die die Antwort auf eine Rechnung gesendet werden kann.
  //Aktuell nur Unterstuetzung fuer schemeID=EM ElectronicMail
  //Weitere Codes auf Anfrage
  //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:eas_4#version
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@company.com';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := 'EM';
  //Um valide Rechnung zu erzeugen, weil keine UStID vorhanden ist
  if (inv.AccountingSupplierParty.VATCompanyID = '') and
     (inv.AccountingSupplierParty.CompanyID = '') then
    inv.AccountingSupplierParty.CompanyID := TInvoiceEmptyLeitwegID.NON_EXISTENT;

  inv.AccountingCustomerParty.Name := '';
  inv.AccountingCustomerParty.RegistrationName := 'Kaeufername'; //Sollte ausgefuellt werden
  inv.AccountingCustomerParty.CompanyID :=  'HRB 456';
  inv.AccountingCustomerParty.Address.StreetName := ''; //Nicht wirklich Pflicht
  inv.AccountingCustomerParty.Address.City := 'Kaeuferstadt';
  inv.AccountingCustomerParty.Address.PostalZone := '05678';
  inv.AccountingCustomerParty.Address.CountryCode := 'DE';
  //bei AccountingCustomerParty nur eine VAT von beiden
  //Die EN16931 laesst ausschliesslich die UStID zu
  //Wenn nur die VATCompanyNumber angegeben wird, liefert die Validierung gegen ZUGFeRD einen Fehler
  inv.AccountingCustomerParty.VATCompanyID := 'DE123456788';
  //inv.AccountingCustomerParty.VATCompanyNumber := '222/111/4444';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'antwortaufrechnung@kunde.de'; //BT-49
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := 'EM';

  //Lieferdatum
  inv.DeliveryInformation.ActualDeliveryDate := TInvoiceTestCases.InvoicePeriodEndDate;

  inv.PaymentTypes.AddPaymentType.PaymentMeansCode := ipmc_InstrumentNotDefined;

  inv.PaymentTermsType := iptt_None;

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '01'; //Positionsnummer
    Name := 'Kurzinfo Artikel 1'; //Kurztext
    Description := 'Langtext Artikel'+#13#10+'Zeile 2'+#13#10+'Zeile 3'; //Laengere Beschreibung
    Quantity := 0.175; //Menge in Tonnen, darf nicht als 0.17499999 erscheinen
    UnitCode := TInvoiceUnitCode.iuc_tonne_metric_ton; //Mengeneinheit
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 125.12345678; //Brutto-Einzelpreis mit 8 Nachkommastellen
    DiscountOnTheGrossPrice := 1.66666778; //Rabatt auf den Bruttopreis, Brutto - Rabatt = Netto
    NetPriceAmount := 123.456789; //Netto-Einzelpreis mit 6 Nachkommastellen
    BaseQuantity := 1; //Preiseinheit
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_tonne_metric_ton;
    LineAmount := 21.60; //0.175 * 123.456789 = 21.604938... (PEPPOL-EN16931-R120)
  end;

  with inv.InvoiceLines.AddInvoiceLine do
  begin
    ID := '02'; //Positionsnummer
    Name := 'Kurzinfo Artikel 2'; //Kurztext
    Quantity := 2.123456987; //Menge mit 9 Nachkommastellen
    UnitCode := TInvoiceUnitCode.iuc_kilogram; //Mengeneinheit
    TaxPercent := 19.0; //MwSt
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    GrossPriceAmount := 0.012345678; //Brutto-Einzelpreis mit 9 Nachkommastellen
    DiscountOnTheGrossPrice := 0;
    NetPriceAmount := 0.012345678; //Netto-Einzelpreis mit 9 Nachkommastellen
    BaseQuantity := 1; //Preiseinheit
    BaseQuantityUnitCode := TInvoiceUnitCode.iuc_kilogram;
    LineAmount := 0.03; //2.123456987 * 0.012345678 = 0.026215... (PEPPOL-EN16931-R120)
  end;

  inv.TaxAmountTotal := 4.11; //Summe der gesamten MwSt
  with inv.TaxAmountSubtotals.AddTaxAmount do
  begin
    TaxPercent := 19.0;
    TaxCategory := TInvoiceDutyTaxFeeCategoryCode.idtfcc_S_StandardRate;
    TaxableAmount := 21.63;
    TaxAmount := 4.11; //21.63 * 0.19 = 4.1097
  end;

  inv.LineAmount := 21.63;        //Summe
  inv.TaxExclusiveAmount := 21.63; //Summe ohne MwSt
  inv.TaxInclusiveAmount := 25.74; //Summe inkl MwSt
  inv.AllowanceTotalAmount := 0; //Abzuege
  inv.ChargeTotalAmount := 0; //Zuschlaege
  inv.PrepaidAmount := 0; //Anzahlungen
  inv.PayableAmount := 25.74;      //Summe Zahlbar MwSt
end;

class procedure TInvoiceTestCases.PeppolEndpointSchemeID(inv: TInvoice;
  const SchemeIDVerkaeufer, SchemeIDKaeufer: String);
begin
  MinimalbeispielB2BOhneLeitwegID(inv);

  //BT-34 elektronische Adresse des Verkaeufers
  //https://docs.peppol.eu/poacc/billing/3.0/codelist/eas/
  if SchemeIDVerkaeufer = '0088' then
    inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012'
  else
    inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := 'rechnung@example.org';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := SchemeIDVerkaeufer;
  //BT-49 elektronische Adresse des Kaeufers
  if SchemeIDKaeufer = '0002' then
    inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342'
  else
    inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'einkauf@example.org';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := SchemeIDKaeufer;
end;

class procedure TInvoiceTestCases.PartyIdentifierGLN(inv: TInvoice;
  KennungVerwenden, GLNVerwenden, GlaeubigerIDVerwenden: Boolean);
begin
  //Die Glaeubiger-ID (BT-90) belegt in UBL ebenfalls eine cac:PartyIdentification beim
  //Verkaeufer, unterschieden nur ueber schemeID SEPA. Basis ist die Lastschrift, damit BG-19
  //vollstaendig ist. Ergebnis: der KoSIT-Validator akzeptiert die Kombination, valitool.org
  //meldet dagegen VD-Valitool-23, weil es alle cac:PartyIdentification zusammenzaehlt.
  if GlaeubigerIDVerwenden then
    Lastschrift(inv)
  else
    MinimalbeispielB2BOhneLeitwegID(inv);

  if KennungVerwenden then
  begin
    //BT-29 Kreditor-Nr. und BT-46 Debitor-Nr., das sind keine GLN und daher ohne schemeID
    inv.AccountingSupplierParty.IdentifierSellerBuyer := 'KRED-10001';
    inv.AccountingCustomerParty.IdentifierSellerBuyer := '20003';
  end;
  if GLNVerwenden then
  begin
    //BT-29-0/BT-46-0 mit Schema BT-29-1/BT-46-1, unter Peppol wird die Pruefziffer
    //der GLN geprueft (PEPPOL-COMMON-R040)
    inv.AccountingSupplierParty.GlobalIdentifierSellerBuyer := '4123450000027';
    inv.AccountingSupplierParty.GlobalIdentifierSellerBuyerSchemeID := '0088';
    inv.AccountingCustomerParty.GlobalIdentifierSellerBuyer := '4260000000004';
    inv.AccountingCustomerParty.GlobalIdentifierSellerBuyerSchemeID := '0088';
  end;
end;

initialization

  TInvoiceTestCases.InvoiceIssueDate := EncodeDate(2026,8,30);
  TInvoiceTestCases.InvoiceDueDate := EncodeDate(2026,8,30)+30;
  TInvoiceTestCases.InvoicePeriodStartDate := TInvoiceTestCases.InvoiceIssueDate-30;
  TInvoiceTestCases.InvoicePeriodEndDate := TInvoiceTestCases.InvoiceIssueDate-1;
end.

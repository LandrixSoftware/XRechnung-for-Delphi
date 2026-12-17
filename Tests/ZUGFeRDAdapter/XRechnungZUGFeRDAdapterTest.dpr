program XRechnungZUGFeRDAdapterTest;

{$APPTYPE CONSOLE}

//Test des optionalen ZUGFeRD-Lesepfads (TZUGFeRDInvoiceAdapter, nur mit
//ZUGFeRD_Support). ZUGFeRD EN16931/EXTENDED wird dann ueber die Bibliothek
//ZUGFeRD-for-Delphi gelesen und in TInvoice uebertragen; eine CII-XRechnung
//liest weiterhin der eigene Reader (Fall A dient als Vergleich).
//Aufruf ueber Scripts\run-zugferdadapter-test-win.ps1, Parameter: Repository-Verzeichnis.

{$IFNDEF ZUGFeRD_Support}
  {$MESSAGE FATAL 'Nur mit -DZUGFeRD_Support uebersetzen'}
{$ENDIF}

uses
  System.SysUtils, System.StrUtils, System.DateUtils, System.IOUtils, Winapi.ActiveX, intf.Invoice, intf.XRechnung;

const
  GL_XR = 'urn:cen.eu:en16931:2017#compliant#urn:xeinkauf.de:kosit:xrechnung_3.0';
  GL_EN = 'urn:cen.eu:en16931:2017';
  GL_EXT = 'urn:cen.eu:en16931:2017#conformant#urn:factur-x.eu:1p0:extended';
  LF = #10;

var
  Failures : Integer = 0;
  Checks : Integer = 0;

//Minimale CII-Rechnung: Rechnungsdatum 10.11.2026, BT-9 = 30.12.2026, BT-20 = _Description
function PaymentTermsXml(const _Guideline, _Description : String) : String;
begin
  Result :=
    '<?xml version="1.0" encoding="UTF-8"?>' +
    '<rsm:CrossIndustryInvoice xmlns:rsm="urn:un:unece:uncefact:data:standard:CrossIndustryInvoice:100" ' +
    'xmlns:ram="urn:un:unece:uncefact:data:standard:ReusableAggregateBusinessInformationEntity:100" ' +
    'xmlns:udt="urn:un:unece:uncefact:data:standard:UnqualifiedDataType:100">' +
    '<rsm:ExchangedDocumentContext><ram:GuidelineSpecifiedDocumentContextParameter><ram:ID>' + _Guideline +
    '</ram:ID></ram:GuidelineSpecifiedDocumentContextParameter></rsm:ExchangedDocumentContext>' +
    '<rsm:ExchangedDocument><ram:ID>BT9-TEST</ram:ID><ram:TypeCode>380</ram:TypeCode>' +
    '<ram:IssueDateTime><udt:DateTimeString format="102">20261110</udt:DateTimeString></ram:IssueDateTime></rsm:ExchangedDocument>' +
    '<rsm:SupplyChainTradeTransaction><ram:ApplicableHeaderTradeAgreement/><ram:ApplicableHeaderTradeDelivery/>' +
    '<ram:ApplicableHeaderTradeSettlement><ram:InvoiceCurrencyCode>EUR</ram:InvoiceCurrencyCode>' +
    '<ram:SpecifiedTradePaymentTerms><ram:Description>' + _Description + '</ram:Description>' +
    '<ram:DueDateDateTime><udt:DateTimeString format="102">20261230</udt:DateTimeString></ram:DueDateDateTime>' +
    '</ram:SpecifiedTradePaymentTerms></ram:ApplicableHeaderTradeSettlement></rsm:SupplyChainTradeTransaction></rsm:CrossIndustryInvoice>';
end;

procedure Expect(const _Case, _What : String; _Ok : Boolean; const _Actual : String);
begin
  Inc(Checks);
  if _Ok then
    exit;
  Inc(Failures);
  Writeln('FAIL ', _Case, ': ', _What, ' (ist: ', _Actual, ')');
end;

//EXTENDED-Rechnung (Rechnungsdatum 10.11.2026) mit frei vorgegebenen ram:SpecifiedTradePaymentTerms
function StructuredTermsXml(const _Terms : String) : String;
begin
  Result := PaymentTermsXml(GL_EXT, '');
  Result := Copy(Result, 1, Pos('<ram:SpecifiedTradePaymentTerms>', Result) - 1) + _Terms +
    '</ram:ApplicableHeaderTradeSettlement></rsm:SupplyChainTradeTransaction></rsm:CrossIndustryInvoice>';
end;

//Ein ram:SpecifiedTradePaymentTerms; _BasisDate leer = ohne Skontoblock
function Term(const _DueDate, _BasisDate : String; _Days : Integer; const _Percent : String) : String;
begin
  Result := '<ram:SpecifiedTradePaymentTerms>';
  if _DueDate <> '' then
    Result := Result + '<ram:DueDateDateTime><udt:DateTimeString format="102">' + _DueDate +
      '</udt:DateTimeString></ram:DueDateDateTime>';
  if _BasisDate <> '' then
    Result := Result + '<ram:ApplicableTradePaymentDiscountTerms><ram:BasisDateTime>' +
      '<udt:DateTimeString format="102">' + _BasisDate + '</udt:DateTimeString></ram:BasisDateTime>' +
      '<ram:BasisPeriodMeasure unitCode="DAY">' + IntToStr(_Days) + '</ram:BasisPeriodMeasure>' +
      '<ram:CalculationPercent>' + _Percent + '</ram:CalculationPercent></ram:ApplicableTradePaymentDiscountTerms>';
  Result := Result + '</ram:SpecifiedTradePaymentTerms>';
end;

//_DueDate = 0: BT-9 muss leer bleiben; _Days1/_Days2 sind die erwarteten Skontotage (-1 = nicht pruefen)
procedure CheckXml(const _Case, _Xml : String; _DueDate : TDateTime;
  _ExpectedType : TInvoicePaymentTermsType; _Days1, _Days2 : Integer);
var
  inv : TInvoice;
  err : String;
begin
  inv := TInvoice.Create;
  try
    Expect(_Case, 'laden', TXRechnungInvoiceAdapter.LoadFromXMLStr(inv, _Xml, err), err);
    Expect(_Case, 'BT-9 = ' + IfThen(_DueDate = 0, 'leer', DateToStr(_DueDate)), Trunc(inv.InvoiceDueDate) = Trunc(_DueDate),
      IfThen(inv.InvoiceDueDate = 0, '0', DateToStr(inv.InvoiceDueDate)));
    Expect(_Case, 'PaymentTermsType', inv.PaymentTermsType = _ExpectedType, IntToStr(Ord(inv.PaymentTermsType)));
    if _Days1 >= 0 then
      Expect(_Case, 'Skonto 1 Tage = ' + IntToStr(_Days1), inv.PaymentTermCashDiscount1Days = _Days1, IntToStr(inv.PaymentTermCashDiscount1Days));
    if _Days2 >= 0 then
      Expect(_Case, 'Skonto 2 Tage = ' + IntToStr(_Days2), inv.PaymentTermCashDiscount2Days = _Days2, IntToStr(inv.PaymentTermCashDiscount2Days));
  finally
    inv.Free;
  end;
end;

//BT-9 muss 30.12.2026 ergeben
procedure CheckPaymentTerms(const _Case, _Guideline, _Description : String;
  _ExpectedType : TInvoicePaymentTermsType; _Days1, _Days2 : Integer);
begin
  CheckXml(_Case, PaymentTermsXml(_Guideline, _Description), EncodeDate(2026, 12, 30), _ExpectedType, _Days1, _Days2);
end;

procedure TestStructuredPaymentTerms;
begin
  //Zwei Skontostufen mit eigenem Datum, kein Nettoziel: keines davon ist BT-9
  CheckXml('I EXTENDED 2 Skontobloecke ohne Nettoziel',
    StructuredTermsXml(Term('20261117', '20261110', 7, '3.00') + Term('20261124', '20261110', 14, '2.00')),
    0, iptt_CashDiscount2, 7, 14);
  //Basisdatum vor dem Rechnungsdatum: 05.11. + 14 Tage = 19.11. = Rechnungsdatum + 9
  CheckXml('J EXTENDED Basisdatum vor Rechnungsdatum',
    StructuredTermsXml(Term('20261230', '', 0, '') + Term('20261119', '20261105', 14, '2.00')),
    EncodeDate(2026, 12, 30), iptt_CashDiscount1, 9, -1);
end;

//BG-10 aus den Golden-Files Zahlungsempfaenger-*: Factoring GmbH, GLN mit Schema 0088, HRB 12345
procedure CheckPayee(const _CaseName : String; _Invoice : TInvoice);
begin
  Expect(_CaseName, 'BT-59', _Invoice.PayeeParty.Name = 'Factoring GmbH', _Invoice.PayeeParty.Name);
  Expect(_CaseName, 'BT-60', _Invoice.PayeeParty.Identifier = '4000001000005', _Invoice.PayeeParty.Identifier);
  Expect(_CaseName, 'BT-60-1', _Invoice.PayeeParty.IdentifierSchemeID = '0088', _Invoice.PayeeParty.IdentifierSchemeID);
  Expect(_CaseName, 'BT-61', _Invoice.PayeeParty.CompanyID = 'HRB 12345', _Invoice.PayeeParty.CompanyID);
  Expect(_CaseName, 'BT-61-1 leer', _Invoice.PayeeParty.CompanyIDSchemeID = '', _Invoice.PayeeParty.CompanyIDSchemeID);
end;

procedure TestPayeeGolden(const _RepoDir, _CaseName, _FileName : String);
var
  inv : TInvoice;
  err : String;
begin
  inv := TInvoice.Create;
  try
    Expect(_CaseName + ' ' + _FileName, 'laden', TXRechnungInvoiceAdapter.LoadFromFile(inv,
      _RepoDir + 'ValidXMLExamples' + PathDelim + _FileName, err), err);
    CheckPayee(_CaseName + ' ' + _FileName, inv);
  finally
    inv.Free;
  end;
end;

//UBL (eigener Reader): eine SEPA-Kennung beim Zahlungsempfaenger ist BT-90, nicht BT-60
procedure TestPayeeSepaUbl(const _RepoDir : String);
const
  CASE_NAME = 'M UBL, SEPA-ID vor der GLN in cac:PayeeParty';
var
  inv : TInvoice;
  xmlText, err : String;
begin
  xmlText := TFile.ReadAllText(_RepoDir + 'ValidXMLExamples' + PathDelim + 'Zahlungsempfaenger-ubl-30x.xml', TEncoding.UTF8);
  xmlText := StringReplace(xmlText, '<cac:PayeeParty>', '<cac:PayeeParty><cac:PartyIdentification>' +
    '<cbc:ID schemeID="SEPA">DE98ZZZ09999999999</cbc:ID></cac:PartyIdentification>', []);
  inv := TInvoice.Create;
  try
    Expect(CASE_NAME, 'laden', TXRechnungInvoiceAdapter.LoadFromXMLStr(inv, xmlText, err), err);
    CheckPayee(CASE_NAME, inv);
    Expect(CASE_NAME, 'BT-90', inv.AccountingSupplierParty.BankAssignedCreditorIdentifier = 'DE98ZZZ09999999999',
      inv.AccountingSupplierParty.BankAssignedCreditorIdentifier);
  finally
    inv.Free;
  end;
end;

//Menge und Einzelpreis mit mehr als 4 Nachkommastellen (Issue #102). Ueber den Adapter kommen
//sie gerundet an: die ZUGFeRD-Bibliothek fuehrt BilledQuantity und NetUnitPrice als Currency.
//Haelt das in Documentation/ZUGFeRD-Support.md beschriebene Verhalten fest; scheitert dieser
//Fall, weil die Werte ungerundet ankommen, gehoert die Doku angepasst.
procedure TestDecimalPlacesViaAdapter(const _RepoDir : String);
const
  CASE_NAME = 'N Menge-Einzelpreis-Nachkommastellen-ciiEN16931-25.xml';
var
  inv : TInvoice;
  err : String;
begin
  inv := TInvoice.Create;
  try
    Expect(CASE_NAME, 'laden', TXRechnungInvoiceAdapter.LoadFromFile(inv,
      _RepoDir + 'ValidXMLExamples' + PathDelim + 'Menge-Einzelpreis-Nachkommastellen-ciiEN16931-25.xml', err), err);
    Expect(CASE_NAME, 'zwei Positionen', inv.InvoiceLines.Count = 2, IntToStr(inv.InvoiceLines.Count));
    if inv.InvoiceLines.Count < 2 then
      exit;
    //in der Datei: 2.123456987 kg zu 0.012345678
    Expect(CASE_NAME, 'Menge auf 4 Stellen', Abs(inv.InvoiceLines[1].Quantity - 2.1235) < 1E-9,
      FloatToStr(inv.InvoiceLines[1].Quantity));
    Expect(CASE_NAME, 'Nettopreis auf 4 Stellen', Abs(inv.InvoiceLines[1].NetPriceAmount - 0.0123) < 1E-9,
      FloatToStr(inv.InvoiceLines[1].NetPriceAmount));
  finally
    inv.Free;
  end;
end;

//BT-71 ohne Schema (Diskussion #105): CII schreibt ram:ID, die Fassade liefert ein leeres Schema
procedure TestLocationWithoutScheme(const _RepoDir, _CaseName, _FileName : String);
var
  inv : TInvoice;
  err : String;
begin
  inv := TInvoice.Create;
  try
    Expect(_CaseName + ' ' + _FileName, 'laden', TXRechnungInvoiceAdapter.LoadFromFile(inv,
      _RepoDir + 'ValidXMLExamples' + PathDelim + _FileName, err), err);
    Expect(_CaseName + ' ' + _FileName, 'BT-71', inv.DeliveryInformation.LocationIdentifier = 'LS-4711',
      inv.DeliveryInformation.LocationIdentifier);
    Expect(_CaseName + ' ' + _FileName, 'BT-71-1 leer', inv.DeliveryInformation.LocationIdentifierSchemeID = '',
      inv.DeliveryInformation.LocationIdentifierSchemeID);
  finally
    inv.Free;
  end;
end;

//BT-130/BT-150 ausserhalb von TInvoiceUnitCode (PR #106): E48 und XBX kommen als Text an,
//der Enum-Wert bleibt iuc_one
procedure TestUnitCodeText(const _RepoDir, _CaseName, _FileName : String);
var
  inv : TInvoice;
  err : String;
begin
  inv := TInvoice.Create;
  try
    Expect(_CaseName + ' ' + _FileName, 'laden', TXRechnungInvoiceAdapter.LoadFromFile(inv,
      _RepoDir + 'ValidXMLExamples' + PathDelim + _FileName, err), err);
    Expect(_CaseName + ' ' + _FileName, 'zwei Positionen', inv.InvoiceLines.Count = 2, IntToStr(inv.InvoiceLines.Count));
    if inv.InvoiceLines.Count <> 2 then
      exit;
    Expect(_CaseName + ' ' + _FileName, 'BT-130 Pos. 1 = E48', inv.InvoiceLines[0].UnitCodeText = 'E48', inv.InvoiceLines[0].UnitCodeText);
    Expect(_CaseName + ' ' + _FileName, 'BT-130 Pos. 1 Enum iuc_one', inv.InvoiceLines[0].UnitCode = iuc_one, IntToStr(Ord(inv.InvoiceLines[0].UnitCode)));
    Expect(_CaseName + ' ' + _FileName, 'BT-150 Pos. 1 = E48', inv.InvoiceLines[0].BaseQuantityUnitCodeText = 'E48', inv.InvoiceLines[0].BaseQuantityUnitCodeText);
    Expect(_CaseName + ' ' + _FileName, 'BT-130 Pos. 2 = XBX', inv.InvoiceLines[1].UnitCodeText = 'XBX', inv.InvoiceLines[1].UnitCodeText);
  finally
    inv.Free;
  end;
end;

procedure TestPaymentTerms;
begin
  //10.11.2026 + 34 Tage = 14.12.2026, also nicht BT-9
  CheckPaymentTerms('A XRechnung-CII 1x Skonto (eigener Reader)', GL_XR,
    '#SKONTO#TAGE=34#PROZENT=2.00#BASISBETRAG=70.54#' + LF, iptt_CashDiscount1, 34, -1);
  CheckPaymentTerms('B EN16931 1x Skonto', GL_EN,
    '#SKONTO#TAGE=34#PROZENT=2.00#BASISBETRAG=70.54#' + LF, iptt_CashDiscount1, 34, -1);
  CheckPaymentTerms('C EN16931 2x Skonto', GL_EN,
    '#SKONTO#TAGE=14#PROZENT=3.00#' + LF + '#SKONTO#TAGE=34#PROZENT=2.00#' + LF, iptt_CashDiscount2, 14, 34);
  //10.11.2026 + 50 Tage = 30.12.2026, faellt also auf BT-9
  CheckPaymentTerms('D EN16931 1x Skonto, Skontotag = BT-9', GL_EN,
    '#SKONTO#TAGE=50#PROZENT=2.00#' + LF, iptt_CashDiscount1, 50, -1);
  CheckPaymentTerms('E EN16931 Skonto 0 Prozent', GL_EN,
    '#SKONTO#TAGE=34#PROZENT=0.00#' + LF, iptt_CashDiscount1, 34, -1);
  CheckPaymentTerms('F EN16931 nur Text', GL_EN,
    'Zahlbar bis 30.12.2026 ohne Abzug', iptt_Net, -1, -1);
  CheckPaymentTerms('G EXTENDED 2x Skonto', GL_EXT,
    '#SKONTO#TAGE=14#PROZENT=3.00#' + LF + '#SKONTO#TAGE=34#PROZENT=2.00#' + LF, iptt_CashDiscount2, 14, 34);
end;

//Golden-File mit zwei Skontostufen: 7 Tage 4,25 %, 14 Tage 3 %, BT-9 = 29.09.2026
procedure TestGoldenSkonto2(const _RepoDir, _CaseName, _FileName : String);
var
  inv : TInvoice;
  err : String;
begin
  inv := TInvoice.Create;
  try
    Expect(_CaseName + ' ' + _FileName, 'laden', TXRechnungInvoiceAdapter.LoadFromFile(inv,
      _RepoDir + 'ValidXMLExamples' + PathDelim + _FileName, err), err);
    Expect(_CaseName + ' ' + _FileName, 'BT-9 = 29.09.2026', Trunc(inv.InvoiceDueDate) = EncodeDate(2026, 9, 29),
      IfThen(inv.InvoiceDueDate = 0, '0', DateToStr(inv.InvoiceDueDate)));
    Expect(_CaseName + ' ' + _FileName, 'zwei Skontostufen', inv.PaymentTermsType = iptt_CashDiscount2, IntToStr(Ord(inv.PaymentTermsType)));
    Expect(_CaseName + ' ' + _FileName, 'Skonto 1 = 7 Tage', inv.PaymentTermCashDiscount1Days = 7, IntToStr(inv.PaymentTermCashDiscount1Days));
    Expect(_CaseName + ' ' + _FileName, 'Skonto 1 = 4,25 %', Abs(inv.PaymentTermCashDiscount1Percent - 4.25) < 0.001, FloatToStr(inv.PaymentTermCashDiscount1Percent));
    Expect(_CaseName + ' ' + _FileName, 'Skonto 2 = 14 Tage', inv.PaymentTermCashDiscount2Days = 14, IntToStr(inv.PaymentTermCashDiscount2Days));
    Expect(_CaseName + ' ' + _FileName, 'Skonto 2 = 3 %', Abs(inv.PaymentTermCashDiscount2Percent - 3) < 0.001, FloatToStr(inv.PaymentTermCashDiscount2Percent));
  finally
    inv.Free;
  end;
end;

begin
  CoInitialize(nil);
  try
    TestPaymentTerms;
    TestStructuredPaymentTerms;
    //EN16931: #SKONTO#-Zeilen mit gemeinsamem BT-9
    TestGoldenSkonto2(IncludeTrailingPathDelimiter(ParamStr(1)), 'H', 'Gesamtbeispiel-Skonto2-ciiEN16931-25.xml');
    //EXTENDED: Nettoziel und zwei strukturierte Skontobloecke mit Basisdatum
    TestGoldenSkonto2(IncludeTrailingPathDelimiter(ParamStr(1)), 'K', 'Gesamtbeispiel-Skonto2-ciiextended-25.xml');
    //BG-10 ueber den Adapter
    TestPayeeGolden(IncludeTrailingPathDelimiter(ParamStr(1)), 'L', 'Zahlungsempfaenger-ciiEN16931-25.xml');
    TestPayeeGolden(IncludeTrailingPathDelimiter(ParamStr(1)), 'L', 'Zahlungsempfaenger-ciiextended-25.xml');
    TestPayeeSepaUbl(IncludeTrailingPathDelimiter(ParamStr(1)));
    TestDecimalPlacesViaAdapter(IncludeTrailingPathDelimiter(ParamStr(1)));
    //BT-71 ohne Schema: ueber den Adapter (EN16931, EXTENDED) und den eigenen Reader (XRechnung CII, UBL)
    TestLocationWithoutScheme(IncludeTrailingPathDelimiter(ParamStr(1)), 'O', 'LieferortOhneSchema-ciiEN16931-25.xml');
    TestLocationWithoutScheme(IncludeTrailingPathDelimiter(ParamStr(1)), 'O', 'LieferortOhneSchema-ciiextended-25.xml');
    TestLocationWithoutScheme(IncludeTrailingPathDelimiter(ParamStr(1)), 'O', 'LieferortOhneSchema-cii-30x.xml');
    TestLocationWithoutScheme(IncludeTrailingPathDelimiter(ParamStr(1)), 'O', 'LieferortOhneSchema-ubl-30x.xml');
    //BT-130/BT-150 als Text: ueber den Adapter (EN16931, EXTENDED) und den eigenen Reader (XRechnung CII, UBL)
    TestUnitCodeText(IncludeTrailingPathDelimiter(ParamStr(1)), 'P', 'MengeneinheitAlsText-ciiEN16931-25.xml');
    TestUnitCodeText(IncludeTrailingPathDelimiter(ParamStr(1)), 'P', 'MengeneinheitAlsText-ciiextended-25.xml');
    TestUnitCodeText(IncludeTrailingPathDelimiter(ParamStr(1)), 'P', 'MengeneinheitAlsText-cii-30x.xml');
    TestUnitCodeText(IncludeTrailingPathDelimiter(ParamStr(1)), 'P', 'MengeneinheitAlsText-ubl-30x.xml');
  except
    on E: Exception do
    begin
      Inc(Failures);
      Writeln('FAIL Ausnahme: ', E.ClassName, ': ', E.Message);
    end;
  end;
  if Failures = 0 then
    Writeln('PASS: ', Checks, '/', Checks, ' Pruefungen des ZUGFeRD-Adapters bestanden.')
  else
    Writeln('FAIL: ', Failures, ' von ', Checks, ' Pruefungen fehlgeschlagen.');
  ExitCode := Failures;
end.

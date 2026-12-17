{
License XRechnung-for-Delphi

Copyright (C) 2026 Landrix Software GmbH & Co. KG
Sven Harazim, info@landrix.de
Version 3.0.2

This program is free software: you can redistribute it and/or modify
it under the terms of the GNU General Public License as published by
the Free Software Foundation, either version 3 of the License, or
(at your option) any later version.

This program is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.

You should have received a copy of the GNU General Public License
along with this program. If not, see <https://www.gnu.org/licenses/>.
}

unit intfXRechnung_3_0;

interface

uses
  SysUtils,Classes,Types,StrUtils,ActiveX,DateUtils
  ,xmldom,XMLDoc,XMLIntf,XMLSchema
  ,msxmldom,intfMSXML2_TLB
  ,intfInvoice
  ,intfXRechnungHelper
  ;

type
  TInvoiceProfile = (ipXRechnung,ipZUGFeRDEN16931,ipZUGFeRDExtended,ipPeppol);

  TXRechnungInvoiceAdapter301 = class
  public
    class procedure SaveDocumentUNCEFACT(_Invoice: TInvoice;_Xml : IXMLDocument; _Profile : TInvoiceProfile);
    class procedure SaveDocumentUBL(_Invoice: TInvoice;_Xml : IXMLDocument; _Profile : TInvoiceProfile);
    class function LoadDocumentUNCEFACT(_Invoice: TInvoice;_Xml : IXMLDocument; out _Error : String) : Boolean;
    class function LoadDocumentUBL(_Invoice: TInvoice;_Xml : IXMLDocument; out _Error : String) : Boolean;
    class procedure BuildSubInvoiceLines(_Invoice : TInvoice; _Lines : TList; _ParentLineIDs : TStrings; _NoAmountLines : TList);
  end;

implementation

uses
  intfXRechnung;

{ TXRechnungInvoiceAdapter301 }

class function TXRechnungInvoiceAdapter301.LoadDocumentUBL(_Invoice: TInvoice;
  _Xml: IXMLDocument; out _Error : String) : Boolean;
var
  xml : IXMLDOMDocument2;
  node,node2 : IXMLDOMNode;
  nodes : IXMLDOMNodeList;
  i : Integer;

  procedure InternalReadInvoiceLine(_Invoiceline : TInvoiceLine; _Node : IXMLDOMNode);
  var
    node : IXMLDOMNode;
    nodes : IXMLDOMNodeList;
    i : Integer;
  begin
    _Invoiceline.ID := TXRechnungXMLHelper.SelectNodeText(_Node,'cbc:ID');
    _Invoiceline.Note := TXRechnungXMLHelper.SelectNodeText(_Node,'cbc:Note');
    if TXRechnungXMLHelper.SelectNode(_Node,'cbc:InvoicedQuantity',node) then
    begin
      _Invoiceline.UnitCode := TXRechnungHelper.InvoiceUnitCodeFromStr(TXRechnungXMLHelper.SelectAttributeText(node,'unitCode'),_Invoiceline.UnitCodeText);
      _Invoiceline.Quantity := TXRechnungHelper.QuantityFromStr(node.text);
    end;
    if TXRechnungXMLHelper.SelectNode(_Node,'cbc:CreditedQuantity',node) then
    begin
      _Invoiceline.UnitCode := TXRechnungHelper.InvoiceUnitCodeFromStr(TXRechnungXMLHelper.SelectAttributeText(node,'unitCode'),_Invoiceline.UnitCodeText);
      _Invoiceline.Quantity := TXRechnungHelper.QuantityFromStr(node.text);
    end;
    if TXRechnungXMLHelper.SelectNode(_Node,'cbc:LineExtensionAmount',node) then
      _Invoiceline.LineAmount := TXRechnungHelper.AmountFromStr(node.text);
    _InvoiceLine.BuyerAccountingReference := TXRechnungXMLHelper.SelectNodeText(_Node, 'cbc:AccountingCost');
    if TXRechnungXMLHelper.SelectNode(_Node,'cac:InvoicePeriod',node) then
    begin
      _Invoiceline.InvoiceLinePeriodStartDate := TXRechnungHelper.DateFromStrUBLFormat(TXRechnungXMLHelper.SelectNodeText(node,'.//cbc:StartDate'));
      _Invoiceline.InvoiceLinePeriodEndDate := TXRechnungHelper.DateFromStrUBLFormat(TXRechnungXMLHelper.SelectNodeText(node,'.//cbc:EndDate'));
    end;
    _InvoiceLine.OrderLineReference := TXRechnungXMLHelper.SelectNodeText(_Node, 'cac:OrderLineReference/cbc:LineID');
    //BT-128 : nur die Referenz mit dem Code 130 ist die Objektkennung
    if TXRechnungXMLHelper.SelectNodes(_Node,'cac:DocumentReference',nodes) then
    for i := 0 to nodes.length-1 do
    if TXRechnungXMLHelper.SelectNodeText(nodes.item[i],'cbc:DocumentTypeCode') = '130' then
    if TXRechnungXMLHelper.SelectNode(nodes.item[i],'cbc:ID',node) then
    begin
      _InvoiceLine.ObjectIdentifier := node.text;
      _InvoiceLine.ObjectIdentifierSchemeID := TXRechnungXMLHelper.SelectAttributeText(node,'schemeID');
      break;
    end;
    if TXRechnungXMLHelper.SelectNodes(_Node,'cac:AllowanceCharge',nodes) then
    for i := 0 to nodes.length-1 do
    with _Invoiceline.AllowanceCharges.AddAllowanceCharge do
    begin
      if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cbc:ChargeIndicator',node) then
        ChargeIndicator := StrToBoolDef(node.text,false);
      if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cbc:AllowanceChargeReasonCode',node) then
      begin
        if ChargeIndicator then
          ReasonCodeCharge := TXRechnungHelper.InvoiceSpecialServiceDescriptionCodeFromStr(node.text)
        else
          ReasonCodeAllowance := TXRechnungHelper.InvoiceAllowanceOrChargeIdentCodeFromStr(node.text);
      end;
      if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cbc:AllowanceChargeReason',node) then
        Reason := node.text;
      if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cbc:MultiplierFactorNumeric',node) then
        MultiplierFactorNumeric := TXRechnungHelper.FloatFromStr(node.text);
      if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cbc:Amount',node) then
        Amount := TXRechnungHelper.AmountFromStr(node.text);
      if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cbc:BaseAmount',node) then
        BaseAmount := TXRechnungHelper.AmountFromStr(node.text);
    end;
    if TXRechnungXMLHelper.SelectNode(_Node,'cac:Item',node) then
    begin
      _Invoiceline.Description := TXRechnungXMLHelper.SelectNodeText(node,'cbc:Description');
      _Invoiceline.Name := TXRechnungXMLHelper.SelectNodeText(node,'cbc:Name');
      _Invoiceline.BuyersItemIdentification := TXRechnungXMLHelper.SelectNodeText(node,'cac:BuyersItemIdentification/cbc:ID');
      _Invoiceline.SellersItemIdentification := TXRechnungXMLHelper.SelectNodeText(node,'cac:SellersItemIdentification/cbc:ID');
      if (TXRechnungXMLHelper.SelectNode(node,'cac:StandardItemIdentification/cbc:ID',node2)) then
      if (TXRechnungXMLHelper.SelectAttributeText(node2,'schemeID') = '0160') then
        _Invoiceline.GlobalID_EAN_GTIN := node2.text;
      _Invoiceline.OriginTradeCountry := TXRechnungXMLHelper.SelectNodeText(node,'cac:OriginCountry/cbc:IdentificationCode');
      if TXRechnungXMLHelper.SelectNodes(node,'cac:CommodityClassification/cbc:ItemClassificationCode',nodes) then
      for i := 0 to nodes.length-1 do
      with _Invoiceline.ItemClassifications.AddItemClassification do
      begin
        ClassCode := nodes[i].text;
        ListID := TXRechnungXMLHelper.SelectAttributeText(nodes[i],'listID');
        ListVersionID := TXRechnungXMLHelper.SelectAttributeText(nodes[i],'listVersionID');
      end;
      _Invoiceline.TaxCategory := TXRechnungHelper.InvoiceDutyTaxFeeCategoryCodeFromStr(TXRechnungXMLHelper.SelectNodeText(node,'cac:ClassifiedTaxCategory/cbc:ID'));
      _Invoiceline.TaxPercent := TXRechnungHelper.PercentageFromStr(TXRechnungXMLHelper.SelectNodeText(node,'cac:ClassifiedTaxCategory/cbc:Percent'));
      if TXRechnungXMLHelper.SelectNodes(node,'cac:AdditionalItemProperty',nodes) then
      for i := 0 to nodes.length-1 do
      with _Invoiceline.ItemAttributes.AddItemAttribute do
      begin
        Name := TXRechnungXMLHelper.SelectNodeText(nodes[i],'cbc:Name');
        Value := TXRechnungXMLHelper.SelectNodeText(nodes[i],'cbc:Value');
      end;
      //VAT := TXRechnungXMLHelper.SelectNodeText(node,'.//cac:TaxScheme/cbc:ID');
    end;
    _Invoiceline.NetPriceAmount := TXRechnungHelper.UnitPriceAmountFromStr(TXRechnungXMLHelper.SelectNodeText(_Node,'cac:Price/cbc:PriceAmount'));
    if TXRechnungXMLHelper.SelectNode(_Node,'cac:Price/cbc:BaseQuantity',node) then
    begin
      _Invoiceline.BaseQuantityUnitCode := TXRechnungHelper.InvoiceUnitCodeFromStr(TXRechnungXMLHelper.SelectAttributeText(node,'unitCode'),_Invoiceline.BaseQuantityUnitCodeText);
      _Invoiceline.BaseQuantity := TXRechnungHelper.FloatFromStr(node.text);
    end;
    if TXRechnungXMLHelper.SelectNode(_Node,'cac:Price/cac:AllowanceCharge',node) then
    begin
      _Invoiceline.GrossPriceAmount := TXRechnungHelper.UnitPriceAmountFromStr(TXRechnungXMLHelper.SelectNodeText(node,'.//cbc:BaseAmount'));
      _Invoiceline.DiscountOnTheGrossPrice := TXRechnungHelper.UnitPriceAmountFromStr(TXRechnungXMLHelper.SelectNodeText(node,'.//cbc:Amount'));
    end;
    if TXRechnungXMLHelper.SelectNodes(_Node,'cac:SubInvoiceLine',nodes) then
    for i := 0 to nodes.length-1 do
      InternalReadInvoiceLine(_InvoiceLine.SubInvoiceLines.AddInvoiceLine,nodes.item[i]);
  end;

  procedure InternalReadParty(_Party : TInvoiceAccountingParty; _Node : IXMLDOMNode);
  var
    node : IXMLDOMNode;
    nodes : IXMLDOMNodeList;
    i : Integer;
  begin
    if TXRechnungXMLHelper.SelectNode(_Node,'.//cbc:EndpointID',node) then
    begin
      _Party.ElectronicAddressSellerBuyer := node.text;
      _Party.ElectronicAddressSellerBuyerSchemeID := TXRechnungXMLHelper.SelectAttributeText(node,'schemeID');
    end;
    //IDs mit schemeID (z.B. 0088 GLN) gehoeren zur GlobalID (BT-29-0/BT-46-0), IDs ohne schemeID zur Kennung (BT-29/BT-46)
    if TXRechnungXMLHelper.SelectNodes(_Node,'.//cac:PartyIdentification',nodes) then
    for i := 0 to nodes.length-1 do
    if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cbc:ID',node) then
    begin
      if SameText(TXRechnungXMLHelper.SelectAttributeText(node,'schemeID'),'SEPA') then
        _Party.BankAssignedCreditorIdentifier := node.text
      else
      if TXRechnungXMLHelper.SelectAttributeText(node,'schemeID') <> '' then
      begin
        _Party.GlobalIdentifierSellerBuyer := node.text;
        _Party.GlobalIdentifierSellerBuyerSchemeID := TXRechnungXMLHelper.SelectAttributeText(node,'schemeID');
      end
      else
        _Party.IdentifierSellerBuyer := node.text;
    end;
    _Party.Name := TXRechnungXMLHelper.SelectNodeText(_Node,'.//cac:PartyName/cbc:Name');
    _Party.Address.StreetName := TXRechnungXMLHelper.SelectNodeText(_Node,'.//cac:PostalAddress/cbc:StreetName');
    _Party.Address.AdditionalStreetName := TXRechnungXMLHelper.SelectNodeText(_Node,'.//cac:PostalAddress/cbc:AdditionalStreetName');
    _Party.Address.City := TXRechnungXMLHelper.SelectNodeText(_Node,'.//cac:PostalAddress/cbc:CityName');
    _Party.Address.PostalZone := TXRechnungXMLHelper.SelectNodeText(_Node,'.//cac:PostalAddress/cbc:PostalZone');
    _Party.Address.CountrySubentity := TXRechnungXMLHelper.SelectNodeText(_Node,'.//cac:PostalAddress/cbc:CountrySubentity');
    _Party.Address.AddressLine := TXRechnungXMLHelper.SelectNodeText(_Node,'.//cac:PostalAddress/cac:AddressLine/cbc:Line');
    _Party.Address.CountryCode := TXRechnungXMLHelper.SelectNodeText(_Node,'.//cac:PostalAddress/cac:Country/cbc:IdentificationCode');
    if TXRechnungXMLHelper.SelectNodes(_Node,'.//cac:PartyTaxScheme',nodes) then
    for i := 0 to nodes.length-1 do
    begin
      if TXRechnungXMLHelper.SelectNodeText(nodes.item[i],'.//cac:TaxScheme/cbc:ID') = 'VAT' then
        _Party.VATCompanyID := TXRechnungXMLHelper.SelectNodeText(nodes.item[i],'.//cbc:CompanyID')
      else
      if TXRechnungXMLHelper.SelectNodeText(nodes.item[i],'.//cac:TaxScheme/cbc:ID') = 'FC' then
        _Party.VATCompanyNumber := TXRechnungXMLHelper.SelectNodeText(nodes.item[i],'.//cbc:CompanyID');
    end;
    _Party.RegistrationName := TXRechnungXMLHelper.SelectNodeText(_Node,'.//cac:PartyLegalEntity/cbc:RegistrationName');
    _Party.CompanyID := TXRechnungXMLHelper.SelectNodeText(_Node,'.//cac:PartyLegalEntity/cbc:CompanyID');
    _Party.AdditionalLegalInformationSeller := TXRechnungXMLHelper.SelectNodeText(_Node,'.//cac:PartyLegalEntity/cbc:CompanyLegalForm');
    _Party.ContactName := TXRechnungXMLHelper.SelectNodeText(_Node,'.//cac:Contact/cbc:Name');
    _Party.ContactTelephone := TXRechnungXMLHelper.SelectNodeText(_Node,'.//cac:Contact/cbc:Telephone');
    _Party.ContactElectronicMail := TXRechnungXMLHelper.SelectNodeText(_Node,'.//cac:Contact/cbc:ElectronicMail');
  end;

begin
  Result := false;
  _Error := '';
  try
    xml := TXRechnungXMLHelper.PrepareDocumentForXPathQuerys(_Xml);
    if TXRechnungXMLHelper.SelectNode(xml,'//cbc:ProfileID',node) then
      _Invoice.ProfileID := node.Text;
    if TXRechnungXMLHelper.SelectNode(xml,'//cbc:ID',node) then
      _Invoice.InvoiceNumber := node.Text;
    if TXRechnungXMLHelper.SelectNode(xml,'//cbc:IssueDate',node) then
      _Invoice.InvoiceIssueDate := TXRechnungHelper.DateFromStrUBLFormat(node.Text);
    if TXRechnungXMLHelper.SelectNode(xml,'//cbc:DueDate',node) then
      _Invoice.InvoiceDueDate := TXRechnungHelper.DateFromStrUBLFormat(node.Text);
    if TXRechnungXMLHelper.SelectNode(xml,'//cbc:InvoiceTypeCode',node) then
      _Invoice.InvoiceTypeCode := TXRechnungHelper.InvoiceTypeCodeFromStr(node.Text)
    else
    if TXRechnungXMLHelper.SelectNode(xml,'//cbc:CreditNoteTypeCode',node) then
      _Invoice.InvoiceTypeCode := TXRechnungHelper.InvoiceTypeCodeFromStr(node.Text);
    if TXRechnungXMLHelper.SelectNodes(xml,'//*[local-name()="'+IfThen(_Invoice.InvoiceTypeCode = itc_CreditNote,'CreditNote','Invoice')+'"]/cbc:Note',nodes) then
    for i := 0  to nodes.length-1 do
    begin
      _Invoice.Notes.AddNote.Content := nodes.item[i].Text;
      if Length(_Invoice.Notes.Last.Content)>=5 then
      if (_Invoice.Notes.Last.Content[1]='#') and
         (_Invoice.Notes.Last.Content[5]='#') then
      begin
        _Invoice.Notes.Last.SubjectCode := TXRechnungHelper.InvoiceNoteSubjectCodeFromStr(Copy(_Invoice.Notes.Last.Content,2,3));
        Delete(_Invoice.Notes.Last.Content,1,5);
      end;
    end;
    if TXRechnungXMLHelper.SelectNode(xml,'//cbc:DocumentCurrencyCode',node) then
      _Invoice.InvoiceCurrencyCode := node.Text;
    _Invoice.BuyerAccountingReference := TXRechnungXMLHelper.SelectNodeText(xml,'//cbc:AccountingCost');
    if TXRechnungXMLHelper.SelectNode(xml,'//cbc:BuyerReference',node) then
      _Invoice.BuyerReference := node.Text;
    if TXRechnungXMLHelper.SelectNode(xml,'//cac:InvoicePeriod',node) then
    begin
      _Invoice.InvoicePeriodStartDate := TXRechnungHelper.DateFromStrUBLFormat(TXRechnungXMLHelper.SelectNodeText(node,'.//cbc:StartDate'));
      _Invoice.InvoicePeriodEndDate := TXRechnungHelper.DateFromStrUBLFormat(TXRechnungXMLHelper.SelectNodeText(node,'.//cbc:EndDate'));
    end;
    if TXRechnungXMLHelper.SelectNode(xml,'//cac:OrderReference/cbc:ID',node) then
      _Invoice.PurchaseOrderReference := node.Text;
    if TXRechnungXMLHelper.SelectNode(xml,'//cac:OrderReference/cbc:SalesOrderID',node) then
      _Invoice.SellerOrderReference := node.Text;
    if TXRechnungXMLHelper.SelectNodes(xml,'//cac:BillingReference/cac:InvoiceDocumentReference',nodes) then
    for i := 0  to nodes.length-1 do
    with _Invoice.PrecedingInvoiceReferences.AddPrecedingInvoiceReference do
    begin
      ID := TXRechnungXMLHelper.SelectNodeText(nodes.item[i],'.//cbc:ID');
      IssueDate := TXRechnungHelper.DateFromStrUBLFormat(TXRechnungXMLHelper.SelectNodeText(nodes.item[i],'.//cbc:IssueDate'));
    end;
    if TXRechnungXMLHelper.SelectNode(xml,'//cac:DespatchDocumentReference/cbc:ID',node) then
      _Invoice.DeliveryReceiptNumber := node.Text;
    if TXRechnungXMLHelper.SelectNode(xml,'//cac:ReceiptDocumentReference/cbc:ID',node) then
      _Invoice.ReceiptDocumentReference := node.Text;

    if TXRechnungXMLHelper.SelectNodes(xml,'//cac:OriginatorDocumentReference',nodes) then
    for i := 0  to nodes.length-1 do
    with _Invoice.Attachments.AddAttachment(iat_application_None) do
    begin
      ID := TXRechnungXMLHelper.SelectNodeText(nodes.item[i],'.//cbc:ID');
      TypeCode := iatc_50;
    end;

    if TXRechnungXMLHelper.SelectNode(xml,'//cac:ContractDocumentReference/cbc:ID',node) then
      _Invoice.ContractDocumentReference := node.Text;

    if TXRechnungXMLHelper.SelectNodes(xml,'//cac:AdditionalDocumentReference',nodes) then
    for i := 0  to nodes.length-1 do
    //BT-11 : in der Gutschrift wird die Projektreferenz als cac:AdditionalDocumentReference mit
    //DocumentTypeCode 50 abgebildet, ein echter Anhang liegt dort nie vor
    if (_Invoice.InvoiceTypeCode = itc_CreditNote) and
       SameText(TXRechnungXMLHelper.SelectNodeText(nodes.item[i],'.//cbc:DocumentTypeCode'),'50') and
       (not TXRechnungXMLHelper.FindNode(nodes.item[i],'.//cac:Attachment')) then
    begin
      _Invoice.ProjectReference := TXRechnungXMLHelper.SelectNodeText(nodes.item[i],'.//cbc:ID');
    end else
    with _Invoice.Attachments.AddAttachment(iat_application_None) do
    begin
      ID := TXRechnungXMLHelper.SelectNodeText(nodes.item[i],'.//cbc:ID');
      if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cbc:DocumentTypeCode',node) then
        TypeCode := TXRechnungHelper.InvoiceAttachmentTypeCodeFromStr(node.text);
      //BT-18-1
      if (TypeCode = iatc_130) and TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cbc:ID',node) then
        SchemeID := TXRechnungXMLHelper.SelectAttributeText(node,'schemeID');
      DocumentDescription := TXRechnungXMLHelper.SelectNodeText(nodes.item[i],'.//cbc:DocumentDescription');
      if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cac:Attachment',node) then
      begin
        if TXRechnungXMLHelper.FindNode(node,'.//cac:ExternalReference/cbc:URI') then
          ExternalReference := TXRechnungXMLHelper.SelectNodeText(node,'.//cac:ExternalReference/cbc:URI');
        if TXRechnungXMLHelper.SelectNode(node,'.//cbc:EmbeddedDocumentBinaryObject',node2) then
        begin
          AttachmentType := TXRechnungHelper.InvoiceAttachmentTypeFromStr(TXRechnungXMLHelper.SelectAttributeText(node2,'mimeCode'));
          Filename := TXRechnungXMLHelper.SelectAttributeText(node2,'filename');
          SetDataFromBase64(node2.Text);
        end;
      end;
    end;
    if (_Invoice.InvoiceTypeCode <> itc_CreditNote) then
    if TXRechnungXMLHelper.SelectNode(xml,'//cac:ProjectReference/cbc:ID',node) then
      _Invoice.ProjectReference := node.Text;
    if TXRechnungXMLHelper.SelectNode(xml,'//cac:AccountingSupplierParty/cac:Party',node) then
      InternalReadParty(_Invoice.AccountingSupplierParty,node);
    if TXRechnungXMLHelper.SelectNode(xml,'//cac:AccountingCustomerParty/cac:Party',node) then
      InternalReadParty(_Invoice.AccountingCustomerParty,node);
    if TXRechnungXMLHelper.SelectNode(xml,'//cac:PayeeParty',node) then
    begin
      //schemeID SEPA ist die Glaeubiger-ID BT-90 (darf beim Zahlungsempfaenger statt beim
      //Verkaeufer stehen), jede andere Kennung ist BT-60
      if TXRechnungXMLHelper.SelectNodes(node,'./cac:PartyIdentification/cbc:ID',nodes) then
      for i := 0 to nodes.length-1 do
      if SameText(TXRechnungXMLHelper.SelectAttributeText(nodes.item[i],'schemeID'),'SEPA') then
      begin
        if _Invoice.AccountingSupplierParty.BankAssignedCreditorIdentifier = '' then
          _Invoice.AccountingSupplierParty.BankAssignedCreditorIdentifier := nodes.item[i].text;
      end else
      if _Invoice.PayeeParty.Identifier = '' then
      begin
        _Invoice.PayeeParty.IdentifierSchemeID := TXRechnungXMLHelper.SelectAttributeText(nodes.item[i],'schemeID');
        _Invoice.PayeeParty.Identifier := nodes.item[i].text;
      end;
      _Invoice.PayeeParty.Name := TXRechnungXMLHelper.SelectNodeText(node,'./cac:PartyName/cbc:Name');
      if TXRechnungXMLHelper.SelectNode(node,'./cac:PartyLegalEntity/cbc:CompanyID',node2) then
      begin
        if node2.attributes.getNamedItem('schemeID') <> nil then
          _Invoice.PayeeParty.CompanyIDSchemeID := node2.attributes.getNamedItem('schemeID').text;
        _Invoice.PayeeParty.CompanyID := node2.text;
      end;
    end;
    if TXRechnungXMLHelper.SelectNode(xml,'//cac:Delivery',node) then
    begin
      if TXRechnungXMLHelper.SelectNode(node,'.//cbc:ActualDeliveryDate',node2) then
        _Invoice.DeliveryInformation.ActualDeliveryDate := TXRechnungHelper.DateFromStrUBLFormat(node2.text);
      if TXRechnungXMLHelper.SelectNode(node,'.//cac:DeliveryLocation/cbc:ID',node2) then
      begin
        //BT-71-1 ist optional: ohne schemeID kein Schema, nicht die Vorgabe 0088
        _Invoice.DeliveryInformation.LocationIdentifierSchemeID := TXRechnungXMLHelper.SelectAttributeText(node2,'schemeID');
        _Invoice.DeliveryInformation.LocationIdentifier := node2.text;
      end;
      if TXRechnungXMLHelper.SelectNode(node,'.//cac:DeliveryLocation/cac:Address/cbc:StreetName',node2) then
        _Invoice.DeliveryInformation.Address.StreetName := node2.text;
      if TXRechnungXMLHelper.SelectNode(node,'.//cac:DeliveryLocation/cac:Address/cbc:AdditionalStreetName',node2) then
        _Invoice.DeliveryInformation.Address.AdditionalStreetName := node2.text;
      if TXRechnungXMLHelper.SelectNode(node,'.//cac:DeliveryLocation/cac:Address/cbc:CityName',node2) then
        _Invoice.DeliveryInformation.Address.City := node2.text;
      if TXRechnungXMLHelper.SelectNode(node,'.//cac:DeliveryLocation/cac:Address/cbc:PostalZone',node2) then
        _Invoice.DeliveryInformation.Address.PostalZone := node2.text;
      if TXRechnungXMLHelper.SelectNode(node,'.//cac:DeliveryLocation/cac:Address/cbc:CountrySubentity',node2) then
        _Invoice.DeliveryInformation.Address.CountrySubentity := node2.text;
      if TXRechnungXMLHelper.SelectNode(node,'.//cac:DeliveryLocation/cac:Address/cac:AddressLine/cbc:Line',node2) then
        _Invoice.DeliveryInformation.Address.AddressLine := node2.text;
      if TXRechnungXMLHelper.SelectNode(node,'.//cac:DeliveryLocation/cac:Address/cac:Country/cbc:IdentificationCode',node2) then
        _Invoice.DeliveryInformation.Address.CountryCode := node2.text;
      if TXRechnungXMLHelper.SelectNode(node,'.//cac:DeliveryParty/cac:PartyName/cbc:Name',node2) then
        _Invoice.DeliveryInformation.Name := node2.text;
    end;
    if TXRechnungXMLHelper.SelectNodes(xml,'//cac:PaymentMeans',nodes) then
    for i := 0 to nodes.length-1 do
    with _Invoice.PaymentTypes.AddPaymentType do
    begin
      if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cbc:PaymentMeansCode',node) then
      begin
        PaymentMeansCode := TXRechnungHelper.InvoicePaymentMeansCodeFromStr(node.text);
        PaymentMeansInformation := TXRechnungXMLHelper.SelectAttributeText(node,'name');
      end;
      if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cbc:PaymentID',node) then
        _Invoice.PaymentID := node.text;
      if PaymentMeansCode = ipmc_SEPADirectDebit then
      begin
        if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cac:PaymentMandate/cbc:ID',node) then
          _Invoice.PaymentMandateID := node.text;
        if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cac:PaymentMandate/cac:PayerFinancialAccount/cbc:ID',node) then
          FinancialAccount := node.text;
      end else
      if PaymentMeansCode = ipmc_CreditCard then
      begin
        if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cac:CardAccount/cbc:PrimaryAccountNumberID',node) then
          FinancialAccount := node.text;
        if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cac:CardAccount/cbc:HolderName',node) then
          FinancialAccountName := node.text;
      end else
      begin
        if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cac:PayeeFinancialAccount/cbc:ID',node) then
          FinancialAccount := node.text;
        if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cac:PayeeFinancialAccount/cbc:Name',node) then
          FinancialAccountName := node.text;
        if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cac:PayeeFinancialAccount/cac:FinancialInstitutionBranch/cbc:ID',node) then
          FinancialInstitutionBranch := node.text;
      end;
    end;
    if TXRechnungXMLHelper.SelectNode(xml,'//cac:PaymentTerms/cbc:Note',node) then
      TXRechnungHelper.ReadPaymentTerms(_Invoice,node.text);

    if TXRechnungXMLHelper.SelectNodes(xml,'//*[local-name()="Invoice"]/cac:PrepaidPayment',nodes) then
    for i := 0 to nodes.length-1 do
    with _Invoice.PrepaidPayments.AddPrepaidPayment do
    begin
      ID := TXRechnungXMLHelper.SelectNodeText(nodes.item[i],'.//cbc:ID');
      if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cbc:PaidAmount',node) then
      begin
        PaidAmountCurrencyID := TXRechnungXMLHelper.SelectAttributeText(node,'currencyID');
        PaidAmount := TXRechnungHelper.AmountFromStr(node.text);
      end;
      InstructionID := TXRechnungXMLHelper.SelectNodeText(nodes.item[i],'.//cbc:InstructionID');
    end;

    if TXRechnungXMLHelper.SelectNodes(xml,'//*[local-name()="'+IfThen(_Invoice.InvoiceTypeCode = itc_CreditNote,'CreditNote','Invoice')+'"]/cac:AllowanceCharge',nodes) then
    for i := 0 to nodes.length-1 do
    with _Invoice.AllowanceCharges.AddAllowanceCharge do
    begin
      if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cbc:ChargeIndicator',node) then
        ChargeIndicator := StrToBoolDef(node.text,false);
      if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cbc:AllowanceChargeReasonCode',node) then
      begin
        if ChargeIndicator then
          ReasonCodeCharge := TXRechnungHelper.InvoiceSpecialServiceDescriptionCodeFromStr(node.text)
        else
          ReasonCodeAllowance := TXRechnungHelper.InvoiceAllowanceOrChargeIdentCodeFromStr(node.text);
      end;
      if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cbc:AllowanceChargeReason',node) then
        Reason := node.text;
      if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cbc:MultiplierFactorNumeric',node) then
        MultiplierFactorNumeric := TXRechnungHelper.FloatFromStr(node.text);
      if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cbc:Amount',node) then
        Amount := TXRechnungHelper.AmountFromStr(node.text);
      if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cbc:BaseAmount',node) then
        BaseAmount := TXRechnungHelper.AmountFromStr(node.text);

      if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cac:TaxCategory/cbc:ID',node) then
        TaxCategory := TXRechnungHelper.InvoiceDutyTaxFeeCategoryCodeFromStr(node.text);
      if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cac:TaxCategory/cbc:Percent',node) then
        TaxPercent := TXRechnungHelper.PercentageFromStr(node.text);
      //if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//cac:TaxCategory/cac:TaxScheme/cbc:ID',node) then
      //  VAT := node.text Ausgabe VAT fest programmiert
    end;

    if TXRechnungXMLHelper.SelectNode(xml,'//cac:TaxTotal',node) then
    begin
      if TXRechnungXMLHelper.SelectNode(node,'.//cbc:TaxAmount',node2) then
      begin
        _Invoice.TaxCurrencyCode := TXRechnungXMLHelper.SelectAttributeText(node2,'currencyID');
        _Invoice.TaxAmountTotal := TXRechnungHelper.AmountFromStr(node2.text);
      end;
      if TXRechnungXMLHelper.SelectNodes(node,'.//cac:TaxSubtotal',nodes) then
      for i := 0  to nodes.length-1 do
      with _Invoice.TaxAmountSubtotals.AddTaxAmount do
      begin
        TaxAmount := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//cbc:TaxAmount'));
        TaxExemptionReason := TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//cac:TaxCategory/cbc:TaxExemptionReason');
        TaxExemptionReasonCode := TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//cac:TaxCategory/cbc:TaxExemptionReasonCode');
        TaxableAmount := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//cbc:TaxableAmount'));
        TaxCategory := TXRechnungHelper.InvoiceDutyTaxFeeCategoryCodeFromStr(TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//cac:TaxCategory/cbc:ID'));
        TaxPercent := TXRechnungHelper.PercentageFromStr(TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//cac:TaxCategory/cbc:Percent'));
        //TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//cac:TaxCategory/cac:TaxScheme/cbc:ID') Ausgabe VAT fest programmiert
      end;
    end;

    _Invoice.LineAmount := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(xml,'//cac:LegalMonetaryTotal/cbc:LineExtensionAmount'));
    _Invoice.TaxExclusiveAmount := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(xml,'//cac:LegalMonetaryTotal/cbc:TaxExclusiveAmount'));
    _Invoice.TaxInclusiveAmount := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(xml,'//cac:LegalMonetaryTotal/cbc:TaxInclusiveAmount'));
    _Invoice.AllowanceTotalAmount := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(xml,'//cac:LegalMonetaryTotal/cbc:AllowanceTotalAmount'));
    _Invoice.ChargeTotalAmount := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(xml,'//cac:LegalMonetaryTotal/cbc:ChargeTotalAmount'));
    _Invoice.PrepaidAmount := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(xml,'//cac:LegalMonetaryTotal/cbc:PrepaidAmount'));
    _Invoice.PayableRoundingAmount := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(xml,'//cac:LegalMonetaryTotal/cbc:PayableRoundingAmount'));
    _Invoice.PayableAmount := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(xml,'//cac:LegalMonetaryTotal/cbc:PayableAmount'));

    if TXRechnungXMLHelper.SelectNodes(xml,'.//cac:InvoiceLine',nodes) then
    for i := 0 to nodes.length-1 do
      InternalReadInvoiceLine(_Invoice.InvoiceLines.AddInvoiceLine,nodes[i]);
    if TXRechnungXMLHelper.SelectNodes(xml,'.//cac:CreditNoteLine',nodes) then
    for i := 0 to nodes.length-1 do
      InternalReadInvoiceLine(_Invoice.InvoiceLines.AddInvoiceLine,nodes[i]);

    Result := true;
  except
    on E:Exception do _Error := E.ClassName+' '+E.Message;
  end;
end;

//Unterpositionen aus flach gelesenen Positionen aufbauen. CII (und der Weg ueber die
//ZUGFeRD-Bibliothek) kennt keine Verschachtelung: jede Unterposition verweist ueber
//ParentLineID (BT-X-304) auf die LineID ihrer Oberposition. _Lines enthaelt die
//Positionen in Dokumentreihenfolge (alle zunaechst in _Invoice.InvoiceLines),
//_ParentLineIDs je Position den Verweis, _NoAmountLines die Positionen ohne BT-131.
class procedure TXRechnungInvoiceAdapter301.BuildSubInvoiceLines(_Invoice: TInvoice;
  _Lines: TList; _ParentLineIDs: TStrings; _NoAmountLines: TList);
var
  i,j,k : Integer;
  parentLine : TInvoiceLine;
  parentLineID : String;
  childHasCode : Boolean;

  //wie XPath normalize-space(): Leerraum am Rand entfernen, innen auf ein
  //Leerzeichen zusammenfassen (so vergleichen BR-FXEXT-08 und -11)
  function InternalNormalizeSpace(const _Val : String) : String;
  var
    i : Integer;
    lastWasSpace : Boolean;
  begin
    Result := '';
    lastWasSpace := false;
    for i := 1 to Length(_Val) do
    if (_Val[i] = ' ') or (_Val[i] = #9) or (_Val[i] = #10) or (_Val[i] = #13) then
      lastWasSpace := true
    else
    begin
      if lastWasSpace and (Result <> '') then
        Result := Result + ' ';
      Result := Result + _Val[i];
      lastWasSpace := false;
    end;
  end;

  function InternalContainsLine(_Line, _Candidate : TInvoiceLine) : Boolean;
  var
    i : Integer;
  begin
    Result := true;
    for i := 0 to _Line.SubInvoiceLines.Count-1 do
    if (_Line.SubInvoiceLines[i] = _Candidate) or
       InternalContainsLine(_Line.SubInvoiceLines[i],_Candidate) then
      exit;
    Result := false;
  end;

  //GROUP ohne BT-131 (erlaubt): die Summe der DETAIL- und GROUP-Unterpositionen
  //eintragen, genau das verlangt BR-FXEXT-08 - sonst wuerde 0.00 geschrieben
  function InternalGroupAmount(_Line : TInvoiceLine) : Currency;
  var
    i : Integer;
  begin
    if (_NoAmountLines.IndexOf(_Line) < 0) or (_Line.LineStatusReasonCode <> ilsrc_Group) then
    begin
      Result := _Line.LineAmount;
      exit;
    end;
    Result := 0;
    for i := 0 to _Line.SubInvoiceLines.Count-1 do
    if TXRechnungHelper.InvoiceLineStatusReasonCodeOf(_Line.SubInvoiceLines[i],true) in [ilsrc_Detail,ilsrc_Group] then
      Result := Result + InternalGroupAmount(_Line.SubInvoiceLines[i]);
  end;

begin
  //Umhaengen in Dokumentreihenfolge. Bei unbekannter Oberposition oder einem
  //Zyklus bleibt die Position auf ihrer Ebene. Verglichen wird wie im
  //Schematron mit normalize-space().
  for i := 0 to _Lines.Count-1 do
  begin
    parentLineID := InternalNormalizeSpace(_ParentLineIDs[i]);
    if parentLineID = '' then
      continue;
    parentLine := nil;
    for j := 0 to _Lines.Count-1 do
    if (j <> i) and (InternalNormalizeSpace(TInvoiceLine(_Lines[j]).ID) = parentLineID) then
    begin
      parentLine := TInvoiceLine(_Lines[j]);
      break;
    end;
    if (parentLine = nil) or InternalContainsLine(TInvoiceLine(_Lines[i]),parentLine) then
      continue;
    _Invoice.InvoiceLines.Extract(TInvoiceLine(_Lines[i]));
    parentLine.SubInvoiceLines.Add(TInvoiceLine(_Lines[i]));
  end;
  //Eine Oberposition ohne BT-X-8 ist laut Schematron eine regulaere Position
  //(DETAIL) und zaehlt in die Summen. Ohne Code wuerde der Schreibcode sie wegen
  //ihrer Unterpositionen als GROUP ausgeben und damit umdeuten. Das gilt nur, wenn
  //die Unterpositionen selbst einen Code tragen (in CII Pflicht, BR-FXEXT-06);
  //aus UBL stammende Unterpositionen haben keinen, dort zaehlt die Oberposition.
  for i := 0 to _Lines.Count-1 do
  if (TInvoiceLine(_Lines[i]).SubInvoiceLines.Count > 0) and
     (TInvoiceLine(_Lines[i]).LineStatusReasonCode = ilsrc_None) then
  begin
    childHasCode := false;
    for k := 0 to TInvoiceLine(_Lines[i]).SubInvoiceLines.Count-1 do
    if TInvoiceLine(_Lines[i]).SubInvoiceLines[k].LineStatusReasonCode <> ilsrc_None then
    begin
      childHasCode := true;
      break;
    end;
    if childHasCode then
      TInvoiceLine(_Lines[i]).LineStatusReasonCode := ilsrc_Detail;
  end;
  for i := 0 to _NoAmountLines.Count-1 do
    TInvoiceLine(_NoAmountLines[i]).LineAmount := InternalGroupAmount(TInvoiceLine(_NoAmountLines[i]));
end;

class function TXRechnungInvoiceAdapter301.LoadDocumentUNCEFACT(_Invoice: TInvoice;
  _Xml: IXMLDocument; out _Error : String) : Boolean;
var
  xml : IXMLDOMDocument2;
  node,node2,node3,node4,nodeSupplyChainTradeTransaction,
  nodeApplicableHeaderTradeAgreement : IXMLDOMNode;
  nodes : IXMLDOMNodeList;
  i : Integer;
  lines,noAmountLines : TList;
  parentLineIDs : TStringList;

  procedure InternalReadInvoiceLine(_Invoiceline : TInvoiceLine; _Node : IXMLDOMNode);
  var
    node,node2,node3 : IXMLDOMNode;
    nodes : IXMLDOMNodeList;
    i : Integer;
  begin
    if TXRechnungXMLHelper.SelectNode(_Node,'.//ram:AssociatedDocumentLineDocument',node2) then
    begin
      _Invoiceline.ID := TXRechnungXMLHelper.SelectNodeText(node2,'.//ram:LineID');
      _Invoiceline.LineStatusReasonCode := TXRechnungHelper.InvoiceLineStatusReasonCodeFromStr(TXRechnungXMLHelper.SelectNodeText(node2,'ram:LineStatusReasonCode'));
      if TXRechnungXMLHelper.SelectNode(node2,'.//ram:IncludedNote',node) then
        _Invoiceline.Note := TXRechnungXMLHelper.SelectNodeText(node,'.//ram:Content');
    end;
    if TXRechnungXMLHelper.SelectNode(_Node,'.//ram:SpecifiedTradeProduct',node2) then
    begin
      if (TXRechnungXMLHelper.SelectNode(node2,'ram:GlobalID',node3)) then
      if (TXRechnungXMLHelper.SelectAttributeText(node3,'schemeID') = '0160') then
        _Invoiceline.GlobalID_EAN_GTIN := node3.text;
      _Invoiceline.SellersItemIdentification := TXRechnungXMLHelper.SelectNodeText(node2,'ram:SellerAssignedID');
      _Invoiceline.BuyersItemIdentification := TXRechnungXMLHelper.SelectNodeText(node2,'./ram:BuyerAssignedID');
      _Invoiceline.Name := TXRechnungXMLHelper.SelectNodeText(node2,'ram:Name');
      _Invoiceline.Description := TXRechnungXMLHelper.SelectNodeText(node2,'ram:Description');
      if TXRechnungXMLHelper.SelectNodes(node2,'ram:ApplicableProductCharacteristic',nodes) then
      for i := 0 to nodes.length-1 do
      with _Invoiceline.ItemAttributes.AddItemAttribute do
      begin
        Name := TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:Description');
        Value := TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:Value');
      end;
      if TXRechnungXMLHelper.SelectNodes(node2,'ram:DesignatedProductClassification',nodes) then
      for i := 0 to nodes.length-1 do
      with _Invoiceline.ItemClassifications.AddItemClassification do
      begin
        if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:ClassCode',node3) then
        begin
          ClassCode := node3.text;
          ListID := TXRechnungXMLHelper.SelectAttributeText(node3,'listID');
          ListVersionID := TXRechnungXMLHelper.SelectAttributeText(node3,'listVersionID');
        end;
        ClassificationName := TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:ClassName');
      end;
      _Invoiceline.OriginTradeCountry := TXRechnungXMLHelper.SelectNodeText(node2,'ram:OriginTradeCountry/ram:ID');
    end;
    if TXRechnungXMLHelper.SelectNode(_Node,'.//ram:SpecifiedLineTradeAgreement',node2) then
    begin
      _InvoiceLine.OrderNumber :=  TXRechnungXMLHelper.SelectNodeText(node2,'.//ram:BuyerOrderReferencedDocument/ram:IssuerAssignedID');
      _InvoiceLine.OrderLineReference :=  TXRechnungXMLHelper.SelectNodeText(node2,'.//ram:BuyerOrderReferencedDocument/ram:LineID');
      if TXRechnungXMLHelper.SelectNode(node2,'.//ram:GrossPriceProductTradePrice',node3) then
      begin
        _Invoiceline.GrossPriceAmount := TXRechnungHelper.UnitPriceAmountFromStr(TXRechnungXMLHelper.SelectNodeText(node3,'.//ram:ChargeAmount'));
        _Invoiceline.DiscountOnTheGrossPrice := TXRechnungHelper.UnitPriceAmountFromStr(TXRechnungXMLHelper.SelectNodeText(node3,'.//ram:AppliedTradeAllowanceCharge/ram:ActualAmount'));
      end;
      if TXRechnungXMLHelper.SelectNode(node2,'.//ram:NetPriceProductTradePrice',node3) then
      begin
        _Invoiceline.NetPriceAmount := TXRechnungHelper.UnitPriceAmountFromStr(TXRechnungXMLHelper.SelectNodeText(node3,'.//ram:ChargeAmount'));
        if TXRechnungXMLHelper.SelectNode(node3,'.//ram:BasisQuantity',node) then
        begin
          _Invoiceline.BaseQuantityUnitCode := TXRechnungHelper.InvoiceUnitCodeFromStr(TXRechnungXMLHelper.SelectAttributeText(node,'unitCode'),_Invoiceline.BaseQuantityUnitCodeText);
          _Invoiceline.BaseQuantity := TXRechnungHelper.FloatFromStr(node.text);
        end;
      end;
    end;
    if TXRechnungXMLHelper.SelectNode(_Node,'.//ram:SpecifiedLineTradeDelivery',node2) then
    begin
      if TXRechnungXMLHelper.SelectNode(node2,'.//ram:BilledQuantity',node) then
      begin
        _Invoiceline.UnitCode := TXRechnungHelper.InvoiceUnitCodeFromStr(TXRechnungXMLHelper.SelectAttributeText(node,'unitCode'),_Invoiceline.UnitCodeText);
        _Invoiceline.Quantity := TXRechnungHelper.QuantityFromStr(node.text);
      end;
      //nur EXTENDED, wird aber unabhaengig vom Profil gelesen
      if TXRechnungXMLHelper.SelectNode(node2,'ram:ActualDeliverySupplyChainEvent/ram:OccurrenceDateTime/udt:DateTimeString',node) then
        _Invoiceline.ActualDeliveryDate := TXRechnungHelper.DateFromStrUNCEFACTFormat(node.text);
      if TXRechnungXMLHelper.SelectNode(node2,'ram:DeliveryNoteReferencedDocument',node3) then
      begin
        _Invoiceline.DeliveryNoteNumber := TXRechnungXMLHelper.SelectNodeText(node3,'ram:IssuerAssignedID'); //BT-X-92
        _Invoiceline.DeliveryNoteLineID := TXRechnungXMLHelper.SelectNodeText(node3,'ram:LineID'); //BT-X-93
        if TXRechnungXMLHelper.SelectNode(node3,'ram:FormattedIssueDateTime/qdt:DateTimeString',node) then
          _Invoiceline.DeliveryNoteDate := TXRechnungHelper.DateFromStrUNCEFACTFormat(node.text); //BT-X-94
      end;
    end;
    if TXRechnungXMLHelper.SelectNode(_Node,'.//ram:SpecifiedLineTradeSettlement',node2) then
    begin
      if TXRechnungXMLHelper.SelectNode(node2,'.//ram:ApplicableTradeTax',node) then
      begin
        _Invoiceline.TaxExemptionReason := TXRechnungXMLHelper.SelectNodeText(node,'.//ram:ExemptionReason');
        _Invoiceline.TaxExemptionReasonCode := TXRechnungXMLHelper.SelectNodeText(node,'.//ram:ExemptionReasonCode');
        _Invoiceline.TaxCategory := TXRechnungHelper.InvoiceDutyTaxFeeCategoryCodeFromStr(TXRechnungXMLHelper.SelectNodeText(node,'.//ram:CategoryCode'));
        _Invoiceline.TaxPercent := TXRechnungHelper.PercentageFromStr(TXRechnungXMLHelper.SelectNodeText(node,'.//ram:RateApplicablePercent'));
      end;
      if TXRechnungXMLHelper.SelectNode(node2,'.//ram:BillingSpecifiedPeriod',node) then
      begin
        if TXRechnungXMLHelper.SelectNode(node,'.//ram:StartDateTime',node3) then
          _Invoiceline.InvoiceLinePeriodStartDate := TXRechnungHelper.DateFromStrUNCEFACTFormat(TXRechnungXMLHelper.SelectNodeText(node3,'.//udt:DateTimeString'));
        if TXRechnungXMLHelper.SelectNode(node,'.//ram:EndDateTime',node3) then
          _Invoiceline.InvoiceLinePeriodEndDate := TXRechnungHelper.DateFromStrUNCEFACTFormat(TXRechnungXMLHelper.SelectNodeText(node3,'.//udt:DateTimeString'));
      end;
      if TXRechnungXMLHelper.SelectNodes(node2,'.//ram:SpecifiedTradeAllowanceCharge',nodes) then
      for i := 0 to nodes.length-1 do
      with _Invoiceline.AllowanceCharges.AddAllowanceCharge do
      begin
        if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:ChargeIndicator/udt:Indicator',node) then
          ChargeIndicator := StrToBoolDef(node.text,false);
        MultiplierFactorNumeric := TXRechnungHelper.FloatFromStr(TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:CalculationPercent'));
        BaseAmount  := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:BasisAmount'));
        Amount  := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:ActualAmount'));
        if ChargeIndicator then
          ReasonCodeCharge := TXRechnungHelper.InvoiceSpecialServiceDescriptionCodeFromStr(TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:ReasonCode'))
        else
          ReasonCodeAllowance := TXRechnungHelper.InvoiceAllowanceOrChargeIdentCodeFromStr(TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:ReasonCode'));
        Reason := TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:Reason');
      end;
      if TXRechnungXMLHelper.SelectNode(node2,'.//ram:SpecifiedTradeSettlementLineMonetarySummation',node) then
      begin
        _Invoiceline.LineAmount := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(node,'.//ram:LineTotalAmount'));
      end;
      //BT-128 : nur die Referenz mit dem Code 130 ist die Objektkennung, EXTENDED erlaubt weitere
      if TXRechnungXMLHelper.SelectNodes(node2,'ram:AdditionalReferencedDocument',nodes) then
      for i := 0 to nodes.length-1 do
      if TXRechnungXMLHelper.SelectNodeText(nodes[i],'ram:TypeCode') = '130' then
      begin
        _InvoiceLine.ObjectIdentifier := TXRechnungXMLHelper.SelectNodeText(nodes[i],'ram:IssuerAssignedID');
        _InvoiceLine.ObjectIdentifierSchemeID := TXRechnungXMLHelper.SelectNodeText(nodes[i],'ram:ReferenceTypeCode');
        break;
      end;
      _InvoiceLine.BuyerAccountingReference := TXRechnungXMLHelper.SelectNodeText(node2, './/ram:ReceivableSpecifiedTradeAccountingAccount/ram:ID');
    end;
  end;

begin
  Result := false;
  _Error := '';
  try
    xml := TXRechnungXMLHelper.PrepareDocumentForXPathQuerys(_Xml);
    if TXRechnungXMLHelper.SelectNode(xml,'//*[local-name()="ExchangedDocumentContext"]/ram:BusinessProcessSpecifiedDocumentContextParameter/ram:ID',node) then
      _Invoice.ProfileID := node.Text;
    if TXRechnungXMLHelper.SelectNode(xml,'//*[local-name()="ExchangedDocument"]/ram:ID',node) then
      _Invoice.InvoiceNumber := node.Text;
    if TXRechnungXMLHelper.SelectNode(xml,'//*[local-name()="ExchangedDocument"]/ram:IssueDateTime/udt:DateTimeString',node) then
      _Invoice.InvoiceIssueDate := TXRechnungHelper.DateFromStrUNCEFACTFormat(node.Text);
    if TXRechnungXMLHelper.SelectNode(xml,'//*[local-name()="ExchangedDocument"]/ram:TypeCode',node) then
      _Invoice.InvoiceTypeCode := TXRechnungHelper.InvoiceTypeCodeFromStr(node.Text);
    if TXRechnungXMLHelper.SelectNodes(xml,'//*[local-name()="ExchangedDocument"]/ram:IncludedNote',nodes) then
    for i := 0 to nodes.length-1 do
    begin
      _Invoice.Notes.AddNote.Content := TXRechnungXMLHelper.SelectNodeText(nodes[i], './/ram:Content');
      _Invoice.Notes.Last.SubjectCode := TXRechnungHelper.InvoiceNoteSubjectCodeFromStr(TXRechnungXMLHelper.SelectNodeText(nodes[i], './/ram:SubjectCode'));
    end;

    if not TXRechnungXMLHelper.SelectNode(xml,'//*[local-name()="SupplyChainTradeTransaction"]',nodeSupplyChainTradeTransaction) then
      exit;

    if TXRechnungXMLHelper.SelectNodes(xml,'.//*[local-name()="SupplyChainTradeTransaction"]/ram:IncludedSupplyChainTradeLineItem',nodes) then
    begin
      lines := TList.Create;
      noAmountLines := TList.Create;
      parentLineIDs := TStringList.Create;
      try
        for i := 0 to nodes.length-1 do
        begin
          lines.Add(_Invoice.InvoiceLines.AddInvoiceLine);
          InternalReadInvoiceLine(TInvoiceLine(lines[i]),nodes[i]);
          parentLineIDs.Add(TXRechnungXMLHelper.SelectNodeText(nodes[i],'ram:AssociatedDocumentLineDocument/ram:ParentLineID'));
          if not TXRechnungXMLHelper.SelectNode(nodes[i],'ram:SpecifiedLineTradeSettlement/ram:SpecifiedTradeSettlementLineMonetarySummation/ram:LineTotalAmount',node) then
            noAmountLines.Add(lines[i]);
        end;
        //Unterpositionen (BT-X-304, nur EXTENDED)
        BuildSubInvoiceLines(_Invoice,lines,parentLineIDs,noAmountLines);
      finally
        parentLineIDs.Free;
        noAmountLines.Free;
        lines.Free;
      end;
    end;

    if TXRechnungXMLHelper.SelectNode(nodeSupplyChainTradeTransaction,'.//ram:ApplicableHeaderTradeAgreement',nodeApplicableHeaderTradeAgreement) then
    begin
      if TXRechnungXMLHelper.SelectNode(nodeApplicableHeaderTradeAgreement,'.//ram:BuyerReference',node) then
        _Invoice.BuyerReference := node.text;

      if TXRechnungXMLHelper.SelectNode(nodeApplicableHeaderTradeAgreement,'.//ram:SellerTradeParty',node2) then
      begin
        if TXRechnungXMLHelper.SelectNode(nodeApplicableHeaderTradeAgreement,'.//ram:SellerTradeParty/ram:ID',node) then
          _Invoice.AccountingSupplierParty.IdentifierSellerBuyer := node.text;
        if TXRechnungXMLHelper.SelectNode(nodeApplicableHeaderTradeAgreement,'.//ram:SellerTradeParty/ram:GlobalID',node) then
        begin
          _Invoice.AccountingSupplierParty.GlobalIdentifierSellerBuyer := node.text;
          _Invoice.AccountingSupplierParty.GlobalIdentifierSellerBuyerSchemeID := TXRechnungXMLHelper.SelectAttributeText(node,'schemeID');
        end;
        if TXRechnungXMLHelper.SelectNode(node2,'.//ram:Name',node) then
          _Invoice.AccountingSupplierParty.RegistrationName := node.text;
        _Invoice.AccountingSupplierParty.AdditionalLegalInformationSeller := TXRechnungXMLHelper.SelectNodeText(node2,'.//ram:Description');

        if TXRechnungXMLHelper.SelectNode(node2,'.//ram:SpecifiedLegalOrganization',node3) then
        begin
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:ID',node) then
            _Invoice.AccountingSupplierParty.CompanyID := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:TradingBusinessName',node) then
            _Invoice.AccountingSupplierParty.Name := node.text;
        end;
        if TXRechnungXMLHelper.SelectNode(node2,'.//ram:DefinedTradeContact',node3) then
        begin
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:PersonName',node) then
            _Invoice.AccountingSupplierParty.ContactName := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:TelephoneUniversalCommunication',node4) then
          if TXRechnungXMLHelper.SelectNode(node4,'.//ram:CompleteNumber',node) then
            _Invoice.AccountingSupplierParty.ContactTelephone := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:EmailURIUniversalCommunication',node4) then
          if TXRechnungXMLHelper.SelectNode(node4,'.//ram:URIID',node) then
            _Invoice.AccountingSupplierParty.ContactElectronicMail := node.text;
        end;
        if TXRechnungXMLHelper.SelectNode(node2,'.//ram:PostalTradeAddress',node3) then
        begin
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:PostcodeCode',node) then
            _Invoice.AccountingSupplierParty.Address.PostalZone := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:LineOne',node) then
            _Invoice.AccountingSupplierParty.Address.StreetName := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:LineTwo',node) then
            _Invoice.AccountingSupplierParty.Address.AdditionalStreetName := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:LineThree',node) then
            _Invoice.AccountingSupplierParty.Address.AddressLine := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:CityName',node) then
            _Invoice.AccountingSupplierParty.Address.City := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:CountryID',node) then
            _Invoice.AccountingSupplierParty.Address.CountryCode := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:CountrySubDivisionName',node) then
            _Invoice.AccountingSupplierParty.Address.CountrySubentity := node.text;
        end;
        if TXRechnungXMLHelper.SelectNode(node2,'.//ram:URIUniversalCommunication',node3) then
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:URIID',node) then
          begin
            _Invoice.AccountingSupplierParty.ElectronicAddressSellerBuyer := node.text;
            _Invoice.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := TXRechnungXMLHelper.SelectAttributeText(node,'schemeID');
          end;
        if TXRechnungXMLHelper.SelectNodes(node2,'.//ram:SpecifiedTaxRegistration',nodes) then
        for i := 0 to nodes.length-1 do
        if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:ID',node3) then
        begin
          if SameText(TXRechnungXMLHelper.SelectAttributeText(node3,'schemeID'),'VA') then
            _Invoice.AccountingSupplierParty.VATCompanyID := node3.text
          else
          if SameText(TXRechnungXMLHelper.SelectAttributeText(node3,'schemeID'),'FC') then
            _Invoice.AccountingSupplierParty.VATCompanyNumber := node3.text;
        end;
      end;
      if TXRechnungXMLHelper.SelectNode(nodeApplicableHeaderTradeAgreement,'.//ram:BuyerTradeParty',node2) then
      begin
        if TXRechnungXMLHelper.SelectNode(nodeApplicableHeaderTradeAgreement,'.//ram:BuyerTradeParty/ram:ID',node) then
          _Invoice.AccountingCustomerParty.IdentifierSellerBuyer := node.text;
        if TXRechnungXMLHelper.SelectNode(nodeApplicableHeaderTradeAgreement,'.//ram:BuyerTradeParty/ram:GlobalID',node) then
        begin
          _Invoice.AccountingCustomerParty.GlobalIdentifierSellerBuyer := node.text;
          _Invoice.AccountingCustomerParty.GlobalIdentifierSellerBuyerSchemeID := TXRechnungXMLHelper.SelectAttributeText(node,'schemeID');
        end;
        if TXRechnungXMLHelper.SelectNode(node2,'.//ram:Name',node) then
          _Invoice.AccountingCustomerParty.RegistrationName := node.text;

        if TXRechnungXMLHelper.SelectNode(node2,'.//ram:SpecifiedLegalOrganization',node3) then
        begin
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:ID',node) then
            _Invoice.AccountingCustomerParty.CompanyID := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:TradingBusinessName',node) then
            _Invoice.AccountingCustomerParty.Name := node.text;
        end;
        if TXRechnungXMLHelper.SelectNode(node2,'.//ram:DefinedTradeContact',node3) then
        begin
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:PersonName',node) then
            _Invoice.AccountingCustomerParty.ContactName := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:TelephoneUniversalCommunication',node4) then
          if TXRechnungXMLHelper.SelectNode(node4,'.//ram:CompleteNumber',node) then
            _Invoice.AccountingCustomerParty.ContactTelephone := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:EmailURIUniversalCommunication',node4) then
          if TXRechnungXMLHelper.SelectNode(node4,'.//ram:URIID',node) then
            _Invoice.AccountingCustomerParty.ContactElectronicMail := node.text;
        end;
        if TXRechnungXMLHelper.SelectNode(node2,'.//ram:PostalTradeAddress',node3) then
        begin
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:PostcodeCode',node) then
            _Invoice.AccountingCustomerParty.Address.PostalZone := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:LineOne',node) then
            _Invoice.AccountingCustomerParty.Address.StreetName := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:LineTwo',node) then
            _Invoice.AccountingCustomerParty.Address.AdditionalStreetName := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:LineThree',node) then
            _Invoice.AccountingCustomerParty.Address.AddressLine := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:CityName',node) then
            _Invoice.AccountingCustomerParty.Address.City := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:CountryID',node) then
            _Invoice.AccountingCustomerParty.Address.CountryCode := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:CountrySubDivisionName',node) then
            _Invoice.AccountingCustomerParty.Address.CountrySubentity := node.text;
        end;
        if TXRechnungXMLHelper.SelectNode(node2,'.//ram:URIUniversalCommunication',node3) then
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:URIID',node) then
          begin
            _Invoice.AccountingCustomerParty.ElectronicAddressSellerBuyer := node.text;
            _Invoice.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := TXRechnungXMLHelper.SelectAttributeText(node,'schemeID');
          end;

        if TXRechnungXMLHelper.SelectNodes(node2,'.//ram:SpecifiedTaxRegistration',nodes) then
        for i := 0 to nodes.length-1 do
        if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:ID',node3) then
        begin
          if SameText(TXRechnungXMLHelper.SelectAttributeText(node3,'schemeID'),'VA') then
            _Invoice.AccountingCustomerParty.VATCompanyID := node3.text
          else
          if SameText(TXRechnungXMLHelper.SelectAttributeText(node3,'schemeID'),'FC') then
            _Invoice.AccountingCustomerParty.VATCompanyNumber := node3.text;
        end;
      end;
      if TXRechnungXMLHelper.SelectNode(nodeApplicableHeaderTradeAgreement,'.//ram:SellerOrderReferencedDocument',node2) then
      if TXRechnungXMLHelper.SelectNode(node2,'.//ram:IssuerAssignedID',node) then
        _Invoice.SellerOrderReference := node.text;
      if TXRechnungXMLHelper.SelectNode(nodeApplicableHeaderTradeAgreement,'.//ram:BuyerOrderReferencedDocument',node2) then
      if TXRechnungXMLHelper.SelectNode(node2,'.//ram:IssuerAssignedID',node) then
        _Invoice.PurchaseOrderReference := node.text;
      if TXRechnungXMLHelper.SelectNode(nodeApplicableHeaderTradeAgreement,'.//ram:ContractReferencedDocument',node2) then
      if TXRechnungXMLHelper.SelectNode(node2,'.//ram:IssuerAssignedID',node) then
        _Invoice.ContractDocumentReference := node.text;

      if TXRechnungXMLHelper.SelectNodes(nodeApplicableHeaderTradeAgreement,'.//ram:AdditionalReferencedDocument',nodes) then
      for i := 0 to nodes.length-1 do
      with _Invoice.Attachments.AddAttachment(iat_application_None) do
      begin
        ID := TXRechnungXMLHelper.SelectNodeText(nodes.item[i],'.//ram:IssuerAssignedID');
        DocumentDescription := TXRechnungXMLHelper.SelectNodeText(nodes.item[i],'.//ram:Name');
        if TXRechnungXMLHelper.FindNode(nodes.item[i],'.//ram:URIID') then
          ExternalReference := TXRechnungXMLHelper.SelectNodeText(nodes.item[i],'.//ram:URIID');
        if TXRechnungXMLHelper.FindNode(nodes.item[i],'.//ram:TypeCode') then
          TypeCode := TXRechnungHelper.InvoiceAttachmentTypeCodeFromStr(TXRechnungXMLHelper.SelectNodeText(nodes.item[i],'.//ram:TypeCode'));
        //BT-18-1
        if TypeCode = iatc_130 then
          SchemeID := TXRechnungXMLHelper.SelectNodeText(nodes.item[i],'.//ram:ReferenceTypeCode');
        if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//ram:AttachmentBinaryObject',node) then
        begin
          AttachmentType := TXRechnungHelper.InvoiceAttachmentTypeFromStr(TXRechnungXMLHelper.SelectAttributeText(node,'mimeCode'));
          Filename := TXRechnungXMLHelper.SelectAttributeText(node,'filename');
          SetDataFromBase64(node.Text);
        end;
      end;
      if TXRechnungXMLHelper.SelectNode(nodeApplicableHeaderTradeAgreement,'.//ram:SpecifiedProcuringProject',node2) then
      begin
        if TXRechnungXMLHelper.SelectNode(node2,'.//ram:ID',node) then
          _Invoice.ProjectReference := node.text;
      end;
    end;
    if TXRechnungXMLHelper.SelectNode(nodeSupplyChainTradeTransaction,'.//ram:ApplicableHeaderTradeDelivery',nodeApplicableHeaderTradeAgreement) then
    begin
      if TXRechnungXMLHelper.SelectNode(nodeApplicableHeaderTradeAgreement,'.//ram:ShipToTradeParty',node2) then
      begin
        //BT-71 mit Schema in ram:GlobalID, ohne Schema in ram:ID
        if TXRechnungXMLHelper.SelectNode(node2,'.//ram:GlobalID',node3) then
        begin
          if node3.attributes.getNamedItem('schemeID') <> nil then
            _Invoice.DeliveryInformation.LocationIdentifierSchemeID := node3.attributes.getNamedItem('schemeID').text;
          _Invoice.DeliveryInformation.LocationIdentifier := node3.text;
        end else
        if TXRechnungXMLHelper.SelectNode(node2,'./ram:ID',node3) then
        begin
          _Invoice.DeliveryInformation.LocationIdentifierSchemeID := '';
          _Invoice.DeliveryInformation.LocationIdentifier := node3.text;
        end;
        _Invoice.DeliveryInformation.Name := TXRechnungXMLHelper.SelectNodeText(node2,'.//ram:Name');
        if TXRechnungXMLHelper.SelectNode(node2,'.//ram:PostalTradeAddress',node3) then
        begin
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:PostcodeCode',node) then
            _Invoice.DeliveryInformation.Address.PostalZone := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:LineOne',node) then
            _Invoice.DeliveryInformation.Address.StreetName := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:LineTwo',node) then
            _Invoice.DeliveryInformation.Address.AdditionalStreetName := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:LineThree',node) then
            _Invoice.DeliveryInformation.Address.AddressLine := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:CityName',node) then
            _Invoice.DeliveryInformation.Address.City := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:CountryID',node) then
            _Invoice.DeliveryInformation.Address.CountryCode := node.text;
          if TXRechnungXMLHelper.SelectNode(node3,'.//ram:CountrySubDivisionName',node) then
            _Invoice.DeliveryInformation.Address.CountrySubentity := node.text;
        end;
      end;

      if TXRechnungXMLHelper.SelectNode(nodeApplicableHeaderTradeAgreement,'.//ram:ActualDeliverySupplyChainEvent',node2) then
      if TXRechnungXMLHelper.SelectNode(node2,'.//ram:OccurrenceDateTime',node3) then
      if TXRechnungXMLHelper.SelectNode(node3,'.//udt:DateTimeString',node) then
        _Invoice.DeliveryInformation.ActualDeliveryDate := TXRechnungHelper.DateFromStrUNCEFACTFormat(node.Text);

      if TXRechnungXMLHelper.SelectNode(nodeApplicableHeaderTradeAgreement,'.//ram:DespatchAdviceReferencedDocument',node2) then
      begin
        if TXRechnungXMLHelper.SelectNode(node2,'.//ram:IssuerAssignedID',node3) then
          _Invoice.DeliveryReceiptNumber := Node3.text;
        if TXRechnungXMLHelper.SelectNode(node2,'.//ram:FormattedIssueDateTime/qdt:DateTimeString',node3) then
          _Invoice.DeliveryReceiptDate := TXRechnungHelper.DateFromStrUNCEFACTFormat(Node3.text);
      end;

      if TXRechnungXMLHelper.SelectNode(nodeApplicableHeaderTradeAgreement,'.//ram:ReceivingAdviceReferencedDocument',node2) then
      if TXRechnungXMLHelper.SelectNode(node2,'.//ram:IssuerAssignedID',node3) then
        _Invoice.ReceiptDocumentReference := Node3.text;

      if TXRechnungXMLHelper.SelectNode(nodeApplicableHeaderTradeAgreement,'.//ram:DeliveryNoteReferencedDocument',node2) then
      begin
        if TXRechnungXMLHelper.SelectNode(node2,'.//ram:IssuerAssignedID',node3) then
          _Invoice.DeliveryReceiptNumberExtended := Node3.text;
        if TXRechnungXMLHelper.SelectNode(node2,'.//ram:FormattedIssueDateTime/qdt:DateTimeString',node3) then
          _Invoice.DeliveryReceiptDateExtended := TXRechnungHelper.DateFromStrUNCEFACTFormat(Node3.text);
      end;
    end;
    if TXRechnungXMLHelper.SelectNode(nodeSupplyChainTradeTransaction,'.//ram:ApplicableHeaderTradeSettlement',nodeApplicableHeaderTradeAgreement) then
    begin
      _Invoice.AccountingSupplierParty.BankAssignedCreditorIdentifier := TXRechnungXMLHelper.SelectNodeText(nodeApplicableHeaderTradeAgreement,'.//ram:CreditorReferenceID');
      _Invoice.PaymentID := TXRechnungXMLHelper.SelectNodeText(nodeApplicableHeaderTradeAgreement,'.//ram:PaymentReference');
      _Invoice.InvoiceCurrencyCode := TXRechnungXMLHelper.SelectNodeText(nodeApplicableHeaderTradeAgreement,'.//ram:InvoiceCurrencyCode');
      if TXRechnungXMLHelper.SelectNode(nodeApplicableHeaderTradeAgreement,'./ram:PayeeTradeParty',node2) then
      begin
        //BT-60 steht ohne Schema in ram:ID, mit Schema in ram:GlobalID
        if TXRechnungXMLHelper.SelectNode(node2,'./ram:GlobalID',node3) then
        begin
          if node3.attributes.getNamedItem('schemeID') <> nil then
            _Invoice.PayeeParty.IdentifierSchemeID := node3.attributes.getNamedItem('schemeID').text;
          _Invoice.PayeeParty.Identifier := node3.text;
        end else
          _Invoice.PayeeParty.Identifier := TXRechnungXMLHelper.SelectNodeText(node2,'./ram:ID');
        _Invoice.PayeeParty.Name := TXRechnungXMLHelper.SelectNodeText(node2,'./ram:Name');
        if TXRechnungXMLHelper.SelectNode(node2,'./ram:SpecifiedLegalOrganization/ram:ID',node3) then
        begin
          if node3.attributes.getNamedItem('schemeID') <> nil then
            _Invoice.PayeeParty.CompanyIDSchemeID := node3.attributes.getNamedItem('schemeID').text;
          _Invoice.PayeeParty.CompanyID := node3.text;
        end;
      end;
      if TXRechnungXMLHelper.SelectNodes(nodeApplicableHeaderTradeAgreement,'.//ram:SpecifiedTradeSettlementPaymentMeans',nodes) then
      for i := 0 to nodes.length-1 do
      with _Invoice.PaymentTypes.AddPaymentType do
      begin
        if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//ram:TypeCode',node) then
          PaymentMeansCode := TXRechnungHelper.InvoicePaymentMeansCodeFromStr(node.text);
        PaymentMeansInformation := TXRechnungXMLHelper.SelectNodeText(nodes.item[i],'.//ram:Information');
        if PaymentMeansCode = ipmc_SEPADirectDebit then
        begin
          if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//ram:PayerPartyDebtorFinancialAccount',node3) then
            FinancialAccount := TXRechnungXMLHelper.SelectNodeText(node3,'.//ram:IBANID');
        end else
        if PaymentMeansCode = ipmc_CreditCard then
        begin
          if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//ram:ApplicableTradeSettlementFinancialCard',node3) then
          begin
            FinancialAccount := TXRechnungXMLHelper.SelectNodeText(node3,'.//ram:ID');
            FinancialAccountName := TXRechnungXMLHelper.SelectNodeText(node3,'.//ram:CardholderName');
          end;
        end else
        if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//ram:PayeePartyCreditorFinancialAccount',node3) then
        begin
          FinancialAccount := TXRechnungXMLHelper.SelectNodeText(node3,'.//ram:IBANID');
          FinancialAccountName := TXRechnungXMLHelper.SelectNodeText(node3,'.//ram:AccountName');
        end;
        if TXRechnungXMLHelper.SelectNode(nodes.item[i],'.//ram:PayeeSpecifiedCreditorFinancialInstitution',node3) then
          FinancialInstitutionBranch := TXRechnungXMLHelper.SelectNodeText(node3,'.//ram:BICID');
      end;
      if TXRechnungXMLHelper.SelectNodes(nodeApplicableHeaderTradeAgreement,'.//ram:ApplicableTradeTax',nodes) then
      for i := 0 to nodes.length-1 do
      with _Invoice.TaxAmountSubtotals.AddTaxAmount do
      begin
        TaxAmount := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:CalculatedAmount'));
        TaxExemptionReason := TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:ExemptionReason');
        TaxExemptionReasonCode := TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:ExemptionReasonCode');
        TaxableAmount := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:BasisAmount'));
        TaxCategory := TXRechnungHelper.InvoiceDutyTaxFeeCategoryCodeFromStr(TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:CategoryCode'));
        TaxPercent := TXRechnungHelper.PercentageFromStr(TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:RateApplicablePercent'));
      end;
      if TXRechnungXMLHelper.SelectNode(nodeApplicableHeaderTradeAgreement,'.//ram:BillingSpecifiedPeriod',node2) then
      begin
        if TXRechnungXMLHelper.SelectNode(node2,'.//ram:StartDateTime',node) then
          _Invoice.InvoicePeriodStartDate := TXRechnungHelper.DateFromStrUNCEFACTFormat(TXRechnungXMLHelper.SelectNodeText(node,'.//udt:DateTimeString'));
        if TXRechnungXMLHelper.SelectNode(node2,'.//ram:EndDateTime',node) then
          _Invoice.InvoicePeriodEndDate := TXRechnungHelper.DateFromStrUNCEFACTFormat(TXRechnungXMLHelper.SelectNodeText(node,'.//udt:DateTimeString'));
      end;
      if TXRechnungXMLHelper.SelectNodes(nodeApplicableHeaderTradeAgreement,'.//ram:SpecifiedTradeAllowanceCharge',nodes) then
      for i := 0 to nodes.length-1 do
      with _Invoice.AllowanceCharges.AddAllowanceCharge do
      begin
        if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:ChargeIndicator',node2) then
        if TXRechnungXMLHelper.SelectNode(node2,'.//udt:Indicator',node) then
          ChargeIndicator := StrToBoolDef(node.text,false);
        MultiplierFactorNumeric := TXRechnungHelper.FloatFromStr(TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:CalculationPercent'));
        BaseAmount  := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:BasisAmount'));
        Amount  := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:ActualAmount'));
        if ChargeIndicator then
          ReasonCodeCharge := TXRechnungHelper.InvoiceSpecialServiceDescriptionCodeFromStr(TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:ReasonCode'))
        else
          ReasonCodeAllowance := TXRechnungHelper.InvoiceAllowanceOrChargeIdentCodeFromStr(TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:ReasonCode'));
        Reason := TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:Reason');
        if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:CategoryTradeTax',node2) then
        begin
          TaxCategory := TXRechnungHelper.InvoiceDutyTaxFeeCategoryCodeFromStr(TXRechnungXMLHelper.SelectNodeText(node2,'.//ram:CategoryCode'));
          TaxPercent := TXRechnungHelper.PercentageFromStr(TXRechnungXMLHelper.SelectNodeText(node2,'.//ram:RateApplicablePercent'));
          TaxExemptionReason := TXRechnungXMLHelper.SelectNodeText(node2,'.//ram:ExemptionReason');
          TaxExemptionReasonCode := TXRechnungXMLHelper.SelectNodeText(node2,'.//ram:ExemptionReasonCode');
        end;
      end;

      if TXRechnungXMLHelper.SelectNodes(nodeApplicableHeaderTradeAgreement,'.//ram:SpecifiedTradePaymentTerms',nodes) then
      begin
        if (nodes.length > 0) then
        if TXRechnungXMLHelper.FindNode(nodes[0],'.//ram:DirectDebitMandateID') then
          _Invoice.PaymentMandateID := TXRechnungXMLHelper.SelectNodeText(nodes[0],'.//ram:DirectDebitMandateID');
        _Invoice.PaymentTermsType := iptt_None;
        //XRechnung-Variante?
        if (nodes.length = 1) then
        if (TXRechnungXMLHelper.FindNode(nodes[0],'.//ram:DueDateDateTime') or
            (Pos('#SKONTO#',TXRechnungXMLHelper.SelectNodeText(nodes[0],'.//ram:Description')) > 0) ) then
        begin
          TXRechnungHelper.ReadPaymentTerms(
            _Invoice,TXRechnungXMLHelper.SelectNodeText(nodes[0],'.//ram:Description'));
          if TXRechnungXMLHelper.SelectNode(nodes[0],'.//ram:DueDateDateTime',node3) then
          if TXRechnungXMLHelper.SelectNode(node3,'.//udt:DateTimeString',node) then
            _Invoice.InvoiceDueDate := TXRechnungHelper.DateFromStrUNCEFACTFormat(node.text);
        end;
        //ZUGFeRD-Variante //TODO ZUGFeRD-for-Delphi ebenfalls pruefen
        if _Invoice.PaymentTermsType = iptt_None then
        begin
          //Erst mal Netto finden
          for i := 0 to nodes.length-1 do
          if (not TXRechnungXMLHelper.FindNode(nodes[i],'.//ram:ApplicableTradePaymentDiscountTerms')) then
          begin
            _Invoice.PaymentTermsType := iptt_Net;
            _Invoice.PaymentTermNetNote := TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:Description');
            if TXRechnungXMLHelper.FindNode(nodes[i],'.//ram:DueDateDateTime') then
            begin
              if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:DueDateDateTime',node3) then
              if TXRechnungXMLHelper.SelectNode(node3,'.//udt:DateTimeString',node) then
                _Invoice.InvoiceDueDate := TXRechnungHelper.DateFromStrUNCEFACTFormat(node.text);
            end;
            break;
          end;
          //Restliche Skontoeintraege finden
          for i := 0 to nodes.length-1 do
          if (TXRechnungXMLHelper.FindNode(nodes[i],'.//ram:ApplicableTradePaymentDiscountTerms/ram:CalculationPercent') or
              TXRechnungXMLHelper.FindNode(nodes[i],'.//ram:ApplicableTradePaymentDiscountTerms/ram:ActualDiscountAmount')) then
          begin
            if _Invoice.PaymentTermsType in [iptt_None,iptt_Net] then
              _Invoice.PaymentTermsType := iptt_CashDiscount1
            else
            if _Invoice.PaymentTermsType in [iptt_CashDiscount1] then
              _Invoice.PaymentTermsType := iptt_CashDiscount2
            else
              _Invoice.PaymentTermsType := iptt_CashDiscount3;

            if (_Invoice.PaymentTermsType = iptt_CashDiscount1) then
            begin
              _Invoice.PaymentTermCashDiscount1Days := 0;
              _Invoice.PaymentTermCashDiscount1Percent := 0;
              _Invoice.PaymentTermCashDiscount1Base := 0;
              if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:ApplicableTradePaymentDiscountTerms/ram:BasisPeriodMeasure',node3) then
              begin
                _Invoice.PaymentTermCashDiscount1Days := StrToIntDef(node3.text,0);
                //Sonderfall beim Einlesen von ZUGFeRD, wird intern von TInvoice nicht unterstuetzt
                //Das Basisdatum + Skontotage wird auf das Rechnungsdatum + Skontotage umgerechnet
                if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:ApplicableTradePaymentDiscountTerms/ram:BasisDateTime/udt:DateTimeString',node3) then
                  _Invoice.PaymentTermCashDiscount1Days := DaysBetween(Trunc(_Invoice.InvoiceIssueDate),Trunc(TXRechnungHelper.DateFromStrUNCEFACTFormat(node3.text))+_Invoice.PaymentTermCashDiscount1Days);
              end
              else
              if TXRechnungXMLHelper.FindNode(nodes[i],'.//ram:DueDateDateTime') then
              begin
                if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:DueDateDateTime',node3) then
                if TXRechnungXMLHelper.SelectNode(node3,'.//udt:DateTimeString',node) then
                  _Invoice.PaymentTermCashDiscount1Days := DaysBetween(Trunc(_Invoice.InvoiceIssueDate),Trunc(TXRechnungHelper.DateFromStrUNCEFACTFormat(node.text)));
              end;
              if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:ApplicableTradePaymentDiscountTerms/ram:CalculationPercent',node3) then
                _Invoice.PaymentTermCashDiscount1Percent := TXRechnungHelper.FloatFromStr(node3.text);
              if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:ApplicableTradePaymentDiscountTerms/ram:BasisAmount',node3) then
                _Invoice.PaymentTermCashDiscount1Base := TXRechnungHelper.FloatFromStr(node3.text);
              if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:ApplicableTradePaymentDiscountTerms/ram:ActualDiscountAmount',node3) then
                _Invoice.PaymentTermCashDiscount1ActualAmount:= TXRechnungHelper.FloatFromStr(node3.text);
            end;

            if (_Invoice.PaymentTermsType = iptt_CashDiscount2) then
            begin
              _Invoice.PaymentTermCashDiscount2Days := 0;
              _Invoice.PaymentTermCashDiscount2Percent := 0;
              _Invoice.PaymentTermCashDiscount2Base := 0;
              if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:ApplicableTradePaymentDiscountTerms/ram:BasisPeriodMeasure',node3) then
              begin
                _Invoice.PaymentTermCashDiscount2Days := StrToIntDef(node3.text,0);
                //Sonderfall beim Einlesen von ZUGFeRD, wird intern von TInvoice nicht unterstuetzt
                //Das Basisdatum + Skontotage wird auf das Rechnungsdatum + Skontotage umgerechnet
                if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:ApplicableTradePaymentDiscountTerms/ram:BasisDateTime/udt:DateTimeString',node3) then
                  _Invoice.PaymentTermCashDiscount2Days := DaysBetween(Trunc(_Invoice.InvoiceIssueDate),Trunc(TXRechnungHelper.DateFromStrUNCEFACTFormat(node3.text))+_Invoice.PaymentTermCashDiscount2Days);
              end
              else
              if TXRechnungXMLHelper.FindNode(nodes[i],'.//ram:DueDateDateTime') then
              begin
                if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:DueDateDateTime',node3) then
                if TXRechnungXMLHelper.SelectNode(node3,'.//udt:DateTimeString',node) then
                  _Invoice.PaymentTermCashDiscount2Days := DaysBetween(Trunc(_Invoice.InvoiceIssueDate),Trunc(TXRechnungHelper.DateFromStrUNCEFACTFormat(node.text)));
              end;
              if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:ApplicableTradePaymentDiscountTerms/ram:CalculationPercent',node3) then
                _Invoice.PaymentTermCashDiscount2Percent := TXRechnungHelper.FloatFromStr(node3.text);
              if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:ApplicableTradePaymentDiscountTerms/ram:BasisAmount',node3) then
                _Invoice.PaymentTermCashDiscount2Base := TXRechnungHelper.FloatFromStr(node3.text);
              if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:ApplicableTradePaymentDiscountTerms/ram:ActualDiscountAmount',node3) then
                _Invoice.PaymentTermCashDiscount2ActualAmount:= TXRechnungHelper.FloatFromStr(node3.text);
            end;

            if (_Invoice.PaymentTermsType = iptt_CashDiscount3) then
            begin
              _Invoice.PaymentTermCashDiscount3Days := 0;
              _Invoice.PaymentTermCashDiscount3Percent := 0;
              _Invoice.PaymentTermCashDiscount3Base := 0;
              if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:ApplicableTradePaymentDiscountTerms/ram:BasisPeriodMeasure',node3) then
                _Invoice.PaymentTermCashDiscount3Days := StrToIntDef(node3.text,0)
              else
              if TXRechnungXMLHelper.FindNode(nodes[i],'.//ram:DueDateDateTime') then
              begin
                if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:DueDateDateTime',node3) then
                if TXRechnungXMLHelper.SelectNode(node3,'.//udt:DateTimeString',node) then
                  _Invoice.PaymentTermCashDiscount3Days := DaysBetween(Trunc(_Invoice.InvoiceIssueDate),Trunc(TXRechnungHelper.DateFromStrUNCEFACTFormat(node.text)));
              end;
              if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:ApplicableTradePaymentDiscountTerms/ram:CalculationPercent',node3) then
                _Invoice.PaymentTermCashDiscount3Percent := TXRechnungHelper.FloatFromStr(node3.text);
              if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:ApplicableTradePaymentDiscountTerms/ram:BasisAmount',node3) then
                _Invoice.PaymentTermCashDiscount3Base := TXRechnungHelper.FloatFromStr(node3.text);
              if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:ApplicableTradePaymentDiscountTerms/ram:ActualDiscountAmount',node3) then
                _Invoice.PaymentTermCashDiscount3ActualAmount:= TXRechnungHelper.FloatFromStr(node3.text);
            end;
          end; //for i := 0 to nodes.length-1 do
        end; //Ende ZUGFeRD if _Invoice.PaymentTermsType = iptt_None then
      end;
      if TXRechnungXMLHelper.SelectNode(nodeApplicableHeaderTradeAgreement,'.//ram:SpecifiedTradeSettlementHeaderMonetarySummation',node2) then
      begin
        _Invoice.LineAmount := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(node2,'.//ram:LineTotalAmount'));
        _Invoice.ChargeTotalAmount := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(node2,'.//ram:ChargeTotalAmount'));
        _Invoice.AllowanceTotalAmount := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(node2,'.//ram:AllowanceTotalAmount'));
        _Invoice.TaxExclusiveAmount := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(node2,'.//ram:TaxBasisTotalAmount'));
        if TXRechnungXMLHelper.SelectNode(node2,'.//ram:TaxTotalAmount',node) then
        begin
          _Invoice.TaxCurrencyCode := TXRechnungXMLHelper.SelectAttributeText(node,'currencyID');
          _Invoice.TaxAmountTotal := TXRechnungHelper.AmountFromStr(node.text);
        end;
        _Invoice.PayableRoundingAmount := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(node2,'.//ram:RoundingAmount'));
        _Invoice.TaxInclusiveAmount := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(node2,'.//ram:GrandTotalAmount'));
        _Invoice.PrepaidAmount := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(node2,'.//ram:TotalPrepaidAmount'));
        _Invoice.PayableAmount := TXRechnungHelper.AmountFromStr(TXRechnungXMLHelper.SelectNodeText(node2,'.//ram:DuePayableAmount'));
      end;
      if TXRechnungXMLHelper.SelectNodes(nodeApplicableHeaderTradeAgreement,'.//ram:InvoiceReferencedDocument',nodes) then
      for i := 0 to nodes.length-1 do
      with _Invoice.PrecedingInvoiceReferences.AddPrecedingInvoiceReference do
      begin
        ID := TXRechnungXMLHelper.SelectNodeText(nodes[i],'.//ram:IssuerAssignedID');
        if TXRechnungXMLHelper.SelectNode(nodes[i],'.//ram:FormattedIssueDateTime',node2) then
        if TXRechnungXMLHelper.SelectNode(node2,'.//qdt:DateTimeString',node) then
          IssueDate := TXRechnungHelper.DateFromStrUNCEFACTFormat(node.text);
      end;
      _Invoice.BuyerAccountingReference := TXRechnungXMLHelper.SelectNodeText(nodeApplicableHeaderTradeAgreement,'.//ram:ReceivableSpecifiedTradeAccountingAccount/ram:ID');
    end;
    Result := true;
  except
    on E:Exception do _Error := E.ClassName+' '+E.Message;
  end;
end;

class procedure TXRechnungInvoiceAdapter301.SaveDocumentUBL(_Invoice: TInvoice;
  _Xml: IXMLDocument; _Profile : TInvoiceProfile);
var
  xRoot : IXMLNode;
  i : Integer;
  bBT18Written : Boolean;

  //Die XRechnung-Extension nur deklarieren, wenn die Rechnung tatsaechlich
  //Extension-Inhalte enthaelt (KoSIT XRechnung 3.0, Kapitel Extension):
  //Unterpositionen (cac:SubInvoiceLine), eingebettete XML-Anhaenge (BR-DEX-01),
  //Fremdforderungen (BG-DEX-09, cac:PrepaidPayment) und die Extension-Codes
  //XR01..XR03 als Kennung. Sonst die Standard-XRechnung - viele Empfaenger
  //(z.B. die DATEV E-Rechnungsplattform) lehnen die Extension ab.
  //Bekannte Unschaerfe: XML-Anhaenge, die der Writer weiter unten ueberspringt
  //(iatc_50, iatc_130 ohne ID bzw. nach BT-18), zaehlen hier trotzdem.
  function InternalExtensionEnabled : Boolean;

    function IsExtensionSchemeID(const _SchemeID : String) : Boolean;
    begin
      Result := SameText(_SchemeID,'XR01') or SameText(_SchemeID,'XR02') or SameText(_SchemeID,'XR03');
    end;

  var
    i : Integer;
  begin
    //KoSIT kennt kein Extension-Szenario fuer die UBL-Gutschrift (CreditNote):
    //Gutschriften werden wie bisher nie als Extension deklariert.
    Result := false;
    if _Invoice.InvoiceTypeCode = itc_CreditNote then
      exit;
    Result := true;
    for i := 0 to _Invoice.InvoiceLines.Count-1 do
    if _Invoice.InvoiceLines[i].SubInvoiceLines.Count > 0 then
      exit;
    for i := 0 to _Invoice.Attachments.Count-1 do
    if _Invoice.Attachments[i].ContainsBinaryObject and
       (_Invoice.Attachments[i].AttachmentType = iat_application_xml) then
      exit;
    if _Invoice.PrepaidPayments.Count > 0 then
      exit;
    if (_Invoice.AccountingSupplierParty.ElectronicAddressSellerBuyer <> '') and
       IsExtensionSchemeID(_Invoice.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID) then
      exit;
    if (_Invoice.AccountingCustomerParty.ElectronicAddressSellerBuyer <> '') and
       IsExtensionSchemeID(_Invoice.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID) then
      exit;
    //XR-Codes auch als Kennung von Verkaeufer/Kaeufer (BT-29/BT-46) und Lieferort (BT-71)
    if (_Invoice.AccountingSupplierParty.GlobalIdentifierSellerBuyer <> '') and
       IsExtensionSchemeID(_Invoice.AccountingSupplierParty.GlobalIdentifierSellerBuyerSchemeID) then
      exit;
    if (_Invoice.AccountingCustomerParty.GlobalIdentifierSellerBuyer <> '') and
       IsExtensionSchemeID(_Invoice.AccountingCustomerParty.GlobalIdentifierSellerBuyerSchemeID) then
      exit;
    if (_Invoice.DeliveryInformation.LocationIdentifier <> '') and
       IsExtensionSchemeID(_Invoice.DeliveryInformation.LocationIdentifierSchemeID) then
      exit;
    Result := false;
  end;

  procedure InternalAddInvoiceLine(_Invoiceline : TInvoiceLine; _Node : IXMLNode);
  var
    i : Integer;
  begin
    _Node.AddChild('cbc:ID').Text := _Invoiceline.ID;
    if _Invoiceline.Note <> '' then
      _Node.AddChild('cbc:Note').Text := _Invoiceline.Note;
    with _Node.AddChild('cbc:'+IfThen(_Invoice.InvoiceTypeCode = itc_CreditNote,'CreditedQuantity','InvoicedQuantity')) do
    begin
      Attributes['unitCode'] := TXRechnungHelper.InvoiceUnitCodeToStr(_Invoiceline.UnitCode,_Invoiceline.UnitCodeText);
      Text := TXRechnungHelper.QuantityToStr(_Invoiceline.Quantity);
    end;
    with _Node.AddChild('cbc:LineExtensionAmount') do
    begin
      Attributes['currencyID'] := _Invoice.TaxCurrencyCode;
      Text := TXRechnungHelper.AmountToStr(_Invoiceline.LineAmount);
    end;
    if (_InvoiceLine.BuyerAccountingReference <> '') then
      _Node.AddChild('cbc:AccountingCost').Text := _InvoiceLine.BuyerAccountingReference;
    if ((_Invoiceline.InvoiceLinePeriodStartDate > 100) or
       (_Invoiceline.InvoiceLinePeriodEndDate > 100)) and
       (
         (_Invoiceline.InvoiceLinePeriodStartDate <= 100) or
         (_Invoiceline.InvoiceLinePeriodEndDate <= 100) or
         (_Invoiceline.InvoiceLinePeriodEndDate >= _Invoiceline.InvoiceLinePeriodStartDate)
       ) then
    with _Node.AddChild('cac:InvoicePeriod') do
    begin
      if (_Invoiceline.InvoiceLinePeriodStartDate > 100) then
        AddChild('cbc:StartDate').Text := TXRechnungHelper.DateToStrUBLFormat(_Invoiceline.InvoiceLinePeriodStartDate);
      if (_Invoiceline.InvoiceLinePeriodEndDate > 100) then
        AddChild('cbc:EndDate').Text := TXRechnungHelper.DateToStrUBLFormat(_Invoiceline.InvoiceLinePeriodEndDate);
    end;
    if (_InvoiceLine.OrderLineReference <> '') then
      _Node.AddChild('cac:OrderLineReference').AddChild('cbc:LineID').Text := _InvoiceLine.OrderLineReference;
    if (_InvoiceLine.ObjectIdentifier <> '') then //BT-128
    with _Node.AddChild('cac:DocumentReference') do
    begin
      with AddChild('cbc:ID') do
      begin
        if (_InvoiceLine.ObjectIdentifierSchemeID <> '') then
          Attributes['schemeID'] := _InvoiceLine.ObjectIdentifierSchemeID;
        Text := _InvoiceLine.ObjectIdentifier;
      end;
      AddChild('cbc:DocumentTypeCode').Text := '130';
    end;
    for i := 0 to _Invoiceline.AllowanceCharges.Count-1 do
    with _Node.AddChild('cac:AllowanceCharge') do
    begin
      AddChild('cbc:ChargeIndicator').Text := LowerCase(BoolToStr(_Invoiceline.AllowanceCharges[i].ChargeIndicator,true));
      //Ohne Grundcode bleibt das Element weg - ein leeres Element wird beanstandet
      if _Invoiceline.AllowanceCharges[i].ChargeIndicator then
      begin
        if _Invoiceline.AllowanceCharges[i].ReasonCodeCharge <> issdc_None then
          AddChild('cbc:AllowanceChargeReasonCode').Text := TXRechnungHelper.InvoiceSpecialServiceDescriptionCodeToStr(_Invoiceline.AllowanceCharges[i].ReasonCodeCharge);
      end else
      if _Invoiceline.AllowanceCharges[i].ReasonCodeAllowance <> iacic_None then
        AddChild('cbc:AllowanceChargeReasonCode').Text := TXRechnungHelper.InvoiceAllowanceOrChargeIdentCodeToStr(_Invoiceline.AllowanceCharges[i].ReasonCodeAllowance);
      if not (_Invoiceline.AllowanceCharges[i].Reason = '') then
        AddChild('cbc:AllowanceChargeReason').Text := _Invoiceline.AllowanceCharges[i].Reason;
      if _Invoiceline.AllowanceCharges[i].MultiplierFactorNumeric <> 0 then
        AddChild('cbc:MultiplierFactorNumeric').Text := TXRechnungHelper.FloatToStr(_Invoiceline.AllowanceCharges[i].MultiplierFactorNumeric);
      with AddChild('cbc:Amount') do
      begin
        Attributes['currencyID'] := _Invoice.TaxCurrencyCode;
        Text := TXRechnungHelper.AmountToStr(_Invoiceline.AllowanceCharges[i].Amount);
      end;
      if _Invoiceline.AllowanceCharges[i].MultiplierFactorNumeric <> 0 then
      with AddChild('cbc:BaseAmount') do
      begin
        Attributes['currencyID'] := _Invoice.TaxCurrencyCode;
        Text := TXRechnungHelper.AmountToStr(_Invoiceline.AllowanceCharges[i].BaseAmount);
      end;
    end;
    with _Node.AddChild('cac:Item') do
    begin
      if not (_Invoiceline.Description = '') then
        AddChild('cbc:Description').Text := _Invoiceline.Description;
      AddChild('cbc:Name').Text := _Invoiceline.Name;
      if (_Invoiceline.BuyersItemIdentification <> '') then
        AddChild('cac:BuyersItemIdentification').AddChild('cbc:ID').Text := _Invoiceline.BuyersItemIdentification;
      if (_Invoiceline.SellersItemIdentification <> '') then
        AddChild('cac:SellersItemIdentification').AddChild('cbc:ID').Text := _Invoiceline.SellersItemIdentification;
      if _Invoiceline.GlobalID_EAN_GTIN <> '' then
      with AddChild('cac:StandardItemIdentification').AddChild('cbc:ID') do
      begin
        Attributes['schemeID'] := '0160';
        Text := _Invoiceline.GlobalID_EAN_GTIN;
      end;
      if _Invoiceline.OriginTradeCountry <> '' then
        AddChild('cac:OriginCountry').AddChild('cbc:IdentificationCode').Text := _Invoiceline.OriginTradeCountry;
      for i := 0 to _Invoiceline.ItemClassifications.Count-1 do
      if (_Invoiceline.ItemClassifications[i].ClassCode <> '') and
         (_Invoiceline.ItemClassifications[i].ListID <> '') then //BR-65 listID ist Pflicht
      with AddChild('cac:CommodityClassification').AddChild('cbc:ItemClassificationCode') do
      begin
        Attributes['listID'] := _Invoiceline.ItemClassifications[i].ListID;
        if _Invoiceline.ItemClassifications[i].ListVersionID <> '' then
          Attributes['listVersionID'] := _Invoiceline.ItemClassifications[i].ListVersionID;
        Text := _Invoiceline.ItemClassifications[i].ClassCode;
      end;
      with AddChild('cac:ClassifiedTaxCategory') do
      begin
        AddChild('cbc:ID').Text := TXRechnungHelper.InvoiceDutyTaxFeeCategoryCodeToStr(_Invoiceline.TaxCategory);
        if (_Invoiceline.TaxCategory <> idtfcc_O_ServicesOutsideScopeOfTax) then //BR-O-05
          AddChild('cbc:Percent').Text := TXRechnungHelper.PercentageToStr(_Invoiceline.TaxPercent);
        AddChild('cac:TaxScheme').AddChild('cbc:ID').Text := 'VAT';
      end;
      for i := 0 to _Invoiceline.ItemAttributes.Count-1 do
      with AddChild('cac:AdditionalItemProperty') do
      begin
        AddChild('cbc:Name').Text := _Invoiceline.ItemAttributes[i].Name;
        AddChild('cbc:Value').Text := _Invoiceline.ItemAttributes[i].Value;
      end;
    end;
    with _Node.AddChild('cac:Price') do
    begin
      with AddChild('cbc:PriceAmount') do
      begin
        Attributes['currencyID'] := _Invoice.TaxCurrencyCode;
        Text := TXRechnungHelper.UnitPriceAmountToStr(_Invoiceline.NetPriceAmount);
      end;
      if (_Invoiceline.BaseQuantity <> 0) and ((_Invoiceline.BaseQuantityUnitCode <> iuc_None) or (_Invoiceline.BaseQuantityUnitCodeText <> '')) then
      with AddChild('cbc:BaseQuantity') do
      begin
        Attributes['unitCode'] := TXRechnungHelper.InvoiceUnitCodeToStr(_Invoiceline.BaseQuantityUnitCode,_Invoiceline.BaseQuantityUnitCodeText);
        Text := TXRechnungHelper.BaseQuantityToStr(_Invoiceline.BaseQuantity);
      end;
      if (_Invoiceline.GrossPriceAmount <> 0) then
      with AddChild('cac:AllowanceCharge') do
      begin
        AddChild('cbc:ChargeIndicator').Text := 'false'; //false ist Pflicht, keine Zulage
        with AddChild('cbc:Amount') do
        begin
          Attributes['currencyID'] := _Invoice.TaxCurrencyCode;
          Text := TXRechnungHelper.UnitPriceAmountToStr(_Invoiceline.DiscountOnTheGrossPrice);
        end;
        with AddChild('cbc:BaseAmount') do
        begin
          Attributes['currencyID'] := _Invoice.TaxCurrencyCode;
          Text := TXRechnungHelper.UnitPriceAmountToStr(_Invoiceline.GrossPriceAmount);
        end;
      end;
    end;
    if (_Invoice.InvoiceTypeCode <> itc_CreditNote) then
    for i := 0 to _Invoiceline.SubInvoiceLines.Count-1 do
      InternalAddInvoiceLine(_Invoiceline.SubInvoiceLines[i],_Node.AddChild('cac:SubInvoiceLine'));
  end;

begin
  CoInitialize(nil);
  _Xml.Options := [doNodeAutoCreate, doNodeAutoIndent, doAttrNull];
  //Delphi 6: erst aktivieren, dann den Prolog setzen. XML.Clear im Aufrufer
  //deaktiviert das Dokument, SetPrologValue greift sonst auf ein nil-DOM zu (AV).
  _Xml.Active := True;
  _Xml.Version := '1.0';
  _Xml.StandAlone := '';
  _Xml.Encoding := 'UTF-8';

  if _Invoice.InvoiceTypeCode = itc_CreditNote then
  begin
    xRoot := _Xml.AddChild('ubl:CreditNote');
    xRoot.DeclareNamespace('ubl','urn:oasis:names:specification:ubl:schema:xsd:CreditNote-2');
  end else
  begin
    xRoot := _Xml.AddChild('ubl:Invoice');
    xRoot.DeclareNamespace('ubl','urn:oasis:names:specification:ubl:schema:xsd:Invoice-2');
  end;
  xRoot.DeclareNamespace('cac','urn:oasis:names:specification:ubl:schema:xsd:CommonAggregateComponents-2');
  xRoot.DeclareNamespace('cbc','urn:oasis:names:specification:ubl:schema:xsd:CommonBasicComponents-2');

  if _Profile = ipXRechnung then
  begin
    xRoot.AddChild('cbc:CustomizationID').Text := 'urn:cen.eu:en16931:2017#compliant#urn:xeinkauf.de:kosit:xrechnung_3.0'+
             IfThen(InternalExtensionEnabled,'#conformant#urn:xeinkauf.de:kosit:extension:xrechnung_3.0','');
  end else
  begin
    xRoot.AddChild('cbc:CustomizationID').Text := 'urn:cen.eu:en16931:2017#compliant#urn:fdc:peppol.eu:2017:poacc:billing:3.0';
  end;
  xRoot.AddChild('cbc:ProfileID').Text := _Invoice.ProfileID;

  xRoot.AddChild('cbc:ID').Text := _Invoice.InvoiceNumber;
  xRoot.AddChild('cbc:IssueDate').Text := TXRechnungHelper.DateToStrUBLFormat(_Invoice.InvoiceIssueDate);

  if _Invoice.InvoiceTypeCode <> itc_CreditNote then
    if _Invoice.InvoiceDueDate > 100 then
      xRoot.AddChild('cbc:DueDate').Text := TXRechnungHelper.DateToStrUBLFormat(_Invoice.InvoiceDueDate);

  if _Invoice.InvoiceTypeCode = itc_CreditNote then
    xRoot.AddChild('cbc:CreditNoteTypeCode').Text := TXRechnungHelper.InvoiceTypeCodeToStr(_Invoice.InvoiceTypeCode)
  else
    xRoot.AddChild('cbc:InvoiceTypeCode').Text := TXRechnungHelper.InvoiceTypeCodeToStr(_Invoice.InvoiceTypeCode);

  for i := 0 to _Invoice.Notes.Count-1 do
    xRoot.AddChild('cbc:Note').Text := IfThen(_Invoice.Notes[i].SubjectCode<>insc_None,
         '#'+TXRechnungHelper.InvoiceNoteSubjectCodeToStr(_Invoice.Notes[i].SubjectCode)+'#','')+
         _Invoice.Notes[i].Content;
  xRoot.AddChild('cbc:DocumentCurrencyCode').Text := _Invoice.InvoiceCurrencyCode;
  //xRoot.AddChild('cbc:TaxCurrencyCode').Text := _Invoice.TaxCurrencyCode; //Nicht in XRechnung 3
  if _Invoice.BuyerAccountingReference <> '' then
    xRoot.AddChild('cbc:AccountingCost').Text := _Invoice.BuyerAccountingReference;
  xRoot.AddChild('cbc:BuyerReference').Text := _Invoice.BuyerReference;
  if ((_Invoice.InvoicePeriodStartDate > 100) or
     (_Invoice.InvoicePeriodEndDate > 100)) and
     (
       (_Invoice.InvoicePeriodStartDate <= 100) or
       (_Invoice.InvoicePeriodEndDate <= 100) or
       (_Invoice.InvoicePeriodEndDate >= _Invoice.InvoicePeriodStartDate)
     ) then
  with xRoot.AddChild('cac:InvoicePeriod') do
  begin
    if (_Invoice.InvoicePeriodStartDate > 100) then
      AddChild('cbc:StartDate').Text := TXRechnungHelper.DateToStrUBLFormat(_Invoice.InvoicePeriodStartDate);
    if (_Invoice.InvoicePeriodEndDate > 100) then
      AddChild('cbc:EndDate').Text := TXRechnungHelper.DateToStrUBLFormat(_Invoice.InvoicePeriodEndDate);
  end;
  if (_Invoice.PurchaseOrderReference <> '') or
     (_Invoice.SellerOrderReference <> '') then
  with xRoot.AddChild('cac:OrderReference') do
  begin
    if _Invoice.PurchaseOrderReference = '' then
      AddChild('cbc:ID').Text := 'NA'
    else
      AddChild('cbc:ID').Text := _Invoice.PurchaseOrderReference;
    if _Invoice.SellerOrderReference <> '' then
      AddChild('cbc:SalesOrderID').Text := _Invoice.SellerOrderReference;
  end;
  for i := 0 to _Invoice.PrecedingInvoiceReferences.Count-1 do
  with xRoot.AddChild('cac:BillingReference').AddChild('cac:InvoiceDocumentReference') do
  begin
    AddChild('cbc:ID').Text := _Invoice.PrecedingInvoiceReferences[i].ID;
    if _Invoice.PrecedingInvoiceReferences[i].IssueDate > 0 then
      AddChild('cbc:IssueDate').Text := TXRechnungHelper.DateToStrUBLFormat(_Invoice.PrecedingInvoiceReferences[i].IssueDate);
  end;
  if _Invoice.DeliveryReceiptNumber <> '' then
    xRoot.AddChild('cac:DespatchDocumentReference').AddChild('cbc:ID').Text := _Invoice.DeliveryReceiptNumber;
  if _Invoice.ReceiptDocumentReference <> '' then
    xRoot.AddChild('cac:ReceiptDocumentReference').AddChild('cbc:ID').Text := _Invoice.ReceiptDocumentReference;

  //BT-17 steht in der Rechnung vor cac:ContractDocumentReference,
  //in der Gutschrift dagegen erst hinter cac:AdditionalDocumentReference (siehe UBL-CreditNote-2.1.xsd)
  if (_Invoice.InvoiceTypeCode <> itc_CreditNote) then
  for i := 0 to _Invoice.Attachments.Count -1 do
  if (_Invoice.Attachments[i].TypeCode = iatc_50) then //BT-17
  if (_Invoice.Attachments[i].ID <> '') then
  begin
    xRoot.AddChild('cac:OriginatorDocumentReference').AddChild('cbc:ID').Text := _Invoice.Attachments[i].ID;
    break; //BT-17 ist nur einmal zulaessig, weitere Attachments mit iatc_50 werden verworfen
  end;

  if _Invoice.ContractDocumentReference <> '' then
    xRoot.AddChild('cac:ContractDocumentReference').AddChild('cbc:ID').Text := _Invoice.ContractDocumentReference;

  if (_Invoice.ProjectReference <> '') and (_Invoice.InvoiceTypeCode = itc_CreditNote) then
  with xRoot.AddChild('cac:AdditionalDocumentReference') do
  begin
    AddChild('cbc:ID').Text := _Invoice.ProjectReference;
    AddChild('cbc:DocumentTypeCode').Text := TXRechnungHelper.InvoiceAttachmentTypeCodeToStr(iatc_50);
  end;

  bBT18Written := false;
  for i := 0 to _Invoice.Attachments.Count -1 do
  if (_Invoice.Attachments[i].TypeCode <> iatc_50) then //BT-17 extra
  begin
    //BT-18 ist nur einmal zulaessig (UBL-SR-04), weitere Attachments mit iatc_130 werden verworfen
    if (_Invoice.Attachments[i].TypeCode = iatc_130) then
    begin
      if bBT18Written or (_Invoice.Attachments[i].ID = '') then
        Continue;
      bBT18Written := true;
    end;
    with xRoot.AddChild('cac:AdditionalDocumentReference') do
    begin
      with AddChild('cbc:ID') do
      begin
        //BT-18-1
        if (_Invoice.Attachments[i].TypeCode = iatc_130) and (_Invoice.Attachments[i].SchemeID <> '') then
          Attributes['schemeID'] := _Invoice.Attachments[i].SchemeID;
        Text := _Invoice.Attachments[i].ID;
      end;
      if (_Invoice.Attachments[i].TypeCode in [iatc_130{,iatc_916}]) then //916 gibt derzeit Fehler bei UBL, ggf. spaeter wieder aktivieren
        AddChild('cbc:DocumentTypeCode').Text := TXRechnungHelper.InvoiceAttachmentTypeCodeToStr(_Invoice.Attachments[i].TypeCode);
      if _Invoice.Attachments[i].DocumentDescription <> '' then
        AddChild('cbc:DocumentDescription').Text := _Invoice.Attachments[i].DocumentDescription;
      if (_Invoice.Attachments[i].ContainsBinaryObject) or
         (_Invoice.Attachments[i].ExternalReference <> '') then
      with AddChild('cac:Attachment') do
      begin
        if _Invoice.Attachments[i].ContainsBinaryObject then
        with AddChild('cbc:EmbeddedDocumentBinaryObject') do
        begin
          Attributes['mimeCode'] := TXRechnungHelper.InvoiceAttachmentTypeToStr(_Invoice.Attachments[i].AttachmentType);
          Attributes['filename'] := _Invoice.Attachments[i].Filename;
          Text := _Invoice.Attachments[i].GetDataAsBase64;
        end;
        if _Invoice.Attachments[i].ExternalReference <> '' then
          AddChild('cac:ExternalReference').AddChild('cbc:URI').Text := _Invoice.Attachments[i].ExternalReference;
      end;
    end;
  end;

  if (_Invoice.InvoiceTypeCode = itc_CreditNote) then
  for i := 0 to _Invoice.Attachments.Count -1 do
  if (_Invoice.Attachments[i].TypeCode = iatc_50) then //BT-17
  if (_Invoice.Attachments[i].ID <> '') then
  begin
    xRoot.AddChild('cac:OriginatorDocumentReference').AddChild('cbc:ID').Text := _Invoice.Attachments[i].ID;
    break; //BT-17 ist nur einmal zulaessig, weitere Attachments mit iatc_50 werden verworfen
  end;

  //BT-11 : die Gutschrift kennt kein cac:ProjectReference, dort oben als cac:AdditionalDocumentReference ausgegeben
  if (_Invoice.ProjectReference <> '') and (_Invoice.InvoiceTypeCode <> itc_CreditNote) then
    xRoot.AddChild('cac:ProjectReference').AddChild('cbc:ID').Text := _Invoice.ProjectReference;

  with xRoot.AddChild('cac:AccountingSupplierParty').AddChild('cac:Party') do
  begin
    if _Invoice.AccountingSupplierParty.ElectronicAddressSellerBuyer <> '' then
    with AddChild('cbc:EndpointID') do
    begin
      //unter Peppol kein 'EM'-Default, dort ist eine Kennung aus der EAS-Codeliste Pflicht
      if (_Profile <> ipPeppol) or (_Invoice.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID <> '') then
      Attributes['schemeID'] := ifthen(_Invoice.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID='','EM',_Invoice.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID);
      Text := _Invoice.AccountingSupplierParty.ElectronicAddressSellerBuyer;
    end;
    //BT-29 ist semantisch zwar 0..n, das UBL-Syntaxbinding sieht unter BG-4-0 aber nur eine
    //cac:PartyIdentification vor (VD-Valitool-23) - die GlobalID (z.B. GLN) hat daher Vorrang
    //vor der Verkaeuferkennung, die Kennung selbst wird ohne schemeID ausgegeben, sie ist keine GLN.
    //Die Glaeubiger-ID (BT-90) wird zusaetzlich geschrieben, sie hat in UBL keine andere Abbildung.
    //KoSIT prueft sie ueber schemeID SEPA getrennt, valitool.org zaehlt sie dagegen mit und
    //meldet in dieser Kombination VD-Valitool-23 - das ist so hingenommen.
    if _Invoice.AccountingSupplierParty.GlobalIdentifierSellerBuyer <> '' then
    with AddChild('cac:PartyIdentification').AddChild('cbc:ID') do
    begin
      Attributes['schemeID'] := ifthen(_Invoice.AccountingSupplierParty.GlobalIdentifierSellerBuyerSchemeID='','0088',_Invoice.AccountingSupplierParty.GlobalIdentifierSellerBuyerSchemeID);
      Text := _Invoice.AccountingSupplierParty.GlobalIdentifierSellerBuyer;
    end
    else
    if _Invoice.AccountingSupplierParty.IdentifierSellerBuyer <> '' then
      AddChild('cac:PartyIdentification').AddChild('cbc:ID').Text := _Invoice.AccountingSupplierParty.IdentifierSellerBuyer;
    if _Invoice.AccountingSupplierParty.BankAssignedCreditorIdentifier <> '' then
    with AddChild('cac:PartyIdentification').AddChild('cbc:ID') do
    begin
      Attributes['schemeID'] := 'SEPA';
      Text := _Invoice.AccountingSupplierParty.BankAssignedCreditorIdentifier;
    end;
    if _Invoice.AccountingSupplierParty.Name <> '' then
    with AddChild('cac:PartyName') do
    begin
      AddChild('cbc:Name').Text := _Invoice.AccountingSupplierParty.Name;
    end;
    with AddChild('cac:PostalAddress') do
    begin
      if _Invoice.AccountingSupplierParty.Address.StreetName <> '' then
        AddChild('cbc:StreetName').Text := _Invoice.AccountingSupplierParty.Address.StreetName;
      if _Invoice.AccountingSupplierParty.Address.AdditionalStreetName <> '' then
        AddChild('cbc:AdditionalStreetName').Text := _Invoice.AccountingSupplierParty.Address.AdditionalStreetName;
      AddChild('cbc:CityName').Text := _Invoice.AccountingSupplierParty.Address.City;
      AddChild('cbc:PostalZone').Text := _Invoice.AccountingSupplierParty.Address.PostalZone;
      if _Invoice.AccountingSupplierParty.Address.CountrySubentity <> '' then
        AddChild('cbc:CountrySubentity').Text := _Invoice.AccountingSupplierParty.Address.CountrySubentity;
      if _Invoice.AccountingSupplierParty.Address.AddressLine <> '' then
        AddChild('cac:AddressLine').AddChild('cbc:Line').Text := _Invoice.AccountingSupplierParty.Address.AddressLine;
      AddChild('cac:Country').AddChild('cbc:IdentificationCode').Text := _Invoice.AccountingSupplierParty.Address.CountryCode;
    end;
    if _Invoice.AccountingSupplierParty.VATCompanyID <> '' then
    with AddChild('cac:PartyTaxScheme') do
    begin
      AddChild('cbc:CompanyID').Text := _Invoice.AccountingSupplierParty.VATCompanyID;
      AddChild('cac:TaxScheme').AddChild('cbc:ID').Text := 'VAT';
    end;
    if _Invoice.AccountingSupplierParty.VATCompanyNumber <> '' then
    with AddChild('cac:PartyTaxScheme') do
    begin
      AddChild('cbc:CompanyID').Text := _Invoice.AccountingSupplierParty.VATCompanyNumber;
      AddChild('cac:TaxScheme').AddChild('cbc:ID').Text := 'FC';
    end;
    with AddChild('cac:PartyLegalEntity') do
    begin
      AddChild('cbc:RegistrationName').Text := _Invoice.AccountingSupplierParty.RegistrationName;
      if _Invoice.AccountingSupplierParty.CompanyID <> '' then
        AddChild('cbc:CompanyID').Text := _Invoice.AccountingSupplierParty.CompanyID;
      if not (_Invoice.AccountingSupplierParty.AdditionalLegalInformationSeller = '') then
        AddChild('cbc:CompanyLegalForm').Text := _Invoice.AccountingSupplierParty.AdditionalLegalInformationSeller;
    end;
    //XRechnung: Name, Telefon und E-Mail sind Pflicht (BR-DE-5/6/7) und werden immer geschrieben.
    //Sonst (Peppol) nur belegte Felder schreiben, keine leeren Elemente.
    if (_Profile = ipXRechnung) or
       (_Invoice.AccountingSupplierParty.ContactName <> '') or
       (_Invoice.AccountingSupplierParty.ContactTelephone <> '') or
       (_Invoice.AccountingSupplierParty.ContactElectronicMail <> '') then
    with AddChild('cac:Contact') do
    begin
      if (_Profile = ipXRechnung) or (_Invoice.AccountingSupplierParty.ContactName <> '') then
        AddChild('cbc:Name').Text := _Invoice.AccountingSupplierParty.ContactName;
      if (_Profile = ipXRechnung) or (_Invoice.AccountingSupplierParty.ContactTelephone <> '') then
        AddChild('cbc:Telephone').Text := _Invoice.AccountingSupplierParty.ContactTelephone;
      if (_Profile = ipXRechnung) or (_Invoice.AccountingSupplierParty.ContactElectronicMail <> '') then
        AddChild('cbc:ElectronicMail').Text := _Invoice.AccountingSupplierParty.ContactElectronicMail;
    end;
  end;

  with xRoot.AddChild('cac:AccountingCustomerParty').AddChild('cac:Party') do
  begin
    if _Invoice.AccountingCustomerParty.ElectronicAddressSellerBuyer <> '' then
    with AddChild('cbc:EndpointID') do
    begin
      //unter Peppol kein 'EM'-Default, dort ist eine Kennung aus der EAS-Codeliste Pflicht
      if (_Profile <> ipPeppol) or (_Invoice.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID <> '') then
      Attributes['schemeID'] := ifthen(_Invoice.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID='','EM',_Invoice.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID);
      Text := _Invoice.AccountingCustomerParty.ElectronicAddressSellerBuyer;
    end;
    //BT-46 ist in UBL max. einmal erlaubt (UBL-SR-16) - GlobalID (z.B. GLN) hat Vorrang
    //vor der Kaeuferkennung; Kennung ohne GlobalID ohne schemeID (die Kennung ist keine GLN)
    if _Invoice.AccountingCustomerParty.GlobalIdentifierSellerBuyer <> '' then
    with AddChild('cac:PartyIdentification').AddChild('cbc:ID') do
    begin
      Attributes['schemeID'] := ifthen(_Invoice.AccountingCustomerParty.GlobalIdentifierSellerBuyerSchemeID='','0088',_Invoice.AccountingCustomerParty.GlobalIdentifierSellerBuyerSchemeID);
      Text := _Invoice.AccountingCustomerParty.GlobalIdentifierSellerBuyer;
    end
    else
    if _Invoice.AccountingCustomerParty.IdentifierSellerBuyer <> '' then
      AddChild('cac:PartyIdentification').AddChild('cbc:ID').Text := _Invoice.AccountingCustomerParty.IdentifierSellerBuyer;
    if _Invoice.AccountingCustomerParty.Name <> '' then
    with AddChild('cac:PartyName') do
    begin
      AddChild('cbc:Name').Text := _Invoice.AccountingCustomerParty.Name;
    end;
    with AddChild('cac:PostalAddress') do
    begin
      if _Invoice.AccountingCustomerParty.Address.StreetName <> '' then
        AddChild('cbc:StreetName').Text := _Invoice.AccountingCustomerParty.Address.StreetName;
      if _Invoice.AccountingCustomerParty.Address.AdditionalStreetName <> '' then
        AddChild('cbc:AdditionalStreetName').Text := _Invoice.AccountingCustomerParty.Address.AdditionalStreetName;
      AddChild('cbc:CityName').Text := _Invoice.AccountingCustomerParty.Address.City;
      AddChild('cbc:PostalZone').Text := _Invoice.AccountingCustomerParty.Address.PostalZone;
      if _Invoice.AccountingCustomerParty.Address.CountrySubentity <> '' then
        AddChild('cbc:CountrySubentity').Text := _Invoice.AccountingCustomerParty.Address.CountrySubentity;
      if _Invoice.AccountingCustomerParty.Address.AddressLine <> '' then
        AddChild('cac:AddressLine').AddChild('cbc:Line').Text := _Invoice.AccountingCustomerParty.Address.AddressLine;
      AddChild('cac:Country').AddChild('cbc:IdentificationCode').Text := _Invoice.AccountingCustomerParty.Address.CountryCode;
    end;
    //bei AccountingCustomerParty nur eine VAT von beiden
    //Internationale UStId wird bevorzugt
    if _Invoice.AccountingCustomerParty.VATCompanyID <> '' then
    with AddChild('cac:PartyTaxScheme') do
    begin
      AddChild('cbc:CompanyID').Text := _Invoice.AccountingCustomerParty.VATCompanyID;
      AddChild('cac:TaxScheme').AddChild('cbc:ID').Text := 'VAT';
    end
    else
    if _Invoice.AccountingCustomerParty.VATCompanyNumber <> '' then
    with AddChild('cac:PartyTaxScheme') do
    begin
      AddChild('cbc:CompanyID').Text := _Invoice.AccountingCustomerParty.VATCompanyNumber;
      AddChild('cac:TaxScheme').AddChild('cbc:ID').Text := 'FC';
    end;
    with AddChild('cac:PartyLegalEntity') do
    begin
      AddChild('cbc:RegistrationName').Text := _Invoice.AccountingCustomerParty.RegistrationName;
      if _Invoice.AccountingCustomerParty.CompanyID <> '' then
        AddChild('cbc:CompanyID').Text := _Invoice.AccountingCustomerParty.CompanyID;
    end;
    if (_Invoice.AccountingCustomerParty.ContactName <> '') or
       (_Invoice.AccountingCustomerParty.ContactTelephone <> '') or
       (_Invoice.AccountingCustomerParty.ContactElectronicMail <> '') then
    with AddChild('cac:Contact') do
    begin
      if (_Invoice.AccountingCustomerParty.ContactName <> '') then
        AddChild('cbc:Name').Text := _Invoice.AccountingCustomerParty.ContactName;
      if (_Invoice.AccountingCustomerParty.ContactTelephone <> '') then
        AddChild('cbc:Telephone').Text := _Invoice.AccountingCustomerParty.ContactTelephone;
      if (_Invoice.AccountingCustomerParty.ContactElectronicMail <> '') then
        AddChild('cbc:ElectronicMail').Text := _Invoice.AccountingCustomerParty.ContactElectronicMail;
    end;
  end;

  if not _Invoice.PayeeParty.IsEmpty then
  with xRoot.AddChild('cac:PayeeParty') do //BG-10
  begin
    if _Invoice.PayeeParty.Identifier <> '' then
    with AddChild('cac:PartyIdentification').AddChild('cbc:ID') do
    begin
      if _Invoice.PayeeParty.IdentifierSchemeID <> '' then
        Attributes['schemeID'] := _Invoice.PayeeParty.IdentifierSchemeID;
      Text := _Invoice.PayeeParty.Identifier;
    end;
    if _Invoice.PayeeParty.Name <> '' then
      AddChild('cac:PartyName').AddChild('cbc:Name').Text := _Invoice.PayeeParty.Name;
    if _Invoice.PayeeParty.CompanyID <> '' then
    with AddChild('cac:PartyLegalEntity').AddChild('cbc:CompanyID') do
    begin
      if _Invoice.PayeeParty.CompanyIDSchemeID <> '' then
        Attributes['schemeID'] := _Invoice.PayeeParty.CompanyIDSchemeID;
      Text := _Invoice.PayeeParty.CompanyID;
    end;
  end;

  if (_Invoice.DeliveryInformation.ActualDeliveryDate > 0) or
     (_Invoice.DeliveryInformation.LocationIdentifier <> '') or
     (_Invoice.DeliveryInformation.Name <> '') or
     (_Invoice.DeliveryInformation.Address.StreetName <> '') or
     (_Invoice.DeliveryInformation.Address.AdditionalStreetName <> '') or
     (_Invoice.DeliveryInformation.Address.AddressLine <> '') or
     (_Invoice.DeliveryInformation.Address.City <> '') or
     (_Invoice.DeliveryInformation.Address.PostalZone <> '') or
     (_Invoice.DeliveryInformation.Address.CountrySubentity <> '') or
     (_Invoice.DeliveryInformation.Address.CountryCode <> '') then
  with xRoot.AddChild('cac:Delivery') do
  begin
    if (_Invoice.DeliveryInformation.ActualDeliveryDate > 0) then
      AddChild('cbc:ActualDeliveryDate').Text := TXRechnungHelper.DateToStrUBLFormat(_Invoice.DeliveryInformation.ActualDeliveryDate);
    if (_Invoice.DeliveryInformation.LocationIdentifier <> '') or
       (_Invoice.DeliveryInformation.Address.StreetName <> '') or
       (_Invoice.DeliveryInformation.Address.AdditionalStreetName <> '') or
       (_Invoice.DeliveryInformation.Address.AddressLine <> '') or
       (_Invoice.DeliveryInformation.Address.City <> '') or
       (_Invoice.DeliveryInformation.Address.PostalZone <> '') or
       (_Invoice.DeliveryInformation.Address.CountrySubentity <> '') or
       (_Invoice.DeliveryInformation.Address.CountryCode <> '') then
    with AddChild('cac:DeliveryLocation') do
    begin
      if (_Invoice.DeliveryInformation.LocationIdentifier <> '') then
      with AddChild('cbc:ID') do
      begin
        //BT-71-1 ist optional: leeres Schema = ohne schemeID
        if _Invoice.DeliveryInformation.LocationIdentifierSchemeID <> '' then
          Attributes['schemeID'] := _Invoice.DeliveryInformation.LocationIdentifierSchemeID;
        Text := _Invoice.DeliveryInformation.LocationIdentifier;
      end;
      if (_Invoice.DeliveryInformation.Address.StreetName <> '') or
         (_Invoice.DeliveryInformation.Address.AdditionalStreetName <> '') or
         (_Invoice.DeliveryInformation.Address.AddressLine <> '') or
         (_Invoice.DeliveryInformation.Address.City <> '') or
         (_Invoice.DeliveryInformation.Address.PostalZone <> '') or
         (_Invoice.DeliveryInformation.Address.CountrySubentity <> '') or
         (_Invoice.DeliveryInformation.Address.CountryCode <> '') then
      with AddChild('cac:Address') do
      begin
        if _Invoice.DeliveryInformation.Address.StreetName <> '' then
          AddChild('cbc:StreetName').Text := _Invoice.DeliveryInformation.Address.StreetName;
        if _Invoice.DeliveryInformation.Address.AdditionalStreetName <> '' then
          AddChild('cbc:AdditionalStreetName').Text := _Invoice.DeliveryInformation.Address.AdditionalStreetName;
        if _Invoice.DeliveryInformation.Address.City <> '' then
          AddChild('cbc:CityName').Text := _Invoice.DeliveryInformation.Address.City;
        if _Invoice.DeliveryInformation.Address.PostalZone <> '' then
          AddChild('cbc:PostalZone').Text := _Invoice.DeliveryInformation.Address.PostalZone;
        if _Invoice.DeliveryInformation.Address.CountrySubentity <> '' then
          AddChild('cbc:CountrySubentity').Text := _Invoice.DeliveryInformation.Address.CountrySubentity;
        if _Invoice.DeliveryInformation.Address.AddressLine <> '' then
          AddChild('cac:AddressLine').AddChild('cbc:Line').Text := _Invoice.DeliveryInformation.Address.AddressLine;
        if _Invoice.DeliveryInformation.Address.CountryCode <> '' then
          AddChild('cac:Country').AddChild('cbc:IdentificationCode').Text := _Invoice.DeliveryInformation.Address.CountryCode;
      end;
    end;
    if (_Invoice.DeliveryInformation.Name <> '') then
      AddChild('cac:DeliveryParty').AddChild('cac:PartyName').AddChild('cbc:Name').Text := _Invoice.DeliveryInformation.Name;
  end;

  for i := 0 to _Invoice.PaymentTypes.Count-1 do
  if _Invoice.PaymentTypes[i].PaymentMeansCode <> ipmc_NotImplemented then
  with xRoot.AddChild('cac:PaymentMeans') do
  begin
    with AddChild('cbc:PaymentMeansCode') do
    begin
      Text := TXRechnungHelper.InvoicePaymentMeansCodeToStr(_Invoice.PaymentTypes[i].PaymentMeansCode);
      if _Invoice.PaymentTypes[i].PaymentMeansInformation <> '' then
        Attributes['name'] := _Invoice.PaymentTypes[i].PaymentMeansInformation;
    end;
    if _Invoice.PaymentID <> '' then
      AddChild('cbc:PaymentID').Text := _Invoice.PaymentID;
    if _Invoice.PaymentTypes[i].PaymentMeansCode = ipmc_SEPADirectDebit then
    begin
      with AddChild('cac:PaymentMandate') do
      begin
        AddChild('cbc:ID').Text := _Invoice.PaymentMandateID;
        with AddChild('cac:PayerFinancialAccount') do
          AddChild('cbc:ID').Text := _Invoice.PaymentTypes[i].FinancialAccount;
      end;
    end else
    if _Invoice.PaymentTypes[i].PaymentMeansCode = ipmc_CreditCard then
    begin
      with AddChild('cac:CardAccount') do
      begin
        AddChild('cbc:PrimaryAccountNumberID').Text := _Invoice.PaymentTypes[i].FinancialAccount;
        AddChild('cbc:NetworkID').Text := 'NA'; //The NetworkID could contain values from an enumerated list, for example Visa, Mastercard, American Express, Discover, Diners, JCB, UnionPay
        if _Invoice.PaymentTypes[i].FinancialAccountName <> '' then
          AddChild('cbc:HolderName').Text := _Invoice.PaymentTypes[i].FinancialAccountName;
      end;
    end else
    if _Invoice.PaymentTypes[i].FinancialAccount <> '' then
    begin
      with AddChild('cac:PayeeFinancialAccount') do
      begin
        AddChild('cbc:ID').Text := _Invoice.PaymentTypes[i].FinancialAccount;
        if _Invoice.PaymentTypes[i].FinancialAccountName <> '' then
          AddChild('cbc:Name').Text := _Invoice.PaymentTypes[i].FinancialAccountName;
        if _Invoice.PaymentTypes[i].FinancialInstitutionBranch <> '' then
          AddChild('cac:FinancialInstitutionBranch').AddChild('cbc:ID').Text := _Invoice.PaymentTypes[i].FinancialInstitutionBranch;
      end;
    end;
  end;

  case _Invoice.PaymentTermsType of
    iptt_Net:
      if _Invoice.PaymentTermNetNote <> '' then
      with xRoot.AddChild('cac:PaymentTerms') do
      begin
        AddChild('cbc:Note').Text := StringReplace(_Invoice.PaymentTermNetNote,'#',' ',[rfIgnoreCase,rfReplaceAll]);
      end;
    iptt_CashDiscount1:
      with xRoot.AddChild('cac:PaymentTerms') do
      begin
        AddChild('cbc:Note').Text := Format('#SKONTO#TAGE=%d#PROZENT=%s#',
          [_Invoice.PaymentTermCashDiscount1Days,
           TXRechnungHelper.FloatToStr(_Invoice.PaymentTermCashDiscount1Percent)])+
          IfThen(_Invoice.PaymentTermCashDiscount1Base <> 0,'BASISBETRAG='+
            TXRechnungHelper.AmountToStr(_Invoice.PaymentTermCashDiscount1Base)+'#','')+#13#10;
      end;
    iptt_CashDiscount2:
    begin
      with xRoot.AddChild('cac:PaymentTerms') do
      begin
        AddChild('cbc:Note').Text := Format('#SKONTO#TAGE=%d#PROZENT=%s#',
          [_Invoice.PaymentTermCashDiscount1Days,
           TXRechnungHelper.FloatToStr(_Invoice.PaymentTermCashDiscount1Percent)])+
          IfThen(_Invoice.PaymentTermCashDiscount1Base <> 0,'BASISBETRAG='+
            TXRechnungHelper.AmountToStr(_Invoice.PaymentTermCashDiscount1Base)+'#','')+
          #13#10+
          Format('#SKONTO#TAGE=%d#PROZENT=%s#',
          [_Invoice.PaymentTermCashDiscount2Days,
           TXRechnungHelper.FloatToStr(_Invoice.PaymentTermCashDiscount2Percent)])+
          IfThen(_Invoice.PaymentTermCashDiscount2Base <> 0,'BASISBETRAG='+
            TXRechnungHelper.AmountToStr(_Invoice.PaymentTermCashDiscount2Base)+'#','')+#13#10;
      end;
    end;
    iptt_CashDiscount3:
    begin
      with xRoot.AddChild('cac:PaymentTerms') do
      begin
        AddChild('cbc:Note').Text := Format('#SKONTO#TAGE=%d#PROZENT=%s#',
          [_Invoice.PaymentTermCashDiscount1Days,
           TXRechnungHelper.FloatToStr(_Invoice.PaymentTermCashDiscount1Percent)])+
          IfThen(_Invoice.PaymentTermCashDiscount1Base <> 0,'BASISBETRAG='+
            TXRechnungHelper.AmountToStr(_Invoice.PaymentTermCashDiscount1Base)+'#','')+
          #13#10+
          Format('#SKONTO#TAGE=%d#PROZENT=%s#',
          [_Invoice.PaymentTermCashDiscount2Days,
           TXRechnungHelper.FloatToStr(_Invoice.PaymentTermCashDiscount2Percent)])+
          IfThen(_Invoice.PaymentTermCashDiscount2Base <> 0,'BASISBETRAG='+
            TXRechnungHelper.AmountToStr(_Invoice.PaymentTermCashDiscount2Base)+'#','')
          +#13#10+
          Format('#SKONTO#TAGE=%d#PROZENT=%s#',
          [_Invoice.PaymentTermCashDiscount3Days,
           TXRechnungHelper.FloatToStr(_Invoice.PaymentTermCashDiscount3Percent)])+
          IfThen(_Invoice.PaymentTermCashDiscount3Base <> 0,'BASISBETRAG='+
            TXRechnungHelper.AmountToStr(_Invoice.PaymentTermCashDiscount3Base)+'#','')
          +#13#10;
      end;
    end;
  end;

  for i := 0 to _Invoice.PrepaidPayments.Count-1 do
  with xRoot.AddChild('cac:PrepaidPayment') do
  begin
    AddChild('cbc:ID').Text := _Invoice.PrepaidPayments[i].ID;
    with AddChild('cbc:PaidAmount') do
    begin
      Attributes['currencyID'] := _Invoice.PrepaidPayments[i].PaidAmountCurrencyID;
      Text := TXRechnungHelper.AmountToStr(_Invoice.PrepaidPayments[i].PaidAmount);
    end;
    AddChild('cbc:InstructionID').Text := _Invoice.PrepaidPayments[i].InstructionID;
  end;

  for i := 0 to _Invoice.AllowanceCharges.Count-1 do
  with xRoot.AddChild('cac:AllowanceCharge') do
  begin
    AddChild('cbc:ChargeIndicator').Text := LowerCase(BoolToStr(_Invoice.AllowanceCharges[i].ChargeIndicator,true));
    //Ohne Grundcode bleibt das Element weg - ein leeres Element wird beanstandet
    if _Invoice.AllowanceCharges[i].ChargeIndicator then
    begin
      if _Invoice.AllowanceCharges[i].ReasonCodeCharge <> issdc_None then
        AddChild('cbc:AllowanceChargeReasonCode').Text := TXRechnungHelper.InvoiceSpecialServiceDescriptionCodeToStr(_Invoice.AllowanceCharges[i].ReasonCodeCharge);
    end else
    if _Invoice.AllowanceCharges[i].ReasonCodeAllowance <> iacic_None then
      AddChild('cbc:AllowanceChargeReasonCode').Text := TXRechnungHelper.InvoiceAllowanceOrChargeIdentCodeToStr(_Invoice.AllowanceCharges[i].ReasonCodeAllowance);
    if not (_Invoice.AllowanceCharges[i].Reason = '') then
      AddChild('cbc:AllowanceChargeReason').Text := _Invoice.AllowanceCharges[i].Reason;
    if _Invoice.AllowanceCharges[i].MultiplierFactorNumeric <> 0 then
      AddChild('cbc:MultiplierFactorNumeric').Text := TXRechnungHelper.FloatToStr(_Invoice.AllowanceCharges[i].MultiplierFactorNumeric,4);
    with AddChild('cbc:Amount') do
    begin
      Attributes['currencyID'] := _Invoice.TaxCurrencyCode;
      Text := TXRechnungHelper.AmountToStr(_Invoice.AllowanceCharges[i].Amount);
    end;
    if _Invoice.AllowanceCharges[i].BaseAmount <> 0 then
    with AddChild('cbc:BaseAmount') do
    begin
      Attributes['currencyID'] := _Invoice.TaxCurrencyCode;
      Text := TXRechnungHelper.AmountToStr(_Invoice.AllowanceCharges[i].BaseAmount);
    end;
    with AddChild('cac:TaxCategory') do
    begin
      AddChild('cbc:ID').Text := TXRechnungHelper.InvoiceDutyTaxFeeCategoryCodeToStr(_Invoice.AllowanceCharges[i].TaxCategory);
      if (_Invoice.AllowanceCharges[i].TaxCategory <> idtfcc_O_ServicesOutsideScopeOfTax) then //BR-O-06/07
        AddChild('cbc:Percent').Text := TXRechnungHelper.PercentageToStr(_Invoice.AllowanceCharges[i].TaxPercent);
      AddChild('cac:TaxScheme').AddChild('cbc:ID').Text := 'VAT';
    end;
  end;

  with xRoot.AddChild('cac:TaxTotal') do
  begin
    with AddChild('cbc:TaxAmount') do
    begin
      Attributes['currencyID'] := _Invoice.TaxCurrencyCode;
      Text := TXRechnungHelper.AmountToStr(_Invoice.TaxAmountTotal);
    end;
    for i := 0 to _Invoice.TaxAmountSubtotals.Count-1 do
    with AddChild('cac:TaxSubtotal') do
    begin
      with AddChild('cbc:TaxableAmount') do
      begin
        Attributes['currencyID'] := _Invoice.TaxCurrencyCode;
        Text := TXRechnungHelper.AmountToStr(_Invoice.TaxAmountSubtotals[i].TaxableAmount);
      end;
      with AddChild('cbc:TaxAmount') do
      begin
        Attributes['currencyID'] := _Invoice.TaxCurrencyCode;
        Text := TXRechnungHelper.AmountToStr(_Invoice.TaxAmountSubtotals[i].TaxAmount);
      end;
      with AddChild('cac:TaxCategory') do
      begin
        AddChild('cbc:ID').Text := TXRechnungHelper.InvoiceDutyTaxFeeCategoryCodeToStr(_Invoice.TaxAmountSubtotals[i].TaxCategory);
        //BT-119 auch bei O (BR-DE-14), nur Zeilen und Nachlaesse ohne Satz (BR-O-05..07)
        AddChild('cbc:Percent').Text := TXRechnungHelper.PercentageToStr(_Invoice.TaxAmountSubtotals[i].TaxPercent);
        if _Invoice.TaxAmountSubtotals[i].TaxExemptionReasonCode <> '' then
          AddChild('cbc:TaxExemptionReasonCode').Text := _Invoice.TaxAmountSubtotals[i].TaxExemptionReasonCode;
        if _Invoice.TaxAmountSubtotals[i].TaxExemptionReason <> '' then
          AddChild('cbc:TaxExemptionReason').Text := _Invoice.TaxAmountSubtotals[i].TaxExemptionReason;
        AddChild('cac:TaxScheme').AddChild('cbc:ID').Text := 'VAT';
      end;
    end;
  end;

  with xRoot.AddChild('cac:LegalMonetaryTotal') do
  begin
      with AddChild('cbc:LineExtensionAmount') do
      begin
        Attributes['currencyID'] := _Invoice.TaxCurrencyCode;
        Text := TXRechnungHelper.AmountToStr(_Invoice.LineAmount);
      end;
      with AddChild('cbc:TaxExclusiveAmount') do
      begin
        Attributes['currencyID'] := _Invoice.TaxCurrencyCode;
        Text := TXRechnungHelper.AmountToStr(_Invoice.TaxExclusiveAmount);
      end;
      with AddChild('cbc:TaxInclusiveAmount') do
      begin
        Attributes['currencyID'] := _Invoice.TaxCurrencyCode;
        Text := TXRechnungHelper.AmountToStr(_Invoice.TaxInclusiveAmount);
      end;
      with AddChild('cbc:AllowanceTotalAmount') do
      begin
        Attributes['currencyID'] := _Invoice.TaxCurrencyCode;
        Text := TXRechnungHelper.AmountToStr(_Invoice.AllowanceTotalAmount);
      end;
      with AddChild('cbc:ChargeTotalAmount') do
      begin
        Attributes['currencyID'] := _Invoice.TaxCurrencyCode;
        Text := TXRechnungHelper.AmountToStr(_Invoice.ChargeTotalAmount);
      end;
      //BT-113 ist optional; 0.00 wuerde von Empfaengern als Vorauszahlung angezeigt
      if _Invoice.PrepaidAmount <> 0.0 then
      with AddChild('cbc:PrepaidAmount') do
      begin
        Attributes['currencyID'] := _Invoice.TaxCurrencyCode;
        Text := TXRechnungHelper.AmountToStr(_Invoice.PrepaidAmount);
      end;
      if _Invoice.PayableRoundingAmount <> 0.0 then
      with AddChild('cbc:PayableRoundingAmount') do
      begin
        Attributes['currencyID'] := _Invoice.TaxCurrencyCode;
        Text := TXRechnungHelper.AmountToStr(_Invoice.PayableRoundingAmount);
      end;
      with AddChild('cbc:PayableAmount') do
      begin
        Attributes['currencyID'] := _Invoice.TaxCurrencyCode;
        Text := TXRechnungHelper.AmountToStr(_Invoice.PayableAmount);
      end;
  end;

  for i := 0 to _Invoice.InvoiceLines.Count-1 do
    InternalAddInvoiceLine(_Invoice.InvoiceLines[i],xRoot.AddChild('cac:'+IfThen(_Invoice.InvoiceTypeCode = itc_CreditNote,'CreditNoteLine','InvoiceLine')));
end;

class procedure TXRechnungInvoiceAdapter301.SaveDocumentUNCEFACT(
  _Invoice: TInvoice; _Xml: IXMLDocument; _Profile : TInvoiceProfile);
var
  xRoot,xTransaction : IXMLNode;
  i : Integer;
  iPaymentTermsType : TInvoicePaymentTermsType;
  lDays : Integer;
  lSkonto : double;
  lBasisAmount,lActualDiscountAmount : Currency;
  bBT17Written,bBT18Written : Boolean;

  procedure InternalAddInvoiceLine(_Invoiceline : TInvoiceLine; _TransactionNode : IXMLNode; const _ParentLineID : String);
  var
    i : Integer;
    _Node : IXMLNode;
    lLineStatusReasonCode : TInvoiceLineStatusReasonCode;
  begin
    //Unterpositionen gibt es in CII nur im Profil EXTENDED (BT-X-304, BT-X-8),
    //EN16931 und XRechnung CII kennen sie nicht
    if (_Invoiceline.SubInvoiceLines.Count > 0) and (_Profile <> ipZUGFeRDExtended) then
      raise Exception.Create('SubInvoiceLines in UNCEFACT only supported with ZUGFeRD EXTENDED');
    lLineStatusReasonCode := TXRechnungHelper.InvoiceLineStatusReasonCodeOf(_Invoiceline,_ParentLineID <> '');
    _Node := _TransactionNode.AddChild('ram:IncludedSupplyChainTradeLineItem');
    with _Node.AddChild('ram:AssociatedDocumentLineDocument') do
    begin
      AddChild('ram:LineID').Text := _Invoiceline.ID;
      //CII schachtelt nicht: die Unterposition verweist auf ihre Oberposition,
      //der Untertyp (BT-X-8) kommt aus dem Feld oder wird aus der Struktur
      //abgeleitet. Nur DETAIL-Positionen zaehlen in BT-106.
      if (_Profile = ipZUGFeRDExtended) then
      begin
        if (_ParentLineID <> '') then
          AddChild('ram:ParentLineID').Text := _ParentLineID;
        if (lLineStatusReasonCode <> ilsrc_None) then
          AddChild('ram:LineStatusReasonCode').Text := TXRechnungHelper.InvoiceLineStatusReasonCodeToStr(lLineStatusReasonCode);
      end;
      if _Invoiceline.Note <> '' then
        AddChild('ram:IncludedNote').AddChild('ram:Content').Text := _Invoiceline.Note;
    end;
    with _Node.AddChild('ram:SpecifiedTradeProduct') do
    begin
      if _Invoiceline.GlobalID_EAN_GTIN <> '' then
      begin
        with AddChild('ram:GlobalID') do
        begin
          Attributes['schemeID'] := '0160';
          Text := _Invoiceline.GlobalID_EAN_GTIN;
        end;
      end;
      if (_Invoiceline.SellersItemIdentification  <> '') then
        AddChild('ram:SellerAssignedID').Text := _Invoiceline.SellersItemIdentification;
      if (_Invoiceline.BuyersItemIdentification  <> '') then
        AddChild('ram:BuyerAssignedID').Text := _Invoiceline.BuyersItemIdentification;
      AddChild('ram:Name').Text := _Invoiceline.Name;
      if not (_Invoiceline.Description = '') then
        AddChild('ram:Description').Text := _Invoiceline.Description;
      for i := 0 to _Invoiceline.ItemAttributes.Count-1 do
      with AddChild('ram:ApplicableProductCharacteristic') do
      begin
        if _Invoiceline.ItemAttributes[i].Name <> '' then
          AddChild('ram:Description').Text := _Invoiceline.ItemAttributes[i].Name;
        if _Invoiceline.ItemAttributes[i].Value <> '' then
          AddChild('ram:Value').Text := _Invoiceline.ItemAttributes[i].Value;
      end;
      for i := 0 to _Invoiceline.ItemClassifications.Count-1 do
      if (_Invoiceline.ItemClassifications[i].ClassCode <> '') and
         (_Invoiceline.ItemClassifications[i].ListID <> '') then //BR-65 listID ist Pflicht
      with AddChild('ram:DesignatedProductClassification') do
      begin
        with AddChild('ram:ClassCode') do
        begin
          Attributes['listID'] := _Invoiceline.ItemClassifications[i].ListID;
          if _Invoiceline.ItemClassifications[i].ListVersionID <> '' then
            Attributes['listVersionID'] := _Invoiceline.ItemClassifications[i].ListVersionID;
          Text := _Invoiceline.ItemClassifications[i].ClassCode;
        end;
        //ram:ClassName ist nur im Profil EXTENDED zulaessig
        if (_Profile = ipZUGFeRDExtended) and (_Invoiceline.ItemClassifications[i].ClassificationName <> '') then
          AddChild('ram:ClassName').Text := _Invoiceline.ItemClassifications[i].ClassificationName;
      end;
      if _Invoiceline.OriginTradeCountry <> '' then
        AddChild('ram:OriginTradeCountry').AddChild('ram:ID').Text := _Invoiceline.OriginTradeCountry;
    end;
    with _Node.AddChild('ram:SpecifiedLineTradeAgreement') do
    begin
      if (_InvoiceLine.OrderLineReference <> '') or
         ((_InvoiceLine.OrderNumber <> '') and (_Profile = ipZUGFeRDExtended)) then
      with AddChild('ram:BuyerOrderReferencedDocument') do
      begin
        if (_Profile = ipZUGFeRDExtended) then
        if (_InvoiceLine.OrderNumber <> '') then
          AddChild('ram:IssuerAssignedID').Text := _InvoiceLine.OrderNumber;
        if (_InvoiceLine.OrderLineReference <> '') then
          AddChild('ram:LineID').Text := _InvoiceLine.OrderLineReference;
      end;
      if _Invoiceline.GrossPriceAmount <> 0 then
      with AddChild('ram:GrossPriceProductTradePrice') do
      begin
        AddChild('ram:ChargeAmount').Text := TXRechnungHelper.UnitPriceAmountToStr(_Invoiceline.GrossPriceAmount);
        if (_Invoiceline.BaseQuantity <> 0) and ((_Invoiceline.BaseQuantityUnitCode <> iuc_None) or (_Invoiceline.BaseQuantityUnitCodeText <> '')) then
        with AddChild('ram:BasisQuantity') do
        begin
          Attributes['unitCode'] := TXRechnungHelper.InvoiceUnitCodeToStr(_Invoiceline.BaseQuantityUnitCode,_Invoiceline.BaseQuantityUnitCodeText);
          Text := TXRechnungHelper.BaseQuantityToStr(_Invoiceline.BaseQuantity);
        end;
        with AddChild('ram:AppliedTradeAllowanceCharge') do //auch wenn DiscountOnTheGrossPrice 0 ist ausgeben
        begin
          AddChild('ram:ChargeIndicator').AddChild('udt:Indicator').Text := 'false';
          //<ram:CalculationPercent>45</ram:CalculationPercent> nicht moeglich bei UBL
          AddChild('ram:ActualAmount').Text := TXRechnungHelper.UnitPriceAmountToStr(_Invoiceline.DiscountOnTheGrossPrice);
          //<ram:Reason>Rabatt1</ram:Reason> nicht moeglich bei UBL
        end;
      end;
      with AddChild('ram:NetPriceProductTradePrice') do
      begin
        AddChild('ram:ChargeAmount').Text := TXRechnungHelper.UnitPriceAmountToStr(_Invoiceline.NetPriceAmount);
        if (_Invoiceline.BaseQuantity <> 0) and ((_Invoiceline.BaseQuantityUnitCode <> iuc_None) or (_Invoiceline.BaseQuantityUnitCodeText <> '')) then
        with AddChild('ram:BasisQuantity') do
        begin
          Attributes['unitCode'] := TXRechnungHelper.InvoiceUnitCodeToStr(_Invoiceline.BaseQuantityUnitCode,_Invoiceline.BaseQuantityUnitCodeText);
          Text := TXRechnungHelper.BaseQuantityToStr(_Invoiceline.BaseQuantity);
        end;
      end;
    end;
    with _Node.AddChild('ram:SpecifiedLineTradeDelivery') do
    begin
      with AddChild('ram:BilledQuantity') do
      begin
        Attributes['unitCode'] := TXRechnungHelper.InvoiceUnitCodeToStr(_Invoiceline.UnitCode,_Invoiceline.UnitCodeText);
        Text := TXRechnungHelper.QuantityToStr(_Invoiceline.Quantity);
      end;
      //Lieferangaben je Position gibt es nur im Profil EXTENDED, Reihenfolge laut XSD:
      //ActualDeliverySupplyChainEvent vor DeliveryNoteReferencedDocument
      if (_Profile = ipZUGFeRDExtended) then
      begin
        if (_Invoiceline.ActualDeliveryDate > 0) then
        with AddChild('ram:ActualDeliverySupplyChainEvent')
             .AddChild('ram:OccurrenceDateTime')
             .AddChild('udt:DateTimeString') do
        begin
          Attributes['format'] := '102';
          Text := TXRechnungHelper.DateToStrUNCEFACTFormat(_Invoiceline.ActualDeliveryDate);
        end;
        if (_Invoiceline.DeliveryNoteNumber <> '') then //BT-X-92
        with AddChild('ram:DeliveryNoteReferencedDocument') do
        begin
          AddChild('ram:IssuerAssignedID').Text := _Invoiceline.DeliveryNoteNumber;
          if (_Invoiceline.DeliveryNoteLineID <> '') then //BT-X-93
            AddChild('ram:LineID').Text := _Invoiceline.DeliveryNoteLineID;
          if (_Invoiceline.DeliveryNoteDate > 0) then //BT-X-94
          with AddChild('ram:FormattedIssueDateTime').AddChild('qdt:DateTimeString') do
          begin
            Attributes['format'] := '102';
            Text := TXRechnungHelper.DateToStrUNCEFACTFormat(_Invoiceline.DeliveryNoteDate);
          end;
        end;
      end;
    end;
    with _Node.AddChild('ram:SpecifiedLineTradeSettlement') do
    begin
      //Zwischensummen (GROUP) und Informationen (INFORMATION) duerfen in EXTENDED
      //ohne Steuerkategorie bleiben (BR-FXEXT-CO-04 gilt nur fuer DETAIL),
      //ein leeres ram:CategoryCode waere ungueltig
      if not ((_Profile = ipZUGFeRDExtended) and
              (lLineStatusReasonCode in [ilsrc_Group,ilsrc_Information]) and
              (_Invoiceline.TaxCategory = idtfcc_None)) then
      with AddChild('ram:ApplicableTradeTax') do
      begin
        AddChild('ram:TypeCode').Text := 'VAT';
        if _Invoiceline.TaxExemptionReason <> '' then
        if (_Profile in [ipZUGFeRDExtended]) then
          AddChild('ram:ExemptionReason').Text := _Invoiceline.TaxExemptionReason;
        AddChild('ram:CategoryCode').Text := TXRechnungHelper.InvoiceDutyTaxFeeCategoryCodeToStr(_Invoiceline.TaxCategory);
        //Schemareihenfolge: ExemptionReasonCode nach CategoryCode
        if _Invoiceline.TaxExemptionReasonCode <> '' then
        if (_Profile in [ipZUGFeRDExtended]) then
          AddChild('ram:ExemptionReasonCode').Text := _Invoiceline.TaxExemptionReasonCode;
        if ( _Invoiceline.TaxCategory <> idtfcc_O_ServicesOutsideScopeOfTax) then
          AddChild('ram:RateApplicablePercent').Text := TXRechnungHelper.PercentageToStr(_Invoiceline.TaxPercent);
      end;
      if ((_Invoiceline.InvoiceLinePeriodStartDate > 100) or
         (_Invoiceline.InvoiceLinePeriodEndDate > 100)) and
         (
           (_Invoiceline.InvoiceLinePeriodStartDate <= 100) or
           (_Invoiceline.InvoiceLinePeriodEndDate <= 100) or
           (_Invoiceline.InvoiceLinePeriodEndDate >= _Invoiceline.InvoiceLinePeriodStartDate)
         ) then
      with AddChild('ram:BillingSpecifiedPeriod') do
      begin
        if (_Invoiceline.InvoiceLinePeriodStartDate > 100) then
        with AddChild('ram:StartDateTime').AddChild('udt:DateTimeString') do
        begin
          Attributes['format'] := '102';
          Text := TXRechnungHelper.DateToStrUNCEFACTFormat(_Invoiceline.InvoiceLinePeriodStartDate);
        end;
        if (_Invoiceline.InvoiceLinePeriodEndDate > 100) then
        with AddChild('ram:EndDateTime').AddChild('udt:DateTimeString') do
        begin
          Attributes['format'] := '102';
          Text := TXRechnungHelper.DateToStrUNCEFACTFormat(_Invoiceline.InvoiceLinePeriodEndDate);
        end;
      end;
      for i := 0 to _Invoiceline.AllowanceCharges.Count-1 do
      with AddChild('ram:SpecifiedTradeAllowanceCharge') do
      begin
        AddChild('ram:ChargeIndicator').AddChild('udt:Indicator').Text := LowerCase(BoolToStr(_Invoiceline.AllowanceCharges[i].ChargeIndicator,true));
        if _Invoiceline.AllowanceCharges[i].MultiplierFactorNumeric <> 0 then
        begin
          AddChild('ram:CalculationPercent').Text := TXRechnungHelper.FloatToStr(_Invoiceline.AllowanceCharges[i].MultiplierFactorNumeric,4);
          AddChild('ram:BasisAmount').Text := TXRechnungHelper.AmountToStr(_Invoiceline.AllowanceCharges[i].BaseAmount);
        end;
        AddChild('ram:ActualAmount').Text := TXRechnungHelper.AmountToStr(_Invoiceline.AllowanceCharges[i].Amount);
        //Ohne Grundcode bleibt das Element weg - ein leeres Element wird beanstandet
        if _Invoiceline.AllowanceCharges[i].ChargeIndicator then
        begin
          if _Invoiceline.AllowanceCharges[i].ReasonCodeCharge <> issdc_None then
            AddChild('ram:ReasonCode').Text := TXRechnungHelper.InvoiceSpecialServiceDescriptionCodeToStr(_Invoiceline.AllowanceCharges[i].ReasonCodeCharge);
        end else
        if _Invoiceline.AllowanceCharges[i].ReasonCodeAllowance <> iacic_None then
          AddChild('ram:ReasonCode').Text := TXRechnungHelper.InvoiceAllowanceOrChargeIdentCodeToStr(_Invoiceline.AllowanceCharges[i].ReasonCodeAllowance);
        if not (_Invoiceline.AllowanceCharges[i].Reason = '') then
          AddChild('ram:Reason').Text := _Invoiceline.AllowanceCharges[i].Reason;
      end;
      with AddChild('ram:SpecifiedTradeSettlementLineMonetarySummation') do
      begin
        AddChild('ram:LineTotalAmount').Text := TXRechnungHelper.AmountToStr(_Invoiceline.LineAmount);
      end;
      if (_InvoiceLine.ObjectIdentifier <> '') then //BT-128
      with AddChild('ram:AdditionalReferencedDocument') do
      begin
        AddChild('ram:IssuerAssignedID').Text := _InvoiceLine.ObjectIdentifier;
        AddChild('ram:TypeCode').Text := '130';
        if (_InvoiceLine.ObjectIdentifierSchemeID <> '') then
          AddChild('ram:ReferenceTypeCode').Text := _InvoiceLine.ObjectIdentifierSchemeID;
      end;
      if (_InvoiceLine.BuyerAccountingReference <> '') then
        AddChild('ram:ReceivableSpecifiedTradeAccountingAccount').AddChild('ram:ID').Text := _InvoiceLine.BuyerAccountingReference;
    end;
    for i := 0 to _Invoiceline.SubInvoiceLines.Count-1 do
      InternalAddInvoiceLine(_Invoiceline.SubInvoiceLines[i],_TransactionNode,_Invoiceline.ID);
  end;

begin
  CoInitialize(nil);
  _Xml.Options := [doNodeAutoCreate, doNodeAutoIndent, doAttrNull];
  //Delphi 6: erst aktivieren, dann den Prolog setzen. XML.Clear im Aufrufer
  //deaktiviert das Dokument, SetPrologValue greift sonst auf ein nil-DOM zu (AV).
  _Xml.Active := True;
  _Xml.Version := '1.0';
  _Xml.StandAlone := '';
  _Xml.Encoding := 'UTF-8';

  xRoot := _Xml.AddChild('rsm:CrossIndustryInvoice');

  xRoot.DeclareNamespace('rsm','urn:un:unece:uncefact:data:standard:CrossIndustryInvoice:100');
  xRoot.DeclareNamespace('ram','urn:un:unece:uncefact:data:standard:ReusableAggregateBusinessInformationEntity:100');
  xRoot.DeclareNamespace('udt','urn:un:unece:uncefact:data:standard:UnqualifiedDataType:100');
  xRoot.DeclareNamespace('qdt','urn:un:unece:uncefact:data:standard:QualifiedDataType:100');

  with xRoot.AddChild('rsm:ExchangedDocumentContext') do
  begin
    AddChild('ram:BusinessProcessSpecifiedDocumentContextParameter')
      .AddChild('ram:ID').Text := _Invoice.ProfileID;

    if (_Profile = ipXRechnung) then
      AddChild('ram:GuidelineSpecifiedDocumentContextParameter')
        .AddChild('ram:ID').Text := 'urn:cen.eu:en16931:2017#compliant#urn:xeinkauf.de:kosit:xrechnung_3.0'
    else
    if (_Profile = ipZUGFeRDEN16931) then
      AddChild('ram:GuidelineSpecifiedDocumentContextParameter')
        .AddChild('ram:ID').Text := 'urn:cen.eu:en16931:2017'
    else
    if (_Profile = ipZUGFeRDExtended) then
      AddChild('ram:GuidelineSpecifiedDocumentContextParameter')
        .AddChild('ram:ID').Text := 'urn:cen.eu:en16931:2017#conformant#urn:factur-x.eu:1p0:extended';
  end;

  with xRoot.AddChild('rsm:ExchangedDocument') do
  begin
    AddChild('ram:ID').Text := _Invoice.InvoiceNumber;
    AddChild('ram:TypeCode').Text := TXRechnungHelper.InvoiceTypeCodeToStr(_Invoice.InvoiceTypeCode);
    with AddChild('ram:IssueDateTime').AddChild('udt:DateTimeString') do
    begin
      Attributes['format'] := '102';
      Text := TXRechnungHelper.DateToStrUNCEFACTFormat(_Invoice.InvoiceIssueDate);
    end;
    for i := 0 to _Invoice.Notes.Count-1 do
    with AddChild('ram:IncludedNote') do
    begin
      AddChild('ram:Content').Text := _Invoice.Notes[i].Content;
      if _Invoice.Notes[i].SubjectCode <> insc_None then
        AddChild('ram:SubjectCode').Text := TXRechnungHelper.InvoiceNoteSubjectCodeToStr(_Invoice.Notes[i].SubjectCode);
    end;
  end;

  xTransaction := xRoot.AddChild('rsm:SupplyChainTradeTransaction');
  with xTransaction do
  begin
    for i := 0 to _Invoice.InvoiceLines.Count-1 do
      InternalAddInvoiceLine(_Invoice.InvoiceLines[i],xTransaction,'');

    with AddChild('ram:ApplicableHeaderTradeAgreement') do
    begin
      if (_Invoice.BuyerReference <> '') then
      if not ((not (_Profile = ipXRechnung)) and SameText(_Invoice.BuyerReference,'non-existent')) then
        AddChild('ram:BuyerReference').Text := _Invoice.BuyerReference;

      with AddChild('ram:SellerTradeParty') do
      begin
        if _Invoice.AccountingSupplierParty.IdentifierSellerBuyer <> '' then
          AddChild('ram:ID').Text := _Invoice.AccountingSupplierParty.IdentifierSellerBuyer;
        if _Invoice.AccountingSupplierParty.GlobalIdentifierSellerBuyer <> '' then
        with AddChild('ram:GlobalID') do
        begin
          Text := _Invoice.AccountingSupplierParty.GlobalIdentifierSellerBuyer;
          Attributes['schemeID'] := IfThen(_Invoice.AccountingSupplierParty.GlobalIdentifierSellerBuyerSchemeID = '','0088',_Invoice.AccountingSupplierParty.GlobalIdentifierSellerBuyerSchemeID);
        end;
        AddChild('ram:Name').Text := _Invoice.AccountingSupplierParty.RegistrationName;
        if _Invoice.AccountingSupplierParty.AdditionalLegalInformationSeller <> '' then
          AddChild('ram:Description').Text := _Invoice.AccountingSupplierParty.AdditionalLegalInformationSeller;
        if (_Invoice.AccountingSupplierParty.Name<>'') or (_Invoice.AccountingSupplierParty.CompanyID<>'') then
          with AddChild('ram:SpecifiedLegalOrganization') do
          begin
            if _Invoice.AccountingSupplierParty.CompanyID <> '' then
              AddChild('ram:ID').Text := _Invoice.AccountingSupplierParty.CompanyID;
            if _Invoice.AccountingSupplierParty.Name <> '' then
              AddChild('ram:TradingBusinessName').Text := _Invoice.AccountingSupplierParty.Name;
          end;
        //XRechnung: Name, Telefon und E-Mail sind Pflicht (BR-DE-5/6/7) und werden immer geschrieben.
        //Sonst nur belegte Felder schreiben, keine leeren Elemente.
        if (_Profile = ipXRechnung) or
           (_Invoice.AccountingSupplierParty.ContactName <> '') or
           (_Invoice.AccountingSupplierParty.ContactTelephone <> '') or
           (_Invoice.AccountingSupplierParty.ContactElectronicMail <> '') then
        with AddChild('ram:DefinedTradeContact') do
        begin
          if (_Profile = ipXRechnung) or (_Invoice.AccountingSupplierParty.ContactName <> '') then
            AddChild('ram:PersonName').Text := _Invoice.AccountingSupplierParty.ContactName;
          if (_Profile = ipXRechnung) or (_Invoice.AccountingSupplierParty.ContactTelephone <> '') then
            AddChild('ram:TelephoneUniversalCommunication').AddChild('ram:CompleteNumber').Text := _Invoice.AccountingSupplierParty.ContactTelephone;
          if (_Profile = ipXRechnung) or (_Invoice.AccountingSupplierParty.ContactElectronicMail <> '') then
            AddChild('ram:EmailURIUniversalCommunication').AddChild('ram:URIID').Text := _Invoice.AccountingSupplierParty.ContactElectronicMail;
        end;
        with AddChild('ram:PostalTradeAddress') do
        begin
          AddChild('ram:PostcodeCode').Text := _Invoice.AccountingSupplierParty.Address.PostalZone;
          if _Invoice.AccountingSupplierParty.Address.StreetName <> '' then
            AddChild('ram:LineOne').Text := _Invoice.AccountingSupplierParty.Address.StreetName;
          if _Invoice.AccountingSupplierParty.Address.AdditionalStreetName <> '' then
            AddChild('ram:LineTwo').Text := _Invoice.AccountingSupplierParty.Address.AdditionalStreetName;
          if _Invoice.AccountingSupplierParty.Address.AddressLine <> '' then
            AddChild('ram:LineThree').Text := _Invoice.AccountingSupplierParty.Address.AddressLine;
          AddChild('ram:CityName').Text := _Invoice.AccountingSupplierParty.Address.City;
          AddChild('ram:CountryID').Text := _Invoice.AccountingSupplierParty.Address.CountryCode;
          if _Invoice.AccountingSupplierParty.Address.CountrySubentity <> '' then
            AddChild('ram:CountrySubDivisionName').Text := _Invoice.AccountingSupplierParty.Address.CountrySubentity;
        end;
        if _Invoice.AccountingSupplierParty.ElectronicAddressSellerBuyer <> '' then
        with AddChild('ram:URIUniversalCommunication').AddChild('ram:URIID') do
        begin
          //unter Peppol kein 'EM'-Default, dort ist eine Kennung aus der EAS-Codeliste Pflicht
          if (_Profile <> ipPeppol) or (_Invoice.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID <> '') then
          Attributes['schemeID'] := ifthen(_Invoice.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID='','EM',_Invoice.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID);
          Text := _Invoice.AccountingSupplierParty.ElectronicAddressSellerBuyer;
        end;
        if _Invoice.AccountingSupplierParty.VATCompanyID <> '' then
        with AddChild('ram:SpecifiedTaxRegistration').AddChild('ram:ID') do
        begin
          Attributes['schemeID'] := 'VA';
          Text := _Invoice.AccountingSupplierParty.VATCompanyID;
        end;
        if _Invoice.AccountingSupplierParty.VATCompanyNumber <> '' then
        with AddChild('ram:SpecifiedTaxRegistration').AddChild('ram:ID') do
        begin
          Attributes['schemeID'] := 'FC';
          Text := _Invoice.AccountingSupplierParty.VATCompanyNumber;
        end;
      end;
      with AddChild('ram:BuyerTradeParty') do
      begin
        //BT-46 nur einmal belegen (CII-SR-450) - GlobalID hat Vorrang vor ram:ID,
        //nur im Extended-Profil sind beide zusammen erlaubt (keine EN16931-CIUS)
        if (_Invoice.AccountingCustomerParty.IdentifierSellerBuyer <> '') and
           ((_Invoice.AccountingCustomerParty.GlobalIdentifierSellerBuyer = '') or (_Profile = ipZUGFeRDExtended)) then
          AddChild('ram:ID').Text := _Invoice.AccountingCustomerParty.IdentifierSellerBuyer;
        if _Invoice.AccountingCustomerParty.GlobalIdentifierSellerBuyer <> '' then
        with AddChild('ram:GlobalID') do
        begin
          Text := _Invoice.AccountingCustomerParty.GlobalIdentifierSellerBuyer;
          Attributes['schemeID'] := IfThen(_Invoice.AccountingCustomerParty.GlobalIdentifierSellerBuyerSchemeID = '','0088',_Invoice.AccountingCustomerParty.GlobalIdentifierSellerBuyerSchemeID);
        end;
        AddChild('ram:Name').Text := _Invoice.AccountingCustomerParty.RegistrationName;

        if (_Invoice.AccountingCustomerParty.Name <> '') or (_Invoice.AccountingCustomerParty.CompanyID <> '') then
          with AddChild('ram:SpecifiedLegalOrganization') do
          begin
            if _Invoice.AccountingCustomerParty.CompanyID <> '' then
              AddChild('ram:ID').Text := _Invoice.AccountingCustomerParty.CompanyID;
            if _Invoice.AccountingCustomerParty.Name <> '' then
              AddChild('ram:TradingBusinessName').Text := _Invoice.AccountingCustomerParty.Name;
          end;
        if (_Invoice.AccountingCustomerParty.ContactName <> '') or
           (_Invoice.AccountingCustomerParty.ContactTelephone <> '') or
           (_Invoice.AccountingCustomerParty.ContactElectronicMail <> '') then
        with AddChild('ram:DefinedTradeContact') do
        begin
          if (_Invoice.AccountingCustomerParty.ContactName <> '') then
            AddChild('ram:PersonName').Text := _Invoice.AccountingCustomerParty.ContactName;
          if (_Invoice.AccountingCustomerParty.ContactTelephone <> '') then
            AddChild('ram:TelephoneUniversalCommunication').AddChild('ram:CompleteNumber').Text := _Invoice.AccountingCustomerParty.ContactTelephone;
          if (_Invoice.AccountingCustomerParty.ContactElectronicMail <> '') then
            AddChild('ram:EmailURIUniversalCommunication').AddChild('ram:URIID').Text := _Invoice.AccountingCustomerParty.ContactElectronicMail;
        end;
        with AddChild('ram:PostalTradeAddress') do
        begin
          AddChild('ram:PostcodeCode').Text := _Invoice.AccountingCustomerParty.Address.PostalZone;
          if _Invoice.AccountingCustomerParty.Address.StreetName <> '' then
            AddChild('ram:LineOne').Text := _Invoice.AccountingCustomerParty.Address.StreetName;
          if _Invoice.AccountingCustomerParty.Address.AdditionalStreetName <> '' then
            AddChild('ram:LineTwo').Text := _Invoice.AccountingCustomerParty.Address.AdditionalStreetName;
          if _Invoice.AccountingCustomerParty.Address.AddressLine <> '' then
            AddChild('ram:LineThree').Text := _Invoice.AccountingCustomerParty.Address.AddressLine;
          AddChild('ram:CityName').Text := _Invoice.AccountingCustomerParty.Address.City;
          AddChild('ram:CountryID').Text := _Invoice.AccountingCustomerParty.Address.CountryCode;
          if _Invoice.AccountingCustomerParty.Address.CountrySubentity <> '' then
            AddChild('ram:CountrySubDivisionName').Text := _Invoice.AccountingCustomerParty.Address.CountrySubentity;
        end;
        if _Invoice.AccountingCustomerParty.ElectronicAddressSellerBuyer <> '' then
        with AddChild('ram:URIUniversalCommunication').AddChild('ram:URIID') do
        begin
          //unter Peppol kein 'EM'-Default, dort ist eine Kennung aus der EAS-Codeliste Pflicht
          if (_Profile <> ipPeppol) or (_Invoice.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID <> '') then
          Attributes['schemeID'] := ifthen(_Invoice.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID='','EM',_Invoice.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID);
          Text := _Invoice.AccountingCustomerParty.ElectronicAddressSellerBuyer;
        end;
        //bei AccountingCustomerParty nur eine VAT von beiden
        //Internationale UStId wird bevorzugt
        if _Invoice.AccountingCustomerParty.VATCompanyID <> '' then
        with AddChild('ram:SpecifiedTaxRegistration').AddChild('ram:ID') do
        begin
          Attributes['schemeID'] := 'VA';
          Text := _Invoice.AccountingCustomerParty.VATCompanyID;
        end
        else
        if _Invoice.AccountingCustomerParty.VATCompanyNumber <> '' then
        with AddChild('ram:SpecifiedTaxRegistration').AddChild('ram:ID') do
        begin
          Attributes['schemeID'] := 'FC';
          Text := _Invoice.AccountingCustomerParty.VATCompanyNumber;
        end;
      end;
      if _Invoice.SellerOrderReference <> '' then
        AddChild('ram:SellerOrderReferencedDocument').AddChild('ram:IssuerAssignedID').Text := _Invoice.SellerOrderReference;
      if _Invoice.PurchaseOrderReference <> '' then
        AddChild('ram:BuyerOrderReferencedDocument').AddChild('ram:IssuerAssignedID').Text := _Invoice.PurchaseOrderReference;
      if _Invoice.ContractDocumentReference <> '' then
        AddChild('ram:ContractReferencedDocument').AddChild('ram:IssuerAssignedID').Text := _Invoice.ContractDocumentReference;
      bBT17Written := false;
      bBT18Written := false;
      for i := 0 to _Invoice.Attachments.Count -1 do
      begin
        //BT-17 ist nur einmal zulaessig (CII-SR-457), weitere Attachments mit iatc_50 werden verworfen
        if (_Invoice.Attachments[i].TypeCode = iatc_50) then
        begin
          if bBT17Written or (_Invoice.Attachments[i].ID = '') then
            Continue;
          bBT17Written := true;
        end;
        //BT-18 ist nur einmal zulaessig (CII-SR-458), weitere Attachments mit iatc_130 werden verworfen
        if (_Invoice.Attachments[i].TypeCode = iatc_130) then
        begin
          if bBT18Written or (_Invoice.Attachments[i].ID = '') then
            Continue;
          bBT18Written := true;
        end;
        with AddChild('ram:AdditionalReferencedDocument') do
        begin
          AddChild('ram:IssuerAssignedID').Text := _Invoice.Attachments[i].ID;
          if _Invoice.Attachments[i].ExternalReference <> '' then
            AddChild('ram:URIID').Text := _Invoice.Attachments[i].ExternalReference;
          if _Invoice.Attachments[i].TypeCode <> iatc_None then
            AddChild('ram:TypeCode').Text := TXRechnungHelper.InvoiceAttachmentTypeCodeToStr(_Invoice.Attachments[i].TypeCode);
          if _Invoice.Attachments[i].DocumentDescription <> '' then
            AddChild('ram:Name').Text := _Invoice.Attachments[i].DocumentDescription;
          if _Invoice.Attachments[i].ContainsBinaryObject then
          with AddChild('ram:AttachmentBinaryObject') do
          begin
            Attributes['mimeCode'] := TXRechnungHelper.InvoiceAttachmentTypeToStr(_Invoice.Attachments[i].AttachmentType);
            Attributes['filename'] := _Invoice.Attachments[i].Filename;
            Text := _Invoice.Attachments[i].GetDataAsBase64;
          end;
          //BT-18-1, im Schema nach AttachmentBinaryObject
          if (_Invoice.Attachments[i].TypeCode = iatc_130) and (_Invoice.Attachments[i].SchemeID <> '') then
            AddChild('ram:ReferenceTypeCode').Text := _Invoice.Attachments[i].SchemeID;
        end;
      end;
      if not (_Invoice.ProjectReference = '') then
      with AddChild('ram:SpecifiedProcuringProject') do
      begin
        AddChild('ram:ID').Text := _Invoice.ProjectReference;
        AddChild('ram:Name').Text := 'Project reference';
      end;
    end;
    with AddChild('ram:ApplicableHeaderTradeDelivery') do
    begin
      if (_Invoice.DeliveryInformation.LocationIdentifier <> '') or
         (_Invoice.DeliveryInformation.Name <> '') or
         (_Invoice.DeliveryInformation.Address.StreetName <> '') or
         (_Invoice.DeliveryInformation.Address.AdditionalStreetName <> '') or
         (_Invoice.DeliveryInformation.Address.AddressLine <> '') or
         (_Invoice.DeliveryInformation.Address.City <> '') or
         (_Invoice.DeliveryInformation.Address.PostalZone <> '') or
         (_Invoice.DeliveryInformation.Address.CountrySubentity <> '') or
         (_Invoice.DeliveryInformation.Address.CountryCode <> '') then
      begin
        with AddChild('ram:ShipToTradeParty') do
        begin
          //BT-71 mit Schema als ram:GlobalID, ohne Schema als ram:ID
          if _Invoice.DeliveryInformation.LocationIdentifier <> '' then
          begin
            if _Invoice.DeliveryInformation.LocationIdentifierSchemeID = '' then
              AddChild('ram:ID').Text := _Invoice.DeliveryInformation.LocationIdentifier
            else
            with AddChild('ram:GlobalID') do
            begin
              Attributes['schemeID'] := _Invoice.DeliveryInformation.LocationIdentifierSchemeID;
              Text := _Invoice.DeliveryInformation.LocationIdentifier;
            end;
          end;
          if _Invoice.DeliveryInformation.Name <> '' then
            AddChild('ram:Name').Text := _Invoice.DeliveryInformation.Name;
          if (_Invoice.DeliveryInformation.Address.StreetName <> '') or
             (_Invoice.DeliveryInformation.Address.AdditionalStreetName <> '') or
             (_Invoice.DeliveryInformation.Address.AddressLine <> '') or
             (_Invoice.DeliveryInformation.Address.City <> '') or
             (_Invoice.DeliveryInformation.Address.PostalZone <> '') or
             (_Invoice.DeliveryInformation.Address.CountrySubentity <> '') or
             (_Invoice.DeliveryInformation.Address.CountryCode <> '') then
          with AddChild('ram:PostalTradeAddress') do
          begin
            if _Invoice.DeliveryInformation.Address.PostalZone <> '' then
              AddChild('ram:PostcodeCode').Text := _Invoice.DeliveryInformation.Address.PostalZone;
            if _Invoice.DeliveryInformation.Address.StreetName <> '' then
              AddChild('ram:LineOne').Text := _Invoice.DeliveryInformation.Address.StreetName;
            if _Invoice.DeliveryInformation.Address.AdditionalStreetName <> '' then
              AddChild('ram:LineTwo').Text := _Invoice.DeliveryInformation.Address.AdditionalStreetName;
            if _Invoice.DeliveryInformation.Address.AddressLine <> '' then
              AddChild('ram:LineThree').Text := _Invoice.DeliveryInformation.Address.AddressLine;
            if _Invoice.DeliveryInformation.Address.City <> '' then
              AddChild('ram:CityName').Text := _Invoice.DeliveryInformation.Address.City;
            if _Invoice.DeliveryInformation.Address.CountryCode <> '' then
              AddChild('ram:CountryID').Text := _Invoice.DeliveryInformation.Address.CountryCode;
            if _Invoice.DeliveryInformation.Address.CountrySubentity <> '' then
              AddChild('ram:CountrySubDivisionName').Text := _Invoice.DeliveryInformation.Address.CountrySubentity;
          end;
        end;
      end;
      if (_Invoice.DeliveryInformation.ActualDeliveryDate > 0) then
      with AddChild('ram:ActualDeliverySupplyChainEvent')
           .AddChild('ram:OccurrenceDateTime')
           .AddChild('udt:DateTimeString') do
      begin
        Attributes['format'] := '102';
        Text := TXRechnungHelper.DateToStrUNCEFACTFormat(_Invoice.DeliveryInformation.ActualDeliveryDate);
      end;
      if (_Invoice.DeliveryReceiptNumber <> '') then //BT-16 Versandanzeigereferenz
      with AddChild('ram:DespatchAdviceReferencedDocument') do
      begin
        AddChild('ram:IssuerAssignedID').Text := _Invoice.DeliveryReceiptNumber;
        if (_Invoice.DeliveryReceiptDate > 0) and (_Profile = ipZUGFeRDExtended) then
        with AddChild('ram:FormattedIssueDateTime').AddChild('qdt:DateTimeString') do
        begin
          Attributes['format'] := '102';
          Text := TXRechnungHelper.DateToStrUNCEFACTFormat(_Invoice.DeliveryReceiptDate);
        end;
      end;
      if (_Invoice.ReceiptDocumentReference <> '') then
      with AddChild('ram:ReceivingAdviceReferencedDocument')
           .AddChild('ram:IssuerAssignedID') do
      begin
        Text := _Invoice.ReceiptDocumentReference;
      end;
      if (_Invoice.DeliveryReceiptNumberExtended <> '') and (_Profile = ipZUGFeRDExtended) then //Extended Lieferscheinnummer
      with AddChild('ram:DeliveryNoteReferencedDocument') do
      begin
        AddChild('ram:IssuerAssignedID').Text := _Invoice.DeliveryReceiptNumberExtended;
        if (_Invoice.DeliveryReceiptDateExtended > 0) then
        with AddChild('ram:FormattedIssueDateTime').AddChild('qdt:DateTimeString') do
        begin
          Attributes['format'] := '102';
          Text := TXRechnungHelper.DateToStrUNCEFACTFormat(_Invoice.DeliveryReceiptDateExtended);
        end;
      end;
    end;
    with AddChild('ram:ApplicableHeaderTradeSettlement') do
    begin
      if _Invoice.AccountingSupplierParty.BankAssignedCreditorIdentifier <> '' then
        AddChild('ram:CreditorReferenceID').Text := _Invoice.AccountingSupplierParty.BankAssignedCreditorIdentifier;
      if _Invoice.PaymentID <> '' then
        AddChild('ram:PaymentReference').Text := _Invoice.PaymentID;
      //zuviel AddChild('ram:TaxCurrencyCode').Text := _Invoice.TaxCurrencyCode;
      AddChild('ram:InvoiceCurrencyCode').Text := _Invoice.InvoiceCurrencyCode;
      if not _Invoice.PayeeParty.IsEmpty then
      with AddChild('ram:PayeeTradeParty') do //BG-10
      begin
        if _Invoice.PayeeParty.Identifier <> '' then
        begin
          if _Invoice.PayeeParty.IdentifierSchemeID <> '' then
          with AddChild('ram:GlobalID') do
          begin
            Attributes['schemeID'] := _Invoice.PayeeParty.IdentifierSchemeID;
            Text := _Invoice.PayeeParty.Identifier;
          end else
            AddChild('ram:ID').Text := _Invoice.PayeeParty.Identifier;
        end;
        if _Invoice.PayeeParty.Name <> '' then
          AddChild('ram:Name').Text := _Invoice.PayeeParty.Name;
        if _Invoice.PayeeParty.CompanyID <> '' then
        with AddChild('ram:SpecifiedLegalOrganization').AddChild('ram:ID') do
        begin
          if _Invoice.PayeeParty.CompanyIDSchemeID <> '' then
            Attributes['schemeID'] := _Invoice.PayeeParty.CompanyIDSchemeID;
          Text := _Invoice.PayeeParty.CompanyID;
        end;
      end;
      for i := 0 to _Invoice.PaymentTypes.Count-1 do
      if _Invoice.PaymentTypes[i].PaymentMeansCode <> ipmc_NotImplemented then
      with AddChild('ram:SpecifiedTradeSettlementPaymentMeans') do
      begin
        AddChild('ram:TypeCode').Text := TXRechnungHelper.InvoicePaymentMeansCodeToStr(_Invoice.PaymentTypes[i].PaymentMeansCode);
        if _Invoice.PaymentTypes[i].PaymentMeansInformation <> '' then
          AddChild('ram:Information').Text := _Invoice.PaymentTypes[i].PaymentMeansInformation;
        if (_Invoice.PaymentTypes[i].FinancialAccount <> '') then
        begin
          if _Invoice.PaymentTypes[i].PaymentMeansCode = ipmc_SEPADirectDebit then
          begin
            with AddChild('ram:PayerPartyDebtorFinancialAccount') do
              AddChild('ram:IBANID').Text := _Invoice.PaymentTypes[i].FinancialAccount;
          end else
          if _Invoice.PaymentTypes[i].PaymentMeansCode = ipmc_CreditCard then
          begin
            with AddChild('ram:ApplicableTradeSettlementFinancialCard') do
            begin
              AddChild('ram:ID').Text := _Invoice.PaymentTypes[i].FinancialAccount;
              if _Invoice.PaymentTypes[i].FinancialAccountName <> '' then
                AddChild('ram:CardholderName').Text := _Invoice.PaymentTypes[i].FinancialAccountName;
            end;
          end else
          begin
            with AddChild('ram:PayeePartyCreditorFinancialAccount') do
            begin
              AddChild('ram:IBANID').Text := _Invoice.PaymentTypes[i].FinancialAccount;
              if _Invoice.PaymentTypes[i].FinancialAccountName <> '' then
                AddChild('ram:AccountName').Text := _Invoice.PaymentTypes[i].FinancialAccountName;
            end;
            if _Invoice.PaymentTypes[i].FinancialInstitutionBranch <> '' then
            with AddChild('ram:PayeeSpecifiedCreditorFinancialInstitution') do
              AddChild('ram:BICID').Text := _Invoice.PaymentTypes[i].FinancialInstitutionBranch;
          end;
        end;
      end;
      for i := 0 to _Invoice.TaxAmountSubtotals.Count-1 do
      with AddChild('ram:ApplicableTradeTax') do
      begin
        AddChild('ram:CalculatedAmount').Text := TXRechnungHelper.AmountToStr(_Invoice.TaxAmountSubtotals[i].TaxAmount);
        AddChild('ram:TypeCode').Text := 'VAT';
        if _Invoice.TaxAmountSubtotals[i].TaxExemptionReason <> '' then
          AddChild('ram:ExemptionReason').Text := _Invoice.TaxAmountSubtotals[i].TaxExemptionReason;
        AddChild('ram:BasisAmount').Text := TXRechnungHelper.AmountToStr(_Invoice.TaxAmountSubtotals[i].TaxableAmount);
        AddChild('ram:CategoryCode').Text := TXRechnungHelper.InvoiceDutyTaxFeeCategoryCodeToStr(_Invoice.TaxAmountSubtotals[i].TaxCategory);
        if _Invoice.TaxAmountSubtotals[i].TaxExemptionReasonCode <> '' then
          AddChild('ram:ExemptionReasonCode').Text := _Invoice.TaxAmountSubtotals[i].TaxExemptionReasonCode;
        //BT-119 auch bei O (BR-DE-14)
        AddChild('ram:RateApplicablePercent').Text := TXRechnungHelper.PercentageToStr(_Invoice.TaxAmountSubtotals[i].TaxPercent);
      end;
      if ((_Invoice.InvoicePeriodStartDate > 100) or
         (_Invoice.InvoicePeriodEndDate > 100)) and
         (
           (_Invoice.InvoicePeriodStartDate <= 100) or
           (_Invoice.InvoicePeriodEndDate <= 100) or
           (_Invoice.InvoicePeriodEndDate >= _Invoice.InvoicePeriodStartDate)
         ) then
      with AddChild('ram:BillingSpecifiedPeriod') do
      begin
        if (_Invoice.InvoicePeriodStartDate > 100) then
        with AddChild('ram:StartDateTime').AddChild('udt:DateTimeString') do
        begin
          Attributes['format'] := '102';
          Text := TXRechnungHelper.DateToStrUNCEFACTFormat(_Invoice.InvoicePeriodStartDate);
        end;
        if (_Invoice.InvoicePeriodEndDate > 100) then
        with AddChild('ram:EndDateTime').AddChild('udt:DateTimeString') do
        begin
          Attributes['format'] := '102';
          Text := TXRechnungHelper.DateToStrUNCEFACTFormat(_Invoice.InvoicePeriodEndDate);
        end;
      end;
      for i := 0 to _Invoice.AllowanceCharges.Count-1 do
      with AddChild('ram:SpecifiedTradeAllowanceCharge') do
      begin
        AddChild('ram:ChargeIndicator').AddChild('udt:Indicator').Text := LowerCase(BoolToStr(_Invoice.AllowanceCharges[i].ChargeIndicator,true));
        if _Invoice.AllowanceCharges[i].MultiplierFactorNumeric <> 0 then
          AddChild('ram:CalculationPercent').Text := TXRechnungHelper.FloatToStr(_Invoice.AllowanceCharges[i].MultiplierFactorNumeric,4);
        if _Invoice.AllowanceCharges[i].BaseAmount <> 0 then
          AddChild('ram:BasisAmount').Text := TXRechnungHelper.AmountToStr(_Invoice.AllowanceCharges[i].BaseAmount);
        AddChild('ram:ActualAmount').Text := TXRechnungHelper.AmountToStr(_Invoice.AllowanceCharges[i].Amount);
        //Ohne Grundcode bleibt das Element weg - ein leeres Element wird beanstandet
        if _Invoice.AllowanceCharges[i].ChargeIndicator then
        begin
          if _Invoice.AllowanceCharges[i].ReasonCodeCharge <> issdc_None then
            AddChild('ram:ReasonCode').Text := TXRechnungHelper.InvoiceSpecialServiceDescriptionCodeToStr(_Invoice.AllowanceCharges[i].ReasonCodeCharge);
        end else
        if _Invoice.AllowanceCharges[i].ReasonCodeAllowance <> iacic_None then
          AddChild('ram:ReasonCode').Text := TXRechnungHelper.InvoiceAllowanceOrChargeIdentCodeToStr(_Invoice.AllowanceCharges[i].ReasonCodeAllowance);
        if not (_Invoice.AllowanceCharges[i].Reason = '') then
          AddChild('ram:Reason').Text := _Invoice.AllowanceCharges[i].Reason;
        with AddChild('ram:CategoryTradeTax') do
        begin
          AddChild('ram:TypeCode').Text := 'VAT';
          //Befreiungsgrund nur EXTENDED (EN16931 kennt ihn hier nicht). Er muss dem der
          //Steueraufschluesselung entsprechen, sonst zaehlt der Betrag nicht zu BT-116
          //(BR-FXEXT-xx-08rev, Issue #100)
          if _Invoice.AllowanceCharges[i].TaxExemptionReason <> '' then
          if (_Profile in [ipZUGFeRDExtended]) then
            AddChild('ram:ExemptionReason').Text := _Invoice.AllowanceCharges[i].TaxExemptionReason;
          AddChild('ram:CategoryCode').Text := TXRechnungHelper.InvoiceDutyTaxFeeCategoryCodeToStr(_Invoice.AllowanceCharges[i].TaxCategory);
          if _Invoice.AllowanceCharges[i].TaxExemptionReasonCode <> '' then
          if (_Profile in [ipZUGFeRDExtended]) then
            AddChild('ram:ExemptionReasonCode').Text := _Invoice.AllowanceCharges[i].TaxExemptionReasonCode;
          if (_Invoice.AllowanceCharges[i].TaxCategory <> idtfcc_O_ServicesOutsideScopeOfTax) then
            AddChild('ram:RateApplicablePercent').Text := TXRechnungHelper.PercentageToStr(_Invoice.AllowanceCharges[i].TaxPercent);
        end;
      end;
      //Nur ZUGFeRD EXTENDED kennt mehrere ram:SpecifiedTradePaymentTerms und die
      //Detailinformationen zu Zahlungsabschlaegen (ram:ApplicableTradePaymentDiscountTerms, BG-X-44).
      //EN16931 erlaubt nur eine Zahlungsbedingung, der Skonto wird dort als Text abgebildet.
      //Ohne Inhalt kein Element, ein leeres ram:SpecifiedTradePaymentTerms
      //verletzt PEPPOL-EN16931-R008. XRechnung schreibt bei einer Gutschrift
      //kein Faelligkeitsdatum, das zaehlt dort also nicht als Inhalt.
      if (_Profile <> ipZUGFeRDExtended) and
         (((_Invoice.PaymentTermsType = iptt_Net) and (_Invoice.PaymentTermNetNote <> '')) or
          (_Invoice.PaymentTermsType in [iptt_CashDiscount1,iptt_CashDiscount2,iptt_CashDiscount3]) or
          ((_Invoice.InvoiceDueDate > 100) and
           ((_Profile <> ipXRechnung) or (_Invoice.InvoiceTypeCode <> itc_CreditNote))) or
          (_Invoice.PaymentMandateID <> '')) then
      with AddChild('ram:SpecifiedTradePaymentTerms') do
      begin
        case _Invoice.PaymentTermsType of
          iptt_Net: if _Invoice.PaymentTermNetNote <> '' then
            AddChild('ram:Description').Text := StringReplace(_Invoice.PaymentTermNetNote,'#',' ',[rfIgnoreCase,rfReplaceAll]);
          iptt_CashDiscount1:
            AddChild('ram:Description').Text := Format('#SKONTO#TAGE=%d#PROZENT=%s#',
                [_Invoice.PaymentTermCashDiscount1Days,
                 TXRechnungHelper.FloatToStr(_Invoice.PaymentTermCashDiscount1Percent)])+
                IfThen(_Invoice.PaymentTermCashDiscount1Base <> 0,'BASISBETRAG='+
                  TXRechnungHelper.AmountToStr(_Invoice.PaymentTermCashDiscount1Base)+'#','')+
                #13#10;
          iptt_CashDiscount2:
          begin
            AddChild('ram:Description').Text := Format('#SKONTO#TAGE=%d#PROZENT=%s#',
                [_Invoice.PaymentTermCashDiscount1Days,
                 TXRechnungHelper.FloatToStr(_Invoice.PaymentTermCashDiscount1Percent)])+
                IfThen(_Invoice.PaymentTermCashDiscount1Base <> 0,'BASISBETRAG='+
                  TXRechnungHelper.AmountToStr(_Invoice.PaymentTermCashDiscount1Base)+'#','')+
                #13#10+
                Format('#SKONTO#TAGE=%d#PROZENT=%s#',
                [_Invoice.PaymentTermCashDiscount2Days,
                 TXRechnungHelper.FloatToStr(_Invoice.PaymentTermCashDiscount2Percent)])+
                IfThen(_Invoice.PaymentTermCashDiscount2Base <> 0,'BASISBETRAG='+
                  TXRechnungHelper.AmountToStr(_Invoice.PaymentTermCashDiscount2Base)+'#','')+
                #13#10;
          end;
          iptt_CashDiscount3:
          begin
            AddChild('ram:Description').Text := Format('#SKONTO#TAGE=%d#PROZENT=%s#',
                [_Invoice.PaymentTermCashDiscount1Days,
                 TXRechnungHelper.FloatToStr(_Invoice.PaymentTermCashDiscount1Percent)])+
                IfThen(_Invoice.PaymentTermCashDiscount1Base <> 0,'BASISBETRAG='+
                  TXRechnungHelper.AmountToStr(_Invoice.PaymentTermCashDiscount1Base)+'#','')+
                #13#10+
                Format('#SKONTO#TAGE=%d#PROZENT=%s#',
                [_Invoice.PaymentTermCashDiscount2Days,
                 TXRechnungHelper.FloatToStr(_Invoice.PaymentTermCashDiscount2Percent)])+
                IfThen(_Invoice.PaymentTermCashDiscount2Base <> 0,'BASISBETRAG='+
                  TXRechnungHelper.AmountToStr(_Invoice.PaymentTermCashDiscount2Base)+'#','')+
                #13#10+
                Format('#SKONTO#TAGE=%d#PROZENT=%s#',
                [_Invoice.PaymentTermCashDiscount3Days,
                 TXRechnungHelper.FloatToStr(_Invoice.PaymentTermCashDiscount3Percent)])+
                IfThen(_Invoice.PaymentTermCashDiscount3Base <> 0,'BASISBETRAG='+
                  TXRechnungHelper.AmountToStr(_Invoice.PaymentTermCashDiscount3Base)+'#','')+
                #13#10;
          end;
        end;
        if (_Profile <> ipXRechnung) or (_Invoice.InvoiceTypeCode <> itc_CreditNote) then
        if _Invoice.InvoiceDueDate > 100 then
        with AddChild('ram:DueDateDateTime').AddChild('udt:DateTimeString') do
        begin
          Attributes['format'] := '102';
          Text := TXRechnungHelper.DateToStrUNCEFACTFormat(_Invoice.InvoiceDueDate);
        end;
        if _Invoice.PaymentMandateID <> '' then
          AddChild('ram:DirectDebitMandateID').Text := _Invoice.PaymentMandateID;
      end else
      if (_Profile = ipZUGFeRDExtended) then
      begin
        if (_Invoice.InvoiceDueDate > 100) or
           (_Invoice.PaymentMandateID <> '') or
           (_Invoice.PaymentTermNetNote <> '') then
        with AddChild('ram:SpecifiedTradePaymentTerms') do
        begin
          if (_Invoice.PaymentTermNetNote <> '') then
            AddChild('ram:Description').Text := _Invoice.PaymentTermNetNote;
          if (_Invoice.InvoiceDueDate > 100) then
          with AddChild('ram:DueDateDateTime').AddChild('udt:DateTimeString') do
          begin
            Attributes['format'] := '102';
            Text := TXRechnungHelper.DateToStrUNCEFACTFormat(_Invoice.InvoiceDueDate);
          end;
          if (_Invoice.PaymentMandateID <> '') then
            AddChild('ram:DirectDebitMandateID').Text := _Invoice.PaymentMandateID;
        end;
        if (_Invoice.PaymentTermsType in [iptt_CashDiscount1,iptt_CashDiscount2,iptt_CashDiscount3]) then
        for iPaymentTermsType := iptt_CashDiscount1 to _Invoice.PaymentTermsType do
        with AddChild('ram:SpecifiedTradePaymentTerms') do
        begin
          case iPaymentTermsType of
            iptt_CashDiscount2:
            begin
              lDays := _Invoice.PaymentTermCashDiscount2Days;
              lSkonto := _Invoice.PaymentTermCashDiscount2Percent;
              lBasisAmount := _Invoice.PaymentTermCashDiscount2Base;
              lActualDiscountAmount := _Invoice.PaymentTermCashDiscount2ActualAmount;
            end;
            iptt_CashDiscount3:
            begin
              lDays := _Invoice.PaymentTermCashDiscount3Days;
              lSkonto := _Invoice.PaymentTermCashDiscount3Percent;
              lBasisAmount := _Invoice.PaymentTermCashDiscount3Base;
              lActualDiscountAmount := _Invoice.PaymentTermCashDiscount3ActualAmount;
            end;
            else //iptt_CashDiscount1
            begin
              lDays := _Invoice.PaymentTermCashDiscount1Days;
              lSkonto := _Invoice.PaymentTermCashDiscount1Percent;
              lBasisAmount := _Invoice.PaymentTermCashDiscount1Base;
              lActualDiscountAmount := _Invoice.PaymentTermCashDiscount1ActualAmount;
            end;
          end;
          with AddChild('ram:DueDateDateTime').AddChild('udt:DateTimeString') do
          begin
            Attributes['format'] := '102';
            Text := TXRechnungHelper.DateToStrUNCEFACTFormat(_Invoice.InvoiceIssueDate + lDays);
          end;
          with AddChild('ram:ApplicableTradePaymentDiscountTerms') do
          begin
            with AddChild('ram:BasisDateTime').AddChild('udt:DateTimeString') do
            begin
              Attributes['format'] := '102';
              Text := TXRechnungHelper.DateToStrUNCEFACTFormat(_Invoice.InvoiceIssueDate);
            end;
            with AddChild('ram:BasisPeriodMeasure') do
            begin
              Text := IntToStr(lDays);
              Attributes['unitCode'] := 'DAY';
            end;
            if lBasisAmount <> 0 then
              AddChild('ram:BasisAmount').Text := TXRechnungHelper.UnitPriceAmountToStr(lBasisAmount);
            AddChild('ram:CalculationPercent').Text := TXRechnungHelper.PercentageToStr(lSkonto);
            if lActualDiscountAmount <> 0 then
              AddChild('ram:ActualDiscountAmount').Text := TXRechnungHelper.UnitPriceAmountToStr(lActualDiscountAmount);
          end;
        end;
      end; //end if _ProfileZUGFeRDExtended then
      with AddChild('ram:SpecifiedTradeSettlementHeaderMonetarySummation') do
      begin
        AddChild('ram:LineTotalAmount').Text := TXRechnungHelper.AmountToStr(_Invoice.LineAmount);
        AddChild('ram:ChargeTotalAmount').Text :=  TXRechnungHelper.AmountToStr(_Invoice.ChargeTotalAmount);
        AddChild('ram:AllowanceTotalAmount').Text := TXRechnungHelper.AmountToStr(_Invoice.AllowanceTotalAmount);
        AddChild('ram:TaxBasisTotalAmount').Text := TXRechnungHelper.AmountToStr(_Invoice.TaxExclusiveAmount);
        with AddChild('ram:TaxTotalAmount') do
        begin
          Attributes['currencyID'] := _Invoice.TaxCurrencyCode;
          Text :=  TXRechnungHelper.AmountToStr(_Invoice.TaxAmountTotal);
        end;
        if _Invoice.PayableRoundingAmount <> 0.0 then
          AddChild('ram:RoundingAmount').Text := TXRechnungHelper.AmountToStr(_Invoice.PayableRoundingAmount);
        AddChild('ram:GrandTotalAmount').Text := TXRechnungHelper.AmountToStr(_Invoice.TaxInclusiveAmount);
        if _Invoice.PrepaidAmount <> 0.0 then
          AddChild('ram:TotalPrepaidAmount').Text := TXRechnungHelper.AmountToStr(_Invoice.PrepaidAmount);
        AddChild('ram:DuePayableAmount').Text := TXRechnungHelper.AmountToStr(_Invoice.PayableAmount);
      end;
      for i := 0 to _Invoice.PrecedingInvoiceReferences.Count-1 do
      with AddChild('ram:InvoiceReferencedDocument') do
      begin
        AddChild('ram:IssuerAssignedID').Text := _Invoice.PrecedingInvoiceReferences[i].ID;
        if _Invoice.PrecedingInvoiceReferences[i].IssueDate > 0 then
        with AddChild('ram:FormattedIssueDateTime').AddChild('qdt:DateTimeString') do
        begin
          Attributes['format'] := '102';
          Text := TXRechnungHelper.DateToStrUNCEFACTFormat(_Invoice.PrecedingInvoiceReferences[i].IssueDate);
        end;
        //Factur-X 1.09 EN16931 erlaubt mehrere, das CII-D16B-Schema (KoSIT, Szenario XRechnung und EN16931)
        //aber nur eines; mehrere nur in EXTENDED
        if (_Profile <> ipZUGFeRDExtended) then
          break;
      end;
      if _Invoice.BuyerAccountingReference <> '' then
      with AddChild('ram:ReceivableSpecifiedTradeAccountingAccount') do
      begin
        AddChild('ram:ID').Text := _Invoice.BuyerAccountingReference;
      end;
    end;
  end;
  CoUninitialize;
end;

end.

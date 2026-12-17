{
Copyright (C) 2026 Landrix Software GmbH & Co. KG
Sven Harazim, info@landrix.de
Version 3.0.2

License
This file is not official part of the package XRechnung-for-Delphi.

This is provided as is, expressly without a warranty of any kind.
You use it at your own risc.
}

unit XRechnungUnit1;

interface

{$DEFINE USE_EDGE_BROWSER}

//https://valitool.org/
{.$DEFINE USE_Valitool}
{.$DEFINE USE_Landrix_Valitool}

uses
  Winapi.Windows, Winapi.Messages, System.SysUtils, System.Variants,
  System.Classes,System.IOUtils,System.Win.COMObj,System.UITypes,System.StrUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs,
  Vcl.StdCtrls,Winapi.ShellApi,Winapi.ShlObj,WinApi.ActiveX
  ,Vcl.OleCtrls, SHDocVw, Vcl.ExtCtrls, Vcl.ComCtrls
  ,Xml.xmldom,Xml.XMLDoc,Xml.XMLIntf,Xml.XMLSchema
  {$IFDEF USE_EDGE_BROWSER}
  //https://www.nuget.org/packages/Microsoft.Web.WebView2
  ,Winapi.WebView2, Vcl.Edge
  {$ENDIF}
  {$IFDEF USE_Landrix_Valitool}
  ,LandrixEInvoiceValidationClientInterface
  {$ENDIF}
  ,XRechnungUnit2TestCases
  ,intf.XRechnung, intf.Invoice
  ,intf.XRechnungValidationHelperJava
  ;

{$IFDEF USE_Valitool}
  //Datei Valitool.inc mit
  //const Valitool_LICENSE = '...........';
  {$include Valitool.inc}
{$ENDIF}
{$IFDEF USE_Landrix_Valitool}
  {$include landrix-valitool.inc}
{$ENDIF}


type
  TForm1 = class(TForm)
    btCreateInvoice: TButton;
    Memo2: TMemo;
    Memo3: TMemo;
    rbPaymentTerms: TRadioGroup;
    cbAllowanceCharges: TCheckBox;
    Label3: TLabel;
    cbPrepaidAmount: TCheckBox;
    cbAttachments: TCheckBox;
    cbDeliveriyInf: TCheckBox;
    rbFormatVersion: TRadioGroup;
    Button2: TButton;
    Button3: TButton;
    Button5: TButton;
    Button6: TButton;
    PageControl1: TPageControl;
    TabSheet1: TTabSheet;
    TabSheet2: TTabSheet;
    TabSheet3: TTabSheet;
    Button9: TButton;
    ListBox1: TListBox;
    cbValidateWithJava: TCheckBox;
    Button1: TButton;
    cbVisualizeWithJava: TCheckBox;
    TabSheet4: TTabSheet;
    Panel1: TPanel;
    Button4: TButton;
    Button7: TButton;
    cbValidateWithExtern: TCheckBox;
    procedure btCreateInvoiceClick(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure Button2Click(Sender: TObject);
    procedure Button3Click(Sender: TObject);
    procedure Button5Click(Sender: TObject);
    procedure Button6Click(Sender: TObject);
    procedure Button9Click(Sender: TObject);
    procedure Button1Click(Sender: TObject);
    procedure Button4Click(Sender: TObject);
    procedure Button7Click(Sender: TObject);
  private
    WebBrowserContentFilename : String;
    WebBrowserContentFilenameHtml : String;
    WebBrowserContentFilenamePdf : String;
    WebBrowserContentFilenameValitoolPdf : String;
    procedure Generate(inv : TInvoice; _EndpointTestfall : Boolean = false);
  private
    {$IFNDEF USE_EDGE_BROWSER}
    WebBrowser2: TWebBrowser;
    {$ELSE}
    EdgeBrowser1: TEdgeBrowser;
    EdgeBrowser2: TEdgeBrowser;
    EdgeBrowser3: TEdgeBrowser;
    EdgeBrowser4: TEdgeBrowser;
    {$IFEND}
    procedure ClearBrowser;
    procedure ShowFileInBrowser(const _Filename : String; _BrowserIdx : Integer);
    procedure ShowXMLAsHtml(_Content : String);
    procedure ShowPeppolXMLAsHtml(_Content : String);
    procedure ShowXMLAsPdf(_Content : String);
    procedure ShowXMLAsHtmlMustang(_Filename : String);
    procedure ShowXMLAsPdfMustang(_Filename : String);
  public
    ValidXMLExamplesPath : String;
    DistributionBasePath : String;
    JavaRuntimeEnvironmentPath : String;
    ValidatorLibPath : String;
    ValidatorConfigurationPath : String;
    ValidatorPeppolConfigurationPath : String;
    VisualizationLibPath : String;
    PeppolVisualizationLibPath : String;
    SaxonLibPath : String;
    FopLibPath : String;
    MustangLibPath : String;
  end;

var
  Form1: TForm1;

implementation

{$R *.dfm}

procedure TForm1.FormCreate(Sender: TObject);
begin
  DistributionBasePath := ExtractFileDir(Application.ExeName);
  DistributionBasePath := ExtractFileDir(DistributionBasePath);
  DistributionBasePath := ExtractFileDir(DistributionBasePath);
  ValidXMLExamplesPath := ExtractFileDir(DistributionBasePath)+PathDelim+'ValidXMLExamples'+PathDelim;
  DistributionBasePath := ExtractFileDir(DistributionBasePath)+PathDelim+'Distribution'+PathDelim;
  JavaRuntimeEnvironmentPath := DistributionBasePath +'java'+PathDelim;
  ValidatorLibPath := DistributionBasePath +'validator'+PathDelim;
  ValidatorConfigurationPath := DistributionBasePath +'validator-configuration30x'+PathDelim;
  ValidatorPeppolConfigurationPath := DistributionBasePath +'validator-configuration-bis'+PathDelim;
  VisualizationLibPath := DistributionBasePath +'visualization30x'+PathDelim;
  PeppolVisualizationLibPath := DistributionBasePath +'visualization-bis'+PathDelim;
  SaxonLibPath := DistributionBasePath + 'saxon'+PathDelim;
  FopLibPath := DistributionBasePath + 'apache-fop'+PathDelim;
  MustangLibPath := DistributionBasePath + 'mustangproject'+PathDelim;

  ForceDirectories(ValidXMLExamplesPath);

  Left := 50;
  Top := 50;
  Width := Screen.WorkAreaWidth-100;
  Height := Screen.WorkAreaHeight-100;
  PageControl1.ActivePageIndex := 0;

  WebBrowserContentFilename := ExtractFilePath(Application.ExeName)+'content.html';
  WebBrowserContentFilenameHtml := ExtractFilePath(Application.ExeName)+'content2.html';
  WebBrowserContentFilenamePdf := ExtractFilePath(Application.ExeName)+'content.pdf';
  WebBrowserContentFilenameValitoolPdf := ExtractFilePath(Application.ExeName)+'content2.pdf';

  {$IFNDEF USE_EDGE_BROWSER}
  WebBrowser2 := TWebBrowser.Create(Self);
  WebBrowser2.SetParentComponent(TabSheet1);
  WebBrowser2.Align := alClient;
  TabSheet2.TabVisible := false;
  TabSheet3.TabVisible := false;
  MessageDlg('Fuer vollen Browsersupport bitte Edge nutzen: USE_EDGE_BROWSER', mtWarning, [mbOK], 0);
  {$ELSE}
  if not FileExists(ExtractFilePath(Application.ExeName)+'WebView2Loader.dll') then
    MessageDlg('WebView2Loader.dll nicht gefunden, Edge-Browser nicht nutzbar!'+#10+
               'https://www.nuget.org/packages/Microsoft.Web.WebView2', mtError, [mbOK], 0);
  EdgeBrowser1 := TEdgeBrowser.Create(Self);
  EdgeBrowser1.Name := 'EdgeBrowser1';
  EdgeBrowser1.SetParentComponent(TabSheet1);
  EdgeBrowser1.Align := alClient;
  EdgeBrowser2 := TEdgeBrowser.Create(Self);
  EdgeBrowser2.Name := 'EdgeBrowser2';
  EdgeBrowser2.SetParentComponent(TabSheet2);
  EdgeBrowser2.Align := alClient;
  EdgeBrowser3 := TEdgeBrowser.Create(Self);
  EdgeBrowser3.Name := 'EdgeBrowser3';
  EdgeBrowser3.SetParentComponent(TabSheet3);
  EdgeBrowser3.Align := alClient;
  EdgeBrowser4 := TEdgeBrowser.Create(Self);
  EdgeBrowser4.Name := 'EdgeBrowser4';
  EdgeBrowser4.SetParentComponent(TabSheet4);
  EdgeBrowser4.Align := alClient;
  {$IFEND}

  {$IFDEF USE_Valitool}
  cbValidateWithExtern.Enabled := true;
  {$ENDIF}
  {$IFDEF USE_Landrix_Valitool}
  cbValidateWithExtern.Enabled := true;
  cbValidateWithJava.Checked := false;
  cbVisualizeWithJava.Checked := false;
  {$ENDIF}
end;

procedure TForm1.Button1Click(Sender: TObject);
var
  inv : TInvoice;
  {$IFDEF USE_Valitool}
  cmdOutput : String;
  {$ENDIF}
begin
  inv := TInvoice.Create;
  TInvoiceTestCases.Kleinunternehmerregelung(inv);//Kleinunternehmerregelung
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'Kleinunternehmerregelung-ubl-30x.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'Kleinunternehmerregelung-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'Kleinunternehmerregelung-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'Kleinunternehmerregelung-cii-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'Kleinunternehmerregelung-ubl-peppol.xml');
  inv.Free;

  inv := TInvoice.Create;
  TInvoiceTestCases.Paragr13b(inv);//Paragr13b UStG
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'Paragr13b-ubl-30x.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'Paragr13b-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'Paragr13b-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'Paragr13b-cii-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'Paragr13b-ubl-peppol.xml');
  inv.Free;

  inv := TInvoice.Create;
  TInvoiceTestCases.Austauschteilesteuer(inv);//Austauschteilesteuer
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'Austauschteilesteuer-ubl-30x.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'Austauschteilesteuer-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'Austauschteilesteuer-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'Austauschteilesteuer-cii-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'Austauschteilesteuer-ubl-peppol.xml');
  inv.Free;

  inv := TInvoice.Create;
  TInvoiceTestCases.Differenzbesteuerung(inv);//Differenzbesteuerung
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'Differenzbesteuerung-ubl-30x.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'Differenzbesteuerung-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'Differenzbesteuerung-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'Differenzbesteuerung-cii-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'Differenzbesteuerung-ubl-peppol.xml');
  inv.Free;

  inv := TInvoice.Create;
  TInvoiceTestCases.TitelPositionsgruppen(inv);//Titel/Positionsgruppen
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'TitelPositionsgruppen-ubl-30x.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'TitelPositionsgruppen-ciiextended-25.xml');
  //Unterpositionen gibt es in CII nur im Profil EXTENDED, nicht in XRechnung CII
  //TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'TitelPositionsgruppen-cii-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'TitelPositionsgruppen-ubl-peppol.xml');
  inv.Free;

  inv := TInvoice.Create;
  TInvoiceTestCases.Gutschrift(inv);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'Gutschrift-ubl-30x.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'Gutschrift-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'Gutschrift-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'Gutschrift-cii-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'Gutschrift-ubl-peppol.xml');
  inv.Free;

  inv := TInvoice.Create;
  TInvoiceTestCases.Rechnungskorrektur(inv);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'Rechnungskorrektur-ubl-30x.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'Rechnungskorrektur-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'Rechnungskorrektur-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'Rechnungskorrektur-cii-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'Rechnungskorrektur-ubl-peppol.xml');
  inv.Free;

  inv := TInvoice.Create;
  TInvoiceTestCases.MinimalbeispielB2BOhneLeitwegID(inv);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'MinimalbeispielB2BOhneLeitwegID-ubl-30x.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'MinimalbeispielB2BOhneLeitwegID-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'MinimalbeispielB2BOhneLeitwegID-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'MinimalbeispielB2BOhneLeitwegID-cii-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'MinimalbeispielB2BOhneLeitwegID-ubl-peppol.xml');
  inv.Free;

  inv := TInvoice.Create;
  TInvoiceTestCases.PreiseinheitGroesser1(inv);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'PreiseinheitGroesser1-ubl-30x.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'PreiseinheitGroesser1-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'PreiseinheitGroesser1-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'PreiseinheitGroesser1-cii-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'PreiseinheitGroesser1-ubl-peppol.xml');
  inv.Free;

  inv := TInvoice.Create;
  TInvoiceTestCases.Lastschrift(inv);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'Lastschrift-ubl-30x.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'Lastschrift-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'Lastschrift-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'Lastschrift-cii-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'Lastschrift-ubl-peppol.xml');
  inv.Free;

  inv := TInvoice.Create;
  TInvoiceTestCases.InnergemeinschaftlicheLieferungEUohneMehrwertsteuer(inv);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'LieferungEUohneMehrwertsteuer-ubl-30x.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'LieferungEUohneMehrwertsteuer-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'LieferungEUohneMehrwertsteuer-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'LieferungEUohneMehrwertsteuer-cii-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'LieferungEUohneMehrwertsteuer-ubl-peppol.xml');
  inv.Free;

  inv := TInvoice.Create;
  TInvoiceTestCases.PayPalOderAndereOnlinezahlungsdienstleister(inv);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'PayPal-ubl-30x.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'PayPal-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'PayPal-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'PayPal-cii-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'PayPal-ubl-peppol.xml');
  inv.Free;

  inv := TInvoice.Create;
  TInvoiceTestCases.Kreditkarte(inv);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'Kreditkarte-ubl-30x.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'Kreditkarte-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'Kreditkarte-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'Kreditkarte-cii-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'Kreditkarte-ubl-peppol.xml');
  inv.Free;

  inv := TInvoice.Create;
  TInvoiceTestCases.LeistungszeitraumJePosition(inv);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'LeistungszeitraumJePosition-ubl-30x.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'LeistungszeitraumJePosition-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'LeistungszeitraumJePosition-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'LeistungszeitraumJePosition-cii-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'LeistungszeitraumJePosition-ubl-peppol.xml');
  inv.Free;

  inv := TInvoice.Create;
  TInvoiceTestCases.Gesamtbeispiel(inv,0,false,false,false,false);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'Gesamtbeispiel-ubl-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'Gesamtbeispiel-ubl-peppol.xml');
  inv.Free;
  inv := TInvoice.Create; //CII-Varianten mit den Einschraenkungen der CII-Syntaxbindung
  TInvoiceTestCases.Gesamtbeispiel(inv,0,false,false,false,false,true);
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'Gesamtbeispiel-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'Gesamtbeispiel-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'Gesamtbeispiel-cii-30x.xml');
  inv.Free;

  inv := TInvoice.Create;
  TInvoiceTestCases.Gesamtbeispiel(inv,1,false,false,false,false);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'Gesamtbeispiel-Nettoziel-ubl-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'Gesamtbeispiel-Nettoziel-ubl-peppol.xml');
  inv.Free;
  inv := TInvoice.Create; //CII-Varianten mit den Einschraenkungen der CII-Syntaxbindung
  TInvoiceTestCases.Gesamtbeispiel(inv,1,false,false,false,false,true);
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'Gesamtbeispiel-Nettoziel-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'Gesamtbeispiel-Nettoziel-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'Gesamtbeispiel-Nettoziel-cii-30x.xml');
  inv.Free;

  inv := TInvoice.Create;
  TInvoiceTestCases.Gesamtbeispiel(inv,2,false,false,false,false);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'Gesamtbeispiel-Skonto1-ubl-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'Gesamtbeispiel-Skonto1-ubl-peppol.xml');
  inv.Free;
  inv := TInvoice.Create; //CII-Varianten mit den Einschraenkungen der CII-Syntaxbindung
  TInvoiceTestCases.Gesamtbeispiel(inv,2,false,false,false,false,true);
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'Gesamtbeispiel-Skonto1-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'Gesamtbeispiel-Skonto1-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'Gesamtbeispiel-Skonto1-cii-30x.xml');
  inv.Free;

  inv := TInvoice.Create;
  TInvoiceTestCases.Gesamtbeispiel(inv,3,false,false,false,false);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'Gesamtbeispiel-Skonto2-ubl-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'Gesamtbeispiel-Skonto2-ubl-peppol.xml');
  inv.Free;
  inv := TInvoice.Create; //CII-Varianten mit den Einschraenkungen der CII-Syntaxbindung
  TInvoiceTestCases.Gesamtbeispiel(inv,3,false,false,false,false,true);
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'Gesamtbeispiel-Skonto2-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'Gesamtbeispiel-Skonto2-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'Gesamtbeispiel-Skonto2-cii-30x.xml');
  inv.Free;

  inv := TInvoice.Create;
  TInvoiceTestCases.Gesamtbeispiel(inv,0,true,true,true,true);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'Gesamtbeispiel-Alles-ubl-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'Gesamtbeispiel-Alles-ubl-peppol.xml');
  inv.Free;
  inv := TInvoice.Create; //CII-Varianten mit den Einschraenkungen der CII-Syntaxbindung
  TInvoiceTestCases.Gesamtbeispiel(inv,0,true,true,true,true,true);
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'Gesamtbeispiel-Alles-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'Gesamtbeispiel-Alles-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'Gesamtbeispiel-Alles-cii-30x.xml');
  inv.Free;

  inv := TInvoice.Create;
  TInvoiceTestCases.Gesamtbeispiel(inv,3,true,true,true,true);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'Gesamtbeispiel-Alles-Skonto2-ubl-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'Gesamtbeispiel-Alles-Skonto2-ubl-peppol.xml');
  inv.Free;
  inv := TInvoice.Create; //CII-Varianten mit den Einschraenkungen der CII-Syntaxbindung
  TInvoiceTestCases.Gesamtbeispiel(inv,3,true,true,true,true,true);
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'Gesamtbeispiel-Alles-Skonto2-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'Gesamtbeispiel-Alles-Skonto2-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'Gesamtbeispiel-Alles-Skonto2-cii-30x.xml');
  inv.Free;

  inv := TInvoice.Create;
  TInvoiceTestCases.VierNachkommastellen(inv);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'Vier-Nachkommastellen-ubl-30x.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'Vier-Nachkommastellen-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'Vier-Nachkommastellen-ciiextended-25.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'Vier-Nachkommastellen-ubl-peppol.xml');
  inv.Free;
  inv := TInvoice.Create;
  TInvoiceTestCases.VierNachkommastellen(inv);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'Vier-Nachkommastellen-cii-30x.xml');
  inv.Free;

  inv := TInvoice.Create;
  TInvoiceTestCases.BasismengeNachkommastellen(inv);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'Basismenge-Nachkommastellen-ubl-30x.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'Basismenge-Nachkommastellen-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'Basismenge-Nachkommastellen-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'Basismenge-Nachkommastellen-cii-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'Basismenge-Nachkommastellen-ubl-peppol.xml');
  inv.Free;

  inv := TInvoice.Create;
  TInvoiceTestCases.MengeEinzelpreisNachkommastellen(inv);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'Menge-Einzelpreis-Nachkommastellen-ubl-30x.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'Menge-Einzelpreis-Nachkommastellen-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'Menge-Einzelpreis-Nachkommastellen-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'Menge-Einzelpreis-Nachkommastellen-cii-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'Menge-Einzelpreis-Nachkommastellen-ubl-peppol.xml');
  inv.Free;

  //Lieferschein je Position gibt es nur in EXTENDED; die EN16931-Datei zeigt,
  //dass die Angaben dort weggelassen werden
  inv := TInvoice.Create;
  TInvoiceTestCases.SammelrechnungLieferscheineJePosition(inv);
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'SammelrechnungLieferscheine-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'SammelrechnungLieferscheine-ciiEN16931-25.xml');
  inv.Free;

  //Untertypen der Positionen (GROUP ohne Steuer, INFORMATION) gibt es nur in EXTENDED
  inv := TInvoice.Create;
  TInvoiceTestCases.TitelPositionsgruppenExtended(inv);
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'TitelPositionsgruppenExtended-ciiextended-25.xml');
  inv.Free;

  //Unterpositionen ueber drei Ebenen mit negativer Differenzzeile; XRechnung CII
  //und ZUGFeRD EN16931 kennen keine Unterpositionen
  inv := TInvoice.Create;
  TInvoiceTestCases.UnterpositionenMehrstufig(inv);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'UnterpositionenMehrstufig-ubl-30x.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'UnterpositionenMehrstufig-ciiextended-25.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'UnterpositionenMehrstufig-ubl-peppol.xml');
  inv.Free;

  //Rohstoffzuschlaege (Kupfer, Messing, Silber) als Positionszuschlag mit
  //Berechnungsgrundlage als Artikelattribut
  inv := TInvoice.Create;
  TInvoiceTestCases.Metallzuschlag(inv);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'Metallzuschlag-ubl-30x.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'Metallzuschlag-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'Metallzuschlag-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'Metallzuschlag-cii-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'Metallzuschlag-ubl-peppol.xml');
  inv.Free;

  //BG-10 abweichender Zahlungsempfaenger (Factoring)
  inv := TInvoice.Create;
  TInvoiceTestCases.Zahlungsempfaenger(inv);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'Zahlungsempfaenger-ubl-30x.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'Zahlungsempfaenger-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'Zahlungsempfaenger-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'Zahlungsempfaenger-cii-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'Zahlungsempfaenger-ubl-peppol.xml');
  inv.Free;

  //BT-71 Lieferort-Kennung ohne Schema
  inv := TInvoice.Create;
  TInvoiceTestCases.LieferortOhneSchema(inv);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'LieferortOhneSchema-ubl-30x.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'LieferortOhneSchema-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'LieferortOhneSchema-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'LieferortOhneSchema-cii-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'LieferortOhneSchema-ubl-peppol.xml');
  inv.Free;

  //BG-6 ohne Telefon und E-Mail - unter XRechnung Pflicht (BR-DE-6/7), daher nur ZUGFeRD und Peppol
  inv := TInvoice.Create;
  TInvoiceTestCases.KontaktVerkaeuferOhneTelefonEmail(inv);
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'KontaktVerkaeuferOhneTelefonEmail-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'KontaktVerkaeuferOhneTelefonEmail-ciiextended-25.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'KontaktVerkaeuferOhneTelefonEmail-ubl-peppol.xml');
  inv.Free;

  //BT-130/BT-150 Mengeneinheiten ausserhalb von TInvoiceUnitCode (E48, XBX)
  inv := TInvoice.Create;
  TInvoiceTestCases.MengeneinheitAlsText(inv);
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UBL,ValidXMLExamplesPath+'MengeneinheitAlsText-ubl-30x.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDEN16931Version_250,ValidXMLExamplesPath+'MengeneinheitAlsText-ciiEN16931-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,ZUGFeRDExtendedVersion_250,ValidXMLExamplesPath+'MengeneinheitAlsText-ciiextended-25.xml');
  TXRechnungInvoiceAdapter.SaveToFile(inv,XRechnungVersion_30x_UNCEFACT,ValidXMLExamplesPath+'MengeneinheitAlsText-cii-30x.xml');
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
  inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
  inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
  TXRechnungInvoiceAdapter.SaveToFile(inv,PeppolBillingVersion_30,ValidXMLExamplesPath+'MengeneinheitAlsText-ubl-peppol.xml');
  inv.Free;

  {$IFDEF USE_Valitool}
  Memo3.Clear;

  GetXRechnungValidationHelperJava.SetJavaRuntimeEnvironmentPath(JavaRuntimeEnvironmentPath)
      .SetValitoolPath(DistributionBasePath+'valitool\')
      .SetValitoolLicense(Valitool_LICENSE)
      .ValitoolValidateDirectory(ValidXMLExamplesPath,cmdoutput);

  Memo3.Lines.Append(cmdoutput);
  {$ENDIF}
end;

procedure TForm1.Button2Click(Sender: TObject);
var
  inv : TInvoice;
  version : TXRechnungVersion;
  error : String;
  od : TOpenDialog;
  xml,xmltest : String;
begin
  inv := TInvoice.Create;
  od := TOpenDialog.Create(nil);
  try
    od.Filter := 'XML-Dateien|*.xml';
    od.FilterIndex := 0;
    od.DefaultExt := '*.xml';
    if not od.Execute then
      exit;
    if not TXRechnungInvoiceAdapter.LoadFromFile(inv, od.FileName,error) then
      memo3.Lines.Text := error
    else
    if (MessageDlg('Eingelesen'+#10+'Soll die Eingabedatei mit der Bibliothek-Ausgabedatei verglichen werden?', mtConfirmation, [mbYes, mbNo], 0) = mrYes) then
    begin
      version := TXRechnungValidationHelper.GetXRechnungVersion(od.FileName);
      if version = XRechnungVersion_Unknown then
      begin
        MessageDlg('Unbekannte ZUGFeRD-Version', mtError, [mbOK], 0);
        exit;
      end;
      if version = XRechnungVersion_2x_ReadingOnly then
      begin
        //aeltere Versionen koennen gelesen, aber nicht mehr geschrieben werden,
        //ein Vergleich mit der Ausgabedatei ist daher nicht moeglich
        MessageDlg('Eingelesen als aeltere EN16931-Version, ein Vergleich ist nicht moeglich', mtInformation, [mbOK], 0);
        exit;
      end;

      xml := TFile.ReadAllText(od.FileName,TEncoding.UTF8);
      TXRechnungInvoiceAdapter.SaveToXMLStr(inv,version,xmltest);
      if not SameStr(xml,xmltest) then
      begin
        TFile.WriteAllText(ExtractFilePath(Application.ExeName)+'xrechnung_original.xml',xml,TEncoding.UTF8);
        TFile.WriteAllText(ExtractFilePath(Application.ExeName)+'xrechnung_test.xml',xmltest,TEncoding.UTF8);
        if MessageDlg('Testrechnung unterscheidet sich vom Original.'+#10+'Im Explorer anzeigen?', mtError, [mbYes,mbNo], 0) = mrYes then
          ShellExecuteW(0,'open','EXPLORER.EXE',PChar('/select,'+ExtractFilePath(Application.ExeName)+'xrechnung_original.xml'),'%SystemRoot%',SW_SHOWNORMAL);
      end;
    end;

    //Lesen von zusaetzlichen ZUGFeRD-Daten, die nicht im XRechnungs-Profil enthalten sind
    //Setzt Compilerschalter $DEFINE ZUGFeRD_Support in intf.XRechnung.pas voraus
    //invAdditionalData enthaelt als Ergebnis die komplette ZUGFeRD-Rechnung fuer eigene
    //Auswertungen
    //var invAdditionalData : TZUGFeRDAdditionalContent := TZUGFeRDAdditionalContent.Create;
    //try
    //  if not TXRechnungInvoiceAdapter.LoadFromFile(inv, od.FileName,error,invAdditionalData) then
    //    memo3.Lines.Text := error
    //  else
    //    ShowMessage('Eingelesen');
    //finally
    //  invAdditionalData.Free;
    //end;
  finally
    od.Free;
    inv.Free;
  end;
end;

procedure TForm1.Button3Click(Sender: TObject);
var
  od : TOpenDialog;
  cmdoutput,xmlresult,htmlresult : String;
  {$IFDEF USE_Valitool}
  pdfresult : TMemoryStream;
  xml : String;
  {$ENDIF}
  {$IFDEF USE_Landrix_Valitool}
  pdfresult : TMemoryStream;
  xml : String;
  {$ENDIF}
begin
  ClearBrowser;

  od := TOpenDialog.Create(nil);
  try
    if not od.Execute then
      exit;

    {$IFNDEF USE_Landrix_Valitool}
    case TXRechnungValidationHelper.GetXRechnungVersion(od.FileName) of

      XRechnungVersion_30x_UBL,
      XRechnungVersion_30x_UNCEFACT :
        GetXRechnungValidationHelperJava.SetJavaRuntimeEnvironmentPath(JavaRuntimeEnvironmentPath)
            .SetValidatorLibPath(ValidatorLibPath)
            .SetValidatorConfigurationPath(ValidatorConfigurationPath)
            .ValidateFile(od.FileName,cmdoutput,xmlresult,htmlresult);

      ZUGFeRDExtendedVersion_250,
      ZUGFeRDEN16931Version_250 :
        GetXRechnungValidationHelperJava.SetJavaRuntimeEnvironmentPath(JavaRuntimeEnvironmentPath)
            .SetValidatorLibPath(ValidatorLibPath)
            .SetValidatorConfigurationPath(DistributionBasePath+'validator-configuration-zugferd'+PathDelim)
            .ValidateFile(od.FileName,cmdoutput,xmlresult,htmlresult);

      PeppolBillingVersion_30 :
        GetXRechnungValidationHelperJava.SetJavaRuntimeEnvironmentPath(JavaRuntimeEnvironmentPath)
            .SetValidatorLibPath(ValidatorLibPath)
            .SetValidatorConfigurationPath(ValidatorPeppolConfigurationPath)
            .ValidateFile(od.FileName,cmdoutput,xmlresult,htmlresult);
      else
      begin
        MessageDlg('Keine passenden Version gefunden.', mtError, [mbOK], 0);
        exit;
      end;
    end;

    Memo3.Lines.Append(cmdoutput);

    if htmlresult = '' then
      htmlresult := '<html><body>Validation nicht erfolgreich. Siehe Verzeichnis ./Distribution/Read.Me</body></html>';
    TFile.WriteAllText(WebBrowserContentFilename,htmlresult,TEncoding.UTF8);
    ShowFileInBrowser(WebBrowserContentFilename,1);
    {$ENDIF}

    {$IFDEF USE_Valitool}
    xml := TFile.ReadAllText(od.FileName,TEncoding.UTF8);
    GetXRechnungValidationHelperJava.SetJavaRuntimeEnvironmentPath(JavaRuntimeEnvironmentPath)
        .SetValitoolPath(DistributionBasePath+'valitool\')
        .SetValitoolLicense(Valitool_LICENSE)
        .ValitoolValidate(xml,cmdoutput,xmlresult,pdfresult);

    Memo3.Lines.Append(cmdoutput);

    if pdfresult <> nil then
    begin
      pdfresult.SaveToFile(WebBrowserContentFilenameValitoolPdf);
      pdfresult.Free;
      ShowFileInBrowser(WebBrowserContentFilenameValitoolPdf,4);
    end;
    {$ENDIF}
    {$IFDEF USE_Landrix_Valitool}
    if cbValidateWithExtern.Checked and cbValidateWithExtern.Enabled then
    begin

      var lValidationResult : TMemoryStream;
      var lClient : TLandrixEInvoiceValidationClient;
      var tmpFilename : String := TPath.GetTempFileName;
      var hstrl :TStringList := TStringList.Create;

      xml := TFile.ReadAllText(od.FileName,TEncoding.UTF8);

      LClient := TLandrixEInvoiceValidationClient.Create(LANDRIX_VALITOOL_LICENSE,LANDRIX_VALIDATOR_URL);
      try
        hstrl.Text := xml;
        hstrl.WriteBOM := false;
        hstrl.SaveToFile(tmpFilename,TEncoding.UTF8);

        if lClient.ValidateEInvoice(tmpFilename,'',lValidationResult) then
        try
          var pck : TLandrixEInvoiceValidationPackage := TLandrixEInvoiceValidationPackage.Create;
          if pck.GetPdfResult(lValidationResult,pdfresult) then
          begin
            if pdfresult <> nil then
            begin
              pdfresult.SaveToFile(WebBrowserContentFilenameValitoolPdf);
              pdfresult.Free;
              ShowFileInBrowser(WebBrowserContentFilenameValitoolPdf,4);
            end;
          end;
          pck.Free;

        finally
          DeleteFile(tmpFilename);
          lValidationResult.Free;
        end
      finally
        lClient.Free;
      end;
    end;
    {$ENDIF}
  finally
    od.Free;
  end;
end;

procedure TForm1.Button4Click(Sender: TObject);
var
  sd : TSaveDialog;
begin
  sd := TSaveDialog.Create(self);
  try
    sd.FileName := 'ZUGFeRD.pdf';
    if not sd.Execute then
      exit;
    TFile.Copy(WebBrowserContentFilenamePdf,sd.FileName);
    ShellExecuteW(0,'open','EXPLORER.EXE',PChar('/select,'+sd.FileName),'%SystemRoot%',SW_SHOWNORMAL);
  finally
    sd.Free;
  end;
end;

procedure TForm1.btCreateInvoiceClick(Sender: TObject);
var
  inv : TInvoice;
begin
  ClearBrowser;
  Memo2.Clear;
  Memo3.Clear;

  inv := TInvoice.Create;
  try
    TInvoiceTestCases.Gesamtbeispiel(inv,rbPaymentTerms.ItemIndex,
                          cbAllowanceCharges.Checked,
                          cbPrepaidAmount.Checked,
                          cbAttachments.Checked,
                          cbDeliveriyInf.Checked,
                          rbFormatVersion.ItemIndex = 1);

    Generate(inv);

  finally
    inv.Free;
  end;
end;

procedure TForm1.Button5Click(Sender: TObject);
var
  od : TOpenDialog;
  cmdoutput,htmlresult : String;
begin
  ClearBrowser;

  od := TOpenDialog.Create(nil);
  try
    if not od.Execute then
      exit;

    //Peppol-Rechnungen bekommen das OpenPEPPOL-Stylesheet, alles andere die KoSIT-Visualisierung
    if TXRechnungValidationHelper.GetXRechnungVersion(od.FileName) = PeppolBillingVersion_30 then
      GetXRechnungValidationHelperJava.SetJavaRuntimeEnvironmentPath(JavaRuntimeEnvironmentPath)
          .SetSaxonLibPath(SaxonLibPath)
          .SetPeppolVisualizationLibPath(PeppolVisualizationLibPath)
          .PeppolVisualizeFile(od.FileName,cmdoutput,htmlresult)
    else
      GetXRechnungValidationHelperJava.SetJavaRuntimeEnvironmentPath(JavaRuntimeEnvironmentPath)
          .SetSaxonLibPath(SaxonLibPath)
          .SetVisualizationLibPath(VisualizationLibPath)
          .VisualizeFile(od.FileName,cmdoutput,htmlresult);

    Memo3.Lines.Append(cmdoutput);

    if htmlresult = '' then
      htmlresult := '<html><body>Visualisierung nicht erfolgreich. Siehe Verzeichnis ./Distribution/Read.Me</body></html>';
    TFile.WriteAllText(WebBrowserContentFilename,htmlresult,TEncoding.UTF8);
    ShowFileInBrowser(WebBrowserContentFilename,1);
  finally
    od.Free;
  end;
end;

procedure TForm1.Button6Click(Sender: TObject);
var
  od : TOpenDialog;
  cmdoutput : String;
  pdfresult : TMemoryStream;
begin
  ClearBrowser;

  od := TOpenDialog.Create(nil);
  try
    if not od.Execute then
      exit;

    GetXRechnungValidationHelperJava.SetJavaRuntimeEnvironmentPath(JavaRuntimeEnvironmentPath)
        .SetSaxonLibPath(SaxonLibPath)
        .SetVisualizationLibPath(VisualizationLibPath)
        .SetFopLibPath(FopLibPath)
        .VisualizeFileAsPdf(od.FileName,cmdoutput,pdfresult);

    Memo3.Lines.Append(cmdoutput);

    if pdfresult <> nil then
    begin
      pdfresult.SaveToFile(WebBrowserContentFilenamePdf);
      pdfresult.Free;
      ShowFileInBrowser(WebBrowserContentFilenamePdf,3);
    end else
    begin
      TFile.WriteAllText(WebBrowserContentFilename,'<html><body>Visualisierung nicht erfolgreich. Siehe Verzeichnis ./Distribution/Read.Me</body></html>',TEncoding.UTF8);
      ShowFileInBrowser(WebBrowserContentFilename,1);
    end;

  finally
    od.Free;
  end;
end;

procedure TForm1.Button7Click(Sender: TObject);
begin
  ShellExecute(0,'open',PChar(WebBrowserContentFilenamePdf),'','',SW_SHOWNORMAL);
end;

procedure TForm1.Button9Click(Sender: TObject);
var
  inv : TInvoice;
  endpointtestfall : Boolean;
begin
  if ListBox1.ItemIndex < 0 then
    exit;

  ClearBrowser;
  Memo2.Clear;
  Memo3.Clear;

  inv := TInvoice.Create;
  endpointtestfall := false;

  try
    case ListBox1.ItemIndex of
      0 : TInvoiceTestCases.Kleinunternehmerregelung(inv);//Kleinunternehmerregelung
      1 : TInvoiceTestCases.Paragr13b(inv);//Paragr13b UStG
      2 : TInvoiceTestCases.Austauschteilesteuer(inv);//Austauschteilesteuer
      3 : TInvoiceTestCases.Differenzbesteuerung(inv);//Differenzbesteuerung
      4 : TInvoiceTestCases.TitelPositionsgruppen(inv);//Titel/Positionsgruppen
      5 : TInvoiceTestCases.Gutschrift(inv);
      6 : TInvoiceTestCases.Rechnungskorrektur(inv);
      7 : TInvoiceTestCases.MinimalbeispielB2BOhneLeitwegID(inv);
      8 : TInvoiceTestCases.PreiseinheitGroesser1(inv);
      9 : TInvoiceTestCases.Lastschrift(inv);
      10: TInvoiceTestCases.InnergemeinschaftlicheLieferungEUohneMehrwertsteuer(inv);
      11: TInvoiceTestCases.PayPalOderAndereOnlinezahlungsdienstleister(inv);
      12: TInvoiceTestCases.Kreditkarte(inv);
      13: TInvoiceTestCases.LeistungszeitraumJePosition(inv);
      14: TInvoiceTestCases.ThirdPartyPaymentBGDEX09(inv,cbAllowanceCharges.Checked);
      15: TInvoiceTestCases.VierNachkommastellen(inv);
      //Die Endpoint-Testfaelle setzen die elektronischen Adressen selbst,
      //Generate darf sie fuer Peppol nicht ueberschreiben
      16: begin
            TInvoiceTestCases.PeppolEndpointSchemeID(inv,'0088','0002');
            endpointtestfall := true;
          end;
      17: begin
            TInvoiceTestCases.PeppolEndpointSchemeID(inv,'EM','EM');
            endpointtestfall := true;
          end;
      18: begin
            TInvoiceTestCases.PeppolEndpointSchemeID(inv,'','');
            endpointtestfall := true;
          end;
      //Kennungen BT-29/BT-46, siehe UBL-SR-16, VD-Valitool-23 und CII-SR-450
      19: TInvoiceTestCases.PartyIdentifierGLN(inv,true,false,false); //nur Kreditor-/Debitor-Nr.
      20: TInvoiceTestCases.PartyIdentifierGLN(inv,false,true,true);  //GLN und Glaeubiger-ID (BT-90)
      21: TInvoiceTestCases.PartyIdentifierGLN(inv,true,true,false);  //Kennung und GLN
      22: TInvoiceTestCases.BasismengeNachkommastellen(inv);
      //Lieferschein je Position, wird nur in ZUGFeRD/Factur-X EXTENDED ausgegeben
      23: TInvoiceTestCases.SammelrechnungLieferscheineJePosition(inv);
      //Titel ohne Steuer und INFORMATION-Unterposition, nur ZUGFeRD/Factur-X EXTENDED
      24: TInvoiceTestCases.TitelPositionsgruppenExtended(inv);
      //Unterpositionen ueber drei Ebenen, nur XRechnung UBL, Peppol und ZUGFeRD/Factur-X EXTENDED
      25: TInvoiceTestCases.UnterpositionenMehrstufig(inv);
      //Rohstoffzuschlaege (Kupfer, Messing, Silber) als Positionszuschlag
      26: TInvoiceTestCases.Metallzuschlag(inv);
      //Menge und Einzelpreise mit mehr als 4 Nachkommastellen
      27: TInvoiceTestCases.MengeEinzelpreisNachkommastellen(inv);
      //BG-10 abweichender Zahlungsempfaenger (Factoring)
      28: TInvoiceTestCases.Zahlungsempfaenger(inv);
      //BT-71 Lieferort-Kennung ohne Schema
      29: TInvoiceTestCases.LieferortOhneSchema(inv);
      //BG-6 ohne Telefon und E-Mail (nur ZUGFeRD und Peppol gueltig)
      30: TInvoiceTestCases.KontaktVerkaeuferOhneTelefonEmail(inv);
      //BT-130/BT-150 Mengeneinheiten ausserhalb von TInvoiceUnitCode
      31: TInvoiceTestCases.MengeneinheitAlsText(inv);
      else ShowMessage('Hat einer was vergessen!');
    end;

    Generate(inv,endpointtestfall);

  finally
    inv.Free;
  end;
end;

procedure TForm1.Generate(inv: TInvoice; _EndpointTestfall : Boolean = false);
var
  xml,xmltest,cmdoutput,xmlresult,htmlresult,error : String;
  invtest : TInvoice;
  version : TXRechnungVersion;
  ec : Integer;
  {$IFDEF USE_Valitool}
  pdfresult : TMemoryStream;
  {$ENDIF}
  {$IFDEF USE_Landrix_Valitool}
  pdfresult : TMemoryStream;
  {$ENDIF}
begin
  Screen.Cursor := crHourglass;
  ClearBrowser;
  Memo3.Clear;

  try

    case rbFormatVersion.ItemIndex of
      0 : version := XRechnungVersion_30x_UBL;
      2 : version := ZUGFeRDExtendedVersion_250;
      3 : version := ZUGFeRDEN16931Version_250;
      4 : version := PeppolBillingVersion_30;
      else version := XRechnungVersion_30x_UNCEFACT;
    end;

    //die Endpoint-Testfaelle bringen ihre eigenen elektronischen Adressen mit
    if (version = PeppolBillingVersion_30) and (not _EndpointTestfall) then
    begin
      inv.AccountingSupplierParty.ElectronicAddressSellerBuyer := '4000001000012';
      inv.AccountingSupplierParty.ElectronicAddressSellerBuyerSchemeID := '0088';
      inv.AccountingCustomerParty.ElectronicAddressSellerBuyer := 'FR23342';
      inv.AccountingCustomerParty.ElectronicAddressSellerBuyerSchemeID := '0002';
    end;

    if not TXRechnungInvoiceAdapter.ConsistencyCheck(inv,version,ec) then
    begin
      //bei den Endpoint-Testfaellen ist die Ablehnung Teil des erwarteten Ergebnisses,
      //das Dokument wird zur Kontrolle der Ausgabe auf Wunsch trotzdem erzeugt
      if not _EndpointTestfall then
      begin
        MessageDlg('Die Rechnung enthaelt fuer das gewaehlte Format ungueltige Werte (ErrorCode '+
                   IntToStr(ec)+')', mtError, [mbOK], 0);
        exit;
      end;
      if MessageDlg('ConsistencyCheck abgelehnt (ErrorCode '+IntToStr(ec)+
                    '). Dokument trotzdem erzeugen?', mtConfirmation, [mbYes,mbNo], 0) <> mrYes then
        exit;
    end;

    case version of
    XRechnungVersion_30x_UBL :
    begin
      TXRechnungInvoiceAdapter.SaveToXMLStr(inv,version,xml);

      Memo2.Lines.Text := xml;

      if cbValidateWithJava.Checked then
      begin
        GetXRechnungValidationHelperJava.SetJavaRuntimeEnvironmentPath(JavaRuntimeEnvironmentPath)
            .SetValidatorLibPath(ValidatorLibPath)
            .SetValidatorConfigurationPath(ValidatorConfigurationPath)
            .Validate(xml,cmdoutput,xmlresult,htmlresult);

        Memo3.Lines.Append(cmdoutput);

        if htmlresult <> '' then
        begin
          if cbVisualizeWithJava.Checked then
          begin
            ShowXMLAsHtml(xml);
            ShowXMLAsPdf(xml);
          end;
        end else
          htmlresult := '<html><body>Validation nicht erfolgreich. Siehe Verzeichnis ./Distribution/Read.Me</body></html>';
        TFile.WriteAllText(WebBrowserContentFilename,htmlresult,TEncoding.UTF8);
        ShowFileInBrowser(WebBrowserContentFilename,1);
      end;

      invtest := TInvoice.Create;
      try
        TXRechnungInvoiceAdapter.LoadFromXMLStr(invtest,xml,error);
        if error <> '' then
          MessageDlg('error loading XRechnung'+#10+error, mtError, [mbOK], 0);

        TXRechnungInvoiceAdapter.SaveToXMLStr(invtest,version,xmltest);
        if not SameStr(xml,xmltest) then
        begin
          TFile.WriteAllText(ExtractFilePath(Application.ExeName)+'xrechnung_original.xml',xml,TEncoding.UTF8);
          TFile.WriteAllText(ExtractFilePath(Application.ExeName)+'xrechnung_test.xml',xmltest,TEncoding.UTF8);
          if MessageDlg('Testrechnung unterscheidet sich vom Original.'+#10+'Im Explorer anzeigen?', mtError, [mbYes,mbNo], 0) = mrYes then
            ShellExecuteW(0,'open','EXPLORER.EXE',PChar('/select,'+ExtractFilePath(Application.ExeName)+'xrechnung_original.xml'),'%SystemRoot%',SW_SHOWNORMAL);
        end;

      finally
        invtest.Free;
      end;

    end;
    XRechnungVersion_30x_UNCEFACT:
    begin
      TXRechnungInvoiceAdapter.SaveToXMLStr(inv,version,xml);

      Memo2.Lines.Text := xml;

      if cbValidateWithJava.Checked then
      begin
        GetXRechnungValidationHelperJava.SetJavaRuntimeEnvironmentPath(JavaRuntimeEnvironmentPath)
            .SetValidatorLibPath(ValidatorLibPath)
            .SetValidatorConfigurationPath(ValidatorConfigurationPath)
            .Validate(xml,cmdoutput,xmlresult,htmlresult);

        Memo3.Lines.Append(cmdoutput);

        if htmlresult <> '' then
        begin
          if cbVisualizeWithJava.Checked then
          begin
            ShowXMLAsHtml(xml);
            ShowXMLAsPdf(xml);
          end;
        end else
          htmlresult := '<html><body>Validation nicht erfolgreich. Siehe Verzeichnis ./Distribution/Read.Me</body></html>';
        TFile.WriteAllText(WebBrowserContentFilename,htmlresult,TEncoding.UTF8);
        ShowFileInBrowser(WebBrowserContentFilename,1);
      end;

      invtest := TInvoice.Create;
      try
        TXRechnungInvoiceAdapter.LoadFromXMLStr(invtest,xml,error);
        if error <> '' then
          MessageDlg('error loading XRechnung'+#10+error, mtError, [mbOK], 0);

        TXRechnungInvoiceAdapter.SaveToXMLStr(invtest,version,xmltest);
        if not SameStr(xml,xmltest) then
        begin
          TFile.WriteAllText(ExtractFilePath(Application.ExeName)+'xrechnung_original.xml',xml,TEncoding.UTF8);
          TFile.WriteAllText(ExtractFilePath(Application.ExeName)+'xrechnung_test.xml',xmltest,TEncoding.UTF8);
          if MessageDlg('Testrechnung unterscheidet sich vom Original.'+#10+'Im Explorer anzeigen?', mtError, [mbYes,mbNo], 0) = mrYes then
            ShellExecuteW(0,'open','EXPLORER.EXE',PChar('/select,'+ExtractFilePath(Application.ExeName)+'xrechnung_original.xml'),'%SystemRoot%',SW_SHOWNORMAL);
        end;

      finally
        invtest.Free;
      end;
    end;
    ZUGFeRDExtendedVersion_250:
    begin
      TXRechnungInvoiceAdapter.SaveToXMLStr(inv,version,xml);

      Memo2.Lines.Text := xml;

      if cbValidateWithJava.Checked then
      begin
        TXRechnungInvoiceAdapter.SaveToFile(inv,version,ExtractFilePath(Application.ExeName)+'ZUGFeRD-Extended.xml');

        GetXRechnungValidationHelperJava.SetJavaRuntimeEnvironmentPath(JavaRuntimeEnvironmentPath)
            .SetValidatorLibPath(ValidatorLibPath)
            .SetValidatorConfigurationPath(DistributionBasePath+'validator-configuration-zugferd'+PathDelim)
            .Validate(xml,cmdoutput,xmlresult,htmlresult);

        Memo3.Lines.Append(cmdoutput);

        if htmlresult <> '' then
        begin
          if cbVisualizeWithJava.Checked then
          begin
            ShowXMLAsHtmlMustang(ExtractFilePath(Application.ExeName)+'ZUGFeRD-Extended.xml');
            ShowXMLAsPdfMustang(ExtractFilePath(Application.ExeName)+'ZUGFeRD-Extended.xml');
          end;
        end else
          htmlresult := '<html><body>Validation nicht erfolgreich. Siehe Verzeichnis ./Distribution/Read.Me</body></html>';
        TFile.WriteAllText(WebBrowserContentFilename,htmlresult,TEncoding.UTF8);
        ShowFileInBrowser(WebBrowserContentFilename,1);
      end;

      invtest := TInvoice.Create;
      try
        TXRechnungInvoiceAdapter.LoadFromXMLStr(invtest,xml,error);
        if error <> '' then
          MessageDlg('error loading ZUGFeRD'+#10+error, mtError, [mbOK], 0);

        TXRechnungInvoiceAdapter.SaveToXMLStr(invtest,version,xmltest);
        if not SameStr(xml,xmltest) then
        begin
          TFile.WriteAllText(ExtractFilePath(Application.ExeName)+'zugferd_original.xml',xml,TEncoding.UTF8);
          TFile.WriteAllText(ExtractFilePath(Application.ExeName)+'zugferd_test.xml',xmltest,TEncoding.UTF8);
          if MessageDlg('Testrechnung unterscheidet sich vom Original.'+#10+'Im Explorer anzeigen?', mtError, [mbYes,mbNo], 0) = mrYes then
            ShellExecuteW(0,'open','EXPLORER.EXE',PChar('/select,'+ExtractFilePath(Application.ExeName)+'zugferd_original.xml'),'%SystemRoot%',SW_SHOWNORMAL);
        end;
      finally
        invtest.Free;
      end;
    end;
    ZUGFeRDEN16931Version_250:
    begin
      TXRechnungInvoiceAdapter.SaveToXMLStr(inv,version,xml);

      Memo2.Lines.Text := xml;

      if cbValidateWithJava.Checked then
      begin
        TXRechnungInvoiceAdapter.SaveToFile(inv,version,ExtractFilePath(Application.ExeName)+'ZUGFeRD-EN16931.xml');

        GetXRechnungValidationHelperJava.SetJavaRuntimeEnvironmentPath(JavaRuntimeEnvironmentPath)
            .SetValidatorLibPath(ValidatorLibPath)
            .SetValidatorConfigurationPath(DistributionBasePath+'validator-configuration-zugferd'+PathDelim)
            .Validate(xml,cmdoutput,xmlresult,htmlresult); // Validate erwartet den XML-Inhalt, ValidateFile den Dateinamen

        Memo3.Lines.Append(cmdoutput);

        if htmlresult <> '' then
        begin
          if cbVisualizeWithJava.Checked then
          begin
            ShowXMLAsHtmlMustang(ExtractFilePath(Application.ExeName)+'ZUGFeRD-EN16931.xml');
            ShowXMLAsPdfMustang(ExtractFilePath(Application.ExeName)+'ZUGFeRD-EN16931.xml');
          end;
        end else
          htmlresult := '<html><body>Validation nicht erfolgreich. Siehe Verzeichnis ./Distribution/Read.Me</body></html>';
        TFile.WriteAllText(WebBrowserContentFilename,htmlresult,TEncoding.UTF8);
        ShowFileInBrowser(WebBrowserContentFilename,1);
      end;

      invtest := TInvoice.Create;
      try
        TXRechnungInvoiceAdapter.LoadFromXMLStr(invtest,xml,error);
        if error <> '' then
          MessageDlg('error loading ZUGFeRD'+#10+error, mtError, [mbOK], 0);

        TXRechnungInvoiceAdapter.SaveToXMLStr(invtest,version,xmltest);
        if not SameStr(xml,xmltest) then
        begin
          TFile.WriteAllText(ExtractFilePath(Application.ExeName)+'zugferd_original.xml',xml,TEncoding.UTF8);
          TFile.WriteAllText(ExtractFilePath(Application.ExeName)+'zugferd_test.xml',xmltest,TEncoding.UTF8);
          if MessageDlg('Testrechnung unterscheidet sich vom Original.'+#10+'Im Explorer anzeigen?', mtError, [mbYes,mbNo], 0) = mrYes then
            ShellExecuteW(0,'open','EXPLORER.EXE',PChar('/select,'+ExtractFilePath(Application.ExeName)+'zugferd_original.xml'),'%SystemRoot%',SW_SHOWNORMAL);
        end;
      finally
        invtest.Free;
      end;
    end;
    PeppolBillingVersion_30:
    begin
      TXRechnungInvoiceAdapter.SaveToXMLStr(inv,version,xml);

      Memo2.Lines.Text := xml;

      if cbValidateWithJava.Checked then
      begin
        GetXRechnungValidationHelperJava.SetJavaRuntimeEnvironmentPath(JavaRuntimeEnvironmentPath)
            .SetValidatorLibPath(ValidatorLibPath)
            .SetValidatorConfigurationPath(ValidatorPeppolConfigurationPath)
            .Validate(xml,cmdoutput,xmlresult,htmlresult);

        Memo3.Lines.Append(cmdoutput);

        if htmlresult <> '' then
        begin
          if cbVisualizeWithJava.Checked then
            ShowPeppolXMLAsHtml(xml);
        end else
          htmlresult := '<html><body>Validation nicht erfolgreich. Siehe Verzeichnis ./Distribution/Read.Me</body></html>';
        TFile.WriteAllText(WebBrowserContentFilename,htmlresult,TEncoding.UTF8);
        ShowFileInBrowser(WebBrowserContentFilename,1);
      end;

      invtest := TInvoice.Create;
      try
        TXRechnungInvoiceAdapter.LoadFromXMLStr(invtest,xml,error);
        if error <> '' then
          MessageDlg('error loading Peppol'+#10+error, mtError, [mbOK], 0);

        TXRechnungInvoiceAdapter.SaveToXMLStr(invtest,version,xmltest);
        if not SameStr(xml,xmltest) then
        begin
          TFile.WriteAllText(ExtractFilePath(Application.ExeName)+'peppol_original.xml',xml,TEncoding.UTF8);
          TFile.WriteAllText(ExtractFilePath(Application.ExeName)+'peppol_test.xml',xmltest,TEncoding.UTF8);
          if MessageDlg('Testrechnung unterscheidet sich vom Original.'+#10+'Im Explorer anzeigen?', mtError, [mbYes,mbNo], 0) = mrYes then
            ShellExecuteW(0,'open','EXPLORER.EXE',PChar('/select,'+ExtractFilePath(Application.ExeName)+'peppol_original.xml'),'%SystemRoot%',SW_SHOWNORMAL);
        end;
      finally
        invtest.Free;
      end;
    end;
    end;

    {$IFDEF USE_Valitool}
    if cbValidateWithExtern.Checked and cbValidateWithExtern.Enabled then
    begin
      GetXRechnungValidationHelperJava.SetJavaRuntimeEnvironmentPath(JavaRuntimeEnvironmentPath)
          .SetValitoolPath(DistributionBasePath+'valitool\')
          .SetValitoolLicense(Valitool_LICENSE)
          .ValitoolValidate(xml,cmdoutput,xmlresult,pdfresult);

      Memo3.Lines.Append(cmdoutput);

      if pdfresult <> nil then
      begin
        pdfresult.SaveToFile(WebBrowserContentFilenameValitoolPdf);
        pdfresult.Free;
        ShowFileInBrowser(WebBrowserContentFilenameValitoolPdf,4);
      end;
    end;
    {$ENDIF}
    {$IFDEF USE_Landrix_Valitool}
    if cbValidateWithExtern.Checked and cbValidateWithExtern.Enabled then
    begin

      var lValidationResult : TMemoryStream;
      var lClient : TLandrixEInvoiceValidationClient;
      var tmpFilename : String := TPath.GetTempFileName;
      var hstrl :TStringList := TStringList.Create;

      LClient := TLandrixEInvoiceValidationClient.Create(LANDRIX_VALITOOL_LICENSE,LANDRIX_VALIDATOR_URL);
      try
        hstrl.Text := xml;
        hstrl.WriteBOM := false;
        hstrl.SaveToFile(tmpFilename,TEncoding.UTF8);

        if lClient.ValidateEInvoice(tmpFilename,'',lValidationResult) then
        try
          var pck : TLandrixEInvoiceValidationPackage := TLandrixEInvoiceValidationPackage.Create;
          if pck.GetPdfResult(lValidationResult,pdfresult) then
          begin
            if pdfresult <> nil then
            begin
              pdfresult.SaveToFile(WebBrowserContentFilenameValitoolPdf);
              pdfresult.Free;
              ShowFileInBrowser(WebBrowserContentFilenameValitoolPdf,4);
            end;
          end;
          pck.Free;

        finally
          DeleteFile(tmpFilename);
          lValidationResult.Free;
        end
      finally
        lClient.Free;
      end;
    end;
    {$ENDIF}
  finally
    Screen.Cursor := crDefault;
  end;
end;

procedure TForm1.ClearBrowser;
begin
  {$IFNDEF USE_EDGE_BROWSER}
  WebBrowser2.Navigate2('about:blank');
  {$ELSE}
  EdgeBrowser1.Navigate('about:blank');
  EdgeBrowser2.Navigate('about:blank');
  EdgeBrowser3.Navigate('about:blank');
  EdgeBrowser4.Navigate('about:blank');
  {$IFEND}
end;

procedure TForm1.ShowFileInBrowser(const _Filename: String;
  _BrowserIdx : Integer);
begin
  {$IFNDEF USE_EDGE_BROWSER}
  case _BrowserIdx of
    2 : ShellExecute(0,'open',PChar(_Filename),'','',0);
    3 : ShellExecute(0,'open',PChar(_Filename),'','',0);
    4 : ShellExecute(0,'open',PChar(_Filename),'','',0);
    else WebBrowser2.Navigate2('file:///'+_Filename);
  end;
  {$ELSE}
  case _BrowserIdx of
    2 : EdgeBrowser2.Navigate('file:///'+_Filename);
    3 : EdgeBrowser3.Navigate('file:///'+_Filename);
    4 : EdgeBrowser4.Navigate('file:///'+_Filename);
    else EdgeBrowser1.Navigate('file:///'+_Filename);
  end;
  {$IFEND}
end;

procedure TForm1.ShowXMLAsHtml(_Content: String);
var
  cmdoutput,htmlresult : String;
begin
  GetXRechnungValidationHelperJava.SetJavaRuntimeEnvironmentPath(JavaRuntimeEnvironmentPath)
      .SetSaxonLibPath(SaxonLibPath)
      .SetVisualizationLibPath(VisualizationLibPath)
      .Visualize(_Content,cmdoutput,htmlresult);

  Memo3.Lines.Append(cmdoutput);

  if htmlresult = '' then
    htmlresult := '<html><body>Visualisierung nicht erfolgreich. Siehe Verzeichnis ./Distribution/Read.Me</body></html>';
  TFile.WriteAllText(WebBrowserContentFilenameHtml,htmlresult,TEncoding.UTF8);

{$IFDEF USE_EDGE_BROWSER}
  EdgeBrowser2.Navigate('file:///'+WebBrowserContentFilenameHtml);
{$ELSE}
  ShellExecute(0,'open',PChar(WebBrowserContentFilenameHtml),'','',SW_SHOWNORMAL);
{$IFEND}
end;

//Peppol BIS Billing 3.0 mit dem offiziellen OpenPEPPOL-Stylesheet darstellen.
//Die KoSIT-Visualisierung (ShowXMLAsHtml) verarbeitet diese Rechnungen zwar auch,
//beschriftet sie aber mit den deutschen XRechnung-Begriffen; einen PDF-Zweig gibt es
//beim Peppol-Stylesheet nicht, es liefert direkt HTML.
procedure TForm1.ShowPeppolXMLAsHtml(_Content: String);
var
  cmdoutput,htmlresult : String;
begin
  GetXRechnungValidationHelperJava.SetJavaRuntimeEnvironmentPath(JavaRuntimeEnvironmentPath)
      .SetSaxonLibPath(SaxonLibPath)
      .SetPeppolVisualizationLibPath(PeppolVisualizationLibPath)
      .PeppolVisualize(_Content,cmdoutput,htmlresult);

  Memo3.Lines.Append(cmdoutput);

  if htmlresult = '' then
    htmlresult := '<html><body>Visualisierung nicht erfolgreich. Siehe Verzeichnis ./Distribution/Read.Me</body></html>';
  TFile.WriteAllText(WebBrowserContentFilenameHtml,htmlresult,TEncoding.UTF8);

{$IFDEF USE_EDGE_BROWSER}
  EdgeBrowser2.Navigate('file:///'+WebBrowserContentFilenameHtml);
{$ELSE}
  ShellExecute(0,'open',PChar(WebBrowserContentFilenameHtml),'','',SW_SHOWNORMAL);
{$IFEND}
end;

procedure TForm1.ShowXMLAsPdf(_Content: String);
var
  cmdoutput : String;
  pdfresult : TMemoryStream;
begin
    GetXRechnungValidationHelperJava.SetJavaRuntimeEnvironmentPath(JavaRuntimeEnvironmentPath)
        .SetSaxonLibPath(SaxonLibPath)
        .SetVisualizationLibPath(VisualizationLibPath)
        .SetFopLibPath(FopLibPath)
        .VisualizeAsPdf(_Content,cmdoutput,pdfresult);

    Memo3.Lines.Append(cmdoutput);

    if pdfresult <> nil then
    begin
      pdfresult.SaveToFile(WebBrowserContentFilenamePdf);
      pdfresult.Free;
      ShowFileInBrowser(WebBrowserContentFilenamePdf,3);
    end else
    begin
      TFile.WriteAllText(WebBrowserContentFilename,'<html><body>Visualisierung nicht erfolgreich. Siehe Verzeichnis ./Distribution/Read.Me</body></html>',TEncoding.UTF8);
      ShowFileInBrowser(WebBrowserContentFilename,3);
    end;
end;

procedure TForm1.ShowXMLAsHtmlMustang(_Filename: String);
var
  cmdoutput,htmlresult : String;
begin
  GetXRechnungValidationHelperJava.SetJavaRuntimeEnvironmentPath(JavaRuntimeEnvironmentPath)
      .SetMustangprojectLibPath(MustangLibPath)
      .MustangVisualizeFile(_Filename,cmdoutput,htmlresult);

  Memo3.Lines.Append(cmdoutput);

  if htmlresult = '' then
    htmlresult := '<html><body>Visualisierung nicht erfolgreich. Siehe Verzeichnis ./Distribution/Read.Me</body></html>';
  TFile.WriteAllText(WebBrowserContentFilenameHtml,htmlresult,TEncoding.UTF8);

{$IFDEF USE_EDGE_BROWSER}
  EdgeBrowser2.Navigate('file:///'+WebBrowserContentFilenameHtml);
{$ELSE}
  ShellExecute(0,'open',PChar(WebBrowserContentFilenameHtml),'','',SW_SHOWNORMAL);
{$IFEND}
end;

procedure TForm1.ShowXMLAsPdfMustang(_Filename: String);
var
  cmdoutput : String;
  pdfresult : TMemoryStream;
begin
  GetXRechnungValidationHelperJava.SetJavaRuntimeEnvironmentPath(JavaRuntimeEnvironmentPath)
      .SetMustangprojectLibPath(MustangLibPath)
      .MustangVisualizeFileAsPdf(_Filename,cmdoutput,pdfresult);

  Memo3.Lines.Append(cmdoutput);

  if pdfresult <> nil then
  begin
    pdfresult.SaveToFile(WebBrowserContentFilenamePdf);
    pdfresult.Free;

    GetXRechnungValidationHelperJava.SetJavaRuntimeEnvironmentPath(JavaRuntimeEnvironmentPath)
        .SetMustangprojectLibPath(MustangLibPath)
        .MustangCombinePdfAndXML(WebBrowserContentFilenamePdf,_Filename,true,cmdoutput,pdfresult);

    Memo3.Lines.Append(cmdoutput);

    if pdfresult <> nil then
    begin
      pdfresult.SaveToFile(WebBrowserContentFilenamePdf);
      pdfresult.Free;
    end;

{$IFDEF USE_EDGE_BROWSER}
    EdgeBrowser3.Navigate('file:///'+WebBrowserContentFilenamePdf);
{$ELSE}
    ShellExecute(0,'open',PChar(WebBrowserContentFilenamePdf),'','',SW_SHOWNORMAL);
{$IFEND}
  end else
  begin
{$IFDEF USE_EDGE_BROWSER}
    EdgeBrowser3.Navigate('about:blank');
{$IFEND}
  end;
end;

end.

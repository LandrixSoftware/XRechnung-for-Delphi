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

unit intf.Invoice;

{$IFDEF FPC}
  {$MODE DELPHIUNICODE}
  {$H+}
  {$codepage utf8}
{$ENDIF}

interface

uses
  {$IFDEF FPC}
  SysUtils,Classes,Types,Contnrs,base64
  {$ELSE}
  System.SysUtils,System.Classes,System.Types,System.Contnrs
  ,System.NetEncoding
  {$ENDIF}
  ;

type
  TInvoiceEmptyLeitwegID = class
  public const
    NON_EXISTENT = 'non-existent';
  end;

  {$IFDEF FPC}
  TInvoiceListItemType = NativeInt;
  {$ELSE}
  {$IF CompilerVersion >= 36.0}
  TInvoiceListItemType = NativeInt;
  {$ELSE}
  TInvoiceListItemType = Integer;
  {$IFEND}
  {$ENDIF}
  TInvoiceTypeCode = (
    itc_None,

    ///TypeCode: 84
    itc_DebitnoteRelatedToFinancialAdjustments, // 84 - nicht in XRechnung verwenden

    ///TypeCode: 261
    itc_SelfBilledCreditNote, // 261 - nicht in XRechnung verwenden

    ///TypeCode: 326 Teilrechnung (eigentlich: Teilschlussrechnung)
    ///Die Teilrechnung ist eine normale Rechnung mit der eine oder
    ///mehrere erbrachte Leistungsposten abgerechnet werden. Dies ist
    ///meisten der Fall bei laengeren Projekten oder z.B. gestaffelten
    ///Warenlieferungen. Im Gegensatz zu einer Abschlagsrechnung, die
    ///unabhaengig von der bereits erbrachten Leistung ist, werden mit
    ///einer Teilrechnung nur tatsaechlich erbrachte Leistungen abgerechnet
    ///mit allen damit verbundenen Gewaehrleistungspflichten.
    itc_PartialInvoice, //326

    ///TypeCode: 380 Rechnung
    ///Dieser Typ beschreibt den Normalfall einer Waren- oder
    ///Handelsrechnung und ist der gebraeuchlichste Typ fuer die meisten
    ///Rechnungen.
    itc_CommercialInvoice, //380

    itc_DebitNote, // 383 Belastungsanzeige - nicht in XRechnung verwenden

    ///TypeCode: 384 Rechnungskorrektur
    ///Eine Rechnungskorrektur (oder auch Stornorechnung) wird erstellt,
    ///wenn eine Rechnung falsch erstellt wurde oder die Leistung nicht
    ///vollstaendig oder mangelhaft erbracht wurde und damit der
    ///Rechnungsbetrag reduziert werden muss. Eine Rechnungskorrektur
    ///muss sich dabei immer auf eine bereits erstellte Rechnung beziehen.
    ///Bezug: BT-25 Nummer und BT-26 Datum der Originalrechnung (XRechnung
    ///3.0.2 Kap. 13.1, BR-DE-26). Ein vollstaendiges Storno hat negative
    ///Mengen bei positiven Einzelpreisen und damit negative Summen.
    itc_CorrectedInvoice, //384

    ///TypeCode: 386 Vorauszahlungsrechnung
    ///In XRechnung nicht empfohlen (BR-DE-17 nennt nur 326, 380, 381, 384,
    ///389, 875, 876, 877; Warnung, kein Abbruch). Vorausrechnungen (z. B.
    ///Wartung im Voraus) als 380 mit Hinweis im Rechnungstext.
    itc_PrepaymentInvoice,

    itc_Cancellation, // 457 Storno - nicht in XRechnung verwenden

    ///TypeCode: 389 Selbstfakturierte Rechnung
    ///Eine selbstfakturierte Rechnung wird vom Kunden ausgestellt
    ///(umsatzsteuerliche Gutschrift, Paragraph 14 Abs. 2 UStG).
    ///Der Lieferant erhaelt eine Rechnungskopie und die Zahlung von
    ///dem Kunde.
    ///Fuer die Abrechnung von Bauleistungen muessen gemaess Paragraph 14 und 16 VOB/B
    ///folgende Rechnungstypen verwendet werden.
    itc_SelfbilledInvoice,

    ///TypeCode: 381 Gutschrift (Credit Note)
    ///Kaufmaennische Gutschrift des Lieferanten an den Kunden, z. B. fuer
    ///Rueckgaben oder Preisnachlaesse; beim Storno einer gewoehnlichen
    ///Rechnung mit positiven Betraegen. Nicht die umsatzsteuerliche
    ///Gutschrift (Abrechnung durch den Leistungsempfaenger, Paragraph 14
    ///Abs. 2 UStG) - dafuer gilt 389. In UBL ist 381 ein eigenes
    ///CreditNote-Dokument, nicht Invoice; in CII nur der Code.
    ///Fuer das Storno einer eigenen Rechnung 384 verwenden.
    itc_CreditNote,

    ///TypeCode: 875 Abschlagsrechnung (Bauleistung)
    ///Eine Abschlagsrechnung fuer Bauleistung. Eine Abschlagsrechnung
    ///hat nicht dieselbe Verbindlichkeit wie eine Teilschluss- oder
    ///Schlussrechnung.
    itc_PartialConstructionInvoice,

    ///Typecode: 876 Teilschlussrechnung (Bauleistung)
    ///Eine Teilschlussrechnung hat denselben Charakter wie eine
    ///Schlussrechnung. Mit einer Teilschlussrechnung werden bereits
    ///geleistet Arbeiten im Rahmen einer Teilabnahme abgerechnet.
    itc_PartialFinalConstructionInvoice,

    ///TypeCode: 877 Schlussrechnung (Bauleistung)
    ///Grundlage fuer die Schlussrechnung ist die Fertigstellung und die
    ///Abnahme der vereinbarten Leistungen zzgl. etwaiger Nachforderungen.
    itc_FinalConstructionInvoice
  );

  //TODO pruefen, ob es noch mehr gibt
  //https://www.xrepository.de/details/urn:xoev-de:xrechnung:codeliste:untdid.4461_2
  TInvoicePaymentMeansCode = (
    ipmc_NotImplemented,
    ipmc_InstrumentNotDefined, //1  Keine Angaben
    ipmc_AutomatedClearingHouseCredit,                         //2  A credit transaction made through the automated clearing house system.
    ipmc_AutomatedClearingHouseDebit,                          //3  A debit transaction made through the automated clearing house system.
    ipmc_ACH_DemandDebitReversal,                              //4  A request to reverse an ACH debit transaction to a demand deposit account.
    ipmc_ACH_DemandCreditReversal,                             //5  A request to reverse a credit transaction to a demand deposit account.
    ipmc_ACH_Demand_Credit,                                    //6  A credit transaction made through the ACH system to a demand deposit account.
    ipmc_ACH_Demand_Debit,                                     //7  A debit transaction made through the ACH system to a demand deposit account.
    ipmc_Hold,                                                 //8  Indicates that the bank should hold the payment for collection by the beneficiary or other instructions.
    ipmc_NationalOrRegionalClearing,                           //9  Indicates that the payment should be made using the national or regional clearing.
    ipmc_InCash,               //10 Barzahlung
    ipmc_ACH_SavingsCreditReversal,                            //11 A request to reverse an ACH credit transaction to a savings account.
    ipmc_ACH_SavingsDebitReversal,                             //12 A request to reverse an ACH debit transaction to a savings account.
    ipmc_ACH_SavingsCredit,                                    //13 A credit transaction made through the ACH system to a savings account.
    ipmc_ACH_SavingsDebit,                                     //14 A debit transaction made through the ACH system to a savings account.
    ipmc_BookEntryCredit,                                      //15 A credit entry between two accounts at the same bank branch. Synonym: house credit.
    ipmc_BookEntryDebit,                                       //16 A debit entry between two accounts at the same bank branch. Synonym: house debit.
    ipmc_ACH_DemandCashConcentrationDisbursementCredit,        //17 A credit transaction made through the ACH system to a demand deposit account using the CCD payment format.
    ipmc_ACH_DemandCashConcentrationDisbursementDebit,         //18 A debit transaction made through the ACH system to a demand deposit account using the CCD payment format.
    ipmc_ACH_DemandCorporateTradePaymentCredit,                //19 A credit transaction made through the ACH system to a demand deposit account using the CTP payment format.
    ipmc_Cheque,               //20 Scheck
    ipmc_BankersDraft,                                         //21 Issue of a banker's draft in payment of the funds.
    ipmc_CertifiedBankerDraft,                                 //22 Cheque drawn by a bank on itself or its agent. A person who owes money to another buys the draft from a bank for cash and hands it to the Crdt who need have no fear that it might be dishonoured.
    ipmc_BankChequeIssuedByEstablishment,                      //23 Payment by a pre-printed form, which has been completed by a financial institution, on which instructions are given to an account holder (a bank or building society) to pay a stated sum to a named recipient.
    ipmc_BillOfExchangeAwaitingAcceptance,                     //24 Bill drawn by the Crdt on the debtor but not yet accepted by the debtor.
    ipmc_CertifiedCheque,                                      //25 Payment by a pre-printed form stamped with the paying bank's certification on which instructions are given to an account holder (a bank or building society) to pay a stated sum to a named recipient .
    ipmc_LocalCheque,                                          //26 Indicates that the cheque is given local to the recipient.
    ipmc_ACH_DemandCorporateTradePaymentDebit,                 //27 A debit transaction made through the ACH system to a demand deposit account using the CTP payment format.
    ipmc_ACH_DemandCorporateTradeExchangeCredit,               //28 A credit transaction made through the ACH system to a demand deposit account using the CTX payment format.
    ipmc_ACH_DemandCorporateTradeExchangeDebit,                //29 A debit transaction made through the ACH system to a demand account using the CTX payment format.
    ipmc_CreditTransfer,       //30 Ueberweisung nicht SEPA (nicht SEPA)
    ipmc_DebitTransfer,                                        //31 Payment by debit movement of funds from one account to another.
    ipmc_ACH_DemandCashConcentrationDisbursementPlusCredit,    //32 A credit transaction made through the ACH system to a demand deposit account using the CCD+ payment format.
    ipmc_ACH_DemandCashConcentrationDisbursementPlusDebit,     //33 A debit transaction made through the ACH system to a demand deposit account using the CCD+ payment format.
    ipmc_ACH_PrearrangedPaymentAndDeposit,                     //34 A consumer credit transaction made through the ACH system to a demand deposit or savings account.
    ipmc_ACH_SavingsCashConcentrationDisbursementCredit,       //35 A credit transaction made through the ACH system to a demand deposit or savings account.
    ipmc_ACH_SavingsCashConcentrationDisbursementDebit,        //36 A debit transaction made through the ACH system to a savings account using the CCD payment format.
    ipmc_ACH_SavingsCorporateTradePaymentCredit,               //37 A credit transaction made through the ACH system to a savings account using the CTP payment format.
    ipmc_ACH_SavingsCorporateTradePaymentDebit,                //38 A debit transaction made through the ACH system to a savings account using the CTP payment format.
    ipmc_ACH_SavingsCorporateTradeExchangeCredit,              //39 A credit transaction made through the ACH system to a savings account using the CTX payment format.
    ipmc_ACH_SavingsCorporateTradeExchangeDebit,               //40 A debit transaction made through the ACH system to a savings account using the CTX payment format.
    ipmc_ACH_SavingsCashConcentrationDisbursementPlusCredit,   //41 A credit transaction made through the ACH system to a savings account using the CCD+ payment format.
    ipmc_PaymentToBankAccount,                                 //42 Payment by an arrangement for settling debts that is operated by the Post Office.
    ipmc_ACH_SavingsCashConcentrationDisbursementPlusDebit,    //43 A debit transaction made through the ACH system to a savings account using the CCD+ payment format.
    ipmc_AcceptedBillOfExchange,                               //44 Bill drawn by the Crdt on the debtor and accepted by the debtor.
    ipmc_ReferencedHomeBankingCreditTransfer,                  //45 A referenced credit transfer initiated through home-banking.
    ipmc_InterbankDebitTransfer,                               //46 A debit transfer via interbank means.
    ipmc_HomeBankingDebitTransfer,                             //47 A debit transfer initiated through home-banking.
    ipmc_BankCard,                                             //48 Payment by means of a card issued by a bank or other financial institution.
    ipmc_DirectDebit,                                          //49 The amount is to be, or has been, directly debited to the customer's bank account.
    ipmc_PaymentByPostgiro,                                    //50 A method for the transmission of funds through the postal system rather than through the banking system.
    ipmc_FR_Norme_6_97,                                        //51 A French standard procedure that allows a debtor to pay an amount due to a Crdt. The Crdt will forward it to its bank, which will collect the money on the bank account of the debtor.
    ipmc_UrgentCommercialPayment,                              //52 Payment order which requires guaranteed processing by the most appropriate means to ensure it occurs on the requested execution date, provided that it is issued to the ordered bank before the agreed cut-off time.
    ipmc_UrgentTreasuryPayment,                                //53 Payment order or transfer which must be executed, by the most appropriate means, as urgently as possible and before urgent commercial payments.
    ipmc_CreditCard,           //54 Kreditkarte
    ipmc_DebitCard,                                            //55 Payment made by means of debit card.
    ipmc_Bankgiro,                                             //56 Payment will be, or has been, made by bankgiro.
    ipmc_StandingAgreement,                                    //57 The payment means have been previously agreed between seller and buyer and thus are not stated again.
    ipmc_SEPACreditTransfer,   //58 Ueberweisung (SEPA)
    ipmc_SEPADirectDebit,      //59 Lastschrift (SEPA)
    ipmc_PromissoryNote,                                       //60 Payment by an unconditional promise in writing made by one person to another, signed by the maker, engaging to pay on demand or at a fixed or determinable future time a sum certain in money, to order or to bearer.
    ipmc_PromissoryNoteSignedByDebtor,                         //61 Payment by an unconditional promise in writing made by the debtor to another person, signed by the debtor, engaging to pay on demand or at a fixed or determinable future time a sum certain in money, to order or to bearer.
    ipmc_PromissoryNoteSignedByDebtorEndorsedByBank,           //62 Payment by an unconditional promise in writing made by the debtor to another person, signed by the debtor and endorsed by a bank, engaging to pay on demand or at a fixed or determinable future time a sum certain in money, to order or to bearer.
    ipmc_PromissoryNoteSignedByDebtorEndorsedByThirdParty,     //63 Payment by an unconditional promise in writing made by the debtor to another person, signed by the debtor and endorsed by a third party, engaging to pay on demand or at a fixed or determinable future time a sum certain in money, to order or to bearer.
    ipmc_PromissoryNoteSignedByBank,                           //64 Payment by an unconditional promise in writing made by the bank to another person, signed by the bank, engaging to pay on demand or at a fixed or determinable future time a sum certain in money, to order or to bearer.
    ipmc_PromissoryNoteSignedByBankEndorsedByAnotherBank,      //65 Payment by an unconditional promise in writing made by the bank to another person, signed by the bank and endorsed by another bank, engaging to pay on demand or at a fixed or determinable future time a sum certain in money, to order or to bearer.
    ipmc_PromissoryNoteSignedByThirdParty,                     //66 Payment by an unconditional promise in writing made by a third party to another person, signed by the third party, engaging to pay on demand or at a fixed or determinable future time a sum certain in money, to order or to bearer.
    ipmc_PromissoryNoteSignedByThirdPartyEndorsedByBank,       //67 Payment by an unconditional promise in writing made by a third party to another person, signed by the third party and endorsed by a bank, engaging to pay on demand or at a fixed or determinable future time a sum certain in money, to order or to bearer.
    ipmc_OnlinePaymentService, //68 Online Payment Service PayPal, etc.
    ipmc_TransferAdvice,                                       //69 Transfer of an amount of money in the books of the account servicer. An advice should be sent back to the account owner.
    ipmc_BillDrawnByCrdtOnDebtor,                              //70 Bill drawn by the Crdt on the debtor.
    ipmc_BillDrawnByCrdtOnBank,                                //74 Bill drawn by the Crdt on a bank.
    ipmc_BillDrawnByCrdtEndorsedByAnotherBank,                 //75 Bill drawn by the Crdt, endorsed by another bank.
    ipmc_BillDrawnByCrdtOnBankEndorsedByThirdParty,            //76 Bill drawn by the Crdt on a bank and endorsed by a third party.
    ipmc_BillDrawnByCrdtOnThirdParty,                          //77 Bill drawn by the Crdt on a third party.
    ipmc_BillDrawnByCrdtOnThirdPartyAcceptedAndEndorsedByBank, //78 Bill drawn by Crdt on third party, accepted and endorsed by bank.
    ipmc_NotTransferableBankersDraft,                          //91 Issue a bankers draft not endorsable.
    ipmc_NotTransferableLocalCheque,                           //92 Issue a cheque not endorsable in payment of the funds.
    ipmc_ReferenceGiro,                                        //93 Ordering customer tells the bank to use the payment system 'Reference giro'. Used in the Finnish national banking system.
    ipmc_UrgentGiro,                                           //94 Ordering customer tells the bank to use the bank service 'Urgent Giro' when transferring the payment. Used in Finnish national banking system.
    ipmc_FreeFormatGiro,                                       //95 Ordering customer tells the ordering bank to use the bank service 'Free Format Giro' when transferring the payment. Used in Finnish national banking system.
    ipmc_RequestedMethodForPaymentWasNotUsed,                  //96 If the requested method for payment was or could not be used, this code indicates that.
    ipmc_ClearingBetweenPartners,                              //97 Amounts which two partners owe to each other to be compensated in order to avoid useless payments.
    ipmc_MutuallyDefined       //ZZZ Gegenseitig definiert (PayPal, etc.)
  );

  TInvoicePaymentTermsType = (iptt_None,
                      iptt_Net,
                      iptt_CashDiscount1,
                      iptt_CashDiscount2,
                      iptt_CashDiscount3);

  TInvoiceUnitCode = (iuc_None //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:rec20_1
                      ,iuc_one   //C62 A unit of count defining the number of pieces
                      ,iuc_piece //H87
                      ,iuc_flaterate //Pauschale
                      ,iuc_number_of_articles
                      ,iuc_set
                      ,iuc_week
                      ,iuc_month
                      ,iuc_day
                      ,iuc_tonne_metric_ton
                      ,iuc_square_metre
                      ,iuc_cubic_metre
                      ,iuc_metre
                      ,iuc_square_millimetre
                      ,iuc_cubic_millimetre
                      ,iuc_millimetre
                      ,iuc_minute_unit_of_time
                      ,iuc_second_unit_of_time
                      ,iuc_millilitre
                      ,iuc_litre
                      ,iuc_hour
                      ,iuc_milligram
                      ,iuc_gram
                      ,iuc_kilogram
                      ,iuc_kilometre
                      ,iuc_kilowatt_hour
                      ,iuc_percent
                      ,iuc_packaging //Verpackung
                      ,iuc_year   //ANN
                      ,iuc_person //IE
                      ,iuc_square_decimetre //DMK
                      ,iuc_cubic_decimetre  //DMQ
                      ,iuc_decimetre        //DMT
                      ,iuc_centimetre       //CMT
                      ,iuc_square_centimetre //CMK
                      ,iuc_cubic_centimetre //CMQ
                      ,iuc_pair             //PR
                      ,iuc_bag              //XBG
                      ,iuc_roll             //XRO
                      ,iuc_foot             //FOT
                      ,iuc_inch             //INH
                      ,iuc_hectare          //H18 (HAR lehnt Factur-X ab)
                      ,iuc_sack             //XSA (Beutel/Tuete ist iuc_bag, XBG)
                      );
  //mehr Einheiten in Res\intf.Invoice.unusedUnits.pas

  TInvoiceAttachmentType = (iat_application_None,
                      iat_application_pdf,
                      iat_image_png,
                      iat_image_jpeg,
                      iat_text_csv,
                      iat_application_vnd_openxmlformats_officedocument_spreadsheetml_sheet,
                      iat_application_vnd_oasis_opendocument_spreadsheet,
                      iat_application_xml //ab XRechnung 2.0.0
                      );

  TInvoiceAttachmentTypeHelper = class(TObject)
  public
    class function GetTypeFromFilename(const _Filename : String): TInvoiceAttachmentType;
  end;

  //Der Code  916 "Referenzpapier" wird benutzt, um die Kennung der rechnungsbegründenden Unterlage zu referenzieren. (BT-122)
  //Der Code 50 "Price/sales catalogue response" wird benutzt, um die Ausschreibung oder das Los zu referenzieren. (BT-17)
  //Der Code 130 "Rechnungsdatenblatt" wird benutzt, um eine vom Verkäufer angegebene Kennung für ein Objekt zu referenzieren. (BT-18)
  //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:untdid.1001_4#version
  TInvoiceAttachmentTypeCode = (iatc_None,
                      iatc_50,  //BT-17
                      iatc_130, //BT-18
                      iatc_916);//BT-122 Default

  //Entweder externe Referenz oder eingebettetes Objekt
  //Ob man die Daten als Base64 integriert oder separat mitliefert,
  //haengt wahrscheinlich vom Empfaenger ab
  //https://portal3.gefeg.com/projectdata/invoice/deliverables/installed/publishingproject/zugferd%202.1%20-%20facturx%201.0.05/en%2016931%20%E2%80%93%20facturx%201.0.05%20%E2%80%93%20zugferd%202.1%20-%20extended.scm/html/de/021.htm?https://portal3.gefeg.com/projectdata/invoice/deliverables/installed/publishingproject/zugferd%202.1%20-%20facturx%201.0.05/en%2016931%20%E2%80%93%20facturx%201.0.05%20%E2%80%93%20zugferd%202.1%20-%20extended.scm/html/de/02412.htm
  TInvoiceAttachment = class(TObject)
  public
    ID : String;
    DocumentDescription : String;
    Filename : String;
    TypeCode : TInvoiceAttachmentTypeCode;
    SchemeID : String; //BT-18-1 Kennung des Schemas der Objektkennung (nur TypeCode 130), Codeliste UNTDID 1153, z.B. IL = Innenauftrag
    AttachmentType : TInvoiceAttachmentType;
    Data : TMemoryStream;         //https://docs.peppol.eu/poacc/billing/3.0/syntax/ubl-invoice/cac-AdditionalDocumentReference/cac-Attachment/cbc-EmbeddedDocumentBinaryObject/
    ExternalReference : String;   // Gemaesss BMF-Schreiben vom 15.10.2024 sollen Links auf rechnungsbegruendende Unterlagen nicht verwendet werden. Sie sollen stattdessen in die XML-Datei eingebettet werden. Dies gilt ab dem 01.01.2025.
  public
    constructor Create(_AttachmentType : TInvoiceAttachmentType);
    destructor Destroy; override;
    procedure EmbedDataFromStream(_Stream : TStream);
    procedure EmbedDataFromFile(const _Filename : String);
    procedure EmbedDataFromText(const _Value : TStrings);
    function GetDataAsBase64 : String;
    procedure SetDataFromBase64(const _Val : String);
    function ContainsBinaryObject : Boolean;
  end;

  TInvoiceAttachmentList = class(TObjectList)
  protected
    function GetItem(Index: TInvoiceListItemType): TInvoiceAttachment;
    procedure SetItem(Index: TInvoiceListItemType; AItem: TInvoiceAttachment);
  public
	  function  Extract(Item: TObject): TInvoiceAttachment;
	  function  First: TInvoiceAttachment;
	  function  Last: TInvoiceAttachment;
	  property  Items[Index: TInvoiceListItemType]: TInvoiceAttachment read GetItem write SetItem; default;
  public
    function AddAttachment(_AttachmentType : TInvoiceAttachmentType) : TInvoiceAttachment;
    function TryAddAttachmentByExtension(const _Filename : String; out _Attachment : TInvoiceAttachment) : Boolean;
  end;

  TInvoicePrepaidPayment = class(TObject)
  public
    ID : String; //BT-DEX-001
    PaidAmount : Currency; //BT-DEX-002
    PaidAmountCurrencyID : String; //BT-DEX-002
    InstructionID : String; //BT-DEX-003
  end;

  TInvoicePrepaidPaymentList = class(TObjectList)
  protected
    function GetItem(Index: TInvoiceListItemType): TInvoicePrepaidPayment;
    procedure SetItem(Index: TInvoiceListItemType; AItem: TInvoicePrepaidPayment);
  public
	  function  Extract(Item: TObject): TInvoicePrepaidPayment;
	  function  First: TInvoicePrepaidPayment;
	  function  Last: TInvoicePrepaidPayment;
	  property  Items[Index: TInvoiceListItemType]: TInvoicePrepaidPayment read GetItem write SetItem; default;
  public
    function AddPrepaidPayment : TInvoicePrepaidPayment;
  end;

  TInvoiceUnitCodeHelper = class(TObject)
  public
    class function MapUnitOfMeasure(_UnitOfMeasure : String; out _Success : Boolean; _DefaultOnFailure : TInvoiceUnitCode = TInvoiceUnitCode.iuc_piece) : TInvoiceUnitCode;
  end;

  //cbc:ChargeIndicator = false dann sind folgende Code erlaubt 41 42 60 62 63 64 65 66 67 68 70 71 88 95 100 102 103 104 105
  //Keine anderen Codes in XRechnung moeglich !!!
  //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:untdid.5189_3
  TInvoiceAllowanceOrChargeIdentCode = (
    iacic_None,
    //iacic_HandlingCommission, //       Fee for the processing of documentary credit, collection and payment which are charged to the customer.                                                                                    '1';
    //iacic_AmendmentCommission, //       Fee for amendments in documentary credit and collection business (not extensions and increases of documentary credits).                                                                   '2';
    //iacic_AcceptanceCommission, //       Fee for the acceptance of draft in documentary credit and collection business which are drawn on us (also to be seen as a kind of 'guarantee commission').                               '3';
    //iacic_CommissionForObtainingAcceptance, //       Fee for obtaining an acceptance under collections on the basis of 'documents against acceptance'.                                                                            '4';
    //iacic_CommissionOnDelivery, //       Fee for delivery of documents without corresponding payment.                                                                                                                             '5';
    //iacic_AdvisingCommission, //       Fee for advising documentary credits (charged also in case of confirmed credits).                                                                                                          '6';
    //iacic_ConfirmationCommission, //       Fee for confirmation of credit.                                                                                                                                                        '7';
    //iacic_DeferredPaymentCommission, //       Fee for the deferred payment period under documentary credits confirmed by bank. This fee are charges for the period from presentation of the document until due date of payment.   '8';
    //iacic_CommissionForTakingUpDocuments, //       Fee charged to the foreign bank for the processing of documentary credit.                                                                                                      '9';
    //iacic_OpeningCommission, //       Fee for opening revocable documentary credit.                                                                                                                                               '10';
    //iacic_FeeForPaymentUnderReserve, //       Fee charged to the customer for discrepancies in credit documents in the case of which the bank have to stipulate payment under reserve.                                            '11';
    //iacic_DiscrepancyFee, //       Fee charged to the foreign bank for discrepancies in credit documents.                                                                                                                         '12';
    //iacic_DomicilationCommission, //       Fee for the domicilation of bills with the bank.                                                                                                                                       '13';
    //iacic_CommissionForReleaseOfGoods, //       Commission for the release of goods sent to the bank.                                                                                                                             '14';
    //iacic_CollectionCommission, //       Fee for settling collections on the basis of 'documents against payments'.                                                                                                               '15';
    //iacic_NegotiationCommission, //       Fee for the purchase of documents under sight credit for the first ten days.                                                                                                            '16';
    //iacic_ReturnCommission, //       Fee for cheques, bills and collections returned unpaid and/or recalled.                                                                                                                      '17';
    //iacic_BLSplittingCharges, //       Fee for the splitting of bills of lading.                                                                                                                                                  '18';
    //iacic_TrustCommission, //       Fee for the handling on a fiduciary basis of imported goods that have been warehoused.                                                                                                        '19';
    //iacic_TransferCommission, //       Fee for the transfer of transferable documentary credits.                                                                                                                                  '20';
    //iacic_CommissionForOpeningIrrevocableDocumentaryCredits, //       Fee for opening irrevocable documentary credits.                                                                                                            '21';
    //iacic_PreadviceCommission, //       Fee for the pre-advice of a documentary credit.                                                                                                                                           '22';
    //iacic_SupervisoryCommission, //       Fee for the supervising unconfirmed documentary credits with a deferred payment period.                                                                                                 '23';
    //iacic_ModelCharges, //       Fee for decoding telex messages.                                                                                                                                                                 '24';
    //iacic_RiskCommission, //       Commission in addition to the confirmation commission for documentary credits from sensitive countries.                                                                                        '25';
    //iacic_GuaranteeCommission, //       Commission for drawing up guaranties.                                                                                                                                                     '26';
    //iacic_ReimbursementCommission, //       Fee for reimbursement of, for example, documentary credits.                                                                                                                           '27';
    //iacic_StampDuty, //       Tax payable on bills in accordance with national bill of exchange legislation.                                                                                                                      '28';
    //iacic_Brokerage, //       Brokers commission arising, in trade with foreign currencies.                                                                                                                                       '29';
    //iacic_BankCharges, //       Charges deducted/claimed by other banks involved in the transaction.                                                                                                                              '30';
    //iacic_BankChargesInformation, //       Charges not included in the total charge amount i.e. the charges are for information only.                                                                                             '31';
    //iacic_CourierFee, //       Fee for use of courier service.                                                                                                                                                                    '32';
    //iacic_PhoneFee, //       Fee for use of phone.                                                                                                                                                                                '33';
    //iacic_PostageFee, //       Fee for postage.                                                                                                                                                                                   '34';
    //iacic_SWIFTFee, //       Fee for use of S.W.I.F.T.                                                                                                                                                                            '35';
    //iacic_TelexFee, //       Fee for telex.                                                                                                                                                                                       '36';
    //iacic_PenaltyForLateDeliveryOfDocuments, //       Penalty imposed when documents are delivered late.                                                                                                                          '37';
    //iacic_PenaltyForLateDeliveryOfValuationOfWorks, //       Penalty imposed when valuation of works is delivered late.                                                                                                           '38';
    //iacic_PenaltyForExecutionOfWorksBehindSchedule, //       Penalty imposed when the execution of works is behind schedule.                                                                                                      '39';
    //iacic_OtherPenalties, //       Penalty imposed for other reasons.                                                                                                                                                             '40';
    iacic_BonusForWorksAheadOfSchedule, //       Bonus for completing work ahead of schedule.                                                                                                                                     '41';
    iacic_OtherBonus, //       Bonus earned for other reasons.                                                                                                                                                                    '42';
    //iacic_ProjectManagementCost, //       Cost for project management.                                                                                                                                                            '44';
    //iacic_ProRataRetention, //       Proportional retention charge.                                                                                                                                                               '45';
    //iacic_ContractualRetention, //       Contractual retention charge.                                                                                                                                                            '46';
    //iacic_OtherRetentions, //       Retention charge not otherwise specified.                                                                                                                                                     '47';
    //iacic_InterestOnArrears, //       Interest for late payment.                                                                                                                                                                  '48';
    //iacic_Interest, //       Cost of using money.                                                                                                                                                                                 '49';
    //iacic_ChargePerCreditCover, //       Unit charge per credit cover established.                                                                                                                                                '50';
    //iacic_ChargePerUnusedCreditCover, //       Unit charge per unused credit cover.                                                                                                                                               '51';
    //iacic_MinimumCommission, //       Minimum commission charge.                                                                                                                                                                  '52';
    //iacic_FactoringCommission, //       Commission charged for factoring services.                                                                                                                                                '53';
    //iacic_ChamberOfCommerceCharge, //       Identifies the charges from the chamber of commerce.                                                                                                                                  '54';
    //iacic_TransferCharges, //       Charges for transfer.                                                                                                                                                                         '55';
    //iacic_RepatriationCharges, //       Charges for repatriation.                                                                                                                                                                 '56';
    //iacic_MiscellaneousCharges, //       Not specifically defined charges.                                                                                                                                                        '57';
    //iacic_ForeignExchangeCharges, //       Charges for foreign exchange.                                                                                                                                                          '58';
    //iacic_AgreedDebitInterestCharge, //       Charge for agreed debit interest                                                                                                                                                    '59';
    iacic_ManufacturersConsumerDiscount, //       A discount given by the manufacturer which should be passed on to the consumer.                                                                                                 '60';
    //iacic_FaxAdviceCharge, //       Charge for fax advice.                                                                                                                                                                        '61';
    iacic_DueToMilitaryStatus, //       Allowance granted because of the military status.                                                                                                                                         '62';
    iacic_DueToWorkAccident, //       Allowance granted to a victim of a work accident.                                                                                                                                           '63';
    iacic_SpecialAgreement, //       An allowance or charge as specified in a special agreement.                                                                                                                                  '64';
    iacic_ProductionErrorDiscount, //       A discount given for the purchase of a product with a production error.                                                                                                               '65';
    iacic_NewOutletDiscount, //       A discount given at the occasion of the opening of a new outlet.                                                                                                                            '66';
    iacic_SampleDiscount, //       A discount given for the purchase of a sample of a product.                                                                                                                                    '67';
    iacic_EndOfRangeDiscount, //       A discount given for the purchase of an end-of-range product.                                                                                                                              '68';
    //iacic_ChargeForACustomerSpecificFinish, //       A charge for the addition of a customer specific finish to a product.                                                                                                        '69';
    iacic_IncotermDiscount, //       A discount given for a specified Incoterm.                                                                                                                                                   '70';
    iacic_PointOfSalesThresholdAllowance, //       Allowance for reaching or exceeding an agreed sales threshold at the point of sales.                                                                                           '71';
    //iacic_TechnicalModificationCosts, //       Costs for technical modifications to a product.                                                                                                                                    '72';
    //iacic_JoborderProductionCosts, //       Costs of job-order production.                                                                                                                                                        '73';
    //iacic_OffpremisesCosts, //       Expenses for non-local activities.                                                                                                                                                           '74';
    //iacic_AdditionalProcessingCosts, //       Costs of additional processing.                                                                                                                                                     '75';
    //iacic_AttestingCharge, //       Costs of official attestation.                                                                                                                                                                '76';
    //iacic_RushDeliverySurcharge, //       Charge for increased delivery speed.                                                                                                                                                    '77';
    //iacic_SpecialConstructionCosts, //       Charge for costs incurred as result of special constructions.                                                                                                                        '78';
    //iacic_FreightCharges, //       Amount to be paid for moving goods, by whatever means, from one place to another.                                                                                                              '79';
    //iacic_PackingCharge, //       Charge for packing.                                                                                                                                                                             '80';
    //iacic_RepairCharge, //       Charge for repair.                                                                                                                                                                               '81';
    //iacic_LoadingCharge, //       Charge for loading.                                                                                                                                                                             '82';
    //iacic_SetupCharge, //       Charge for setup.                                                                                                                                                                                 '83';
    //iacic_TestingCharge, //       Charge for testing.                                                                                                                                                                             '84';
    //iacic_WarehousingCharge, //       Charge for storage and handling.                                                                                                                                                            '85';
    //iacic_GoldSurcharge, //       Difference between current price and basic value contained in product price in relation to gold content.                                                                                        '86';
    //iacic_CopperSurcharge, //       Difference between current price and basic value contained in product price in relation to copper content.                                                                                    '87';
    iacic_MaterialSurchargeDeduction, //       Surcharge/deduction, calculated for higher/ lower material's consumption.                                                                                                          '88';
    //iacic_LeadSurcharge, //       Difference between current price and basic value contained in product price in relation to lead content.                                                                                        '89';
    //iacic_PriceIndexSurcharge, //       Higher/lower price, resulting from change in costs between the times of making offer and delivery.                                                                                        '90';
    //iacic_PlatinumSurcharge, //       Difference between current price and basic value contained in product price in relation to platinum content.                                                                                '91';
    //iacic_SilverSurcharge, //       Difference between current price and basic value contained in product price in relation to silver content.                                                                                    '92';
    //iacic_WolframSurcharge, //       Difference between current price and basic value contained in product price in relation to wolfram content.                                                                                  '93';
    //iacic_AluminumSurcharge, //       Difference between current price and basic value contained in product price in relation to aluminum content.                                                                                '94';
    iacic_Discount, //       A reduction from a usual or list price.                                                                                                                                                              '95';
    //iacic_Insurance, //       Charge for insurance.                                                                                                                                                                               '96';
    //iacic_MinimumOrderMinimumBillingCharge, //       Charge for minimum order or minimum billing.                                                                                                                                 '97';
    //iacic_MaterialSurchargeSspecialMaterials, //       Surcharge for (special) materials.                                                                                                                                         '98';
    //iacic_Surcharge, //       An additional amount added to the usual charge.                                                                                                                                                     '99';
    iacic_SpecialRebate, //       A return of part of an amount paid for goods or services, serving as a reduction or discount.                                                                                                   '100';
    //iacic_CarbonFootprintCharge, //       A monetary amount charged for carbon footprint related to a regulatory requirement.                                                                                                     '101';
    iacic_FixedLongTerm, //       A fixed long term allowance or charge.                                                                                                                                                          '102';
    iacic_Temporary, //       A temporary allowance or charge.                                                                                                                                                                    '103';
    iacic_Standard, //       The standard available allowance or charge.                                                                                                                                                          '104';
    iacic_YearlyTurnover //       An allowance or charge based on yearly turnover.                                                                                                                                               '105';
    //iacic_WithheldTaxesAndSocialSecurityContributions//       The amount of taxes and contributions for social security, that is subtracted from the payable amount as it is to be paid separately.                             '106';
    );

  //cbc:ChargeIndicator = true
  //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:untdid.7161_3
  TInvoiceSpecialServiceDescriptionCode = (issdc_None,
                        issdc_AA_Advertising, //The service of providing advertising.
                        issdc_AAA_Telecommunication, //The service of providing telecommunication activities and/or faclities.
                        issdc_ABK_Miscellaneous,	//Miscellaneous services.
                        issdc_ABL_AdditionalPackaging, //The service of providing additional packaging.
                        issdc_ADR_OtherServices, //A code indicating that other non-specific services are in operation.
                        issdc_ADT_Pickup, //The service of picking up or collection of goods.
                        issdc_FC_FreightService, //The service of moving goods, by whatever means, from one place to another.
                        issdc_FI_Financing, //The service of providing financing.
                        issdc_LA_Labelling, //Labelling service.
                        issdc_PC_Packing //The service of packing.
                        );

  //Nur ein Teil der Codes ist erlaubt
  //Die Codes fuer die Umsatzsteuerkategorie sind Folgende:
  //- S = Umsatzsteuer faellt mit Normalsatz an
  //- Z = nach dem Nullsatz zu versteuernde Waren
  //- E = Steuerbefreit
  //- AE = Umkehrung der Steuerschuldnerschaft
  //- K = Kein Ausweis der Umsatzsteuer bei innergemeinschaftlichen Lieferungen
  //- G = Steuer nicht erhoben aufgrund von Export ausserhalb der EU
  //Bei gewerblichen Endkunden im Reverse-Charge ist hier "AE" anzugeben.
  TInvoiceDutyTaxFeeCategoryCode = (idtfcc_None, //https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:untdid.5305_2
          //idtfcc_A_MixedTaxRate, //	Code specifying that the rate is based on mixed tax.
          //idtfcc_AA_LowerRate, //	Tax rate is lower than standard rate.
          //idtfcc_AB_ExemptForResale, //	A tax category code indicating the item is tax exempt when the item is bought for future resale.
          //idtfcc_AC_ValueAddedTaxVATNotNowDueForPayment, //	A code to indicate that the Value Added Tax (VAT) amount which is due on the current invoice is to be paid on receipt of a separate VAT payment request.
          //idtfcc_AD_ValueAddedTaxVATDueFromAPreviousInvoice, //	A code to indicate that the Value Added Tax (VAT) amount of a previous invoice is to be paid.
          idtfcc_AE_VATReverseCharge, //	Code specifying that the standard VAT rate is levied from the invoicee.
          //idtfcc_B_TransferredVAT, //	VAT not to be paid to the issuer of the invoice but directly to relevant tax authority.
          //idtfcc_C_DutyPaidBySupplier, //	Duty associated with shipment of goods is paid by the supplier; customer receives goods with duty paid.
          //idtfcc_D_ValueAddedTaxVATMmarginSchemeTravelAgents, //	Indication that the VAT margin scheme for travel agents is applied.
          idtfcc_E_ExemptFromTax, //	Code specifying that taxes are not applicable.
          //idtfcc_F_ValueAddedTaxVATMmarginSchemeSecondhandGoods, //	Indication that the VAT margin scheme for second-hand goods is applied.
          idtfcc_G_FreeExportItemTaxNotCharged, //	Code specifying that the item is free export and taxes are not charged.
          //idtfcc_H_HigherRate, //	Code specifying a higher rate of duty or tax or fee.
          //idtfcc_I_ValueAddedTaxVATMarginSchemeWorksOfArt, // Margin scheme - Works of art	Indication that the VAT margin scheme for works of art is applied.
          //idtfcc_J_ValueAddedTaxVATMarginSchemeCollectorsItemsAndAntiques, //	Indication that the VAT margin scheme for collector s items and antiques is applied.
          idtfcc_K_VATExemptForEEAIntracommunitySupplyOfGoodsAndServices, //	A tax category code indicating the item is VAT exempt due to an intra-community supply in the European Economic Area. Der Code „K“ steht in der Hashtag#XRechnung für „VAT exempt for EEA intra-community supply of goods and services“ – also für die Umsatzsteuerbefreiung bei grenzüberschreitenden Lieferungen und Dienstleistungen innerhalb des Europäischen Wirtschaftsraums (Hashtag#EWR).
          idtfcc_L_CanaryIslandsGeneralIndirectTax, //	Impuesto General Indirecto Canario (IGIC) is an indirect tax levied on goods and services supplied in the Canary Islands (Spain) by traders and professionals, as well as on import of goods.
          idtfcc_M_TaxForProductionServicesAndImportationInCeutaAndMelilla, //	Impuesto sobre la Produccion, los Servicios y la Importacion (IPSI) is an indirect municipal tax, levied on the production, processing and import of all kinds of movable tangible property, the supply of services and the transfer of immovable property located in the cities of Ceuta and Melilla.
          idtfcc_O_ServicesOutsideScopeOfTax, //	Code specifying that taxes are not applicable to the services.
          idtfcc_S_StandardRate, //	Code specifying the standard rate.
          idtfcc_Z_ZeroRatedGoods);

  TInvoiceAllowanceCharge = class(TOBject)
  public
    ChargeIndicator : Boolean;
    ReasonCodeAllowance : TInvoiceAllowanceOrChargeIdentCode;
    ReasonCodeCharge : TInvoiceSpecialServiceDescriptionCode;
    Reason : String;
    BaseAmount : Currency;
    MultiplierFactorNumeric : double;
    Amount : Currency;
    TaxPercent : double;
    TaxCategory : TInvoiceDutyTaxFeeCategoryCode;
    //Befreiungsgrund nur auf Dokumentebene (BG-20/BG-21) und nur ZUGFeRD/Factur-X EXTENDED.
    //Muss mit BT-120/BT-121 der Steueraufschluesselung uebereinstimmen, sonst zaehlt
    //der Nachlass/Zuschlag nicht zur Basis BT-116 (BR-FXEXT-xx-08rev, Issue #100)
    TaxExemptionReason : String; //ram:CategoryTradeTax/ram:ExemptionReason
    TaxExemptionReasonCode : String; //ram:CategoryTradeTax/ram:ExemptionReasonCode (VATEX), z. B. VATEX-EU-IC
  end;

  TInvoiceAllowanceCharges = class(TObjectList)
  protected
    function GetItem(Index: TInvoiceListItemType): TInvoiceAllowanceCharge;
    procedure SetItem(Index: TInvoiceListItemType; AItem: TInvoiceAllowanceCharge);
  public
	  function  Extract(Item: TObject): TInvoiceAllowanceCharge;
	  function  First: TInvoiceAllowanceCharge;
	  function  Last: TInvoiceAllowanceCharge;
	  property  Items[Index: TInvoiceListItemType]: TInvoiceAllowanceCharge read GetItem write SetItem; default;
  public
    function AddAllowanceCharge : TInvoiceAllowanceCharge;
  end;

  TInvoiceLines = class;

  TInvoiceLineItemAttribute = class(TObject)
  public
    Name : String; //BT-160
    Value : String; //BT-161
  end;

  TInvoiceLineItemAttributes = class(TObjectList)
  protected
    function GetItem(Index: TInvoiceListItemType): TInvoiceLineItemAttribute;
    procedure SetItem(Index: TInvoiceListItemType; AItem: TInvoiceLineItemAttribute);
  public
	  function  Extract(Item: TObject): TInvoiceLineItemAttribute;
	  function  First: TInvoiceLineItemAttribute;
	  function  Last: TInvoiceLineItemAttribute;
	  property  Items[Index: TInvoiceListItemType]: TInvoiceLineItemAttribute read GetItem write SetItem; default;
  public
    function  AddItemAttribute : TInvoiceLineItemAttribute;
  end;

  TInvoiceLineItemClassification = class(TObject)
  public
    ClassCode : String;      //BT-158 Kennung der Artikelklassifizierung, z.B. FRACHT
    ListID : String;         //BT-158-1 Pflicht wenn ClassCode gesetzt (UNTDID 7143), z.B. GB
    ListVersionID : String;  //BT-158-2 optional, Version des Schemas
    ClassificationName : String; //nur ZUGFeRD/Factur-X EXTENDED (ram:ClassName), sonst unzulaessig
  end;

  TInvoiceLineItemClassifications = class(TObjectList)
  protected
    function GetItem(Index: TInvoiceListItemType): TInvoiceLineItemClassification;
    procedure SetItem(Index: TInvoiceListItemType; AItem: TInvoiceLineItemClassification);
  public
	  function  Extract(Item: TObject): TInvoiceLineItemClassification;
	  function  First: TInvoiceLineItemClassification;
	  function  Last: TInvoiceLineItemClassification;
	  property  Items[Index: TInvoiceListItemType]: TInvoiceLineItemClassification read GetItem write SetItem; default;
  public
    function  AddItemClassification : TInvoiceLineItemClassification;
  end;

  //BT-X-8 Untertyp der Rechnungsposition (ram:LineStatusReasonCode), nur ZUGFeRD/Factur-X EXTENDED
  //- DETAIL : regulaere Position, zaehlt in die Summen (Standard)
  //- GROUP : Zwischensumme ueber ihre Unterpositionen, zaehlt nicht in die Summen
  //- INFORMATION : reine Information, zaehlt nicht in die Summen
  TInvoiceLineStatusReasonCode = (ilsrc_None, ilsrc_Detail, ilsrc_Group, ilsrc_Information);

  TInvoiceLine = class(TObject) // insgesamt BG-25
  public
    ID : String; //BT-126 Positionsnummer
    GlobalID_EAN_GTIN: String; //BG-31, BT-157 GTIN/EAN
    Note : String; //BT-127 Hinweis
    ObjectIdentifier : String; //BT-128 Objektkennung auf Ebene der Rechnungsposition, vom Verkaeufer vergeben
    ObjectIdentifierSchemeID : String; //BT-128-1 Kennung des Schemas, Codeliste UNTDID 1153, z.B. ON = Bestellnummer des Kaeufers
    Name : String; //BG-31, BT-153 Kurztext
    Description : String; //BG-31, BT-154 Laengere Beschreibung
    Quantity : double; //BT-129 Menge
    UnitCode : TInvoiceUnitCode; //BT-130 Mengeneinheit
    //BT-130 Code der Mengeneinheit als Text (UN/ECE Rec 20, Rec 21 mit X davor) fuer Einheiten,
    //die TInvoiceUnitCode nicht kennt, z.B. E48. Nicht leer: beim Schreiben wird dieser Code
    //statt UnitCode ausgegeben. Beim Lesen wird er gesetzt, wenn TInvoiceUnitCode den Code der
    //Datei nicht kennt, UnitCode ist dann wie bisher iuc_one. Der Code wird nicht geprueft.
    UnitCodeText : String;
    SellersItemIdentification : String; //BG-31, BT-155 Artikelnummer, vom Verkaeufer vergeben
    BuyersItemIdentification : String; //BG-31, BT-156 Artikelkennung, vom Kaeufer vergeben
    OrderNumber : String; //BT-X-21 Bestellnummer vom Kaeufer - Nur ZUGFeRD/Factur-X
    OrderLineReference : String; //BT-132 Referenz zur Bestellposition, vom Kaeufer vergeben
    BuyerAccountingReference : String; //BT-133 Buchungsreferenz des Kaeufers für die Rechnungsposition, vom Kaeufer vergeben
    TaxPercent : double; //BG-30, BT-152 MwSt
    TaxCategory : TInvoiceDutyTaxFeeCategoryCode; //BG-30, BT-151 MwSt-Einordnung
    TaxExemptionReason : String; //nur ZUGFeRD/Factur-X EXTENDED
    TaxExemptionReasonCode : String; //nur ZUGFeRD/Factur-X EXTENDED, Code (VATEX), muss mit BT-121 uebereinstimmen
    // BG-29 Detailinformationen zum (Artikel-)-Preis
    GrossPriceAmount : double; //BG-29, BT-148 Brutto-Einzelpreis
    DiscountOnTheGrossPrice : double; //BG-29, BT-147 Rabatt auf den Bruttopreis ergibt Nettopreis, nur ein Rabatt moeglich wegen UBL, obwohl CII mehrere erlaubt
    NetPriceAmount : double; //BG-29, BT-146 Netto-Einzelpreis
    BaseQuantity : double; //BG-29, BT-149 Preiseinheit
    BaseQuantityUnitCode : TInvoiceUnitCode; //BG-29, BT-150 Preiseinheit Mengeneinheit
    BaseQuantityUnitCodeText : String; //BG-29, BT-150 als Text, siehe UnitCodeText
    LineAmount : Currency; //BT-131 Gesamtbetrag des Postens ohne MwSt
    AllowanceCharges : TInvoiceAllowanceCharges; // BG-27 (BT-136..BT-140) und BG-28 (BT-141..BT-145)
    InvoiceLinePeriodStartDate : TDate; //BG-26, BT-134 Leistungszeitraum Beginn
    InvoiceLinePeriodEndDate : TDate; //BG-26, BT-135 Leistungszeitraum Ende
    ItemClassifications : TInvoiceLineItemClassifications; //BG-31, BT-158 "Kennung der Artikelklassifizierung", (0..n)
    OriginTradeCountry : String; //BG-31, BT-159 Artikelherkunftsland z.B. DE
    ItemAttributes : TInvoiceLineItemAttributes; //BG-31:BG-32 (BT-160..BT-161)

    // Lieferangaben je Position, z.B. fuer Sammelrechnungen ueber mehrere Lieferscheine.
    // NUR ZUGFeRD/Factur-X EXTENDED (ram:SpecifiedLineTradeDelivery). EN16931, XRechnung
    // (UBL und CII) und Peppol kennen diese Angaben auf Positionsebene nicht, dort werden
    // die Felder beim Schreiben ignoriert, ConsistencyCheck meldet dann ccLineDeliveryOnlyExtended.
    // Rechnungsweit: DeliveryReceiptNumberExtended,
    // DeliveryReceiptDateExtended und DeliveryInformation.ActualDeliveryDate am TInvoice.
    DeliveryNoteNumber : String; //BT-X-92 Lieferscheinnummer der Position, nur EXTENDED
    DeliveryNoteLineID : String; //BT-X-93 Positionsnummer auf dem Lieferschein, nur EXTENDED, nur zusammen mit DeliveryNoteNumber
    DeliveryNoteDate : TDate;    //BT-X-94 Lieferscheindatum der Position, nur EXTENDED, nur zusammen mit DeliveryNoteNumber
    ActualDeliveryDate : TDate;  //Tatsaechliches Lieferdatum der Position, nur EXTENDED

    // Unterpositionen, z.B. Titel/Positionsgruppen
    // - XRechnung UBL (Extension): cac:SubInvoiceLine, der Betrag der Oberposition zaehlt
    //   in die Summe der Positionen (BT-106), die Unterpositionen nicht.
    // - ZUGFeRD/Factur-X EXTENDED: flache Positionen mit ParentLineID (BT-X-304), nur die
    //   DETAIL-Positionen zaehlen in BT-106. Eine Oberposition (GROUP) muss genau die Summe
    //   ihrer DETAIL- und GROUP-Unterpositionen tragen (BR-FXEXT-08), Unterpositionen
    //   muessen vollstaendige Positionen sein (Menge, Nettopreis, Steuerkategorie).
    //   ConsistencyCheck prueft das (ccSubInvoiceLineAmountMismatch).
    // - XRechnung CII und ZUGFeRD EN16931 kennen keine Unterpositionen (ccSubInvoiceLinesNotSupported).
    SubInvoiceLines : TInvoiceLines;
    // BT-X-8, nur EXTENDED. Bei ilsrc_None leitet der Schreibcode den Wert aus der
    // Struktur ab: mit Unterpositionen GROUP, als Unterposition DETAIL, sonst nichts.
    // Beim Lesen wird der Wert aus der Datei uebernommen.
    LineStatusReasonCode : TInvoiceLineStatusReasonCode;
  public
    constructor Create;
    destructor Destroy; override;
  end;

  TInvoiceLines = class(TObjectList)
  protected
    function GetItem(Index: TInvoiceListItemType): TInvoiceLine;
    procedure SetItem(Index: TInvoiceListItemType; AItem: TInvoiceLine);
  public
	  function  Extract(Item: TObject): TInvoiceLine;
	  function  First: TInvoiceLine;
	  function  Last: TInvoiceLine;
	  property  Items[Index: TInvoiceListItemType]: TInvoiceLine read GetItem write SetItem; default;
  public
    function AddInvoiceLine : TInvoiceLine;
  end;

  TInvoiceTaxAmount = class(TObject)
  public
    TaxableAmount : Currency;
    TaxAmount : Currency;
    TaxPercent : double;
    TaxCategory : TInvoiceDutyTaxFeeCategoryCode;
    TaxExemptionReason : String; //sollte gesetzt werden bei TaxCategory = AE,E,O,Z
    TaxExemptionReasonCode : String; //BT-121 Code fuer den Befreiungsgrund (VATEX), z. B. VATEX-EU-AE
  public
    constructor Create;
  end;

  TInvoiceTaxAmounts = class(TObjectList)
  protected
    function GetItem(Index: TInvoiceListItemType): TInvoiceTaxAmount;
    procedure SetItem(Index: TInvoiceListItemType; AItem: TInvoiceTaxAmount);
  public
	  function  Extract(Item: TObject): TInvoiceTaxAmount;
	  function  First: TInvoiceTaxAmount;
	  function  Last: TInvoiceTaxAmount;
	  property  Items[Index: TInvoiceListItemType]: TInvoiceTaxAmount read GetItem write SetItem; default;
  public
    function AddTaxAmountIfTaxExists(_TaxPercent : double; _TaxableAmount,_TaxAmount : Currency) : Boolean;
    function AddTaxAmount : TInvoiceTaxAmount;
  end;

  TInvoiceAddress = class(TObject)
  public
    StreetName : String;
    AdditionalStreetName : String;
    City : String;
    PostalZone : String;
    CountrySubentity : String;
    AddressLine : String;
    CountryCode : String;
    procedure Clear;
  end;

  TInvoiceAccountingParty = class(TObject)
  public
    Name : String; //BT-28 Handelsname des Verkäufers wenn abweichend
    RegistrationName : String; //BT-27 Vollständiger Name der Verkäufers/Käufers (Firma)
    CompanyID : String; //BT-30 Verkaeufer / BT-47 Kaeufer Handelsregisternummer

    Address : TInvoiceAddress;

    //Die Kennung wird ohne schemeID ausgegeben, eine GLN oder eine andere Kennung aus der ICD-Liste
    //gehoert in GlobalIdentifierSellerBuyer. Unter Peppol wird eine ID mit schemeID 0088 auf eine
    //gueltige GLN-Pruefziffer geprueft (PEPPOL-COMMON-R040), eine Kreditor-Nr. scheitert dort.
    //In UBL ist je Partei nur eine Kennung zulaessig (Kaeufer UBL-SR-16, Verkaeufer VD-Valitool-23),
    //in CII gilt das fuer den Kaeufer (CII-SR-450) - dort hat jeweils die GlobalID Vorrang.
    //Die Glaeubiger-ID (BT-90) belegt beim Verkaeufer ebenfalls eine cac:PartyIdentification,
    //unterschieden ueber schemeID SEPA. KoSIT prueft beide Arten getrennt, valitool.org zaehlt sie
    //zusammen und meldet dann VD-Valitool-23. Beide werden trotzdem geschrieben, BT-90 hat in UBL
    //keine andere Abbildung.
    //Beim Lesen landet jede ID mit schemeID ausser SEPA in GlobalIdentifierSellerBuyer.
    IdentifierSellerBuyer : String; //BT-29 Kreditor-Nr AccountingSupplierParty / BT-46 Debitor-Nr AccountingCustomerParty
    GlobalIdentifierSellerBuyer : String; //BT-29-0, BT-46-0, optional, CII: ram:GlobalID, UBL: cac:PartyIdentification/cbc:ID mit schemeID
    GlobalIdentifierSellerBuyerSchemeID : String; //BT-29-1, BT-46-1, Default 0088 (GLN), Werte 0021 : SWIFT, 0088 : EAN/GLN, 0060 : DUNS, 0177 : ODETTE
    BankAssignedCreditorIdentifier : String; //Glaeubiger-ID (BT-90)

    VATCompanyID : String;   //BT-31 Verkaeufer / BT-48 Kaeufer UStID
    VATCompanyNumber: String;//BT-32 Steuernummer

    ContactName : String;
    ContactTelephone : String;
    ContactElectronicMail : String;
    AdditionalLegalInformationSeller : String; //BT-33 Weitere rechtliche Informationen zum Verkaeufer
    ElectronicAddressSellerBuyer : String; //BT-34, BT-49 Pflicht
    ElectronicAddressSellerBuyerSchemeID : String; //EM E-Mail (nicht bei Peppol https://docs.peppol.eu/poacc/billing/3.0/codelist/eas/), 9930 Peppol-ID, Pflicht
  public
    constructor Create;
    destructor Destroy; override;
    procedure Clear;
  end;

  TInvoiceDeliveryInformation = class(TObject)
  public
    Name : String; //BT-70
    LocationIdentifier : String; //BT-71-0 CII, BT-71 UBL, optional Ein Bezeichner fuer den Ort, an den die Waren geliefert oder an dem die Dienstleistungen erbracht werden.
    LocationIdentifierSchemeID : String; //BT-71-0 CII, BT-71 UBL, optional Schema des LocationIdentifier, Standard 0088 (GLN nach ISO/IEC 6523), leer = ohne Schema (UBL ohne schemeID, CII ram:ID statt ram:GlobalID), Werte 0021 : SWIFT, 0088 : EAN, 0060 : DUNS, 0177 : ODETTE
    Address : TInvoiceAddress;
    ActualDeliveryDate : TDate; //BT-72 Lieferdatum
  public
    constructor Create;
    destructor Destroy; override;
    procedure Clear;
  end;

  //BG-10 Zahlungsempfaenger, nur anzugeben, wenn er vom Verkaeufer abweicht (z.B. Factoring)
  //Wird nur geschrieben, wenn mindestens ein Feld belegt ist. Ist BG-10 vorhanden, ist BT-59 Pflicht (BR-17).
  TInvoicePayeeParty = class(TObject)
  public
    Name : String; //BT-59 Name des Zahlungsempfaengers
    //BT-60 Kennung des Zahlungsempfaengers
    //CII: ohne SchemeID als ram:ID, mit SchemeID als ram:GlobalID
    //UBL: cac:PartyIdentification/cbc:ID, SchemeID optional. Nicht SEPA: die Glaeubiger-ID (BT-90)
    //gehoert nach AccountingSupplierParty.BankAssignedCreditorIdentifier
    Identifier : String;
    IdentifierSchemeID : String; //BT-60-1 optional, Werte aus ICD-Liste (ISO/IEC 6523), z.B. 0088 GLN
    CompanyID : String; //BT-61 Kennung der rechtlichen Registrierung (z.B. Handelsregisternummer)
    CompanyIDSchemeID : String; //BT-61-1 optional, Werte aus ICD-Liste (ISO/IEC 6523)
  public
    constructor Create;
    procedure Clear;
    function IsEmpty : Boolean;
  end;

  TInvoicePrecedingInvoiceReference = class(TObject)
  public
    ID : String;
    IssueDate : TDate;
  end;

  TInvoicePrecedingInvoiceReferences = class(TObjectList)
  protected
    function GetItem(Index: TInvoiceListItemType): TInvoicePrecedingInvoiceReference;
    procedure SetItem(Index: TInvoiceListItemType; AItem: TInvoicePrecedingInvoiceReference);
  public
	  function  Extract(Item: TObject): TInvoicePrecedingInvoiceReference;
	  function  First: TInvoicePrecedingInvoiceReference;
	  function  Last: TInvoicePrecedingInvoiceReference;
	  property  Items[Index: TInvoiceListItemType]: TInvoicePrecedingInvoiceReference read GetItem write SetItem; default;
  public
    function AddPrecedingInvoiceReference : TInvoicePrecedingInvoiceReference;
    function IndexOfPrecedingInvoiceReference(const _ID : String) : Integer;
  end;

  //Auswahl aus https://www.xrepository.de/details/urn:xoev-de:kosit:codeliste:untdid.4451_4#version
  TInvoiceNoteSubjectCode = (
    insc_None, //Freitext
    insc_AAI,  //Allgemeine Informationen
    insc_AAJ,  //Zusaetzliche Konditionen zum Kauf - Der Verkaeufer bleibt Eigentuemer der Waren bis zur vollstaendigen Erfuellung der Kaufpreisforderung.
    insc_AAK,  //Preiskonditionen Informationen zu den erwarteten bzw. gegebenen Preiskonditionen. Es bestehen Rabatt- oder Bonusvereinbarungen.
    insc_SUR,  //Anmerkungen des Verkaeufers
    insc_REG,  //Regulatorische Informationen
    insc_ABL,  //Rechtliche Informationen
    insc_TXD,  //Informationen zur Steuer
    insc_CUS,  //Zollinformationen
    insc_PMT,  //Payment Information Bürgschaften oder Sicherheitseinbehalte
    insc_BLP   //Gesetzliche Vorschriften (Legislation), z. B. Aufbewahrungspflicht nach §14b UStG
    );

  TInvoiceNote = class(Tobject)
  public
    Content : String;
    SubjectCode : TInvoiceNoteSubjectCode;
  public
    constructor Create;
  end;

  TInvoiceNotes = class(TObjectList)
  protected
    function GetItem(Index: TInvoiceListItemType): TInvoiceNote;
    procedure SetItem(Index: TInvoiceListItemType; AItem: TInvoiceNote);
  public
	  function  Extract(Item: TObject): TInvoiceNote;
	  function  First: TInvoiceNote;
	  function  Last: TInvoiceNote;
	  property  Items[Index: TInvoiceListItemType]: TInvoiceNote read GetItem write SetItem; default;
  public
    function AddNote: TInvoiceNote;
    function NodeContentsAsText : String;
    procedure ReplaceContentWith(_Content : String);
  end;

  TInvoicePaymentType = class(TObject)
  public
    PaymentMeansCode : TInvoicePaymentMeansCode;
    PaymentMeansInformation : String;
    FinancialAccount : String; //sowohl Payee (Ueberweisung 58) als auch Payer (Lastschrift 59) oder CreditCard
    FinancialAccountName : String; //sowohl Payee (Ueberweisung 58) als auch Payer (Lastschrift 59) oder CreditCard Holder
    FinancialInstitutionBranch : String; //BIC sowohl Payee (Ueberweisung 58) als auch Payer (Lastschrift 59)
  public
    constructor Create;
  end;

  TInvoicePaymentTypeList = class(TObjectList)
  protected
    function GetItem(Index: TInvoiceListItemType): TInvoicePaymentType;
    procedure SetItem(Index: TInvoiceListItemType; AItem: TInvoicePaymentType);
  public
	  function  Extract(Item: TObject): TInvoicePaymentType;
	  function  First: TInvoicePaymentType;
	  function  Last: TInvoicePaymentType;
    function  AddPaymentType : TInvoicePaymentType;
	  property  Items[Index: TInvoiceListItemType]: TInvoicePaymentType read GetItem write SetItem; default;
  end;

  TInvoice = class(TObject)
  public
    ProfileID : String; //BT-23 //Identifiziert den Geschäftsprozesskontext, in dem die Transaktion erscheint, damit der Käufer die Rechnung angemessen bearbeiten kann.
    InvoiceNumber : String;  //BT-1 Rechnungsnummer
    InvoiceIssueDate : TDate; //BT-2 Rechnungsdatum
    InvoiceDueDate : TDate; //BT-9 Faelligkeitsdatum
    InvoicePeriodStartDate : TDate; //BG-14, BT-73 Leistungszeitraum Beginn
    InvoicePeriodEndDate : TDate; //BG-14, BT-74 Leistungszeitraum Ende
    InvoiceTypeCode : TInvoiceTypeCode; // BT-3
    // BT-4 gibt es nicht!
    InvoiceCurrencyCode : String; //BT-5 EUR
    TaxCurrencyCode : String;     //BT-6 EUR
    BuyerReference : String; //BT-10 Pflicht - Leitweg-ID - https://leitweg-id.de/home/ wird vom Rechnungsempfaenger dem Rechnungsersteller zur Verfuegung gestellt
    Notes : TInvoiceNotes; //BG-1, BT-21..BT-22 Hinweise zur Rechnung allgemein
    SellerOrderReference : String; //BT-14 Auftragsnummer der Verkaeufers
    PurchaseOrderReference : String; //BT-13 Bestellnummer oder Vertragsnummer des Kaeufers
    ProjectReference : String; //BT-11
    ReceiptDocumentReference : String; //BT-15
    ContractDocumentReference : String; //BT-12
    //BT-16 ist die Versandanzeigereferenz (ram:DespatchAdviceReferencedDocument, cac:DespatchDocumentReference)
    //und nicht die Lieferscheinnummer, diese steht als BT-X-202 in ram:DeliveryNoteReferencedDocument
    DeliveryReceiptNumber : String; //BT-16 Versandanzeigereferenz XRechnung CII, UBL
    DeliveryReceiptDate : TDate;    //BT-X-200 Datum der Versandanzeige ZUGFeRD-CII-Extended, XRechnung CII u UBL nicht unterstuetzt
    DeliveryReceiptNumberExtended : String; //BT-X-202 Lieferscheinnummer ZUGFeRD-CII-Extended, Falls man es benötigt
    DeliveryReceiptDateExtended : TDate;    //BT-X-203 Lieferscheindatum ZUGFeRD-CII-Extended, Falls man es benötigt
    BuyerAccountingReference : String; //BT-19 Buchungsreferenz des Kaeufers für die Rechnung UBL ein Wert, CII Liste

    AccountingSupplierParty : TInvoiceAccountingParty;
    AccountingCustomerParty : TInvoiceAccountingParty;
    DeliveryInformation : TInvoiceDeliveryInformation;
    PayeeParty : TInvoicePayeeParty; //BG-10 Zahlungsempfaenger, optional

    PaymentID : String; //Verwendungszweck der Ueberweisung/Lastschrift
    PaymentTypes : TInvoicePaymentTypeList; //Zahlungswege
    PaymentMandateID : String; //Lastschrift (59) Mandatsreferenz BT-89 !!Nur eine pro Rechnung moeglich

    //Infos unter
    //https://www.e-rechnung-bund.de/wp-content/uploads/2023/04/Angabe-Skonto-Upload.pdf
    PaymentTermsType : TInvoicePaymentTermsType;
    PaymentTermNetNote : String;
    PaymentTermCashDiscount1Days : Integer;
    PaymentTermCashDiscount1Percent : double;
    PaymentTermCashDiscount1Base : Currency; //Anderer Betrag als der Rechnungsbetrag
    PaymentTermCashDiscount1ActualAmount : Currency; //Nur ZUGFeRD/Factur-X: Muss immer Basis * Prozent ergeben
    PaymentTermCashDiscount2Days : Integer;
    PaymentTermCashDiscount2Percent : double;
    PaymentTermCashDiscount2Base : Currency; //Anderer Betrag als der Rechnungsbetrag
    PaymentTermCashDiscount2ActualAmount : Currency; //Nur ZUGFeRD/Factur-X: Muss immer Basis * Prozent ergeben
    PaymentTermCashDiscount3Days : Integer;
    PaymentTermCashDiscount3Percent : double;
    PaymentTermCashDiscount3Base : Currency; //Anderer Betrag als der Rechnungsbetrag
    PaymentTermCashDiscount3ActualAmount : Currency; //Nur ZUGFeRD/Factur-X: Muss immer Basis * Prozent ergeben

    InvoiceLines : TInvoiceLines;

    Attachments : TInvoiceAttachmentList; //BG-24

    PrepaidPayments : TInvoicePrepaidPaymentList; //BG-DEX-09 Third Party Payment Extension NUR XRechnung UBL !!!! https://blog.seeburger.com/de/xrechnung-2-3-1-gueltig-ab-dem-01-08-2023/
    AllowanceCharges : TInvoiceAllowanceCharges; //Nachlaesse, Zuschlaege
    PrecedingInvoiceReferences : TInvoicePrecedingInvoiceReferences;

    TaxAmountTotal : Currency;
    TaxAmountSubtotals : TInvoiceTaxAmounts;

    LineAmount : Currency;            //BT-106
    TaxExclusiveAmount : Currency;    //BT-109
    TaxInclusiveAmount : Currency;    //BT-112
    AllowanceTotalAmount : Currency;  //BT-107
    ChargeTotalAmount : Currency;     //BT-108
    PrepaidAmount : Currency;         //BT-113
    PayableRoundingAmount : Currency; //BT-114
    PayableAmount : Currency;         //BT-115 = BT-112 - BT-113 + BT-114 + Summe BT-DEX-002
  public
    constructor Create;
    destructor Destroy; override;
    procedure Clear;
  end;

implementation

{ TInvoice }

constructor TInvoice.Create;
begin
  PaymentTypes := TInvoicePaymentTypeList.Create;
  InvoiceLines := TInvoiceLines.Create;
  Attachments := TInvoiceAttachmentList.Create;
  PrepaidPayments := TInvoicePrepaidPaymentList.Create;
  AllowanceCharges := TInvoiceAllowanceCharges.Create;
  PrecedingInvoiceReferences := TInvoicePrecedingInvoiceReferences.Create;
  TaxAmountSubtotals := TInvoiceTaxAmounts.Create;
  Notes := TInvoiceNotes.Create;
  AccountingSupplierParty := TInvoiceAccountingParty.Create;
  AccountingCustomerParty := TInvoiceAccountingParty.Create;
  DeliveryInformation := TInvoiceDeliveryInformation.Create;
  PayeeParty := TInvoicePayeeParty.Create;
  PaymentTermsType := iptt_None;
  Clear;
end;

destructor TInvoice.Destroy;
begin
  if Assigned(PaymentTypes) then begin PaymentTypes.Free; PaymentTypes := nil; end;
  if Assigned(InvoiceLines) then begin InvoiceLines.Free; InvoiceLines := nil; end;
  if Assigned(Attachments) then begin Attachments.Free; Attachments := nil; end;
  if Assigned(PrepaidPayments) then begin PrepaidPayments.Free; PrepaidPayments := nil; end;
  if Assigned(AllowanceCharges) then begin AllowanceCharges.Free; AllowanceCharges := nil; end;
  if Assigned(PrecedingInvoiceReferences) then begin PrecedingInvoiceReferences.Free; PrecedingInvoiceReferences := nil; end;
  if Assigned(TaxAmountSubtotals) then begin TaxAmountSubtotals.Free; TaxAmountSubtotals := nil; end;
  if Assigned(Notes) then begin Notes.Free; Notes := nil; end;
  if Assigned(AccountingSupplierParty) then begin AccountingSupplierParty.Free; AccountingSupplierParty := nil; end;
  if Assigned(AccountingCustomerParty) then begin AccountingCustomerParty.Free; AccountingCustomerParty := nil; end;
  if Assigned(DeliveryInformation) then begin DeliveryInformation.Free; DeliveryInformation := nil; end;
  if Assigned(PayeeParty) then begin PayeeParty.Free; PayeeParty := nil; end;
  inherited;
end;

procedure TInvoice.Clear;
begin
  ProfileID := 'urn:fdc:peppol.eu:2017:poacc:billing:01:1.0';
  InvoiceLines.Clear;
  Attachments.Clear;
  
  InvoiceNumber := '';
  InvoiceIssueDate := 0;
  InvoiceDueDate := 0;
  InvoicePeriodStartDate := 0;
  InvoicePeriodEndDate := 0;
  InvoiceTypeCode := TInvoiceTypeCode.itc_None;
  InvoiceCurrencyCode := '';
  TaxCurrencyCode := '';
  BuyerReference := '';
  Notes.Clear;
  SellerOrderReference := '';
  PurchaseOrderReference := '';
  ProjectReference := '';
  ReceiptDocumentReference := '';
  ContractDocumentReference := '';
  DeliveryReceiptNumber := '';
  DeliveryReceiptDate := 0;
  DeliveryReceiptNumberExtended := '';
  DeliveryReceiptDateExtended := 0;
  BuyerAccountingReference := '';
  
  AccountingSupplierParty.Clear;
  AccountingCustomerParty.Clear;
  DeliveryInformation.Clear;
  PayeeParty.Clear;
  
  PaymentID := '';
  PaymentTypes.Clear;
  PaymentMandateID := '';
  PaymentTermsType := iptt_None;
  PaymentTermNetNote := '';
  PaymentTermCashDiscount1Days := 0;
  PaymentTermCashDiscount1Percent := 0;
  PaymentTermCashDiscount1Base := 0;
  PaymentTermCashDiscount1ActualAmount := 0;
  PaymentTermCashDiscount2Days := 0;
  PaymentTermCashDiscount2Percent := 0;
  PaymentTermCashDiscount2Base := 0;
  PaymentTermCashDiscount2ActualAmount := 0;
  PaymentTermCashDiscount3Days := 0;
  PaymentTermCashDiscount3Percent := 0;
  PaymentTermCashDiscount3Base := 0;
  PaymentTermCashDiscount3ActualAmount := 0;
  
  PrepaidPayments.Clear;
  AllowanceCharges.Clear;
  PrecedingInvoiceReferences.Clear;
  
  TaxAmountTotal := 0;
  TaxAmountSubtotals.Clear;

  LineAmount := 0;
  TaxExclusiveAmount := 0;
  TaxInclusiveAmount := 0;
  AllowanceTotalAmount := 0;
  ChargeTotalAmount := 0;
  PrepaidAmount := 0;
  PayableRoundingAmount := 0;
  PayableAmount := 0;
end;

{ TInvoiceLines }

function TInvoiceLines.Extract(Item: TObject): TInvoiceLine;
begin Result := TInvoiceLine(inherited Extract(Item)); end;

function TInvoiceLines.First: TInvoiceLine;
begin if Count = 0 then Result := nil else Result := TInvoiceLine(inherited First); end;

function TInvoiceLines.GetItem(Index: TInvoiceListItemType): TInvoiceLine;
begin Result := TInvoiceLine(inherited Items[Index]); end;

function TInvoiceLines.Last: TInvoiceLine;
begin if Count = 0 then Result := nil else Result := TInvoiceLine(inherited Last); end;

procedure TInvoiceLines.SetItem(Index: TInvoiceListItemType; AItem: TInvoiceLine);
begin inherited Items[Index] := AItem; end;

function TInvoiceLines.AddInvoiceLine: TInvoiceLine;
begin
  Result := TInvoiceLine.Create;
  Add(Result);
end;

{ TInvoiceAllowanceCharges }

function TInvoiceAllowanceCharges.Extract(Item: TObject): TInvoiceAllowanceCharge;
begin Result := TInvoiceAllowanceCharge(inherited Extract(Item)); end;

function TInvoiceAllowanceCharges.First: TInvoiceAllowanceCharge;
begin if Count = 0 then Result := nil else Result := TInvoiceAllowanceCharge(inherited First); end;

function TInvoiceAllowanceCharges.GetItem(Index: TInvoiceListItemType): TInvoiceAllowanceCharge;
begin Result := TInvoiceAllowanceCharge(inherited Items[Index]); end;

function TInvoiceAllowanceCharges.Last: TInvoiceAllowanceCharge;
begin if Count = 0 then Result := nil else Result := TInvoiceAllowanceCharge(inherited Last); end;

procedure TInvoiceAllowanceCharges.SetItem(Index: TInvoiceListItemType; AItem: TInvoiceAllowanceCharge);
begin inherited Items[Index] := AItem; end;

function TInvoiceAllowanceCharges.AddAllowanceCharge: TInvoiceAllowanceCharge;
begin
  Result := TInvoiceAllowanceCharge.Create;
  Add(Result);
end;

{ TInvoicePrepaidPaymentList }

function TInvoicePrepaidPaymentList.Extract(Item: TObject): TInvoicePrepaidPayment;
begin Result := TInvoicePrepaidPayment(inherited Extract(Item)); end;

function TInvoicePrepaidPaymentList.First: TInvoicePrepaidPayment;
begin if Count = 0 then Result := nil else Result := TInvoicePrepaidPayment(inherited First); end;

function TInvoicePrepaidPaymentList.GetItem(Index: TInvoiceListItemType): TInvoicePrepaidPayment;
begin Result := TInvoicePrepaidPayment(inherited Items[Index]); end;

function TInvoicePrepaidPaymentList.Last: TInvoicePrepaidPayment;
begin if Count = 0 then Result := nil else Result := TInvoicePrepaidPayment(inherited Last); end;

procedure TInvoicePrepaidPaymentList.SetItem(Index: TInvoiceListItemType; AItem: TInvoicePrepaidPayment);
begin inherited Items[Index] := AItem; end;

function TInvoicePrepaidPaymentList.AddPrepaidPayment: TInvoicePrepaidPayment;
begin
  Result := TInvoicePrepaidPayment.Create;
  Add(Result);
end;

{ TInvoicePrecedingInvoiceReferences }

function TInvoicePrecedingInvoiceReferences.Extract(Item: TObject): TInvoicePrecedingInvoiceReference;
begin Result := TInvoicePrecedingInvoiceReference(inherited Extract(Item)); end;

function TInvoicePrecedingInvoiceReferences.First: TInvoicePrecedingInvoiceReference;
begin if Count = 0 then Result := nil else Result := TInvoicePrecedingInvoiceReference(inherited First); end;

function TInvoicePrecedingInvoiceReferences.GetItem(Index: TInvoiceListItemType): TInvoicePrecedingInvoiceReference;
begin Result := TInvoicePrecedingInvoiceReference(inherited Items[Index]); end;

function TInvoicePrecedingInvoiceReferences.Last: TInvoicePrecedingInvoiceReference;
begin if Count = 0 then Result := nil else Result := TInvoicePrecedingInvoiceReference(inherited Last); end;

procedure TInvoicePrecedingInvoiceReferences.SetItem(Index: TInvoiceListItemType; AItem: TInvoicePrecedingInvoiceReference);
begin inherited Items[Index] := AItem; end;

function TInvoicePrecedingInvoiceReferences.AddPrecedingInvoiceReference: TInvoicePrecedingInvoiceReference;
begin
  Result := TInvoicePrecedingInvoiceReference.Create;
  Add(Result);
end;

function TInvoicePrecedingInvoiceReferences.IndexOfPrecedingInvoiceReference(
  const _ID: String): Integer;
var
  i : Integer;
begin
  Result := -1;
  for i := 0 to Count-1 do
  if SameText(_ID,Items[i].ID) then
  begin
    Result := i;
    break;
  end;
end;

{ TInvoiceNote }

constructor TInvoiceNote.Create;
begin
  Content := '';
  SubjectCode := insc_None;
end;

{ TInvoiceNotes }

function TInvoiceNotes.Extract(Item: TObject): TInvoiceNote;
begin Result := TInvoiceNote(inherited Extract(Item)); end;

function TInvoiceNotes.First: TInvoiceNote;
begin if Count = 0 then Result := nil else Result := TInvoiceNote(inherited First); end;

function TInvoiceNotes.GetItem(Index: TInvoiceListItemType): TInvoiceNote;
begin Result := TInvoiceNote(inherited Items[Index]); end;

function TInvoiceNotes.Last: TInvoiceNote;
begin if Count = 0 then Result := nil else Result := TInvoiceNote(inherited Last); end;

procedure TInvoiceNotes.SetItem(Index: TInvoiceListItemType; AItem: TInvoiceNote);
begin inherited Items[Index] := AItem; end;

function TInvoiceNotes.AddNote: TInvoiceNote;
begin
  Result := TInvoiceNote.Create;
  Add(Result);
end;

function TInvoiceNotes.NodeContentsAsText: String;
var
  i : Integer;
begin
  Result := '';
  for i := 0 to Count-1 do
  begin
    Result := Result + Items[i].Content;
    if i < Count-1 then
      Result := Result + #13#10;
  end;
end;

procedure TInvoiceNotes.ReplaceContentWith(_Content: String);
begin
  Clear;
  if _Content <> '' then
    AddNote.Content := _Content;
end;

{ TInvoiceLine }

constructor TInvoiceLine.Create;
begin
  ID := '';
  GlobalID_EAN_GTIN := '';
  Note := '';
  ObjectIdentifier := '';
  ObjectIdentifierSchemeID := '';
  Name := '';
  Description := '';
  Quantity := 0;
  UnitCode := iuc_None;
  SellersItemIdentification := '';
  BuyersItemIdentification := '';
  OrderLineReference:= '';
  BuyerAccountingReference := '';
  TaxPercent := 0;
  TaxCategory := idtfcc_None;
  TaxExemptionReason := '';
  TaxExemptionReasonCode := '';
  GrossPriceAmount := 0;
  DiscountOnTheGrossPrice := 0;
  NetPriceAmount := 0;
  BaseQuantity := 0;
  BaseQuantityUnitCode := iuc_None;
  LineAmount := 0;
  AllowanceCharges := TInvoiceAllowanceCharges.Create;
  SubInvoiceLines := TInvoiceLines.Create;
  ItemAttributes := TInvoiceLineItemAttributes.Create;
  ItemClassifications := TInvoiceLineItemClassifications.Create;
  InvoiceLinePeriodStartDate := 0;
  InvoiceLinePeriodEndDate := 0;
  OriginTradeCountry := '';
  DeliveryNoteNumber := '';
  DeliveryNoteLineID := '';
  DeliveryNoteDate := 0;
  ActualDeliveryDate := 0;
end;

destructor TInvoiceLine.Destroy;
begin
  if Assigned(AllowanceCharges) then begin AllowanceCharges.Free; AllowanceCharges := nil; end;
  if Assigned(SubInvoiceLines) then begin SubInvoiceLines.Free; SubInvoiceLines := nil; end;
  if Assigned(ItemAttributes) then begin ItemAttributes.Free; ItemAttributes := nil; end;
  if Assigned(ItemClassifications) then begin ItemClassifications.Free; ItemClassifications := nil; end;
  inherited;
end;

{ TInvoiceUnitCodeHelper }

class function TInvoiceUnitCodeHelper.MapUnitOfMeasure(_UnitOfMeasure: String; out _Success: Boolean;
  _DefaultOnFailure: TInvoiceUnitCode): TInvoiceUnitCode;
begin
  //https://apps.datev.de/help-center/documents/1020477

  Result := _DefaultOnFailure;
  _Success := false;
  //SameText faltet nur A-Z: Umlaute vorher klein (STÜCK, SÄCKE, KÖPFE, FUß)
  _UnitOfMeasure := AnsiLowerCase(Trim(_UnitOfMeasure));
  //grosses scharfes S (U+1E9E) bildet CharLowerBuff nicht ab
  _UnitOfMeasure := StringReplace(_UnitOfMeasure,#$1E9E,#$00DF,[rfReplaceAll]);
  if _UnitOfMeasure = '' then
  begin
    Result := iuc_one;
    _Success := true;
    exit;
  end;

  if SameText(_UnitOfMeasure,'st') or
     SameText(_UnitOfMeasure,'st.') or
     SameText(_UnitOfMeasure,'stk.') or
     SameText(_UnitOfMeasure,'stk') or
     SameText(_UnitOfMeasure,'pc') or
     SameText(_UnitOfMeasure,'pcs') or
     SameText(_UnitOfMeasure,'stueck') or
     SameText(_UnitOfMeasure,'stuecke') or
     SameText(_UnitOfMeasure,'stück') or
     SameText(_UnitOfMeasure,'stücke') or
     SameText(_UnitOfMeasure,'piece') or
     SameText(_UnitOfMeasure,'pieces') or
     SameText(_UnitOfMeasure,'stck') then
  begin
    Result := iuc_piece;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'Pauschale') or
     SameText(_UnitOfMeasure,'psch') or
     SameText(_UnitOfMeasure,'psch.') or
     SameText(_UnitOfMeasure,'pschl') or
     SameText(_UnitOfMeasure,'pschl.') or
     SameText(_UnitOfMeasure,'pausch') or
     SameText(_UnitOfMeasure,'pauschal') or
     SameText(_UnitOfMeasure,'flat') or
     SameText(_UnitOfMeasure,'flat rate') or
     SameText(_UnitOfMeasure,'lump sum') or
     SameText(_UnitOfMeasure,'fix') then
  begin
    Result := iuc_flaterate;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'mal') or
     SameText(_UnitOfMeasure,'C62') or
     SameText(_UnitOfMeasure,'ea') or
     SameText(_UnitOfMeasure,'unit') or
     SameText(_UnitOfMeasure,'units') or
     SameText(_UnitOfMeasure,'one') or
     SameText(_UnitOfMeasure,'AE') or
     SameText(_UnitOfMeasure,'einheit') then
  begin
    Result := iuc_one;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'std') or
     SameText(_UnitOfMeasure,'std.') or
     SameText(_UnitOfMeasure,'stunde') or
     SameText(_UnitOfMeasure,'stunden') or
     SameText(_UnitOfMeasure,'hour') or
     SameText(_UnitOfMeasure,'hours') or
     SameText(_UnitOfMeasure,'h') then
  begin
    Result := iuc_hour;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'tag') or
     SameText(_UnitOfMeasure,'d') or
     SameText(_UnitOfMeasure,'day') or
     SameText(_UnitOfMeasure,'days') or
     SameText(_UnitOfMeasure,'tage') then
  begin
    Result := iuc_day;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'monat') or
     SameText(_UnitOfMeasure,'mon') or
     SameText(_UnitOfMeasure,'mo') or
     SameText(_UnitOfMeasure,'mth') or
     SameText(_UnitOfMeasure,'monate') or
     SameText(_UnitOfMeasure,'month') or
     SameText(_UnitOfMeasure,'months') or
     SameText(_UnitOfMeasure,'mona') then
  begin
    Result := iuc_month;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'%') or
     SameText(_UnitOfMeasure,'nt') or
     SameText(_UnitOfMeasure,'nte') or
     SameText(_UnitOfMeasure,'percent') then
  begin
    Result := iuc_percent;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'woche') or
     SameText(_UnitOfMeasure,'wochen') or
     SameText(_UnitOfMeasure,'week') or
     SameText(_UnitOfMeasure,'weeks') then
  begin
    Result := iuc_week;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'mg') or
     SameText(_UnitOfMeasure,'milligramm') or
     SameText(_UnitOfMeasure,'milligram') then
  begin
    Result := iuc_milligram;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'g') or
     SameText(_UnitOfMeasure,'gr') or
     SameText(_UnitOfMeasure,'gramm') or
     SameText(_UnitOfMeasure,'gram') then
  begin
    Result := iuc_gram;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'kg') or
     SameText(_UnitOfMeasure,'kilogramm') or
     SameText(_UnitOfMeasure,'kilogram') or
     SameText(_UnitOfMeasure,'kilograms') then
  begin
    Result := iuc_kilogram;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'km') or
     SameText(_UnitOfMeasure,'kilometer') or
     SameText(_UnitOfMeasure,'kilometre') or
     SameText(_UnitOfMeasure,'kilometres') or
     SameText(_UnitOfMeasure,'kilometers') then
  begin
    Result := iuc_kilometre;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'kwh') or
     SameText(_UnitOfMeasure,'kilowattstunde') or
     SameText(_UnitOfMeasure,'kilowattstunden') or
     SameText(_UnitOfMeasure,'kilowatt hour') or
     SameText(_UnitOfMeasure,'kilowatt-hour') then
  begin
    Result := iuc_kilowatt_hour;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'t') or
     SameText(_UnitOfMeasure,'tonnen') or
     SameText(_UnitOfMeasure,'ton') or
     SameText(_UnitOfMeasure,'tons') or
     SameText(_UnitOfMeasure,'tonne') then
  begin
    Result := iuc_tonne_metric_ton;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'qm') or
     SameText(_UnitOfMeasure,'m2') or
     SameText(_UnitOfMeasure,'m'+#178) or
     SameText(_UnitOfMeasure,'quadratmeter') or
     SameText(_UnitOfMeasure,'square meter') or
     SameText(_UnitOfMeasure,'square meters') or
     SameText(_UnitOfMeasure,'square metre') or
     SameText(_UnitOfMeasure,'square metres') then
  begin
    Result := iuc_square_metre;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'qqm')or
     SameText(_UnitOfMeasure,'cbm') or
     SameText(_UnitOfMeasure,'m3') or
     SameText(_UnitOfMeasure,'m'+#179) or
     SameText(_UnitOfMeasure,'kubikmeter') or
     SameText(_UnitOfMeasure,'cubic meter') or
     SameText(_UnitOfMeasure,'cubic meters') or
     SameText(_UnitOfMeasure,'cubic metre') or
     SameText(_UnitOfMeasure,'cubic metres')
   then
  begin
    Result := iuc_cubic_metre;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'m') or
     SameText(_UnitOfMeasure,'lfm') or
     SameText(_UnitOfMeasure,'meter') or
     SameText(_UnitOfMeasure,'meters') or
     SameText(_UnitOfMeasure,'metre') or
     SameText(_UnitOfMeasure,'metres') or
     SameText(_UnitOfMeasure,'mtr') then
  begin
    Result := iuc_metre;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'mm') or
     SameText(_UnitOfMeasure,'millimeter') or
     SameText(_UnitOfMeasure,'millimeters') or
     SameText(_UnitOfMeasure,'millimetre') or
     SameText(_UnitOfMeasure,'millimetres') then
  begin
    Result := iuc_millimetre;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'qmm') or
     SameText(_UnitOfMeasure,'mm2') or
     SameText(_UnitOfMeasure,'mm'+#178) or
     SameText(_UnitOfMeasure,'quadratmillimeter') or
     SameText(_UnitOfMeasure,'square millimeter') or
     SameText(_UnitOfMeasure,'square millimeters') or
     SameText(_UnitOfMeasure,'square millimetre') or
     SameText(_UnitOfMeasure,'square millimetres') then
  begin
    Result := iuc_square_millimetre;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'dm') or
     SameText(_UnitOfMeasure,'dezimeter') or
     SameText(_UnitOfMeasure,'decimeter') or
     SameText(_UnitOfMeasure,'decimetre') then
  begin
    Result := iuc_decimetre;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'dm2') or
     SameText(_UnitOfMeasure,'dm'+#178) or
     SameText(_UnitOfMeasure,'qdm') or
     SameText(_UnitOfMeasure,'quadratdezimeter') or
     SameText(_UnitOfMeasure,'square decimeter') or
     SameText(_UnitOfMeasure,'square decimetre') then
  begin
    Result := iuc_square_decimetre;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'dm3') or
     SameText(_UnitOfMeasure,'dm'+#179) or
     SameText(_UnitOfMeasure,'kubikdezimeter') or
     SameText(_UnitOfMeasure,'cubic decimeter') or
     SameText(_UnitOfMeasure,'cubic decimetre') then
  begin
    Result := iuc_cubic_decimetre;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'cm') or
     SameText(_UnitOfMeasure,'zentimeter') or
     SameText(_UnitOfMeasure,'centimeter') or
     SameText(_UnitOfMeasure,'centimeters') or
     SameText(_UnitOfMeasure,'centimetre') or
     SameText(_UnitOfMeasure,'centimetres') then
  begin
    Result := iuc_centimetre;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'cm2') or
     SameText(_UnitOfMeasure,'cm'+#178) or
     SameText(_UnitOfMeasure,'qcm') or
     SameText(_UnitOfMeasure,'quadratzentimeter') or
     SameText(_UnitOfMeasure,'square centimeter') or
     SameText(_UnitOfMeasure,'square centimeters') or
     SameText(_UnitOfMeasure,'square centimetre') or
     SameText(_UnitOfMeasure,'square centimetres') then
  begin
    Result := iuc_square_centimetre;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'cm3') or
     SameText(_UnitOfMeasure,'cm'+#179) or
     SameText(_UnitOfMeasure,'ccm') or
     SameText(_UnitOfMeasure,'kubikzentimeter') or
     SameText(_UnitOfMeasure,'cubic centimeter') or
     SameText(_UnitOfMeasure,'cubic centimeters') or
     SameText(_UnitOfMeasure,'cubic centimetre') or
     SameText(_UnitOfMeasure,'cubic centimetres') then
  begin
    Result := iuc_cubic_centimetre;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'paar') or
     SameText(_UnitOfMeasure,'paare') or
     SameText(_UnitOfMeasure,'pr') or
     SameText(_UnitOfMeasure,'pair') or
     SameText(_UnitOfMeasure,'pairs') then
  begin
    Result := iuc_pair;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'mm3') or
     SameText(_UnitOfMeasure,'mm'+#179) or
     SameText(_UnitOfMeasure,'kubikmillimeter') or
     SameText(_UnitOfMeasure,'cubic millimeter') or
     SameText(_UnitOfMeasure,'cubic millimeters') or
     SameText(_UnitOfMeasure,'cubic millimetre') or
     SameText(_UnitOfMeasure,'cubic millimetres') then
  begin
    Result := iuc_cubic_millimetre;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'min') or
     SameText(_UnitOfMeasure,'minute') or
     SameText(_UnitOfMeasure,'minuten') or
     SameText(_UnitOfMeasure,'minutes') then
  begin
    Result := iuc_minute_unit_of_time;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'sek') or
     SameText(_UnitOfMeasure,'s') or
     SameText(_UnitOfMeasure,'sekunde') or
     SameText(_UnitOfMeasure,'sekunden') or
     SameText(_UnitOfMeasure,'sec') or
     SameText(_UnitOfMeasure,'second') or
     SameText(_UnitOfMeasure,'seconds') then
  begin
    Result := iuc_second_unit_of_time;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'ml') or
     SameText(_UnitOfMeasure,'milliliter') or
     SameText(_UnitOfMeasure,'milliliters') or
     SameText(_UnitOfMeasure,'millilitre') or
     SameText(_UnitOfMeasure,'millilitres') then
  begin
    Result := iuc_millilitre;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'l') or
     SameText(_UnitOfMeasure,'ltr') or
     SameText(_UnitOfMeasure,'liter') or
     SameText(_UnitOfMeasure,'liters') or
     SameText(_UnitOfMeasure,'litre') or
     SameText(_UnitOfMeasure,'litres') then
  begin
    Result := iuc_litre;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'Paket') or
     SameText(_UnitOfMeasure,'packet') or
     SameText(_UnitOfMeasure,'pkg') or
     SameText(_UnitOfMeasure,'parcel') or
     SameText(_UnitOfMeasure,'PCK') or
     SameText(_UnitOfMeasure,'Pack') or
     SameText(_UnitOfMeasure,'VP') or
     SameText(_UnitOfMeasure,'pak') or
     SameText(_UnitOfMeasure,'Kart.') then
  begin
    Result := iuc_packaging;
    _Success := true;
    exit;
  end;

  if SameText(_UnitOfMeasure,'anz') or
     SameText(_UnitOfMeasure,'anzahl') or
     SameText(_UnitOfMeasure,'qty') then
  begin
    Result := iuc_number_of_articles;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'set') or
     SameText(_UnitOfMeasure,'sets') or
     SameText(_UnitOfMeasure,'satz') then
  begin
    Result := iuc_set;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'j') or
     SameText(_UnitOfMeasure,'y') or
     SameText(_UnitOfMeasure,'yr') or
     SameText(_UnitOfMeasure,'jahr') or
     SameText(_UnitOfMeasure,'jahre') or
     SameText(_UnitOfMeasure,'year') or
     SameText(_UnitOfMeasure,'years') then
  begin
    Result := iuc_year;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'person') or
     SameText(_UnitOfMeasure,'personen') or
     SameText(_UnitOfMeasure,'pers') or
     SameText(_UnitOfMeasure,'persons') or
     SameText(_UnitOfMeasure,'people') or
     SameText(_UnitOfMeasure,'kopf') or
     SameText(_UnitOfMeasure,'kpf') or
     SameText(_UnitOfMeasure,'köpfe') or
     SameText(_UnitOfMeasure,'koepfe') then
  begin
    Result := iuc_person;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'sack') or
     SameText(_UnitOfMeasure,'säcke') or
     SameText(_UnitOfMeasure,'saecke') or
     SameText(_UnitOfMeasure,'sck') then
  begin
    Result := iuc_sack;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'beutel') or
     SameText(_UnitOfMeasure,'bag') or
     SameText(_UnitOfMeasure,'bags') then
  begin
    Result := iuc_bag;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'rolle') or
     SameText(_UnitOfMeasure,'rollen') or
     SameText(_UnitOfMeasure,'rol') or
     SameText(_UnitOfMeasure,'roll') or
     SameText(_UnitOfMeasure,'rolls') then
  begin
    Result := iuc_roll;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'ft') or
     SameText(_UnitOfMeasure,'foot') or
     SameText(_UnitOfMeasure,'feet') or
     SameText(_UnitOfMeasure,'fuß') or
     SameText(_UnitOfMeasure,'fuss') then
  begin
    Result := iuc_foot;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'inch') or
     SameText(_UnitOfMeasure,'zoll') then
  begin
    Result := iuc_inch;
    _Success := true;
    exit;
  end;
  if SameText(_UnitOfMeasure,'ha') or
     SameText(_UnitOfMeasure,'hektar') or
     SameText(_UnitOfMeasure,'hectare') then
  begin
    Result := iuc_hectare;
    _Success := true;
    exit;
  end;
  //nicht zugeordnet (mehrdeutig oder ohne Code in der ZUGFeRD-Bibliothek):
  //Nutzung E55 (x, mal, time - "mal" ist C62), Kopf/Tier HEA, Kubikfuss FTQ,
  //ktu, no, in, per, me
end;

{ TInvoiceAttachment }

function TInvoiceAttachment.ContainsBinaryObject: Boolean;
begin
  Result := Data.Size > 0;
end;

constructor TInvoiceAttachment.Create(_AttachmentType: TInvoiceAttachmentType);
begin
  TypeCode := iatc_916;
  AttachmentType := _AttachmentType;
  Data := TMemoryStream.Create;
  ExternalReference := '';
end;

destructor TInvoiceAttachment.Destroy;
begin
  if Assigned(Data) then begin Data.Free; Data := nil; end;
  inherited;
end;

procedure TInvoiceAttachment.EmbedDataFromFile(const _Filename: String);
const
  RETRY_COUNT = 5;
  RETRY_DELAY_MS = 150;
var
  str : TFileStream;
  attempt : Integer;
begin
  if not FileExists(_Filename) then
    exit;
  attempt := 0;
  while true do
  try
    str := TFileStream.Create(_Filename, fmOpenRead or fmShareDenyNone);
    try
      EmbedDataFromStream(str);
    finally
      str.Free;
    end;
    break;
  except
    on E : EFOpenError do
    begin
      //Datei ist (noch) durch einen anderen Prozess gesperrt - kurz warten und erneut versuchen.
      Inc(attempt);
      if attempt >= RETRY_COUNT then
        raise;
      TThread.Sleep(RETRY_DELAY_MS);
    end;
  end;
end;

procedure TInvoiceAttachment.EmbedDataFromStream(_Stream: TStream);
begin
  if _Stream = nil then
    exit;
  Data.Clear;
  Data.LoadFromStream(_Stream);
end;

procedure TInvoiceAttachment.EmbedDataFromText(const _Value: TStrings);
begin
  if _Value = nil then
    exit;
  Data.Clear;
  _Value.SaveToStream(Data,TEncoding.Unicode);
end;

function TInvoiceAttachment.GetDataAsBase64: String;
{$IFDEF FPC}
var
  ms : TMemoryStream;
  enc : TBase64EncodingStream;
  raw : RawByteString;
begin
  Result := '';
  Data.Seek(0,soFromBeginning);
  if Data.Size = 0 then
    exit;
  ms := TMemoryStream.Create;
  try
    enc := TBase64EncodingStream.Create(ms);
    try
      enc.CopyFrom(Data,Data.Size);
    finally
      enc.Free; // schreibt das letzte Quartett (Flush/Finalize)
    end;
    SetLength(raw,ms.Size);
    if ms.Size > 0 then
      Move(ms.Memory^,raw[1],ms.Size);
    Result := String(raw); // Base64 ist reines ASCII
  finally
    ms.Free;
  end;
end;
{$ELSE}
var
  str : TMemoryStream;
  base64 : System.NetEncoding.TBase64Encoding;
  internalResult : AnsiString;
begin
  Result := '';
  Data.Seek(0,soFromBeginning);
  if Data.Size = 0 then
    exit;
  str := TMemoryStream.Create;
  base64 := System.NetEncoding.TBase64Encoding.Create(0); // CharsPerLine = 0 means no line breaks
  try
    base64.Encode(Data,str);
    str.Seek(0,soFromBeginning);
    if str.Size = 0 then
      exit;
    SetLength(internalResult,str.Size);
    str.Read(internalResult[1],str.Size);
    Result := String(internalResult);
  finally
    base64.Free;
    str.Free;
  end;
end;
{$ENDIF}

procedure TInvoiceAttachment.SetDataFromBase64(const _Val: String);
{$IFDEF FPC}
var
  ss : TStringStream;
  dec : TBase64DecodingStream;
  buf : array[0..16383] of Byte;
  cnt : Integer;
begin
  Data.Clear;
  if _Val = '' then
    exit;
  ss := TStringStream.Create(AnsiString(_Val));
  dec := TBase64DecodingStream.Create(ss);
  try
    //TBase64DecodingStream unterstuetzt weder Size noch Seek - CopyFrom(dec,0)
    //wuerde daher EStreamError ausloesen. Stattdessen blockweise bis zum
    //Stromende lesen.
    repeat
      cnt := dec.Read(buf,SizeOf(buf));
      if cnt > 0 then
        Data.Write(buf,cnt);
    until cnt <= 0;
    Data.Seek(0,soFromBeginning);
  finally
    dec.Free;
    ss.Free;
  end;
end;
{$ELSE}
var
  str : TMemoryStream;
  internalValue : AnsiString;
begin
  Data.Clear;
  if _Val = '' then
    exit;
  internalValue := AnsiString(_Val);
  str := TMemoryStream.Create;
  try
    str.Write(internalValue[1],Length(internalValue));
    str.Seek(0,soFromBeginning);
    System.NetEncoding.TBase64Encoding.Base64.Decode(str,Data);
    Data.Seek(0,soFromBeginning);
  finally
    str.Free;
  end;
end;
{$ENDIF}

{ TInvoiceAttachmentList }

function TInvoiceAttachmentList.Extract(Item: TObject): TInvoiceAttachment;
begin Result := TInvoiceAttachment(inherited Extract(Item)); end;

function TInvoiceAttachmentList.First: TInvoiceAttachment;
begin if Count = 0 then Result := nil else Result := TInvoiceAttachment(inherited First); end;

function TInvoiceAttachmentList.GetItem(Index: TInvoiceListItemType): TInvoiceAttachment;
begin Result := TInvoiceAttachment(inherited Items[Index]); end;

function TInvoiceAttachmentList.Last: TInvoiceAttachment;
begin if Count = 0 then Result := nil else Result := TInvoiceAttachment(inherited Last); end;

procedure TInvoiceAttachmentList.SetItem(Index: TInvoiceListItemType; AItem: TInvoiceAttachment);
begin inherited Items[Index] := AItem; end;

function TInvoiceAttachmentList.AddAttachment(_AttachmentType: TInvoiceAttachmentType): TInvoiceAttachment;
begin
  Result := TInvoiceAttachment.Create(_AttachmentType);
  Add(Result);
end;

function TInvoiceAttachmentList.TryAddAttachmentByExtension(const _Filename: String;
  out _Attachment: TInvoiceAttachment): Boolean;
var
  fileType : TInvoiceAttachmentType;
begin
  Result := false;

  if not FileExists(_Filename) then
    exit;

  fileType := TInvoiceAttachmentTypeHelper.GetTypeFromFilename(_Filename);

  if fileType = iat_application_None then
    exit;

  _Attachment := AddAttachment(fileType);
  Result := true;
end;

{ TInvoiceAttachmentTypeHelper }

class function TInvoiceAttachmentTypeHelper.GetTypeFromFilename(
  const _Filename: String): TInvoiceAttachmentType;
var
  fileExt : String;
begin
  Result := iat_application_None;

  fileExt := ExtractFileExt(_Filename);
  if SameText(fileExt,'.xlsx') then
    Result := iat_application_vnd_openxmlformats_officedocument_spreadsheetml_sheet
  else
  if SameText(fileExt,'.ods') then
    Result := iat_application_vnd_oasis_opendocument_spreadsheet
  else
  if SameText(fileExt,'.csv') then
    Result := iat_text_csv
  else
  if SameText(fileExt,'.jpg') or SameText(fileExt,'.jpeg') then
    Result := iat_image_jpeg
  else
  if SameText(fileExt,'.pdf') then
    Result := iat_application_pdf
  else
  if SameText(fileExt,'.png') then
    Result := iat_image_png
  else
  if SameText(fileExt,'.xml') then
    Result := iat_application_xml;
end;

{ TInvoiceTaxAmount }

constructor TInvoiceTaxAmount.Create;
begin
  TaxableAmount := 0;
  TaxAmount := 0;
  TaxPercent := 0;
  TaxCategory := idtfcc_None;
  TaxExemptionReason := '';
  TaxExemptionReasonCode := '';
end;

{ TInvoiceTaxAmounts }

function TInvoiceTaxAmounts.Extract(Item: TObject): TInvoiceTaxAmount;
begin Result := TInvoiceTaxAmount(inherited Extract(Item)); end;

function TInvoiceTaxAmounts.First: TInvoiceTaxAmount;
begin if Count = 0 then Result := nil else Result := TInvoiceTaxAmount(inherited First); end;

function TInvoiceTaxAmounts.GetItem(Index: TInvoiceListItemType): TInvoiceTaxAmount;
begin Result := TInvoiceTaxAmount(inherited Items[Index]); end;

function TInvoiceTaxAmounts.Last: TInvoiceTaxAmount;
begin if Count = 0 then Result := nil else Result := TInvoiceTaxAmount(inherited Last); end;

procedure TInvoiceTaxAmounts.SetItem(Index: TInvoiceListItemType; AItem: TInvoiceTaxAmount);
begin inherited Items[Index] := AItem; end;

function TInvoiceTaxAmounts.AddTaxAmount: TInvoiceTaxAmount;
begin
  Result := TInvoiceTaxAmount.Create;
  Add(Result);
end;

function TInvoiceTaxAmounts.AddTaxAmountIfTaxExists(
  _TaxPercent: double; _TaxableAmount, _TaxAmount: Currency): Boolean;
var
  i : Integer;
begin
  Result := false;
  for i := 0 to Count-1 do
  if Items[i].TaxPercent = _TaxPercent then
  begin
    Items[i].TaxableAmount := Items[i].TaxableAmount + _TaxableAmount;
    Items[i].TaxAmount := Items[i].TaxAmount + _TaxAmount;
    Result := true;
    break;
  end;
end;

{ TInvoiceAddress }

procedure TInvoiceAddress.Clear;
begin
  StreetName := '';
  AdditionalStreetName := '';
  City := '';
  PostalZone := '';
  CountrySubentity := '';
  AddressLine := '';
  CountryCode := '';
end;

{ TInvoiceAccountingParty }

constructor TInvoiceAccountingParty.Create;
begin
  Address := TInvoiceAddress.Create;
end;

destructor TInvoiceAccountingParty.Destroy;
begin
  if Assigned(Address) then begin Address.Free; Address := nil; end;
  inherited;
end;

procedure TInvoiceAccountingParty.Clear;
begin
  Name := '';
  RegistrationName := '';
  CompanyID := '';

  Address.Clear;

  IdentifierSellerBuyer := '';
  GlobalIdentifierSellerBuyer := '';
  GlobalIdentifierSellerBuyerSchemeID := '';
  BankAssignedCreditorIdentifier := '';

  VATCompanyID := '';
  VATCompanyNumber := '';

  ContactName := '';
  ContactTelephone := '';
  ContactElectronicMail := '';
  AdditionalLegalInformationSeller := '';
  ElectronicAddressSellerBuyer := '';
  ElectronicAddressSellerBuyerSchemeID := ''; 
end;

{ TInvoiceDeliveryInformation }

constructor TInvoiceDeliveryInformation.Create;
begin
  Address := TInvoiceAddress.Create;
  LocationIdentifierSchemeID := '0088';
end;

destructor TInvoiceDeliveryInformation.Destroy;
begin
  if Assigned(Address) then begin Address.Free; Address := nil; end;
  inherited;
end;

procedure TInvoiceDeliveryInformation.Clear;
begin
  Name := '';
  LocationIdentifier := '';
  LocationIdentifierSchemeID := '0088';
  Address.Clear;
  ActualDeliveryDate := 0;
end;

{ TInvoicePayeeParty }

constructor TInvoicePayeeParty.Create;
begin
  Clear;
end;

procedure TInvoicePayeeParty.Clear;
begin
  Name := '';
  Identifier := '';
  IdentifierSchemeID := '';
  CompanyID := '';
  CompanyIDSchemeID := '';
end;

function TInvoicePayeeParty.IsEmpty: Boolean;
begin
  Result := (Name = '') and (Identifier = '') and (CompanyID = '');
end;

{ TInvoiceLineItemAttributes }

function TInvoiceLineItemAttributes.AddItemAttribute: TInvoiceLineItemAttribute;
begin
  Result := TInvoiceLineItemAttribute.Create;
  Add(Result);
end;

function TInvoiceLineItemAttributes.Extract(Item: TObject): TInvoiceLineItemAttribute;
begin Result := TInvoiceLineItemAttribute(inherited Extract(Item)); end;

function TInvoiceLineItemAttributes.First: TInvoiceLineItemAttribute;
begin if Count = 0 then Result := nil else Result := TInvoiceLineItemAttribute(inherited First); end;

function TInvoiceLineItemAttributes.GetItem(Index: TInvoiceListItemType): TInvoiceLineItemAttribute;
begin Result := TInvoiceLineItemAttribute(inherited Items[Index]); end;

function TInvoiceLineItemAttributes.Last: TInvoiceLineItemAttribute;
begin if Count = 0 then Result := nil else Result := TInvoiceLineItemAttribute(inherited Last); end;

procedure TInvoiceLineItemAttributes.SetItem(Index: TInvoiceListItemType; AItem: TInvoiceLineItemAttribute);
begin inherited Items[Index] := AItem; end;

{ TInvoiceLineItemClassifications }

function TInvoiceLineItemClassifications.AddItemClassification: TInvoiceLineItemClassification;
begin
  Result := TInvoiceLineItemClassification.Create;
  Add(Result);
end;

function TInvoiceLineItemClassifications.Extract(Item: TObject): TInvoiceLineItemClassification;
begin Result := TInvoiceLineItemClassification(inherited Extract(Item)); end;

function TInvoiceLineItemClassifications.First: TInvoiceLineItemClassification;
begin if Count = 0 then Result := nil else Result := TInvoiceLineItemClassification(inherited First); end;

function TInvoiceLineItemClassifications.GetItem(Index: TInvoiceListItemType): TInvoiceLineItemClassification;
begin Result := TInvoiceLineItemClassification(inherited Items[Index]); end;

function TInvoiceLineItemClassifications.Last: TInvoiceLineItemClassification;
begin if Count = 0 then Result := nil else Result := TInvoiceLineItemClassification(inherited Last); end;

procedure TInvoiceLineItemClassifications.SetItem(Index: TInvoiceListItemType; AItem: TInvoiceLineItemClassification);
begin inherited Items[Index] := AItem; end;

{ TInvoicePaymentType }

constructor TInvoicePaymentType.Create;
begin
  PaymentMeansCode := ipmc_NotImplemented;
  PaymentMeansInformation := '';
  FinancialAccount := '';
  FinancialAccountName := '';
  FinancialInstitutionBranch := '';
end;

{ TInvoicePaymentTypeList }

function TInvoicePaymentTypeList.Extract(Item: TObject): TInvoicePaymentType;
begin Result := TInvoicePaymentType(inherited Extract(Item)); end;

function TInvoicePaymentTypeList.First: TInvoicePaymentType;
begin if Count = 0 then Result := nil else Result := TInvoicePaymentType(inherited First); end;

function TInvoicePaymentTypeList.GetItem(Index: TInvoiceListItemType): TInvoicePaymentType;
begin Result := TInvoicePaymentType(inherited Items[Index]); end;

function TInvoicePaymentTypeList.Last: TInvoicePaymentType;
begin if Count = 0 then Result := nil else Result := TInvoicePaymentType(inherited Last); end;

procedure TInvoicePaymentTypeList.SetItem(Index: TInvoiceListItemType; AItem: TInvoicePaymentType);
begin inherited Items[Index] := AItem; end;

function TInvoicePaymentTypeList.AddPaymentType : TInvoicePaymentType;
begin
  Result := TInvoicePaymentType.Create;
  Add(Result);
end;

end.

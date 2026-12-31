//******************************************************************************
// IUnit LazbbEdit
// Tedit clone with borders
// bb - sdtp - December 2026
// Real border around the control. Can change border color
// Borderstyle replaced with BorderColor, clNone remove border.
// 31/12/2026 : Added a Value property : Integer signed
//******************************************************************************

unit lazbbedit;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, LResources, Forms, Controls, Graphics, Dialogs, StdCtrls,
  ExtCtrls, propedits, LCLType, menus;

type
  TBorderKind = (bkNone, bkSingle, bkColor);

  TbbEdit = class(TCustomPanel)
  private
    EmbEdit: TEdit;             // Embedded Tedit
    Ftext: String;
    //FOnChangeBounds: TNotifyEvent;
    FAlignment: TAlignment;
    FAutoSelect: Boolean;
    FBiDiMod: TBiDiMode;
    FBorderColor: TColor;
    //FBorderSpacing: TControlBorderSpacing;
    //FbbBorderStyle: TBorderStyle;
    FCharCase: TEditCharCase;
    FCurser: Tcursor;         // changed name to avoid conflicts
    FDoubleBuffer: Boolean;
    FDragCursor: TCursor;
    FDragKind: TDragKind;
    FDragMode: TDragMode;
    FEchoMode: TEchoMode;
    FHideSelection: Boolean;
    FMaxLength: Integer;
    FModified: Boolean;
    FNumbersOnly: Boolean;
    FPasswordChar: Char;
    FPopupMenu: TPopupMenu;
    FReadOnly: Boolean;
    FTextHint: TTranslateString;
    FValue: Integer;
    //
    FOnChange: TNotifyEvent;
    //FOnclick: TNotifyEvent;
    FOnContextPopup: TContextPopupEvent;

    //CurInnerBorder: Integer;
  protected                //
    Procedure Paint; override;
    procedure SetText (s: String);
    function GetText: string;
    procedure SetAlignment (al: TAlignment);
    procedure SetAutoSelect(b: Boolean);
    procedure SetBiDiMod(bidi: TBiDiMode);
    procedure SetBorderColor(bc: TColor);
    procedure SetCharCase(cc: TEditCharCase);
    procedure SetCurser(sc: TCursor);
    procedure SetDoubleBuffer(b: Boolean);
    procedure SetDragCursor(sc: TCursor);
    procedure SetDragKind(dk: TdragKind);
    procedure SetDragMod(dm: TDragMode);
    procedure SetEchoMode(em: TEchoMode);
    procedure SetHideSelection(b: Boolean);
    procedure Loaded; override;
    procedure SetMaxLength(ml: Integer);
    procedure SetNumbersOnly(b: Boolean);
    procedure SetPasswordChar(pw: Char);
    function GetPopupMenu: TPopupMenu; override;
    procedure SetPopupMenu(pm: TPopupMenu);
    procedure SetReadOnly(b: Boolean);
    procedure SetTextHint(th: TTranslateString);
    procedure SetOnChange(AValue: TNotifyEvent);
    //procedure SetOnClick(AValue: TNotifyEvent);
    procedure SetOnContextPopup(AValue: TContextPopupEvent);
    // EmbEdit events
    procedure EmbEditChange(Sender: TObject);
    procedure EmbEditClick(Sender: TObject);
    procedure EmbEditDblClick(Sender: TObject);
    procedure EmbEditDragDrop(Sender, Source: TObject; X, Y: Integer);
    procedure EmbEditDragOver(Sender, Source: TObject; X, Y: Integer;
                              State: TDragState; var Accept: Boolean);
    procedure EmbEditEditingDone(Sender: TObject);
    procedure EmbEditOnEnter(Sender: TObject);
    procedure EmbEditOnExit(Sender: TObject);
    procedure EmbEditResize(Sender: TObject);
    procedure EmbEditKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure EmbEditOnKeyPress(Sender: TObject; var Key: char);
    procedure EmbEditOnKeyUp(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure SetName(const Value: TComponentName); override;
    procedure EmbEdit1MouseDown(Sender: TObject; Button: TMouseButton;
                                Shift: TShiftState; X, Y: Integer);
    procedure EmbEditMouseEnter(Sender: TObject);
    procedure EmbEditMouseLeave(Sender: TObject);
    procedure EmbEditMouseMove(Sender: TObject; Shift: TShiftState; X,  Y: Integer);
    procedure EmbEditMouseUp(Sender: TObject; Button: TMouseButton;
                                    Shift: TShiftState; X, Y: Integer);

    procedure EmbEditMouseWheel(Sender: TObject; Shift: TShiftState;
                                 WheelDelta: Integer; MousePos: TPoint; var Handled: Boolean);
    procedure EmbEditMouseWheelDown(Sender: TObject; Shift: TShiftState;
                                     MousePos: TPoint; var Handled: Boolean);
    procedure EmbEditMouseWheelUp(Sender: TObject; Shift: TShiftState;
                                    MousePos: TPoint; var Handled: Boolean);
    procedure EmbEditStartDrag(Sender: TObject; var DragObject: TDragObject);
    procedure EmbEditUTF8KeyPress(Sender: TObject; var UTF8Key: TUTF8Char);
    procedure DoOnResize; override;
    procedure UpdateInternalLayout;
  public
    property modified: Boolean read FModified;
    property Value: Integer read FValue default 0;
    constructor Create(AOwner : Tcomponent);override;
  published
    property Align;
    Property Alignment: TAlignment read FAlignment write SetAlignment default taLeftJustify;
    property Anchors;
    property AutoSelect: Boolean read FAutoSelect write SetAutoSelect default True;
    //property BevelInner;
    //Property BevelOuter;
    property BiDiMode: TBiDiMode read FBiDiMod write SetBiDiMod default bdLeftToRight;
    property BorderColor: TColor read fBorderColor write setBorderColor default clDefault;
    property BorderSpacing;
    property CharCase: TEditCharCase read FCharCase write SetCharCase default ecNormal;
    Property Color;
    property Constraints;
    Property Cursor: Tcursor read FCurser write SetCurser default crDefault;
    property DoubleBuffered: Boolean read FDoubleBuffer write SetDoubleBuffer default true;
    property DragCursor: TCursor read FDragCursor write SetDragCursor default crDrag;
    property DragKind: TDragKind read FDragKind write FDragKind default dkDrag;
    property DragMode: TDragMode read FDragMode write SetDragMod default dmManual;
    property EchoMode: TEchoMode read FEchoMode write SetEchoMode default emNormal;
    property Enabled;
    Property Font;
    property HelpContext;
    property HelpKeyword;
    property HelpType;
    property HideSelection: Boolean read FHideSelection write SetHideSelection default True;
    property MaxLength: Integer read FMaxLength write SetMaxLength Default 0;
    property NumbersOnly: Boolean read FNumbersOnly write SetNumbersOnly default False;
    property ParentBiDiMode;
    property ParentColor;
    Property ParentDoubleBuffered;
    property ParentFont;
    property PasswordChar: Char read FPasswordChar write SetPasswordChar default #0;
    Property PopupMenu: TPopupmenu read GetPopupMenu write SetPopupMenu;
    Property ReadOnly: Boolean read FReadOnly write SetReadOnly default False;
    property ShowHint;
    property TabOrder;
    property TabStop;
    Property TextHint: TTranslateString read FTextHint write SetTextHint;
    property Text: String read Gettext write SetText;
    property Visible;
    // Events
    property OnChange: TNotifyEvent read FOnChange write SetOnChange;
    property OnChangeBounds;
    property Onclick; //: TNotifyEvent read FonClick write fOnClick; //SetOnclick;
    property OnContextPopup: TContextPopupEvent read FOnContextPopup write SetOnContextPopup;
    property OnDblClick;
    property OnDragDrop;
    property OnDragOver;
    property OnEditingDone;
    property OnEndDrag;
    property OnEnter;
    property OnExit;
    property OnKeyDown;
    property OnKeyPress;
    property OnKeyUp;
    property OnMouseDown;
    property OnMouseEnter;
    property OnMouseLeave;
    property OnMouseMove;
    property OnMouseUp;
    property OnMouseWheel;
    property OnMouseWheelDown;
    property OnMouseWheelUp;
    property OnResize;
    property OnStartDrag;
    property OnUTF8KeyPress;
  end;

procedure Register;

implementation

procedure Register;
begin
  {$I lazbbedit_icon.lrs}
  RegisterComponents('lazbbComponents',[TbbEdit]);
end;

// Create Edit control inside the custom panel.

constructor TbbEdit.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  EmbEdit:= TEdit.Create(self);
  Caption:= '';
  Height:= 25;
  Width:= 80;
  BorderColor:= clDefault;
  Borderstyle:= bsNone;
  BevelInner:= bvNone;
  BevelOuter:= bvNone;
   HideSelection:= True;
  With EmbEdit do
  begin
    Parent:= self;
    ParentFont:= true;
    ParentColor:= True;
    BorderStyle:= bsNone;
    SetSubComponent(True); // Important if exposed as a published property
    EmbEdit.BorderSpacing.InnerBorder:= 0;
    EmbEdit.Top:= 3;
    EmbEdit.Left:= 2;
    self.Height:= Height+8;
    Width:= self.Width-3;
    OnChange:= @EmbeditChange;
    OnClick:= @EmbEditClick ;
    OnDblClick:= @EmbEditDblClick; ;
    OnDragDrop:= @EmbEditDragDrop;
    OnDragOver:= @EmbEditDragOver;
    OnEditingDone:= @EmbEditEditingDone;
    OnEnter:= @EmbEditOnEnter;
    OnKeyDown:= @EmbEditKeyDown;
    OnKeyPress:= @EmbEditOnKeyPress;
    OnKeyUp:= @EmbEditOnKeyUp;
    OnMouseDown:= @EmbEdit1MouseDown;
    OnMouseEnter:= @EmbEditMouseEnter;
    OnMouseLeave:= @EmbEditMouseLeave;
    OnMouseMove:= @EmbEditMouseMove;
    OnMouseUp:= @EmbEditMouseUp;
    OnMouseWheel:= @EmbEditMouseWheel;
    OnMouseWheelDown:= @EmbEditMouseWheelDown;
    OnMouseWheelUp:= @EmbEditMouseWheelUp;
    OnResize:= @EmbEditResize;
    OnStartDrag:= @EmbEditStartDrag;
    OnUTF8KeyPress:= @EmbEditUTF8KeyPress;
  end;
end;

// Property procedures and functions

procedure TbbEdit.SetAlignment (al: TAlignment);
begin
  //if FAlignment = al then exit;
  FAlignment:= al;
  EmbEdit.Alignment:= FAlignment;
end;

procedure TbbEdit.SetAutoSelect(b: Boolean);
begin
  //if FAutoSelect = b then exit;
  FAutoSelect:= b;
  EmbEdit.AutoSelect:= FAutoSelect;
end;

procedure TbbEdit.SetBiDiMod(bidi: TBiDiMode);
begin
  //if FBiDiMod = bidi then exit;
  FBiDiMod:= bidi;
  EmbEdit.BiDiMode:= FBiDiMod;
end;

procedure  TbbEdit.SetBorderColor(bc: TColor);
begin
  if bc = fBorderColor then exit;;
  fBorderColor:= bc;
  if (FBorderColor <> clNone) then invalidate
end;

procedure TbbEdit.SetCharCase(cc: TEditCharCase);
begin
  //if FCharCase = cc then exit;
  FCharCase:= cc;
  EmbEdit.CharCase:= FCharCase;
end;

procedure TbbEdit.SetCurser(sc: TCursor);
begin
  //if FCurser = sc then exit;
  FCurser:= sc;
  EmbEdit.Cursor:= FCurser;
end;

procedure TbbEdit.SetDoubleBuffer(b: Boolean);
begin
  //if FDoubleBuffered = b then exit;
  FDoubleBuffered:= b;
  EmbEdit.DoubleBuffered:= FDoubleBuffered;
end;

procedure TbbEdit.SetDragCursor(sc: TCursor);
begin
  //if FDragCursor = sc then exit;
  FDragCursor:= sc;
  EmbEdit.DragCursor:= FDragCursor;
end;

procedure TbbEdit.SetDragKind(dk: TdragKind);
begin
  //if FDragKind = dk then exit;
  FDragKind:= dk;
  EmbEdit.DragKind:= FDragKind;
end;

procedure TbbEdit.SetDragMod(dm: TDragMode);
begin
  //if FDragMode = dm then exit;
  FDragMode:= dm;
  EmbEdit.DragMode:= FDragMode;
end;

procedure TbbEdit.SetEchoMode(em: TEchoMode);
begin
  //if FEchoMode= em then exit;
  FEchoMode:= em;
  EmbEdit.EchoMode:= FEchoMode;
end;

function TbbEdit.GetText: string;
begin
  Result := EmbEdit.Text;
end;

procedure TbbEdit.settext (s: String);
begin
  if FText = s then
  begin
    Fmodified:= False;
    exit;
  end else
  begin
    Fmodified:= True;
    FText:= s;
    EmbEdit.Text:= Ftext;
    if Assigned(FOnChange) then FOnChange(Self);
  end;
end;

procedure TbbEdit.SetHideSelection(b: Boolean);
begin
  FHideSelection:= b;
  EmbEdit.HideSelection:= FHideSelection;
end;

procedure TbbEdit.SetMaxLength(ml: Integer);
begin
  FMaxLength:= ml;
  EmbEdit.MaxLength:= Fmaxlength;
end;

procedure TbbEdit.SetNumbersOnly(b: Boolean);
begin
  if FNumbersOnly = b then exit;
  FNumbersOnly:= b;
  //EmbEdit.NumbersOnly:= FNumbersOnly;
end;

procedure TbbEdit.SetPasswordChar(pw: Char);
begin
  FPasswordChar:= pw;
  EmbEdit.PasswordChar:= FPasswordChar;
end;

function TbbEdit.GetPopupMenu: TPopupMenu;
begin
  result:= FPopupMenu;
end;

procedure TbbEdit.SetPopupMenu(pm: TPopupMenu);
begin
  if FPopupMenu = pm then Exit;
  FpopupMenu:= pm;
  EmbEdit.PopupMenu:= FPopupMenu;
end;

procedure TbbEdit.SetReadOnly(b: Boolean);
begin
  FReadOnly:= b;
  EmbEdit.ReadOnly:= FReadOnly;
end;

procedure TbbEdit.SetTextHint(th: TTranslateString);
begin
  FTextHint:= th;
  EmbEdit.TextHint:= FTextHint;
end;

// Property Events procedures

procedure TbbEdit.SetOnChange(AValue: TNotifyEvent);
begin

  FOnChange := AValue;
  EmbEdit.OnChange := FOnChange;
end;

procedure TbbEdit.SetOnContextPopup(AValue: TContextPopupEvent);
begin
  FOnContextPopup:= AValue;
  EmbEdit.OnContextPopup:= FOnContextPopup;
end;

//  Process TEdit events

// Update Value property

procedure TbbEdit.EmbEditChange(Sender: TObject);
var
  s: String;
begin
  if FNumbersOnly then
  begin
    if not TryStrToInt(Embedit.Text, FValue) then FValue:= 0;
  end;
end;

procedure TbbEdit.EmbEditClick(Sender: TObject);
begin
  Click;
end;

procedure TbbEdit.EmbEditDblClick(Sender: TObject);
begin
  DblClick;
end;

procedure TbbEdit.EmbEditDragDrop(Sender, Source: TObject; X, Y: Integer);
begin
  DragDrop(Source, X, Y);
end;

procedure TbbEdit.EmbEditDragOver(Sender, Source: TObject; X, Y: Integer;
                              State: TDragState; var Accept: Boolean);
begin
  DragOver (Source, X, Y, State, Accept);
end;

procedure TbbEdit.EmbEditEditingDone(Sender: TObject);
begin
  EditingDone;
end;

procedure TbbEdit.EmbEditOnEnter(Sender: TObject);
begin
  DoEnter;
end;

procedure TbbEdit.EmbEditOnExit(Sender: TObject);
begin
  DoExit;
end;

procedure TbbEdit.EmbEditKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  KeyDown(Key, Shift);
end;

// Here we replace native NumbersOnly to allow negative integers

procedure TbbEdit.EmbEditOnKeyPress(Sender: TObject; var Key: char);
begin
  if FNumbersOnly then
  begin
    // Autorise uniquement les chiffres, la touche Retour arrière (#8)
    if not (Key in ['0'..'9', #8, '-']) then
    Key := #0;
    // Minus key only on first position
    if (key='-') and (length(Tedit(Sender).Text) >0 ) then key:= #0;
  end;
  KeyPress(Key);
end;

procedure TbbEdit.EmbEditOnKeyUp(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  KeyUp(Key, Shift);
end;

procedure TbbEdit.EmbEdit1MouseDown(Sender: TObject; Button: TMouseButton;
                                Shift: TShiftState; X, Y: Integer);
begin
  MouseDown(Button, Shift, X, Y);
end;

procedure TbbEdit.EmbEditMouseEnter(Sender: TObject);
begin
  MouseEnter;
end;

procedure TbbEdit.EmbEditMouseLeave(Sender: TObject);
begin
  MouseLeave;
end;

procedure TbbEdit.EmbEditMouseMove(Sender: TObject; Shift: TShiftState; X,  Y: Integer);
begin
  MouseMove(Shift, X, Y);
end;

procedure TbbEdit.EmbEditMouseUp(Sender: TObject; Button: TMouseButton;
                                   Shift: TShiftState; X, Y: Integer);
begin
  MouseUp(Button, Shift, X, Y);
end;

// Force proper height when anything in Edit child change height
procedure TbbEdit.EmbEditResize(Sender: TObject);
var
  OnResiz: TNotifyEvent;
begin
  OnResiz:= OnResize;
  OnResize:= nil;
  Height:= EmbEdit.Height+8;
  OnResize:= OnResiz;
end;

procedure TbbEdit.EmbEditMouseWheel(Sender: TObject; Shift: TShiftState;
                             WheelDelta: Integer; MousePos: TPoint; var Handled: Boolean);
begin
  Handled:= DoMouseWheel(Shift, WheelDelta, MousePos);
end;

procedure TbbEdit.EmbEditMouseWheelDown(Sender: TObject; Shift: TShiftState;
                                 MousePos: TPoint; var Handled: Boolean);
begin
  Handled:= DoMouseWheelDown(Shift, MousePos);
end;

procedure TbbEdit.EmbEditMouseWheelUp(Sender: TObject; Shift: TShiftState;
                                MousePos: TPoint; var Handled: Boolean);
begin
  Handled:= DoMouseWheelUp(Shift, MousePos);
end;

procedure TbbEdit.EmbEditStartDrag(Sender: TObject; var DragObject: TDragObject);
begin
  DoStartDrag(DragObject);
end;

procedure TbbEdit.EmbEditUTF8KeyPress(Sender: TObject; var UTF8Key: TUTF8Char);
begin
  UTF8KeyPress(UTF8Key);
end;


// General component procedures
// Change text value on desing state
procedure TbbEdit.SetName(const Value: TComponentName);
var
 ChangeText: Boolean;
begin
 ChangeText := (csSetCaption in ControlStyle) and
               not (csLoading in ComponentState) and
               (Name = Text) and
               ((Owner = nil) or not (Owner is TControl) or
               not (csLoading in TControl(Owner).ComponentState));
 inherited SetName(Value);
 if ChangeText then Text := Value;
end;




procedure TbbEdit.DoOnResize;
begin
 // Calls OnResize automatically at runtime
 inherited DoOnResize;
  // This code runs immediately when drag the panel handles in the Form Designer
  UpdateInternalLayout;
end;

procedure TbbEdit.UpdateInternalLayout;
begin
  EmbEdit.width:= Width-3;
  Height:= EmbEdit.Height+8;
  Invalidate;
end;

procedure TbbEdit.Loaded;
begin
inherited Loaded;
  if (csDesigning in ComponentState) then
  begin
    //EmbEdit.text:= self.Name;
  end else
  begin

  end;
  if Color=clDefault then Color:= clWindow;

 // Self.Name is now populated (e.g., 'MyComponent1')
// EmbEdit.text:= self.Name;
end;

Procedure TbbEdit.Paint;
begin
  inherited Paint;
  //Top border with place for caption
 if (BorderColor <> clNone) then
  begin
    Canvas.Pen.Color:= fBorderColor;
    Canvas.Line(0, 0, width,0);  // Bottom line
    Canvas.Line(0, height-1, width,height-1);  // Bottom line
    Canvas.Line(0,0,0,height); // left
    Canvas.Line(width-1,0,width-1,height);
  end;
  Canvas.Brush.Style:= bsClear;
end;







end.

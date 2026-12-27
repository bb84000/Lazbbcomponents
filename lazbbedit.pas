//******************************************************************************
// IUnit LazbbEdit
// Tedit clone with borders
// bb - sdtp - December 2026
//
//******************************************************************************

unit lazbbedit;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, LResources, Forms, Controls, Graphics, Dialogs, StdCtrls, ExtCtrls, propedits;

type
  TBorderKind = (bkNone, bkSingle, bkColor);

  TbbEdit = class(TCustomPanel)
  private
    EmbEdit: TEdit;             // Embedded Tedit
    Ftext: String;
    ColSiz: Boolean;
    FOnChange: TNotifyEvent;
    FOnChangeBounds: TNotifyEvent;
    OldOnChangeBounds: TNotifyEvent;
    FAlignment: TAlignment;
    FAutoSelect: Boolean;
    FBiDiMod: TBiDiMode;
    FBorderSpacing: TControlBorderSpacing;
    FbbBorderStyle: TBorderStyle;
    FCharCase: TEditCharCase;
    FCurser: Tcursor;         // changed name to avoid conflicts
    FDoubleBuffer: Boolean;
    FDragCursor: TCursor;
    FDragKind: TDragKind;
    FDragMode: TDragMode;
    FBorderColor: TColor;
    FborderKind: TBorderKind;
    CurInnerBorder: Integer;
    bbColor: TColor;
  protected                //
    Procedure Paint; override;
    procedure SetText (s: String);
    function GetText: string;
    procedure SetAlignment (al: TAlignment);
    procedure SetAutoSelect(b: Boolean);
    procedure SetBiDiMod(bidi: TBiDiMode);
    procedure SetBorderColor(bc: TColor);
    procedure SetBorderKind(bk: TBorderKind);
    procedure SetBorderSpacing(bsp: TControlBorderSpacing);
    function GetbbBorderStyle: TBorderStyle;
    procedure SetbbBorderStyle (bs: TborderStyle);
    procedure SetCharCase(cc: TEditCharCase);
    procedure SetCurser(sc: TCursor);
    procedure SetDoubleBuffer(b: Boolean);
    procedure SetDragCursor(sc: TCursor);
    procedure SetDragKind(dk: TdragKind);
    procedure SetDragMod(dm: TDragMode);
    procedure Loaded; override;
    procedure SetOnChange(AValue: TNotifyEvent);
    //procedure SetOnChangeBounds(AValue: TNotifyEvent);
    // suggested by Google AI to set default caption/text to name value
    procedure CalculatePreferredSize(var PreferredWidth, PreferredHeight: Integer;
                                     WithThemeSpace: Boolean); override;
    procedure SetName(const Value: TComponentName); override;
  public
    constructor Create(AOwner : Tcomponent);override;
  published
    property Align;
    Property Alignment: TAlignment read FAlignment write SetAlignment default taLeftJustify;
    property Anchors;
    property AutoSelect: Boolean read FAutoSelect write SetAutoSelect default True;
    //property BevelInner;
    //Property BevelOuter;
    property BiDiMode: TBiDiMode read FBiDiMod write SetBiDiMod default bdLeftToRight;
    property BorderColor: TColor read fBorderColor write setBorderColor;
    property BorderSpacing; //: TControlBorderSpacing read FBorderSpacing write setBorderSpacing;
    property BorderStyle: TBorderStyle read GetBorderStyle write SetBorderStyle;


   // property BorderKind: TBorderKind read FBorderkind write SetBorderKind default bkSingle;
    property CharCase: TEditCharCase read FCharCase write SetCharCase default ecNormal;
    Property Color;
    Property Cursor: Tcursor read FCurser write SetCurser default crDefault;
    property DoubleBuffered: Boolean read FDoubleBuffer write SetDoubleBuffer default true;
    property DragCursor: TCursor read FDragCursor write SetDragCursor default crDrag;
    property DragKind: TDragKind read FDragKind write FDragKind default dkDrag;
    property DragMode: TDragMode read FDragMode write SetDragMod default dmManual;
    Property Font;
    property Text: String read Gettext write SetText;
    property OnChange: TNotifyEvent read FOnChange write SetOnChange;
    //property OnChangeBounds: TNotifyEvent read FOnChangeBounds write FOnChangeBounds;
    property OnResize;
  end;

procedure Register;

implementation

procedure Register;
begin
  {$I lazbbedit_icon.lrs}
  RegisterComponents('lazbbComponents',[TbbEdit]);
end;


constructor TbbEdit.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  AutoSize := True; // Required for CalculatePreferredSize to take effect
  EmbEdit:= TEdit.Create(self);
  EmbEdit.Parent:= self;
  Height:= 25;
  EmbEdit.ParentFont:= true;
  EmbEdit.ParentColor:= True;
  //EmbEdit.height:= 25;
  EmbEdit.BorderStyle:= bsNone;
  EmbEdit.SetSubComponent(True); // Important if exposed as a published property
  self.Caption:= '';
  ControlStyle := ControlStyle - [csAutoSize0x0]+ [csOpaque];;
  BorderColor:= clNone;
  Borderstyle:= bsSingle;
  //Centrage vertical
  EmbEdit.BorderSpacing.InnerBorder:= 0;
  //Embedit.Align:= altop;
  EmbEdit.borderSpacing.Top:= 1;
  BevelInner:= bvNone;
  BevelOuter:= bvNone;
  CurInnerBorder:= BorderSpacing.InnerBorder;

end;

procedure TbbEdit.SetAutoSelect(b: Boolean);
begin
  if FAutoSelect = b then exit;
  FAutoSelect:= b;
  EmbEdit.AutoSelect:= FAutoSelect;
end;

function TbbEdit.GetText: string;
begin
  Result := EmbEdit.Text;
end;

procedure TbbEdit.settext (s: String);
begin
  if FText = s then exit;
  FText:= s;
  EmbEdit.Text:= Ftext;
  if Assigned(FOnChange) then FOnChange(Self);;
end;

procedure TbbEdit.SetOnChange(AValue: TNotifyEvent);
begin
  FOnChange := AValue;
  EmbEdit.OnChange := FOnChange;
end;

procedure TbbEdit.SetAlignment (al: TAlignment);
begin
  if FAlignment = al then exit;
  FAlignment:= al;
  EmbEdit.Alignment:= FAlignment;
end;

procedure TbbEdit.SetBiDiMod(bidi: TBiDiMode);
begin
  if FBiDiMod = bidi then exit;
  FBiDiMod:= bidi;
  EmbEdit.BiDiMode:= FBiDiMod;
end;

procedure  TbbEdit.SetBorderColor(bc: TColor);
begin
  if bc = fBorderColor then exit;;
  AutoSize:= True;
  fBorderColor:= bc;
  //if BorderStyle = bsSingle then exit;
  if (FBorderColor <> clNone) then
  begin
     invalidate;

  end;

  //
end;

function TbbEdit.GetbbBorderStyle: TBorderStyle;
begin
  Result:= inherited BorderStyle;
end;

procedure TbbEDit.SetbbBorderStyle(bs: TBorderStyle);
begin
  // Votre code personnalisé avant le changement
  if inherited BorderStyle = bs then exit;
  inherited BorderStyle := bs;
  Autosize:= true;

end;

procedure TbbEdit.SetBorderKind(bk: TBorderKind);

begin
  if FborderKind = bk then exit;
  FBorderkind:= bk;
  Autosize:=True;
  Case FborderKind of
    bkNone: begin
      BorderStyle:= bsNone;
    end;
    bkSingle:begin
      BorderStyle:= bsSingle;
    end;
    bkColor: begin
      BorderStyle:= bsnone;
      Autosize:= False;
      EmbEdit.Left:=2;
      EmbEdit.top:=2;
      Embedit.Width:= width-3;
      //INvalidate;

    end;
  end;
end;

procedure TbbEdit.SetBorderSpacing(bsp: TControlBorderSpacing);
begin
  if FBorderSpacing = bsp  then exit;
  FBorderSpacing:= bsp;
  EmbEdit.BorderSpacing:= FBorderSpacing;
  CurInnerBorder:= FBorderSpacing.InnerBorder;
end;

procedure TbbEdit.SetCharCase(cc: TEditCharCase);
begin
  if FCharCase = cc then exit;
  FCharCase:= cc;
  EmbEdit.CharCase:= FCharCase;
end;

procedure TbbEdit.SetCurser(sc: TCursor);
begin
  if FCurser = sc then exit;
  FCurser:= sc;
  EmbEdit.Cursor:= FCurser;
end;

procedure TbbEdit.SetDoubleBuffer(b: Boolean);
begin
  if FDoubleBuffered = b then exit;
  FDoubleBuffered:= b;
  EmbEdit.DoubleBuffered:= FDoubleBuffered;
end;

procedure TbbEdit.SetDragCursor(sc: TCursor);
begin
  if FDragCursor = sc then exit;
  FDragCursor:= sc;
  EmbEdit.DragCursor:= FDragCursor;
end;

procedure TbbEdit.SetDragKind(dk: TdragKind);
begin
  if FDragKind = dk then exit;
  FDragKind:= dk;
  EmbEdit.DragKind:= FDragKind;
end;

procedure TbbEdit.SetDragMod(dm: TDragMode);
begin
  if FDragMode = dm then exit;
  FDragMode:= dm;
  EmbEdit.DragMode:= FDragMode;
end;

procedure TbbEdit.CalculatePreferredSize(var PreferredWidth, PreferredHeight: Integer;
  WithThemeSpace: Boolean);
begin
 // inherited CalculatePreferredSize(PreferredWidth, PreferredHeight, WithThemeSpace);
  if Assigned(EmbEdit) then
  begin
    // Set preferred height to inner control's height + any top/bottom padding
    PreferredHeight := EmbEdit.Height+8;
    // Leave PreferredWidth as 0 so the user can freely resize the width at design time
    PreferredWidth := 0;

  end;
end;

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

procedure TbbEdit.Loaded;
begin
inherited Loaded;
  if (csDesigning in ComponentState) then
  begin
    EmbEdit.text:= self.Name;
  end else
  begin

  end;
  if Color=clDefault then Color:= clWindow;

 // Self.Name is now populated (e.g., 'MyComponent1')
// EmbEdit.text:= self.Name;
end;

Procedure TbbEdit.Paint;
var
  style: TTextStyle;
  txth, txtw: integer;
  lmrg: integer;
begin
  {  Canvas.Region.ClipRect;
  Canvas.Font:= Font;
  Style.SystemFont:= false;
  Canvas.Font.Style:= Font.Style;
  txth:= Canvas.TextHeight(caption);
  txtw:= Canvas.TextWidth(caption);
  lmrg:= 15;
  Case Alignment of
   taCenter: lmrg:= (width-txtw) div 2;
   taLeftJustify: lmrg:= 15;
   taRightJustify: lmrg:= width-txtw-15;
  end;
  // Remove background color on the full panel
  // replace with the parent/owner color
  Canvas.Brush.Color:= TWinControl(Parent).Color;
  Canvas.FillRect(Rect(0, 0, width, height));
  // Fill color on the used surface
  Canvas.Brush.Color:= Color;
  Canvas.FillRect(Rect(0, 8, width, height));
  Style.Opaque := True; }
  //Top border with place for caption
 if (BorderStyle = bsNone) then
  begin
     ;
    AutoSize:= False;
    EmbEdit.Top:= 3;
    EmbEdit.Left:= 2;
    EmbEdit.width:= width-3;
    Canvas.Pen.Color:= fBorderColor;
    Canvas.Line(0, 0, width,0);  // Bottom line
    Canvas.Line(0, height-1, width,height-1);  // Bottom line
    Canvas.Line(0,0,0,height); // left
    Canvas.Line(width-1,0,width-1,height);
  end;
  Canvas.Brush.Style:= bsClear;

  //Canvas.TextRect(Rect(lmrg, 0, txtw+lmrg, txth), lmrg ,0,caption, Style);}

end;







end.

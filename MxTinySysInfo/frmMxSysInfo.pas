unit frmMxSysInfo;

{$IFDEF FPC}
   {$mode OBJFPC}{$H+}
   {$modeswitch UNICODESTRINGS+}

   {$DEFINE dlu_Generics}
   {$DEFINE dlu_Unicode}
{$ELSE}
   {$MESSAGE HINT 'Tested only for LAZARUS!'}
{$ENDIF}

interface

uses Classes
   , Forms
   , Graphics
   , laz.VirtualTrees
   , Controls;

type TSysInfoLang = ( silEn, silPl );
type TSysInfoPosi = ( sipOS, sipProc, sipMem, sipUser, sipComp );
type TSysInfos = set of TSysInfoPosi;

{ TSysInfoFrame }
type TSysInfoFrame = class( TFrame)
    vst: TLazVirtualStringTree;
    procedure vstChecked(Sender: TBaseVirtualTree; Node: PVirtualNode);
    procedure vstDblClick( Sender: TObject) ;
    procedure VstFreeNode( Sender: TBaseVirtualTree; Node: PVirtualNode) ;
    procedure vstGetHint(Sender: TBaseVirtualTree; Node: PVirtualNode;
      Column: TColumnIndex; var {%H-}LineBreakStyle: TVTTooltipLineBreakStyle;
      var HintText: AnsiString);
    procedure VstGetNodeDataSize( Sender: TBaseVirtualTree;
      var NodeDataSize: Integer) ;
    procedure VstGetText( Sender: TBaseVirtualTree; Node: PVirtualNode;
      Column: TColumnIndex; TextType: TVSTTextType; var CellText: AnsiString) ;
    procedure vstMouseMove( Sender: TObject; {%H-}Shift: TShiftState; X,Y: Integer) ;
    procedure VstPaintText( Sender: TBaseVirtualTree;
      const TargetCanvas: TCanvas; Node: PVirtualNode; Column: TColumnIndex;
      TextType: TVSTTextType) ;
  strict private
    FLang : TSysInfoLang;
    //
    procedure PreInitVst();
    //
    procedure AddInfoOS();
    procedure AddInfoProcessor();
    procedure AddInfoMemory;
    procedure AddInfoUser();
    procedure AddInfoComp();
  public
    //
    constructor Create(AOwner: TComponent); override; overload;
    constructor Create(AOwner: TComponent; const AAlign: TAlign); overload;
    //
    procedure InitVst();
    //
    procedure AddStandardInfo( const AInfos: TSysInfos = [] );
    procedure AddFileInfo( const AFileName: string; const AFileDesc: string = '' );
    function AddInfoEx(p: PVirtualNode; const AKey, AValue: UnicodeString; const AHint: UnicodeString = ''): PVirtualNode; overload;
    function AddInfoEx(p: PVirtualNode; const AKey, AValue: AnsiString; const AHint: AnsiString = ''): PVirtualNode; overload;
    //
    property Language: TSysInfoLang read FLang write FLang;
  end;

implementation

uses SysUtils
   , lclIntf
   , lxSystemInfo
   , lxTinyProcessor
   , lxTinySystemInfo
   , lxWinVer4
   , dluFileInfo
   , dluFileLocator
   , siNodeIntf
   , siNodeParam
   ;

{$R *.lfm}

const ALangStr: array[ TSysInfoPosi, TSysInfoLang ] of string = (
                        ( 'OS',        'System op.' ),
                        ( 'Processor', 'Procesor'   ),
                        ( 'Memory',    'RAM'        ),
                        ( 'User',      'Użytkownik' ),
                        ( 'Computer',  'Komputer'   )
                     );

{ TSysInfoFrame }

constructor TSysInfoFrame.Create(AOwner: TComponent; const AAlign: TAlign);
begin
   Create(AOwner);
   Align := AAlign;
end;

constructor TSysInfoFrame.Create(AOwner: TComponent);
begin
   inherited Create(AOwner);
   if AOwner is TWinControl
      then self.Parent := AOwner as TWinControl
      else raise Exception.Create( 'Parent must be TWinControl type' );
   FLang := silEn;
   //
   // InitVst musi się wykonać przed AddStandardInfo/AddInfoEx,
   // bo zaczyna od RootNodeCount := 0 (kasuje węzły z LFM)
   InitVst();
end;

procedure TSysInfoFrame.PreInitVst();
begin
   with vst do begin
      ParentColor       := true;
      Indent            := 10;
      DefaultNodeHeight := 15;
      CheckImageKind    := ckLightCheck;
      with TreeOptions do begin
          AutoOptions      := AutoOptions
                              - [ toAutoSpanColumns ]
                              - [ toAutoSort        ];
          MiscOptions      := MiscOptions
                              - [ toGridExtensions  ]
                              + [ toCheckSupport    ]
                              - [ toReadOnly        ];
          PaintOptions     := PaintOptions
                              - [ toShowHorzGridLines, toShowVertGridLines, toFullVertGridLines  ]
                              - [ toShowTreeLines, toShowRoot   ];
          SelectionOptions := SelectionOptions
                              + [ toFullRowSelect   ]
                              - [ toMultiSelect     ];
          StringOptions    := StringOptions
                              - [ toShowStaticText  ];
      end;
   end;
end;

procedure TSysInfoFrame.InitVst();
begin
   PreInitVst();
   with vst do begin
      Color             := Parent.Color;
      RootNodeCount     := 0;

      // ************************************************************************
      // From VirtualTrees.pas
      // ************************************************************************
      //
      // DefaultColumnOptions = [ coAllowClick,    coDraggable,
      //                          coEnabled,       coParentBidiMode,
      //                          coParentColor,   coResizable,
      //                          coShowDropmark,  coVisible,
      //                          coAllowFocus,    coEditable
      //                        ];
      //
      // TVTColumnOption = (
      //   coAllowClick,            // + Column can be clicked (must be enabled too).
      //   coDraggable,             // + Column can be dragged.
      //   coEnabled,               // + Column is enabled.
      //   coParentBidiMode,        // + Column uses the parent's bidi mode.
      //   coParentColor,           // + Column uses the parent's background color.
      //   coResizable,             // + Column can be resized.
      //   coShowDropMark,          // + Column shows the drop mark if it is
      //                            //   currently the drop target.
      //   coVisible,               // + Column is shown.
      //   coAutoSpring,            // - Column takes part in the auto spring
      //                            //   feature of the header (must be resizable too).
      //   coFixed,                 // - Column is fixed and can not be selected or scrolled etc.
      //   coSmartResize,           // - Column is resized to its largest entry
      //                            //   which is in view (instead of its largest
      //                            //   visible entry).
      //   coAllowFocus,            // + Column can be focused.
      //   coDisableAnimatedResize, // - Column resizing is not animated.
      //   coWrapCaption,           // - Caption could be wrapped across several
      //                            //   header lines to fit columns width.
      //   coUseCaptionAlignment,   // - Column's caption has its own aligment.
      //   coEditable               // + Column can be edited
      // );
      //
      // ***********************************************************************

      with Header do begin
         Columns.Clear;

         with Columns.Add do begin
            Text       := 'Parameter';
            MinWidth   := 50;
            Width      := 100;
            Alignment  := taRightJustify;
            Options    := DefaultColumnOptions + [ coSmartResize ];
         end;

         with Columns.Add do begin
            Text       := 'Value';
            MinWidth   := 150;
            Width      := 150;
            Options    := DefaultColumnOptions + [coAutoSpring];
         end;

         Options := Options + [ hoAutoResize ]
                            + [ hoAutoSpring ]
                            + [ hoShowHint   ]
                            - [ hoVisible    ];

         Columns[0].Width := 100;
      end;
      ReinitNode( nil, true );
      FullExpand( nil );
      Invalidate;
   end;
end;

procedure TSysInfoFrame.AddInfoMemory;
  const aLng: array[ TSysInfoLang ] of TuLocalization = ( ulEn, ulPl );
begin
   AddInfoEx( nil, ALangStr[ sipMem, FLang ], GetMemoryInfo( false, aLng[ FLang ] ) );
end;

(******************************************************************************)
procedure TSysInfoFrame.AddInfoOS();
  var node: PVirtualNode;
      ts  : TStrings;
      i   : integer;
begin
   with TWindowsVersion.GetWinver() do begin
      node := AddInfoEx( nil, ALangStr[ sipOS, FLang ], UnicodeString(FullName) + ' [' + UnicodeString(CompilationInfo) + ']' );
      VST.CheckType[ Node ] := ctButton;
      ts := TStringList.Create();
      AllProperties( ts );
      for i:=0 to ts.Count-1 do AddInfoEx( node, '', UnicodeString( ts[i] ) );
      ts.Free;
      Free;
   end;
end;

(******************************************************************************)
procedure TSysInfoFrame.AddInfoProcessor;
  var node: PVirtualNode;
      rx  : TuTinyProcessorParam;
begin
   lxTinyProcessor.GetProcInfo( rx );
   node := AddInfoEx( nil, ALangStr[ sipProc, FLang ], rx.VersionStr );
   VST.CheckType[ node ] := ctButton;

   AddInfoEx( node, '', 'Cores: ' + UnicodeString(rx.Cores.ToString) );
   AddInfoEx( node, '', 'Socket: ' + rx.SocketStr   );
   AddInfoEx( node, '', 'Voltage: ' + rx.VoltageStr  );
   AddInfoEx( node, '', 'Max speed: ' + rx.MaxSpeedStr );
end;

(******************************************************************************)
procedure TSysInfoFrame.AddInfoUser();
  var uish : string;
begin
   uish := SysUtils.GetEnvironmentVariable('USERNAME') + '@' +
           SysUtils.GetEnvironmentVariable('COMPUTERNAME');

   AddInfoEx( nil, ALangStr[ sipUser, FLang ], uish );
end;

(******************************************************************************)
procedure TSysInfoFrame.AddInfoComp();
begin
   AddInfoEx( nil, ALangStr[ sipComp, FLang ], lxTinySystemInfo.GetProductInfo() );
end;

(******************************************************************************)
function TSysInfoFrame.AddInfoEx(p: PVirtualNode; const AKey, AValue: UnicodeString; const AHint: UnicodeString): PVirtualNode;
begin
   if not Assigned( p )
      then Result := VST.AddNodeLast( nil, TsiParamObj.Create( AKey, AValue, AHint ) )
      else Result := VST.AddNodeLast( p,   TsiSubParamObj.Create( AKey, AValue, AHint ) );
end;

function TSysInfoFrame.AddInfoEx(p: PVirtualNode; const AKey, AValue: AnsiString; const AHint: AnsiString): PVirtualNode;
begin
   Result := AddInfoEx( p, UTF8Decode(AKey), UTF8Decode(AValue), UTF8Decode(AHint) );
end;

procedure TSysInfoFrame.AddStandardInfo( const AInfos: TSysInfos );
  var infos: TSysInfos;
      si   : TSysInfoPosi;
begin
   infos := AInfos;
   if infos = []
      then for si in TSysInfoPosi do infos := infos + [si];

   for si in infos do
      case si of
        sipOS   : AddInfoOS();
        sipProc : AddInfoProcessor();
        sipMem  : AddInfoMemory();
        sipUser : AddInfoUser();
        sipComp : AddInfoComp();
        else      AddInfoEx( nil, 'UNKNOWN', 'UNKNOWN' );
      end;
end;

procedure TSysInfoFrame.AddFileInfo(const AFileName: string; const AFileDesc: string);
  const cNotFound = '???';
  var path : UnicodeString;
      ver  : UnicodeString;
begin
   // LookForFile pracuje na AnsiString (UTF-8): konwersja tylko tutaj
   path := UTF8Decode( LookForFile( UTF8Encode(AFileName), true, [ '.' ] ) );

   ver := '';
   if path <> '' then ver := GetFileInfo( path ).FileVersion;
   if ver = '' then ver := cNotFound;

   // same UnicodeString, więc wybiera się przeciążenie UnicodeString (bez UTF8Decode w środku)
   AddInfoEx( nil, AFileDesc, ver, path );
end;




procedure TSysInfoFrame.VstPaintText( Sender: TBaseVirtualTree;
                                          const TargetCanvas: TCanvas;
                                          Node: PVirtualNode;
                                          Column: TColumnIndex;
                                          TextType: TVSTTextType) ;
begin
  with PNodeData(Sender.GetNodeData(Node))^ do
     if Assigned( NodeObjIntf ) and (TextType = ttNormal) then begin
        NodeObjIntf.SetFontTo( Column, TargetCanvas.Font );
     end;
end;

procedure TSysInfoFrame.VstGetText( Sender: TBaseVirtualTree;
                                        Node: PVirtualNode;
                                        Column: TColumnIndex;
                                        TextType: TVSTTextType;
                                        var CellText: AnsiString) ;
begin
   with PNodeData(Sender.GetNodeData(Node))^ do
      if Assigned( NodeObjIntf ) and (TextType = ttNormal) then begin
         if (Column = 0) or (Column = 1 )
            then CellText := AnsiString( NodeObjIntf.GetNormalText( Column ) )
            else CellText := 'xyz';
      end;
end;

procedure TSysInfoFrame.VstFreeNode( Sender: TBaseVirtualTree; Node: PVirtualNode) ;
begin
   PNodeData(Sender.GetNodeData( Node ))^.ReleaseData;
end;

//procedure TSysInfoFrame.vstGetCursor(Sender: TBaseVirtualTree; var Cursor: TCursor);
//  var HitInfo : THitInfo;
//      P       : TPoint;
//begin
//   with Sender as TBaseVirtualTree do begin
//      HitInfo := Default( THitInfo );
//      P := ScreenToClient(Mouse.CursorPos);
//      GetHitTestInfoAt( P.X, P.Y, True, HitInfo);
//      if Assigned( HitInfo.HitNode ) and OverText( HitInfo)
//         then Cursor := GetNodeObject( HitInfo.HitNode ).GetMouseCursor( HitInfo.HitColumn )
//         else Cursor := parent.Cursor;
//   end;
//end;

procedure TSysInfoFrame.vstMouseMove( Sender: TObject; Shift: TShiftState; X,Y: Integer) ;
  var HitInfo : THitInfo;
begin
   with Sender as TBaseVirtualTree do begin
      HitInfo := Default( THitInfo );
      GetHitTestInfoAt( X, Y, True, HitInfo );
      if Assigned( HitInfo.HitNode ) and OverText( HitInfo )
         then Cursor := GetNodeObject( HitInfo.HitNode ).GetMouseCursor( HitInfo.HitColumn )
         else Cursor := parent.Cursor;
   end;
end;

procedure TSysInfoFrame.vstGetHint( Sender: TBaseVirtualTree;
                                    Node: PVirtualNode; Column: TColumnIndex;
                                    var LineBreakStyle: TVTTooltipLineBreakStyle;
                                    var HintText: AnsiString);
  var HitInfo : THitInfo;
      P: TPoint;
begin
   //with Sender as TBaseVirtualTree do begin
   //   if (Column=1) and Assigned( Node ) and (Cursor=GetNodeObject( Node ).GetMouseCursor( Column )) then begin
   //      HitInfo := Default( THitInfo );
   //      P := ScreenToClient(Mouse.CursorPos);
   //      GetHitTestInfoAt( P.X, P.Y, True, HitInfo);
   //      if OverText(HitInfo) then
   //         HintText := AnsiString( GetNodeObject( Node ).GetExtraParam( NODE_HINT ) );
   //   end;
   //end;
   with Sender as TBaseVirtualTree do begin
      if (Column=0) and Assigned( Node ) and (Cursor=GetNodeObject( Node ).GetMouseCursor( Column )) then begin
         HitInfo := Default( THitInfo );
         P := ScreenToClient(Mouse.CursorPos);
         GetHitTestInfoAt( P.X, P.Y, True, HitInfo);
         if OverText(HitInfo) then
            HintText := AnsiString( GetNodeObject( Node ).GetExtraParam( NODE_HINT ) );
      end;
   end;
end;

procedure TSysInfoFrame.vstDblClick( Sender: TObject) ;
  var Node : PVirtualNode;
begin
   with Sender as TBaseVirtualTree do begin
      Node := GetNodeAt( ScreenToClient( Mouse.CursorPos ) );
      if Assigned( Node ) then
         with GetNodeObject( Node ) do
            if GetNodeType() = sinUrl then
               OpenUrl( UTF8Encode( GetExtraParam( NODE_URL ) ) );
   end;
end;

procedure TSysInfoFrame.vstChecked(Sender: TBaseVirtualTree; Node: PVirtualNode );
begin
   if Node^.CheckType = ctButton then
      with (Sender as TBaseVirtualTree) do begin
         Expanded[ Node ] := not Expanded[ Node ];
         Refresh;
      end;
end;

procedure TSysInfoFrame.VstGetNodeDataSize( Sender: TBaseVirtualTree; var NodeDataSize: Integer) ;
begin
   NodeDataSize := SizeOf( TNodeData );
end;

end.


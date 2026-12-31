unit fu_finder;

{$mode objfpc}{$H+}

{
Copyright (C) 2023 Patrick Chevalley

http://www.ap-i.net
pch@ap-i.net

This program is free software: you can redistribute it and/or modify
it under the terms of the GNU General Public License as published by
the Free Software Foundation, either version 3 of the License, or
(at your option) any later version.

This program is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.

You should have received a copy of the GNU General Public License
along with this program.  If not, see <http://www.gnu.org/licenses/>. 

}

interface

uses  UScaleDPI, u_global, u_utils, Graphics, Dialogs, u_translation, cu_camera, indiapi,
      fu_visu, cu_astrometry, pu_findercalibration, math, LCLIntf, cu_waitthread, u_help,
  Classes, SysUtils, FileUtil, Forms, Controls, StdCtrls, ExtCtrls, ComCtrls, SpinEx, Buttons, Menus, EditBtn;

type

  { Tf_finder }

  Tf_finder = class(TFrame)
    Binning: TSpinEditEx;
    btnHelp: TSpeedButton;
    BtnPreviewLoop: TButton;
    Button1: TButton;
    ButtonCalibrate: TButton;
    ButtonDark: TButton;
    ButtonMousePosition: TSpeedButton;
    ButtonSetTemp: TButton;
    cbFilterNoise: TCheckBox;
    cbFilterstrength: TComboBox;
    cbSaveImages: TCheckBox;
    cbSoftBinning: TCheckBox;
    Cooler: TCheckBox;
    DirectoryEdit1: TDirectoryEdit;
    ExpDelay: TSpinEditEx;
    Label19: TLabel;
    Label59: TLabel;
    lblPierSide: TEdit;
    Gain: TSpinEditEx;
    Label14: TLabel;
    Label15: TLabel;
    Label16: TLabel;
    Label21: TLabel;
    LabelInfo: TLabel;
    LabelTemperature: TLabel;
    MenuItemCaptureDark: TMenuItem;
    MenuItemClearDark: TMenuItem;
    MenuItemDarkInfo: TMenuItem;
    MenuItemLoadDark: TMenuItem;
    Offset: TSpinEditEx;
    Panel3: TPanel;
    Panel4: TPanel;
    PanelBinning: TPanel;
    PanelGain: TPanel;
    PanelOffset: TPanel;
    PanelTemperature: TPanel;
    PopupMenuDark: TPopupMenu;
    PreviewExp: TFloatSpinEditEx;
    GroupBox1: TGroupBox;
    Label3: TLabel;
    OffsetX: TFloatSpinEditEx;
    Label1: TLabel;
    Label2: TLabel;
    OffsetY: TFloatSpinEditEx;
    Panel1: TPanel;
    Panel2: TPanel;
    PanelVisu: TPanel;
    Temperature: TSpinEditEx;
    ClearMsgTimer: TTimer;
    Title: TLabel;
    procedure BinningChange(Sender: TObject);
    procedure btnHelpClick(Sender: TObject);
    procedure BtnPreviewLoopClick(Sender: TObject);
    procedure Button1Click(Sender: TObject);
    procedure ButtonCalibrateClick(Sender: TObject);
    procedure ButtonDarkMouseDown(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
    procedure ButtonMousePositionClick(Sender: TObject);
    procedure ButtonSetTempClick(Sender: TObject);
    procedure cbSoftBinningChange(Sender: TObject);
    procedure ClearMsgTimerTimer(Sender: TObject);
    procedure CoolerClick(Sender: TObject);
    procedure DirectoryEdit1Change(Sender: TObject);
    procedure GainChange(Sender: TObject);
    procedure MenuItemCaptureDarkClick(Sender: TObject);
    procedure MenuItemClearDarkClick(Sender: TObject);
    procedure MenuItemDarkInfoClick(Sender: TObject);
    procedure MenuItemLoadDarkClick(Sender: TObject);
    procedure OffsetChange(Sender: TObject);
    procedure OffsetXChange(Sender: TObject);
    procedure OffsetYChange(Sender: TObject);
  private
    { private declarations }
    FCamera: T_camera;
    FAstrometry: TAstrometry;
    FonShowMessage: TNotifyMsg;
    FonRedraw,FonSetTemperature,FonSetCooler,FonStart,FonStop: TNotifyEvent;
    FonConfigureFinder, FonCaptureDark, FonLoadDark, FonClearDark,FonDarkInfo: TNotifyEvent;
    FDrawSettingChange: boolean;
    LoopExp:double;
    LoopBin,LoopGain,LoopOffset: integer;
    NextExposureStartTime: double;
    procedure msg(txt:string; level: integer);
    procedure ForceRedraw;
    Procedure Redraw(Sender: TObject);
    Procedure ZoomImage(Sender: TObject);
    procedure SetFilterNoise(value:Boolean);
    function GetFilterNoise:Boolean;
    procedure SetFilterStrength(value:integer);
    function GetFilterStrength:integer;
    procedure SetPierSide(value:string);
    function GetPierSide: string;
  public
    { public declarations }
    visu: Tf_visu;
    constructor Create(aOwner: TComponent); override;
    destructor  Destroy; override;
    procedure SetLang;
    procedure SetTitleColor;
    procedure ShowCalibration;
    procedure SetExposureStartTime;
    Procedure StartExposureAsync(Data: PtrInt);
    procedure StartLoop;
    procedure StopLoop(abort: boolean=true);
    function Snapshot(exp: double; fn: string):boolean;
    property Camera: T_camera read FCamera write FCamera;
    property Astrometry: TAstrometry read FAstrometry write FAstrometry;
    property DrawSettingChange: boolean read FDrawSettingChange write FDrawSettingChange;
    property FilterNoise: boolean read GetFilterNoise write SetFilterNoise;
    property FilterStrength: integer read GetFilterStrength write SetFilterStrength;
    property PierSide: string read GetPierSide write SetPierSide;
    property onStart: TNotifyEvent read FonStart write FonStart;
    property onStop: TNotifyEvent read FonStop write FonStop;
    property onShowMessage: TNotifyMsg read FonShowMessage write FonShowMessage;
    property onRedraw: TNotifyEvent read FonRedraw write FonRedraw;
    property onConfigureFinder: TNotifyEvent read FonConfigureFinder write FonConfigureFinder;
    property onSetTemperature: TNotifyEvent read FonSetTemperature write FonSetTemperature;
    property onSetCooler: TNotifyEvent read FonSetCooler write FonSetCooler;
    property onCaptureDark: TNotifyEvent read FonCaptureDark write FonCaptureDark;
    property onLoadDark: TNotifyEvent read FonLoadDark write FonLoadDark;
    property onClearDark: TNotifyEvent read FonClearDark write FonClearDark;
    property onDarkInfo: TNotifyEvent read FonDarkInfo write FonDarkInfo;
  end;

implementation

{$R *.lfm}

{ Tf_finder }

constructor Tf_finder.Create(aOwner: TComponent);
begin
 inherited Create(aOwner);
 ScaleDPI(Self);
 SetLang;
 SetHelp(self,hlpToolboxFinder);
 visu:=Tf_visu.Create(self);
 visu.BtnFlipHorz.Visible:=false;
 visu.BtnFlipVert.Visible:=false;
 visu.BtnClipping.Visible:=false;
 visu.BtnShowImage.Visible:=false;
 visu.BtnPinVisu.Visible:=false;
 visu.Panel6.Align:=alNone;
 visu.Panel6.Parent:=visu.Panel7;
 visu.Panel6.Left:=visu.BtnZoom2.Left+visu.BtnZoom2.Width+2;
 visu.Panel6.Top:=0;
 visu.LabelPos.Visible:=true;
 visu.BtnClipRange.Down:=true;
 visu.panel1.Parent:=PanelVisu;
 visu.onRedraw:=@Redraw;
 visu.onZoom:=@ZoomImage;
 {$ifdef lclcocoa}
 Panel1.ChildSizing.LeftRightSpacing:=8;
 Panel1.ChildSizing.VerticalSpacing:=4;
 {$endif}
 FinderCapturePath:='';
 FinderCapturingDark:=false;
 FinderPreviewLoop:=false;
 visu.BtnBullsEye.Down:=true;
 NextExposureStartTime:=0;
 LabelInfo.Caption:='';
end;

destructor  Tf_finder.Destroy;
begin
 inherited Destroy;
end;

procedure Tf_finder.SetTitleColor;
begin
  Title.Color:=InterfaceColor[TitleColor,1];
  Title.Font.Color:=InterfaceColor[TitleColor,2];
  Title.Font.Style:=[fsBold];
end;

procedure Tf_finder.SetLang;
begin
  Title.Caption:=rsFinderCamera;
  BtnPreviewLoop.Caption:=rsStartPreview;
  cbSaveImages.Caption:=rsSavePreviewI;
  ButtonMousePosition.Caption:=rsClickOnImage;
  ButtonCalibrate.Caption:=rsCalibrationM;
  ButtonDark.Caption:=rsDark;
  cbFilterNoise.Caption:=rsNoiseFilter;
  MenuItemCaptureDark.Caption:=rsCreateFromCa;
  MenuItemLoadDark.Caption:=rsLoadDarkFile;
  MenuItemClearDark.Caption:=rsClearDarkFra;
  MenuItemDarkInfo.Caption:=rsViewHeader;
  groupbox1.Caption:=rsTargetPositi2;
  label1.Caption:='X '+rsPixel;
  label2.Caption:='Y '+rsPixel;
  label3.Caption:=rsExposure;
  label21.Caption:=rsTemperature;
  ButtonSetTemp.Caption:=rsSet;
  Cooler.Caption:=rsCooler;
  Label14.Caption:=rsBinning;
  Label15.Caption:=rsGain;
  Label16.Caption:=rsOffset2;
  if visu<>nil then visu.SetLang;
end;

procedure Tf_finder.msg(txt:string; level: integer);
begin
 if assigned(FonShowMessage) then FonShowMessage(rsFinderCamera+': '+txt,level);
end;

procedure Tf_finder.StartLoop;
begin
  FinderPreviewLoop:=true;
  FinderCapturingDark:=false;
  FinderCancelPreviewLoop:=false;
  BtnPreviewLoop.Caption:=rsStopPreviewL;
  Binning.Enabled:=false;
  cbSoftBinning.Enabled:=false;
  msg(rsStartPreview,0);
  FCamera.Fits.SetBPM(bpm,0,0,0,0);
  FCamera.Fits.DarkOn:=true;
  FCamera.Fits.FlatOn:=false;
  FCamera.AddFrames:=false;
  FCamera.StackNum:=-1;
  FCamera.StackAllow8bit:=false;
  FCamera.SaveFrames:=false;
  FCamera.AlignFrames:=false;
  FCamera.FrameType:=LIGHT;
  NextExposureStartTime:=0;
  if Assigned(FonStart) then FonStart(self);
  Application.QueueAsyncCall(@StartExposureAsync,0);
end;

procedure Tf_finder.StopLoop(abort: boolean=true);
begin
  FinderPreviewLoop:=false;
  if abort then FCamera.AbortExposure;
  BtnPreviewLoop.Caption:=rsStartPreview;
  Binning.Enabled:=true;
  cbSoftBinning.Enabled:=true;
  if abort then msg(rsStopPreviewL,3);
  ClearMsgTimer.Enabled:=true;
  if Assigned(FonStop) then FonStop(self);
end;

procedure Tf_finder.ClearMsgTimerTimer(Sender: TObject);
begin
  ClearMsgTimer.Enabled:=false;
  LabelInfo.Caption := rsStop;
end;

procedure Tf_finder.SetExposureStartTime;
begin
  NextExposureStartTime:=now+ExpDelay.Value/SecsPerDay;
end;

Procedure Tf_finder.StartExposureAsync(Data: PtrInt);
begin
 if (FCamera.Status=devConnected) then begin
   // check start delay
   if now<NextExposureStartTime then begin
     if not FinderPreviewLoop then exit;
     LabelInfo.Caption:=rsWaiting+ellipsis;
     WaitExecute(50,@StartExposureAsync,0);
     exit;
   end;
   LoopExp:=max(FCamera.ExposureRange.min,PreviewExp.Value);
   LoopGain:=config.GetValue('/Finder/Gain',NullInt);
   LoopOffset:=config.GetValue('/Finder/Offset',NullInt);
   LoopBin:=config.GetValue('/PrecSlew/Binning',1);
   if (LoopBin<>FCamera.BinX)or(LoopBin<>FCamera.BinY) then FCamera.SetBinning(LoopBin,LoopBin);
   FCamera.SoftBinning:=cbSoftBinning.Checked;
   if FCamera.hasGain then begin
     if FCamera.Gain<>LoopGain then begin
       FCamera.Gain:=LoopGain;
     end;
     if FCamera.hasOffset then begin
        if FCamera.Offset<>LoopOffset then
          FCamera.Offset:=LoopOffset;
     end;
   end;
   if FCamera.FrameType<>LIGHT then FCamera.FrameType:=LIGHT;
   FCamera.Fits.DarkOn:=true;
   FCamera.ObjectName:=rsFinderCamera;
   FCamera.StartExposure(LoopExp);
 end
 else begin
    StopLoop;
    if not AllDevicesConnected then msg(rsSomeDefinedD,1);
 end;
end;

procedure Tf_finder.BtnPreviewLoopClick(Sender: TObject);
begin
  if SameGuiderFinder and InternalguiderRunning then begin
    LabelInfo.Caption:='Cannot loop the finder, the same camera is in use by the guider';
    exit;
  end;
  if FinderPreviewLoop then begin
    StopLoop;
  end
  else begin
    StartLoop;
  end;
end;

procedure Tf_finder.ButtonCalibrateClick(Sender: TObject);
var exp,ra2000,de2000:double;
    bin,sgain,soffset: integer;
    restartloop:boolean;
    buf: string;
begin
if (FCamera.Status=devConnected) then begin
  restartloop:=FinderPreviewLoop;
  if FinderPreviewLoop then begin
    StopLoop;
    wait(1);
  end;
  msg(rsCalibration,3);
  f_findercalibration.Astrometry:=FAstrometry;
  if pseudomodal(f_findercalibration) = mrOK then begin
    ra2000:=f_findercalibration.RA;
    de2000:=f_findercalibration.DE;
    if (ra2000=NullCoord)or(de2000=NullCoord) then begin
      msg(rsInvalidCoord,1);
      exit;
    end;
    exp:=max(FCamera.ExposureRange.min,PreviewExp.Value);
    sgain:=config.GetValue('/Finder/Gain',NullInt);
    soffset:=config.GetValue('/Finder/Offset',NullInt);
    bin:=config.GetValue('/PrecSlew/Binning',1);
    msg(format(rsExposureS,[FormatFloat(f3,exp)])+blank+rsSeconds,3);
    if not Fcamera.ControlExposure(exp,bin,bin,LIGHT,ReadoutModeAstrometry,sgain,soffset) then begin
      msg(rsExposureFail,0);
      exit;
    end;
    msg(rsResolve,3);
    FAstrometry.SolveFinderImage;
    if FAstrometry.LastResult and FAstrometry.GetFinderOffset(ra2000,de2000) then begin
      ShowCalibration;
      FAstrometry.FinderBinning:=bin;
      buf:=GetPierSide;
      config.SetValue('/Finder/Offset'+buf+'X',FAstrometry.FinderOffsetX);
      config.SetValue('/Finder/Offset'+buf+'Y',FAstrometry.FinderOffsetY);
      msg(rsNewFinderCal+', '+rsSideOfPier+'='+buf, 3);
      msg(Format(rsMainImageCen, [OffsetX.Text, OffsetY.Text]), 3);
    end
    else begin
      msg('Calibration failed',1);
    end;
  end;
  if restartloop then StartLoop;
end
else msg(rsSomeDefinedD,1);
end;

procedure Tf_finder.ButtonDarkMouseDown(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var p: TPoint;
begin
  p.x:=0;
  p.y:=ButtonDark.Height;
  p:=ButtonDark.ClientToScreen(p);
  PopupMenuDark.PopUp(p.x,p.y);
end;

procedure Tf_finder.ButtonMousePositionClick(Sender: TObject);
begin
ButtonMousePosition.Down:=true;
end;

procedure Tf_finder.ButtonSetTempClick(Sender: TObject);
begin
  if Assigned(FonSetTemperature) then FonSetTemperature(self);
end;

procedure Tf_finder.CoolerClick(Sender: TObject);
begin
  if Assigned(FonSetCooler) then FonSetCooler(self);
end;

procedure Tf_finder.DirectoryEdit1Change(Sender: TObject);
begin
  FinderCapturePath:=DirectoryEdit1.Directory;
end;

procedure Tf_finder.GainChange(Sender: TObject);
begin
  config.SetValue('/Finder/Gain',Gain.Value);
end;

procedure Tf_finder.MenuItemCaptureDarkClick(Sender: TObject);
begin
  if Assigned(FonCaptureDark) then FonCaptureDark(self);
end;

procedure Tf_finder.MenuItemClearDarkClick(Sender: TObject);
begin
  if Assigned(FonClearDark) then FonClearDark(self);
end;

procedure Tf_finder.MenuItemDarkInfoClick(Sender: TObject);
begin
  if Assigned(FonDarkInfo) then FonDarkInfo(self);
end;

procedure Tf_finder.MenuItemLoadDarkClick(Sender: TObject);
begin
  if Assigned(FonLoadDark) then FonLoadDark(self);
end;

procedure Tf_finder.OffsetChange(Sender: TObject);
begin
  config.SetValue('/Finder/Offset',Offset.Value);
end;

Procedure Tf_finder.Redraw(Sender: TObject);
begin
 FDrawSettingChange:=true;
 if Assigned(FonRedraw) then FonRedraw(self);
end;

Procedure Tf_finder.ZoomImage(Sender: TObject);
begin
 FinderImgZoom:=visu.Zoom;
 if Assigned(FonRedraw) then FonRedraw(self);
end;

procedure Tf_finder.ForceRedraw;
begin
  FDrawSettingChange:=true;
  if Assigned(FonRedraw) then FonRedraw(self);
end;

procedure Tf_finder.OffsetXChange(Sender: TObject);
begin
  FAstrometry.FinderOffsetX:=OffsetX.Value;
  if visu.BtnBullsEye.Down then ForceRedraw;
end;

procedure Tf_finder.OffsetYChange(Sender: TObject);
begin
  FAstrometry.FinderOffsetY:=OffsetY.Value;
  if visu.BtnBullsEye.Down then ForceRedraw;
end;

procedure Tf_finder.ShowCalibration;
begin
  OffsetX.Value:=FAstrometry.FinderOffsetX;
  OffsetY.Value:=FAstrometry.FinderOffsetY;
end;

procedure Tf_finder.BinningChange(Sender: TObject);
var oldbin,newbin: integer;
    scaling,x,y: double;
    buf: string;
begin
  oldbin:=FAstrometry.FinderBinning*FAstrometry.FinderSoftBinning;
  newbin:=Binning.Value;
  if cbSoftBinning.Checked then begin
     newbin:=newbin*2;
     FAstrometry.FinderSoftBinning:=2;
  end
  else begin
     FAstrometry.FinderSoftBinning:=1;
  end;
  scaling:=oldbin/newbin;
  FAstrometry.FinderOffsetX:=FAstrometry.FinderOffsetX*scaling;
  FAstrometry.FinderOffsetY:=FAstrometry.FinderOffsetY*scaling;
  FAstrometry.FinderBinning:=Binning.Value;
  buf:=GetPierSide;
  config.SetValue('/Finder/Offset'+buf+'X',astrometry.FinderOffsetX);
  config.SetValue('/Finder/Offset'+buf+'Y',astrometry.FinderOffsetY);
  config.SetValue('/Finder/Binning',astrometry.FinderBinning);
  config.SetValue('/PrecSlew/Binning',Binning.Value);
  config.SetValue('/Finder/SoftBinning',FAstrometry.FinderSoftBinning);
  if buf='W' then buf:='E' else buf:='W';
  x:=config.GetValue('/Finder/Offset'+buf+'X',0);
  y:=config.GetValue('/Finder/Offset'+buf+'Y',0);
  x:=x*scaling;
  y:=y*scaling;
  config.SetValue('/Finder/Offset'+buf+'X',x);
  config.SetValue('/Finder/Offset'+buf+'Y',y);
  ShowCalibration;
  if FinderPreviewLoop then begin
    StopLoop;
    wait(1);
    StartLoop;
  end;
end;

procedure Tf_finder.btnHelpClick(Sender: TObject);
begin
  ShowHelp;
end;

procedure Tf_finder.cbSoftBinningChange(Sender: TObject);
begin
  BinningChange(Sender);
end;

procedure Tf_finder.Button1Click(Sender: TObject);
begin
  if Assigned(FonConfigureFinder) then FonConfigureFinder(self);
end;

function Tf_finder.Snapshot(exp: double; fn: string): boolean;
var bin,sgain,soffset: integer;
begin
try
  if (FCamera.Status=devConnected) then begin
    if FinderPreviewLoop then begin
      StopLoop;
      wait(1);
    end;
    sgain:=config.GetValue('/Finder/Gain',NullInt);
    soffset:=config.GetValue('/Finder/Offset',NullInt);
    bin:=config.GetValue('/PrecSlew/Binning',1);
    msg(format(rsExposureS,[FormatFloat(f3,exp)])+blank+rsSeconds,3);
    FCamera.Fits.DarkOn:=true;
    if not Fcamera.ControlExposure(exp,bin,bin,LIGHT,ReadoutModeCapture,sgain,soffset,true) then begin
      msg(rsExposureFail,0);
      result:=false;
      exit;
    end;
    FCamera.Fits.SaveToFile(fn);
    result:=true;
  end
  else begin
    msg(rsSomeDefinedD,1);
    result:=false;
  end;
except
  result:=false;
end;
end;

procedure Tf_finder.SetFilterNoise(value:Boolean);
begin
  cbFilterNoise.Checked:=value;
end;

function Tf_finder.GetFilterNoise:Boolean;
begin
  result:=cbFilterNoise.Checked;
end;

procedure Tf_finder.SetFilterStrength(value:integer);
begin
  cbFilterstrength.ItemIndex:=value-1;
end;

function Tf_finder.GetFilterStrength:integer;
begin
  result:=cbFilterstrength.ItemIndex+1;
end;

procedure Tf_finder.SetPierSide(value:string);
var buf: string;
begin
  lblPierSide.Text:=value;   // pointing direction, same as internal guider
  buf:=GetPierSide;
  astrometry.FinderOffsetX:=config.GetValue('/Finder/Offset'+buf+'X',0.0);
  astrometry.FinderOffsetY:=config.GetValue('/Finder/Offset'+buf+'Y',0.0);
  ShowCalibration;
  PostMessage(MsgHandle, LM_CCDCIEL, M_RedrawFinderImage, 0);
end;

function Tf_finder.GetPierSide: string;
begin
  if lblPierSide.Text='W' then    // only W/E response here
    result:='W'
  else
    result:='E';
end;

end.


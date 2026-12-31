unit pu_scriptengine;

{$mode objfpc}{$H+}

{
Copyright (C) 2019 Patrick Chevalley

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

{
 Script engine with specific function for CCDciel
}

interface

uses  u_global, u_utils, cu_fits, indiapi, cu_planetarium, fu_ccdtemp, fu_devicesconnection, UScaleDPI,
  fu_capture, fu_preview, fu_mount, cu_wheel, cu_mount, cu_camera, cu_focuser, cu_autoguider, cu_astrometry,
  cu_dome, cu_rotator, cu_safety, cu_weather, pu_pause, u_help,
  fu_cover, cu_cover, fu_internalguider, fu_finder, cu_switch, fu_starprofile,
  Classes, SysUtils, FileUtil, LazFileUtils, Forms, process,
  u_translation, Controls, Graphics, Dialogs, ExtCtrls, CheckLst, Grids, StdCtrls;

const
  MaxPythonScr=10;

type

  TNotifyOutput = procedure(num:integer; msg:TStringList; r: integer; notify:boolean) of object;

  Tradec = class(TObject)
    ra,dec: double;
  end;

  TPythonThread = class(TThread)
  protected
    procedure Execute; override;
    procedure ShowOutput;
  public
    PyProcess: TProcess;
    pynum: integer;
    pycmd, pyscript, pypath, args: string;
    debug, notify: boolean;
    output: TStringList;
    rc: integer;
    FRunning: boolean;
    FOnShowOutput: TNotifyOutput;
    constructor Create;
  end;

  { Tf_scriptengine }

  Tf_scriptengine = class(TForm)
    btnStop: TButton;
    ButtonHelp: TButton;
    Panel1: TPanel;
    ShutdownTimer: TTimer;
    DelayedAsyncTimer: TTimer;
    ScriptGrid: TStringGrid;
    ListScriptTimer: TTimer;
    procedure btnStopClick(Sender: TObject);
    procedure ButtonHelpClick(Sender: TObject);
    procedure DelayedAsyncTimerTimer(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure ListScriptTimerTimer(Sender: TObject);
    procedure ShutdownTimerTimer(Sender: TObject);
  private
    { private declarations }
    Ffits : TFits;
    Fdevicesconnection:Tf_devicesconnection;
    Fcapture: Tf_capture;
    Fpreview: Tf_preview;
    Fccdtemp: Tf_ccdtemp;
    f_mount: Tf_mount;
    f_cover: Tf_cover;
    Fstarprofile: Tf_starprofile;
    Fmount: T_mount;
    Fcamera: T_camera;
    Fguidercamera: T_camera;
    Ffindercamera: T_camera;
    Fcover: T_cover;
    Fdome: T_dome;
    FFocuser: T_focuser;
    Frotator: T_rotator;
    Fsafety: T_safety;
    Fweather: T_weather;
    Ffilter: T_wheel;
    Fautoguider: T_autoguider;
    Fastrometry: TAstrometry;
    Fplanetarium: TPlanetarium;
    FInternalGuider: Tf_internalguider;
    FFinder: Tf_finder;
    FSwitch: TSwitches;
    FonMsg: TNotifyMsg;
    FonStartSequence: TNotifyStr;
    FonStopSequence: TNotifyEvent;
    FonScriptExecute: TNotifyEvent;
    FonScriptAfterExecute: TNotifyEvent;
    FonSaveFitsFile: TNotifyStr;
    FonOpenFitsFile: TNotifyStr;
    FonSlewImageCenter: TNotifyEvent;
    FonPlotDSO,FonPlotHyperleda: TNotifyEvent;
    FonAutofocus: TNotifyBool;
    FonAutomaticAutofocus: TNotifyBool;
    FonConnectDevice,FonDisconnectDevice: TNotifyNum;
    Waitrunning, cancelWait, ScriptCancel: boolean;
    FAstrometryGotoRunning, FAstrometryGotoResult: boolean;
    FParamStr: TStringList;
    RunProcess: TProcess;
    FAsyncMethod: TDataEvent;
    FAsyncData: PtrInt;
    radec: Tradec;
    procedure ListRunning;
    procedure msg(str:string);
    procedure LockSwitch;
    procedure UnLockSwitch;
  public
    { public declarations }
    PythonScr: array[1..MaxPythonScr] of TPythonThread;
    PythonResult: array[1..MaxPythonScr] of integer;
    PythonOutput: array[1..MaxPythonScr] of TStringList;
    procedure SetLang;
    function cmd_DevicesConnection(onoff:string; dev:string=''):string;
    function cmd_MountPark(onoff:string):string;
    function cmd_MountTrack:string;
    function cmd_MountGetTrackingRate:string;
    function cmd_MountSetTrackingRate(rate:string):string;
    function cmd_MountSlew(RA,DE:string):string;
    function cmd_MountSlewAsync(RA,DE:string):string;
    function cmd_MountSync(RA,DE:string):string;
    function cmd_MountAbortMotion:string;
    function cmd_EqmodClearPoints:string;
    function cmd_EqmodClearSyncDelta:string;
    function cmd_EqmodStdSync:string;
    function cmd_EqmodAppendSync:string;
    function cmd_DomePark(onoff:string):string;
    function cmd_DomeSlave(onoff:string):string;
    function cmd_DomeShutter(onoff:string):string;
    function cmd_AutoguiderConnect:string;
    function cmd_AutoguiderCalibrate:string;
    function cmd_AutoguiderStartGuiding:string;
    function cmd_AutoguiderStopGuiding:string;
    function cmd_AutoguiderPause:string;
    function cmd_AutoguiderUnPause:string;
    function cmd_AutoguiderDither:string;
    function cmd_AutoguiderSetSettleTolerance(spx,smint,smaxt:string):string;
    function cmd_AutoguiderGetLockPosition(out sx,sy:string):string;
    function cmd_AutoguiderSetLockPosition(sx,sy:string):string;
    function cmd_AutoguiderStoreLockPosition(sx,sy:string):string;
    function cmd_AutoguiderShutdown:string;
    function cmd_FinderStartLoop(exp:string):string;
    function cmd_FinderStopLoop:string;
    function cmd_FinderSaveImages(onoff:string):string;
    function cmd_FinderSnapshot(exp,basefn,count:string):string;
    function cmd_SetFinderCapturePath(value:string):string;
    function cmd_SetFinderTargetXY(sx,sy: string):string;
    function cmd_InternalGuiderSnapshot(exp,basefn,count:string):string;
    function cmd_InternalGuiderSaveFitsFile(basefn:string):string;
    function cmd_Wheel_GetFilter:string;
    function cmd_Wheel_SetFilter(num:string):string;
    function cmd_Wheel_GetFiltersName(var fl:TStringList):string;
    function cmd_Wheel_SetFiltersName(fl:TStringList):string;
    function cmd_SetFilterOffset(f,o: string):string;
    function cmd_Autofocus_SetExposure(exp:string): string;
    function cmd_Focuser_SetPosition(p:string):string;
    function cmd_Rotator_Sync(p:string):string;
    function cmd_Rotator_Goto(p:string):string;
    function cmd_Ccd_SetTemperature(t:string):string;
    function cmd_Preview_SetExposure(exp:string):string;
    function cmd_Preview_SetBinning(bin:string):string;
    function cmd_Preview_Single:string;
    function cmd_Preview_Loop:string;
    function cmd_Preview_WaitLoop:string;
    function cmd_Preview_Stop:string;
    function cmd_Camera_SetGain(g:string):string;
    function cmd_Camera_SetOffset(o:string):string;
    function cmd_Capture_SetExposure(exp:string):string;
    function cmd_Capture_SetBinning(bin:string):string;
    function cmd_Capture_SetObjectName(obj:string):string;
    function cmd_Capture_SetCount(num:string):string;
    function cmd_Capture_SetFrameType(typ:string):string;
    function cmd_Capture_SetDither(num:string):string;
    function cmd_Capture_Start:string;
    function cmd_Capture_Stop:string;
    function cmd_AstrometrySolve:string;
    function cmd_AstrometryGoto(ra,de: string):string;
    function cmd_AstrometryGotoAsync(ra,de: string):string;
    procedure AstrometryGotoAsync(data: PtrInt);
    function cmd_AstrometrySync:string;
    function cmd_AstrometrySlewImageCenter:string;
    function cmd_AstrometryPlotDSO:string;
    function cmd_AstrometryPlotHyperleda:string;
    function cmd_PlanetariumConnect:string;
    function cmd_PlanetariumShowImage(fov:string=''):string;
    function cmd_PlanetariumShutdown:string;
    function cmd_ProgramShutdown:string;
    function cmd_SequenceStart(seq:string):string;
    function cmd_SequenceStop:string;
    function cmd_SaveFitsFile(fn:string):string;
    function cmd_OpenFitsFile(fn:string):string;
    function cmd_AutoFocus:string;
    function cmd_AutomaticAutoFocus:string;
    function cmd_setFocusXY(x,y: string):string;
    function cmd_setFocusXYhfd(x,y: string):string;
    function cmd_coverstatus: string;
    function cmd_coveropen: string;
    function cmd_coverclose: string;
    function cmd_calibratorstatus: string;
    function cmd_getcalibratorbrightness: integer;
    function cmd_calibratorlighton(value:string): string;
    function cmd_calibratorlightoff: string;
    function cmd_customheader_add(key,value:string): string;
    function cmd_customheader_del(key:string): string;
    function cmd_customheader_clear: string;
    function cmd_customheader(key:string): string;
    function cmd_getswitch(nickname,swname: string): string;
    function cmd_setswitch(nickname,swname, value: string): string;
    function cmd_camerasetframe(fx,fy,fw,fh: string): string;
    function cmd_cameraresetframe: string;
    function cmd_cameragetframe(out fx,fy,fw,fh: integer): string;
    function cmd_Internalguider_SetGuideExposure(exp:string):string;
    function cmd_Internalguider_SetExpDelay(delay:string):string;
    function cmd_Internalguider_SetAgressivityRA(gain,hyst:string):string;
    function cmd_Internalguider_SetAgressivityDEC(gain,hyst:string):string;
    function cmd_Internalguider_SetSpectrofunction(onoff:string):string;
    function cmd_Internalguider_SetSpectroStrategy(value:string):string;
    function cmd_Internalguider_SetSpectroAstrometryExposure(exp:string):string;
    function cmd_Internalguider_SetSpectroTargetRaDec(ra,de:string):string;
    function cmd_Internalguider_ClearSpectroTargetRaDec: string;
    function cmd_Internalguider_SetSpectroSlitname(slit:string):string;
    function cmd_Internalguider_SetSpectroGuidestaroffset(x,y:string):string;
    function cmd_Internalguider_SetSpectroGuidestarRaDec(ra,de:string):string;
    function cmd_Internalguider_ClearSpectroGuidestarRaDec: string;
    function cmd_Internalguider_SetSpectroMultistaroffset(x,y:string):string;
    function cmd_Slewing_SetAvoidBrightStar(onoff:string):string;
    function cmd_Slewing_SetBrightStarMagnitude(magn:string):string;
    function cmd_Slewing_SetBrightStarOffset(offset:string):string;
    function cmd_Spectro_Rotate_Parallactic: string;
    function cmd_Internalguider_SetSpectroRotateParallactic(onoff:string):string;
    function cmd_runscript(sname,path,args: string):string;
    function cmd_runscriptasync(sname,path,args: string):string;
    function cmd_scriptrunning(num: string): boolean;
    function cmd_scriptstop(num: string): string;
    function cmd_wait(num: string): string;
    function cmd_waittill(hour: string): string;
    function  RunScriptAsync(sname,path,args: string; notify:boolean=True):integer;
    function  RunScript(sname,path,args: string; notify:boolean=True):boolean;
    function RunPythonAsync(pycmd, pyscript, pypath, args: string; notify: boolean; out num:integer; debug:boolean=false): boolean;
    function RunPython(pycmd, pyscript, pypath, args: string; notify: boolean; out num:integer; debug:boolean=false): boolean;
    procedure StopPython(n: integer = -1);
    function ScriptRunning(n: integer = -1): boolean;
    procedure ShowPythonOutput(num:integer; output: TStringList; exitcode: integer; notify:boolean);
    procedure StopScript;
    property AstrometryGotoRunning: boolean read FAstrometryGotoRunning;
    property AstrometryGotoResult: boolean read FAstrometryGotoResult;
    property onMsg: TNotifyMsg read FonMsg write FonMsg;
    property onStartSequence: TNotifyStr read FonStartSequence write FonStartSequence;
    property onStopSequence: TNotifyEvent read FonStopSequence write FonStopSequence;
    property onScriptExecute: TNotifyEvent read FonScriptExecute write FonScriptExecute;
    property onScriptAfterExecute: TNotifyEvent read FonScriptAfterExecute write FonScriptAfterExecute;
    property onSaveFitsFile: TNotifyStr read FonSaveFitsFile  write FonSaveFitsFile;
    property onOpenFitsFile: TNotifyStr read FonOpenFitsFile  write FonOpenFitsFile;
    property onSlewImageCenter: TNotifyEvent read FonSlewImageCenter write FonSlewImageCenter;
    property onPlotDSO: TNotifyEvent read FonPlotDSO write FonPlotDSO;
    property onPlotHyperleda: TNotifyEvent read FonPlotHyperleda write FonPlotHyperleda;
    property onAutofocus: TNotifyBool read FonAutofocus write FonAutofocus;
    property onAutomaticAutofocus: TNotifyBool read FonAutomaticAutofocus write FonAutomaticAutofocus;
    property onConnectDevice: TNotifyNum read FonConnectDevice write FonConnectDevice;
    property onDisconnectDevice: TNotifyNum read FonDisconnectDevice write FonDisconnectDevice;
    property fits: TFits read Ffits write Ffits;
    property DevicesConnection: Tf_devicesconnection read Fdevicesconnection write Fdevicesconnection;
    property Ccdtemp: Tf_ccdtemp read Fccdtemp write Fccdtemp;
    property Preview: Tf_preview read Fpreview write Fpreview;
    property Capture: Tf_capture read Fcapture write Fcapture;
    property Starprofile: Tf_starprofile read Fstarprofile write Fstarprofile;
    property Fomount: Tf_mount read f_mount write f_mount;
    property Mount: T_mount read Fmount write Fmount;
    property Cover: Tf_cover read f_cover write f_cover;
    property Camera: T_camera read Fcamera write Fcamera;
    property GuiderCamera: T_camera read Fguidercamera write Fguidercamera;
    property FinderCamera: T_camera read Ffindercamera write Ffindercamera;
    property Focuser: T_focuser read FFocuser write FFocuser;
    property Filter: T_wheel read Ffilter write Ffilter;
    property Dome: T_dome read Fdome write Fdome;
    property Rotator: T_rotator read Frotator write Frotator;
    property Safety: T_safety read Fsafety write Fsafety;
    property Weather: T_weather read Fweather write Fweather;
    property CoverCalibrator: T_cover read Fcover write Fcover;
    property Autoguider: T_autoguider read Fautoguider write Fautoguider;
    property Astrometry: TAstrometry read Fastrometry write Fastrometry;
    property Planetarium: TPlanetarium read Fplanetarium write Fplanetarium;
    property InternalGuider: Tf_internalguider read Finternalguider write Finternalguider;
    property Finder: Tf_finder read FFinder write FFinder;
    property Switch: TSwitches read FSwitch write FSwitch;
  end;

var
  f_scriptengine, seq_scriptengine: Tf_scriptengine;

implementation

{$R *.lfm}

{ Tf_scriptengine }

procedure Tf_scriptengine.FormCreate(Sender: TObject);
var i: integer;
begin
  for i:=1 to MaxPythonScr do PythonOutput[i]:=TStringList.Create;
  Waitrunning:=false;
  cancelWait:=false;
  radec:=Tradec.Create;
  FAstrometryGotoRunning:=false;
  FAstrometryGotoResult:=false;
  ScaleDPI(Self);
  SetLang;
  SetHelp(self,hlpToolboxScript);
end;

procedure Tf_scriptengine.SetLang;
begin
  Caption:=rsRunningScrip;
  btnStop.Caption:=rsStopSelected;
  ButtonHelp.Caption:=rsHelp;
end;

procedure Tf_scriptengine.DelayedAsyncTimerTimer(Sender: TObject);
begin
  DelayedAsyncTimer.Enabled:=false;
  Application.QueueAsyncCall(FAsyncMethod,FAsyncData);
end;

procedure Tf_scriptengine.btnStopClick(Sender: TObject);
var i : integer;
begin
  i:=StrToIntDef(ScriptGrid.Cells[0,ScriptGrid.Selection.Top],-1);
  if i>0 then begin
    StopPython(i);
  end;

end;

procedure Tf_scriptengine.ButtonHelpClick(Sender: TObject);
begin
  ShowHelp;
end;

procedure Tf_scriptengine.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  ListScriptTimer.Enabled:=false;
  CloseAction:=caHide;
end;

procedure Tf_scriptengine.FormDestroy(Sender: TObject);
var i: integer;
begin
  for i:=1 to MaxPythonScr do PythonOutput[i].Free;
  radec.Free;
end;

procedure Tf_scriptengine.FormShow(Sender: TObject);
begin
  ListRunning;
  ListScriptTimer.Enabled:=True;
end;

procedure Tf_scriptengine.ListScriptTimerTimer(Sender: TObject);
begin
  ListRunning;
end;


procedure Tf_scriptengine.msg(str:string);
begin
  if Assigned(FonMsg) then FonMsg(str);
end;

function Tf_scriptengine.RunScriptAsync(sname,path,args: string; notify:boolean=True):integer;
var fn: string;
    n: integer;
    ok: boolean;
begin
 try
  LockSwitch;
  result:=-1;
  n:=1;
  msg(Format(rsRunScript2, [sname+blank+args]));
  fn:=slash(path)+sname+'.script';
  if not FileExists(fn) then begin
    msg(Format(rsFileNotFound,[fn]));
    exit;
  end;
  ScriptCancel:=false;
  ok:=RunPythonAsync(PythonCmd, fn, slash(ScriptsDir),args,notify,n);
  if ok then result:=n;
 except
   on E: Exception do begin
    msg(Format(rsScriptError, [E.Message]));
    UnLockSwitch;
   end;
 end;
end;


function Tf_scriptengine.RunScript(sname,path,args: string; notify:boolean=True):boolean;
var fn: string;
    n: integer;
begin
 try
  LockSwitch;
  result:=false;
  n:=1;
  msg(Format(rsRunScript2, [sname+blank+args]));
  fn:=slash(path)+sname+'.script';
  ScriptCancel:=false;
  result:=RunPython(PythonCmd, fn, slash(ScriptsDir),args,notify,n);
  result:=result and (not ScriptCancel);
 except
   on E: Exception do begin
    msg(Format(rsScriptError, [E.Message]));
    UnLockSwitch;
   end;
 end;
end;

procedure Tf_scriptengine.ListRunning;
var i,n: integer;
begin
  ScriptGrid.Clean;
  ScriptGrid.Cells[0,0]:='n';
  ScriptGrid.Cells[1,0]:=rsScript;
  n:=0;
  for i:=1 to MaxPythonScr do begin
    if ScriptRunning(i) then begin
      inc(n);
      ScriptGrid.Cells[0,n]:=IntToStr(i);
      try
      ScriptGrid.Cells[1,n]:=PythonScr[i].pyscript;
      except
      end;
    end;
  end;
end;

Procedure Tf_scriptengine.StopScript;
begin
  if ScriptRunning then begin
     msg(rsScriptTermin);
     ScriptCancel:=true;
     StopPython;
  end;
end;

function Tf_scriptengine.cmd_DevicesConnection(onoff:string; dev:string=''):string;
var connect: boolean;
    i: integer;
begin
  try
  result:=msgFailed;
  connect:=(onoff='ON');
  if dev='' then begin
    if connect and (Fdevicesconnection.BtnConnect.Caption=rsConnect) then begin
     Fdevicesconnection.Connect;
     wait(1);
    end;
    if (not connect) and (Fdevicesconnection.BtnConnect.Caption=rsDisconnect) then begin
     Fdevicesconnection.Disconnect(false);
     wait(1);
    end;
  end
  else begin
    dev:=uppercase(dev);
    if dev='CAMERA' then i := 1
    else if dev='FILTERWHEEL' then i := 2
    else if dev='FOCUSER' then i := 3
    else if dev='ROTATOR' then i := 4
    else if dev='MOUNT' then i := 5
    else if dev='DOME' then i:= 6
    else if dev='WATCHDOG' then i := 7
    else if dev='WEATHERSTATION' then i:= 8
    else if dev='SAFETYMONITOR' then i := 9
    else if dev='SWITCH' then i:= 10
    else if dev='COVERCALIBRATOR' then i := 11
    else if dev='GUIDECAMERA' then i := 12
    else if dev='FINDERCAMERA' then i:= 13;
    if connect and assigned(FonConnectDevice) then
      FonConnectDevice(i);
    if (not connect) and assigned(FonDisconnectDevice) then
      FonDisconnectDevice(i);
    wait(1);
  end;
  result:=msgOK;
  except
    result:=msgFailed;
  end;
end;

function Tf_scriptengine.cmd_MountPark(onoff:string):string;
var park: boolean;
begin
try
result:=msgFailed;
park:=(onoff='ON');
Fmount.park:=park;
wait(2);
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_MountTrack:string;
begin
try
result:=msgFailed;
Fmount.Track;
wait(2);
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_MountSetTrackingRate(rate:string):string;
var r: TTrackRate;
begin
try
result:=msgFailed;
rate:=UpperCase(trim(rate));
if rate='SIDEREAL' then r:=trSidereal
else if rate='LUNAR' then r:=trLunar
else if rate='SOLAR' then r:=trSolar
else exit;
Fmount.TrackRate:=r;
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_MountGetTrackingRate:string;
var r: TTrackRate;
begin
try
r:=Fmount.TrackRate;
case r of
  trSidereal: result:='SIDEREAL';
  trLunar: result:='LUNAR';
  trSolar: result:='SOLAR';
  trCustom: result:='CUSTOM';
  else result:=msgFailed;
end;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_MountSlew(RA,DE:string):string;
var r,d: double;
begin
try
result:=msgFailed;
r:=StrToFloatDef(RA,9999);
d:=StrToFloatDef(DE,9999);
if (abs(r)<=24)and(abs(d)<=90) then begin
 if Fmount.Slew(r,d) then begin
   wait(2);
   result:=msgOK;
 end;
end
else result:=Format(rsOutOfRange, [msgFailed]);
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_MountSlewAsync(RA,DE:string):string;
var r,d: double;
begin
try
result:=msgFailed;
r:=StrToFloatDef(RA,9999);
d:=StrToFloatDef(DE,9999);
if (abs(r)<=24)and(abs(d)<=90) then begin
 if Fmount.SlewAsync(r,d) then begin
   wait(1);
   result:=msgOK;
 end;
end
else result:=Format(rsOutOfRange, [msgFailed]);
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_MountSync(RA,DE:string):string;
var r,d: double;
begin
try
result:=msgFailed;
r:=StrToFloatDef(RA,9999);
d:=StrToFloatDef(DE,9999);
if (abs(r)<=360)and(abs(d)<=90) then begin
 if Fmount.Sync(r,d) then begin
   wait(2);
   result:=msgOK;
 end;
end
else result:=Format(rsOutOfRange, [msgFailed]);
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_MountAbortMotion:string;
begin
try
Fmount.AbortMotion;
wait(2);
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_EqmodClearPoints:string;
begin
try
  result:=msgFailed;
  if mount.IsEqmod then begin
     if mount.ClearAlignment then
       result:=msgOK;
  end
  else result:=Format(rsNotAnEqmodMo, [msgFailed]);
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_EqmodClearSyncDelta:string;
begin
try
  result:=msgFailed;
  if mount.IsEqmod then begin
     if mount.ClearDelta then
       result:=msgOK;
  end
  else result:=Format(rsNotAnEqmodMo, [msgFailed]);
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_EqmodStdSync:string;
begin
try
  result:=msgFailed;
  if mount.IsEqmod then begin
     mount.SyncMode:=alSTDSYNC;
     result:=msgOK;
  end
  else result:=Format(rsNotAnEqmodMo, [msgFailed]);
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_EqmodAppendSync:string;
begin
try
  result:=msgFailed;
  if mount.IsEqmod then begin
     mount.SyncMode:=alADDPOINT;
     result:=msgOK;
  end
  else result:=Format(rsNotAnEqmodMo, [msgFailed]);
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_DomePark(onoff:string):string;
var park: boolean;
begin
try
result:=msgFailed;
if Fdome.Status=devConnected then begin
  park:=(onoff='ON');
  Fdome.park:=park;
  wait(2);
  result:=msgOK;
end;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_DomeShutter(onoff:string):string;
var shutter: boolean;
begin
try
result:=msgFailed;
if Fdome.Status=devConnected then begin
  shutter:=(onoff='ON');
  Fdome.Shutter:=shutter;
  wait(2);
  result:=msgOK;
end;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_DomeSlave(onoff:string):string;
var slave: boolean;
begin
try
result:=msgFailed;
if Fdome.Status=devConnected then begin
  slave:=(onoff='ON');
  Fdome.Slave:=slave;
  wait(2);
  result:=msgOK;
end;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_AutoguiderConnect:string;
begin
try
 result:=msgFailed;
 if (Autoguider=nil)or(Autoguider.AutoguiderType<>agPHD) then exit;
 autoguider.Connect(config.GetValue('/Autoguider/PHDhostname','localhost'),
                    config.GetValue('/Autoguider/PHDport','4400'),
                    config.GetValue('/Autoguider/PHDpath',''),
                    config.GetValue('/Autoguider/PHDstart',false));
 result:=msgOK;
 wait(2);
except
   result:=msgFailed;
 end;
end;

function Tf_scriptengine.cmd_AutoguiderCalibrate:string;
begin
try
 result:=msgFailed;
 if Autoguider=nil then exit;
 Autoguider.Calibrate;
 if Autoguider.WaitBusy(CalibrationDelay+SettleMaxTime) then result:=msgOK;
 wait(2);
except
   result:=msgFailed;
 end;
end;

function Tf_scriptengine.cmd_AutoguiderStartGuiding:string;
begin
 try
 result:=msgFailed;
 if Autoguider=nil then exit;
 Autoguider.Guide(true);
 if Autoguider.WaitGuiding(CalibrationDelay+SettleMaxTime) then result:=msgOK;
 wait(2);
except
   result:=msgFailed;
 end;
end;

function Tf_scriptengine.cmd_AutoguiderStopGuiding:string;
begin
 try
 result:=msgFailed;
 if Autoguider=nil then exit;
 Autoguider.Guide(false);
 if Autoguider.WaitBusy(SettleMaxTime) then result:=msgOK;
 wait(2);
 except
   result:=msgFailed;
 end;
end;

function Tf_scriptengine.cmd_AutoguiderPause:string;
begin
 try
 result:=msgFailed;
 if Autoguider=nil then exit;
 Autoguider.Pause(true);
 wait(2);
 result:=msgOK;
 except
   result:=msgFailed;
 end;
end;

function Tf_scriptengine.cmd_AutoguiderUnPause:string;
begin
 try
 result:=msgFailed;
 if Autoguider=nil then exit;
 Autoguider.Pause(false);
 wait(2);
 result:=msgOK;
 except
   result:=msgFailed;
 end;
end;

function Tf_scriptengine.cmd_AutoguiderDither:string;
begin
 try
 result:=msgFailed;
 if Autoguider=nil then exit;
 Autoguider.Dither(DitherPixel, DitherRAonly, DitherWaitTime);
 if Autoguider.WaitDithering(SettleMaxTime) then result:=msgOK;
 wait(2);
 except
   result:=msgFailed;
 end;
end;

function Tf_scriptengine.cmd_AutoguiderSetSettleTolerance(spx,smint,smaxt:string):string;
var px: double;
    n,mint,maxt: integer;
begin
  try
  result:=msgFailed;
  val(spx,px,n);
  if n<>0 then exit;
  val(smint,mint,n);
  if n<>0 then exit;
  val(smaxt,maxt,n);
  if n<>0 then exit;
  autoguider.SettleTolerance(px,mint,maxt);
  result:=msgOK;
  except
    result:=msgFailed;
  end;
end;

function Tf_scriptengine.cmd_AutoguiderGetLockPosition(out sx,sy:string):string;
var x,y: double;
begin
 try
 result:=msgFailed;
 if Autoguider=nil then exit;
 if Autoguider.GetLockPosition(x,y) then begin
    sx:=FormatFloat(f2,x);
    sy:=FormatFloat(f2,y);
    result:=msgOK;
 end;
 except
   result:=msgFailed;
 end;
end;

function Tf_scriptengine.cmd_AutoguiderSetLockPosition(sx,sy:string):string;
var n:integer;
    x,y: double;
begin
 try
 result:=msgFailed;
 if Autoguider=nil then exit;
 val(sx,x,n);
 if n<>0 then exit;
 val(sy,y,n);
 if n<>0 then exit;
 Autoguider.SetLockPosition(x,y);
 result:=msgOK;
 except
   result:=msgFailed;
 end;
end;

function Tf_scriptengine.cmd_AutoguiderStoreLockPosition(sx,sy:string):string;
var n:integer;
    x,y: double;
begin
 try
 result:=msgFailed;
 if Autoguider=nil then exit;
 if (sx='')and(sy='') then begin
   config.SetValue('/Autoguider/Lock/GuideSetLock',False);
   FInternalGuider.GuideLock:=false;
   PHD2GuideSetLock:=False;
   result:=msgOK;
 end
 else begin
   val(sx,x,n);
   if n<>0 then exit;
   val(sy,y,n);
   if n<>0 then exit;
   config.SetValue('/Autoguider/Lock/GuideSetLock',True);
   config.SetValue('/Autoguider/Lock/GuideLockX',x);
   config.SetValue('/Autoguider/Lock/GuideLockY',y);
   FInternalGuider.GuideLock:=True;
   FInternalGuider.RefX:=x;
   FInternalGuider.RefY:=y;
   PHD2GuideSetLock:=True;
   PHD2GuideLockX:=x;
   PHD2GuideLockY:=y;
   result:=msgOK;
 end;
 FInternalGuider.ChangeSpectroStrategy;
 except
   result:=msgFailed;
 end;
end;

function Tf_scriptengine.cmd_AutoguiderShutdown:string;
begin
 result:=msgOK;
 if Autoguider=nil then exit;
 Autoguider.Shutdown;
end;

function Tf_scriptengine.cmd_SetFinderTargetXY(sx,sy: string):string;
var x,y: double;
    n:integer;
begin
  result:=msgFailed;
  try
  val(sx,x,n);
  if n<>0 then exit;
  val(sy,y,n);
  if n<>0 then exit;
  finder.OffsetX.Value:=x;
  finder.OffsetY.Value:=y;
  result:=msgOK;
  except
    result:=msgFailed;
  end;
end;

function Tf_scriptengine.cmd_FinderStartLoop(exp:string):string;
var n:integer;
    e: double;
begin
 result:=msgFailed;
 try
 val(exp,e,n);
 if n=0 then
   finder.PreviewExp.Value:=e;
 finder.StartLoop;
 result:=msgOK;
 except
   result:=msgFailed;
 end;
end;

function Tf_scriptengine.cmd_FinderStopLoop:string;
begin
  result:=msgFailed;
  try
  finder.StopLoop;
  result:=msgOK;
  except
    result:=msgFailed;
  end;
end;

function Tf_scriptengine.cmd_FinderSaveImages(onoff:string):string;
begin
  result:=msgFailed;
  try
  finder.cbSaveImages.Checked:=(onoff='ON');
  result:=msgOK;
  except
    result:=msgFailed;
  end;
end;

function Tf_scriptengine.cmd_FinderSnapshot(exp,basefn,count:string):string;
var n,c,i,j:integer;
    e: double;
    dir,fn,seqstr: string;
begin
 result:=msgFailed;
 try
 val(exp,e,n);
 if n=0 then
   val(count,c,n);
 if n=0 then begin;
   if (FinderCapturePath<>'')and(FinderCapturePath<>BaseCapturePath) then
     dir:=FinderCapturePath
   else if CurrentSequenceDirectory<>'' then
     dir:=CurrentSequenceDirectory
   else
     dir:=BaseCapturePath;
   ForceDirectories(dir);
   basefn:=ExtractFileNameOnly(basefn);
   basefn:=StringReplace(basefn,'%obj%',CurrentTargetName,[rfReplaceAll]);
   basefn:=slash(dir)+basefn;
   i:=1;
   for j:=0 to c-1 do begin
     seqstr:=inttostr(i);
     while FileExists(basefn+FilenameSep+seqstr+FitsFileExt) do begin
       inc(i);
       seqstr:=inttostr(i);
     end;
     fn:=basefn+FilenameSep+seqstr+FitsFileExt;
     if not finder.Snapshot(e,fn) then exit;
     msg(rsFinder+': '+Format(rsSavedFile, [fn]));
     inc(i);
   end;
   result:=msgOK;
 end;
 except
   result:=msgFailed;
 end;
end;

function Tf_scriptengine.cmd_SetFinderCapturePath(value:string):string;
begin
result:=msgFailed;
try
  FinderCapturePath:=value;
  FFinder.DirectoryEdit1.Directory:=value;
  result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_InternalGuiderSnapshot(exp,basefn,count:string):string;
var n,c,i,j:integer;
    e: double;
    dir,fn,seqstr: string;
begin
 result:=msgFailed;
 try
 val(exp,e,n);
 if n=0 then
   val(count,c,n);
 if n=0 then begin;
   if CurrentSequenceDirectory<>'' then
     dir:=CurrentSequenceDirectory
   else
     dir:=BaseCapturePath;
   ForceDirectories(dir);
   basefn:=ExtractFileNameOnly(basefn);
   basefn:=StringReplace(basefn,'%obj%',CurrentTargetName,[rfReplaceAll]);
   basefn:=slash(dir)+basefn;
   i:=1;
   for j:=0 to c-1 do begin
     seqstr:=inttostr(i);
     while FileExists(basefn+FilenameSep+seqstr+FitsFileExt) do begin
       inc(i);
       seqstr:=inttostr(i);
     end;
     fn:=basefn+FilenameSep+seqstr+FitsFileExt;
     if not FInternalGuider.Snapshot(e,fn) then exit;
     msg(rsGuider+': '+Format(rsSavedFile, [fn]));
     inc(i);
   end;
   result:=msgOK;
 end;
 except
   result:=msgFailed;
 end;
end;

function Tf_scriptengine.cmd_InternalGuiderSaveFitsFile(basefn:string):string;
var i: integer;
    dir,fn,seqstr: string;
begin
 result:=msgFailed;
 try
   if CurrentSequenceDirectory<>'' then
     dir:=CurrentSequenceDirectory
   else
     dir:=BaseCapturePath;
   ForceDirectories(dir);
   basefn:=ExtractFileNameOnly(basefn);
   basefn:=StringReplace(basefn,'%obj%',CurrentTargetName,[rfReplaceAll]);
   basefn:=slash(dir)+basefn;
   i:=1;
   seqstr:=inttostr(i);
   while FileExists(basefn+FilenameSep+seqstr+FitsFileExt) do begin
     inc(i);
     seqstr:=inttostr(i);
   end;
   fn:=basefn+FilenameSep+seqstr+FitsFileExt;
   if not FInternalGuider.SaveFits(fn) then exit;
   msg(rsGuider+': '+Format(rsSavedFile, [fn]));
   result:=msgOK;
 except
   result:=msgFailed;
 end;
end;

function Tf_scriptengine.cmd_Wheel_GetFilter:string;
var i:integer;
begin
try
i:=Ffilter.Filter;
result:=IntToStr(i);
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Wheel_SetFilter(num:string):string;
var i,n:integer;
begin
try
result:=msgFailed;
val(num,i,n);
if n<>0 then exit;
Ffilter.Filter:=i;
if Ffilter.Filter=i then result:=msgOK;
wait(2);
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Wheel_GetFiltersName(var fl:TStringList):string;
begin
try
result:=msgFailed;
fl.Clear;
if Ffilter.Status=devConnected then
  fl.Assign(Ffilter.FilterNames)
else begin
  fl.Assign(FilterList);
end;
fl.Delete(0); // remove no_change
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Wheel_SetFiltersName(fl:TStringList):string;
begin
try
result:=msgFailed;
Ffilter.FilterNames.Assign(fl);
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_SetFilterOffset(f,o: string):string;
var i,n: integer;
begin
try
result:=msgFailed;
i:=FilterList.IndexOf(f);
if i>=0 then begin
  n:=StrToInt(o);
  FilterOffset[i]:=n;
  config.SetValue('/Filters/Offset'+IntToStr(i),n);
  result:=msgOK;
end;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Autofocus_SetExposure(exp:string): string;
begin
try
result:=msgFailed;
AutofocusExposure:=StrToFloat(exp);
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Focuser_SetPosition(p:string):string;
begin
try
result:=msgFailed;
FFocuser.Position:=StrToInt(p);
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Rotator_Sync(p:string):string;
begin
try
result:=msgFailed;
Frotator.Sync(StrToFloat(p));
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Rotator_Goto(p:string):string;
begin
try
result:=msgFailed;
Frotator.Angle:=StrToFloat(p);
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Ccd_SetTemperature(t:string):string;
var n:integer;
    tt:double;
begin
try
result:=msgFailed;
val(t,tt,n);
if n<>0 then exit;
Camera.Temperature:=TempCelsius(TemperatureScale,tt);
result:=msgOK;
Ccdtemp.Setpoint.Value:=tt;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Preview_SetExposure(exp:string):string;
begin
try
result:=msgFailed;
Preview.ExpTime.Text:=exp;
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Preview_SetBinning(bin:string):string;
begin
try
result:=msgFailed;
Preview.Binning.Text:=bin;
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Preview_Single:string;
begin
try
result:=msgFailed;
if Preview.Running or Preview.Loop then exit;
Preview.Running:=true;
if Assigned(Preview.onStartExposure) then
  Preview.onStartExposure(Self)
 else
  exit;
if Preview.Running then begin
  if Assigned(FonMsg) then FonMsg(rsStartSingleP);
  while Preview.Running do begin
    sleep(10);
    if GetCurrentThreadId=MainThreadID then Application.ProcessMessages;
  end;
  wait(1);
  result:=msgOK;
end;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Preview_Loop:string;
begin
try
result:=msgFailed;
if Preview.Running then exit;
Preview.Loop:=True;
Preview.Running:=true;
if Assigned(Preview.onStartExposure) then
  Preview.onStartExposure(Self)
 else
  exit;
if Preview.Running then begin
 Preview.BtnLoop.Font.Color:=clGreen;
 Preview.BtnLoop.Caption:=rsStopLoop;
 if Assigned(FonMsg) then FonMsg(rsStartPreview);
end;
wait(1);
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Preview_WaitLoop:string;
begin
try
result:=msgFailed;
while Preview.Running and Preview.Loop do begin
  Sleep(100);
  if GetCurrentThreadId=MainThreadID then Application.ProcessMessages;
end;
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Preview_Stop:string;
begin
try
result:=msgFailed;
if not Preview.Running then exit;
Preview.Stop;
if Assigned(Preview.onAbortExposure) then
  Preview.onAbortExposure(Self);
wait(1);
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Camera_SetGain(g:string):string;
var i,n: integer;
begin
try
result:=msgFailed;
val(g,i,n);
if n<>0 then exit;
DefaultGain:=i;
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Camera_SetOffset(o:string):string;
var i,n: integer;
begin
try
result:=msgFailed;
val(o,i,n);
if n<>0 then exit;
DefaultOffset:=i;
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Capture_SetExposure(exp:string):string;
begin
try
result:=msgFailed;
Capture.ExposureTime:=StrToFloatDef(exp,Capture.ExposureTime);
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Capture_SetBinning(bin:string):string;
begin
try
result:=msgFailed;
Capture.Binning.Text:=bin;
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Capture_SetObjectName(obj:string):string;
begin
try
result:=msgFailed;
Capture.Fname.Text:=obj;
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Capture_SetCount(num:string):string;
begin
try
result:=msgFailed;
Capture.SeqNum.Value:=StrToInt(num);
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Capture_SetFrameType(typ:string):string;
begin
try
result:=msgFailed;
Capture.FrameType:=Str2Frametype(typ);
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Capture_SetDither(num:string):string;
var i,n: integer;
begin
try
result:=msgFailed;
val(num,i,n);
if n<>0 then exit;
Capture.CheckBoxDither.Checked:=(i>0);
if i>0 then Capture.DitherCount.Value:=i else Capture.DitherCount.value:=1;
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Capture_Start:string;
begin
try
result:=msgFailed;
if Capture.Running then exit;
Capture.BtnStart.Click;
wait(1);
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Capture_Stop:string;
begin
try
result:=msgFailed;
if not Capture.Running then exit;
Capture.BtnStart.Click;
wait(1);
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_AstrometrySolve:string;
begin
try
result:=msgFailed;
if Astrometry.Busy then exit;
Astrometry.SolveCurrentImage(true);
if Astrometry.LastResult then begin
 wait(1);
 result:=msgOK;
end;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_AstrometryGoto(ra,de: string):string;
var r,d,err: double;
begin
try
try
FAstrometryGotoRunning:=true;
FAstrometryGotoResult:=false;
result:=msgFailed;
if Astrometry.Busy then exit;
r:=StrToFloatDef(ra,9999);
d:=StrToFloatDef(de,9999);
if (abs(r)<=24)and(abs(d)<=90) then begin
  J2000ToMount(mount.EquinoxJD,r,d);
  if astrometry.PrecisionSlew(r,d,err) then begin
    FAstrometryGotoResult:=true;
    result:=msgOK;
  end;
end
finally
  FAstrometryGotoRunning:=false;
end;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_AstrometryGotoAsync(ra,de: string):string;
var r,d: double;
begin
try
result:=msgFailed;
FAstrometryGotoRunning:=false;
FAstrometryGotoResult:=false;
if Astrometry.Busy then exit;
r:=StrToFloatDef(ra,9999);
d:=StrToFloatDef(de,9999);
if (abs(r)<=24)and(abs(d)<=90) then begin
  J2000ToMount(mount.EquinoxJD,r,d);
  radec.ra:=r;
  radec.dec:=d;
  FAstrometryGotoRunning:=true;
  FAsyncMethod:=@AstrometryGotoAsync;
  FAsyncData:=PtrInt(radec);
  DelayedAsyncTimer.Enabled:=true;
  result:=msgOK;
end
except
  FAstrometryGotoRunning:=false;
  result:=msgFailed;
end;
end;

procedure Tf_scriptengine.AstrometryGotoAsync(data: PtrInt);
var ra,de,err: double;
begin
  try
  FAstrometryGotoRunning:=true;
  FAstrometryGotoResult:=false;
  ra:=Tradec(data).ra;
  de:=Tradec(data).dec;
  FAstrometryGotoResult:=astrometry.PrecisionSlew(ra,de,err);
  finally
  FAstrometryGotoRunning:=false;
  end;
end;

function Tf_scriptengine.cmd_AstrometrySync:string;
begin
try
result:=msgFailed;
if Astrometry.Busy then exit;
Astrometry.SyncCurrentImage(true);
if Astrometry.LastResult then begin
 wait(1);
 result:=msgOK;
end;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_AstrometrySlewImageCenter:string;
begin
  if Assigned(FonSlewImageCenter) then FonSlewImageCenter(self);
  result:=msgOK;
end;

function Tf_scriptengine.cmd_AstrometryPlotDSO:string;
begin
  if Assigned(FonPlotDSO) then FonPlotDSO(self);
  result:=msgOK;
end;

function Tf_scriptengine.cmd_AstrometryPlotHyperleda:string;
begin
  if Assigned(FonPlotHyperleda) then FonPlotHyperleda(self);
  result:=msgOK;
end;

function Tf_scriptengine.cmd_PlanetariumConnect:string;
var i: integer;
begin
try
result:=msgFailed;
i:=config.GetValue('/Planetarium/Software',ord(plaNONE));
case TPlanetariumType(i) of
  CDC:  planetarium.Connect(config.GetValue('/Planetarium/CdChostname','localhost'),
                   config.GetValue('/Planetarium/CdCport',''),
                   config.GetValue('/Planetarium/CdCpath',''),
                   config.GetValue('/Planetarium/CdCparam',''),
                   config.GetValue('/Planetarium/CdCstart',false));
  SAMP: planetarium.Connect('','',config.GetValue('/Planetarium/SAMPpath',''),
                   config.GetValue('/Planetarium/SAMPparam',''),
                   config.GetValue('/Planetarium/SAMPstart',false));
  HNSKY: planetarium.Connect('','',config.GetValue('/Planetarium/HNSKYpath',''),
                   config.GetValue('/Planetarium/HNSKYparam',''),
                   config.GetValue('/Planetarium/HNSKYstart',false));
  plaNONE: exit;
end;
wait(1);
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_PlanetariumShowImage(fov:string=''):string;
var fovdeg: double;
begin
try
result:=msgFailed;
Astrometry.SolveCurrentImage(true);
if astrometry.LastResult and planetarium.Connected then begin
  fovdeg:=StrToFloatDef(trim(fov),0);
  if planetarium.ShowImage(slash(TmpDir)+'ccdcielsolved.fits',fovdeg) then
     result:=msgOK;
end;
wait(1);
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_PlanetariumShutdown:string;
begin
try
Planetarium.Shutdown;
result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_SequenceStart(seq:string):string;
begin
  result:=msgFailed;
  if Assigned(FonStartSequence) then begin
    FonStartSequence(seq);
    result:=msgOK;
  end;
end;

function Tf_scriptengine.cmd_SequenceStop:string;
begin
  result:=msgFailed;
  if Assigned(FonStopSequence) then begin
    FonStopSequence(self);
    result:=msgOK;
  end;
end;

function Tf_scriptengine.cmd_SaveFitsFile(fn:string):string;
begin
  if Assigned(FonSaveFitsFile) then FonSaveFitsFile(fn);
  result:=msgOK;
end;

function Tf_scriptengine.cmd_OpenFitsFile(fn:string):string;
begin
  if Assigned(FonOpenFitsFile) then FonOpenFitsFile(fn);
  result:=msgOK;
end;

function Tf_scriptengine.cmd_AutoFocus: string;
var ok:boolean;
begin
  result:=msgFailed;
  ok:=false;
  try
  if Assigned(FonAutofocus) then FonAutofocus(ok);
  if ok then result:=msgOK;
  finally
  end;
end;

function Tf_scriptengine.cmd_AutomaticAutoFocus: string;
var ok:boolean;
begin
  result:=msgFailed;
  ok:=false;
  try
  if Assigned(FonAutomaticAutofocus) then FonAutomaticAutofocus(ok);
  if ok then result:=msgOK;
  finally
  end;
end;

function Tf_scriptengine.cmd_setFocusXY(x,y: string):string;
var ix,iy,n:integer;
begin
  try
    result:=msgFailed;
    if not Assigned(Fstarprofile) then exit;
    if not Assigned(Ffits) then exit;
    val(x,ix,n);
    if n<>0 then exit;
    val(y,iy,n);
    if n<>0 then exit;
    iy:=Ffits.HeaderInfo.naxis2-iy;
    Fstarprofile.ShowProfile(Ffits,ix,iy,Starwindow,Ffits.HeaderInfo.focallen,Ffits.HeaderInfo.pixsz1);
    result:=msgOK;
  except
    result:=msgFailed;
  end;
end;

function Tf_scriptengine.cmd_setFocusXYhfd(x,y: string):string;
var ix,iy,n:integer;
begin
  try
    result:='-1.0';
    if not Assigned(Fstarprofile) then exit;
    if not Assigned(Ffits) then exit;
    val(x,ix,n);
    if n<>0 then exit;
    val(y,iy,n);
    if n<>0 then exit;
    iy:=Ffits.HeaderInfo.naxis2-iy;
    Fstarprofile.ShowProfile(Ffits,ix,iy,Starwindow,Ffits.HeaderInfo.focallen,Ffits.HeaderInfo.pixsz1);
    result:=FormatFloat(f1,Fstarprofile.HFD);
  except
    result:='-1.0';
  end;
end;

function Tf_scriptengine.cmd_ProgramShutdown:string;
begin
  ConfirmClose:=false;
  ShutdownTimer.Enabled:=true;
  result:=msgOK;
end;

procedure Tf_scriptengine.ShutdownTimerTimer(Sender: TObject);
begin
 ShutdownTimer.Enabled:=false;
 Application.MainForm.Close;
end;

function Tf_scriptengine.cmd_coverstatus: string;
begin
 result:=CoverLabel[ord(f_cover.Cover)];
end;

function Tf_scriptengine.cmd_coveropen: string;
var timeout: double;
begin
  result:=msgFailed;
  if f_cover.Connected then begin
    timeout:=now+60/secperday;
    f_cover.BtnOpenCoverClick(nil);
    repeat
      wait(1);
      if now>timeout then break;
    until (f_cover.Cover<>covMoving);
    if f_cover.Cover=covOpen then result:=msgOK;
  end;
end;

function Tf_scriptengine.cmd_coverclose: string;
var timeout: double;
begin
  result:=msgFailed;
  if f_cover.Connected then begin
    timeout:=now+60/secperday;
    f_cover.BtnCloseCoverClick(nil);
    repeat
      wait(1);
      if now>timeout then break;
    until (f_cover.Cover<>covMoving);
    if f_cover.Cover=covClosed then result:=msgOK;
  end;
end;

function Tf_scriptengine.cmd_calibratorstatus: string;
begin
  result:=CalibratorLabel[ord(f_cover.Calibrator)]
end;

function Tf_scriptengine.cmd_calibratorlighton(value:string): string;
var timeout: double;
    i,n: integer;
begin
  result:=msgFailed;
  if f_cover.Connected then begin
    timeout:=now+60/secperday;
    val(value,i,n);
    if n<>0 then exit;
    try
    f_cover.lock:=true;
    f_cover.Brightness.Value:=i;
    f_cover.Light.Checked:=true;
    finally
    f_cover.lock:=false;
    end;
    f_cover.LightClick(nil);
    repeat
      wait(1);
      if now>timeout then break;
    until (f_cover.Calibrator<>calNotReady);
    if f_cover.Calibrator=calReady then result:=msgOK;
  end;
end;

function Tf_scriptengine.cmd_calibratorlightoff: string;
var timeout: double;
begin
  result:=msgFailed;
  if f_cover.Connected then begin
    timeout:=now+60/secperday;
    try
    f_cover.lock:=true;
    f_cover.Light.Checked:=false;
    finally
    f_cover.lock:=false;
    end;
    f_cover.LightClick(nil);
    repeat
      wait(1);
      if now>timeout then break;
    until (f_cover.Calibrator<>calNotReady);
    if f_cover.Calibrator=calOff then result:=msgOK;
  end;
end;

function Tf_scriptengine.cmd_getcalibratorbrightness: integer;
begin
  result:=f_cover.Brightness.Value;
end;

function Tf_scriptengine.cmd_customheader_add(key,value:string): string;
begin
 result:=msgFailed;
 key:=uppercase(copy(trim(key),1,8));
 if (CustomHeaderNum<MaxCustomHeaders)and(ValidateCustomHeader(key)) then begin
   if (key<>'COMMENT')and(key<>'HISTORY')and(key<>'HIERARCH') then cmd_customheader_del(key); // no duplicate
   inc(CustomHeaderNum);
   CustomHeaders[CustomHeaderNum].key:=key;
   CustomHeaders[CustomHeaderNum].value:=copy(trim(value),1,68);
   result:=msgOK;
 end;
end;

function Tf_scriptengine.cmd_customheader_del(key:string): string;
var i,j: integer;
    found: boolean;
begin
  key:=uppercase(copy(trim(key),1,8));
  repeat
    found:=false;
    for i:=1 to CustomHeaderNum do begin
      if key=CustomHeaders[i].key then begin
        for j:=i+1 to CustomHeaderNum do begin
          CustomHeaders[j-1].key:=CustomHeaders[j].key;
          CustomHeaders[j-1].value:=CustomHeaders[j].value;
        end;
        dec(CustomHeaderNum);
        found:=true;
        break;
      end;
    end;
  until found=false;
  result:=msgOK; // OK also if not found
end;

function Tf_scriptengine.cmd_customheader_clear: string;
begin
  CustomHeaderNum:=0;
  result:=msgOK;
end;

function Tf_scriptengine.cmd_customheader(key:string): string;
var i: integer;
begin
  result:='';
  key:=uppercase(copy(trim(key),1,8));
  for i:=1 to CustomHeaderNum do begin
    if key=CustomHeaders[i].key then begin
      result:=CustomHeaders[i].value;
      break;
    end;
  end;
end;

function Tf_scriptengine.cmd_getswitch(nickname,swname: string): string;
var i,j: integer;
    sw: TSwitchList;
begin
 result:='';
 try
 for i:=0 to NumSwitches-1 do begin
   if Fswitch[i].Nickname=nickname then begin
     sw:=Fswitch[i].Switch;
     for j:=0 to Fswitch[i].NumSwitch-1 do begin
       if sw[j].Name=swname then begin
         if sw[j].MultiState then
           result:=FormatFloat(f9v,sw[j].Value)
         else
           result:=BoolToStr(sw[j].Checked,'1','0');
         break;
       end;
     end;
     break;
   end;
 end;
 except
   result:='';
 end;
end;

function Tf_scriptengine.cmd_setswitch(nickname,swname, value: string): string;
var i,j,k: integer;
    sw: TSwitchList;
begin
try
 result:=msgFailed;
 for i:=0 to NumSwitches-1 do begin
   if Fswitch[i].Nickname=nickname then begin
     sw:=Fswitch[i].Switch;
     for j:=0 to Fswitch[i].NumSwitch-1 do begin
       if sw[j].Name=swname then begin
         sw[j].Edited:=true;
         if sw[j].MultiState then
           sw[j].Value:=StrToFloat(value)
         else
           sw[j].Checked:=(value<>'0');
         // reset other switch in same group
         if (sw[j].IndiType=INDI_SWITCH)and(sw[j].IndiGroup>=0)and(sw[j].Checked) then begin
           for k:=0 to Fswitch[i].NumSwitch-1 do
             if (k<>j)and(sw[k].IndiType=INDI_SWITCH)and(sw[k].IndiGroup=sw[j].IndiGroup) then
               sw[k].Checked:=false;
         end;
         Fswitch[i].Switch:=sw;
         msg('Set switch '+nickname+', '+swname+'='+value);
         result:=msgOK;
         break;
       end;
     end;
     break;
   end;
 end;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_camerasetframe(fx,fy,fw,fh: string): string;
var x,y,w,h: integer;
begin
try
  x:=StrToIntDef(fx,-1);
  y:=StrToIntDef(fy,-1);
  w:=StrToIntDef(fw,-1);
  h:=StrToIntDef(fh,-1);
  camera.SetFrame(x,y,w,h);
  result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_cameragetframe(out fx,fy,fw,fh: integer): string;
begin
try
  camera.GetFrame(fx,fy,fw,fh);
  result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_cameraresetframe: string;
begin
try
  camera.ResetFrame;
  result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Internalguider_SetGuideExposure(exp:string):string;
var x: double;
    n: integer;
begin
result:=msgFailed;
try
 val(exp,x,n);
 if (n=0)and(Fautoguider.AutoguiderType=agINTERNAL) then begin
   Finternalguider.Exposure.Value:=x;
   result:=msgOK;
 end;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Internalguider_SetExpDelay(delay:string):string;
var x,n: integer;
begin
result:=msgFailed;
try
 val(delay,x,n);
 if (n=0)and(Fautoguider.AutoguiderType=agINTERNAL) then begin
   Finternalguider.ExpDelay.Value:=x;
   result:=msgOK;
 end;
except
  result:=msgFailed;
end;
end;


function Tf_scriptengine.cmd_Internalguider_SetAgressivityRA(gain,hyst:string):string;
var  g,h,n: integer;
begin
result:=msgFailed;
try
 val(gain,g,n);
 if (n<>0) then exit;
 val(hyst,h,n);
 if (n<>0) then exit;
 if (Fautoguider.AutoguiderType=agINTERNAL) then begin
   Finternalguider.RAgain:=g;
   Finternalguider.RA_hysteresis:=h;
   result:=msgOK;
 end;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Internalguider_SetAgressivityDEC(gain,hyst:string):string;
var  g,h,n: integer;
begin
result:=msgFailed;
try
 val(gain,g,n);
 if (n<>0) then exit;
 val(hyst,h,n);
 if (n<>0) then exit;
 if (Fautoguider.AutoguiderType=agINTERNAL) then begin
   Finternalguider.DECgain:=g;
   Finternalguider.DEC_hysteresis:=h;
   result:=msgOK;
 end;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Internalguider_SetSpectrofunction(onoff:string):string;
begin
result:=msgFailed;
try
 if (Fautoguider.AutoguiderType=agINTERNAL) then begin
   Finternalguider.SpectroFunctions:=(onoff='ON');
   result:=msgOK;
 end;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Internalguider_SetSpectroStrategy(value:string):string;
var i,n: integer;
begin
result:=msgFailed;
try
 value:=uppercase(trim(value));
 n:=-1;
 for i:=0 to ord(High(TSpectroStrategy)) do begin
   if value=uppercase(SpectroStrategyName[i]) then begin
     n:=i;
     break;
   end;
 end;
 if (n>=0) and (Fautoguider.AutoguiderType=agINTERNAL) then begin
   Finternalguider.SpectroStrategy:=TSpectroStrategy(n);
   result:=msgOK;
 end;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Internalguider_SetSpectroAstrometryExposure(exp:string):string;
var x: double;
    n: integer;
begin
result:=msgFailed;
try
 val(exp,x,n);
 if (n=0)and(Fautoguider.AutoguiderType=agINTERNAL)and(Finternalguider.SpectroAstrometry) then begin
   Finternalguider.SpectroAstrometryExposure:=x;
   result:=msgOK;
 end;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Internalguider_SetSpectroSlitname(slit:string):string;
var i: integer;
    so:TSlitOffset;
begin
result:=msgFailed;
try
 if (Fautoguider.AutoguiderType=agINTERNAL) then begin
   slit:=trim(slit);
   i:=Finternalguider.cbSlitList.Items.IndexOf(slit);
   if i>=0 then begin
     // select slit
     Finternalguider.cbSlitList.ItemIndex:=i;
     Finternalguider.cbSlitListChange(nil);
     result:=msgOK;
   end
   else begin
     // not found, create a new entry
     so:=TSlitOffset.Create;
     so.slitname:=slit;
     so.x:=0;
     so.y:=0;
     i:=Finternalguider.cbSlitList.Items.AddObject(slit,so);
     Finternalguider.cbSlitList.ItemIndex:=i;
     Finternalguider.cbSlitListChange(nil);
     result:=msgOK;
   end;
 end;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Internalguider_ClearSpectroTargetRaDec: string;
begin
result:=msgFailed;
try
  if (Fautoguider.AutoguiderType<>agINTERNAL) then begin; msg('Valid only for the internal guider'); exit; end;
  Fautoguider.SpectroSetTarget(NullCoord, NullCoord);
  result:=msgOK;
 except
   result:=msgFailed;
 end;
end;

function Tf_scriptengine.cmd_Internalguider_SetSpectroTargetRaDec(ra,de:string):string;
var gRa,gDec: double;
begin
result:=msgFailed;
try
 if (Fautoguider.AutoguiderType<>agINTERNAL) then begin; msg('Valid only for the internal guider'); exit; end;
 if (not finternalguider.SpectroFunctions) then begin; msg('Spectroscopy functions are not selected'); exit; end;
 gra:=StrToAR(ra);
 if gra=NullCoord then begin; msg('Invalid RA '+ra); exit; end;
 gdec:=StrToDE(de);
 if gdec=NullCoord then begin; msg('Invalid DEC '+de); exit; end;
 if Fautoguider.SpectroSetTarget(gRa,gDec) then
 result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Internalguider_SetSpectroGuidestaroffset(x,y:string):string;
var xx,yy: double;
    n: integer;
begin
result:=msgFailed;
try
 if (Fautoguider.AutoguiderType=agINTERNAL)and(finternalguider.GuideLock)and(finternalguider.GuideStarOffset) then begin
   val(x,xx,n);
   if n<>0 then exit;
   val(y,yy,n);
   if n<>0 then exit;
   finternalguider.StarOffsetX.Value:=xx;
   finternalguider.StarOffsetY.Value:=yy;
   result:=msgOK;
 end;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Internalguider_ClearSpectroGuidestarRaDec: string;
begin
result:=msgFailed;
try
  if (Fautoguider.AutoguiderType<>agINTERNAL) then begin; msg('Valid only for the internal guider'); exit; end;
  Fautoguider.SpectroSetGuideStar(NullCoord, NullCoord);
  result:=msgOK;
 except
   result:=msgFailed;
 end;
end;

function Tf_scriptengine.cmd_Internalguider_SetSpectroGuidestarRaDec(ra,de:string):string;
var gRa,gDec: double;
begin
result:=msgFailed;
try
 if (Fautoguider.AutoguiderType<>agINTERNAL) then begin; msg('Valid only for the internal guider'); exit; end;
 if (not finternalguider.SpectroFunctions) then begin; msg('Spectroscopy functions are not selected'); exit; end;
 if (not finternalguider.GuideStarOffset) then begin; msg('Wrong guiding strategy is selected'); exit; end;
 if (not FileExists(ConfigGuiderReferenceFile)) then begin; msg('Missing guider reference image'); exit; end;
 gra:=StrToAR(ra);
 if gra=NullCoord then begin; msg('Invalid RA '+ra); exit; end;
 gdec:=StrToDE(de);
 if gdec=NullCoord then begin; msg('Invalid DEC '+de); exit; end;
 if Fautoguider.SpectroSetGuideStar(gRa,gDec) then
 result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Internalguider_SetSpectroMultistaroffset(x,y:string):string;
var xx,yy: double;
    n: integer;
begin
result:=msgFailed;
try
 if (Fautoguider.AutoguiderType=agINTERNAL)and(not finternalguider.GuideLock) then begin
   val(x,xx,n);
   if n<>0 then exit;
   val(y,yy,n);
   if n<>0 then exit;
   finternalguider.OffsetX:=xx;
   finternalguider.OffsetY:=yy;
   result:=msgOK;
 end;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Internalguider_SetSpectroRotateParallactic(onoff:string):string;
begin
result:=msgFailed;
try
 if (Frotator.Status=devConnected) and
    (Fautoguider.AutoguiderType=agINTERNAL) and finternalguider.SpectroFunctions and
     finternalguider.cbRotator.Checked and finternalguider.cbParallactic.Enabled
 then begin
   finternalguider.cbParallactic.Checked:=(onoff='ON');
   result:=msgOK;
 end;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Spectro_Rotate_Parallactic: string;
var q: double;
begin
result:=msgFailed;
try
  if (Frotator.Status=devConnected) and (Fmount.RA<>NullCoord) and
     (Fautoguider.AutoguiderType=agINTERNAL) and finternalguider.SpectroFunctions and finternalguider.cbParallactic.Checked
  then begin
     // parallactic angle at current mount position
     q:=ParallacticAngle(Fmount.EquinoxJD, Fmount.RA, Fmount.Dec, finternalguider.SlitHorizontal.Checked);
     q:=rmod(q+360,360);
     msg(Format(rsRotateSlitTo, [FormatFloat(f1, q)]));
     Frotator.Angle:=q;
     result:=msgOK;
  end;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Slewing_SetAvoidBrightStar(onoff:string):string;
begin
result:=msgFailed;
try
  SlewingAvoidBrightStar:=(onoff='ON');
  result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Slewing_SetBrightStarMagnitude(magn:string):string;
var x,n: integer;
begin
result:=msgFailed;
try
  val(magn,x,n);
  if n<>0 then exit;
  SlewingBrightStarMagn:=x;
  result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_Slewing_SetBrightStarOffset(offset:string):string;
var x,n: integer;
begin
result:=msgFailed;
try
  val(offset,x,n);
  if n<>0 then exit;
  SlewingBrightStarOffset:=x;
  result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_runscript(sname,path,args: string):string;
begin
result:=msgFailed;
try
   if RunScript(sname,path,args,false) then
     result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_runscriptasync(sname,path,args: string):string;
var i: integer;
begin
result:='-1';
try
   i:= RunScriptAsync(sname,path,args,false);
   result:=IntToStr(i);
except
  result:='-1';
end;
end;

function Tf_scriptengine.cmd_scriptrunning(num: string): boolean;
var i,n: integer;
begin
result:=false;
try
  val(num,i,n);
  if n<>0 then exit;
  if (i<=0) or (i>MaxPythonScr) then exit;
  result:=ScriptRunning(i);
except
  result:=false;
end;
end;

function Tf_scriptengine.cmd_scriptstop(num: string): string;
var i,n: integer;
begin
result:=msgFailed;
try
  val(num,i,n);
  if n<>0 then exit;
  if (i<=0) or (i>MaxPythonScr) then exit;
  StopPython(i);
  result:=msgOK;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_wait(num: string): string;
var i,n: integer;
    p: Tf_pause;
begin
result:=msgFailed;
try
  val(num,i,n);
  if n<>0 then exit;
  if (i<=0) then exit;
  p:=Tf_pause.Create(self);
  p.Caption:='Pause from script';
  p.Text:='Wait for '+num+' seconds';
  if p.Wait(i) then
    result:=msgOK;
  p.Free;
except
  result:=msgFailed;
end;
end;

function Tf_scriptengine.cmd_waittill(hour: string): string;
begin
result:=msgFailed;
try
  if WaitTill(hour,true) then
    result:=msgOK;
except
  result:=msgFailed;
end;
end;

procedure Tf_scriptengine.LockSwitch;
var i: integer;
begin
  if Switch=nil then exit;
  // this only affect switch with LimitRate
  // prevent a new status update
  for i:=0 to NumSwitches-1 do begin
    Switch[i].LimitLock:=true;
  end;
  // wait end of an eventual status update
  for i:=0 to NumSwitches-1 do begin
    if Switch[i].LimitBusy then begin
      sleep(500); // sleep is OK to wait the end of the Alpaca thread
    end;
  end;
end;

procedure Tf_scriptengine.UnLockSwitch;
var i: integer;
begin
  if Switch=nil then exit;
  // resume status update
  for i:=0 to NumSwitches-1 do
    Switch[i].LimitLock:=false;
end;

///// Python scripts ///////

function Tf_scriptengine.RunPython(pycmd, pyscript, pypath, args: string; notify: boolean; out num:integer; debug:boolean=false): boolean;
var i,n: integer;
begin
result:=false;
try
  n:=-1;
  for i:=1 to MaxPythonScr do begin
    if not ScriptRunning(i) then begin
      n:=i;
      break;
    end;
  end;
  if n<0 then begin
    msg('Cannot run more than '+IntToStr(MaxPythonScr)+' scripts simultaneously');
    exit;
  end;
  num:=n;
  PythonResult[n]:=-1;
  PythonScr[n]:=TPythonThread.Create;
  PythonScr[n].FOnShowOutput:=@ShowPythonOutput;
  PythonScr[n].pynum:=n;
  PythonScr[n].notify:=notify;
  PythonScr[n].pycmd:=pycmd;
  PythonScr[n].pyscript:=pyscript;
  PythonScr[n].pypath:=pypath;
  PythonScr[n].args:=args;
  PythonScr[n].debug:=debug;
  PythonScr[n].Start;
  if notify and assigned(FonScriptExecute) then FonScriptExecute(self);
  repeat
    wait(1);
  until not ScriptRunning(n);
  result:=(PythonResult[n]=0);
  FreeAndNil(PythonScr[n]);
except
  FreeAndNil(PythonScr[n]);
end;
end;

function Tf_scriptengine.RunPythonAsync(pycmd, pyscript, pypath, args: string; notify: boolean; out num:integer; debug:boolean=false): boolean;
var i,n: integer;
begin
result:=false;
try
  n:=-1;
  for i:=1 to MaxPythonScr do begin
    if not ScriptRunning(i) then begin
      n:=i;
      break;
    end;
  end;
  if n<0 then begin
    msg('Cannot run more than '+IntToStr(MaxPythonScr)+' scripts simultaneously');
    exit;
  end;
  num:=n;
  PythonResult[n]:=-1;
  PythonScr[n]:=TPythonThread.Create;
  PythonScr[n].FreeOnTerminate:=true;
  PythonScr[n].FOnShowOutput:=@ShowPythonOutput;
  PythonScr[n].pynum:=n;
  PythonScr[n].notify:=notify;
  PythonScr[n].pycmd:=pycmd;
  PythonScr[n].pyscript:=pyscript;
  PythonScr[n].pypath:=pypath;
  PythonScr[n].args:=args;
  PythonScr[n].debug:=debug;
  PythonScr[n].Start;
  result:=true;
  if notify and assigned(FonScriptExecute) then FonScriptExecute(self);
except
  result:=false;
end;
end;

function Tf_scriptengine.ScriptRunning(n: integer = -1): boolean;
var i:integer;
begin
try
  if (n>0) and (n<=MaxPythonScr) then begin
    result:=(PythonScr[n]<>nil) and (not PythonScr[n].Terminated) and (PythonScr[n].FRunning)
  end
  else begin
    result:=false;
    for i:=1 to MaxPythonScr do
       result:=result or ((PythonScr[i]<>nil) and (not PythonScr[i].Terminated) and (PythonScr[i].FRunning))
  end;
except
  result:=false;
end;
end;

procedure Tf_scriptengine.StopPython(n: integer = -1);
var i: integer;
begin
  if (n>0) and (n<=MaxPythonScr) then begin
    if ScriptRunning(n) then PythonScr[n].PyProcess.Terminate(1)
  end
  else begin
    for i:=1 to MaxPythonScr do
      if ScriptRunning(i) then PythonScr[i].PyProcess.Terminate(1);
  end;
end;

procedure Tf_scriptengine.ShowPythonOutput(num:integer; output: TStringList; exitcode: integer;  notify:boolean);
var sname: string;
    i: integer;
begin
sname:=ExtractFileNameWithoutExt(PythonScr[num].pyscript);
PythonResult[num]:=exitcode;
PythonOutput[num].Clear;
if output<>nil then
  PythonOutput[num].Assign(output);
if notify and assigned(FonScriptAfterExecute) then FonScriptAfterExecute(self);
UnLockSwitch;
for i:=0 to PythonOutput[num].Count-1 do
   msg(PythonOutput[num][i]);
if exitcode=0 then
   msg(Format(rsScriptFinish, [sname]))
else begin
   msg(Format(rsScriptError,[inttostr(PythonResult[num])]));
   msg(Format(rsScriptFinish, [sname]));
end;
end;

constructor TPythonThread.Create;
begin
inherited Create(true);
FreeOnTerminate := false;
FRunning:=false;
notify:=true;
pynum:=1;
end;

procedure TPythonThread.Execute;
var
  M: TMemoryStream;
  param,scparam: TStringList;
  n,s: LongInt;
  i,r: integer;
  BytesRead: LongInt;
  {$ifdef mswindows}
  fs : TSearchRec;
  {$endif}
begin
FRunning:=true;
M := TMemoryStream.Create;
PyProcess := TProcess.Create(nil);
param:=TStringList.Create;
scparam:=TStringList.Create;
output:=TStringList.Create;
rc:=1;
try
  if args<>'' then begin
    SplitCmdLineParams(args,scparam,true);
  end;
  BytesRead := 0;
  if debug then begin
     param.Add('-m');
     param.Add('pdb');
     param.Add(pyscript);
     for i:=0 to scparam.Count-1 do param.Add(scparam[i]);
     PyProcess.ShowWindow:=swoShowNormal;
     PyProcess.Options := [poNewConsole];
     PyProcess.StartupOptions:=[suoUseShowWindow];
     {$ifdef mswindows}
     // with embeddable python pdb loss the path to zip module
     if pycmd=defPython then begin
       i:=FindFirst(slash(ScriptsDir)+slash('python')+'python*.zip',0,fs);
       if i=0 then
         pypath:=pypath+';'+slash(ScriptsDir)+slash('python')+fs.name;
       FindClose(fs);
     end;
     {$endif}
  end
  else begin
     param.Add(pyscript);
     for i:=0 to scparam.Count-1 do param.Add(scparam[i]);
     PyProcess.ShowWindow:=swoHIDE;
     if output<>nil then PyProcess.Options := [poUsePipes, poStdErrToOutPut];
  end;
  {$ifdef mswindows}
  if pycmd=defPython then begin
     pypath:=pypath+';'+ConfigDir;
  end;
  {$endif}
  PyProcess.Executable:=pycmd;
  PyProcess.Parameters:=param;
  PyProcess.Environment.Clear;
  for i:=1 to GetEnvironmentVariableCount do begin
    PyProcess.Environment.Add(GetEnvironmentString(i));
  end;
  PyProcess.Environment.Add('PYTHONPATH='+pypath);
  PyProcess.Environment.Add('CCDCIEL_HOST=localhost');
  PyProcess.Environment.Add('CCDCIEL_PORT='+TCPIPServerPort);
  PyProcess.Execute;
  while PyProcess.Running do begin
    sleep(10);
    if (output<>nil) and (PyProcess.Output<>nil) then begin
      s:=PyProcess.Output.NumBytesAvailable;
      if s>0 then begin
        M.SetSize(BytesRead + s);
        n := PyProcess.Output.Read((M.Memory + BytesRead)^, s);
        if n > 0 then inc(BytesRead, n);
      end;
    end;
  end;
  r:=PyProcess.ExitStatus;
  rc:=PyProcess.ExitCode;
  if (output<>nil) and (r<>127)and(PyProcess.Output<>nil) then repeat
    s:=PyProcess.Output.NumBytesAvailable;
    if s>0 then begin
      M.SetSize(BytesRead + s);
      n := PyProcess.Output.Read((M.Memory + BytesRead)^, s);
      if n > 0 then Inc(BytesRead, n);
    end;
  until (n<=0)or(s<=0)or(PyProcess.Output=nil);
  if (output<>nil) then begin
    M.SetSize(BytesRead);
    output.LoadFromStream(M);
  end;
  FRunning:=false;
  if Assigned(FOnShowOutput) then Synchronize(@ShowOutput);
  FreeAndNil(PyProcess);
  M.Free;
  param.Free;
  scparam.Free;
  output.Free;
except
  on E: Exception do begin
    rc:=-1;
    if (output<>nil) then output.add(E.Message);
    if Assigned(FOnShowOutput) then Synchronize(@ShowOutput);
    FreeAndNil(PyProcess);
    M.Free;
    param.Free;
    scparam.Free;
    output.Free;
    FRunning:=false;
  end;
end;
end;

procedure TPythonThread.ShowOutput;
begin
  if Assigned(FOnShowOutput) then FOnShowOutput(pynum,output,rc,notify);
end;

end.


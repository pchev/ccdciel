unit pu_newscript;

{$mode objfpc}{$H+}

interface

uses  u_translation, pu_downloadscript, UScaleDPI, u_help,
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, StdCtrls;

type

  { Tf_newscript }

  Tf_newscript = class(TForm)
    BtnCancel: TButton;
    BtnOK: TButton;
    ButtonDownload: TButton;
    ButtonHelp: TButton;
    Edit1: TEdit;
    Label1: TLabel;
    Label3: TLabel;
    PanelScriptname: TPanel;
    PanelBottom: TPanel;
    PanelDownload: TPanel;
    procedure ButtonDownloadClick(Sender: TObject);
    procedure ButtonHelpClick(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
  private
    FDownloaded: boolean;
    procedure SetLang;
  public
    property Downloaded: boolean read FDownloaded;
  end;

var
  f_newscript: Tf_newscript;

implementation

{$R *.lfm}

{ Tf_newscript }

procedure Tf_newscript.SetLang;
begin
  label1.caption:=rsNewScript;
  BtnOK.Caption:=rsOK;
  BtnCancel.Caption:=rsCancel;
  Label3.Caption:=rsExampleAndTe;
  ButtonDownload.Caption:=rsDownload;
  ButtonHelp.Caption:=rsHelp;
end;

procedure Tf_newscript.FormCreate(Sender: TObject);
begin
 ScaleDPI(Self);
 SetLang;
 sethelp(self, hlpScripts);
end;

procedure Tf_newscript.FormShow(Sender: TObject);
begin
  FDownloaded:=false;
end;

procedure Tf_newscript.ButtonDownloadClick(Sender: TObject);
begin
  f_downloadscript.ShowModal;
  if  f_downloadscript.ModalResult=mrOK  then begin
    edit1.Text:=f_downloadscript.Scriptname;
    FDownloaded:=true;
    ModalResult:=mrOK;
  end;
end;

procedure Tf_newscript.ButtonHelpClick(Sender: TObject);
begin
  ShowHelp;
end;

end.


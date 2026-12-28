unit u_help;

{$mode objfpc}{$H+}

interface

uses
  u_translation, u_utils,
  Classes, SysUtils, Controls, FileUtil, LazHelpHTML_fix;

procedure SetLang;
procedure SetHelpDB(aHelpDB: THTMLHelpDatabase);
procedure SetHelp(aControl: TControl; helpstr: string);

var
  HelpDir: string;
  hlpBaseDir: string = '';

const
  hlpIndex = 'index.html';
  hlpFaq = 'tutorial/faq.html';
  hlpDevSetup = 'configuration/devices_setup/index.html';

implementation

uses LazUTF8, LazFileUtils;

procedure SetHelpDB(aHelpDB: THTMLHelpDatabase);
begin
  aHelpDB.BaseURL := 'file://' + slash(helpdir);
  aHelpDB.KeywordPrefix := 'H/';
end;

procedure SetHelp(aControl: TControl; helpstr: string);
begin
  aControl.HelpKeyword := 'H/' + helpstr;
  aControl.HelpType := htKeyword;
end;

procedure SetLang;
begin
// only EN for now
//  hlpBaseDir := rsHelpBaseDir;
end;

end.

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
  hlpFeatures = 'features.html';
  hlpDevSetup = 'configuration/devices_setup/index.html';
  hlpConf = 'configuration/preferences/index.html';
  hlpConf0 = 'configuration/preferences/global.html';
  hlpConf1 = 'configuration/preferences/files.html';
  hlpConf2 = 'configuration/preferences/observatory.html';
  hlpConf3 = 'configuration/preferences/camera.html';
  hlpConf4 = 'configuration/preferences/preview.html';
  hlpConf5 = 'configuration/preferences/custom_image_type.html';
  hlpConf6 = 'configuration/preferences/flat.html';
  hlpConf7 = 'configuration/preferences/focus.html';
  hlpConf8 = 'configuration/preferences/autofocus.html';
  hlpConf9 = 'configuration/preferences/astrometry.html';
  hlpConf10 = 'configuration/preferences/slewing.html';
  hlpConf11 = 'configuration/preferences/meridian.html';
  hlpConf12 = 'configuration/preferences/autoguiding.html';
  hlpConf13 = 'configuration/preferences/dome.html';
  hlpConf14 = 'configuration/preferences/planetarium.html';
  hlpConf15 = 'configuration/preferences/weather_station.html';
  hlpConf16 = 'configuration/preferences/safety_monitor.html';
  hlpConf17 = 'configuration/preferences/sequence.html';
  hlpConf18 = 'configuration/preferences/performance.html';
  hlpConf19 = 'configuration/preferences/notifications.html';
  hlpToolsHdr = 'tools/view_fits_header.html';
  hlpToolsStat = 'tools/image_statistics.html';
  hlpToolsCone = 'tools/cone_error.html';
  hlpToolsPol2 = 'tools/polar_alignment_2_points.html';
  hlpToolsPol1 = 'tools/polar_alignment.html';
  hlpToolsCol = 'tools/collimation.html';
  hlpToolsFCal = 'tools/focuser_calibration.html';
  hlpToolsSens = 'tools/sensor_analysis.html';
  hlpToolsOfile = 'tools/open_fits_or_picture_file.html';
  hlpToolsSfile = 'tools/save_fits_file.html';
  hlpToolsSpict = 'tools/save_picture_file.html';
  hlpToolsBPM = 'tools/bad_pixel_map.html';
  hlpToolsDark = 'tools/dark_frame.html';
  hlpToolsFlat = 'tools/flat_frame.html';
  hlpToolsPhot = 'tools/photometry.html';
  hlpToolsAscom = 'tools/ascom_settings.html';
  hlpToolsIndi = 'tools/indi_settings.html';
  hlpScripts = 'scripts/ccdscript.html';
  hlpScriptsRef = 'scripts/jsonrpc_reference.html';
  hlpScriptsInst = 'scripts/install_script.html';
  hlpToolboxIma = 'toolbox/image_window.html';
  hlpToolboxCon = 'toolbox/connection.html';
  hlpToolboxPrev = 'toolbox/preview.html';
  hlpToolboxVisu = 'toolbox/visualisation.html';
  hlpToolboxCapt = 'toolbox/capture.html';
  hlpToolboxSeq = 'toolbox/sequence.html';
  hlpToolboxSeqEdit = 'toolbox/sequence.html#sequence-editor';
  hlpToolboxTel = 'toolbox/telescope_mount.html';
  hlpToolboxFoc = 'toolbox/focuser.html';
  hlpToolboxFocusing = 'toolbox/star_profile.html';
  hlpToolboxGuid = 'toolbox/autoguider.html';
  hlpToolboxIntGuid = 'toolbox/internal_guider.html';
  hlpToolboxFilter = 'toolbox/filters.html';
  hlpToolboxFrame = 'toolbox/frame.html';
  hlpToolboxRot= 'toolbox/rotator.html';
  hlpToolboxDome = 'toolbox/dome.html';
  hlpToolboxFinder = 'toolbox/finder_camera.html';
  hlpToolboxSwitch = 'toolbox/switch.html';
  hlpToolboxCov = 'toolbox/cover_calibrator.html';
  hlpToolboxWea = 'toolbox/weather_station.html';
  hlpToolboxSaf = 'toolbox/safety_monitor.html';
  hlpToolboxTemp = 'toolbox/ccd_temperature.html';
  hlpToolboxPla = 'toolbox/planetarium.html';
  hlpToolboxScript = 'toolbox/script.html';
  hlpToolboxMagn = 'toolbox/magnifier.html';
  hlpToolboxSpectra = 'toolbox/spectral_profile.html';
  hlpToolboxMsg = 'toolbox/messages.html';
  hlpToolboxStatus = 'toolbox/status_bar.html';
  hlpToolboxClock = 'toolbox/clock.html';
  hlpToolboxVideo = 'toolbox/video.html';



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

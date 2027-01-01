(******************************************************************************)
(* FPC_Atomic                                                      01.03.2023 *)
(*                                                                            *)
(* Version     : see uatomic_common.pas                                       *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : Reimplementation of the Atomic Bomberman game using FPC and  *)
(*               modern network tecnologies.                                  *)
(*                                                                            *)
(* License     : See the file license.md, located under:                      *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(* Warranty    : There is no warranty, neither in correctness of the          *)
(*               implementation, nor anything other that could happen         *)
(*               or go wrong, use at your own risk.                           *)
(*                                                                            *)
(* Known Issues: none                                                         *)
(*                                                                            *)
(* History     : see uatomic_common.pas                                       *)
(*                                                                            *)
(******************************************************************************)


(*
 * Die einzelnen Karten https://www.youtube.com/watch?v=I00PsXh_xTg
 * Einzelspieler, mit Geistern: https://www.youtube.com/watch?v=1S6KNaMUP0w
 * Sicht auf Optionen Dialog: https://www.youtube.com/watch?v=fO9HhzhEloE
 * Network Spiel aus Server Sicht: https://www.youtube.com/watch?v=cuZ2GOkse5k
 *)
Unit Unit1;

{$MODE objfpc}{$H+}

{$I globaldefines.inc}

Interface

Uses
  Classes, SysUtils, FileUtil, LResources, Forms, Controls, Graphics, Dialogs,
  ExtCtrls, IniPropStorage,
  OpenGlcontext, lNetComponents,
  (*
   * Kommt ein Linkerfehler wegen OpenGL dann: sudo apt-get install freeglut3-dev
   *)
  dglOpenGL // http://wiki.delphigl.com/index.php/dglOpenGL.pas
  , uopengl_graphikengine // Die OpenGLGraphikengine ist eine Eigenproduktion von www.Corpsman.de, und kann getrennt geladen werden.
  , uOpenGL_ASCII_Font
  , ugame
  , uatomic_common, uatomic_global;

{$IFDEF AUTOMODE}
Const
  AM_Idle = 0; // Nichts
  AM_StartClient = 1; // Wenn Parameter -d übergeben wird, dann wird automatisch als client auf 127.0.0.1 mit User "Client" verbunden.
{$ENDIF}

Type

{$IFDEF AUTOMODE}
  TAutomodeData = Record
    State: integer;
  End;
{$ENDIF}

  (*
   * Alle Nachrichten, die aus dem OnPaint des OpenGLControl heraus erzeugt werden
   * Können durch die LCL nicht angezeigt werden.
   * Also müssen Sie auf den "OnIdle" umgeleitet werden.
   *)
  TUserMessages = Record
    Msg: String;
    WarnLevel: TLogLevel;
  End;

  { TForm1 }

  TForm1 = Class(TForm)
    IniPropStorage1: TIniPropStorage;
    LTCPComponent1: TLTCPComponent;
    LUDPComponent1: TLUDPComponent;
    OpenGLControl1: TOpenGLControl;
    Timer1: TTimer;
    Procedure FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
    Procedure FormCreate(Sender: TObject);
    Procedure FormDestroy(Sender: TObject);
    Procedure FormResize(Sender: TObject);
    Procedure FormShow(Sender: TObject);
    Procedure IniPropStorage1SavingProperties(Sender: TObject);
    Procedure OpenGLControl1KeyDown(Sender: TObject; Var Key: Word;
      Shift: TShiftState);
    Procedure OpenGLControl1MakeCurrent(Sender: TObject; Var Allow: boolean);
    Procedure OpenGLControl1Paint(Sender: TObject);
    Procedure OpenGLControl1Resize(Sender: TObject);
    Procedure Timer1Timer(Sender: TObject);
  private
    { private declarations }
    GameInitialized: Boolean;
    fUserMessages: Array Of TUserMessages;
    // Ehemals Globale Variablen
    Initialized: Boolean; // Wenn True dann ist OpenGL initialisiert
    Form1ShowOnce: Boolean;
    FPS_Counter, LastFPS_Counter: integer;
    LastFPSTime: int64;
    FWishFullscreen: Boolean;
    fRememberWindow: Boolean; // Position und Größe des Fensters merken (Launcher Option "RememberWindow")
{$IFDEF Windows}
    fFrameHidden: Boolean; // True, wenn der Fensterrahmen für den Vollbild Modus entfernt wurde (SetWindowFrame)
    fFrameStyle: PtrInt; // Die Rahmen Bits des Fensterstils vor dem Entfernen
{$ENDIF}
{$IFDEF AUTOMODE}
    AutomodeData: TAutomodeData;
{$ENDIF}
    ConnectParamsHandled: Boolean; // Die Übergabe Parameter -ip, -port werden nur 1 mal ausgewertet !
    Procedure OnIdle(Sender: TObject; Var Done: Boolean);
    Function GetWorkDir(Out Directory: String): Boolean;
    Procedure HideCursor(Sender: TObject);
    Procedure ShowCursor(Sender: TObject);
    Procedure SetupFrame;
    Procedure RestoreWindowBounds;
    Procedure OnModalEnd(Sender: TObject); // Nach dem letzten modalen Dialog das Vollbild wieder herstellen (siehe FormResize)
{$IFDEF Windows}
    Procedure SetWindowFrame(FrameVisible: Boolean);
{$ENDIF}
  public
    { public declarations }
    Procedure Load_Atomic_Settings;
    Procedure AddUserMessage(Msg: String; WarnLevel: TLogLevel);
    Procedure SetFullScreen(Value: Boolean);
  End;

Var
  Form1: TForm1;

Procedure ShowUserMessage(Msg: String; WarnLevel: TLogLevel);

(*
 * Vor dem Anlegen des Hauptfensters (fpc_atomic.lpr): hat das Spiel Grafiken (CD-Daten oder einen brauchbaren Grafiksatz,
 * aus -assets oder den Einstellungen des Launchers, siehe ResolveStartSets)? Wenn nicht, fragt es, ob die Einrichtung des
 * Launchers starten soll (startet ihn ggf. mit --setup), Result = false -> das Spiel beendet sich.
 *)
Function CheckGraphicsOrSetup(): Boolean;

Implementation

{$R *.lfm}

Uses lazfileutils, LazUTF8, LCLType, Types
{$IFDEF Windows}
  , windows // Für Konsolenmodus zur Laufzeit
{$ENDIF}
  , bass
  //  , unit18 // Der Fortschrittsbalken während des Updates
  , uatomicfont
  , uscreens // sHost / sJoinNetwork für die Parameter -host / -join (und den AUTOMODE)
  , usdl_input
  , uassetpath
  , IniFiles, process, UTF8Process
  , uopengl_legacychecker
  , uopengl_shaderprimitives
  ;

Var
  DefFormat: TFormatSettings;

Procedure ShowUserMessage(Msg: String; WarnLevel: TLogLevel);
Begin
  form1.AddUserMessage(msg, WarnLevel);
End;

(*
 * Weder CD-Grafiken noch ein brauchbarer Grafiksatz (das Spiel wurde ohne Launcher gestartet): kurz fragen, ob die
 * Einrichtung des Launchers (atomic_launcher --setup) starten soll, danach endet das Spiel. Die Texte in der Sprache des
 * Launchers ([Launcher] Language), das Spiel selbst hat keine Übersetzungen.
 *)
Procedure AskForSetup(Const IniFile: String);
Const
  // en, de, fr, es
  Texts: Array[0..3] Of String = (
    'No graphics are set up yet.' + LineEnding + LineEnding +
    'The setup in the launcher generates own graphics and sounds' + LineEnding +
    '(playable at once) or takes them from the Atomic Bomberman CD.',
    'Es sind noch keine Grafiken eingerichtet.' + LineEnding + LineEnding +
    'Die Einrichtung im Launcher erzeugt eigene Grafiken und Sounds' + LineEnding +
    '(sofort spielbar) oder übernimmt sie von der Atomic Bomberman CD.',
    'Aucun graphisme n''est encore configuré.' + LineEnding + LineEnding +
    'La configuration du lanceur génère ses propres graphismes et sons' + LineEnding +
    '(jouable tout de suite) ou les reprend du CD d''Atomic Bomberman.',
    'Todavía no hay gráficos configurados.' + LineEnding + LineEnding +
    'La configuración del lanzador genera gráficos y sonidos propios' + LineEnding +
    '(se puede jugar enseguida) o los toma del CD de Atomic Bomberman.');
  Opens: Array[0..3] Of String = ('Open setup', 'Einrichtung öffnen', 'Ouvrir la configuration', 'Abrir configuración');
  Quits: Array[0..3] Of String = ('Quit', 'Beenden', 'Quitter', 'Salir');
Var
  ini: TIniFile;
  Code, Launcher: String;
  l: integer;
  p: TProcessUTF8;
  r: TModalResult;
Begin
  Code := 'en';
  If FileExists(IniFile) Then Begin
    ini := TIniFile.Create(IniFile);
    Try
      Code := lowercase(ini.ReadString('Launcher', 'Language', 'en'));
    Finally
      ini.free;
    End;
  End;
  Case Code Of
    'de': l := 1;
    'fr': l := 2;
    'es': l := 3;
  Else
    l := 0;
  End;
  Launcher := AppDir() + 'atomic_launcher'{$IFDEF Windows} + '.exe'{$ENDIF};
  If FileExists(Launcher) Then Begin
    r := QuestionDlg('FPC Atomic', Texts[l], mtWarning, [mrYes, Opens[l], 'IsDefault', mrCancel, Quits[l], 'IsCancel'], 0);
  End
  Else Begin
    r := QuestionDlg('FPC Atomic', Texts[l], mtWarning, [mrCancel, Quits[l], 'IsDefault', 'IsCancel'], 0);
  End;
  If r = mrYes Then Begin
    p := TProcessUTF8.Create(Nil);
    Try
      p.Executable := Launcher;
      p.CurrentDirectory := AppDir();
      p.Parameters.Add('--setup');
      p.Options := [poDetached];
      Try
        p.Execute;
      Except
        On av: Exception Do log('Could not start the launcher: ' + av.Message, llError);
      End;
    Finally
      p.free;
    End;
  End;
End;

// Die Konfiguration des Spiels (wie in FormCreate, -localsettings = fpc_atomic.cfg im aktuellen Verzeichnis)
Function ClientConfigFile(): String;
Var
  i: integer;
Begin
  result := GetAtomicConfigFile();
  For i := 1 To ParamCount Do Begin
    If lowercase(ParamStr(i)) = '-localsettings' Then result := 'fpc_atomic.cfg';
  End;
End;

// Die Parameter -assets und -sounds (überschreiben die Einstellungen des Launchers)
Procedure GetSetParams(Out HaveAssets, HaveSounds: Boolean; Out AssetsParam, SoundsParam: String);
Var
  i: integer;
Begin
  HaveAssets := false;
  HaveSounds := false;
  AssetsParam := '';
  SoundsParam := '';
  For i := 1 To Paramcount - 1 Do Begin
    If lowercase(ParamStrUTF8(i)) = '-assets' Then Begin
      HaveAssets := true;
      AssetsParam := ParamStrUTF8(i + 1);
    End;
    If lowercase(ParamStrUTF8(i)) = '-sounds' Then Begin
      HaveSounds := true;
      SoundsParam := ParamStrUTF8(i + 1);
    End;
  End;
End;

Function CheckGraphicsOrSetup(): Boolean;
Var
  HaveAssets, HaveSounds: Boolean;
  AssetsParam, SoundsParam, g, s: String;
Begin
  GetSetParams(HaveAssets, HaveSounds, AssetsParam, SoundsParam);
  result := ResolveStartSets(ClientConfigFile(), HaveAssets, AssetsParam, HaveSounds, SoundsParam, g, s);
  If Not result Then AskForSetup(ClientConfigFile());
End;

{ TForm1 }

Var
  allowcnt: Integer = 0;

Procedure OnOpenGLLegacyCall(Severity: GLuint; aMessage: String);
Begin
  If pos('warning', lowercase(aMessage)) <> 0 Then Begin
    log(format('OpenGL legacy call: %d = %s', [Severity, aMessage]), llWarning);
  End
  Else Begin
    form1.Timer1.Enabled := false;
    form1.Initialized := false;
    showmessage(
      format('Error, unallowed OpenGL legacy call: %d = %s', [Severity, aMessage])
      );
    halt;
  End;
End;

Procedure TForm1.OpenGLControl1MakeCurrent(Sender: TObject; Var Allow: boolean);
Begin
  If allowcnt > 2 Then Begin
    exit;
  End;
  inc(allowcnt);
  // Sollen Dialoge beim Starten ausgeführt werden ist hier der Richtige Zeitpunkt
  If allowcnt = 1 Then Begin
    // Init dglOpenGL.pas , Teil 2
    ReadExtensions; // Anstatt der Extentions kann auch nur der Core geladen werden. ReadOpenGLCore;
    ReadImplementationProperties;
    RegisterLegacyCheckerCallback(@OnOpenGLLegacyCall);
  End;
  If allowcnt = 2 Then Begin // Dieses If Sorgt mit dem obigen dafür, dass der Code nur 1 mal ausgeführt wird.
    SetupFrame;
    OpenGL_GraphikEngine.clear;
    If Not Assigned(glCreateShader) Then Begin
      // On Windows it seems that you need to "reload" the core functions for proper function
      ReadExtensions;
      ReadImplementationProperties;
      RegisterLegacyCheckerCallback(@OnOpenGLLegacyCall);
      // if still not available, then halt
      If Not Assigned(glCreateShader) Then Begin
        showmessage('glCreateShader not available, use legacy mode..');
        halt;
      End;
    End;
    ReActivateKHRDebug; // Reenable KHRDebug
    OpenGL_GraphikEngine_InitializeShaderSystem;
    OpenGL_ShaderPrimitives_InitializeShaderSystem;
    Create_ASCII_Font;
    AtomicFont.CreateFont;
    // Der Anwendung erlauben zu Rendern.
    Initialized := True;
    OpenGLControl1.OnResize(OpenGLControl1);
    Timer1.Enabled := true;
  End;
  Form1.Invalidate;
End;

Procedure TForm1.OpenGLControl1Paint(Sender: TObject);
Var
  s: String;
Begin
  (*
   * Unter Windows kann es vorkommen, dass dieses OnPaint ausgelöst wird obwohl wir noch am Laden in OpenGLControl1MakeCurrent sind
   * Wenn das Passiert, bekommt der User eine Fehlermeldung die nicht stimmt.
   *
   * Zum Glück kann man das Abfangen in dem man hier den Timer1 abprüft und das so verhindert ;)
   *)
  If Not Timer1.Enabled Then exit;
  If Not Initialized Then Exit;
  SetupFrame; // Unter GTK3 muss das bei jedem Frame gemacht werden !
  If Not GameInitialized Then Begin
    If OpenGLControl1.MakeCurrent() Then Begin
      Game.Resize();
      GameInitialized := Game.initialize;
      If Not GameInitialized Then exit;
    End;
  End;
  // Render Szene
  glClearColor(0.0, 0.0, 0.0, 0.0);
  glClear(GL_COLOR_BUFFER_BIT Or GL_DEPTH_BUFFER_BIT);
  glBindTexture(GL_TEXTURE_2D, 0);
  Game.Render();
  If Game.Settings.ShowFPS Then Begin
    Go2d(OpenGLControl1.Width, OpenGLControl1.Height);
    glBindTexture(GL_TEXTURE_2D, 0);
    OpenGL_ASCII_Font.Color := clwhite;
    s := 'FPS : ' + inttostr(LastFPS_Counter);
{$IFDEF DebuggMode}
    If game.fPlayer[1].UID = -1 Then Begin // Wenn der Spieler 1 eine AI ist ..
      s := s + format(' AI: %0.4f %0.4f', [game.fPlayer[1].Info.Position.x, game.fPlayer[1].Info.Position.y]);
    End;
{$ENDIF}
    // Über der Punkteanzeige der Spieler (atomic_dialog_Layer + atomic_EPSILON), sonst ist sie verdeckt.
    // Höher als 1.0 geht nicht, Go2d stellt nur -1..1 dar
    OpenGL_ASCII_Font.Textout(5, 5, atomic_dialog_Layer + 2 * atomic_EPSILON, s);
    Exit2d();
  End;
{$IFNDEF LCLGTK3}
  OpenGLControl1.SwapBuffers;
{$ENDIF}
End;

Procedure TForm1.OpenGLControl1Resize(Sender: TObject);
Begin
  If Initialized Then Begin
    If OpenGLControl1.MakeCurrent Then
      glViewport(0, 0, OpenGLControl1.Width, OpenGLControl1.Height);
    OpenGLControl1.Invalidate;
  End;
End;

Procedure TForm1.FormCreate(Sender: TObject);
Var
  EnterID, i: integer;
  HaveAssets, HaveSounds, GraphicsOk: Boolean;
  AssetsParam, SoundsParam, GraphicsFolder, SoundsFolder: String;
  ini: TIniFile;
Begin
  InitLogger();
  GameInitialized := false;
  LogShowHandler := @ShowUserMessage;
  Application.AddOnModalEndHandler(@OnModalEnd);

  Randomize;
  ConnectParamsHandled := false;
  Initialized := false; // Wenn True dann ist OpenGL initialisiert
  Form1ShowOnce := true;
  IniPropStorage1.IniFileName := GetAtomicConfigFile();
  // On Purpose "overwrite" the location of the actual config file (mainly needed for debugging)
  For i := 1 To ParamCount Do Begin
    If lowercase(ParamStr(i)) = '-localsettings' Then Begin
      Log('Use local settings instead of system settings.', llInfo);
      IniPropStorage1.IniFileName := 'fpc_atomic.cfg';
    End;
  End;
  DefFormat := DefaultFormatSettings;
  DefFormat.DecimalSeparator := '.';
  fUserMessages := Nil;
  DefaultFormatSettings.DecimalSeparator := '.';
  For i := 1 To Paramcount Do Begin
{$IFDEF Windows}
    If lowercase(ParamStrUTF8(i)) = '-c' Then Begin
      AllocConsole; // in Windows unit
      IsConsole := True; // in System unit
      SysInitStdIO; // in System unit
      EnableLogToConsole();
      SetConsoleOutputCP(CP_UTF8);
    End;
{$ENDIF}
    If i < Paramcount Then Begin // Alle Parameter, welche einen weiteren Parameter auslesen
      // Loglevel
      If lowercase(ParamStrUTF8(i)) = '-l' Then Begin
        SetLogLevel(strtointdef(ParamStrUTF8(i + 1), 2));
      End;
    End;
  End;
  EnterID := LogEnter('TForm1.FormCreate');
  log('TForm1.FormCreate', llInfo);
  (*
   * Grafiksatz und Sounds: -assets <Ordner unter assets/> und -sounds <Ordner | auto> (so startet der Launcher),
   * ohne Parameter die Einstellungen des Launchers ([Launcher] AssetSet / SoundSet in der selben Konfiguration), siehe
   * ResolveStartSets. Leer oder unbekannt = Original aus data/, "auto" = die Sounds des Grafiksatzes. Fehlende Dateien
   * eines Satzes kommen aus data/. Ohne CD-Grafiken und ohne brauchbaren Satz fragt schon CheckGraphicsOrSetup.
   *)
  GetSetParams(HaveAssets, HaveSounds, AssetsParam, SoundsParam);
  GraphicsOk := ResolveStartSets(IniPropStorage1.IniFileName, HaveAssets, AssetsParam, HaveSounds, SoundsParam, GraphicsFolder, SoundsFolder);
  SetAssetSet(GraphicsFolder);
  SetSoundSet(SoundsFolder);
  // Die Ansagen eines Satzes in der Sprache des Launchers (sounds/<lang>/, siehe SoundFile)
  SoundLanguage := SoundLanguageFromIni(IniPropStorage1.IniFileName);
  If HaveAssets And (trim(AssetsParam) <> '') And Not SameText(trim(AssetsParam), AssetSet) Then Begin
    log('Graphics set "' + AssetsParam + '" not found or not usable.', llWarning);
  End;
  If HaveSounds And (trim(SoundsParam) <> '') And Not SameText(trim(SoundsParam), SoundSetAuto) And Not SameText(trim(SoundsParam), SoundSet) Then Begin
    log('Sound set "' + SoundsParam + '" not found or without sounds, using the original sounds.', llWarning);
  End;
  If AssetSet = '' Then Begin
    log('Graphics set: original (data)', llInfo);
  End
  Else Begin
    log('Graphics set: ' + AssetSet + ' (' + AssetSetDir() + ', missing files from data)', llInfo);
    // Ohne CD-Daten gibt es keine Schemes in data/schemes, dann die des generierten Satzes (macht sonst der Launcher)
    i := CopySetSchemes(AssetSet);
    If i <> 0 Then log(format('Copied %d schemes from the graphics set to %s', [i, SchemesDir()]), llInfo);
  End;
  If SoundSet = '' Then Begin
    log('Sounds: original (data)', llInfo);
  End
  Else Begin
    log('Sounds: ' + SoundSet + ' (' + AssetSetsDir() + SoundSet + PathDelim + ', missing files from data)', llInfo);
    log('Voice language: ' + SoundLanguage + ' (e.g. ' + SoundFile('res' + PathDelim + 'quitgame.wav') + ')', llInfo);
  End;
  // Kommt nur vor, wenn sich die Daten seit CheckGraphicsOrSetup (fpc_atomic.lpr) geändert haben
  If Not GraphicsOk Then log('No graphics: neither CD data nor a usable graphics set.', llWarning);
  caption := defCaption;

  If (BASS_GetVersion() Shr 16) <> Bassversion Then Begin
    showmessage('Unable to init the Bass Library ver. :' + BASSVERSIONTEXT);
    LogLeave(EnterID);
    halt;
  End;

  (*
  BASS_DEVICE_DMIX = Erlaubt das Mehrfache Beschreiben auf die Soundkarte.
  Ohne dieses Flag, können keine anderen Sound anwendungen mehr laufen.
  *)
{$IFDEF Windows}
  If Not Bass_init(-1, 44100, BASS_DEVICE_DMIX, 0, Nil) Then Begin
{$ELSE}
  // Steht der Compiler auf Object Pascal mus diese Zeile genommen werden.
  If Not Bass_init(-1, 44100, BASS_DEVICE_DMIX, Nil, Nil) Then Begin
{$ENDIF}
    showmessage('Unable to init the device, Error code :' + inttostr(BASS_ErrorGetCode));
    LogLeave(EnterID);
    halt;
  End;
  ClientWidth := 640;
  ClientHeight := 480;
  Tform(self).Constraints.MinHeight := 480;
  Tform(self).Constraints.Minwidth := 640;
  // Init dglOpenGL.pas , Teil 1
  If Not InitOpenGl Then Begin
    LogShow('Error, could not init dglOpenGL.pas', llfatal);
    LogLeave(EnterID);
    Halt(1);
  End;
  (*
  60 - FPS entsprechen
  0.01666666 ms
  Ist Interval auf 16 hängt das gesamte system, bei 17 nicht.
  Generell sollte die Interval Zahl also dynamisch zum Rechenaufwand, mindestens aber immer 17 sein.
  *)
  OpenGLControl1.AutoResizeViewport := True; // This is crucial for GTK3, don't know why, but without it the demo does not work
  Timer1.Interval := 17;
  OpenGLControl1.Align := alClient;
  Game := TGame.Create(OpenGLControl1);
  // Die KI eines gehosteten Servers, wie im Launcher gewählt ([Launcher] AiLib)
  ini := TIniFile.Create(IniPropStorage1.IniFileName);
  Try
    Game.AiLibName := ini.ReadString('Launcher', 'AiLib', '');
  Finally
    ini.Free;
  End;
  game.OnNeedHideCursor := @HideCursor;
  game.OnNeedShowCursor := @ShowCursor;
  // Launcher Option "StayOnTop" (Default aus), vor dem ersten Anzeigen, damit das Fenster nicht neu erzeugt wird
  If IniPropStorage1.ReadBoolean('StayOnTop', false) Then FormStyle := fsStayOnTop;
  RestoreWindowBounds; // Nicht in Load_Atomic_Settings, das wird auch aus den Optionen heraus aufgerufen
  Load_Atomic_Settings;
{$IFDEF AUTOMODE}
  AutomodeData.State := AM_Idle;
{$ENDIF}
  Application.AddOnIdleHandler(@OnIdle);
  LogLeave(EnterID);
End;

Procedure TForm1.FormDestroy(Sender: TObject);
Var
  EnterID: Integer;
Begin
  EnterID := LogEnter('TForm1.FormDestroy');
  Application.RemoveOnModalEndHandler(@OnModalEnd);
  If OpenGLControl1.MakeCurrent Then Begin
    OpenGL_GraphikEngine_FinalizeShaderSystem;
    OpenGL_ShaderPrimitives_FinalizeShaderSystem;
  End;
  If assigned(Game) Then
    Game.free;
  Game := Nil;
  // Free Bass
  If Not Bass_Free Then
    showmessage('Unable to free Bass, Error code :' + inttostr(BASS_ErrorGetCode));
  SDL_Quit;
  LogLeave(EnterID);
  log('Max Stack depth: ' + IntToStr(MaxStackDepth), lldebug);
End;

Procedure TForm1.FormShow(Sender: TObject);
{$IFDEF AUTOMODE}
Var
  i: integer;
{$ENDIF}
Begin
  If Form1ShowOnce Then Begin
    Form1ShowOnce := false;
    Game.RegisterTCPConnection(LTCPComponent1);
    Game.RegisterUDPConnection(LUDPComponent1);
{$IFDEF AUTOMODE}
    If Paramcount <> 0 Then Begin
      For i := 1 To Paramcount Do Begin
        If (lowercase(ParamStrUTF8(i)) = '-d') Then Begin
          // Verbinden auf einen Lokalen Server
          AutomodeData.State := AM_StartClient;
          break;
        End;
      End;
    End;
{$ENDIF}
  End;
End;

Procedure TForm1.FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
Var
  Key: Word;
  EnterID: Integer;
Begin
  EnterID := LogEnter('TForm1.FormCloseQuery');

  // If NeedFormClose is already true, user has confirmed exit via menu/ESC
  // Allow the close to proceed normally
  If NeedFormClose Then Begin
    log('Shuting down (user confirmed exit).', llInfo);
    IniPropStorage1.WriteInteger('ProtocollVersion', ProtocollVersion);
    IniPropStorage1.WriteString('Version', Version);

    timer1.Enabled := false;
    Initialized := false;
    // Eine Evtl bestehende Verbindung Kappen, so lange die LCL und alles andere noch Lebt.
    Game.Disconnect;
    Game.OnIdle;
    LogLeave(EnterID);
    Exit; // Allow close to proceed
  End;

  // User clicked window close button - Do the same as when user presses ESC or selects Exit from menu
  log('Window close button clicked, showing confirmation dialog', llInfo);
  CanClose := false; // Prevent immediate close
  key := VK_ESCAPE;
  OpenGLControl1.OnKeyDown(OpenGLControl1, key, []);
  LogLeave(EnterID);
End;

Procedure TForm1.Timer1Timer(Sender: TObject);
Var
{$IFDEF DebuggMode}
  i: Cardinal;
  p: Pchar;
{$ENDIF}
  t: int64;
Begin
  If Initialized Then Begin
    inc(FPS_Counter);
    t := GetTickCount64();
    If LastFPSTime + 1000 <= t Then Begin
      LastFPSTime := t;
      LastFPS_Counter := FPS_Counter;
      FPS_Counter := 0;
    End;
    OpenGLControl1.Invalidate;
{$IFDEF DebuggMode}
    i := glGetError();
    If i <> 0 Then Begin
      Timer1.Enabled := false;
      p := gluErrorString(i);
      showmessage('OpenGL Error (' + inttostr(i) + ') occured.' + LineEnding + LineEnding +
        'OpenGL Message : "' + p + '"' + LineEnding + LineEnding +
        'Applikation will be terminated.');
      close;
    End;
{$ENDIF}
  End;
End;

Procedure TForm1.OnIdle(Sender: TObject; Var Done: Boolean);
Var
  i, port: Integer;
  msg, ip: String;
  host, join: Boolean;
  UserMessage: TUserMessages;
Begin
{$IFDEF AUTOMODE}
  Case AutomodeData.State Of
    AM_Idle: Begin
        // Nichts zu tun ..
      End;
    AM_StartClient: Begin
        If Initialized Then Begin
          AutomodeData.State := AM_Idle;
          Game.SwitchToScreen(sJoinNetwork);
          //          Atomic.SwitchToScreen(sHost);
          ConnectParamsHandled := true; // Wenn wir im Automode sind, werten wir -ip und -port nicht mehr aus!
        End;
      End;
  End;
{$ENDIF}
  // Erst wenn das Spiel fertig initialisiert ist, vorher würde SwitchToScreen nichts tun bzw. wieder ins Hauptmenü wechseln
  If (Not ConnectParamsHandled) And GameInitialized And Game.ReadyForParams Then Begin
    ConnectParamsHandled := true;
    (*
     * Im Falle, dass ein Spieler übers internet beitreten will, geht das typische UDP Suchen nicht
     * Dann übergibt er die Zieldaten via Paramstr und hat so auch seinen Spass ;)
     *)
    ip := '';
    port := 0;
    host := false;
    join := false;
    For i := 1 To ParamCount Do Begin
      If ParamStr(i) = '-ip' Then Begin
        ip := ParamStr(i + 1);
      End;
      If ParamStr(i) = '-port' Then Begin
        port := strtointdef(ParamStr(i + 1), 0);
      End;
      // -host: sofort ein Netzwerkspiel hosten, wie der Menüpunkt "Host" (Launcher: Strg + Launch)
      If lowercase(ParamStr(i)) = '-host' Then Begin
        host := true;
      End;
      // -join: sofort einem Netzwerkspiel beitreten, wie der Menüpunkt "Join network game" (Launcher: Shift + Launch)
      If lowercase(ParamStr(i)) = '-join' Then Begin
        join := true;
      End;
    End;
    If host Then Begin
      Game.SwitchToScreen(sHost);
    End
    Else If join Then Begin
      Game.SwitchToScreen(sJoinNetwork);
    End
    Else If (ip <> '') And (port > 0) Then Begin
      Game.JoinViaParams(ip, port);
    End;
  End;
  // Anzeigen der Usernachrichten, welche aus OpenGLControl.OnPaint kommen
  While Length(fUserMessages) <> 0 Do Begin
    // LogShow(fUserMessages[0].Msg, fUserMessages[0].WarnLevel); -- Das würde eine EndlosRekursion geben ...
    // Weiterleiten an den Logger
    log(fUserMessages[0].Msg, fUserMessages[0].WarnLevel);
    // Merken der Nachricht für die Anzeige nachher
    UserMessage := fUserMessages[0];
    msg := LogLevelToString(fUserMessages[0].WarnLevel) + ' : ' + fUserMessages[0].Msg;
    // Entfernen aus der Merkliste
    For i := 0 To high(fUserMessages) - 1 Do Begin
      fUserMessages[i] := fUserMessages[i + 1];
    End;
    setlength(fUserMessages, high(fUserMessages));
    // Anzeigen der Nachricht, wenn möglich direkt im Spiel
    If assigned(Game) And Game.MessageDialogReady Then Begin
      Game.ShowMessageDialog(UserMessage.Msg, UserMessage.WarnLevel);
    End
    Else Begin
      ShowMessage(msg); // Unter Windows ist das nicht Blockend, deswegen muss die Nachricht gelöscht werden bevor sie angezeigt wird
    End;
  End;
  (*
   * Wir haben nix zu tun, evtl wollen wir ja gerade einem Spiel beitreten, dann pingen wir mal ein bisschen rum ;)
   *)
  If assigned(game) Then
    Game.OnIdle;
End;

Procedure TForm1.Load_Atomic_Settings;
Var
  SectionBakup, s: String;
Begin
  // Read the Remote settings from "Launcher" Section
  SectionBakup := IniPropStorage1.IniSection;
  IniPropStorage1.IniSection := 'Launcher';
  Game.Settings.Router_IP := IniPropStorage1.ReadString('Router_IP', '127.0.0.1');
  Game.Settings.Router_Port := IniPropStorage1.ReadString('Router_Port', '5521');
  IniPropStorage1.IniSection := SectionBakup;
  // Default Settings..
  Game.settings.Proportional := IniPropStorage1.ReadBoolean('Proportional', true);
  Game.Settings.VolumeValue := IniPropStorage1.ReadInteger('Volume', 10000);
  Game.Settings.TeamPlay := IniPropStorage1.ReadBoolean('TeamPlay', false);
  Game.Settings.RandomStart := IniPropStorage1.ReadBoolean('RandomStart', true);
  Game.Settings.NodeName := IniPropStorage1.ReadString('NodeName', 'Wasteland Blaster');
  Case IniPropStorage1.ReadInteger('Conveyorspeed', 1) Of
    0: Game.Settings.ConveyorSpeed := csSlow;
    1: Game.Settings.ConveyorSpeed := csMiddle;
    2: Game.Settings.ConveyorSpeed := csFast;
  Else
    Game.Settings.ConveyorSpeed := csMiddle;
  End;
  Game.Settings.SchemeFile := IniPropStorage1.ReadString('SchemeFile', 'BASIC.SCH');
  // Gibt es das Scheme nicht (z.B. nur generierte Schemes, die haben kein BASIC.SCH), dann BASIC.SCH oder das erste vorhandene
  s := ResolveSchemeFile(Game.Settings.SchemeFile);
  If s <> Game.Settings.SchemeFile Then Begin
    log('Scheme "' + Game.Settings.SchemeFile + '" not found, using "' + s + '"', llWarning);
    Game.Settings.SchemeFile := s;
  End;
  Game.Settings.PlayTime := IniPropStorage1.ReadInteger('PlayTime', 2 * 60 + 30);
  Game.Settings.LostPlayersRevertToAI := IniPropStorage1.ReadBoolean('LostPlayersRevertToAI', false);
  Game.Settings.PlaySounds := IniPropStorage1.ReadBoolean('PlaySounds', true);
  Game.Settings.PlaySoundEffects := IniPropStorage1.ReadBoolean('PlaySoundEffects', true);
  Game.Settings.Keys[ks0] := AtomicDefaultKeys(ks0);
  Game.Settings.Keys[ks0].UseSDL2 := IniPropStorage1.ReadBoolean('UseSDL', Game.Settings.Keys[ks0].UseSDL2);
  Game.Settings.Keys[ks0].KeyUp := IniPropStorage1.ReadInteger('KeyUp', Game.Settings.Keys[ks0].KeyUp);
  Game.Settings.Keys[ks0].KeyDown := IniPropStorage1.ReadInteger('KeyDown', Game.Settings.Keys[ks0].KeyDown);
  Game.Settings.Keys[ks0].KeyLeft := IniPropStorage1.ReadInteger('KeyLeft', Game.Settings.Keys[ks0].KeyLeft);
  Game.Settings.Keys[ks0].KeyRight := IniPropStorage1.ReadInteger('KeyRight', Game.Settings.Keys[ks0].KeyRight);
  Game.Settings.Keys[ks0].KeyPrimary := IniPropStorage1.ReadInteger('KeyPrimary', Game.Settings.Keys[ks0].KeyPrimary);
  Game.Settings.Keys[ks0].KeySecondary := IniPropStorage1.ReadInteger('KeySecondary', Game.Settings.Keys[ks0].KeySecondary);
  If Game.Settings.Keys[ks0].UseSDL2 Then Begin
    Game.Settings.Keys[ks0].Name := IniPropStorage1.ReadString('SDL_Name', Game.Settings.Keys[ks0].Name);
    Game.Settings.Keys[ks0].NameIndex := IniPropStorage1.readInteger('SDL_NameIndex', Game.Settings.Keys[ks0].NameIndex);
    Game.Settings.Keys[ks0].IsGameController := IniPropStorage1.ReadBoolean('SDL_IsGameController', Game.Settings.Keys[ks0].IsGameController);
    Game.Settings.Keys[ks0].ButtonIndex[0] := IniPropStorage1.readInteger('SDL_First', Game.Settings.Keys[ks0].ButtonIndex[0]);
    Game.Settings.Keys[ks0].ButtonsIdle[0] := IniPropStorage1.ReadBoolean('SDL_FirstIdle', Game.Settings.Keys[ks0].ButtonsIdle[0]);
    Game.Settings.Keys[ks0].ButtonIndex[1] := IniPropStorage1.readInteger('SDL_Second', Game.Settings.Keys[ks0].ButtonIndex[1]);
    Game.Settings.Keys[ks0].ButtonsIdle[1] := IniPropStorage1.ReadBoolean('SDL_SecondIdle', Game.Settings.Keys[ks0].ButtonsIdle[1]);
    Game.Settings.Keys[ks0].AchsisIndex[0] := IniPropStorage1.readInteger('SDL_UpDown', Game.Settings.Keys[ks0].AchsisIndex[0]);
    Game.Settings.Keys[ks0].AchsisIdle[0] := IniPropStorage1.readInteger('SDL_UpDownIdle', Game.Settings.Keys[ks0].AchsisIdle[0]);
    Game.Settings.Keys[ks0].AchsisDirection[0] := IniPropStorage1.readInteger('SDL_UpDownDirection', Game.Settings.Keys[ks0].AchsisDirection[0]);
    Game.Settings.Keys[ks0].AchsisIndex[1] := IniPropStorage1.readInteger('SDL_LeftRight', Game.Settings.Keys[ks0].AchsisIndex[1]);
    Game.Settings.Keys[ks0].AchsisIdle[1] := IniPropStorage1.readInteger('SDL_LeftRightIdle', Game.Settings.Keys[ks0].AchsisIdle[1]);
    Game.Settings.Keys[ks0].AchsisDirection[1] := IniPropStorage1.readInteger('SDL_LeftRightDirection', Game.Settings.Keys[ks0].AchsisDirection[1]);
    Game.Settings.Keys[ks0].UseAnalogStick := IniPropStorage1.ReadBoolean('SDL_AnalogStick', Game.Settings.Keys[ks0].UseAnalogStick);
    Game.Settings.Keys[ks0].UseHat := IniPropStorage1.ReadBoolean('SDL_Hat', Game.Settings.Keys[ks0].UseHat);
    Game.Settings.Keys[ks0].UseHysteresis := IniPropStorage1.ReadBoolean('SDL_Hysteresis', Game.Settings.Keys[ks0].UseHysteresis);
    Game.Settings.Keys[ks0].UseDominantAxis := IniPropStorage1.ReadBoolean('SDL_DominantAxis', Game.Settings.Keys[ks0].UseDominantAxis);
    Game.Settings.Keys[ks0].MappingVersion := IniPropStorage1.ReadInteger('SDL_MappingVersion', Game.Settings.Keys[ks0].MappingVersion);
  End;
  Game.Settings.Keys[ks1] := AtomicDefaultKeys(ks1);
  Game.Settings.Keys[ks1].UseSDL2 := IniPropStorage1.ReadBoolean('UseSDL2', Game.Settings.Keys[ks1].UseSDL2);
  Game.Settings.Keys[ks1].KeyUp := IniPropStorage1.ReadInteger('KeyUp2', Game.Settings.Keys[ks1].KeyUp);
  Game.Settings.Keys[ks1].KeyDown := IniPropStorage1.ReadInteger('KeyDown2', Game.Settings.Keys[ks1].KeyDown);
  Game.Settings.Keys[ks1].KeyLeft := IniPropStorage1.ReadInteger('KeyLeft2', Game.Settings.Keys[ks1].KeyLeft);
  Game.Settings.Keys[ks1].KeyRight := IniPropStorage1.ReadInteger('KeyRight2', Game.Settings.Keys[ks1].KeyRight);
  Game.Settings.Keys[ks1].KeyPrimary := IniPropStorage1.ReadInteger('KeyPrimary2', Game.Settings.Keys[ks1].KeyPrimary);
  Game.Settings.Keys[ks1].KeySecondary := IniPropStorage1.ReadInteger('KeySecondary2', Game.Settings.Keys[ks1].KeySecondary);
  If Game.Settings.Keys[ks1].UseSDL2 Then Begin
    Game.Settings.Keys[ks1].Name := IniPropStorage1.ReadString('SDL_Name2', Game.Settings.Keys[ks1].Name);
    Game.Settings.Keys[ks1].NameIndex := IniPropStorage1.readInteger('SDL_NameIndex2', Game.Settings.Keys[ks1].NameIndex);
    Game.Settings.Keys[ks1].IsGameController := IniPropStorage1.ReadBoolean('SDL_IsGameController2', Game.Settings.Keys[ks1].IsGameController);
    Game.Settings.Keys[ks1].ButtonIndex[0] := IniPropStorage1.readInteger('SDL_First2', Game.Settings.Keys[ks1].ButtonIndex[0]);
    Game.Settings.Keys[ks1].ButtonsIdle[0] := IniPropStorage1.ReadBoolean('SDL_FirstIdle2', Game.Settings.Keys[ks1].ButtonsIdle[0]);
    Game.Settings.Keys[ks1].ButtonIndex[1] := IniPropStorage1.readInteger('SDL_Second2', Game.Settings.Keys[ks1].ButtonIndex[1]);
    Game.Settings.Keys[ks1].ButtonsIdle[1] := IniPropStorage1.ReadBoolean('SDL_SecondIdle2', Game.Settings.Keys[ks1].ButtonsIdle[1]);
    Game.Settings.Keys[ks1].AchsisIndex[0] := IniPropStorage1.readInteger('SDL_UpDown2', Game.Settings.Keys[ks1].AchsisIndex[0]);
    Game.Settings.Keys[ks1].AchsisIdle[0] := IniPropStorage1.readInteger('SDL_UpDownIdle2', Game.Settings.Keys[ks1].AchsisIdle[0]);
    Game.Settings.Keys[ks1].AchsisDirection[0] := IniPropStorage1.readInteger('SDL_UpDownDirection2', Game.Settings.Keys[ks1].AchsisDirection[0]);
    Game.Settings.Keys[ks1].AchsisIndex[1] := IniPropStorage1.readInteger('SDL_LeftRight2', Game.Settings.Keys[ks1].AchsisIndex[1]);
    Game.Settings.Keys[ks1].AchsisIdle[1] := IniPropStorage1.readInteger('SDL_LeftRightIdle2', Game.Settings.Keys[ks1].AchsisIdle[1]);
    Game.Settings.Keys[ks1].AchsisDirection[1] := IniPropStorage1.readInteger('SDL_LeftRightDirection2', Game.Settings.Keys[ks1].AchsisDirection[1]);
    Game.Settings.Keys[ks1].UseAnalogStick := IniPropStorage1.ReadBoolean('SDL_AnalogStick2', Game.Settings.Keys[ks1].UseAnalogStick);
    Game.Settings.Keys[ks1].UseHat := IniPropStorage1.ReadBoolean('SDL_Hat2', Game.Settings.Keys[ks1].UseHat);
    Game.Settings.Keys[ks1].UseHysteresis := IniPropStorage1.ReadBoolean('SDL_Hysteresis2', Game.Settings.Keys[ks1].UseHysteresis);
    Game.Settings.Keys[ks1].UseDominantAxis := IniPropStorage1.ReadBoolean('SDL_DominantAxis2', Game.Settings.Keys[ks1].UseDominantAxis);
    Game.Settings.Keys[ks1].MappingVersion := IniPropStorage1.ReadInteger('SDL_MappingVersion2', Game.Settings.Keys[ks1].MappingVersion);
  End;
  Game.Settings.ShowFPS := IniPropStorage1.ReadBoolean('ShowFPS', false);
  Game.Settings.CheckForUpdates := IniPropStorage1.ReadBoolean('CheckForUpdates', true);
  Game.Settings.LastPlayedField := IniPropStorage1.ReadString('LastPlayedField', '');
  Game.Settings.LastPlayedFieldHash := StrToQWordDef(IniPropStorage1.ReadString('LastPlayedFieldHash', ''), 0); // Wird vorzeichenlos gespeichert, StrToInt64Def lieferte für die Hälfte der Karten 0
  Game.Settings.LastWinsToWinMatch := IniPropStorage1.ReadInteger('LastWinsToWinMatch', 3);

  Game.Settings.Port := IniPropStorage1.ReadInteger('Port', TCPDefaultPort);

  Game.Settings.Fullscreen := IniPropStorage1.ReadBoolean('Fullscreen', false);
  If Game.Settings.Fullscreen Then Begin
{$IFDEF Windows}
    SetFullScreen(True);
{$ENDIF}
  End;
  If (Game.Settings.Keys[ks0].UseSDL2 Or Game.Settings.Keys[ks1].UseSDL2) Then Begin
    SDL_Init;
    SDL_CreateSticks(Game.settings.Keys);
  End
  Else Begin
    SDL_Quit;
  End;
End;

Procedure TForm1.IniPropStorage1SavingProperties(Sender: TObject);
Var
  SectionBakup: String;
Begin
  // Read the Remote settings from "Launcher" Section
  SectionBakup := IniPropStorage1.IniSection;
  IniPropStorage1.IniSection := 'Launcher';
  IniPropStorage1.WriteString('Router_IP', Game.Settings.Router_IP);
  IniPropStorage1.WriteString('Router_Port', Game.Settings.Router_Port);
  IniPropStorage1.IniSection := SectionBakup;
  // Default Settings..
  IniPropStorage1.WriteBoolean('Proportional', Game.settings.Proportional);
  IniPropStorage1.WriteInteger('Volume', Game.Settings.VolumeValue);
  IniPropStorage1.WriteBoolean('TeamPlay', Game.Settings.TeamPlay);
  IniPropStorage1.WriteBoolean('RandomStart', Game.Settings.RandomStart);
  IniPropStorage1.WriteString('NodeName', Game.Settings.NodeName);
  Case Game.Settings.ConveyorSpeed Of
    csSlow: IniPropStorage1.WriteInteger('Conveyorspeed', 0);
    csMiddle: IniPropStorage1.WriteInteger('Conveyorspeed', 1);
    csFast: IniPropStorage1.WriteInteger('Conveyorspeed', 2);
  End;
  // Game.Settings.ConveyorSpeed // TODO: Einstellbar machen
  IniPropStorage1.WriteString('SchemeFile', Game.Settings.SchemeFile);
  IniPropStorage1.WriteInteger('PlayTime', Game.Settings.PlayTime);
  IniPropStorage1.WriteBoolean('LostPlayersRevertToAI', Game.Settings.LostPlayersRevertToAI);
  IniPropStorage1.WriteBoolean('PlaySounds', Game.Settings.PlaySounds);
  IniPropStorage1.WriteBoolean('PlaySoundEffects', Game.Settings.PlaySoundEffects);
  IniPropStorage1.WriteInteger('KeyUp', Game.Settings.Keys[ks0].KeyUp);
  IniPropStorage1.WriteInteger('KeyDown', Game.Settings.Keys[ks0].KeyDown);
  IniPropStorage1.WriteInteger('KeyLeft', Game.Settings.Keys[ks0].KeyLeft);
  IniPropStorage1.WriteInteger('KeyRight', Game.Settings.Keys[ks0].KeyRight);
  IniPropStorage1.WriteInteger('KeyPrimary', Game.Settings.Keys[ks0].KeyPrimary);
  IniPropStorage1.WriteInteger('KeySecondary', Game.Settings.Keys[ks0].KeySecondary);
  IniPropStorage1.WriteBoolean('UseSDL', Game.Settings.Keys[ks0].UseSDL2);
  IniPropStorage1.WriteString('SDL_Name', Game.Settings.Keys[ks0].Name);
  IniPropStorage1.WriteInteger('SDL_NameIndex', Game.Settings.Keys[ks0].NameIndex);
  IniPropStorage1.WriteBoolean('SDL_IsGameController', Game.Settings.Keys[ks0].IsGameController);
  IniPropStorage1.WriteInteger('SDL_First', Game.Settings.Keys[ks0].ButtonIndex[0]);
  IniPropStorage1.WriteBoolean('SDL_FirstIdle', Game.Settings.Keys[ks0].ButtonsIdle[0]);
  IniPropStorage1.WriteInteger('SDL_Second', Game.Settings.Keys[ks0].ButtonIndex[1]);
  IniPropStorage1.WriteBoolean('SDL_SecondIdle', Game.Settings.Keys[ks0].ButtonsIdle[1]);
  IniPropStorage1.WriteInteger('SDL_UpDown', Game.Settings.Keys[ks0].AchsisIndex[0]);
  IniPropStorage1.WriteInteger('SDL_UpDownIdle', Game.Settings.Keys[ks0].AchsisIdle[0]);
  IniPropStorage1.WriteInteger('SDL_UpDownDirection', Game.Settings.Keys[ks0].AchsisDirection[0]);
  IniPropStorage1.WriteInteger('SDL_LeftRight', Game.Settings.Keys[ks0].AchsisIndex[1]);
  IniPropStorage1.WriteInteger('SDL_LeftRightIdle', Game.Settings.Keys[ks0].AchsisIdle[1]);
  IniPropStorage1.WriteInteger('SDL_LeftRightDirection', Game.Settings.Keys[ks0].AchsisDirection[1]);
  IniPropStorage1.WriteBoolean('SDL_AnalogStick', Game.Settings.Keys[ks0].UseAnalogStick);
  IniPropStorage1.WriteBoolean('SDL_Hat', Game.Settings.Keys[ks0].UseHat);
  IniPropStorage1.WriteBoolean('SDL_Hysteresis', Game.Settings.Keys[ks0].UseHysteresis);
  IniPropStorage1.WriteBoolean('SDL_DominantAxis', Game.Settings.Keys[ks0].UseDominantAxis);
  IniPropStorage1.WriteInteger('SDL_MappingVersion', Game.Settings.Keys[ks0].MappingVersion);

  IniPropStorage1.WriteInteger('KeyUp2', Game.Settings.Keys[ks1].KeyUp);
  IniPropStorage1.WriteInteger('KeyDown2', Game.Settings.Keys[ks1].KeyDown);
  IniPropStorage1.WriteInteger('KeyLeft2', Game.Settings.Keys[ks1].KeyLeft);
  IniPropStorage1.WriteInteger('KeyRight2', Game.Settings.Keys[ks1].KeyRight);
  IniPropStorage1.WriteInteger('KeyPrimary2', Game.Settings.Keys[ks1].KeyPrimary);
  IniPropStorage1.WriteInteger('KeySecondary2', Game.Settings.Keys[ks1].KeySecondary);
  IniPropStorage1.WriteBoolean('UseSDL2', Game.Settings.Keys[ks1].UseSDL2);
  IniPropStorage1.WriteString('SDL_Name2', Game.Settings.Keys[ks1].Name);
  IniPropStorage1.WriteInteger('SDL_NameIndex2', Game.Settings.Keys[ks1].NameIndex);
  IniPropStorage1.WriteBoolean('SDL_IsGameController2', Game.Settings.Keys[ks1].IsGameController);
  IniPropStorage1.WriteInteger('SDL_First2', Game.Settings.Keys[ks1].ButtonIndex[0]);
  IniPropStorage1.WriteBoolean('SDL_FirstIdle2', Game.Settings.Keys[ks1].ButtonsIdle[0]);
  IniPropStorage1.WriteInteger('SDL_Second2', Game.Settings.Keys[ks1].ButtonIndex[1]);
  IniPropStorage1.WriteBoolean('SDL_SecondIdle2', Game.Settings.Keys[ks1].ButtonsIdle[1]);
  IniPropStorage1.WriteInteger('SDL_UpDown2', Game.Settings.Keys[ks1].AchsisIndex[0]);
  IniPropStorage1.WriteInteger('SDL_UpDownIdle2', Game.Settings.Keys[ks1].AchsisIdle[0]);
  IniPropStorage1.WriteInteger('SDL_UpDownDirection2', Game.Settings.Keys[ks1].AchsisDirection[0]);
  IniPropStorage1.WriteInteger('SDL_LeftRight2', Game.Settings.Keys[ks1].AchsisIndex[1]);
  IniPropStorage1.WriteInteger('SDL_LeftRightIdle2', Game.Settings.Keys[ks1].AchsisIdle[1]);
  IniPropStorage1.WriteInteger('SDL_LeftRightDirection2', Game.Settings.Keys[ks1].AchsisDirection[1]);
  IniPropStorage1.WriteBoolean('SDL_AnalogStick2', Game.Settings.Keys[ks1].UseAnalogStick);
  IniPropStorage1.WriteBoolean('SDL_Hat2', Game.Settings.Keys[ks1].UseHat);
  IniPropStorage1.WriteBoolean('SDL_Hysteresis2', Game.Settings.Keys[ks1].UseHysteresis);
  IniPropStorage1.WriteBoolean('SDL_DominantAxis2', Game.Settings.Keys[ks1].UseDominantAxis);
  IniPropStorage1.WriteInteger('SDL_MappingVersion2', Game.Settings.Keys[ks1].MappingVersion);

  IniPropStorage1.WriteBoolean('ShowFPS', Game.Settings.ShowFPS);
  IniPropStorage1.WriteBoolean('CheckForUpdates', Game.Settings.CheckForUpdates);
  IniPropStorage1.WriteString('LastPlayedField', Game.Settings.LastPlayedField);
  IniPropStorage1.WriteString('LastPlayedFieldHash', inttostr(Game.Settings.LastPlayedFieldHash));
  IniPropStorage1.WriteInteger('LastWinsToWinMatch', Game.Settings.LastWinsToWinMatch);

  IniPropStorage1.WriteInteger('Port', Game.Settings.Port);
  IniPropStorage1.WriteBoolean('Fullscreen', Game.Settings.Fullscreen);
  // Ist die Option aus, bleiben die alten Werte stehen und werden beim Start nicht gelesen
  If fRememberWindow Then Begin
    // Restored* sind die Bounds des normalen Fensters, auch wenn es gerade maximiert oder im Vollbild ist
    IniPropStorage1.WriteInteger('WindowLeft', RestoredLeft);
    IniPropStorage1.WriteInteger('WindowTop', RestoredTop);
    IniPropStorage1.WriteInteger('WindowWidth', RestoredWidth);
    IniPropStorage1.WriteInteger('WindowHeight', RestoredHeight);
    IniPropStorage1.WriteBoolean('WindowMaximized', (WindowState = wsMaximized) And Not Game.Settings.Fullscreen);
  End;
End;

Procedure TForm1.RestoreWindowBounds;
Const
  MinVisibleX = 100; // So viel von der Titelleiste muss auf einem Monitor liegen, damit man das Fenster noch greifen kann
  MinVisibleY = 20;
Var
  l, t, w, h, i: Integer;
  TitleBar, Overlap: TRect;
  OnScreen: Boolean;
Begin
  (*
   * Ohne die Option (oder wenn das Fenster auf keinem Monitor mehr zu sehen wäre, z.B. weil ein Monitor
   * abgesteckt wurde) startet das Fenster wie bisher mit 640x480 in der Bildschirmmitte.
   *)
  fRememberWindow := IniPropStorage1.ReadBoolean('RememberWindow', true);
  If Not fRememberWindow Then exit;
  l := IniPropStorage1.ReadInteger('WindowLeft', 0);
  t := IniPropStorage1.ReadInteger('WindowTop', 0);
  w := IniPropStorage1.ReadInteger('WindowWidth', 0);
  h := IniPropStorage1.ReadInteger('WindowHeight', 0);
  If (w <= 0) Or (h <= 0) Then exit; // Noch nie gespeichert
  TitleBar := Types.Rect(l, t, l + w, t + 30);
  OnScreen := false;
  For i := 0 To Screen.MonitorCount - 1 Do Begin
    If Types.IntersectRect(Overlap, TitleBar, Screen.Monitors[i].WorkareaRect) And
      (Overlap.Width >= MinVisibleX) And (Overlap.Height >= MinVisibleY) Then Begin
      OnScreen := true;
      break;
    End;
  End;
  If Not OnScreen Then exit;
  Position := poDesigned;
  SetBounds(l, t, w, h);
  If IniPropStorage1.ReadBoolean('WindowMaximized', false) Then Begin
    WindowState := wsMaximized;
  End;
End;

{$IFDEF Windows}

Procedure TForm1.SetWindowFrame(FrameVisible: Boolean);
Const
  FrameBits = WS_CAPTION Or WS_THICKFRAME Or WS_SYSMENU Or WS_MINIMIZEBOX Or WS_MAXIMIZEBOX;
Var
  Style: PtrInt;
Begin
  (*
   * Die LCL kennt unter Windows kein wsFullScreen (wird zu Maximiert), deshalb wird für den Vollbild Modus
   * der Rahmen über den Fensterstil entfernt. BorderStyle := bsNone ginge auch, erzeugt das Fenster
   * (und damit den OpenGL Kontext) aber neu und wurde beim Zurück in den Fenster Modus nie wieder gesetzt.
   *)
  If FrameVisible = Not fFrameHidden Then exit;
  Style := GetWindowLongPtr(Handle, GWL_STYLE);
  If FrameVisible Then Begin
    Style := (Style And Not PtrInt(WS_POPUP)) Or fFrameStyle;
  End
  Else Begin
    fFrameStyle := Style And PtrInt(FrameBits);
    Style := (Style And Not PtrInt(FrameBits)) Or PtrInt(WS_POPUP);
  End;
  fFrameHidden := Not FrameVisible;
  SetWindowLongPtr(Handle, GWL_STYLE, Style);
  SetWindowPos(Handle, 0, 0, 0, 0, 0, SWP_FRAMECHANGED Or SWP_NOMOVE Or SWP_NOSIZE Or SWP_NOZORDER Or SWP_NOACTIVATE);
End;
{$ENDIF}

Procedure TForm1.SetFullScreen(Value: Boolean);
Begin
  (*
   * Beim Verlassen zuerst merken: Das Ändern von WindowState löst (je nach Widgetset sofort) FormResize aus, das mit dem alten
   * fWishFullscreen = true das Fenster gleich wieder auf Vollbild stellte. Das Verlassen des Vollbilds brauchte dann mehrere Versuche.
   *)
  If Not value Then fWishFullscreen := false;
  If value Then Begin
{$IFDEF Windows}
    If WindowState = wsMaximized Then WindowState := wsNormal; // Sonst bleibt ein vorher maximiertes Fenster auf die Arbeitsfläche begrenzt
    SetWindowFrame(false);
    WindowState := wsMaximized;
{$ELSE}
    WindowState := wsFullScreen;
{$ENDIF}
  End
  Else Begin
    WindowState := wsNormal;
{$IFDEF Windows}
    SetWindowFrame(true);
{$ENDIF}
  End;
  Game.Settings.Fullscreen := value;
  fWishFullscreen := value;
End;

Procedure TForm1.OpenGLControl1KeyDown(Sender: TObject; Var Key: Word;
  Shift: TShiftState);
Begin
  // Für Windows noch nicht optimal, ..
  // Siehe auch: https://www.lazarusforum.de/viewtopic.php?f=9&t=14831
  If (key = 13) And (ssAlt In Shift) Then Begin
    SetFullScreen(Not fWishFullscreen);
  End;
End;

Procedure TForm1.FormResize(Sender: TObject);
Begin
  (*
   * Solange ein modaler Dialog (Name, Schema, Tasten, Port, ...) offen ist, nicht ins Vollbild zurück zwingen:
   * Der Dialog hat den Fokus, der Fenstermanager nimmt dem Spielfenster dabei ggf. das Vollbild oder legt es nach hinten,
   * das Zurückzwingen holt es wieder vor den Dialog und so weiter. Unter Windows flackerte das Bild,
   * unter Linux ist das der Verdacht für den Absturz. Danach stellt OnModalEnd das Vollbild wieder her.
   *)
  If fWishFullscreen And (Application.ModalLevel = 0) Then Begin
    WindowState := wsFullScreen;
  End;
End;

Procedure TForm1.OnModalEnd(Sender: TObject);
Begin
  If fWishFullscreen And (WindowState <> wsFullScreen) Then Begin
    WindowState := wsFullScreen;
  End;
End;

Function TForm1.GetWorkDir(Out Directory: String): Boolean;
Begin
  (*
   * Das Spiel braucht bisher kein "eigenes" Verzeichnis
   *)
  Directory := IncludeTrailingPathDelimiter(GetTempDir(false)) + 'FPC_Atomic';
  result := ForceDirectoriesUTF8(Directory);
End;

Procedure TForm1.HideCursor(Sender: TObject);
Begin
  Cursor := crNone;
  OpenGLControl1.Cursor := crNone;
End;

Procedure TForm1.ShowCursor(Sender: TObject);
Begin
  Cursor := crDefault;
  OpenGLControl1.Cursor := crDefault;
End;

Procedure TForm1.SetupFrame;
Begin
  glEnable(GL_DEPTH_TEST); // Tiefentest
  glDepthFunc(gl_less);
  glBlendFunc(gl_one, GL_ONE_MINUS_SRC_ALPHA); // Sorgt dafür, dass Voll Transparente Pixel nicht in den Tiefenpuffer Schreiben.

End;

Procedure TForm1.AddUserMessage(Msg: String; WarnLevel: TLogLevel);
Begin
  setlength(fUserMessages, length(fUserMessages) + 1);
  fUserMessages[high(fUserMessages)].Msg := Msg;
  fUserMessages[high(fUserMessages)].WarnLevel := WarnLevel;
End;

End.


(******************************************************************************)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* This file is part of FPC_Atomic                                            *)
(*                                                                            *)
(*  See the file license.md, located under:                                   *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(******************************************************************************)
Unit uatomic_server;

{$MODE ObjFPC}{$H+}

{$I ../client/globaldefines.inc}

Interface

Uses
  Classes, SysUtils, Lnet, crt,
  uChunkmanager, uatomic_common, uatomic_messages, uatomic_field, uai_types,
  uatomic_statistics;

Type

  TGameState = (
    gsWaitForPlayersToConnect // Wir warten auf Spieler die Mit Spielen wollen
    , gsPlayerSetup // Die Spieler wollen ihre Farben Editieren
    , gsMapSetup // Die Spieler wollen die Eigenschaften der Karte Editieren
    , gsPlaying // Die Spieler Spielen auf der Karte
    , gsShowHighscore // Anzeige der Highscores
    );

  TUidInfos = Record
    Uid: Integer;
    Fields: TFieldHashNameList;
  End;

  tFrameLog = Record
    TimeStamp: QWord;
    AccumulatedSize: uint64;
    Count: integer;
  End;

  { TServer }

  TServer = Class
  private
    fKickAllPlayer: boolean; // If True, the server kicks every player during the next "Idle"
    fVictoryShown: Boolean; // Das Match ist zu Ende und gebucht, weitere miStartGame (z.B. Tastenwiederholung) werden ignoriert
    fServerID: String; // Kennung dieses Servers (stats.txt [Server] ID), damit die Clients ihre Kopie der Statistik zuordnen können
    fAliveMs: Array[0..length(PlayerColors) - 1] Of Integer; // Wie lange jeder Spieler in der aktuellen Runde gelebt hat (Statistik Spielzeit)
    fFrameLog: tFrameLog;
    fStatistik: TGameStatistik;
    fPlayerStatistics: TPlayerStatisticEngine;
    fRandomMap: Boolean;
    fLastHeartbeatTimestamp: int64; // Der Zeitpunkt an welchen der Letzte Heartbeat versendet wird
    fPlayingTimeasc: int64; // Zeit in ms die die runde schon läuft
    fPlayingTimedesc: int64; // Zeit in ms die die Runde noch läuft

    fpausing: Boolean;
    fSyncPause: Boolean;
    foldpausevalue: Boolean;
    fPauseTimestamp: int64; // Der Zeitpunkt, an dem eine Pause gestartet wurde
    FLastFrameTimestamp: int64; // Zeitpunkt an dem das Letzte "Frame" Berechnet wurde
    fLastClientUpdateTimestamp: int64; // Zeitpunkt an dem zuletzt alle Clients Aktualisiert wurden

    fSettings: TAtomicSettings;
    fModSettings: TModSettings; // Die Optionalen Mods, kommen vom Master (miUpdateModSettings), ohne sind alle aus
    fRoundTimeMs: Integer; // Zeit in ms seit Rundenbeginn (für Teleporter und offene Grenzen)
    fFields: Array Of TAtomicField;
    fConnectedClientCount: integer; // Anzahl der Tatsächlich verbundenen Clients, wird bestimmt bei HandleSwitchToPlayerSetup und ist immer <= GetActivePlayerCount()
    fActualField: TAtomicField; // Das Feld, welches für dieses Match Aktiv ist, Wird mittels miUpdateFieldSetup gesetzt

    fUDP: TLUdp; // Zum Empfangen und Senden der Aktiven Server Verbindungen
    fTCP: TLTcp; // Die L-Net TCP Komponente
    fChunkManager: TChunkManager; // Der Chunkmanager zum senden der Daten
    fTCPPort: integer; // Der Port auf welchem wir den Chunkmanager gestaret haben (für die UDP-Broadcaster)
    factive: Boolean; // True, so lange clients verbunden sind
    fLastActiveTickTimestamp: Int64; // Zum Bestimmen ob der Server sich automatisch beenden soll, wenn Keine Spieler mehr aktiv sind.

    fGameState: TGameState;
    fAutotimeout: integer;
    fPLayer: TPlayers;
    fUidInfos: Array Of TUidInfos; // Informationen die am Spieler hängen aber nicht an den Positionen ..
    fHuntedIndex: integer; // Spielmodus Hunter: Index des Gejagten, -1 = keiner

    Procedure OnAccept(aSocket: TLSocket);
    Procedure OnDisconnect(aSocket: TLSocket);
    Procedure OnError(Const msg: String; aSocket: TLSocket);

    Procedure OnUDPReceiveEvent(aSocket: TLSocket);
    Procedure OnUDPError(Const msg: String; aSocket: TLSocket);
    Procedure OnUDPDisconnect(aSocket: TLSocket);

    Procedure OnReceivedChunk(Sender: TObject; Const Chunk: TChunk);
    Procedure ResetFieldAvailabe();
    Function SendChunk(UserDefinedID: Integer; Data: TStream; UID: integer): Boolean;
    Procedure SendSplashMessage(msg: String; TargetUID: integer);
    Procedure SendSettings();

    Procedure HandleRequestUserLogin(Const Stream: TStream; UID: integer);
    Procedure HandleSwitchToPlayerSetup;
    Procedure HandleSwitchToMapProperties(UID: Integer);
    Procedure HandleStartGame();
    Function PowersFromScheme(Const Scheme: TScheme): TAtomicPowers; // Die Fähigkeiten, mit denen ein Spieler laut Scheme startet
    Procedure HandleStartRound();
    Procedure HandleTogglePause();
    Procedure HandleShowVictory();
    Procedure HandlePlayerGetsPowerUp(Var Player: TPlayer; PlayerIndex: integer;
      PowerUp: TPowerUps);
    Procedure HandlePlaySoundEffect(PlayerIndex: integer; Effect: TSoundEffect);
    Procedure HandleStatisticCallback(StatSelector: TStatSelector; Value: uint64 = 1);
    Procedure HandleBombLanded(x, y: integer);
    Function HandlePlayerHit(PlayerIndex: integer): Boolean;
    Function HandlePlayerPunch(PlayerIndex, x, y: integer): Boolean;
    Procedure HandleGhostRevive(GhostIndex: integer);
    Procedure RespawnPlayer(Index: integer; Position: TPoint; InvulnMs: integer); // Holt einen Toten (oder Geist) mit den Werten des Schemes auf Position zurück ins Spiel
    Procedure SetPlayerPowers(Index: integer; Const NewPowers: TAtomicPowers); // Setzt neue Powers, die gerade liegenden Bomben des Spielers bleiben dabei "verbraucht"
    Function HunterActive(): Boolean; // True, wenn der Spielmodus Hunter gespielt wird (im Team play nie)
    Function HunterRespawnActive(): Boolean; // True, Spielmodus Hunter mit Respawn (dann ohne Hurry)
    Function HuntedImmune(PlayerIndex: integer): Boolean; // True, wenn PlayerIndex der Gejagte ist und nicht krank werden kann (HuntedNoDiseases)
    Function PickRandomHunted(Exclude: integer): integer; // Ein zufälliger lebender Spieler außer Exclude, -1 = keiner
    Function PickStartHunted(): integer; // Der Gejagte zu Rundenbeginn gemäß HuntedStart
    Procedure SetHunted(NewIndex: integer);
    Procedure HandlePlayerKilled(Victim, Killer: integer);
    Procedure HandleHunter(); // Spielmodus Hunter, pro Frame: Respawn und Zeit als Gejagter
    Procedure MakeGhost(PlayerIndex: integer);
    Procedure SendFlash(PlayerIndex, Intensity, DurationMs, FadeMs: integer);
    Procedure HandleWhiteBomb(PlayerIndex: integer);
    Procedure HandleFlameThrowers();
    Procedure HandleGhosts();

    Procedure HandleLoadSettings(Const Stream: TStream);
    Procedure HandleChangePlayerKey(PlayerIndex, Direction: Integer; PlayerName: String; UID: Integer);
    Procedure HandleSwitchToWaitForPlayersToConnect;
    Procedure HandleUpdateFieldSetup(Const Stream: TStream; Uid: integer);
    Procedure HandleReceiveHeartBeat(p: integer; t: int64);
    Procedure HandleClientKeyEvent(Const Stream: TStream; Uid: integer);

    Procedure RefreshAllPlayerStats(Uid: integer);
    Procedure PlayerLeaves(PlayerUid: integer);
    Function IsLoggedIn(Uid: integer): Boolean; // True, if the socket with this uid has logged in successfully (has an entry in fUidInfos)
    Function GetActivePlayerCount(): Integer; // Ermittelt alle Spieler, derren UID <> NoPlayer ist !
    Procedure EvalFieldHashList(Const List: TFieldHashNameList; SendToMaster: Boolean);

    Procedure CheckSynchrons;
    Procedure KickSilentPlayers; // A player without heartbeat for PlayerLostTimeOut ms leaves like on a normal disconnect
    Procedure ApplyPause(Value: Boolean);
    Procedure CreateNewFrame; // Quasi das Virtuelle render
    Procedure UpdateAllClients; // Aktualisierung aller Clients
    Procedure SendPlayerStatistiks; // Am Ende einer Runde müssen alle Spieler über die Aktuelle Statistik informiert werden
    Procedure EndGameCheck;
    Function MatchFinished(): Boolean;

    Procedure LoadAi();
    Procedure HurryHandling;
    Function AiSupportsCurrentMode(): Boolean; // True, wenn eine KI geladen ist und sie den aktiven Spielmodus kann
    Function AiSlotName(Index: integer): String; // Der Name des KI Spielers in diesem Platz, '' = keiner (die Clients zeigen "AI")
    Function AiStatisticName(Index: integer): String; // Der Name, unter dem der KI Spieler in der Statistik zählt
    Function AiNotSupportedText(): String; // Die Meldung, wenn AiSupportsCurrentMode false ist
    Procedure HandleUpdateModSettings(Const Stream: TStream; UID: integer);
    Procedure ApplyModSettingsToFields();
    Procedure SendModInfo(UID: integer);
    Function ActiveModsText(): String; // Leer, wenn kein Mod aktiv ist
    Procedure ApplyStartItems(Var Powers: TAtomicPowers; Items: String);
    Procedure HandleDebugCommand(Const Stream: TStream; UID: integer);
  public
    Constructor Create(Port, AutoTimeOut: Integer; Const BindAddress: String = ''); // BindAddress '' = all interfaces
    Destructor Destroy(); override;
    Procedure Execute;
    Procedure LoadStatistics();
    Procedure SaveStatistics();
    Procedure LoadPlayerStatistics();
    Procedure SavePlayerStatistics();
    Procedure SendServerStatistics(UID: integer); // Der Snapshot der Statistik (miServerStatistics), 0 = an alle
    Procedure BookPlayTime(); // Am Rundenende: die Lebenszeit der Runde in die Statistik
  End;

Implementation

Uses FileUtil, uvectormath, math, IniFiles, uai, uatomic_global, uip;

{ TServer }

Constructor TServer.Create(Port, AutoTimeOut: Integer; Const BindAddress: String);
Var
  sl: TStringList;
  i, EnterID: Integer;
  bind: String;
Begin
  EnterID := LogEnter('TServer.create');
  Inherited create;
  fChunkManager := Nil;
  factive := false;
  fFields := Nil;
  HandleSwitchToWaitForPlayersToConnect;
  fAutotimeout := AutoTimeOut;
  fTCP := TLTcp.Create(Nil);
  fTCP.ReuseAddress := true; // Bei Absturz kann so sofort wieder neu verbunden werden
  fTCP.OnAccept := @OnAccept;
  fTCP.OnError := @OnError;
  fTCP.OnDisconnect := @OnDisconnect;
  fUDP := TLUdp.Create(Nil);
  fUDP.OnReceive := @OnUDPReceiveEvent;
  fUDP.OnError := @OnUDPError;
  fUDP.OnDisconnect := @OnUDPDisconnect;

  fChunkManager := TChunkManager.create;
  fChunkManager.RegisterConnection(fTCP);
  fChunkManager.OnReceivedChunk := @OnReceivedChunk;

  fLastActiveTickTimestamp := GetTickCount64;
  fTCPPort := Port;

  fPlayerStatistics := TPlayerStatisticEngine.create; // Muss vor den Feldern gemacht werden weils ja rein gereicht wird ;)

  // Laden aller Felder
  sl := FindAllDirectories(IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0))) + 'data' + PathDelim + 'maps', false);
  sl.Sorted := true;
  sl.Sort; // Ist beim Client wichtig, beim Server wäre es theoretisch egal, so ists aber leichter zum debuggen
  setlength(fFields, sl.Count);
  For i := 0 To sl.Count - 1 Do Begin
    fFields[i] := TAtomicField.Create(@HandlePlaySoundEffect, @HandleStatisticCallback, fPlayerStatistics);
    fFields[i].BombLandedCallback := @HandleBombLanded;
    fFields[i].PlayerHitCallback := @HandlePlayerHit;
    fFields[i].GhostReviveCallback := @HandleGhostRevive;
    fFields[i].PlayerPunchCallback := @HandlePlayerPunch;
    fFields[i].WhiteBombCallback := @HandleWhiteBomb;
    fFields[i].PlayerKilledCallback := @HandlePlayerKilled;
    If Not fFields[i].loadFromDirectory(sl[i]) Then Begin
      Raise exception.create('Error, unable to load field:' + sl[i]);
    End;
  End;
  sl.free;
  setlength(fFields, high(fFields) + 2);
  fFields[high(fFields)] := TAtomicRandomField.Create();
  ApplyModSettingsToFields(); // Bis der Master seine Mods schickt sind alle aus (siehe HandleSwitchToWaitForPlayersToConnect)
  LoadAi();
  If BindAddress <> '' Then Begin
    bind := BindAddress;
    log('Listening only on ' + bind, llInfo);
  End
  Else
    bind := LADDR_ANY;
  If Not fUDP.Listen(UDPPingPort, bind) Then Begin
    log('Error, unable to listen on port: ' + inttostr(UDPPingPort), llFatal);
    LogLeave(EnterID);
    exit;
  End;
  // Windows: Eine Antwort an einen Client, der nicht mehr lauscht, würde sonst den UDP Socket schließen (Fehler 10054), danach fand keiner mehr den Server
  IgnoreUdpConnReset(fUDP.Iterator.Handle);
  If Not fChunkManager.Listen(Port, bind) Then Begin
    log('Error could not listen on port: ' + inttostr(port), llFatal);
    LogLeave(EnterID);
    exit;
  End;
  factive := true; // Haben wir es bis hier her geschafft, darf die Execute auch "laufen"
  LogLeave(EnterID);
End;

Destructor TServer.Destroy;
Var
  i, EnterID: Integer;
Begin
  EnterID := LogEnter('TServer.destroy');
  If assigned(fChunkManager) Then Begin
    fChunkManager.Disconnect(true);
    fChunkManager.free;
  End;
  // Das Disconnect macht ja der ChunkManager !
  While fTCP.Connected Do Begin
    fTCP.CallAction;
  End;
  ftcp.free;
  // Den UDP auch sauber platt machen
  If fUDP.Connected Then Begin
    fUDP.Disconnect(true);
    While fUDP.Connected Do Begin
      fUDP.CallAction;
    End;
  End;
  fUDP.free;
  For i := 0 To high(fFields) Do Begin
    fFields[i].Free;
  End;
  setlength(fFields, 0);
  UnLoadAiLib(); // da ist das AiDeInit mit drin ;)
  fPlayerStatistics.free;
  fModSettings.Handicap.free;
  LogLeave(EnterID);
End;

Procedure TServer.OnAccept(aSocket: TLSocket);
Var
  EnterID: integer;
Begin
  // Wir Aktzeptieren eine Engehende Verbindung
  EnterID := LogEnter('TServer.OnAccept : ' + aSocket.PeerAddress);
  fChunkManager.SetNoDelay(true);
  LogLeave(EnterID);
End;

Procedure TServer.OnDisconnect(aSocket: TLSocket);
Var
  uid, EnterID: integer;
Begin
  // Wir verlieren einen Spieler
  If assigned(asocket) Then Begin
    EnterID := LogEnter('TServer.OnDisconnect : ' + aSocket.PeerAddress);
  End
  Else Begin
    EnterID := LogEnter('TServer.OnDisconnect');
  End;
  uid := fChunkManager.SocketToUID(aSocket);
  PlayerLeaves(uid);
  LogLeave(EnterID);
End;

Procedure TServer.OnError(Const msg: String; aSocket: TLSocket);
Var
  EnterID: integer;
Begin
  EnterID := LogEnter('TServer.OnError');
  If assigned(asocket) Then Begin
    log(asocket.PeerAddress + msg, llError)
  End
  Else Begin
    log(msg, llError)
  End;
  LogLeave(EnterID);
End;

Procedure TServer.OnUDPError(Const msg: String; aSocket: TLSocket);
Var
  EnterID: Integer;
Begin
  EnterID := LogEnter('TServer.OnUDPError');
  If assigned(asocket) Then Begin
    log(asocket.PeerAddress + msg, llError)
  End
  Else Begin
    log(msg, llError)
  End;
  LogLeave(EnterID);
End;

Procedure TServer.OnUDPDisconnect(aSocket: TLSocket);
Var
  EnterID: Integer;
Begin
  EnterID := LogEnter('TServer.OnUDPDisconnect');
  If assigned(asocket) Then Begin
    log('TServer.OnUDPDisconnect: ' + asocket.PeerAddress, llError)
  End
  Else Begin
    log('TServer.OnUDPDisconnect', llError)
  End;
  LogLeave(EnterID);
End;

Procedure TServer.OnUDPReceiveEvent(aSocket: TLSocket);
Var
  UserName: String;
  Buffer: Array[0..1024 - 1] Of byte;
  cnt, i, ReadCnt, EnterID: Integer;
  b: Byte;
Begin
  If assigned(aSocket) Then Begin
    EnterID := LogEnter('TServer.OnUDPReceiveEvent : ' + aSocket.PeerAddress);
  End
  Else Begin
    EnterID := LogEnter('TServer.OnUDPReceiveEvent');
  End;
  Repeat
    (*
     * Es muss immer alles gelesen werden, sonst passieren merkwürdige Dinge
     *)
    ReadCnt := aSocket.Get(buffer, 1024);
    // Only a real datagram gets an answer, the last Get that empties the socket returns 0 (before, every ping was answered twice)
    If (ReadCnt > 0) And (fGameState = gsWaitForPlayersToConnect) Then Begin // Nur im Editor Modus, aktzeptieren wir Spieler, also Antworten wir auch nur wenn wir im Editor Modus sind
      (*
       * The name of the master, if there is none the first logged in player. Slot 0 may be empty
       * (the launcher shows this name in its list of found games).
       *)
      UserName := '';
      For i := 0 To high(fPLayer) Do Begin
        If (fPLayer[i].UID > 0) And (fPLayer[i].UserName <> '') And
          ((UserName = '') Or (fPLayer[i].UID = fSettings.MasterUid)) Then Begin
          UserName := fPLayer[i].UserName;
          If fPLayer[i].UID = fSettings.MasterUid Then break;
        End;
      End;
      If UserName <> '' Then Begin // Es ist midnestens 1 Spieler Angemeldet, also geben wir den Namen des Masters an
        UserName := UserName + 's game';
      End
      Else Begin // Gar kleine Spieler, dann nur den Servernamen
        UserName := 'no user connected';
      End;
      username := username + ':' + inttostr(fTCPPort);
      cnt := min(length(username), high(buffer));
      b := 21; // CTD hat hier 42 -> Wir wollen das die beiden nicht "Kompatibel" sind !
      For i := 0 To cnt - 1 Do Begin
        buffer[i] := ord(username[i + 1]);
        b := b Xor buffer[i];
      End;
      Buffer[cnt] := b;
      aSocket.Send(buffer, cnt + 1);
    End;
  Until ReadCnt = 0;
  LogLeave(EnterID);
End;

Procedure TServer.OnReceivedChunk(Sender: TObject; Const Chunk: TChunk);
Var
  s: String;
  i, j, EnterID: integer;
  DoLog: Boolean;
  ts: QWord;
  aSocket: TLSocket;
Begin
  Try
    HandleStatisticCallback(ssTotalNetworkPacketsIn);
    HandleStatisticCallback(ssTotalNetworkBytesIn, Chunk.Data.Size + ChunkManagerHeaderLen);
    EnterID := 0;
{$IFDEF DoNotLog_CyclicMessages}
    DoLog := ((Chunk.UserDefinedID And $FFFF) <> miHeartBeat) And
      ((Chunk.UserDefinedID And $FFFF) <> miClientKeyEvent);
{$ELSE}
    DoLog := true;
{$ENDIF}
    If DoLog Then
      EnterID := LogEnter(format('TServer.OnReceivedChunk : %d, %s', [Chunk.UID, MessageIdentifierToString(Chunk.UserDefinedID)]));

    Case (Chunk.UserDefinedID And $FFFF) Of
      miTogglePause: Begin
          // Only players that are logged in may pause (HandleTogglePause checks gsPlaying)
          If IsLoggedIn(Chunk.UID) Then Begin
            HandleTogglePause();
          End
          Else Begin
            log('Ignored toggle pause from ' + inttostr(Chunk.UID), llWarning);
          End;
        End;
      miClientKeyEvent: Begin
          HandleClientKeyEvent(Chunk.Data, Chunk.UID);
        End;
      miHeartBeat: Begin
          i := -1;
          chunk.Data.Read(i, sizeof(i)); // The uid the client sends is ignored, the heartbeat belongs to the sending socket
          ts := 0;
          chunk.Data.Read(ts, sizeof(ts));
          HandleReceiveHeartBeat(Chunk.UID, ts);
        End;
      miRequestLogin: Begin
          HandleRequestUserLogin(Chunk.data, chunk.UID);
        End;
      miSwitchToPlayerSetup: Begin
          // Only the master leaves the lobby (on an empty server MasterUid is -1, so nobody can lock it)
          If (Chunk.UID = fSettings.MasterUid) And (fGameState = gsWaitForPlayersToConnect) Then Begin
            HandleSwitchToPlayerSetup();
          End
          Else Begin
            log('Ignored switch to player setup from ' + inttostr(Chunk.UID), llWarning);
          End;
        End;
      miUpdateSettings: Begin
          // Same rule as miUpdateModSettings: only the master and only as long as the match is not running
          If (Chunk.UID = fSettings.MasterUid) And (fGameState In [gsWaitForPlayersToConnect, gsPlayerSetup, gsMapSetup]) Then Begin
            HandleLoadSettings(Chunk.Data);
          End
          Else Begin
            log('Ignored settings from ' + inttostr(Chunk.UID), llWarning);
          End;
        End;
      miUpdateModSettings: Begin
          HandleUpdateModSettings(Chunk.Data, Chunk.UID);
        End;
      miChangePlayerKey: Begin
          i := -1;
          chunk.Data.Read(i, sizeof(i));
          j := 0;
          chunk.Data.Read(j, sizeof(j));
          s := Chunk.Data.ReadAnsiString;
          HandleChangePlayerKey(i, j, s, Chunk.UID);
        End;
      miSwitchToFieldSetup: Begin
          If (Chunk.UID = fSettings.MasterUid) And (fGameState = gsPlayerSetup) Then Begin
            HandleSwitchToMapProperties(Chunk.UID);
          End
          Else Begin
            log('Ignored switch to field setup from ' + inttostr(Chunk.UID), llWarning);
          End;
        End;
      miUpdateFieldSetup: Begin
          // The master sends the field just before miSwitchToFieldSetup (gsPlayerSetup) and while choosing it (gsMapSetup)
          If (Chunk.UID = fSettings.MasterUid) And (fGameState In [gsPlayerSetup, gsMapSetup]) Then Begin
            HandleUpdateFieldSetup(Chunk.Data, Chunk.UID);
          End
          Else Begin
            log('Ignored field setup from ' + inttostr(Chunk.UID), llWarning);
          End;
        End;
      miDebugCommand: Begin
          HandleDebugCommand(Chunk.Data, Chunk.UID);
        End;
      miSkipReplay: Begin
          // Nur der Master beendet das Action Replay, und zwar bei allen gleichzeitig (wie das Weiterschalten der anderen Screens)
          If (Chunk.UID = fSettings.MasterUid) And (fGameState = gsShowHighscore) Then Begin
            SendChunk(miSkipReplay, Nil, 0);
          End
          Else Begin
            log('Ignored skip replay from ' + inttostr(Chunk.UID), llWarning);
          End;
        End;
      miStartGame: Begin
          (*
           * Nur der Master startet (so sendet es auch der Client), und nur aus dem Karten Setup oder dem Highscore.
           * Hält der Master Return gedrückt, kommen mehrere miStartGame an, die dürfen weder die Match Siege
           * doppelt zählen noch nach dem Victory Screen ein neues Match ohne Karte starten.
           *)
          If (Chunk.UID <> fSettings.MasterUid) Then Begin
            log('Ignored start game from ' + inttostr(Chunk.UID), llWarning);
          End
          Else Begin
            Case fGameState Of
              gsShowHighscore: Begin
                  If Not fVictoryShown Then Begin
                    If MatchFinished() Then Begin
                      HandleShowVictory();
                    End
                    Else Begin
                      HandleStartRound();
                    End;
                  End;
                End;
              gsMapSetup: HandleStartGame();
            End;
          End;
        End;
    Else Begin
        log('Unknown user defined id : ' + inttostr(Chunk.UserDefinedID And $FFFF), llError);
      End;
    End;
  Except
    // Trennen der Verbindung zum Spieler, hier war was faul
    On av: Exception Do Begin
      log('Exception from uid ' + inttostr(Chunk.UID) + ': ' + av.Message);
      aSocket := fChunkManager.UIDToSocket(Chunk.UID);
      // das Disconnect löst das Leaveplayer aus
      If assigned(aSocket) Then aSocket.Disconnect(true);
    End;
  End;
  If DoLog Then
    LogLeave(EnterID);
End;

Procedure TServer.ResetFieldAvailabe;
Var
  i, EnterID: integer;
Begin
  EnterID := LogEnter('TServer.ResetFieldAvailabe');
  For i := 0 To high(fFields) Do Begin
    fFields[i].Available := true;
  End;
  LogLeave(EnterID);
End;

Function TServer.SendChunk(UserDefinedID: Integer; Data: TStream; UID: integer
  ): Boolean;
Var
  i, EnterID: integer;
  dataLen: int64;
  DoLog: Boolean;
Begin
  EnterID := 0;
{$IFDEF DoNotLog_CyclicMessages}
  DoLog := ((UserDefinedID And $FFFF) <> miUpdateGameData) And
    ((UserDefinedID And $FFFF) <> miHeartBeat);
{$ELSE}
  DoLog := true;
{$ENDIF}
  If DoLog Then
    EnterID := LogEnter(format('TServer.SendChunk: %d, %s', [uid, MessageIdentifierToString(UserDefinedID)]));
  datalen := ChunkManagerHeaderLen;
  If assigned(data) Then dataLen := dataLen + Data.Size;
  result := fChunkManager.SendChunk(UserDefinedID, data, uid);
  If uid = 0 Then Begin
    datalen := dataLen * max(1, fConnectedClientCount);
  End
  Else Begin
    If uid < 0 Then Begin
      // An Alle außer einem
      datalen := dataLen * max(0, fConnectedClientCount - 1);
    End
    Else Begin
      // Die Länge stimmt es geht ja nur an einen ;)
    End;
  End;
  HandleStatisticCallback(ssTotalNetworkPacketsOut);
  HandleStatisticCallback(ssTotalNetworkBytesOut, dataLen);
  fFrameLog.AccumulatedSize := fFrameLog.AccumulatedSize + dataLen;
  fFrameLog.Count := fFrameLog.Count + 1;
  If Not result Then Begin
    For i := low(fPLayer) To high(fPLayer) Do Begin
      If fPLayer[i].UID = UID Then Begin
        log('Could not send "' + MessageIdentifierToString(UserDefinedID) + '" to player : ' + fPLayer[i].UserName, llCritical);
        If dolog Then
          LogLeave(EnterID);
        exit;
      End;
    End;
    If uid < 0 Then Begin
      (*
       * Ein Broadcast bringt nur was wenn wir mehr als 1 Spieler haben ;)
       *)
      If GetActivePlayerCount() > 1 Then Begin
        log('Could not send, maybe no more clients connected.', llWarning);
      End;
    End
    Else Begin
      log('Could not send "' + MessageIdentifierToString(UserDefinedID) + '" to player : ' + inttostr(uid), llCritical);
    End;
  End;
  If dolog Then
    LogLeave(EnterID);
End;

Procedure TServer.SendSplashMessage(msg: String; TargetUID: integer);
Var
  m: TMemoryStream;
Begin
  m := TMemoryStream.Create;
  m.WriteAnsiString(msg);
  SendChunk(miSplashHint, m, TargetUID);
End;

Procedure TServer.HandleRequestUserLogin(Const Stream: TStream; UID: integer);
Var
  m: TMemoryStream;
  index, i, j, cnt, EnterID: integer;
  Username: String;
  ClientVersion: uint32;
  fieldlist: TFieldHashNameList;
  ClientMode: Byte;
Begin
  EnterID := LogEnter('TServer.HandleUserLoginRequest');
  // A second login on the same connection would give it a second player slot and a second entry in fUidInfos
  If IsLoggedIn(UID) Then Begin
    log('Ignored second login from ' + inttostr(UID), llWarning);
    LogLeave(EnterID);
    exit;
  End;
  ClientVersion := $FFFFFFFF;
  Stream.Read(ClientVersion, sizeof(ClientVersion));
  m := TMemoryStream.Create;
  // 0. Check ob die beiden Versionen Compatibel sind
  If ProtocollVersion <> ClientVersion Then Begin
    i := EC_Invalid_Versions;
    m.Write(i, sizeof(i));
    SendChunk(miRequestLoginResult, m, UID);
    LogLeave(EnterID);
    exit;
  End;

  ClientMode := 0;
  Stream.Read(ClientMode, sizeof(ClientMode));
  Username := Stream.ReadAnsiString;
  If Not ValidNodeName(Username) Then Begin
    i := EC_Invalid_Username;
    m.Write(i, sizeof(i));
    SendChunk(miRequestLoginResult, m, UID);
    LogLeave(EnterID);
    exit;
  End;
{$IFDEF Release}
  If ClientMode <> GameModeRelease Then Begin
{$ELSE}
  If ClientMode <> GameModeDebug Then Begin
{$ENDIF}
    i := EC_Invalid_Mode_Versions;
    m.Write(i, sizeof(i));
    SendChunk(miRequestLoginResult, m, UID);
    LogLeave(EnterID);
    exit;
  End;
  //// 1. Check : Passwort
  //If Password <> fPassword Then Begin
  //  i := EC_Invalid_Password;
  //  m.Write(i, sizeof(i));
  //  SendChunk(miRequestLoginResult, m, UID);
  //  LogLeave(EnterID);
  //  exit;
  //End;
  // 2. Check : Darf der Spieler überhaupt verbinden = Läuft gerade ein Spiel ?
  If (fGameState <> gsWaitForPlayersToConnect) Then Begin
    i := EC_game_full;
    m.Write(i, sizeof(i));
    SendChunk(miRequestLoginResult, m, UID);
    LogLeave(EnterID);
    exit;
  End;
  // 3. Check : Gibt es den Spielernamen bereits ?
  cnt := 0;
  For j := low(fPLayer) To high(fPLayer) Do Begin
    If (fPLayer[j].UID <> NoPlayer) Then Begin
      inc(cnt);
      If (fPLayer[j].UID <> AIPlayer) And (fPLayer[j].UserName = Username) Then Begin // Eine KI mit dem Namen wird umbenannt (AiSlotName)
        i := EC_User_already_exists;
        m.Write(i, sizeof(i));
        SendChunk(miRequestLoginResult, m, UID);
        LogLeave(EnterID);
        exit;
      End;
    End;
  End;
  // 4. Check: Max 10 Spieler
  If cnt >= length(fPLayer) Then Begin
    i := EC_Too_Much_Player;
    m.Write(i, sizeof(i));
    SendChunk(miRequestLoginResult, m, UID);
    LogLeave(EnterID);
    exit;
  End;
  // Alles I.O. Der User kann beitreten
  // Suchen eines Freien Platzes für den neuen Spieler ;)
  index := -1;
  For i := 0 To high(fPLayer) Do Begin
    If fPLayer[i].UID = NoPlayer Then Begin
      index := i;
      break;
    End;
  End;
  (*
   * Oben der Check ging durch und hier finden wir nix, das darf nicht sein, alles canceln !
   *)
  If index = -1 Then Begin
    m.free;
    log('Error player overflow', llCritical);
    HandleSwitchToWaitForPlayersToConnect;
    LogLeave(EnterID);
    exit;
  End;
  // Der erste Spieler Loggt sich ein -> Wird zum Bestimmenden ;)
  If cnt = 0 Then Begin
    assert(fSettings.MasterUid = -1, 'First player connects, but old data was not cleared.');
    fSettings.MasterUid := UID;
    ResetFieldAvailabe();
  End;
  fPLayer[index].UID := UID;
  fPLayer[index].UserName := Username;
  fPLayer[index].Keyboard := ks0; // Beim Anlegen gibt es nur den Spieler 1 mit Keyboard 1
  fPLayer[index].Kills := 0;
  fPLayer[index].Score := 0;
  i := -1;
  Stream.Read(i, SizeOf(i));
  fieldlist := Nil;
  setlength(fieldlist, i);
  For i := 0 To high(fieldlist) Do Begin
    fieldlist[i].Name := Stream.ReadAnsiString;
    Stream.Read(fieldlist[i].Hash, sizeof(fieldlist[i].Hash));
  End;
  setlength(fUidInfos, high(fUidInfos) + 2);
  fUidInfos[high(fUidInfos)].Uid := UID;
  fUidInfos[high(fUidInfos)].Fields := fieldlist;
  log(format('Accepted player : %s as %d, now %d player in logged in', [Username, uid, cnt + 1]), llInfo);
  i := EC_No_Error;
  m.Write(i, sizeof(i));
  i := uid;
  m.Write(i, sizeof(i));
  i := fSettings.MasterUid;
  m.Write(i, sizeof(i));
  SendChunk(miRequestLoginResult, m, UID);
  SendModInfo(UID); // Beim Master sind das noch die Defaults, seine Mods schickt er erst als Antwort auf miRequestLoginResult
  SendServerStatistics(UID); // Auch wer vor dem Ende des Matches geht, hat so eine Kopie der Statistik
  // Allen Mitteilen das wir nen neuen Spieler haben
  RefreshAllPlayerStats(0); // Allen Anwesenden Mitteilen Welche Spieler es so gibt
  // Der Spieler ist Drin, nun müssen wir noch die Verfügbaren Karten von Beiden "Checken"
  // Und dem Master Die Schnittmenge Mitteilen
  EvalFieldHashList(fieldlist, true);
  LogLeave(EnterID);
End;

Procedure TServer.HandleSwitchToPlayerSetup;
Var
  EnterID: integer;
Begin
  EnterID := LogEnter('TServer.HandleSwitchToPlayerSetup');
  SendSettings(); // Alle Clients werden nun Settingstechnisch Gleich Geschaltet
  fConnectedClientCount := length(fUidInfos); // Every logged in client has exactly one entry in fUidInfos
  fGameState := gsPlayerSetup;
  SendChunk(miSwitchToPlayerSetup, Nil, 0);
  LogLeave(EnterID);
End;

Procedure TServer.SendSettings;
Var
  m: TMemoryStream;
  EnterID: integer;
Begin
  EnterID := LogEnter('TServer.SendSettings');
  m := TMemoryStream.Create;
  m.write(fSettings.TeamPlay, sizeof(fSettings.TeamPlay));
  m.write(fSettings.RandomStart, sizeof(fSettings.RandomStart));
  // Nodename hat der Server nicht
  m.write(fSettings.ConveyorSpeed, sizeof(fSettings.ConveyorSpeed));
  SchemeToStream(m, fSettings.Scheme);
  m.write(fSettings.PlayTime, sizeof(fSettings.PlayTime));
  m.write(fSettings.LostPlayersRevertToAI, sizeof(fSettings.LostPlayersRevertToAI));
  // Playsounds hat der Server nicht
  // Keyboard hat der Server nicht
  m.WriteAnsiString(fSettings.LastPlayedField);
  m.write(fSettings.LastPlayedFieldHash, sizeof(fSettings.LastPlayedFieldHash));
  m.write(fSettings.LastWinsToWinMatch, sizeof(fSettings.LastWinsToWinMatch));
  // Port hat der Server nicht
  // CheckForUpdates hat der Server nicht
  (*
   * Die Settings kamen ja von der MasterUid, also kriegen sie Alle bis auf der Master ;)
   *)
  SendChunk(miUpdateSettings, m, -fSettings.MasterUid);
  LogLeave(EnterID);
End;

Procedure TServer.HandleLoadSettings(Const Stream: TStream);
Var
  i, EnterID: Integer;
Begin
  EnterID := LogEnter('TServer.HandleLoadSettings');
  Stream.read(fSettings.TeamPlay, sizeof(fSettings.TeamPlay));
  Stream.read(fSettings.RandomStart, sizeof(fSettings.RandomStart));
  // Nodename hat der Server nicht
  Stream.read(fSettings.ConveyorSpeed, sizeof(fSettings.ConveyorSpeed));
  If Not SchemeFromStream(Stream, fSettings.Scheme) Then Begin
    log('Error, could not load scheme from stream', llCritical);
    HandleSwitchToWaitForPlayersToConnect();
    LogLeave(EnterID);
    exit;
  End;
  Stream.read(fSettings.PlayTime, sizeof(fSettings.PlayTime));
  Stream.read(fSettings.LostPlayersRevertToAI, sizeof(fSettings.LostPlayersRevertToAI));
  // Playsounds hat der Server nicht
  // Keyboard hat der Server nicht
  fSettings.LastPlayedField := Stream.ReadAnsiString();
  Stream.read(fSettings.LastPlayedFieldHash, sizeof(fSettings.LastPlayedFieldHash));
  Stream.read(fSettings.LastWinsToWinMatch, sizeof(fSettings.LastWinsToWinMatch));
  // Port hat der Server nicht
  // CheckForUpdates hat der Server nicht

  // Übernehmen der Team Informationen in die FPLayer
  For i := 0 To high(fPLayer) Do Begin
    fPLayer[i].Team := fSettings.Scheme.PlayerStartPositions[i].Team;
  End;
  LogLeave(EnterID);
End;


(*
 * Direction = 1
 *   Master:
 *     Off        -> Uid (key0)
 *     Uid (key0) -> Uid (key1)
 *     Uid (key1) -> AI
 *     AI         -> Off
 *   Jeder Andere:
 *     Off        -> Uid (key0)
 *     Uid (key0) -> Uid (key1)
 *     Uid (key1) -> Off
 * Directoin = -1
 *   Master:
 *     Off        -> AI
 *     AI         -> Uid (key1)
 *     Uid (key1) -> Uid (key0)
 *     Uid (key0) -> Off
 *   Jeder Andere:
 *     Off        -> Uid (key1)
 *     Uid (key1) -> Uid (key0)
 *     Uid (key0) -> Off
 * Alles Andere ist nicht erlaubt -> Keine Änderung
 *)

Procedure TServer.HandleChangePlayerKey(PlayerIndex, Direction: Integer;
  PlayerName: String; UID: Integer);
Var
  EnterID: Integer;
Begin
  EnterID := LogEnter(format('TServer.HandleChangePlayerKey (%d, %d, %s)', [PlayerIndex, Direction, PlayerName]));
  If (PlayerIndex < 0) Or (PlayerIndex > high(fPLayer)) Or
    (Direction = 0) Or (Not IsLoggedIn(UID)) Or (Not ValidNodeName(PlayerName)) Or
    (Not (fGameState In [gsWaitForPlayersToConnect, gsPlayerSetup])) Then Begin
    LogLeave(EnterID);
    exit;
  End;
  If Direction > 0 Then Begin
    If UID = fSettings.MasterUid Then Begin
      If fPLayer[PlayerIndex].UID = NoPlayer Then Begin
        fPLayer[PlayerIndex].UID := UID;
        fPLayer[PlayerIndex].Keyboard := ks0;
        fPLayer[PlayerIndex].UserName := PlayerName;
        RefreshAllPlayerStats(0);
      End
      Else Begin
        If fPLayer[PlayerIndex].UID = uid Then Begin
          If fPLayer[PlayerIndex].Keyboard = ks0 Then Begin
            fPLayer[PlayerIndex].Keyboard := ks1;
          End
          Else Begin
            // Kann die KI den Spielmodus nicht (oder ist keine geladen), wird die KI übersprungen
            If AiSupportsCurrentMode() Then Begin
              fPLayer[PlayerIndex].UID := AIPlayer;
            End
            Else Begin
              fPLayer[PlayerIndex].UID := NoPlayer;
              SendSplashMessage(AiNotSupportedText(), UID);
            End;
            fPLayer[PlayerIndex].UserName := '';
          End;
          RefreshAllPlayerStats(0);
        End
        Else Begin
          If fPLayer[PlayerIndex].UID = AIPlayer Then Begin
            fPLayer[PlayerIndex].UID := NoPlayer;
            fPLayer[PlayerIndex].UserName := '';
            RefreshAllPlayerStats(0);
          End;
        End;
      End;
    End
    Else Begin
      If fPLayer[PlayerIndex].UID = NoPlayer Then Begin
        fPLayer[PlayerIndex].UID := UID;
        fPLayer[PlayerIndex].Keyboard := ks0;
        fPLayer[PlayerIndex].UserName := PlayerName;
        RefreshAllPlayerStats(0);
      End
      Else Begin
        If fPLayer[PlayerIndex].UID = UID Then Begin
          If fPLayer[PlayerIndex].Keyboard = ks0 Then Begin
            fPLayer[PlayerIndex].Keyboard := ks1;
          End
          Else Begin
            fPLayer[PlayerIndex].UID := NoPlayer;
            fPLayer[PlayerIndex].UserName := '';
          End;
          RefreshAllPlayerStats(0);
        End;
      End;
    End;
  End
  Else Begin
    If UID = fSettings.MasterUid Then Begin
      If fPLayer[PlayerIndex].UID = NoPlayer Then Begin
        // Kann die KI den Spielmodus nicht (oder ist keine geladen), geht es direkt weiter mit Uid (key1)
        If AiSupportsCurrentMode() Then Begin
          fPLayer[PlayerIndex].UID := AIPlayer;
          fPLayer[PlayerIndex].UserName := '';
        End
        Else Begin
          fPLayer[PlayerIndex].UID := UID;
          fPLayer[PlayerIndex].Keyboard := ks1;
          fPLayer[PlayerIndex].UserName := PlayerName;
          SendSplashMessage(AiNotSupportedText(), UID);
        End;
        RefreshAllPlayerStats(0);
      End
      Else Begin
        If fPLayer[PlayerIndex].UID = AIPlayer Then Begin
          fPLayer[PlayerIndex].UID := UID;
          fPLayer[PlayerIndex].Keyboard := ks1;
          fPLayer[PlayerIndex].UserName := PlayerName;
          RefreshAllPlayerStats(0);
        End
        Else Begin
          If fPLayer[PlayerIndex].UID = UID Then Begin
            If fPLayer[PlayerIndex].Keyboard = ks1 Then Begin
              fPLayer[PlayerIndex].Keyboard := ks0;
            End
            Else Begin
              fPLayer[PlayerIndex].UID := NoPlayer;
              fPLayer[PlayerIndex].UserName := '';
            End;
            RefreshAllPlayerStats(0);
          End;
        End;
      End;
    End
    Else Begin
      If fPLayer[PlayerIndex].UID = NoPlayer Then Begin
        fPLayer[PlayerIndex].UID := UID;
        fPLayer[PlayerIndex].Keyboard := ks1;
        fPLayer[PlayerIndex].UserName := PlayerName;
        RefreshAllPlayerStats(0);
      End
      Else Begin
        If fPLayer[PlayerIndex].UID = UID Then Begin
          If fPLayer[PlayerIndex].Keyboard = ks1 Then Begin
            fPLayer[PlayerIndex].Keyboard := ks0;
          End
          Else Begin
            fPLayer[PlayerIndex].UID := NoPlayer;
            fPLayer[PlayerIndex].UserName := '';
          End;
          RefreshAllPlayerStats(0);
        End;
      End;
    End;
  End;
  LogLeave(EnterID);
End;

Procedure TServer.HandleSwitchToMapProperties(UID: Integer);
Var
  t1, t2, i, j, aicnt, pcnt, EnterID: integer;
  a: Array Of Integer;
  b: Boolean;
Begin
  EnterID := LogEnter(format('TServer.HandleSwitchToMapProperties (UID=%d)', [UID]));
  aicnt := 0;
  pcnt := 0;
  t1 := 0;
  t2 := 0;
  // Prüfen ob Genug Spieler verfügbar sind und diese auch in den Richtigen Teams !
  For i := 0 To high(fPlayer) Do Begin
    If fPlayer[i].UID > 0 Then inc(pcnt);
    If fPlayer[i].UID = AIPlayer Then inc(aicnt);
    If fPlayer[i].UID <> NoPlayer Then Begin
      If fPlayer[i].Team = 0 Then Begin
        inc(t1);
      End
      Else Begin
        inc(t2);
      End;
    End;
  End;
  If (pcnt = 1) And (aicnt = 0) Then Begin
    SendSplashMessage('Only one player on the map makes no sense, please wait for other players or activate at least one ai player.', UID);
    LogLeave(EnterID);
    exit;
  End;
  // Der Spielmodus kann sich nach der Wahl der KI Slots noch geändert haben (Mods vom Master)
  If (aicnt <> 0) And (Not AiSupportsCurrentMode()) Then Begin
    SendSplashMessage(AiNotSupportedText() + ' Please remove the ai players.', UID);
    LogLeave(EnterID);
    exit;
  End;

  If fSettings.TeamPlay Then Begin
    If (t1 = 0) Or (t2 = 0) Then Begin
      SendSplashMessage('In teamplay at least one player per team ist needed.', UID);
      LogLeave(EnterID);
      exit;
    End;
  End;

  // Suchen auf Doppelt vergebene Spieler
  For i := 0 To high(fPLayer) Do Begin
    For j := i + 1 To high(fPLayer) Do Begin
      If (fPLayer[i].UID > 0) And (fPLayer[i].UID = fPLayer[j].UID) And (fPLayer[i].Keyboard = fPLayer[j].Keyboard) Then Begin
        SendSplashMessage('Error, client "' + fPLayer[i].UserName + '" uses two playerslots with the same key settings.', UID);
        LogLeave(EnterID);
        exit;
      End;
    End;
  End;

  // Sind auch Alle Clients noch wenigstens 1 mal mit dabei ?
  (*
   * Zählen der Spieler mit unterschiedlicher Uid
   *)
  a := Nil;
  For i := 0 To high(fPLayer) Do Begin
    If fPLayer[i].UID > NoPlayer Then Begin
      b := false;
      For j := 0 To high(a) Do Begin
        If a[j] = fPLayer[i].UID Then Begin
          b := true;
          break;
        End;
      End;
      If Not b Then Begin
        setlength(a, high(a) + 2);
        a[high(a)] := fPLayer[i].UID;
      End;
    End;
  End;
  If length(a) <> fConnectedClientCount Then Begin
    SendSplashMessage('Error, not all connected clients are connected to at least one playerslot.', UID);
    LogLeave(EnterID);
    exit;
  End;
  // Alle Checks gut -> Umschalten auf die Karteneigenschaften
  fGameState := gsMapSetup;
  SendChunk(miSwitchToFieldSetup, Nil, 0);
  LogLeave(EnterID);
End;

Procedure TServer.HandleStartGame;
Var
  i, EnterID: Integer;
Begin
  EnterID := LogEnter('TServer.HandleStartGame');
  HandleStatisticCallback(ssMatchesStarted);
  fVictoryShown := false;
  fPlayerStatistics.ResetPlayerIDs;
  // 1. Alle Player "Initialisieren
  For i := 0 To high(fPLayer) Do Begin
    fPLayer[i].Score := 0;
    fPLayer[i].Kills := 0;
    If fPLayer[i].UID <> NoPlayer Then Begin
      If fPLayer[i].UID = AIPlayer Then Begin
        // Alle KI Spieler einer KI (und Stufe) werden auf einen abstrakten KI Spieler zusammengeführt.
        fPlayerStatistics.InitPlayerID(i, AiStatisticName(i), ks0, true);
      End
      Else Begin
        fPlayerStatistics.InitPlayerID(i,
          fPLayer[i].UserName,
          fPLayer[i].Keyboard,
          false
          );
      End;
    End;
  End;
  fRandomMap := (fActualField.Hash = 0) And (fActualField.Name = '');
  HandleStartRound;
  LogLeave(EnterID);
End;

Function TServer.PowersFromScheme(Const Scheme: TScheme): TAtomicPowers;
Begin
  result.Speed := AtomicDefaultSpeed;
  result.AvailableBombs := 1;
  // result.OverAllBombs := 1; -- Egal weil es unten "Hart" noch mal gesetzt wird
  result.FlameLen := 1;
  result.CanKickBombs := false;
  result.CanPunchBombs := false;
  result.CanGrabBombs := false;
  result.CanSpooger := false;
  result.TriggerBomb := 0;
  result.JellyBombs := false;
  If Scheme.PowerUps[puExtraBomb].Bornwith <> 0 Then Begin
    result.AvailableBombs := max(1, Scheme.PowerUps[puExtraBomb].BornWith);
  End;
  result.OverAllBombs := result.AvailableBombs;
  If Scheme.PowerUps[puLongerFlameLength].Bornwith > 1 Then Begin
    result.FlameLen := Scheme.PowerUps[puLongerFlameLength].Bornwith;
  End;
  If Scheme.PowerUps[puExtraSpeed].Bornwith > 0 Then Begin
    result.Speed := min(AtomicDefaultSpeed * power(AtomicSpeedChange, max(0, Scheme.PowerUps[puExtraSpeed].Bornwith)), AtomicMaxSpeed);
  End;
  // Manche Powerups schließen sich gegenseitig aus, dass muss hier und in HandlePlayerGetsPowerUp berücksichtigt werden
  // Die Reihenfolge hier gibt dabei die Prio mit an, im Spiel nachher löscht das neueste immer die alten

  If Scheme.PowerUps[puCanCick].Bornwith > 0 Then Begin
    result.CanKickBombs := true;
  End;
  If Scheme.PowerUps[puCanPunch].Bornwith > 0 Then Begin
    result.CanPunchBombs := true;
  End;
  If Scheme.PowerUps[puCanSpooger].Bornwith > 0 Then Begin
    result.CanSpooger := true;
    result.CanGrabBombs := false;
  End;
  If Scheme.PowerUps[puCanGrab].Bornwith > 0 Then Begin
    result.CanGrabBombs := true;
    result.CanSpooger := false;
  End;
  If Scheme.PowerUps[puGoldFlame].Bornwith > 0 Then Begin
    result.FlameLen := 99; // Egal hauptsache mehr als 15 !
  End;
  If Scheme.PowerUps[puTrigger].Bornwith > 0 Then Begin
    result.TriggerBomb := result.OverAllBombs;
  End;
  If Scheme.PowerUps[puCanJelly].Bornwith > 0 Then Begin
    result.JellyBombs := true;
  End;
End;

Procedure TServer.HandleStartRound;
Var
  a, b, c, i, j, EnterID: Integer;
  n: QWord;
  m: TMemoryStream;
  Startindex: Array[0..length(PlayerColors) - 1] Of Integer;
  pu: TPowerUps;
  s: String;
Begin
  EnterID := LogEnter('TServer.HandleStartRound');
  HandleStatisticCallback(ssGamesStarted);

  If fSettings.PlayTime = 0 Then Begin
    fPlayingTimedesc := -1000; // Unendlich  ;)
  End
  Else Begin
    fPlayingTimedesc := fSettings.PlayTime * 1000;
  End;
  If fModSettings.ModTestMode And (fModSettings.RoundTimeSec > 0) Then Begin
    fPlayingTimedesc := fModSettings.RoundTimeSec * 1000; // Zum Testen des Hurry, gilt auch im Infinity Mode
  End;
  If (fModSettings.GameMode = gmHunter) And fSettings.TeamPlay Then Begin
    log('Game mode hunter is ignored in team play, playing classic.', llWarning);
  End;
  // Spielmodus Hunter mit Respawn: Ohne Zeitlimit würde die Runde nie enden
  If HunterRespawnActive() And (fPlayingTimedesc = -1000) Then Begin
    fPlayingTimedesc := HunterDefaultRoundTimeSec * 1000;
    log(format('Game mode hunter with respawn needs a round time, using %d s.', [HunterDefaultRoundTimeSec]), llInfo);
  End;
  fPlayingTimeasc := 0;
  For i := 0 To high(Startindex) Do Begin
    Startindex[i] := i;
  End;
  // Wenn Random Start -> dann permutieren wir hier die Startpositionen ;)
  If fSettings.RandomStart Then Begin
    For i := 0 To 100 Do Begin
      a := random(length(Startindex));
      b := random(length(Startindex));
      If a <> b Then Begin
        c := Startindex[a];
        Startindex[a] := Startindex[b];
        Startindex[b] := c;
      End;
    End;
  End;
  // 1. Alle Player "Initialisieren
  For i := 0 To high(fPLayer) Do Begin
    fPLayer[i].Info.Alive := fPLayer[i].UID <> NoPlayer;
    fPLayer[i].Info.Animation := raStandStill;
    fPLayer[i].Info.Value := 0;
    fPLayer[i].Info.Position := v2(fSettings.Scheme.PlayerStartPositions[Startindex[i]].x + 0.5, fSettings.Scheme.PlayerStartPositions[Startindex[i]].y + 0.5);
    fPLayer[i].Info.Direction := 0;
    fPLayer[i].Info.ColorIndex := i;
    fPLayer[i].MoveState := msStill;
    fPLayer[i].Action := aaNone;
    fPLayer[i].Flying := false;
    fPLayer[i].IsInHohle := false;
    fPLayer[i].Disease := [];
    fPLayer[i].DiseaseCounter := 0;
    fPLayer[i].StunTimer := 0;
    fPLayer[i].InvulnTimer := 0;
    If fModSettings.ModTestMode Then fPLayer[i].InvulnTimer := fModSettings.StartInvulnMs;
    fPLayer[i].BrickWalkTimer := 0;
    fPLayer[i].Info.BrickWalk := false;
    fPLayer[i].PunchStunCooldown := 0;
    fPLayer[i].WhiteBombs := 0;
    fPLayer[i].FlameThrowerFuel := 0;
    fPLayer[i].FlameThrowerFiring := false;
    fPLayer[i].FlameThrowerExposure := 0;
    fPLayer[i].Info.FlameThrowerLen := 0;
    fPLayer[i].FirstActionHeld := false;
    fPLayer[i].CarryTimer := 0;
    fPLayer[i].Info.Carrying := false;
    // Trefferpunkte Mod, 0 = Mod aus (dann zeigt der Client auch nichts an)
    fPLayer[i].MaxHitPoints := 0;
    If fModSettings.HitPoints Then Begin
      (*
       * Spielen 2 Spieler an einem PC, haben beide den selben Namen, der 2. (Keyboard 1) wird deshalb als "Name~2" gesucht (~ ist in Spielernamen nicht erlaubt, siehe ValidNodeName)
       *)
      s := fPLayer[i].UserName;
      If (fPLayer[i].UID > 0) And (fPLayer[i].Keyboard = ks1) Then Begin
        For j := 0 To high(fPLayer) Do Begin
          If (j <> i) And (fPLayer[j].UID = fPLayer[i].UID) And (fPLayer[j].Keyboard = ks0) Then Begin
            s := s + '~2';
            break;
          End;
        End;
      End;
      fPLayer[i].MaxHitPoints := min(ModMaxHitPoints, max(1, StrToIntDef(fModSettings.Handicap.Values[s], fModSettings.DefaultHitPoints)));
    End;
    fPLayer[i].HitPoints := fPLayer[i].MaxHitPoints;
    fPLayer[i].Info.HitPoints := 0;
    If fModSettings.ShowHitPoints Then fPLayer[i].Info.HitPoints := fPLayer[i].HitPoints;
    fPLayer[i].IdleTimer := 0;
    fPLayer[i].Info.Dying := false; // Wir Sind alle wieder am Leben ;)
    fPLayer[i].Info.Ghost := false;
    fPLayer[i].GhostBombActive := false;
    fPLayer[i].GhostCount := 0;
    fPLayer[i].StartPosition := fPLayer[i].Info.Position;
    fPLayer[i].StartGlove := fModSettings.GloveAtStart;
    // Spielmodus Hunter
    fPLayer[i].HuntedTimeMs := 0;
    fPLayer[i].HuntedKills := 0;
    fPLayer[i].RespawnTimer := 0;
    fPLayer[i].RespawnBeforeHunted := false;
    fPLayer[i].Info.Hunted := false;
    fPLayer[i].Info.HuntedTime := 0;
    // fPLayer[i].Team := fSettings.Scheme.PlayerStartPositions[i].Team; -- Wurde schon gemacht in HandleLoadSettings
    fPLayer[i].Powers := PowersFromScheme(fSettings.Scheme);
    If fModSettings.ModTestMode Then ApplyStartItems(fPLayer[i].Powers, fModSettings.StartItems);
    For pu In TPowerUps Do Begin
      fPLayer[i].PowerUpCounter[pu] := 0;
    End;
    If fPLayer[i].Info.Alive Then Begin
      fPlayerStatistics.UpdatePlayerID(i, pssPlayedRounds, 1);
    End;
  End;
  // 2. Init der Karte
  // Steht das Match gerade auf "Zufällige" Karten dann wählen wir hier eine neue Zufällige Karte aus
  If fRandomMap Then Begin
    fActualField := fFields[Random(Length(fFields))];
    While ((fActualField.Hash = 0) And (fActualField.Name = '')) Or (Not fActualField.Available) Do Begin
      fActualField := fFields[Random(Length(fFields))];
    End;
    // Die Clients auf die Richtigen Karten Umschalten,
    // !! Achtung das ist doppelt implementiert (siehe TServer.HandleUpdateFieldSetup)
    m := TMemoryStream.Create;
    m.WriteAnsiString(fActualField.Name);
    m.Write(fActualField.Hash, sizeof(fActualField.Hash));
    m.write(fSettings.LastWinsToWinMatch, sizeof(fSettings.LastWinsToWinMatch));
    SendChunk(miUpdateFieldSetup, m, 0);
  End;

  fActualField.Initialize(fPLayer, fSettings.Scheme, fSettings.TeamPlay);
  fRoundTimeMs := 0;
  FillChar(fAliveMs, sizeof(fAliveMs), 0);
  // Spielmodus Hunter: Den ersten Gejagten bestimmen
  fHuntedIndex := -1;
  If HunterActive() Then Begin
    SetHunted(PickStartHunted());
  End;
  SendChunk(miStartGame, Nil, 0);
  n := GetTickCount64;
  For i := 0 To high(fPLayer) Do Begin // Egal das das alle sind ..
    fPLayer[i].LastSynchronTimeStamp := n;
  End;
  FLastFrameTimestamp := n;
  fLastHeartbeatTimestamp := n;
  fLastClientUpdateTimestamp := n;
  fpausing := false;
  fSyncPause := false;
  foldpausevalue := false;
  fGameState := gsPlaying;
  fFrameLog.Count := 0;
  fFrameLog.AccumulatedSize := 0;
  If assigned(AiNewRound) Then Begin
    // TODO: diese 100% müssen noch einstellbar gemacht werden
    AiNewRound(100);
  End;
  UpdateAllClients(); // Sofort alle Clients informieren, auf dass die auch gleich was sinnvolles sehen ..
  LogLeave(EnterID);
End;

Procedure TServer.HandleTogglePause;
Var
  m: TMemoryStream;
  i, EnterID: Integer;
Begin
  If fGameState <> gsPlaying Then exit;
  EnterID := LogEnter('TServer.HandleTogglePause');
  fpausing := Not fpausing;
  ApplyPause(fpausing);
  If fpausing Then Begin
    For i := 0 To high(fPLayer) Do Begin
      fPLayer[i].MoveState := msStill;
      fPLayer[i].Action := aaNone;
      fPLayer[i].FlameThrowerFiring := false; // Das Loslassen der zweiten Aktion während der Pause käme sonst nie an
      fPLayer[i].FirstActionHeld := false; // Dito für die erste Aktion (Mod Bomben tragen: nach der Pause wird geworfen)
    End;
  End;
  m := TMemoryStream.Create;
  m.Write(fpausing, sizeof(fpausing));
  SendChunk(miTogglePause, m, 0);
  LogLeave(EnterID);
End;

Procedure TServer.HandleShowVictory;
Var
  i: Integer;
Begin
  If fVictoryShown Then exit;
  fVictoryShown := true;
  // Statistik: genau einmal pro Match, deshalb hier und nicht in MatchFinished
  For i := 0 To high(fPLayer) Do Begin
    If (fPLayer[i].UID <> NoPlayer) And (fPLayer[i].Score >= fSettings.LastWinsToWinMatch) Then Begin
      fPlayerStatistics.UpdatePlayerID(i, pssWonMatches);
    End;
  End;
  // Den Victory Screen auswählen
  // Der Gewinner wurde bereits in EndGameCheck bestimmt.
  SendChunk(miShowVictory, Nil, 0);
  // Abspeichern der Spielerstatistiken nach jedem Spiel !
  SavePlayerStatistics();
  SaveStatistics();
  SendServerStatistics(0); // Danach, damit die Kopie bei den Clients schon das Ergebnis dieses Matches enthält
  fKickAllPlayer := true;
End;

Procedure TServer.HandlePlayerGetsPowerUp(Var Player: TPlayer;
  PlayerIndex: integer; PowerUp: TPowerUps);
Var
  index, cnt, i, EnterID: integer;
  tmppos: TVector2;
Begin
  EnterID := LogEnter('TServer.HandlePlayerGetsPowerUp');
  // TODO: Die Force, Override, forbidden dinge müssen hier noch berücksichtigt werden..
  //       \-> Das Forbidden wird in TAtomicField.Initialize bereits gemacht.
  // Spielmodus Hunter: Der Gejagte wird nicht krank, Krankheit, Slow und Tauschen verfallen beim Aufheben
  If HuntedImmune(PlayerIndex) And (PowerUp In [puDisease, puSuperBadDisease, puSlow]) Then Begin
    LogLeave(EnterID);
    exit;
  End;
  If PowerUp <> puNone Then Begin
    fPlayerStatistics.UpdatePlayerID(PlayerIndex, pssPowerupsCollected);
    HandleStatisticCallback(ssPowerupsCollected);
    (*
     * Mit Zählen, was der Spieler so aufsammelt
     *)
    Player.PowerUpCounter[PowerUp] := Player.PowerUpCounter[PowerUp] + 1;
  End;
  Case PowerUp Of
    puNone: Begin
      End;
    puExtraBomb: Begin
        Player.Powers.AvailableBombs := Player.Powers.AvailableBombs + 1;
        Player.Powers.OverAllBombs := Player.Powers.OverAllBombs + 1;
        HandlePlaySoundEffect(PlayerIndex, seGetGoodPowerUp);
        // Hat der Spieler in der Vergangenheit bereits den Bombem Trigger
        // aufgenommen, dann bekommt er durch die neue Bombe auch eine Triggerbombe spendiert.
        If Player.PowerUpCounter[puTrigger] <> 0 Then Begin
          Player.Powers.TriggerBomb := Player.Powers.TriggerBomb + 1;
        End;
      End;
    puLongerFlameLength: Begin
        Player.Powers.FlameLen := min(99, Player.Powers.FlameLen + 1);
        HandlePlaySoundEffect(PlayerIndex, seGetGoodPowerUp);
      End;
    puDisease: Begin
        (*
         * Positive Krankheit (Mod): Statt krank wird der Spieler für eine zufällige Zeit unverwundbar.
         * Das ist keine TDisease, damit sie weder ansteckt noch die Krankheitsstatistik zählt.
         * Im Hurry gibt es keinen Schutz mehr, dann wird es immer eine normale Krankheit.
         *)
        If fModSettings.PositiveDisease And (Not fActualField.HurryActive()) And (random(100) < fModSettings.PositiveDiseaseChance) Then Begin
          HandlePlaySoundEffect(PlayerIndex, seGetGoodPowerUp);
          Player.InvulnTimer := max(Player.InvulnTimer, fModSettings.PositiveMinMs + random(fModSettings.PositiveMaxMs - fModSettings.PositiveMinMs + 1));
          LogLeave(EnterID);
          exit;
        End;
        // Durch Blöcke laufen (Mod), wird erst nach der positiven Krankheit gewürfelt
        If fModSettings.BrickWalk And (Not fActualField.HurryActive()) And (random(100) < fModSettings.BrickWalkChance) Then Begin
          HandlePlaySoundEffect(PlayerIndex, seGetGoodPowerUp);
          Player.BrickWalkTimer := max(Player.BrickWalkTimer, fModSettings.BrickWalkMinMs + random(fModSettings.BrickWalkMaxMs - fModSettings.BrickWalkMinMs + 1));
          LogLeave(EnterID);
          exit;
        End;
        // Weißer Bildschirm (Mod), wird nach den positiven Effekten gewürfelt
        If fModSettings.FlashDisease And (random(100) < fModSettings.FlashDiseaseChance) Then Begin
          HandlePlaySoundEffect(PlayerIndex, seGetBadPowerUp);
          SendFlash(PlayerIndex, fModSettings.FlashDiseaseIntensity, fModSettings.FlashDiseaseMs, fModSettings.FlashDiseaseFadeMs);
          LogLeave(EnterID);
          exit;
        End;
        // Mod Items & Krankheiten: Die Krankheit nach Gewicht wählen, ohne den Mod sind alle gleich wahrscheinlich
        If fModSettings.ItemConfig Then Begin
          index := WeightedPick(fModSettings.DiseaseWeights);
        End
        Else Begin
          index := random(4);
        End;
        If index < 0 Then Begin // Alle Krankheiten abgeschaltet (das Item kommt dann gar nicht erst unter die Steine)
          LogLeave(EnterID);
          exit;
        End;
        fPlayerStatistics.UpdatePlayerID(PlayerIndex, pssDiseased);
        HandlePlaySoundEffect(PlayerIndex, seGetBadPowerUp);
        Case TDisease(index) Of
          dInvertedKeyboard: Player.Disease := Player.Disease + [dInvertedKeyboard];
          dNoBombs: Begin
              Player.Disease := Player.Disease + [dNoBombs];
              Player.Action := aaNone;
            End;
          dDudBombs: Player.Disease := Player.Disease + [dDudBombs];
          dSuperSlow: Begin
              If Not (dSuperSlow In Player.Disease) Then Begin
                Player.BeforeSlowDiseaseSpeed := Player.powers.Speed;
                Player.Disease := Player.Disease + [dSuperSlow];
                Player.powers.Speed := AtomicSlowSpeed / (AtomicSpeedChange * AtomicSpeedChange);
              End;
            End;
        End;
        Player.DiseaseCounter := AtomicDiseaseTime;
      End;
    puCanCick: Begin
        HandlePlaySoundEffect(PlayerIndex, seGetGoodPowerUp);
        Player.Powers.CanKickBombs := true;
      End;
    puCanPunch: Begin
        HandlePlaySoundEffect(PlayerIndex, seGetGoodPowerUp);
        Player.Powers.CanPunchBombs := true;
      End;
    puExtraSpeed: Begin
        HandlePlaySoundEffect(PlayerIndex, seGetGoodPowerUp);
        Player.Powers.Speed := min(Player.Powers.Speed * AtomicSpeedChange, AtomicMaxSpeed);
      End;
    puCanGrab: Begin
        HandlePlaySoundEffect(PlayerIndex, seGetGoodPowerUp);
        Player.Powers.CanGrabBombs := true;
        Player.Powers.CanSpooger := false;
      End;
    puCanSpooger: Begin
        HandlePlaySoundEffect(PlayerIndex, seGetGoodPowerUp);
        Player.Powers.CanSpooger := true;
        Player.Powers.CanGrabBombs := false;
      End;
    puGoldFlame: Begin
        HandlePlaySoundEffect(PlayerIndex, seGetGoodPowerUp);
        Player.Powers.FlameLen := 99;
      End;
    puTrigger: Begin
        HandlePlaySoundEffect(PlayerIndex, seGetGoodPowerUp);
        Player.Powers.TriggerBomb := Player.Powers.TriggerBomb + Player.Powers.OverAllBombs;
      End;
    puCanJelly: Begin
        HandlePlaySoundEffect(PlayerIndex, seGetGoodPowerUp);
        Player.Powers.JellyBombs := true;
      End;
    puSuperBadDisease: Begin
        fPlayerStatistics.UpdatePlayerID(PlayerIndex, pssDiseased);
        HandlePlaySoundEffect(PlayerIndex, seGetBadPowerUp);
        (*
         * Mit Einer Wahrscheinlichkeit von 10 % (Mod Items & Krankheiten: SuperBadSwapChance) tauschen wir die Plätze mit einem anderen Spieler ;)
         *)
        cnt := 10;
        If fModSettings.ItemConfig Then cnt := fModSettings.SuperBadSwapChance;
        If random(100) < cnt Then Begin
          // Spielmodus Hunter (HuntedNoDiseases): Mit dem Gejagten wird nicht getauscht
          cnt := 0;
          For i := 0 To high(fPLayer) Do Begin
            If fPLayer[i].Info.Alive And (i <> PlayerIndex) And (Not HuntedImmune(i)) Then inc(cnt);
          End;
          If cnt > 0 Then Begin
            Repeat
              index := random(Length(fPLayer));
            Until fPLayer[index].Info.Alive And (PlayerIndex <> index) And (Not HuntedImmune(index));
            tmppos := fPLayer[index].Info.Position;
            fPLayer[index].Info.Position := fPLayer[PlayerIndex].Info.Position;
            fPLayer[PlayerIndex].Info.Position := tmppos;
            fPlayerStatistics.UpdatePlayerID(index, pssDiseased); // Der Andere Empfängt die Krankheit ungewollt ja auch ;)
          End;
        End
        Else Begin
          Player.Disease := Player.Disease + [dEbola];
          Player.Powers.TriggerBomb := 0;
          Player.DiseaseCounter := AtomicDiseaseTime;
        End;
      End;
    puSlow: Begin
        // Das ist zwar schlecht, aber keine Krankheit -> wird daher nicht als psDiseased gewertet
        HandlePlaySoundEffect(PlayerIndex, seGetBadPowerUp);
        Player.Powers.Speed := AtomicSlowSpeed;
      End;
    purandom: Begin
        log('TServer.HandlePlayerGetsPowerUp: Missing implementation for purandom', llError);
      End;
  End;
  LogLeave(EnterID);
End;

Procedure TServer.HandlePlaySoundEffect(PlayerIndex: integer;
  Effect: TSoundEffect);
Var
  m, m2: TMemoryStream;
  targetUID: Integer;
  i: Integer;
  playerUID, EnterID: Integer;
Begin
  EnterID := LogEnter('TServer.HandlePlaySoundEffect');
  // Check if player is valid
  If (PlayerIndex < 0) Or (PlayerIndex > high(fPLayer)) Then Begin
    log('Invalid PlayerIndex: ' + inttostr(PlayerIndex), llError);
    LogLeave(EnterID);
    exit;
  End;

  playerUID := fPLayer[PlayerIndex].UID;

  // Skip inactive slots (UID = NoPlayer = 0)
  If playerUID = NoPlayer Then Begin
    log('Skipping sound for inactive player slot: ' + inttostr(PlayerIndex), lldebug);
    LogLeave(EnterID);
    exit;
  End;

  m := TMemoryStream.Create;
  m.Write(Effect, sizeof(Effect));

  // Handle AI players (UID = AIPlayer = -1) - send sounds to all other players
  If playerUID = AIPlayer Then Begin
    // For AI players, send sounds to all connected players (broadcast)
    // Use negative UID to indicate broadcast to all except sender (but sender is AI, so send to all)
    If GetActivePlayerCount() > 0 Then Begin
      // Send to all connected players (UID > 0)
      targetUID := 0; // 0 means broadcast to all connected players
      // Actually, we need to send to each connected player individually
      // because SendChunk with negative UID excludes the sender, but we want to include all
      For i := 0 To high(fPLayer) Do Begin
        If fPLayer[i].UID > 0 Then Begin
          // Create a new stream for each player
          m2 := TMemoryStream.Create;
          m2.Write(Effect, sizeof(Effect));
          SendChunk(miPlaySoundEffekt, m2, fPLayer[i].UID);
        End;
      End;
      m.Free; // Free the original stream
    End
    Else Begin
      log('Skipping AI sound - no connected players', llInfo);
      m.Free;
    End;
  End
  Else If playerUID > 0 Then Begin
    // Normal player (UID > 0)
    If Effect = seOtherPlayerDied Then Begin
      // Send to all players except this one (broadcast with negative UID)
      // Only send if there are at least 2 active players
      If GetActivePlayerCount() > 1 Then Begin
        targetUID := -playerUID;
        SendChunk(miPlaySoundEffekt, m, targetUID);
      End
      Else Begin
        log('Skipping seOtherPlayerDied sound - only one player connected', llInfo);
        m.Free;
      End;
    End
    Else Begin
      // Send to this specific player
      targetUID := playerUID;
      SendChunk(miPlaySoundEffekt, m, targetUID);
    End;
  End
  Else Begin
    // Unknown UID value
    log('Unknown player UID: ' + inttostr(playerUID) + ' for player index: ' + inttostr(PlayerIndex), llWarning);
    m.Free;
  End;
  LogLeave(EnterID);
End;

Procedure TServer.HandleStatisticCallback(StatSelector: TStatSelector;
  Value: uint64);
Begin
  fStatistik.LastRun[StatSelector] := fStatistik.LastRun[StatSelector] + Value;
End;

Procedure TServer.HandleBombLanded(x, y: integer);
Var
  i, EnterID: integer;
Begin
  EnterID := LogEnter('TServer.HandleBombLanded');
  If Not fModSettings.StunOnBombLanding Then Begin
    LogLeave(EnterID);
    exit;
  End;
  (*
   * Jeder Spieler auf der Kachel wird gestunnt, egal ob Gegner, Team Kollege oder der Werfer selbst (Unverwundbare sind immun).
   * Bei mehrfachem Treffen gilt die längere Zeit, es wird nicht addiert.
   *)
  For i := 0 To high(fPLayer) Do Begin
    If fPLayer[i].Info.Alive And (Not fPLayer[i].Info.Dying) And (Not fPLayer[i].Flying) And (fPLayer[i].InvulnTimer <= 0) And
      (trunc(fPLayer[i].Info.Position.x) = x) And (trunc(fPLayer[i].Info.Position.y) = y) Then Begin
      fPLayer[i].StunTimer := max(fPLayer[i].StunTimer, fModSettings.StunMinMs + random(fModSettings.StunMaxMs - fModSettings.StunMinMs + 1));
    End;
  End;
  LogLeave(EnterID);
End;

Function TServer.HandlePlayerPunch(PlayerIndex, x, y: integer): Boolean;
Var
  i, EnterID: integer;
Begin
  EnterID := LogEnter('TServer.HandlePlayerPunch');
  result := false;
  (*
   * Boxhandschuh Mod: Alle Gegner auf dem Feld x, y werden gestunnt (Unverwundbare sind immun, wie beim Stun durch eine Bombe).
   * Danach kann der Schläger PunchStunCooldownMs lang nicht erneut schlagen.
   *)
  If Not fModSettings.PunchStun Then Begin
    LogLeave(EnterID);
    exit;
  End;
  If fPLayer[PlayerIndex].PunchStunCooldown > 0 Then Begin
    LogLeave(EnterID);
    exit;
  End;
  For i := 0 To high(fPLayer) Do Begin
    If i = PlayerIndex Then Continue;
    If fSettings.TeamPlay And (fPLayer[i].Team = fPLayer[PlayerIndex].Team) Then Continue;
    If (Not fPLayer[i].Info.Alive) Or fPLayer[i].Info.Dying Or fPLayer[i].Flying Or (fPLayer[i].InvulnTimer > 0) Then Continue;
    If (trunc(fPLayer[i].Info.Position.x) = x) And (trunc(fPLayer[i].Info.Position.y) = y) Then Begin
      fPLayer[i].StunTimer := max(fPLayer[i].StunTimer, fModSettings.PunchStunMinMs + random(fModSettings.PunchStunMaxMs - fModSettings.PunchStunMinMs + 1));
      result := true;
    End;
  End;
  If result Then Begin
    fPLayer[PlayerIndex].PunchStunCooldown := fModSettings.PunchStunCooldownMs;
  End;
  LogLeave(EnterID);
End;

Function TServer.HandlePlayerHit(PlayerIndex: integer): Boolean;
Var
  EnterID: integer;
Begin
  EnterID := LogEnter('TServer.HandlePlayerHit');
  result := false;
  (*
   * Trefferpunkte Mod: So lange der Spieler noch mehr als einen Trefferpunkt hat, kostet ein Treffer nur einen Punkt
   * (auch bei der eigenen Bombe) und er ist danach kurz unverwundbar. Im Hurry ist jeder Treffer tödlich.
   *)
  If Not fModSettings.HitPoints Then Begin
    LogLeave(EnterID);
    exit;
  End;
  If fActualField.HurryActive() Then Begin
    LogLeave(EnterID);
    exit;
  End;
  If fPLayer[PlayerIndex].HitPoints <= 1 Then Begin
    LogLeave(EnterID);
    exit;
  End;
  fPLayer[PlayerIndex].HitPoints := fPLayer[PlayerIndex].HitPoints - 1;
  fActualField.DropCarriedBomb(fPLayer[PlayerIndex], PlayerIndex); // Mod Bomben tragen: Bei einem Treffer fällt die getragene Bombe hin
  If fModSettings.ShowHitPoints Then fPLayer[PlayerIndex].Info.HitPoints := fPLayer[PlayerIndex].HitPoints;
  fPLayer[PlayerIndex].InvulnTimer := max(fPLayer[PlayerIndex].InvulnTimer, fModSettings.InvulnTimeMs);
  HandlePlaySoundEffect(PlayerIndex, seGetBadPowerUp);
  result := true;
  LogLeave(EnterID);
End;

Procedure TServer.SendFlash(PlayerIndex, Intensity, DurationMs, FadeMs: integer);
Var
  m: TMemoryStream;
Begin
  (*
   * Mod weißer Bildschirm: Nur ein Mensch hat einen Bildschirm, KI Spieler bleiben unberührt.
   * Spielen 2 Spieler an dem PC, zeigt der Client den Flash nicht an (beide teilen sich den Bildschirm).
   *)
  If fPLayer[PlayerIndex].UID <= 0 Then exit;
  m := TMemoryStream.Create;
  m.Write(Intensity, sizeof(Intensity));
  m.Write(DurationMs, sizeof(DurationMs));
  m.Write(FadeMs, sizeof(FadeMs));
  SendChunk(miFlash, m, fPLayer[PlayerIndex].UID);
End;

Procedure TServer.HandleWhiteBomb(PlayerIndex: integer);
Var
  i, EnterID: integer;
Begin
  EnterID := LogEnter('TServer.HandleWhiteBomb');
  // Mod weiße Bombe: Alle Gegner auf dem ganzen Feld werden geflasht, nicht der Leger und nicht seine Teamkollegen
  For i := 0 To high(fPLayer) Do Begin
    If i = PlayerIndex Then Continue;
    If fSettings.TeamPlay And (fPLayer[i].Team = fPLayer[PlayerIndex].Team) Then Continue;
    If (Not fPLayer[i].Info.Alive) And (Not fPLayer[i].Info.Ghost) Then Continue; // Zuschauer (tot) nicht
    SendFlash(i, fModSettings.WhiteBombIntensity, fModSettings.WhiteBombMs, fModSettings.WhiteBombFadeMs);
  End;
  LogLeave(EnterID);
End;

Procedure TServer.HandleFlameThrowers;
Var
  i, j, k, len, dx, dy, x, y: integer;
  InBeam: Array[0..length(PlayerColors) - 1] Of integer; // Index des Werfers, in dessen Strahl der Spieler steht, -1 = in keinem
Begin
  (*
   * Mod Flammenwerfer: So lange die zweite Aktion gedrückt ist, feuert der Spieler in Blickrichtung und verbraucht dabei Tank.
   * Ein Gegner, der FlameThrowerKillMs am Stück in einem Strahl steht, wird getroffen (wie von einer Flamme).
   * Teamkollegen nur mit FlameThrowerFriendlyFire, den Werfer selbst trifft der eigene Strahl nie.
   *)
  For i := 0 To high(fPLayer) Do Begin
    InBeam[i] := -1;
  End;
  For i := 0 To high(fPLayer) Do Begin
    fPLayer[i].Info.FlameThrowerLen := 0;
    If (Not fPLayer[i].Info.Alive) Or fPLayer[i].Info.Dying Or fPLayer[i].Flying Then Continue;
    If (fPLayer[i].FlameThrowerFuel <= 0) Or (Not fPLayer[i].FlameThrowerFiring) Or (fPLayer[i].StunTimer > 0) Then Continue;
    If fActualField.CarriedBombIndex(i) <> -1 Then Continue; // Mod Bomben tragen: Mit einer Bombe in den Händen wird nicht gefeuert
    // Erst nach FlameThrowerHoldTime wird gefeuert, kürzer ist es die normale zweite Aktion
    fPLayer[i].FlameThrowerHeldMs := fPLayer[i].FlameThrowerHeldMs + FrameRate;
    If fPLayer[i].FlameThrowerHeldMs < FlameThrowerHoldTime Then Continue;
    fPLayer[i].FlameThrowerFuel := max(0, fPLayer[i].FlameThrowerFuel - FrameRate);
    dx := 0;
    dy := 0;
    Case (trunc(fPLayer[i].Info.Direction) Div 90) Of
      0: dx := 1;
      1: dy := -1;
      2: dx := -1;
      3: dy := 1;
    End;
    x := trunc(fPLayer[i].Info.Position.x);
    y := trunc(fPLayer[i].Info.Position.y);
    len := fActualField.FlameThrowerBeam(x, y, dx, dy, fModSettings.FlameThrowerRange);
    fPLayer[i].Info.FlameThrowerLen := len;
    fPLayer[i].Info.FlameThrowerColor := fPLayer[i].Info.ColorIndex;
    For j := 0 To high(fPLayer) Do Begin
      // Wie bei den Flammen: Fliegende und Teleportierende werden nicht getroffen
      If (j = i) Or (Not fPLayer[j].Info.Alive) Or fPLayer[j].Info.Dying Or fPLayer[j].Flying Or (fPLayer[j].Info.Animation = raTeleport) Then Continue;
      If fSettings.TeamPlay And (Not fModSettings.FlameThrowerFriendlyFire) And (fPLayer[j].Team = fPLayer[i].Team) Then Continue;
      For k := 1 To len Do Begin
        If (trunc(fPLayer[j].Info.Position.x) = x + k * dx) And (trunc(fPLayer[j].Info.Position.y) = y + k * dy) Then Begin
          InBeam[j] := i;
        End;
      End;
    End;
  End;
  For j := 0 To high(fPLayer) Do Begin
    // Wer den Strahl verlässt (oder unverwundbar ist), fängt wieder bei 0 an
    If (InBeam[j] = -1) Or (fPLayer[j].InvulnTimer > 0) Then Begin
      fPLayer[j].FlameThrowerExposure := 0;
      Continue;
    End;
    fPLayer[j].FlameThrowerExposure := fPLayer[j].FlameThrowerExposure + FrameRate;
    If fPLayer[j].FlameThrowerExposure >= fModSettings.FlameThrowerKillMs Then Begin
      fPLayer[j].FlameThrowerExposure := 0;
      If HandlePlayerHit(j) Then Continue; // Trefferpunkte Mod
      // Wie der Kill durch eine Flamme (TAtomicField.HandlePlayerVsMap), ein Teamkollege (Friendly Fire) zählt in der Statistik als Friendly Fire
      fPLayer[InBeam[j]].Kills := fPLayer[InBeam[j]].Kills + 1;
      If (Not fSettings.TeamPlay) Or (fPLayer[InBeam[j]].Team <> fPLayer[j].Team) Then Begin
        fPlayerStatistics.UpdatePlayerID(InBeam[j], pssKills);
      End
      Else Begin
        fPlayerStatistics.UpdatePlayerID(j, pssFriendlyFireKills);
      End;
      HandlePlaySoundEffect(j, seAtomicDie);
      HandlePlaySoundEffect(j, seOtherPlayerDied);
      HandleStatisticCallback(ssPlayerDeaths);
      fPlayerStatistics.UpdatePlayerID(j, pssDeaths);
      HandlePlayerKilled(j, InBeam[j]);
      fActualField.KillPlayer(fPLayer, j);
    End;
  End;
End;

Procedure TServer.MakeGhost(PlayerIndex: integer);
Var
  EnterID: integer;
Begin
  EnterID := LogEnter('TServer.MakeGhost');
  (*
   * Geister Mod: Der Tote läuft ab jetzt auf dem nächsten Randfeld als Geist weiter (Alive bleibt false!)
   *)
  fPLayer[PlayerIndex].Info.Ghost := true;
  fPLayer[PlayerIndex].Info.Dying := false;
  fPLayer[PlayerIndex].GhostRingPos := FieldToGhostRing(fPLayer[PlayerIndex].Info.Position);
  fPLayer[PlayerIndex].Info.Position := GhostRingToPosition(fPLayer[PlayerIndex].GhostRingPos);
  fPLayer[PlayerIndex].GhostDir := 0;
  fPLayer[PlayerIndex].GhostCount := fPLayer[PlayerIndex].GhostCount + 1;
  fPLayer[PlayerIndex].GhostTimer := fModSettings.GhostMaxTimeMs;
  fPLayer[PlayerIndex].Info.GhostTime := min(high(uint16), fPLayer[PlayerIndex].GhostTimer);
  fPLayer[PlayerIndex].Info.Animation := raStandStill;
  fPLayer[PlayerIndex].Info.Counter := 0;
  fPLayer[PlayerIndex].GhostBombActive := false;
  fPLayer[PlayerIndex].Disease := [];
  fPLayer[PlayerIndex].StunTimer := 0;
  fPLayer[PlayerIndex].InvulnTimer := 0;
  fPLayer[PlayerIndex].BrickWalkTimer := 0;
  fPLayer[PlayerIndex].Info.BrickWalk := false;
  fPLayer[PlayerIndex].StartGlove := false;
  fPLayer[PlayerIndex].Action := aaNone;
  LogLeave(EnterID);
End;

Procedure TServer.HandleGhostRevive(GhostIndex: integer);
Var
  p: TPoint;
  EnterID: integer;
Begin
  EnterID := LogEnter('TServer.HandleGhostRevive');
  If Not fPLayer[GhostIndex].Info.Ghost Then Begin
    LogLeave(EnterID);
    exit;
  End;
  (*
   * Der Geist kommt an seiner Startposition (bzw. dem nächsten freien Feld) zurück,
   * und zwar wie zu Rundenbeginn, seine Items wurden ja beim Sterben verteilt.
   *)
  p := fActualField.FindFreeField(trunc(fPLayer[GhostIndex].StartPosition.x), trunc(fPLayer[GhostIndex].StartPosition.y));
  RespawnPlayer(GhostIndex, p, fModSettings.GhostReviveInvulnMs);
  log('Ghost revived: ' + fPLayer[GhostIndex].UserName, llInfo);
  LogLeave(EnterID);
End;

Procedure TServer.RespawnPlayer(Index: integer; Position: TPoint;
  InvulnMs: integer);
Var
  pu: TPowerUps;
Begin
  (*
   * Der Spieler kommt auf Position zurück, und zwar wie zu Rundenbeginn, seine Items wurden ja beim Sterben verteilt.
   * Benutzt von den Geistern (HandleGhostRevive) und dem Respawn im Spielmodus Hunter (HandleHunter).
   *)
  fPLayer[Index].Info.Ghost := false;
  fPLayer[Index].Info.GhostTime := 0;
  fPLayer[Index].Info.Alive := true;
  fPLayer[Index].Info.Dying := false;
  fPLayer[Index].Info.Position := v2(Position.x + 0.5, Position.y + 0.5);
  fPLayer[Index].Info.Animation := raStandStill;
  fPLayer[Index].Info.Counter := 0;
  fPLayer[Index].Flying := false;
  fPLayer[Index].IsInHohle := false;
  fPLayer[Index].Disease := []; // Vor SetPlayerPowers, sonst würde die Geschwindigkeit von dSuperSlow gemerkt
  fPLayer[Index].DiseaseCounter := 0;
  fPLayer[Index].StunTimer := 0;
  fPLayer[Index].BrickWalkTimer := 0;
  fPLayer[Index].WhiteBombs := 0;
  fPLayer[Index].FlameThrowerFuel := 0;
  fPLayer[Index].FlameThrowerExposure := 0;
  fPLayer[Index].Info.BrickWalk := false;
  fPLayer[Index].InvulnTimer := InvulnMs;
  fPLayer[Index].RespawnTimer := 0;
  fPLayer[Index].Action := aaNone; // Eine während des Todes gedrückte Aktion würde sonst sofort ausgeführt (z.B. eine Bombe gelegt)
  // Bomben, die der Spieler vor seinem Tod gelegt hat und die noch liegen, geben beim Explodieren eine Bombe zurück -> SetPlayerPowers
  SetPlayerPowers(Index, PowersFromScheme(fSettings.Scheme));
  For pu In TPowerUps Do Begin
    fPLayer[Index].PowerUpCounter[pu] := 0;
  End;
  fPLayer[Index].HitPoints := fPLayer[Index].MaxHitPoints;
  If fModSettings.ShowHitPoints Then fPLayer[Index].Info.HitPoints := fPLayer[Index].HitPoints;
  HandlePlaySoundEffect(Index, seGetGoodPowerUp);
End;

Procedure TServer.SetPlayerPowers(Index: integer;
  Const NewPowers: TAtomicPowers);
Var
  Placed: integer;
  Speed: Single;
Begin
  (*
   * Explodiert eine liegende Bombe, bekommt der Spieler AvailableBombs + 1 zurück (siehe TAtomicField.HandleBombs).
   * Damit die Anzahl danach stimmt, bleiben die gerade liegenden Bomben von den neuen Bomben abgezogen,
   * AvailableBombs darf dabei auch negativ werden.
   *)
  Placed := fPLayer[Index].Powers.OverAllBombs - fPLayer[Index].Powers.AvailableBombs;
  If dSuperSlow In fPLayer[Index].Disease Then Begin
    // Der Spieler bleibt langsam, nach dem Heilen bekommt er die neue Geschwindigkeit
    Speed := fPLayer[Index].Powers.Speed;
    fPLayer[Index].BeforeSlowDiseaseSpeed := NewPowers.Speed;
    fPLayer[Index].Powers := NewPowers;
    fPLayer[Index].Powers.Speed := Speed;
  End
  Else Begin
    fPLayer[Index].Powers := NewPowers;
  End;
  fPLayer[Index].Powers.AvailableBombs := fPLayer[Index].Powers.OverAllBombs - Placed;
End;

Function TServer.HunterActive: Boolean;
Begin
  result := EffectiveGameMode(fModSettings, fSettings.TeamPlay) = gmHunter;
End;

Function TServer.HunterRespawnActive: Boolean;
Begin
  result := HunterActive() And fModSettings.HunterRespawn;
End;

Function TServer.HuntedImmune(PlayerIndex: integer): Boolean;
Begin
  result := fModSettings.HuntedNoDiseases And (PlayerIndex >= 0) And (PlayerIndex = fHuntedIndex) And HunterActive();
End;

Function TServer.PickRandomHunted(Exclude: integer): integer;
Var
  Candidates: Array[0..length(PlayerColors) - 1] Of integer;
  i, cnt: integer;
Begin
  cnt := 0;
  For i := 0 To high(fPLayer) Do Begin
    If (i = Exclude) Or (fPLayer[i].UID = NoPlayer) Or (Not fPLayer[i].Info.Alive) Or fPLayer[i].Info.Dying Then Continue;
    Candidates[cnt] := i;
    inc(cnt);
  End;
  If cnt = 0 Then Begin
    result := -1;
  End
  Else Begin
    result := Candidates[random(cnt)];
  End;
End;

Function TServer.PickStartHunted: integer;
Var
  Candidates: Array[0..length(PlayerColors) - 1] Of integer;
  i, cnt, best: integer;
Begin
  If fModSettings.HuntedStart <> HuntedStartLeader Then Begin
    result := PickRandomHunted(-1);
    exit;
  End;
  // Der mit dem höchsten Score, bei Gleichstand zufällig
  cnt := 0;
  best := -1;
  For i := 0 To high(fPLayer) Do Begin
    If (fPLayer[i].UID = NoPlayer) Or (Not fPLayer[i].Info.Alive) Then Continue;
    If fPLayer[i].Score > best Then Begin
      best := fPLayer[i].Score;
      cnt := 0;
    End;
    If fPLayer[i].Score = best Then Begin
      Candidates[cnt] := i;
      inc(cnt);
    End;
  End;
  If cnt = 0 Then Begin
    result := -1;
  End
  Else Begin
    result := Candidates[random(cnt)];
  End;
End;

Procedure TServer.SetHunted(NewIndex: integer);
Var
  OldIndex, i, EnterID: integer;
  p: TAtomicPowers;
  pu: TPowerUps;
Begin
  EnterID := LogEnter(format('TServer.SetHunted (%d)', [NewIndex]));
  OldIndex := fHuntedIndex;
  fHuntedIndex := NewIndex;
  (*
   * 1. Der bisherige Gejagte verliert seine Items. Meist ist er gerade gestorben, dann bekommt er
   *    mit HuntedLoseItemsRestore seinen Zustand von vorher erst beim Respawn zurück (HandleHunter).
   *)
  If (OldIndex >= 0) And (OldIndex <> NewIndex) Then Begin
    If fModSettings.HuntedLoseItems = HuntedLoseItemsScheme Then Begin
      p := PowersFromScheme(fSettings.Scheme);
    End
    Else Begin
      p := fPLayer[OldIndex].PowersBeforeHunted;
    End;
    If fPLayer[OldIndex].Info.Alive And (Not fPLayer[OldIndex].Info.Dying) Then Begin
      SetPlayerPowers(OldIndex, p);
    End
    Else Begin
      // Beim Respawn bekommt er p (bei HuntedLoseItemsScheme sind das die Werte vom Respawn), so behält er mit HunterKeepItems nicht die Items des Gejagten
      fPLayer[OldIndex].PowersBeforeHunted := p;
      fPLayer[OldIndex].RespawnBeforeHunted := true;
    End;
  End;
  For i := 0 To high(fPLayer) Do Begin
    fPLayer[i].Info.Hunted := i = NewIndex;
  End;
  If NewIndex < 0 Then Begin
    log('Nobody is hunted', llInfo);
    LogLeave(EnterID);
    exit;
  End;
  (*
   * 2. Der neue Gejagte, sein Zustand wird gemerkt (ohne die Verlangsamung von dSuperSlow).
   *    Bleibt er nach dem Respawn der Gejagte (HuntedLostKeep), gilt der Zustand von vorher weiter.
   *)
  fPLayer[NewIndex].RespawnBeforeHunted := false;
  If OldIndex <> NewIndex Then Begin
    fPLayer[NewIndex].PowersBeforeHunted := fPLayer[NewIndex].Powers;
    If dSuperSlow In fPLayer[NewIndex].Disease Then Begin
      fPLayer[NewIndex].PowersBeforeHunted.Speed := fPLayer[NewIndex].BeforeSlowDiseaseSpeed;
    End;
    (*
     * Bekommt er den Zustand später zurück, sind seine bisher gesammelten Items darin "geparkt",
     * sie werden bei seinem Tod dann nicht noch zusätzlich auf dem Feld verteilt.
     *)
    If fModSettings.HuntedLoseItems = HuntedLoseItemsRestore Then Begin
      For pu In TPowerUps Do Begin
        fPLayer[NewIndex].PowerUpCounter[pu] := 0;
      End;
    End;
  End;
  If fModSettings.HuntedNoDiseases And (fPLayer[NewIndex].Disease <> []) Then Begin
    If dSuperSlow In fPLayer[NewIndex].Disease Then Begin
      fPLayer[NewIndex].Powers.Speed := fPLayer[NewIndex].BeforeSlowDiseaseSpeed;
    End;
    fPLayer[NewIndex].Disease := [];
    fPLayer[NewIndex].DiseaseCounter := 0;
  End;
  p := PowersFromScheme(fSettings.Scheme);
  ApplyStartItems(p, fModSettings.HuntedItems);
  SetPlayerPowers(NewIndex, p);
  fPLayer[NewIndex].InvulnTimer := max(fPLayer[NewIndex].InvulnTimer, fModSettings.HuntedInvulnMs); // Das Blinken macht UpdateAllClients
  HandlePlaySoundEffect(NewIndex, seGetGoodPowerUp);
  log('Hunted: ' + fPLayer[NewIndex].UserName + ' (' + inttostr(NewIndex) + ')', llInfo);
  LogLeave(EnterID);
End;

Procedure TServer.HandlePlayerKilled(Victim, Killer: integer);
Var
  i, EnterID: integer;
Begin
  (*
   * Wird direkt vor KillPlayer aufgerufen (Flamme, Flammenwerfer, Hurry), Killer = -1 niemand.
   * Spielmodus Hunter: Wer den Gejagten erwischt, wird der neue Gejagte.
   *)
  If Not HunterActive() Then exit;
  If (Victim <> fHuntedIndex) Or (Victim < 0) Then exit;
  EnterID := LogEnter(format('TServer.HandlePlayerKilled (%d, %d)', [Victim, Killer]));
  If (Killer >= 0) And (Killer <> Victim) And fPLayer[Killer].Info.Alive And (Not fPLayer[Killer].Info.Dying) Then Begin
    fPLayer[Killer].HuntedKills := fPLayer[Killer].HuntedKills + 1;
    SetHunted(Killer);
  End
  Else Begin
    // Ist der Killer schon tot (z.B. die Bombe explodiert erst nach seinem Tod), zählt der Treffer trotzdem für die Wertung
    If (Killer >= 0) And (Killer <> Victim) Then fPLayer[Killer].HuntedKills := fPLayer[Killer].HuntedKills + 1;
    // Kein (lebender) fremder Killer
    If (fModSettings.HuntedLost = HuntedLostKeep) And fModSettings.HunterRespawn Then Begin
      // Er bleibt der Gejagte, nach dem Respawn bekommt er die Items wieder (HandleHunter)
    End
    Else Begin
      i := PickRandomHunted(Victim);
      If i >= 0 Then SetHunted(i); // Gibt es keinen, bleibt er es bis sich einer findet (HandleHunter)
    End;
  End;
  LogLeave(EnterID);
End;

Procedure TServer.HandleHunter;
Var
  i: integer;
  AvoidPos: TPoint;
Begin
  If Not HunterActive() Then exit;
  // 1. Respawn der Toten
  For i := 0 To high(fPLayer) Do Begin
    If fPLayer[i].RespawnTimer <= 0 Then Continue;
    If (fPLayer[i].UID = NoPlayer) Or fPLayer[i].Info.Alive Then Begin // Der Spieler hat das Spiel verlassen
      fPLayer[i].RespawnTimer := 0;
      Continue;
    End;
    fPLayer[i].RespawnTimer := fPLayer[i].RespawnTimer - FrameRate;
    If fPLayer[i].RespawnTimer > 0 Then Continue;
    // Möglichst weit weg vom Gejagten, gibt es keinen lebenden ist jedes Feld weit genug weg
    AvoidPos := point(-2 * FieldWidth, -2 * FieldHeight);
    If (fHuntedIndex >= 0) And (fHuntedIndex <> i) And fPLayer[fHuntedIndex].Info.Alive Then Begin
      AvoidPos := point(trunc(fPLayer[fHuntedIndex].Info.Position.x), trunc(fPLayer[fHuntedIndex].Info.Position.y));
    End;
    RespawnPlayer(i, fActualField.FindRespawnField(AvoidPos), fModSettings.HunterRespawnInvulnMs);
    log('Respawn: ' + fPLayer[i].UserName + ' (' + inttostr(i) + ')', llInfo);
    If i = fHuntedIndex Then Begin
      SetHunted(i); // HuntedLostKeep: Er ist weiterhin der Gejagte und bekommt die Items wieder
    End
    Else If fPLayer[i].RespawnBeforeHunted Then Begin
      // Der frühere Gejagte startet mit seinem Zustand von bevor er der Gejagte wurde (bzw. den Werten des Schemes), mit HunterKeepItems ein Jäger mit seinen Items
      SetPlayerPowers(i, fPLayer[i].PowersBeforeHunted);
      fPLayer[i].RespawnBeforeHunted := false;
    End;
  End;
  // 2. Es gibt keinen (lebenden) Gejagten mehr, dann wird einer bestimmt, sobald es wieder jemanden gibt
  If (fHuntedIndex < 0) Or
    ((Not fPLayer[fHuntedIndex].Info.Alive) And ((fPLayer[fHuntedIndex].RespawnTimer <= 0) Or (fModSettings.HuntedLost <> HuntedLostKeep))) Then Begin
    i := PickRandomHunted(fHuntedIndex);
    If i >= 0 Then SetHunted(i);
  End;
  // 3. Die Zeit als Gejagter
  If (fHuntedIndex >= 0) And fPLayer[fHuntedIndex].Info.Alive And (Not fPLayer[fHuntedIndex].Info.Dying) Then Begin
    fPLayer[fHuntedIndex].HuntedTimeMs := min(fPLayer[fHuntedIndex].HuntedTimeMs + FrameRate, high(Integer) - FrameRate);
  End;
  For i := 0 To high(fPLayer) Do Begin
    fPLayer[i].Info.HuntedTime := min(high(uint16), fPLayer[i].HuntedTimeMs Div 1000);
  End;
End;

Procedure TServer.HandleGhosts;
Var
  i, dx, dy, n, d, cur: integer;
  p, np, e, t: TPoint;
  target: Single;
Begin
  For i := 0 To high(fPLayer) Do Begin
    If Not fPLayer[i].Info.Ghost Then Continue;
    (*
     * Mit Beginn des Hurry sind alle Geister weg, es gibt dann kein Zurück mehr.
     * Ein Geist, dessen Spieler das Spiel verlassen hat und zur KI wurde (LostPlayersRevertToAI), verschwindet,
     * denn die KI wird nur für lebende Spieler aufgerufen und der Geist würde nur noch herum stehen.
     *)
    If fActualField.HurryActive() Or (fPLayer[i].UID = AIPlayer) Then Begin
      fPLayer[i].Info.Ghost := false;
      Continue;
    End;
    (*
     * Trifft ein Geist innerhalb von GhostMaxTimeMs keinen Gegner, verschwindet er endgültig.
     * Eine schon geworfene Geisterbombe explodiert noch, belebt aber nicht mehr (siehe HandlePlayerVsMap).
     *)
    If fModSettings.GhostMaxTimeMs > 0 Then Begin
      fPLayer[i].GhostTimer := fPLayer[i].GhostTimer - FrameRate;
      If fPLayer[i].GhostTimer <= 0 Then Begin
        fPLayer[i].Info.Ghost := false;
        fPLayer[i].Info.GhostTime := 0;
        log('Ghost vanished: ' + fPLayer[i].UserName, llInfo);
        Continue;
      End;
      fPLayer[i].Info.GhostTime := min(high(uint16), fPLayer[i].GhostTimer);
    End;
    // Die Rahmenposition, auf der der Geist gerade (am ehesten) steht
    cur := round(fPLayer[i].GhostRingPos) Mod GhostRingLength;
    p := GhostRingToField(cur);
    (*
     * Bewegen: Der Geist läuft fließend zur benachbarten Rahmenposition, die in der gewünschten Richtung liegt
     * (um die Ecke herum zählt auch die Nachbarposition, die nur in einer der beiden Richtungen passt)
     *)
    dx := 0;
    dy := 0;
    Case fPLayer[i].MoveState Of
      msLeft: dx := -1;
      msRight: dx := 1;
      msUp: dy := -1;
      msDown: dy := 1;
    End;
    If (dx <> 0) Or (dy <> 0) Then Begin
      fPLayer[i].Info.Animation := raWalk;
      If dx = 1 Then fPLayer[i].Info.Direction := 0;
      If dy = -1 Then fPLayer[i].Info.Direction := 90;
      If dx = -1 Then fPLayer[i].Info.Direction := 180;
      If dy = 1 Then fPLayer[i].Info.Direction := 270;
    End;
    d := 0;
    If (dx <> 0) Or (dy <> 0) Then Begin
      For n := -1 To 1 Do Begin
        If n = 0 Then Continue;
        np := GhostRingToField(cur + n);
        If ((dx <> 0) And (sign(np.x - p.x) = dx)) Or ((dy <> 0) And (sign(np.y - p.y) = dy)) Then Begin
          d := n;
          break;
        End;
      End;
    End;
    If d <> 0 Then Begin
      fPLayer[i].GhostDir := d;
      fPLayer[i].GhostRingPos := fPLayer[i].GhostRingPos + d * GhostSpeed * FrameRate / 1000;
    End
    Else If (abs(fPLayer[i].GhostRingPos - round(fPLayer[i].GhostRingPos)) > 0.001) And (fPLayer[i].GhostDir <> 0) Then Begin
      (*
       * Ein Geist bleibt nie zwischen zwei Rahmenpositionen stehen,
       * er läuft in seiner bisherigen Richtung bis zur nächsten weiter und bleibt dort stehen.
       *)
      If fPLayer[i].GhostDir > 0 Then Begin
        target := trunc(fPLayer[i].GhostRingPos) + 1;
        fPLayer[i].GhostRingPos := min(target, fPLayer[i].GhostRingPos + GhostSpeed * FrameRate / 1000);
      End
      Else Begin
        target := trunc(fPLayer[i].GhostRingPos);
        fPLayer[i].GhostRingPos := max(target, fPLayer[i].GhostRingPos - GhostSpeed * FrameRate / 1000);
      End;
    End
    Else Begin
      fPLayer[i].GhostRingPos := round(fPLayer[i].GhostRingPos);
      fPLayer[i].GhostDir := 0;
      fPLayer[i].Info.Animation := raStandStill;
      // Im Stehen schaut der Geist immer ins Feld
      p := GhostRingToField(round(fPLayer[i].GhostRingPos) Mod GhostRingLength);
      If p.y = -1 Then fPLayer[i].Info.Direction := 270;
      If p.y = FieldHeight Then fPLayer[i].Info.Direction := 90;
      If p.x = -1 Then fPLayer[i].Info.Direction := 0;
      If p.x = FieldWidth Then fPLayer[i].Info.Direction := 180;
    End;
    If fPLayer[i].GhostRingPos < 0 Then fPLayer[i].GhostRingPos := fPLayer[i].GhostRingPos + GhostRingLength;
    If fPLayer[i].GhostRingPos >= GhostRingLength Then fPLayer[i].GhostRingPos := fPLayer[i].GhostRingPos - GhostRingLength;
    cur := round(fPLayer[i].GhostRingPos) Mod GhostRingLength;
    p := GhostRingToField(cur);
    fPLayer[i].Info.Position := GhostRingToPosition(fPLayer[i].GhostRingPos);
    (*
     * Werfen: Von der Rahmenposition p senkrecht ins Feld, immer nur eine Bombe gleichzeitig.
     * Die Bombe startet auf dem ersten Feld (e) und landet GhostThrowDistance Felder weiter.
     *)
    If (fPLayer[i].Action In [aaFirst, aaFirstDouble]) And (Not fPLayer[i].GhostBombActive) And fActualField.BombsEnabled Then Begin
      dx := 0;
      dy := 0;
      If p.y = -1 Then dy := 1;
      If p.y = FieldHeight Then dy := -1;
      If p.x = -1 Then dx := 1;
      If p.x = FieldWidth Then dx := -1;
      e := point(p.x + dx, p.y + dy);
      t := point(e.x + GhostThrowDistance * dx, e.y + GhostThrowDistance * dy);
      If fActualField.AddGhostBomb(i, fPLayer[i].Info.ColorIndex, fModSettings.GhostFlameLen, e, t) Then Begin
        fPLayer[i].GhostBombActive := true;
      End;
    End;
    fPLayer[i].Action := aaNone;
  End;
End;

Procedure TServer.HandleDebugCommand(Const Stream: TStream; UID: integer);
Var
  PlayerIndex, EnterID, i: integer;
  Command: TModTestCommand;
  s: String;
Begin
  EnterID := LogEnter('TServer.HandleDebugCommand');
  PlayerIndex := -1;
  Command := mtHurry;
  Stream.Read(Command, sizeof(Command));
  Stream.Read(PlayerIndex, sizeof(PlayerIndex));
  (*
   * Test Befehle nur, wenn der Server den Mod Test Modus erlaubt und nur vom Master, alles andere wird verworfen
   *)
  If Not fModSettings.ModTestMode Then Begin
    log('Mod test command rejected, mod test mode is disabled (uid: ' + inttostr(UID) + ')', llWarning);
    LogLeave(EnterID);
    exit;
  End;
  If UID <> fSettings.MasterUid Then Begin
    log('Mod test command rejected, only the master is allowed (uid: ' + inttostr(UID) + ')', llWarning);
    LogLeave(EnterID);
    exit;
  End;
  If fpausing Then Begin
    log('Mod test command rejected, the game is paused', llWarning);
    LogLeave(EnterID);
    exit;
  End;
  If (fGameState <> gsPlaying) Or (PlayerIndex < 0) Or (PlayerIndex > high(fPLayer)) Then Begin
    LogLeave(EnterID);
    exit;
  End;
  // Nur der Geist Befehl darf auch auf einen Geist angewendet werden (zurück ins Spiel holen)
  If ((Not fPLayer[PlayerIndex].Info.Alive) Or (fPLayer[PlayerIndex].Info.Dying)) And
    (Not ((Command = mtGhost) And fPLayer[PlayerIndex].Info.Ghost)) Then Begin
    LogLeave(EnterID);
    exit;
  End;
  (*
   * Die Test Befehle prüfen bewusst nicht auf HurryActive o.ä. damit man Randfälle gezielt erzeugen kann
   *)
  s := '';
  Case Command Of
    mtPositiveDisease: Begin
        fPLayer[PlayerIndex].InvulnTimer := max(fPLayer[PlayerIndex].InvulnTimer, fModSettings.PositiveMinMs + random(fModSettings.PositiveMaxMs - fModSettings.PositiveMinMs + 1));
        HandlePlaySoundEffect(PlayerIndex, seGetGoodPowerUp);
        s := 'positive disease';
      End;
    mtHitMe: Begin
        If HandlePlayerHit(PlayerIndex) Then Begin
          s := 'hit, ' + inttostr(fPLayer[PlayerIndex].HitPoints) + ' hit points left';
        End
        Else Begin
          HandlePlaySoundEffect(PlayerIndex, seAtomicDie);
          HandlePlayerKilled(PlayerIndex, -1);
          fActualField.KillPlayer(fPLayer, PlayerIndex);
          s := 'hit, player died';
        End;
      End;
    mtGhost: Begin
        If fPLayer[PlayerIndex].Info.Ghost Then Begin
          HandleGhostRevive(PlayerIndex);
          s := 'ghost revived';
        End
        Else Begin
          // Wie ein normaler Tod, nur ohne Todesanimation
          fPLayer[PlayerIndex].Info.Alive := false;
          fActualField.RepopulatePlayersCollectedPowerUps(fPLayer, PlayerIndex);
          MakeGhost(PlayerIndex);
          s := 'ghost';
        End;
      End;
    mtHurry: Begin
        If (fPlayingTimedesc = -1000) Or (fPlayingTimedesc > 80000) Then Begin
          fPlayingTimedesc := 80000; // Ab hier beginnt HurryHandling die Steine zu setzen
          SendChunk(miShowHurry, Nil, 0);
        End;
        s := 'hurry started';
      End;
    mtStun: Begin
        fPLayer[PlayerIndex].StunTimer := max(fPLayer[PlayerIndex].StunTimer, fModSettings.StunMinMs + random(fModSettings.StunMaxMs - fModSettings.StunMinMs + 1));
        s := 'stun';
      End;
    mtAllItems: Begin
        ApplyStartItems(fPLayer[PlayerIndex].Powers, 'kick,punch,grab,bomb*3,flame*3');
        If fModSettings.FlameThrower Then fPLayer[PlayerIndex].FlameThrowerFuel := fPLayer[PlayerIndex].FlameThrowerFuel + fModSettings.FlameThrowerFuelMs;
        HandlePlaySoundEffect(PlayerIndex, seGetGoodPowerUp);
        s := 'all items';
      End;
    mtMaxHitPoints: Begin
        fPLayer[PlayerIndex].HitPoints := fPLayer[PlayerIndex].MaxHitPoints;
        If fModSettings.ShowHitPoints Then fPLayer[PlayerIndex].Info.HitPoints := fPLayer[PlayerIndex].HitPoints;
        s := 'hit points: ' + inttostr(fPLayer[PlayerIndex].HitPoints);
      End;
    mtBrickWalk: Begin
        fPLayer[PlayerIndex].BrickWalkTimer := max(fPLayer[PlayerIndex].BrickWalkTimer, fModSettings.BrickWalkMinMs + random(fModSettings.BrickWalkMaxMs - fModSettings.BrickWalkMinMs + 1));
        HandlePlaySoundEffect(PlayerIndex, seGetGoodPowerUp);
        s := 'walk through bricks';
      End;
    mtFlash: Begin
        SendFlash(PlayerIndex, fModSettings.FlashDiseaseIntensity, fModSettings.FlashDiseaseMs, fModSettings.FlashDiseaseFadeMs);
        s := 'white screen';
      End;
    mtSpawnItems: Begin
        (*
         * Je 2 Items der neuen Mods: weiße Bombe, Flammenwerfer, Box Item (Boxhandschuh) und Krankheit (positive Krankheit, durch Steine laufen, weißer Bildschirm)
         *)
        For i := 1 To 2 Do Begin
          fActualField.SpawnTestItem(fPLayer, puExtraBomb, true, false);
          fActualField.SpawnTestItem(fPLayer, puLongerFlameLength, false, true);
          fActualField.SpawnTestItem(fPLayer, puCanPunch, false, false);
          fActualField.SpawnTestItem(fPLayer, puDisease, false, false);
        End;
        s := 'mod items spawned';
      End;
    mtWhiteBomb: Begin
        fPLayer[PlayerIndex].WhiteBombs := fPLayer[PlayerIndex].WhiteBombs + 1;
        HandlePlaySoundEffect(PlayerIndex, seGetGoodPowerUp);
        s := 'white bomb';
      End;
    mtGiveGlove: Begin
        // Wie das Item, Handschuh und Spooger schließen sich aus
        fPLayer[PlayerIndex].Powers.CanGrabBombs := true;
        fPLayer[PlayerIndex].Powers.CanSpooger := false;
        HandlePlaySoundEffect(PlayerIndex, seGetGoodPowerUp);
        s := 'glove';
      End;
  End;
  log('Mod test command for player ' + fPLayer[PlayerIndex].UserName + ': ' + s, llInfo);
  LogLeave(EnterID);
End;

Procedure TServer.HandleSwitchToWaitForPlayersToConnect;
Var
  cnt, i, EnterID: Integer;
Begin
  EnterID := LogEnter('TServer.HandleSwitchToWaitForPlayersToConnect');
  fGameState := gsWaitForPlayersToConnect;
  fConnectedClientCount := 0;
  cnt := GetActivePlayerCount();
  For i := 0 To high(fPLayer) Do Begin
    fPLayer[i].UID := NoPlayer;
    fPLayer[i].UserName := '';
    fPLayer[i].Kills := 0;
    fPLayer[i].Score := 0;
  End;
  // Also logged in clients without a player slot have to go back to the main menu
  If assigned(fChunkManager) And ((cnt > 0) Or (length(fUidInfos) > 0)) Then Begin
    SendChunk(miCommandoBackToMainMenu, Nil, 0);
  End;
  // Everyone has to log in again, a client that is still connected (e.g. victory screen) no longer counts as logged in
  setlength(fUidInfos, 0);
  // TODO: Klären was noch alles zurück gesetzt werden muss ..
  fSettings.MasterUid := -1;
  fActualField := Nil;
  fHuntedIndex := -1;
  fSettings.LastWinsToWinMatch := 3; // Default der Clients
  // Die Mods gehören zum Master, der nächste Master schickt seine eigenen
  ModSettingsDefaults(fModSettings);
  ApplyModSettingsToFields();
  LogLeave(EnterID);
End;

Procedure TServer.HandleUpdateFieldSetup(Const Stream: TStream; Uid: integer);
Var
  FieldName: String;
  FieldHash: UInt64;
  Wins, i, EnterID: INteger;
  m: TMemoryStream;
Begin
  EnterID := LogEnter('TServer.HandleUpdateFieldSetup');
  m := TMemoryStream.Create;
  m.CopyFrom(Stream, Stream.Size - Stream.Position);
  m.Position := 0;
  FieldName := m.ReadAnsiString;
  FieldHash := 0;
  Wins := 0;
  m.Read(FieldHash, SizeOf(FieldHash));
  m.Read(Wins, SizeOf(Wins));

  For i := 0 To high(fFields) Do Begin
    If (fFields[i].Name = FieldName)
      And (fFields[i].Hash = FieldHash) Then Begin
      fActualField := fFields[i];
      fSettings.LastWinsToWinMatch := Wins;
      // Weiterleiten an alle Clients,
      // !! Achtung, das ist doppelt implementiert (siehe TServer.HandleStartRound;);
      m.Position := 0;
      SendChunk(miUpdateFieldSetup, m, -uid);
      LogLeave(EnterID);
      exit;
    End;
  End;
  (*
   * Unknown field: only the sender gets a message, the selected field and all other players stay as they are
   *)
  m.free;
  Log('Error, could not find field: ' + FieldName, llError);
  SendSplashMessage('Error, the server does not know the field "' + FieldName + '".', Uid);
  LogLeave(EnterID);
End;

Procedure TServer.HandleReceiveHeartBeat(p: integer; t: int64);
Var
  i: Integer;
Begin
  If (fGameState <> gsPlaying) Or (p <= 0) Then exit;
  (*
   * t is the echo of the timestamp the server sent (CheckSynchrons): a value from the future is not possible,
   * and an older echo than the last one (or garbage like 0) must not move the time back.
   *)
  If t > int64(GetTickCount64) Then t := GetTickCount64;
  For i := 0 To high(fPLayer) Do Begin
    If (fPLayer[i].UID = p) And (t > int64(fPLayer[i].LastSynchronTimeStamp)) Then Begin
      fPLayer[i].LastSynchronTimeStamp := t;
    End;
  End;
End;

Procedure TServer.HandleClientKeyEvent(Const Stream: TStream; Uid: integer);
Var
  Player: integer;
  p: TPoint;
  Double, State: Boolean;
  Key: TAtomicKey;
Begin
  If fpausing Or (fGameState <> gsPlaying) Then exit;
  player := -1;
  State := false;
  Double := false;
  key := akFirstAction;
  stream.Read(Player, sizeof(Player));
  stream.Read(State, sizeof(State));
  stream.Read(key, sizeof(key));
  stream.Read(Double, sizeof(Double));
  If (player < 0) Or (Player > high(fPLayer)) Or (fPLayer[Player].UID <> Uid) Then exit;
  fPLayer[Player].IdleTimer := 0; // Der Spieler hat eine Eingabe gemacht -> reset des Idle Timers ;)
  If State Then Begin
    If dInvertedKeyboard In fPLayer[Player].Disease Then Begin
      Case key Of
        akUp: key := akDown;
        akDown: key := akUp;
        akLeft: key := akRight;
        akRight: key := akLeft;
      End;
    End;
    Case Key Of
      akUp: fPLayer[Player].MoveState := msUp;
      akDown: fPLayer[Player].MoveState := msDown;
      akLeft: fPLayer[Player].MoveState := msLeft;
      akRight: fPLayer[Player].MoveState := msRight;
      akFirstAction: Begin
          fPLayer[Player].FirstActionHeld := true; // Mod Bomben tragen, so lange bis die Taste los gelassen wird
          (*
           * Mod Bomben tragen: Drücken und dann halten ist langsamer als ein Doppelklick, mit dem Handschuh
           * zählt deshalb auch ein etwas späterer 2. Druck als doppelt (der Spooger bleibt beim Client Wert).
           *)
          p := point(trunc(fPLayer[Player].Info.Position.x), trunc(fPLayer[Player].Info.Position.y));
          // Nur auf dem selben Feld, sonst wird aus schnellem Legen beim Laufen ein Aufheben der gerade gelegten Bombe
          If fModSettings.CarryBomb And fPLayer[Player].Powers.CanGrabBombs And
            (GetTickCount64 - fPLayer[Player].LastFirstActionDown < CarryBombDoubleTime) And
            (p.x = fPLayer[Player].LastFirstActionTile.x) And (p.y = fPLayer[Player].LastFirstActionTile.y) Then Double := true;
          fPLayer[Player].LastFirstActionDown := GetTickCount64;
          fPLayer[Player].LastFirstActionTile := p;
          If (Not (dNoBombs In fPLayer[Player].Disease)) Then Begin
            If Double Then Begin
              fPLayer[Player].Action := aaFirstDouble;
            End
            Else Begin
              fPLayer[Player].Action := aaFirst;
            End;
          End;
        End;
      akSecondAction: Begin
          // Mod Flammenwerfer, so lange bis die Taste los gelassen wird (die Tastenwiederholung startet die Zeit nicht neu)
          If Not fPLayer[Player].FlameThrowerFiring Then fPLayer[Player].FlameThrowerHeldMs := 0;
          fPLayer[Player].FlameThrowerFiring := true;
          // Mod Flammenwerfer: Mit Tank entscheidet erst das Loslassen, ob es die normale zweite Aktion war (kurz) oder Feuern (lang)
          If (Not (dNoBombs In fPLayer[Player].Disease)) And (fPLayer[Player].FlameThrowerFuel <= 0) Then Begin
            If Double Then Begin
              fPLayer[Player].Action := aaSecondDouble;
            End
            Else Begin
              fPLayer[Player].Action := aaSecond;
            End;
          End;
        End;
    End;
  End
  Else Begin
    If key = akSecondAction Then Begin
      // Mod Flammenwerfer: Der Client meldet das Loslassen der zweiten Aktion, das darf die Bewegung nicht stoppen
      // Kurz gedrückt ist es die normale zweite Aktion (z.B. Zeitbomben zünden)
      If fPLayer[Player].FlameThrowerFiring And (fPLayer[Player].FlameThrowerFuel > 0) And
        (fPLayer[Player].FlameThrowerHeldMs < FlameThrowerHoldTime) And (Not (dNoBombs In fPLayer[Player].Disease)) Then Begin
        fPLayer[Player].Action := aaSecond;
      End;
      fPLayer[Player].FlameThrowerFiring := false;
    End
    Else If key = akFirstAction Then Begin
      // Mod Bomben tragen: Der Client meldet das Loslassen der ersten Aktion, das darf die Bewegung auch nicht stoppen
      fPLayer[Player].FirstActionHeld := false;
    End
    Else Begin
      // Nur die "Cursor" werden false gemacht -> immer Stillstand
      fPLayer[Player].MoveState := msStill;
    End;
  End;
End;

Procedure TServer.RefreshAllPlayerStats(Uid: integer);
Var
  m: TMemoryStream;
  j, i: Integer;
  k: TKeySet;
Begin
  m := TMemoryStream.Create;
  // Einfügen aller Spielerinformationen, dass diese übernommen werden können (z.B. nach Load Game)
  j := length(fPLayer);
  m.write(j, sizeof(j));
  For i := 0 To high(fPLayer) Do Begin
    // Vor dem Senden, so bekommt jeder Platz, der zur KI wird, ihren Namen (egal auf welchem Weg)
    If fPLayer[i].UID = AIPlayer Then fPLayer[i].UserName := AiSlotName(i);
    j := fPLayer[i].UID;
    m.write(j, sizeof(j));
    k := fPLayer[i].Keyboard;
    m.write(k, sizeof(k));
    j := fPLayer[i].Kills;
    m.write(j, sizeof(j));
    j := fPLayer[i].Score;
    m.write(j, sizeof(j));
    m.WriteAnsiString(fPLayer[i].UserName);
  End;
  SendChunk(miRefreshPlayerStats, m, UID);
End;

Procedure TServer.PlayerLeaves(PlayerUid: integer);
Var
  t0, t1, i, cnt, c, EnterID: integer;
  m: TMemoryStream;
Begin
  EnterID := LogEnter('TServer.PlayerLeaves');
  If PlayerUid = 0 Then Begin
    Log('Disconnect user with unknown uid', llCritical);
    LogLeave(EnterID);
    exit;
  End;
  (*
   * A socket that never logged in (login rejected or never sent) has no player slot and was
   * never counted in fConnectedClientCount, so there is nothing to clean up.
   *)
  If Not IsLoggedIn(PlayerUid) Then Begin
    Log('Disconnect of uid ' + inttostr(PlayerUid) + ', that was not logged in', llInfo);
    LogLeave(EnterID);
    exit;
  End;
  cnt := 0;
  For i := 0 To high(fPLayer) Do Begin
    If fPLayer[i].UID = PlayerUid Then Begin
      log('Lost player : ' + fPLayer[i].UserName, llInfo);
      If fGameState = gsWaitForPlayersToConnect Then Begin
        // During waiting for other players there is no switching to AI Player as it makes no sense !
        fPLayer[i].UID := NoPlayer;
      End
      Else Begin
        // Kann die KI den Spielmodus nicht, scheidet der Spieler aus
        If fSettings.LostPlayersRevertToAI And AiSupportsCurrentMode() Then Begin
          fPLayer[i].UID := AIPlayer;
        End
        Else Begin
          If fSettings.LostPlayersRevertToAI Then log(AiNotSupportedText() + ' The player is out.', llWarning);
          fPLayer[i].UID := NoPlayer;
        End;
      End;
      fPLayer[i].UserName := '';
      fPLayer[i].FlameThrowerFiring := false; // Mod Flammenwerfer, das Loslassen der Taste kommt nicht mehr
      fPLayer[i].FirstActionHeld := false; // Mod Bomben tragen, dito
      If assigned(fActualField) Then fActualField.DropCarriedBomb(fPLayer[i], i);
      If fPLayer[i].Info.Alive Then Begin // Sollte der Spieler noch am Leben sein -> stirbt er evtl jetzt
        fPLayer[i].Info.Alive := fPLayer[i].UID <> NoPlayer;
      End;
      If Not fPLayer[i].Info.Alive Then Begin
        fPLayer[i].Kills := 0;
        fPLayer[i].Score := 0;
      End;
      If fPLayer[i].UID = NoPlayer Then fPLayer[i].Info.Ghost := false; // Ein Geist ohne Spieler verschwindet
      // TODO: Alles andere des Spielers auch noch löschen ?
    End;
    // Zählen der Noch aktiven Spieler
    If fPLayer[i].UID > 0 Then inc(cnt);
  End;
  // Spielmodus Hunter: Verlässt der Gejagte das Spiel, wird ein neuer bestimmt
  If (fGameState = gsPlaying) And HunterActive() And (fHuntedIndex >= 0) Then Begin
    If fPLayer[fHuntedIndex].UID = NoPlayer Then Begin
      SetHunted(PickRandomHunted(fHuntedIndex)); // -1, wenn es keinen gibt, dann macht das HandleHunter später
    End;
  End;
  For i := 0 To high(fUidInfos) Do Begin
    If fUidInfos[i].Uid = PlayerUid Then Begin
      For c := i To high(fUidInfos) - 1 Do Begin
        fUidInfos[c] := fUidInfos[c + 1];
      End;
      setlength(fUidInfos, high(fUidInfos));
      break;
    End;
  End;
  // Der "Master" Spieler geht
  If PlayerUid = fSettings.MasterUid Then Begin // TODO: Klären ob es Sinnvoll ist das bei allen Spielern zu machen und nicht nur beim Master ..
    // So lange wir im Spiel definierenden Teil sind
    // Bedeutet der Verlust des Master Spielers den Ausstieg ins
    // Hauptmenü
    If fGameState In [gsWaitForPlayersToConnect, gsPlayerSetup, gsMapSetup] Then Begin
      cnt := 0;
    End;
    // Der Master ist gegangen und wir sind mitten im Spielen, wir müssen einen neuen Bestimmen, sonst können die anderen das Match nicht zu ende Spielen..
    If cnt <> 0 Then Begin
      fSettings.MasterUid := -1;
      For i := 0 To high(fPLayer) Do Begin
        If fPLayer[i].UID > NoPlayer Then Begin
          fSettings.MasterUid := fPLayer[i].UID;
          log('Lost primary player, selected ' + fPLayer[i].UserName + ' as new primary player.', llWarning);
          break;
        End;
      End;
      m := TMemoryStream.Create;
      i := fSettings.MasterUid;
      m.Write(i, SizeOf(i));
      SendChunk(miUpdateMasterID, m, -PlayerUid);
    End;
  End;
  // Wenn im TeamSpiel kann es sein, dass nur noch 1 Team übrig ist und alle Spieler des anderen Rausgeflogen sind ..
  If fSettings.TeamPlay Then Begin
    t0 := 0;
    t1 := 0;
    For i := 0 To high(fPLayer) Do Begin
      If fPLayer[i].UID <> NoPlayer Then Begin
        If fPLayer[i].Team = 0 Then Begin
          inc(t0);
        End
        Else Begin
          inc(t1);
        End;
      End;
    End;
    // Das Spiel so Manipulieren, dass nach dem MatchStatistik Screen der ShowVictory Screen kommt
    For i := 0 To high(fPLayer) Do Begin
      If fPLayer[i].UID <> NoPlayer Then Begin
        If fPLayer[i].Team = 0 Then Begin
          If (t1 = 0) Then Begin
            fSettings.LastWinsToWinMatch := fPLayer[i].Score;
          End;
        End
        Else Begin
          If (t0 = 0) Then Begin
            fSettings.LastWinsToWinMatch := fPLayer[i].Score;
          End;
        End;
      End;
    End;
  End;
  If cnt > 0 Then Begin
    // Wenn es noch andere Spieler gibt Aktualisieren der Spielerliste (z.B. im Start Game Mode wichtig..)
    RefreshAllPlayerStats(0);
    ResetFieldAvailabe();
    For i := 0 To high(fUidInfos) Do Begin
      EvalFieldHashList(fUidInfos[i].Fields, i = high(fUidInfos)); // Nur beim Letzten auch Tatsächlich senden, das Spart Traffic
    End;
  End
  Else Begin
    // Der letzte Geht, zurück in den Edit Modus, macht nur im Timeout=0 Modus sinn, sonst beeden wir eh nach 1000ms
    HandleSwitchToWaitForPlayersToConnect;
  End;
  fConnectedClientCount := max(0, fConnectedClientCount - 1);
  If (cnt = 0) And (fAutotimeout <> 0) Then Begin
    log(format('Lost last client, will shut down in %0.3fs', [fAutotimeout / 1000]), llInfo);
  End;
  LogLeave(EnterID);
End;

Function TServer.IsLoggedIn(Uid: integer): Boolean;
Var
  i: Integer;
Begin
  result := false;
  If Uid <= 0 Then exit;
  For i := 0 To high(fUidInfos) Do Begin
    If fUidInfos[i].Uid = Uid Then Begin
      result := true;
      exit;
    End;
  End;
End;

Function TServer.GetActivePlayerCount: Integer;
Var
  i: Integer;
Begin
  // !! Hier kein Logger, dass ist sonst zu viel
  result := 0;
  For i := 0 To high(fPLayer) Do Begin
    If (fPLayer[i].UID <> NoPlayer) And (fPLayer[i].UID > 0) Then inc(result);
  End;
End;

Procedure TServer.EvalFieldHashList(Const List: TFieldHashNameList;
  SendToMaster: Boolean);
Var
  m: TMemorystream;
  i, j, EnterID: Integer;
  found: Boolean;
Begin
  (*
   * Gleicht List mit der Eigenen Fieldliste ab, und streicht aus der Fieldliste
   * alle die raus die nicht in List sind
   *
   * Danach wird diese "kleinste" Schnittmenge an den Master gesendet.
   *)
  EnterID := LogEnter('TServer.EvalMapHashList');
  m := TMemoryStream.Create;
  For i := 0 To high(fFields) Do Begin
    found := false;
    If fFields[i].Available Then Begin // karten die Früher schon ausgeschlossen wurden brauchen nicht mehr geprüft werden..
      For j := 0 To high(List) Do Begin
        If (fFields[i].Name = list[j].Name) And
          (fFields[i].Hash = list[j].Hash) Then Begin
          found := true;
          break;
        End;
      End;
    End;
    If found Then Begin
      m.WriteAnsiString(fFields[i].Name);
      m.write(fFields[i].hash, sizeof(fFields[i].hash));
    End
    Else Begin
      log(fFields[i].Name + ' will be disabled as it is not present on all game instances.', llWarning);
      fFields[i].Available := false;
    End;
  End;
  If SendToMaster Then Begin
    SendChunk(miAvailableFieldList, m, fSettings.MasterUid);
  End
  Else Begin
    m.free;
  End;
  LogLeave(EnterID);
End;

Procedure TServer.CheckSynchrons;
Var
  n: int64;
  i: integer;
  b: Boolean;
  s: String;
  m: TMemoryStream;
Begin
  If fpausing Then exit;
  n := GetTickCount64;
  // versenden der HeartBeat Aufforderung an die Clients
  If n - fLastHeartbeatTimestamp >= HeartBeatTime Then Begin
    fLastHeartbeatTimestamp := n;
    m := TMemoryStream.Create;
    m.Write(n, SizeOf(n));
    SendChunk(miHeartBeat, m, 0);
  End;
  // Prüfen der Empfangenen HeartBeat Aufforderungen
  s := '';
  b := false;
  For i := 0 To high(fplayer) Do Begin
    (*
     * Nur die "Lebendigen" und nicht AI Spieler gehen in die Rechnung mit ein.
     *)
    If fplayer[i].Info.Alive And (fplayer[i].UID > 0) And (n - fplayer[i].LastSynchronTimeStamp > SynchonizeTimeOut) Then Begin
      s := fplayer[i].UserName;
      b := true;
      break;
    End;
  End;
  // Mindestens 1 Client ist asynchron, wir leiten eine Zwangspause ein / aus
  If b Then Begin
    If Not fSyncPause Then Begin // Positive Flanke der SyncPausierung
      log(format('Activate synchronising pause. %s is out of sync', [s]), llInfo);
      fSyncPause := true;
      ApplyPause(fpausing);
    End;
  End
  Else Begin
    If fSyncPause Then Begin // Negative Flanke der SyncPausierung
      log('Deactivate synchronising pause.', llInfo);
      fSyncPause := false;
      ApplyPause(fpausing);
    End;
  End;
End;

Procedure TServer.KickSilentPlayers;
Var
  n: int64;
  i, uid: integer;
  aSocket: TLSocket;
Begin
  (*
   * Without a FIN (cable pulled, WLAN gone, sleeping laptop) the TCP connection stays open and
   * CheckSynchrons would pause the match forever. During a pause by a player no heartbeats are sent,
   * ApplyPause shifts LastSynchronTimeStamp afterwards, so that time does not count.
   *)
  If fpausing Then exit;
  n := GetTickCount64;
  For i := 0 To high(fPLayer) Do Begin
    If (fPLayer[i].UID > 0) And (n - int64(fPLayer[i].LastSynchronTimeStamp) > PlayerLostTimeOut) Then Begin
      uid := fPLayer[i].UID;
      log(format('No heartbeat from %s for %d ms, the player has left.', [fPLayer[i].UserName, PlayerLostTimeOut]), llWarning);
      (*
       * A disconnect from our side does not raise OnDisconnect (lnet only does that when the peer closes
       * or inside its receive event), so PlayerLeaves is called here, the same way as on a normal disconnect.
       * Disconnect first, so that the messages of PlayerLeaves do not go to the dead connection.
       *)
      aSocket := fChunkManager.UIDToSocket(uid);
      If assigned(aSocket) Then aSocket.Disconnect(true);
      PlayerLeaves(uid);
      exit; // PlayerLeaves changes fPLayer and maybe the game state, the next one in the next loop
    End;
  End;
End;

Procedure TServer.ApplyPause(Value: Boolean);
Var
  t: int64;
  i: integer;
Begin
  value := value Or fSyncPause;
  fActualField.Pause(Value);
  If Value Then Begin // Wir Starten die Pause
    If Not foldpausevalue Then Begin
      fPauseTimestamp := GetTickCount64;
    End;
  End
  Else Begin // Wir Beenden die Pause, nun müssen alle Zeitbasen passend Verschoben werden
    If foldpausevalue Then Begin
      t := GetTickCount64() - fPauseTimestamp; // T = Zeit in ms wie lange die Pause gedauert hat
      FLastFrameTimestamp := FLastFrameTimestamp + t;
      fLastClientUpdateTimestamp := fLastClientUpdateTimestamp + t;
      // fLastActiveTickTimestamp := fLastActiveTickTimestamp + t; -- Egal ob das gemacht wird oder nicht ..
      (*
       * Verschieben aller Zeitbasen für die Bandbreitenlimitierung
       *)
      fLastHeartbeatTimestamp := fLastHeartbeatTimestamp + t;
      For i := 0 To high(fPLayer) Do Begin
        fPLayer[i].LastSynchronTimeStamp := fPLayer[i].LastSynchronTimeStamp + t;
      End;
      // fFrameLog wird nicht gesetzt, läuft paralell weiter auch während einer Pause.
    End;
  End;
  foldpausevalue := value;
End;

Procedure TServer.CreateNewFrame;
Var
  Alive: Array[0..1] Of Integer;
  i, j: Integer;
  aiInfo: TaiInfo;
  AiCommand: TAiCommand;
  OldCounter: UInt16;
  WillBeGhost: Boolean;
  DieTime: Integer;
  pu: TPowerUps;
  ModeInfo: TAiModeInfo;
  Stunned: Boolean;
  StunMoveState: TMoveState;
  OldPosition: TVector2;
Begin
  HandleStatisticCallback(ssFramesRendered);
  For i := 0 To high(fPLayer) Do Begin
    // Die Todesanimation zählt nicht mit (Alive ist bis zu AtomicDieTimeout danach noch gesetzt)
    If (fPLayer[i].UID <> NoPlayer) And fPLayer[i].Info.Alive And (Not fPLayer[i].Info.Dying) Then
      fAliveMs[i] := min(fAliveMs[i] + FrameRate, high(Integer) - FrameRate);
  End;
  // Die Teleporter am Rand (Mod) erscheinen erst nach TeleportersActiveSec
  fRoundTimeMs := min(fRoundTimeMs + FrameRate, high(Integer) - FrameRate);
  fActualField.UpdatePortals(fRoundTimeMs >= fModSettings.TeleportersActiveSec * 1000);
  // Die offenen Grenzen (Mod) öffnen erst nach OpenBordersActiveSec, damit keiner gleich aus seiner Startecke flieht
  fActualField.UpdateOpenBorders(fRoundTimeMs >= fModSettings.OpenBordersActiveSec * 1000,
    fRoundTimeMs >= fModSettings.OpenBordersActiveSec * 1000 - OpenBordersWarnTime);
  If fPlayingTimedesc <> -1000 Then Begin
    fPlayingTimedesc := fPlayingTimedesc - FrameRate;
  End;
  fPlayingTimeasc := fPlayingTimeasc + FrameRate;
  (*
   * im Teamplay die Teamfarben anwählen, und der Blocker, dass das nicht andauernd gemacht wird
   *)
  If fSettings.TeamPlay And
    (fPlayingTimeasc > AtomicTeamSwitchTime) And
    (fPlayingTimeasc < AtomicTeamSwitchTime + 2 * FrameRate) Then Begin
    For i := 0 To high(fPLayer) Do Begin
      If fPLayer[i].Team = TeamIndexWhite Then Begin
        fPLayer[i].Info.ColorIndex := WhiteColorIndex;
      End
      Else Begin
        fPLayer[i].Info.ColorIndex := RedColorIndex;
      End;
    End;
  End;
  If assigned(AiHandlePlayer) Then Begin
    aiInfo := fActualField.GetAiInfo(fPLayer, fSettings.TeamPlay);
    // Die Infos zum Spielmodus, nur für AiHandlePlayerEx (KI Interface ab Version 5)
    ModeInfo.Size := sizeof(ModeInfo);
    ModeInfo.HuntedIndex := -1;
    If fSettings.TeamPlay Then Begin
      ModeInfo.GameMode := AiMode_Teamplay;
    End
    Else If HunterActive() Then Begin
      ModeInfo.GameMode := AiMode_Hunter;
      ModeInfo.HuntedIndex := fHuntedIndex;
    End
    Else Begin
      ModeInfo.GameMode := AiMode_Classic;
    End;
    If fPlayingTimedesc = -1000 Then Begin
      ModeInfo.RoundTimeLeftMs := -1;
    End
    Else Begin
      ModeInfo.RoundTimeLeftMs := max(0, fPlayingTimedesc);
    End;
    // Die gerade aktiven Mods, die eine KI kennen muss (offene Grenzen, Teleporter, Boxhandschuh, durch Blöcke laufen)
    ModeInfo.ModFlags := 0;
    If fActualField.OpenLeftRight Then ModeInfo.ModFlags := ModeInfo.ModFlags Or AiModFlag_WrapLeftRight;
    If fActualField.OpenTopBottom Then ModeInfo.ModFlags := ModeInfo.ModFlags Or AiModFlag_WrapTopBottom;
    If fActualField.PortalsLeftRight Then ModeInfo.ModFlags := ModeInfo.ModFlags Or AiModFlag_PortalLeftRight;
    If fActualField.PortalsTopBottom Then ModeInfo.ModFlags := ModeInfo.ModFlags Or AiModFlag_PortalTopBottom;
    If fModSettings.PunchStun Then ModeInfo.ModFlags := ModeInfo.ModFlags Or AiModFlag_PunchStun;
    ModeInfo.FlameRange := fModSettings.FlameThrowerRange;
    For i := 0 To high(fPLayer) Do Begin
      ModeInfo.BrickWalkMs[i] := fPLayer[i].BrickWalkTimer;
      ModeInfo.PunchStunCooldownMs[i] := fPLayer[i].PunchStunCooldown;
      ModeInfo.InvulnMs[i] := fPLayer[i].InvulnTimer;
      ModeInfo.FlameBeamLen[i] := fPLayer[i].Info.FlameThrowerLen;
      ModeInfo.FlameBeamDir[i] := (trunc(fPLayer[i].Info.Direction) Div 90) Mod 4;
      ModeInfo.FlameFuelMs[i] := fPLayer[i].FlameThrowerFuel;
      ModeInfo.WhiteBombs[i] := fPLayer[i].WhiteBombs;
      ModeInfo.StartGlove[i] := ord(fPLayer[i].StartGlove);
    End;
  End;
  // Die Spieler Bewegen
  For i := 0 To high(fPLayer) Do Begin
    If fPLayer[i].Info.Alive And (Not fPLayer[i].Info.Dying) Then Begin
      fPLayer[i].IdleTimer := fPLayer[i].IdleTimer + FrameRate; // Wir zählen den immer hoch, der läuft erst nach 41 Tagen über...
      If fPLayer[i].UID = AIPlayer Then Begin
        If assigned(AiHandlePlayer) Then Begin
          Try
            If assigned(AiHandlePlayerEx) Then Begin
              AiCommand := AiHandlePlayerEx(i, aiInfo, ModeInfo);
            End
            Else Begin
              AiCommand := AiHandlePlayer(i, aiInfo);
            End;
          Except
            On e: exception Do Begin
              log('Ai raised an exception: ' + e.Message, llCritical);
            End;
          End;
          Case AiCommand.MoveState Of
            amNone: fPLayer[i].MoveState := msStill;
            amLeft: fPLayer[i].MoveState := msLeft;
            amRight: fPLayer[i].MoveState := msRight;
            amUp: fPLayer[i].MoveState := msUp;
            amDown: fPLayer[i].MoveState := msDown;
          End;
          Case AiCommand.Action Of
            apNone: fPLayer[i].Action := aaNone;
            apFirst: fPLayer[i].Action := aaFirst;
            apFirstDouble: fPLayer[i].Action := aaFirstDouble;
            apSecond: fPLayer[i].Action := aaSecond;
            apSecondDouble: fPLayer[i].Action := aaSecondDouble;
          End;
        End;
      End;
      (*
       * Ein gestunnter Spieler steht still, sein MoveState wird aber gemerkt,
       * damit er nach dem Stun ohne erneuten Tastendruck weiter laufen kann.
       *)
      Stunned := fPLayer[i].StunTimer > 0;
      If Stunned Then Begin
        fPLayer[i].StunTimer := max(0, fPLayer[i].StunTimer - FrameRate);
        StunMoveState := fPLayer[i].MoveState;
        fPLayer[i].MoveState := msStill;
      End;
      OldPosition := fPLayer[i].Info.Position;
      If fActualField.HandleMovePlayer(fPLayer, i, fSettings.ConveyorSpeed) Then Begin
        // im Hurry mode kann der Spieler sterben, wenn ein Solid Brick an seiner Koordinate "entsteht"
        HandlePlayerKilled(i, -1);
        fActualField.KillPlayer(fPLayer, i);
      End;
      // Handschuh beim Start: Mit dem ersten Schritt ist er weg, gegen eine Wand drücken dreht nur (damit kann man zielen)
      If (fPLayer[i].Info.Position.x <> OldPosition.x) Or (fPLayer[i].Info.Position.y <> OldPosition.y) Then Begin
        fPLayer[i].StartGlove := false;
      End;
      If Stunned Then Begin
        fPLayer[i].MoveState := StunMoveState;
      End;
      (*
       * Die Unverwundbarkeit läuft ab, mit Beginn des Hurry ist sie sofort vorbei
       *)
      If fActualField.HurryActive() Then Begin
        fPLayer[i].InvulnTimer := 0;
        fPLayer[i].BrickWalkTimer := 0; // Wer noch in einem Block steht, kann ihn noch verlassen
      End
      Else Begin
        fPLayer[i].InvulnTimer := max(0, fPLayer[i].InvulnTimer - FrameRate);
        fPLayer[i].BrickWalkTimer := max(0, fPLayer[i].BrickWalkTimer - FrameRate);
      End;
      fPLayer[i].PunchStunCooldown := max(0, fPLayer[i].PunchStunCooldown - FrameRate); // Auch im Hurry

      (*
       * Das "Krank" sein ;)
       *)
      If fPLayer[i].Disease <> [] Then Begin
        (*
         * Das Anstecken, Spieler i steckt Spieler j an
         *)
        For j := 0 To high(fPLayer) Do Begin
          // Spielmodus Hunter: Der Gejagte steckt weder an noch wird er angesteckt (HuntedNoDiseases)
          If (i <> j) And (Not HuntedImmune(i)) And (Not HuntedImmune(j)) And
            (LenV2SQR(fPLayer[i].Info.Position - fPLayer[j].Info.Position) <= 0.5 * 0.5) And
            (fPLayer[i].Disease <> fPLayer[j].Disease) Then Begin
            If fPLayer[j].Disease = [] Then Begin // Ist Spieler j aber auch schon krank dann zählt es nicht, denn dann weis keiner so genau wer hier wen ansteckt..
              fPlayerStatistics.UpdatePlayerID(i, pssDiseaseSpread);
              fPlayerStatistics.UpdatePlayerID(j, pssDiseased);
            End;
            (*
             * Wer dSuperSlow neu bekommt, wird wie beim Aufnehmen verlangsamt, sonst wäre BeforeSlowDiseaseSpeed
             * nicht gesetzt und der Spieler nach dem Heilen mit Geschwindigkeit 0 eingefroren.
             *)
            If (dSuperSlow In fPLayer[i].Disease) And (Not (dSuperSlow In fPLayer[j].Disease)) Then Begin
              fPLayer[j].BeforeSlowDiseaseSpeed := fPLayer[j].Powers.Speed;
              fPLayer[j].Powers.Speed := AtomicSlowSpeed / (AtomicSpeedChange * AtomicSpeedChange);
            End;
            If (dSuperSlow In fPLayer[j].Disease) And (Not (dSuperSlow In fPLayer[i].Disease)) Then Begin
              fPLayer[i].BeforeSlowDiseaseSpeed := fPLayer[i].Powers.Speed;
              fPLayer[i].Powers.Speed := AtomicSlowSpeed / (AtomicSpeedChange * AtomicSpeedChange);
            End;
            // Die Krankheiten vereinen sich zu was auch immer beide haben -> j
            fPLayer[j].Disease := fPLayer[i].Disease + fPLayer[j].Disease;
            // Und i kriegt das natürlich auch ;)
            fPLayer[i].Disease := fPLayer[j].Disease;
            fPLayer[j].DiseaseCounter := AtomicDiseaseTime;
          End;
        End;
        (*
         * Das Heilen
         *)
        fPLayer[i].DiseaseCounter := max(0, fPLayer[i].DiseaseCounter - FrameRate);
        If fPLayer[i].DiseaseCounter = 0 Then Begin
          If dSuperSlow In fPLayer[i].Disease Then Begin
            fPLayer[i].Powers.Speed := fPLayer[i].BeforeSlowDiseaseSpeed;
          End;
          fPLayer[i].Disease := [];
        End;
      End;
    End;
  End;
  // Aktions durchführen
  For i := 0 To high(fPLayer) Do Begin
    If fPLayer[i].Info.Alive And (Not fPLayer[i].Info.Dying) Then Begin
      If dEbola In fPLayer[i].Disease Then fPLayer[i].Action := aaFirst; // Wenn der Spieler "Ebola" hat, legt er wann immer möglich eine Bombe
      // TODO: Feature oder Bug, wenn der Spieler Ebola hat und dNoBombs wird er hier verschont ...
      If fPLayer[i].StunTimer > 0 Then fPLayer[i].Action := aaNone; // Gestunnt -> keine Aktionen, auch kein Ebola
      If (fPLayer[i].Action <> aaNone) And (Not (dNoBombs In fPLayer[i].Disease)) Then Begin
        fActualField.HandleActionPlayer(fPLayer[i], i);
        fPLayer[i].Action := aaNone;
      End;
    End;
  End;
  fActualField.UpdateCarriedBombs(fPLayer); // Mod Bomben tragen, vor dem Flammenwerfer (der feuert nicht mit einer Bombe in den Händen)
  HandleFlameThrowers();
  HandleGhosts();
  // Bomben Handeln
  // TODO: Magic Numbers -> entfernen klären ...
  // Spielmodus Hunter mit Respawn: Kein Hurry
  fActualField.HandleBombs(fPLayer, (fPlayingTimedesc <= 80000) And (fPlayingTimedesc <> -1000) And (Not HunterRespawnActive()), fSettings.ConveyorSpeed);
  // Kollision mit Flammen
  // Spielmodus Hunter: Den Gejagten zuerst behandeln, damit wer ihn erwischt seine eigene Flamme im selben Frame überlebt
  fActualField.FirstPlayerIndex := -1;
  If HunterActive() Then fActualField.FirstPlayerIndex := fHuntedIndex;
  fActualField.HandlePlayerVsMap(fPLayer, @HandlePlayerGetsPowerUp);

  fActualField.HandleFieldAnims;

  (* Das Sterben der Spieler Einleiten *)
  Alive[0] := 0;
  Alive[1] := 0;
  For i := 0 To high(fPLayer) Do Begin
    If fPLayer[i].Info.Alive Then Begin // Hier darf Dieing nicht stehen, da es ja genau darum geht unten die Todeszeit ab zu prüfen !
      (*
       * Den Zähler lassen wir mal immer Zählen und damit nichts schief geht alle 1 min überlaufen, sollte er grad nicht gebraucht werden ...
       * Jede Animation die den Counter Braucht setzt ihn beim Start auf 0 zurück, damit ist dann alles Save ;)
       *)
      OldCounter := fPLayer[i].Info.Counter;
      fPLayer[i].Info.Counter := (fPLayer[i].Info.Counter + FrameRate) Mod 60000;
      // Der Teleporter versetzt den Spieler genau 1 mal und zwar bei der Hälfte der Animationszeit
      If (fPLayer[i].Info.Animation = raTeleport) And
        (OldCounter < AtomicAnimationTimeTeleport Div 2) And
        (fPLayer[i].Info.Counter >= AtomicAnimationTimeTeleport Div 2) Then Begin
        fActualField.TelePortPlayer(fPLayer[i]);
      End;
      If fPLayer[i].Info.Dying Then Begin
        // Geist wird man nur bis zu GhostMaxCount mal pro Runde (0 = unbegrenzt), KI Spieler werden nie Geist (die KI kann keinen Geist steuern)
        // Spielmodus Hunter mit Respawn: Statt Geist kommt der Spieler nach HunterRespawnMs zurück
        WillBeGhost := fModSettings.Ghosts And (Not HunterRespawnActive()) And (Not fActualField.HurryActive()) And (fPLayer[i].UID <> AIPlayer) And
          ((fModSettings.GhostMaxCount = 0) Or (fPLayer[i].GhostCount < fModSettings.GhostMaxCount));
        // Wie der Geist danach (siehe unten) zählt beim Testen der Geister zu zweit schon das Sterben, sonst wären die Bomben für den Rest der Runde aus
        If fModSettings.ModTestMode And fModSettings.GhostsKeepRound And WillBeGhost Then inc(alive[fPLayer[i].Team]);
        (*
         * Spielmodus Hunter mit Respawn: Die Wartezeit zählt ab dem Treffer, die Todesanimation läuft darin mit.
         * Deshalb ist der Spieler schon nach HunterMinDieTimeMs (statt AtomicDieTimeout) weg, sofern der Respawn nicht früher kommen soll.
         *)
        DieTime := AtomicDietimeout;
        If HunterRespawnActive() Then DieTime := min(AtomicDietimeout, max(HunterMinDieTimeMs, fModSettings.HunterRespawnMs));
        If fPLayer[i].Info.Counter > DieTime Then Begin
          fPLayer[i].Info.Alive := false; // Wir sind gestorben und die Animation ist nun auch durch..
          fPLayer[i].Info.Dying := false;
          (*
           * Spielmodus Hunter mit HunterKeepItems: Ein toter Jäger bekommt seine Items beim Respawn zurück, sie werden deshalb nicht auf dem Feld verteilt.
           * Der Gejagte und der frühere Gejagte (RespawnBeforeHunted) folgen ihren eigenen Regeln.
           *)
          If HunterRespawnActive() And fModSettings.HunterKeepItems And (i <> fHuntedIndex) And (Not fPLayer[i].RespawnBeforeHunted) Then Begin
            fPLayer[i].PowersBeforeHunted := fPLayer[i].Powers;
            If dSuperSlow In fPLayer[i].Disease Then Begin
              fPLayer[i].PowersBeforeHunted.Speed := fPLayer[i].BeforeSlowDiseaseSpeed;
            End;
            fPLayer[i].RespawnBeforeHunted := true;
            For pu In TPowerUps Do Begin
              fPLayer[i].PowerUpCounter[pu] := 0;
            End;
          End;
          fActualField.RepopulatePlayersCollectedPowerUps(fPLayer, i);
          If HunterRespawnActive() Then Begin
            fPLayer[i].RespawnTimer := max(1, fModSettings.HunterRespawnMs - DieTime); // Mindestens 1, 0 = kein Respawn ausstehend
          End
          Else If WillBeGhost Then Begin
            MakeGhost(i);
          End;
        End;
      End
      Else Begin
        inc(alive[fPLayer[i].Team]);
      End;
    End
    Else Begin
      fPLayer[i].Info.Dying := false;
      If fModSettings.ModTestMode And fModSettings.GhostsKeepRound And fPLayer[i].Info.Ghost Then inc(alive[fPLayer[i].Team]); // siehe EndGameCheck
    End;
  End;
  HandleHunter();
  // Spielmodus Hunter mit Respawn: Die Runde endet nur durch die Zeit, die Bomben bleiben an und es gibt keinen Hurry
  If Not HunterRespawnActive() Then Begin
    If fSettings.TeamPlay Then Begin
      If (Alive[0] < 1) Or (Alive[1] < 1) Then Begin // Abschalten sobald das andere Team Platt gemacht wurde !
        fActualField.DisableAllBombs;
      End;
    End
    Else Begin
      If Alive[0] + Alive[1] <= 1 Then Begin // Abschalten Aller Bomben sobald nur noch einer am Leben ist bzw noch nicht am Sterben ;)
        fActualField.DisableAllBombs;
      End;
    End;
    HurryHandling;
  End;
  EndGameCheck();
End;

Procedure TServer.UpdateAllClients;
Var
  m: TMemoryStream;
  i, EnterID: Integer;
  DiseasedInfo: TAtomicInfo;
Begin
  EnterID := LogEnter('TServer.UpdateAllClients');
  // Gesendet werden immer 3 Datensätze
  m := TMemoryStream.Create;
  // Die Rundenzeit mit übertragen
  i := fPlayingTimedesc Div 1000;
  m.write(i, sizeof(i));
  // 1. Alles was die Spieler angeht
  For i := 0 To high(fplayer) Do Begin
    // Die Restzeiten werden nur für die Zustandsanzeige im Mod Test Modus übertragen
    fPLayer[i].Info.TestInvulnTime := 0;
    fPLayer[i].Info.TestStunTime := 0;
    fPLayer[i].Info.TestBrickWalkTime := 0;
    If fModSettings.ModTestMode Then Begin
      fPLayer[i].Info.TestInvulnTime := min(high(uint16), fPLayer[i].InvulnTimer Div 100);
      fPLayer[i].Info.TestStunTime := min(high(uint16), fPLayer[i].StunTimer Div 100);
      fPLayer[i].Info.TestBrickWalkTime := min(high(uint16), fPLayer[i].BrickWalkTimer Div 100);
    End;
    (*
     * Der Spieler langweilt sich und wird nicht zufällig gerade gegrillt
     *)
    If (fPLayer[i].IdleTimer > AtomicIdleTimeout) And (fPLayer[i].Info.Animation <> raDie) And (fPLayer[i].Info.Animation <> raLockedIn) Then Begin
      fPLayer[i].IdleTimer := 0;
      fPLayer[i].Info.Animation := raZen;
      fPLayer[i].Info.Counter := 0;
      fPLayer[i].Info.Value := random(65536); // Eine Zufällige Zen Animation auswählen ;)
      If fPLayer[i].UID > 0 Then HandlePlaySoundEffect(i, seZen); // Nur "echte" spieler kriegen den Ton
    End;
    (*
     * Ein gestunnter Spieler blinkt schnell zwischen seiner Farbe und schwarz (bzw. rot, wenn er selbst schwarz ist)
     * Ein unverwundbarer Spieler blinkt langsamer zwischen seiner Farbe und weiß (bzw. rot, wenn er selbst weiß ist)
     * beides hat Vorrang vor dem Blinken der Krankheit.
     *)
    If (fPLayer[i].StunTimer > 0) And (Not fPLayer[i].Info.Dying) And ((fPLayer[i].StunTimer Div AtomicStunColorChangeTime) Mod 2 = 0) Then Begin
      DiseasedInfo := fPLayer[i].Info;
      If DiseasedInfo.ColorIndex = BlackColorIndex Then Begin
        DiseasedInfo.ColorIndex := RedColorIndex;
      End
      Else Begin
        DiseasedInfo.ColorIndex := BlackColorIndex;
      End;
      m.Write(DiseasedInfo, sizeof(DiseasedInfo));
    End
    Else If (fPLayer[i].InvulnTimer > 0) And (Not fPLayer[i].Info.Dying) And ((fPLayer[i].InvulnTimer Div AtomicInvulnColorChangeTime) Mod 2 = 0) Then Begin
      DiseasedInfo := fPLayer[i].Info;
      If DiseasedInfo.ColorIndex = WhiteColorIndex Then Begin
        DiseasedInfo.ColorIndex := RedColorIndex;
      End
      Else Begin
        DiseasedInfo.ColorIndex := WhiteColorIndex;
      End;
      m.Write(DiseasedInfo, sizeof(DiseasedInfo));
    End
      (*
       * Wenn der Spieler eine Krankheit hat, dann wechselt seine Farbe alle AtomicDiseaseColorChangeTime
       *)
    Else If (fPLayer[i].Disease <> []) And ((fPLayer[i].DiseaseCounter Mod AtomicDiseaseColorChangePeriodTime) < AtomicDiseaseColorChangePeriodTime - AtomicDiseaseColorChangePeriodRelaxTime) Then Begin
      DiseasedInfo := fPLayer[i].Info;
      DiseasedInfo.ColorIndex := (fPLayer[i].DiseaseCounter Div AtomicDiseaseColorChangeTime) Mod length(PlayerColors);
      m.Write(DiseasedInfo, sizeof(DiseasedInfo));
    End
    Else Begin
      m.Write(fPLayer[i].Info, sizeof(fPLayer[i].Info));
    End;
    // Der Client Wertet die Flanke der animation aus und hällt diese Selbst so lange wie er sie braucht
    // d.h. Die Animation wird hier direkt wieder Platt gemacht.
    If fPLayer[i].Info.Animation In OneTimeAnimations Then Begin
      fPLayer[i].Info.Animation := raStandStill;
    End;
  End;
  // 2. Alles was das zu Rendernde Feld angeht
  fActualField.AppendGamingData(m);
  SendChunk(miUpdateGameData, m, 0);
  LogLeave(EnterId);
End;

Procedure TServer.SendPlayerStatistiks;
Var
  m: TMemoryStream;
  i, EnterID: Integer;
Begin
  EnterID := LogEnter('TServer.SendPlayerStatistiks');
  m := TMemoryStream.Create;
  For i := 0 To high(fPLayer) Do Begin
    m.Write(fPLayer[i].Score, sizeof(fPLayer[i].Score));
    m.Write(fPLayer[i].Kills, sizeof(fPLayer[i].Kills));
  End;
  SendChunk(miUpdatePlayerStatistik, m, 0);
  LogLeave(EnterID);
End;

Procedure TServer.EndGameCheck;
Var
  (*
  Merken wem wir alles schon einen "Winner" gesendet haben
  -> Das Verhindert, dass wenn 2 Spieler am Selben Rechner sitzen
     diese den "GewinnerSound" doppelt hören.
  *)
  SoundSends: Array Of Integer;
  Procedure SendWinner(uid, playerindex: integer);
  Var
    i: Integer;
  Begin
    For i := 0 To high(SoundSends) Do Begin
      If SoundSends[i] = uid Then exit;
    End;
    setlength(SoundSends, high(SoundSends) + 2);
    SoundSends[high(SoundSends)] := uid;
    HandlePlaySoundEffect(playerindex, seWinner);
  End;

Var
  WinnerTeamIndex, teamwhite, teamred, cnt, cntindex, i: Integer;
  pcnt, value, best, bestcnt: Integer;
  m: TMemoryStream;
  v: TVictor;
Begin
  SoundSends := Nil;
  If HunterActive() Then Begin
    (*
     * Spielmodus Hunter:
     * - mit Respawn endet die Runde nur durch die Zeit (oder wenn nur noch ein Spieler übrig ist, weil die anderen gegangen sind)
     * - ohne Respawn wie gewohnt, wenn höchstens noch einer lebt, oder durch die Zeit
     * Der Sieger ergibt sich aus HunterScoring, nicht daraus wer überlebt hat.
     *)
    cnt := 0;
    pcnt := 0;
    cntindex := -1;
    For i := 0 To high(fPLayer) Do Begin
      If fPLayer[i].UID <> NoPlayer Then inc(pcnt);
      If fPLayer[i].Info.Alive Then Begin
        inc(cnt);
        cntindex := i;
      End;
    End;
    If (fPlayingTimedesc = -1000) Or (fPlayingTimedesc > 0) Then Begin // Die Zeit läuft noch
      If fModSettings.HunterRespawn Then Begin
        If pcnt > 1 Then exit;
      End
      Else Begin
        If cnt > 1 Then exit;
        If (cnt = 1) And fPLayer[cntindex].Info.Dying Then exit; // Erst die Todesanimation abwarten
      End;
    End;
    // Den Sieger bestimmen, bei Gleichstand (oder wenn keiner etwas erreicht hat) gibt es ein Unentschieden
    cntindex := -1;
    best := 0;
    bestcnt := 0;
    For i := 0 To high(fPLayer) Do Begin
      If fPLayer[i].UID = NoPlayer Then Continue;
      Case fModSettings.HunterScoring Of
        HunterScoringKills: value := fPLayer[i].HuntedKills;
        HunterScoringHolder: value := ord(i = fHuntedIndex);
      Else
        value := fPLayer[i].HuntedTimeMs;
      End;
      If value > best Then Begin
        best := value;
        bestcnt := 1;
        cntindex := i;
      End
      Else If (value = best) And (value > 0) Then Begin
        inc(bestcnt);
      End;
    End;
    If (cntindex >= 0) And (bestcnt = 1) Then Begin
      log(format('Hunter round winner: %s (hunted %d s, got the hunted %d times)',
        [fPLayer[cntindex].UserName, fPLayer[cntindex].HuntedTimeMs Div 1000, fPLayer[cntindex].HuntedKills]), llInfo);
      SendWinner(fPLayer[cntindex].UID, cntindex);
      fPLayer[cntindex].Score := fPLayer[cntindex].Score + 1;
      SendPlayerStatistiks(); // Damit alle Clients auch die Richtigen Scores anzeigen diese nun Aktualisieren
      v := TVictor(integer(vCol0) + cntindex);
      m := TMemoryStream.Create;
      m.Write(v, SizeOf(v));
      SendChunk(miShowMatchStatistik, m, 0);
      fPlayerStatistics.UpdatePlayerID(cntindex, pssWonRounds);
    End
    Else Begin
      SendChunk(miDrawGame, Nil, 0);
      For i := 0 To high(fPLayer) Do Begin
        If fPLayer[i].UID <> NoPlayer Then Begin
          fPlayerStatistics.UpdatePlayerID(i, pssDrawRounds);
        End;
      End;
    End;
    BookPlayTime();
    fGameState := gsShowHighscore;
    exit;
  End;
  (*
   * Bedingungen zum "Ende"
   *)
  // 1. Nur noch <=1 Spieler am Leben, oder im Team Modus nur noch 1 Team am Leben
  teamwhite := 0;
  teamred := 0;
  cnt := 0;
  cntindex := -1;
  SoundSends := Nil;
  For i := 0 To high(fPLayer) Do Begin
    // Zum Testen der Geister zu zweit (Debug) zählen Geister als lebendig, sonst wäre die Runde sofort vorbei
    If fPLayer[i].Info.Alive Or (fModSettings.ModTestMode And fModSettings.GhostsKeepRound And fPLayer[i].Info.Ghost) Then Begin
      inc(cnt);
      cntindex := i;
      If fPLayer[i].Team = TeamIndexWhite Then Begin
        inc(teamwhite);
      End
      Else Begin
        inc(teamred);
      End;
    End;
  End;
  If fSettings.TeamPlay Then Begin
    // Nur noch 1 Team am Leben
    If (teamwhite = 0) Or (teamred = 0) Then Begin
      // Draw Game Check
      // => Es kann passieren, dass das andere Team gerade am "Sterben" ist aber eben auch tot
      //    Aus diesem Grund muss hier noch mal extra geprüft werden ob die Gewinner Mannschaft
      //    auch wirklich am Leben ist..
      WinnerTeamIndex := IfThen((teamred = 0), TeamIndexWhite, TeamIndexRed);
      cnt := 0;
      For i := 0 To high(fPLayer) Do Begin
        If (fPLayer[i].Team = WinnerTeamIndex) And fPLayer[i].Info.Alive And (Not fPLayer[i].Info.Dying) Then Begin
          inc(cnt);
        End;
      End;
      If cnt <> 0 Then Begin // Wir haben wirklich einen Gewinner ;)
        // Die Scores erhöhen
        If teamred = 0 Then Begin // Team weis hat gewonnen
          v := vWhiteTeam;
          For i := 0 To high(fPLayer) Do Begin
            If fPLayer[i].Team = 0 Then Begin
              SendWinner(fPLayer[i].UID, i);
              inc(fPLayer[i].Score);
            End;
          End;
        End
        Else Begin // Team Rot hat gewonnen
          v := vRedTeam;
          For i := 0 To high(fPLayer) Do Begin
            If (fPLayer[i].Team = 1) Then Begin
              SendWinner(fPLayer[i].UID, i);
              inc(fPLayer[i].Score);
            End;
          End;
        End;
        SendPlayerStatistiks(); // Damit alle Clients auch die Richtigen Scores anzeigen diese nun Aktualisieren
        m := TMemoryStream.Create;
        m.Write(v, SizeOf(v));
        SendChunk(miShowMatchStatistik, m, 0);
        // Die Statistik ;)
        // Im Teamplay hat man die Runde auch gewonnen, obwohl man gestorben ist, von daher zählt hier nur das Team ;)
        For i := 0 To high(fPLayer) Do Begin
          If (fPLayer[i].UID <> NoPlayer) Then Begin
            If (Fplayer[i].Team = WinnerTeamIndex) Then Begin
              fPlayerStatistics.UpdatePlayerID(i, pssWonRounds);
            End;
          End;
        End;
        BookPlayTime();
        fGameState := gsShowHighscore;
      End
      Else Begin
        // Draw Game, aber es laufen noch Todesanimationen,
        // -> Damit der Code unten nicht direkt das DrawGame triggert mus cnt
        //    manipuliert werden ;)
        For i := 0 To high(fPLayer) Do Begin
          If (fPLayer[i].Team = WinnerTeamIndex) And (fPLayer[i].Info.Dying) Then Begin
            cnt := 1; // Egal hauptsache <> 0
          End;
        End;
      End;
    End;
  End
  Else Begin
    // Nur noch 1 Überlebender Spieler
    // Mod Test Modus mit GhostsKeepRound: Ist der Letzte ein Geist, lebt keiner mehr -> unentschieden (ein Geist gewinnt nicht)
    If (cnt = 1) And (Not fPLayer[cntindex].Info.Alive) Then cnt := 0;
    If cnt = 1 Then Begin
      // Dem Sieger den Punkt geben, aber nur, wenn er nicht auch gerade am sterben ist ..
      // Wenn der Spieler Gestorben ist geht dann cnt von alleine Später auf 0 ;)
      If Not fPLayer[cntindex].Info.Dying Then Begin
        SendWinner(fPLayer[cntindex].UID, cntindex);
        fPLayer[cntindex].Score := fPLayer[cntindex].Score + 1;
        SendPlayerStatistiks(); // Damit alle Clients auch die Richtigen Scores anzeigen diese nun Aktualisieren
        v := TVictor(integer(vCol0) + cntindex);
        m := TMemoryStream.Create;
        m.Write(v, SizeOf(v));
        SendChunk(miShowMatchStatistik, m, 0);
        // Die Statistik ;)
        For i := 0 To high(fPLayer) Do Begin
          If (fPLayer[i].UID <> NoPlayer) Then Begin
            If (fPLayer[i].Info.Alive) Then Begin
              fPlayerStatistics.UpdatePlayerID(i, pssWonRounds);
            End;
          End;
        End;
        BookPlayTime();
        fGameState := gsShowHighscore;
      End;
    End;
  End;
  // 2. Zeit abgelaufen (wenn Zeitlimit Aktiv)
  If ((fPlayingTimedesc <> -1000) And (fPlayingTimedesc <= 0)) Or (cnt = 0) Then Begin
    (*
     * Nachdem auf jeden Fall oben niemand gewonnen hat ist nun schluss mittels draw
     *)
    SendChunk(miDrawGame, Nil, 0);
    // Die Statistik ;)
    For i := 0 To high(fPLayer) Do Begin
      If fPLayer[i].UID <> NoPlayer Then Begin
        fPlayerStatistics.UpdatePlayerID(i, pssDrawRounds);
      End;
    End;
    BookPlayTime();
    fGameState := gsShowHighscore;
  End;
End;

Function TServer.MatchFinished: Boolean;
Var
  i: Integer;
Begin
  result := false;
  (*
   * Hat wenigstens 1 Spieler die Notwendige Anzahl an Runden gewonnen ?
   * Hier ist es tatsächlich egal ob Teamplay oder nicht, da beim Teamplay
   * ja jeder im Team einen Score bekommt ;)
   *)
  For i := 0 To high(fPLayer) Do Begin
    If (fPLayer[i].UID <> NoPlayer) And (fPLayer[i].Score >= fSettings.LastWinsToWinMatch) Then Begin
      result := true; // Die Statistik bucht HandleShowVictory
      break;
    End;
  End;
End;

Procedure TServer.LoadAi;
Var
  EnterID: integer;
Begin
  EnterID := LogEnter('TServer.LoadAi');
  If Not LoadAiLib() Then Begin
    logshow('Could not load ai, ai functions are not available.', llError);
    LogLeave(EnterID);
    exit;
  End;
  If AiInit() Then Begin
    logshow(format('Ai "%s" loaded successfully!', [AiVersion()]), llInfo);
    If AiLibLoaded <> AiLibName Then Begin
      logshow(format('The ai "%s" was not found (%s), the original ai is used.', [AiLibName, AiLibFile(AiLibName)]), llWarning);
    End;
  End
  Else Begin
    logshow('Failure on Ai load (AiInit returned false).', llError);
    UnLoadAiLib;
  End;
  If (fGameState = gsPlaying) And assigned(AiNewRound) Then Begin // Nicht wenn AiInit fehlgeschlagen ist (dann ist die Lib schon wieder entladen)
    // TODO: Diese 100% müssen noch einstellbar gemacht werden !
    AiNewRound(100);
  End;
  LogLeave(EnterID);
End;

Function TServer.AiSlotName(Index: integer): String;
Var
  i: integer;
Begin
  (*
   * Der Name kommt von der KI (optionaler Export AiPlayerName). Heißt ein echter Spieler genauso, wird " AI" angehängt,
   * die Namen müssen eindeutig sein (z.B. für das Handicap der Trefferpunkte)
   *)
  result := '';
  If Not assigned(AiPlayerName) Then exit;
  Try
    result := trim(String(AiPlayerName(Index)));
  Except
    result := '';
  End;
  If Not ValidNodeName(result) Then Begin
    result := '';
    exit;
  End;
  For i := 0 To high(fPLayer) Do Begin
    If (fPLayer[i].UID > 0) And (lowercase(fPLayer[i].UserName) = lowercase(result)) Then Begin
      result := copy(result, 1, 16) + ' AI';
      break;
    End;
  End;
End;

Function TServer.AiStatisticName(Index: integer): String;
Var
  s: String;
Begin
  (*
   * Alle Plätze einer KI zählen in der Statistik (Playerstats.csv) zusammen: der Name ohne die Platznummer,
   * davor der Kurzname der KI ("Nitro 3" -> "Smart Nitro"). Ohne Namen wie bisher die Version der KI.
   *)
  result := AiVersion();
  If Not assigned(AiPlayerName) Then exit;
  Try
    s := trim(String(AiPlayerName(Index)));
    While (s <> '') And (s[length(s)] In ['0'..'9']) Do
      delete(s, length(s), 1);
    s := trim(s);
    If s = '' Then exit;
    If assigned(AiDisplayName) And (trim(String(AiDisplayName())) <> '') Then
      s := trim(String(AiDisplayName())) + ' ' + s;
    result := s;
  Except
    result := AiVersion();
  End;
End;

Function TServer.AiSupportsCurrentMode: Boolean;
Var
  Bit: UInt32;
Begin
  // Ohne geladene KI ist die Maske 0
  If fSettings.TeamPlay Then Begin
    Bit := AiModeTeamplayBit;
  End
  Else Begin
    Bit := GameModeAiBits[EffectiveGameMode(fModSettings, fSettings.TeamPlay)];
  End;
  result := (AiGameModesMask And Bit) <> 0;
End;

Function TServer.AiNotSupportedText: String;
Var
  s: String;
Begin
  If AiGameModesMask = 0 Then Begin
    result := 'No ai loaded.';
  End
  Else Begin
    If fSettings.TeamPlay Then Begin
      s := 'team play';
    End
    Else Begin
      s := lowercase(GameModeNames[EffectiveGameMode(fModSettings, fSettings.TeamPlay)]);
    End;
    result := format('The loaded ai (%s) does not support the game mode %s.', [AiVersion(), s]);
  End;
End;

Procedure TServer.HurryHandling;
Begin
  If fPlayingTimedesc = -1000 Then exit; // Nicht im Infinity Mode
  If Not fActualField.BombsEnabled Then exit; // Es gibt wohl keine Spieler mehr auf der Karte -> kein Hurry mehr ;)
  If fPlayingTimedesc = 85000 Then Begin
    SendChunk(miShowHurry, Nil, 0);
  End;
  If fPlayingTimedesc <= 80000 Then Begin
    If fPlayingTimedesc Mod 500 = 0 Then Begin
      fActualField.IncHurry();
      HandlePlaySoundEffect(0, seHurryBrick);
    End;
  End;
End;

Procedure TServer.Execute;
Var
  n: QWord;
  EnterID, EnterID2: integer;
Begin
  EnterID := LogEnter('TServer.Execute');
  // Loop in einer Endlosschleife, so lange bis 1000ms lang kein Client mehr connected ist, dann raus
  While factive Do Begin
    fChunkManager.CallAction(); // Alle Aktuellen Aufgaben des TCP-Stacks Abbarbeiten
    fUDP.CallAction();
    If fKickAllPlayer Then Begin
      EnterID2 := LogEnter('KickAllPlayer');
      fKickAllPlayer := false;
      HandleSwitchToWaitForPlayersToConnect();
      LogLeave(EnterID2);
    End;
    // Before the frame handling, because a lost player can end the round (the state is checked again below)
    If fGameState = gsPlaying Then KickSilentPlayers();
    If fGameState = gsPlaying Then Begin // Im Spielmodus Frames und Updates der Clients Berechnen
      //  alle 10 s Loggen wie Groß die Spieldaten waren, welche gesandt
      n := GetTickCount64();
      If fFrameLog.TimeStamp + 10000 <= n Then Begin
        fFrameLog.TimeStamp := n;
        If fFrameLog.Count <> 0 Then Begin
          log(Format('Send %d frames with avg size of %.1f Bytes.', [fFrameLog.Count, fFrameLog.AccumulatedSize / fFrameLog.Count]), lldebug);
        End
        Else Begin
          log('Send 0 frames.', lldebug);
        End;
        fFrameLog.Count := 0;
        fFrameLog.AccumulatedSize := 0;
      End;
      CheckSynchrons; //Sind alle Player noch Synchron, wenn nein Warten
      //      If fpausing Then Begin // Zählen der Pausenzeit
      //        n := GetTickCount64;
      //        If n <> pt Then Begin
      //          fOverAllPausingTime := fOverAllPausingTime + n - pt;
      //          pt := n;
      //        End;
      //      End
      //      Else Begin
      //        pt := GetTickCount64;
      //      End;
      If (Not (fpausing Or fSyncPause)) Then Begin
        n := GetTickCount64();
        If FLastFrameTimestamp + FrameRate <= n Then Begin
          // Durch das Aufaddieren der Zeit und nicht direkt setzen auf n könnte hier eine
          // Überpropertionale rechenlast erzeugt werden, besonders, wenn CreateNewFrame, länger dauert als (FrameRate Div Speedup)
{$IFDEF Release}
          FLastFrameTimestamp := FLastFrameTimestamp + FrameRate;
{$ELSE}
          // Sonst scrollt die Zeit ewig weiter, wenn man mim Debugger die Zeit anhällt
          FLastFrameTimestamp := n;
{$ENDIF}
          CreateNewFrame;
        End;
        // Egal, welcher Speedup, das Spiel wird mit konstanter Rate Aktualisiert
        If fLastClientUpdateTimestamp + UpdateRate <= n Then Begin
          fLastClientUpdateTimestamp := n; // fLastClientUpdateTimestamp + UpdateRate; Verhindern von oben beschriebener Situation
          // Only send updates if there are connected clients
          If GetActivePlayerCount() > 0 Then Begin
            UpdateAllClients;
          End;
        End;
      End;
    End;
    (*
     * Ab hier geht es nur noch darum zu erkennen ob die Anwendung beendet werden
     * soll.
     *)
    If KeyPressed Then Begin
      Case ReadKey() Of
        #27: Begin
            Log('Close by user input.', llInfo);
            factive := false;
          End;
        'a', 'A': Begin
            LoadAi;
            If GetActivePlayerCount() <> 0 Then Begin
              SendModInfo(0); // Die Clients zeigen an, welche Spielmodi die KI kann
              RefreshAllPlayerStats(0); // und die Namen der KI Spieler
            End;
          End;
        'u', 'U': Begin
            UnLoadAiLib;
            LogShow('Disabled ai', llInfo);
            If GetActivePlayerCount() <> 0 Then Begin
              SendModInfo(0);
              RefreshAllPlayerStats(0);
            End;
          End;
      End;
    End;
    // Beenden Bedingung erkennen
    If GetActivePlayerCount() <> 0 Then Begin
      fLastActiveTickTimestamp := GetTickCount64();
    End
    Else Begin
      // fAutotimeout ms lang keine Activen Clients, dieser Server kann geschlossen werden
      If (fAutotimeout <> 0) Then Begin
        If (fLastActiveTickTimestamp + fAutotimeout < GetTickCount64()) Then Begin
          factive := false;
        End;
      End;
      {
      // Zwangsabbruch, weil der Server sich selbst geschlossen hat
      If Not fChunkManager.Connected Then Begin
        log('Chunkmanager lost connection.', llfatal);
        factive := false;
      End;
      }
    End;
    If fGameState = gsPlaying Then Begin
{$IFDEF Windows}
      sleep(0);
{$ELSE}
      sleep(1);
{$ENDIF}
    End
    Else Begin
      sleep(1);
    End;
  End;
  LogLeave(EnterID);
End;

Procedure TServer.LoadStatistics;
Var
  ini: TIniFile;
  ss: TStatSelector;
  g: TGUID;
  EnterID: Integer;
Begin
  EnterID := LogEnter('TServer.LoadStatistiks');
  ini := TIniFile.Create(GetAtomicStatsFile());
  For ss In TStatSelector Do Begin
    fStatistik.Total[ss] := ini.ReadInt64('Total', StatSelectorToString(ss), 0);
  End;
  fServerID := ini.ReadString('Server', 'ID', '');
  ini.free;
  (*
   * Alles Aktuelle = 0 ;)
   *)
  FillChar(fStatistik.LastRun, sizeof(fStatistik.LastRun), 0);
  If fServerID = '' Then Begin
    // Der erste Start: die Kennung gleich speichern, der Launcher erkennt daran den eigenen Server
    CreateGUID(g);
    fServerID := copy(GUIDToString(g), 2, 36);
    SaveStatistics();
  End;
  LogLeave(EnterID);
End;

Procedure TServer.HandleUpdateModSettings(Const Stream: TStream; UID: integer);
Var
  EnterID: Integer;
  s: String;
Begin
  EnterID := LogEnter('TServer.HandleUpdateModSettings');
  // Nur der Master bestimmt die Mods, und auch nur so lange das Match noch nicht läuft
  If (UID <> fSettings.MasterUid) Or (Not (fGameState In [gsWaitForPlayersToConnect, gsPlayerSetup, gsMapSetup])) Then Begin
    log('Ignored mod settings from ' + inttostr(UID), llWarning);
    LogLeave(EnterID);
    exit;
  End;
  // Defaults und Grenzen teilen sich Server, Client und Launcher (siehe uatomic_common)
  ModSettingsFromString(Stream.ReadAnsiString, fModSettings);
  ApplyModSettingsToFields();
  s := ActiveModsText();
  If s <> '' Then log(s, llInfo);
  SendModInfo(0); // Alle bereits angemeldeten Spieler brauchen die neuen Werte
  LogLeave(EnterID);
End;

Procedure TServer.ApplyModSettingsToFields;
Var
  i: Integer;
Begin
  For i := 0 To high(fFields) Do Begin
    fFields[i].WhiteBombChance := 0;
    If fModSettings.WhiteBomb Then fFields[i].WhiteBombChance := fModSettings.WhiteBombChance;
    fFields[i].FlameThrowerChance := 0;
    If fModSettings.FlameThrower Then fFields[i].FlameThrowerChance := fModSettings.FlameThrowerChance;
    fFields[i].ItemChance := -1;
    If fModSettings.ItemConfig Then Begin
      fFields[i].ItemChance := fModSettings.ItemChance;
      fFields[i].ItemWeights := fModSettings.ItemWeights;
      // Ohne eine einzige Krankheit würde das Krankheits Item nichts tun, also kommt es dann gar nicht vor
      If WeightSum(fModSettings.DiseaseWeights) = 0 Then fFields[i].ItemWeights[puDisease] := 0;
    End;
    fFields[i].FlameThrowerFuelMs := fModSettings.FlameThrowerFuelMs;
    fFields[i].FlameThrowerBurnItems := fModSettings.FlameThrowerBurnItems;
    fFields[i].FlameThrowerIgniteBombs := fModSettings.FlameThrowerIgniteBombs;
    fFields[i].FlameThrowerIgniteMs := fModSettings.FlameThrowerIgniteMs;
    fFields[i].WrapLeftRight := fModSettings.OpenBorders And fModSettings.OpenBordersLeftRight;
    fFields[i].WrapTopBottom := fModSettings.OpenBorders And fModSettings.OpenBordersTopBottom;
    fFields[i].PortalTopBottom := fModSettings.Teleporters And fModSettings.TeleportersTopBottom;
    fFields[i].PortalLeftRight := fModSettings.Teleporters And fModSettings.TeleportersLeftRight;
    fFields[i].CarryBomb := fModSettings.CarryBomb;
    fFields[i].CarryBombControl := fModSettings.CarryBombControl;
    fFields[i].CarryBombMaxMs := fModSettings.CarryBombMaxMs;
    fFields[i].CarryBombThrowRange := fModSettings.CarryBombThrowRange;
    fFields[i].CarryBombOwnOnly := fModSettings.CarryBombOwnOnly;
    fFields[i].CarryBombMaxExplode := fModSettings.CarryBombMaxExplode;
  End;
End;

Procedure TServer.SendModInfo(UID: integer);
Var
  m: TMemoryStream;
  i: Integer;
Begin
  // Ob der Mod Test Modus an ist (nur der Master darf Test Befehle ausführen), wie Geister flackern und wie durchsichtig "durch Blöcke laufen" ist
  m := TMemoryStream.Create;
  m.Write(fModSettings.ModTestMode, sizeof(fModSettings.ModTestMode));
  m.Write(fModSettings.GhostFlickerMs, sizeof(fModSettings.GhostFlickerMs));
  m.Write(fModSettings.BrickWalkTransparency, sizeof(fModSettings.BrickWalkTransparency));
  // Spielmodus Hunter: Modus, Darstellung des Gejagten und welche Spielmodi die KI kann (für die Anzeige im Player Setup)
  m.Write(fModSettings.GameMode, sizeof(fModSettings.GameMode));
  m.Write(fModSettings.HuntedGold, sizeof(fModSettings.HuntedGold));
  m.Write(fModSettings.HuntedAura, sizeof(fModSettings.HuntedAura));
  m.Write(fModSettings.HuntedAuraSelf, sizeof(fModSettings.HuntedAuraSelf));
  m.Write(AiGameModesMask, sizeof(AiGameModesMask));
  // Action Replay: Länge in ms, 0 = aus (die Clients schneiden mit und spielen am Rundenende ab)
  i := 0;
  If fModSettings.ActionReplay Then i := fModSettings.ActionReplaySec * 1000;
  m.Write(i, sizeof(i));
  SendChunk(miModInfo, m, UID);
End;

Function TServer.ActiveModsText: String;
Begin
  result := '';
  If fModSettings.StunOnBombLanding Then result := result + ', stun on bomb landing';
  If fModSettings.PunchStun Then result := result + ', boxing glove';
  If fModSettings.PositiveDisease Then result := result + ', positive disease';
  If fModSettings.BrickWalk Then result := result + ', walk through bricks';
  If fModSettings.FlashDisease Then result := result + ', white screen';
  If fModSettings.WhiteBomb Then result := result + ', white bomb';
  If fModSettings.FlameThrower Then result := result + ', flamethrower';
  If fModSettings.HitPoints Then result := result + ', hit points';
  If fModSettings.Ghosts Then result := result + ', ghosts';
  If fModSettings.GloveAtStart Then result := result + ', glove at start';
  If fModSettings.CarryBomb Then result := result + ', carry bombs';
  If fModSettings.OpenBorders Then result := result + ', open borders';
  If fModSettings.Teleporters Then result := result + ', teleporters';
  If fModSettings.ActionReplay Then result := result + ', action replay';
  If fModSettings.ItemConfig Then result := result + ', items & diseases';
  If fModSettings.GameMode = gmHunter Then result := result + ', hunter';
  If fModSettings.ModTestMode Then result := result + ', mod test mode';
  If result <> '' Then Begin
    result := 'Active mods: ' + copy(result, 3, length(result));
  End;
End;

Procedure TServer.ApplyStartItems(Var Powers: TAtomicPowers; Items: String);
Var
  sl: TStringList;
  i, j, cnt: integer;
  item: String;
  EnterID: integer;
Begin
  EnterID := LogEnter('TServer.ApplyStartItems');
  (*
   * Format: "kick,punch,grab,bomb*3" -> optional mit *n wie oft das Item genommen wird.
   * "trigger" bezieht sich auf die bis dahin vorhandenen Bomben, sollte also hinter "bomb" stehen.
   *)
  sl := TStringList.Create;
  sl.Delimiter := ',';
  sl.StrictDelimiter := true;
  sl.DelimitedText := Items;
  For i := 0 To sl.Count - 1 Do Begin
    item := lowercase(trim(sl[i]));
    cnt := 1;
    j := pos('*', item);
    If j > 0 Then Begin
      cnt := max(0, StrToIntDef(trim(copy(item, j + 1, length(item))), 1));
      item := trim(copy(item, 1, j - 1));
    End;
    Case item Of
      '': Begin // Nix zu tun
        End;
      'bomb': Begin
          Powers.AvailableBombs := Powers.AvailableBombs + cnt;
          Powers.OverAllBombs := Powers.OverAllBombs + cnt;
        End;
      'flame': Powers.FlameLen := min(99, Powers.FlameLen + cnt);
      'goldflame': Powers.FlameLen := 99;
      'speed': Powers.Speed := min(Powers.Speed * power(AtomicSpeedChange, cnt), AtomicMaxSpeed);
      'kick': Powers.CanKickBombs := true;
      'punch': Powers.CanPunchBombs := true;
      'grab': Begin
          Powers.CanGrabBombs := true;
          Powers.CanSpooger := false;
        End;
      'spooger': Begin
          Powers.CanSpooger := true;
          Powers.CanGrabBombs := false;
        End;
      'jelly': Powers.JellyBombs := true;
      'trigger': Powers.TriggerBomb := Powers.OverAllBombs;
    Else Begin
        log('Mod settings: unknown StartItem "' + item + '"', llWarning);
      End;
    End;
  End;
  sl.free;
  LogLeave(EnterID);
End;

Procedure TServer.SaveStatistics;
Var
  ini: TIniFile;
  ss: TStatSelector;
  EnterID: Integer;
  s: String;
Begin
  EnterID := LogEnter('TServer.SaveStatistiks');
  s := GetAtomicStatsFile();
  If Not ForceDirectories(ExtractFileDir(s)) Then Begin
    log('Unable to create: ' + s, llCritical);
    LogLeave(EnterID);
    exit;
  End;
  ini := TIniFile.Create(s);
  Try
    ini.WriteString('Server', 'ID', fServerID);
    For ss In TStatSelector Do Begin
      ini.writeInt64('Total', StatSelectorToString(ss), fStatistik.Total[ss] + fStatistik.LastRun[ss]);
    End;
    For ss In TStatSelector Do Begin
      ini.writeInt64('LastRun', StatSelectorToString(ss), fStatistik.LastRun[ss]);
    End;
  Finally
    ini.free;
  End;
  LogLeave(EnterID);
End;

Procedure TServer.LoadPlayerStatistics;
Var
  EnterID: Integer;
Begin
  EnterID := LogEnter('TServer.LoadPlayerStatistiks');
  fPlayerStatistics.LoadPlayerStatistics(GetAtomicPlayerStatsFile());
  LogLeave(EnterID);
End;

Procedure TServer.SavePlayerStatistics;
Var
  EnterID: Integer;
Begin
  EnterID := LogEnter('TServer.SavePlayerStatistiks');
  fPlayerStatistics.SavePlayerStatistics(GetAtomicPlayerStatsFile());
  LogLeave(EnterID);
End;

Procedure TServer.SendServerStatistics(UID: integer);
Var
  m: TMemoryStream;
  sl: TStringList;
  ss: TStatSelector;
  i: Integer;
Begin
  (*
   * Die Statistik liegt bei dem, der den Server laufen lässt. Damit ein Client sie auch später noch
   * (im Launcher) ansehen kann, bekommt er eine Kopie, siehe TGame.HandleServerStatistics
   * Version, Server ID, Rechnername, [Total] als "Key=Wert" Zeilen, Playerstats.csv
   *)
  sl := TStringList.Create;
  For ss In TStatSelector Do Begin
    sl.Add(StatSelectorToString(ss) + '=' + IntToStr(fStatistik.Total[ss] + fStatistik.LastRun[ss]));
  End;
  m := TMemoryStream.Create;
  i := ServerStatisticsVersion;
  m.Write(i, sizeof(i));
  m.WriteAnsiString(fServerID);
  m.WriteAnsiString(GetAtomicComputerName());
  m.WriteAnsiString(sl.Text);
  m.WriteAnsiString(fPlayerStatistics.AsText());
  sl.free;
  SendChunk(miServerStatistics, m, UID);
End;

Procedure TServer.BookPlayTime;
Var
  i: Integer;
Begin
  For i := 0 To high(fPLayer) Do Begin
    If (fPLayer[i].UID <> NoPlayer) And (fAliveMs[i] > 0) Then Begin
      fPlayerStatistics.UpdatePlayerID(i, pssPlayTimeMs, fAliveMs[i]);
    End;
    fAliveMs[i] := 0;
  End;
End;

End.


/*
 * Simple AI Agent
 * HbEdit plugin
 *
 * Copyright 2026 Alexander S.Kresin <alex@kresin.ru>
 * www - http://www.kresin.ru
 */

#include "inkey.ch"

#define S_INIT            0
#define S_WAIT            1

DYNAMIC LLM_Service, LLM_OpenAI, LLM_Llama, LLM_Gigachat
DYNAMIC HWINDOW, HWG_PROCESSMESSAGE

STATIC oClient, cPlugPath
STATIC oService
STATIC nStatus

FUNCTION plug_aiagent( oEdit, cPath )

   LOCAL cHrb := "aiagent_class.hrb", cProjPath, arr, i
   LOCAL cName := "$AI Agent"
   LOCAL bWPane := {|o,l,y|
      LOCAL nCol := Col(), nRow := Row(), cLen, nchars
      DevPos( y, o:x1 )
      IF nStatus == S_INIT
         cLen := Ltrim(Str(Len(o:aText))); nchars := Len(cLen)
         DevOut( "AI Agent   F2: Menu" )
         DevPos( y, o:x2 - 18 )
         DevOut( PAdl(Ltrim(Str(o:nLine)),nchars) + "/" + cLen + "  " )
         DevOut( "[" + Ltrim(Str(Int(o:nPos))) + "]" )
      ELSEIF nStatus == S_WAIT
         DevOut( "AI Agent Esc - Cancel" )
      ENDIF

      DevPos( nRow, nCol )
      RETURN Nil
   }
   LOCAL bEndEdit := {||
      LOCAL i
      IF oClient:lClose
         FOR i := 1 TO Len( LLM_Service():aList )
            LLM_Service():aList[i]:ClearContext()
            LLM_Service():aList[i]:cSystem := ""
            LLM_Service():aList[i]:ClearContext()
            LLM_Service():aList[i] := Nil
         NEXT
         LLM_Service():aList := {}
         oService := Nil
      ENDIF
      RETURN Nil
   }

   cPlugPath := cPath

   IF !edi_CheckCurl()
      RETURN Nil
   ENDIF

   IF !hb_hHaskey( FilePane():hMisc,"aiagent_class" )
      FilePane():hMisc["aiagent_class"] := hb_hrbLoad( cPath + cHrb )
   ENDIF

   LLM_Service():cWorkDir    := "ai_work"
   LLM_Service():cPromptsDir := "ai_prompts"
   LLM_Service():cToolsDir   := "ai_tools"
   LLM_Service():cSkillsDir  := "ai_skills"
   LLM_Service():cLogDir     := "ai_log"

   LLM_Service():cIniFile := "plug_aiagent.ini"
   LLM_Service():cProjPath := LLM_Service():cBasePath := cPlugPath
   cProjPath := Iif( hb_Version(20), "/", hb_curDrive() + ":\" ) + CurDir() + hb_ps()
   IF File( cProjPath + LLM_Service():cIniFile )
      LLM_Service():cProjPath := cProjPath
   ELSE
      IF edi_Alert( NameShortcut( cProjPath, 42, '~', oEdit:lUtf8 ) + ;
         ";Do you want to use agent in this directory;and create " + ;
         LLM_Service():cIniFile + " here?", "No", "Yes" ) == 2

         LLM_Service():cProjPath := cProjPath
         IF !File( cPlugPath + LLM_Service():cIniFile )
            WriteIni( cPlugPath + LLM_Service():cIniFile )
         ENDIF
         hb_vfCopyFile( cPlugPath + LLM_Service():cIniFile, cProjPath + LLM_Service():cIniFile )
         IF !hb_dirExists( cProjPath + LLM_Service():cLogDir )
            MakeDir( cProjPath + LLM_Service():cLogDir )
         ENDIF
         IF !hb_dirExists( cProjPath + LLM_Service():cWorkDir )
            MakeDir( cProjPath + LLM_Service():cWorkDir )
         ENDIF
         IF !hb_dirExists( cProjPath + LLM_Service():cPromptsDir )
            MakeDir( cProjPath + LLM_Service():cPromptsDir )
            IF !Empty( arr := Directory( cPlugPath + LLM_Service():cPromptsDir + hb_ps() + "sys_*.txt" ) )
               hb_AIns( arr, 1, "None" + Space(18), .T. )
               FOR i := 2 TO Len( arr )
                  arr[i] := arr[i,1]
               NEXT
               IF ( i := FMenu( oEdit, arr, oEdit:y1+2, oEdit:x1+4,,,,,,,,,, "Select sys.prompt" ) ) > 1
                  hb_vfCopyFile( cPlugPath + LLM_Service():cPromptsDir + hb_ps() + arr[i], ;
                    cProjPath + LLM_Service():cPromptsDir + hb_ps() + "system.txt"  )
               ENDIF
            ENDIF
         ENDIF
      ENDIF
   ENDIF

   hag_RdIni( LLM_Service():cProjPath + LLM_Service():cIniFile )

   IF Empty( oService := hag_SelectModel() )
      RETURN Nil
   ENDIF

   nStatus := S_INIT
   oClient := mnu_NewBuf( oEdit )
   oClient:cFileName := cName
   oClient:bWriteTopPane := bWPane
   oClient:bOnKey := {|o,n| hag_OnKey(o,n) }
   oClient:bStartEdit := {|| hag_Start() }
   oClient:bEndEdit := bEndEdit
   oClient:cp := "UTF8"
   hb_cdpSelect( oClient:cp )
   oClient:lUtf8 := .T.
   oClient:lWrap := .T.

   SetSyntax( "hag" )

   oClient:hCargo := hb_hash()
   oClient:hCargo["help"] := "AI Agent hot keys" + Chr(10) + ;
      "  F2 - Menu" + Chr(10) + "  F3 - New prompt" + Chr(10) + "  F5 - Run agent cycle" + Chr(10) + ;
      "  Ctrl-Tab - Switch Buffer" + Chr(10) + "  F10 - Exit" + Chr(10)

   hag_Textout( oService:id + ": " + oService:cUrl )

   RETURN Nil

STATIC FUNCTION hag_Start()

   IF nStatus == S_INIT
   ELSEIF nStatus == S_WAIT
      IF Empty( oService:hOpt["cycle"] )
         hag_Ask( .T. )
      ELSE
         hag_Cycle( .T. )
      ENDIF
   ENDIF

   RETURN Nil

STATIC FUNCTION hag_OnKey( oEdit, nKeyExt )

   LOCAL nKey := hb_keyStd(nKeyExt)

   IF nKey == K_F3
      hag_Ask()
      RETURN -1

   ELSEIF nKey == K_F2

      RETURN hag_Menu()

   ELSEIF nKey == K_F5

      hag_InitCycle()
      RETURN -1

   ELSEIF nKey == K_F1

      mnu_Help( oClient )
      hb_cdpSelect( oClient:cp )
      RETURN -1

   ELSEIF nKey == K_F10
      hag_SaveSession()
      RETURN 0
   ENDIF

   RETURN 0

STATIC FUNCTION hag_Menu()

   LOCAL aMenu := { {"New prompt",,,"F3"}, {"Run agent cycle",,,"F5"}, ;
   {"Clear context",,}, {"Load saved session",,}, {"Change model",,}, ;
   {"Run tests",,}, {"Exit",,,"F10"} }
   LOCAL i, xVal

   i := FMenu( oClient, aMenu, oClient:y1+2, oClient:x1+4 )
   IF i == 1
      hag_Ask()

   ELSEIF i == 2
      hag_InitCycle()

   ELSEIF i == 3
      hag_SaveSession()
      oService:ClearContext()
      hag_Textout( Chr(10) + '"' + Replicate( '-', 24 ) + '"' + Chr(10) )

   ELSEIF i == 4
      hag_LoadSession()

   ELSEIF i == 5
      IF !Empty( xVal := hag_SelectModel() )
         oService := xVal
         hag_Textout( Chr(10) + oService:id + ": " + oService:cUrl )
      ENDIF

   ELSEIF i == 6
      hag_Tests()

   ELSEIF i == 7
      RETURN 0x4100000A
   ENDIF

   RETURN -1

STATIC FUNCTION hag_Ask( lContinue )

   LOCAL cPrompt := "", aAnswer, cPath

   IF Empty( lContinue )
      IF Empty( oService:aHistory )
         IF hag_SystemPrompt()
            hag_Textout( '"--- System prompt ---"' )
            hag_Textout( "<hag> " + oService:ParsePrompt( oService:cSystem ) + " </hag>" )
         ENDIF
         IF File( cPath :=  ( LLM_Service():cProjPath + LLM_Service():cPromptsDir + ;
            hb_ps() + "tick_init_prompt.txt" ) )
            cPrompt := Memoread( cPath )
         ENDIF
      ELSE
         cPrompt := oService:cPrompt
      ENDIF
      IF Empty( cPrompt := edi_MsgGet_ext( cPrompt, oClient:y1, oClient:x1, ;
         oClient:y1+Int((oClient:y2-oClient:y1)/2)+2, oClient:x2, oClient:cp, .T.,, "Prompt" ) )
         RETURN Nil
      ENDIF

      hag_Textout( '"------ Prompt ' + Ltrim(Str( oService:nCyclesCurr+1 )) + ' ------"' )
      hag_Textout( "<hag> " + oService:ParsePrompt( cPrompt ) + " </hag>" )
      hag_Textout( '"------ Answer ------"' )
     oService:cPrompt := cPrompt
      IF !oService:Send()
         hag_Textout( "Error sending prompt" )
         RETURN Nil
      ENDIF
   ENDIF

   oService:hOpt["cycle"] := Nil
   edi_Wait( "Wait..." )
   aAnswer := Wait4Ans()
   edi_Wait()
   IF Valtype( aAnswer ) == "C"
      hag_Textout( aAnswer )
      RETURN Nil
   ELSEIF !Empty( aAnswer )
      IF Len( aAnswer ) == 1
         hag_Textout( hb_ValToExp( aAnswer ) )
      ELSE
         hag_Textout( aAnswer[1] )
      ENDIF
   ELSE
      hag_Textout( "No answer" )
   ENDIF

   RETURN Nil

STATIC FUNCTION hag_InitCycle()

   LOCAL cPath, cPrompt := "", n := 0, aParams, lFirst

   IF ( aParams := hag_GetCycleParams() ) == Nil
      RETURN Nil
   ENDIF

   oService:hOpt["cycle"] := aParams
   IF Empty( oService:aHistory )
      lFirst := .T.
      IF hag_SystemPrompt()
         hag_Textout( '"--- System prompt ---"' )
         hag_Textout( "<hag> " + oService:ParsePrompt( oService:cSystem ) + " </hag>" )
      ELSE
         RETURN Nil
      ENDIF
      IF File( cPath := ( LLM_Service():cProjPath + LLM_Service():cPromptsDir + hb_ps() + "tick_init_prompt.txt" ) )
         cPrompt := Memoread( cPath )
      ENDIF
   ELSE
      lFirst := .F.
      cPrompt := oService:cPrompt
   ENDIF

   IF ( !Empty( cPrompt := edi_MsgGet_ext( cPrompt, oClient:y1, oClient:x1, ;
      oClient:y1+Int((oClient:y2-oClient:y1)/2)+2, oClient:x2, oClient:cp, .T.,, "Prompt" ) ) .OR. ;
      !Empty( oService:cSystem ) ) .AND. Lastkey() != K_ESC

      oService:cPrompt := cPrompt
      hag_Cycle()

      oService:Log( "--------------" + Chr(10) )

   ENDIF

   RETURN Nil

STATIC FUNCTION hag_Cycle( lContinue )

   LOCAL n, aAns, cUserPrompt := "", pArr
   LOCAL aParams := oService:hOpt["cycle"]
   LOCAL nCycles := aParams[1], nDelayInCycle := aParams[2], lAskMan := aParams[3], lClear := aParams[4]

   IF Empty( lContinue )
      oService:lFinish := .F.
      IF lClear == Nil .OR. lClear
         hag_SaveSession()
         oService:ClearContext()
      ENDIF
      IF Empty( nCycles ); nCycles := oService:nCyclesMax; ENDIF
   ENDIF

   n := 1
   DO WHILE n <= nCycles .AND. !oService:lFinish
      IF Empty( lContinue )
         oService:AddMsgFromMan()
         hag_Textout( '"------ ' + Iif( n<0, "Last", Ltrim(Str(oService:nCyclesCurr+1)) ) + ' ------"' )
         hag_Textout( "<hag> " + oService:ParsePrompt( oService:cPrompt ) + " </hag>" )
         edi_Wait( "Wait (" + Ltrim(Str(oService:nCyclesCurr+1)) + ")" )

         IF !oService:Send()
            edi_Alert( "Error sending prompt" )
            EXIT
         ENDIF
      ELSE
         lContinue := .F.
         edi_Wait( "Wait (" + Ltrim(Str(oService:nCyclesCurr+1)) + ")" )
      ENDIF
      aAns := Wait4Ans()

      IF Valtype( aAns ) == "C"
         oService:hOpt["cycle"][2] -= n
         RETURN Nil
      ELSEIF Empty( aAns )
         EXIT
      ELSEIF Len( aAns ) == 1
         hag_Textout( hb_ValToExp( aAns[1] ) )
         EXIT
      ENDIF

      cbFunc( aAns, Iif( n==nCycles, -1, n ), nDelayInCycle )

      IF lAskMan .AND. !Empty( oService:cAskMan )
         edi_Alert( "Message_for_man:;" + oService:cAskMan )
         oService:cAskMan := ""
         EXIT
      ENDIF
      n ++
   ENDDO

   edi_Wait()

   oService:hOpt["cycle"] := Nil
   oService:lFinish := .F.

   RETURN Nil

STATIC FUNCTION hag_GetCycleParams()

   LOCAL y1 := 5, x1 := Int(MaxCol()/2)-15, x2 := x1+30
   LOCAL cBuf, oldc := SetColor( TEdit():cColorSel + "," + TEdit():cColorMenu )
   LOCAL aGets := { ;
      {y1+1,x1+2, 11, "Cycles:"}, ;
      { y1+1,x1+10, 0, Ltrim(Str(oService:nCyclesMax)), 3 }, ;
      {y1+2,x1+2, 11, "Delay (sec):"}, ;
      { y1+2,x1+15, 0, "1", 4 }, ;
      {y1+4,x1+3, 1, .T., 1 }, {y1+4,x1+2, 11, "[x] Ask Man" }, ;
      {y1+5,x1+3, 1, .F., 1 }, {y1+5,x1+2, 11, "[ ] Clear context" } }

   cBuf := Savescreen( y1, x1, y1 + 6, x2 )
   @ y1, x1, y1 + 6, x2 BOX "┌─┐│┘─└│ "
   @ y1+3, x1 SAY "├"
   @ y1+3, x2 SAY "┤"
   @ y1+3, x1+1 TO y1+3, x2-1

   edi_READ( aGets )
   Restscreen( y1, x1, y1 + 6, x2, cBuf )
   SetColor( oldc )
   IF LastKey() == K_ESC
      RETURN Nil
   ENDIF

   RETURN { Val(aGets[2,4]), Max( 0.1, Val(aGets[4,4]) ), aGets[5,4], aGets[7,4] }

STATIC FUNCTION cbFunc( aAnswer, n, nDelayInCycle )

   LOCAL nSec, nKey

   edi_Wait()

   hag_Textout( '"------ Assistant ------"' )
   IF !Empty( aAnswer )
      hag_Textout( aAnswer[1] )
   ELSE
      hag_Textout( "Empty answer" )
   ENDIF
   hag_Textout( Chr(10) )
   IF n < 0
      hag_Textout( "Finish!" )
      RETURN Nil
   ENDIF
   edi_Wait( "Wait (" + Ltrim(Str(oService:nCyclesCurr)) + ")" )

   nSec := Seconds()
   DO WHILE Seconds() - nSec < nDelayInCycle
      IF ( nKey := Inkey( 0.1 ) ) == K_SPACE
         EXIT
      ELSEIF nKey == K_ESC
         oService:lFinish := .T.
         EXIT
      ENDIF
   ENDDO

   RETURN Nil

STATIC FUNCTION Wait4Ans( lNoTab )

   LOCAL aAns, nKey

   nStatus := S_WAIT
   oClient:WriteTopPane()

   DO WHILE ( aAns := oService:GetAnswer() ) == Nil
      nKey := Inkey( 0.2 )
      IF nKey == K_ESC
         oService:Break()
         EXIT
      ELSEIF !Empty(lNoTab) .AND. (nKey == K_CTRL_TAB .OR. nKey == K_SH_TAB)
         IF Len( TEdit():aWindows ) == 1
            Hbc( oClient )
         ELSE
            oClient:lShow := .F.
            TEdit():nCurr ++
         ENDIF
         RETURN ""
      ENDIF
   ENDDO

   nStatus := S_INIT
   oClient:WriteTopPane()

   RETURN aAns

STATIC FUNCTION hag_SystemPrompt()

   LOCAL cQue, cPath

   IF File( cPath := ( LLM_Service():cProjPath + LLM_Service():cPromptsDir + hb_ps() + "system.txt" ) )
      oService:SetSystemPrompt( Memoread( cPath ) )
   ENDIF
   IF !Empty( cQue := edi_MsgGet_ext( oService:cSystem, oClient:y1, oClient:x1, ;
      oClient:y1+Int((oClient:y2-oClient:y1)/2)+2, oClient:x2, oClient:cp, .T.,, "System_prompt" ) )
      oService:cSystem := cQue
      RETURN .T.
   ENDIF

   RETURN .F.

STATIC FUNCTION hag_Textout( cLine )

   LOCAL n := Len( oClient:aText ), nLine

   IF n == 1 .AND. Empty( oClient:aText[1] )
      oClient:aText[1] := cLine
   ELSE
      n ++
      oClient:InsText( n, 1, cLine )
   ENDIF

   edi_Move( oClient, 71 )   // Go to end
   edi_Move( oClient, 107, Int((oClient:y2-oClient:y1)/2) )  // Go up
   edi_Move( oClient, 106, Int((oClient:y2-oClient:y1)/2) )  // Go down
   oClient:TextOut()
   IF hb_isFunction( "HWINDOW" )
      HWindow():GetMain():Refresh()
      hwg_ProcessMessage()
   ENDIF
   cedi_Sleep( 50 )
   Inkey( 0.1 )

   RETURN Nil

STATIC FUNCTION hag_SelectModel()

   LOCAL aList := {}, i, oNew

   FOR i := 1 TO Len( LLM_Service():aList )
      AAdd( aList, LLM_Service():aList[i]:id )
   NEXT

   i := 1
   IF Empty( aList ) .OR. ( Len( aList ) > 1 .AND. ( ( i := FMenu( oClient, aList ) ) == 0 ) )
      RETURN Nil
   ENDIF

   oNew := LLM_Service():aList[i]
   IF !Empty( oService ) .AND. !( oNew == oService )
      oNew:cSystem := oService:cSystem
      oNew:aHistory := oService:aHistory
      oNew:nCyclesCurr := oService:nCyclesCurr
      oService:ClearContext()
   ENDIF

   RETURN oNew

STATIC FUNCTION hag_LoadSession()

   LOCAL aSess := hb_Directory( LLM_Service():cProjPath + "sess_*.txt" ), i, cBuff, arr
   LOCAL pArr, cRole

   IF Empty( aSess )
      edi_Alert( "No saved sessions" )
      RETURN Nil
   ENDIF

   FOR i := 1 TO Len( aSess )
      aSess[i] := aSess[i,1]
   NEXT

   IF ( i := FMenu( oClient, aSess, oClient:y1+2, oClient:x1+4 ) ) > 0
      hag_SaveSession()
      oService:ClearContext()

      hb_JsonDecode( Memoread( LLM_Service():cProjPath + aSess[i] ), @arr )
      IF !Empty( arr )
         IF Valtype( ATail( arr ) ) == "C"
            oService:cPrompt := ATail( arr )
            hb_ADel( arr, Len(arr), .T. )
         ENDIF
         FOR i := 1 TO Len( arr )
            pArr := arr[i]
            IF ( cRole := pArr["role"] ) == "system"
               hag_Textout( '"--- System prompt ---"' )
            ELSEIF cRole == "user"
               hag_Textout( '"------ ' + Ltrim(Str(i)) + ' ------"' )
            ELSE
               hag_Textout( '"------ Assistant ------"' )
            ENDIF
            hag_Textout( "<hag> " + pArr["content"] + " </hag>" )
         NEXT
         oService:aHistory := arr
         IF Empty( oService:aTools )
            oService:LoadTools()
         ENDIF
      ELSE
         edi_Alert( "Error restoring session" )
      ENDIF

   ENDIF

   RETURN Nil

STATIC FUNCTION hag_SaveSession()

   LOCAL cFile, cTime

   IF !Empty( oService:aHistory ) .AND. edi_Alert( "Save current session?", "No", "Yes" ) == 2
      cTime := Time()
      cFile := "sess_" + Substr( Dtos(Date()),3 ) + "_" + Left(cTime,2) + ;
         Substr(cTime,4,2) + Substr(cTime,7,2) + ".txt"
         AAdd( oService:aHistory, oService:cPrompt )
         hb_MemoWrit( cFile, hb_JsonEncode( oService:aHistory, .T. ) )
         hb_ADel( oService:aHistory, Len(oService:aHistory), .T. )
   ENDIF

   RETURN Nil

STATIC FUNCTION hag_Tests()

   LOCAL cDir := "ai_tests", aDir, i, cText

   IF !hb_dirExists( LLM_Service():cProjPath + cDir )
      edi_Alert( cDir + " directory doesn't exist" )
      RETURN Nil
   ENDIF
   IF Empty( aDir := Directory( LLM_Service():cProjPath + cDir + hb_ps() + "*.test" ) )
      edi_Alert( cDir + " directory doesn't contain any test file" )
      RETURN Nil
   ENDIF
   aDir := ASort( aDir,,, {|z,y|z[1] < y[1]} )

   hag_SaveSession()
   FOR i := 1 TO Len( aDir )
      IF !Empty( cText := MemoRead( LLM_Service():cProjPath + cDir + hb_ps() + aDir[i,1] ) )
         hag_RunTest( cText )
      ENDIF
   NEXT

   RETURN Nil

STATIC FUNCTION hag_RunTest( cText )

   LOCAL n, aAns
   LOCAL nCycles := 20, nDelayInCycle := 1

   oService:lFinish := .F.
   oService:ClearContext()
   oService:cPrompt := cText

   n := 1
   DO WHILE n <= nCycles .AND. !oService:lFinish .AND. !Empty( oService:cPrompt )

      hag_Textout( '"------ ' + Iif( n<0, "Last", Ltrim(Str(oService:nCyclesCurr+1)) ) + ' ------"' )
      hag_Textout( "<hag> " + oService:ParsePrompt( oService:cPrompt ) + " </hag>" )
      edi_Wait( "Wait (" + Ltrim(Str(oService:nCyclesCurr+1)) + ")" )

      IF !oService:Send()
         edi_Alert( "Error sending prompt" )
         EXIT
      ENDIF

      aAns := Wait4Ans( .T. )

      IF Valtype( aAns ) == "C"
         RETURN Nil
      ELSEIF Empty( aAns )
         EXIT
      ELSEIF Len( aAns ) == 1
         hag_Textout( hb_ValToExp( aAns[1] ) )
         EXIT
      ENDIF

      cbFunc( aAns, Iif( n==nCycles, -1, n ), nDelayInCycle )
      n ++
   ENDDO

   edi_Wait()

   oService:lFinish := .F.

   RETURN Nil


STATIC FUNCTION SetSyntax( cLang )

   LOCAL hHili

   IF !hb_hHasKey( TEdit():aLangs, cLang )
      hHili := TEdit():aLangs[ cLang ] := hb_hash()
      hHili["colors"] := Array( 9 )   // Len(aHiliOpt)
      hHili["bra"] := .F.
      hHili["mcomm"] := "<hag> </hag>"
   ENDIF
   mnu_SyntaxOn( oClient, cLang )

   RETURN Nil

STATIC FUNCTION hag_RdIni( cIni )

   LOCAL hIni, aIni, aSect, nSect, cTmp

   hIni := edi_IniRead( cIni )

   IF !Empty( hIni )
      hb_hCaseMatch( hIni, .F. )
      aIni := hb_hKeys( hIni )
      IF hb_hHaskey( hIni, cTmp := "MAIN" ) .AND. !Empty( aSect := hIni[ cTmp ] )
         hb_hCaseMatch( aSect, .F. )
         LLM_Service():Init( aSect )
      ENDIF
      FOR nSect := 1 TO Len( aIni )
         IF Left(aIni[nSect],6) == "OPENAI" .AND. !Empty( aSect := hIni[ aIni[nSect] ] )
            hb_hCaseMatch( aSect, .F. )
            LLM_Llama():New( aSect )

         ELSEIF Left(aIni[nSect],8) == "GIGACHAT" .AND. !Empty( aSect := hIni[ aIni[nSect] ] )
            hb_hCaseMatch( aSect, .F. )
            LLM_Gigachat():New( aSect )

         ENDIF
      NEXT
   ENDIF
   RETURN Nil

STATIC FUNCTION WriteIni( cIni )

   LOCAL cEol := Chr(10)

   LOCAL s := "[MAIN]" + cEol + cEol + ;
      "[OPENAI]" + cEol + "id=llama" + cEol

   hb_MemoWrit( cIni, s )

   RETURN Nil

FUNCTION hag_GetHtml( cUrl )

   LOCAL cResult

   cedi_RunConsoleApp( "curl -s -L " + cUrl,, @cResult )

   RETURN cResult

FUNCTION hag_CleanHTML( cText )

   // 1. Удаляем блоки <head>...</head>, <script>...</script> и <style>...</style>
   //    (?is): i - игнорировать регистр, s - точка соответствует переводу строки.
   cText := hb_regexReplace( "(?is)<head.*?>.*?</head>", cText, "", .F. )
   cText := hb_regexReplace( "(?is)<script.*?>.*?</script>", cText, "", .F. )
   cText := hb_regexReplace( "(?is)<style.*?>.*?</style>", cText, "", .F. )

   // 2. Удаляем HTML-комментарии <!-- ? -->.
   cText := hb_regexReplace( "(?s)<!--.*?-->", cText, "", .F. )

   // 3. Удаляем <img...>
   cText := hb_regexReplace( "(?is)<img.*?>", cText, "", .F. )

   // 4. Удаляем все оставшиеся теги (включая <img>, <h1>-<h6>, <a> и т.д.).
   //cText := hb_regexReplace( "<[^>]+>", cText, "", .F. )

   // 5. Декодируем основные HTML-сущности.
   cText := StrTran( cText, "&nbsp;", " " )
   cText := StrTran( cText, "&amp;",  "&" )
   cText := StrTran( cText, "&lt;",   "<" )
   cText := StrTran( cText, "&gt;",   ">" )
   cText := StrTran( cText, "&quot;", '"' )
   cText := StrTran( cText, "&#39;",  "'" )
   cText := StrTran( cText, "&apos;", "'" )

   // 6. Нормализация пробелов: множественные пробелы, табы и переводы строк - в один пробел.
   cText := hb_regexReplace( "\s+", cText, " ", .F. )

   RETURN cText

#define MATCH_STRING  1
#define MATCH_START   2
#define MATCH_END     3

FUNCTION hb_regexReplace( cRegex, cString, cReplace, lCaseSensitive, lNewLine, nMaxMatches, nGetMatch )

   LOCAL aMatches, aMatch
   LOCAL cReturn
   LOCAL nOffSet := 0
   LOCAL cSearch, nStart, nLenSearch, nLenReplace

   aMatches := hb_regexAll( cRegEx, cString, lCaseSensitive, lNewLine, nMaxMatches, ;
      Iif( nGetMatch==Nil, 0, nGetMatch ), .F. )
   cReturn := cString

   IF ! Empty( aMatches )
      FOR EACH aMatch IN aMatches
         IF HB_ISARRAY( aMatch ) .AND. Len( aMatch ) >= 1 .AND. ;
            HB_ISARRAY( aMatch[ 1 ] )
            aMatch := aMatch[ 1 ]
            IF Len( aMatch ) == 3 // if regex matches I must have an array of 3 elements
               cSearch := aMatch[ MATCH_STRING ]
               nStart  := aMatch[ MATCH_START ]
               nLenSearch  := Len( cSearch )
               nLenReplace := Len( cReplace )
               cReturn := Stuff( cReturn, nStart - nOffSet, nLenSearch, cReplace )
               nOffSet += nLenSearch - nLenReplace
            ENDIF
         ENDIF
      NEXT
   ENDIF

   RETURN cReturn
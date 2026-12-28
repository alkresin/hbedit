/*
 * Set of classes to communicate with LLMs via API
 */

#include "hbclass.ch"

STATIC cMessageFromMan := "message_from_man.txt"

#ifdef _HBEDIT_PLUGIN
#define  _LETO
#xtranslate _RunConsoleApp([<n,...>])  => cedi_RunConsoleApp(<n>)
#xtranslate _StartConsoleApp([<n,...>])  => cedi_StartConsoleApp(<n>)
#xtranslate _ReadFromConsoleApp([<n,...>])  => cedi_ReadFromConsoleApp(<n>)
#xtranslate _EndConsoleApp([<n,...>])  => cedi_EndConsoleApp(<n>)
#xtranslate _Sleep([<n,...>])  => cedi_Sleep(<n>)
FUNCTION Aiagent_class
   RETURN Nil
#endif

CLASS LLM_Service

   CLASS VAR aList SHARED INIT {}
   CLASS VAR nLogLevel    SHARED INIT 1
   CLASS VAR cIniFile     SHARED INIT "aiagent.ini"
   CLASS VAR cProjPath    SHARED INIT ""
   CLASS VAR cBasePath    SHARED INIT ""
   CLASS VAR cWorkDir     SHARED INIT "work"
   CLASS VAR cLogDir      SHARED INIT "log"
   CLASS VAR cPromptsDir  SHARED INIT "prompts"
   CLASS VAR cToolsDir    SHARED INIT "tools"
   CLASS VAR cSkillsDir   SHARED INIT "skills"
   CLASS VAR aTools       SHARED INIT {}
   CLASS VAR aSysTools    SHARED INIT {}
   CLASS VAR aSkills      SHARED INIT {}
   CLASS VAR nCyclesMax   SHARED INIT 7
   CLASS VAR lFinish      SHARED INIT .F.
   CLASS VAR cAskMan      SHARED INIT ""
   CLASS VAR pFuncMsg     SHARED

   DATA id         INIT ""
   DATA cSystem    INIT ""
   DATA cPrompt    INIT ""
   DATA aHistory   INIT {}
   DATA nCyclesCurr INIT 0
   DATA nSecStart
   DATA hOpt

   DATA cUrl
   DATA cEndPoint INIT ""
   DATA key
   DATA cModelDef

   DATA cSertif

   METHOD New()
   METHOD Init( pOptions )
   METHOD SetQuery( cModel )
   METHOD ParsePrompt( cText )
   METHOD ParseResult( cResult, nSec )
   METHOD SetSystemPrompt( cText, lAddTools )
   METHOD LoadTools( arr )
   METHOD AddTools( arr )
   METHOD RunTool( cToolName, pParams )
   METHOD RunSysTool( cToolName, pParams )
   METHOD AddEvent( cType, pOpt, cValue )
   METHOD AddMsgFromMan()
   METHOD AddSkills()
   METHOD ClearContext()
   METHOD MainCycle( pFunc, nCycles, lClear )
   METHOD Log( cText )

ENDCLASS

METHOD New() CLASS LLM_Service

   ::hOpt := hb_hash()
   AAdd( ::aList, Self )

   RETURN Self

METHOD Init( pOptions )

   LOCAL cTmp, cPath, arr, i

   ::aList := {}
   ::aTools := {}
   ::aSysTools := {}

   IF Empty( ::cBasePath )
      ::cBasePath := hb_dirBase()
   ENDIF
   IF Empty( ::cProjPath )
      ::cProjPath := Iif( hb_Version(20), "/", hb_curDrive() + ":\" ) + CurDir() + hb_ps()
      IF !File( ::cProjPath + ::cIniName )
         ::cProjPath := ::cBasePath
      ENDIF
   ENDIF

   IF !Empty( pOptions )
      IF hb_hHaskey( pOptions, cTmp := "path_work" ) .AND. !Empty( cTmp := pOptions[ cTmp ] )
         ::cWorkDir := Lower( cTmp )
      ENDIF
      IF hb_hHaskey( pOptions, cTmp := "path_prompts" ) .AND. !Empty( cTmp := pOptions[ cTmp ] )
         ::cPromptsDir := Lower( cTmp )
      ENDIF
      IF hb_hHaskey( pOptions, cTmp := "path_tools" ) .AND. !Empty( cTmp := pOptions[ cTmp ] )
         ::cToolsDir := Lower( cTmp )
      ENDIF
      IF hb_hHaskey( pOptions, cTmp := "path_skills" ) .AND. !Empty( cTmp := pOptions[ cTmp ] )
         ::cSkillsDir := Lower( cTmp )
      ENDIF
      IF hb_hHaskey( pOptions, cTmp := "cycles_max" ) .AND. !Empty( cTmp := pOptions[ cTmp ] )
         ::nCyclesMax := Val( cTmp )
      ENDIF
   ENDIF

   IF hb_DirExists( cPath := ( ::cProjPath + ::cToolsDir ) ) .OR. ;
      hb_DirExists( cPath := ( ::cBasePath + ::cToolsDir ) )
      arr := hb_Directory( cPath + hb_ps() + "systool_*" )
      FOR i := 1 TO Len( arr )
         AAdd( ::aSysTools, { hb_fnameName(arr[i,1]), cPath + hb_ps() + arr[i,1] } )
      NEXT

   ENDIF

   RETURN Nil

METHOD SetQuery( cModel ) CLASS LLM_Service

   LOCAL pArr := hb_hash()

   IF !Empty( cModel )
      pArr["model"] := cModel
   ENDIF

   IF Empty( ::aHistory )
      ::nCyclesCurr := 0
      IF !Empty( ::cSystem )
         AAdd( ::aHistory, hb_hash( "role", "system", "content", ::ParsePrompt( ::cSystem ) ) )
      ENDIF
   ENDIF

   AAdd( ::aHistory, hb_hash( "role", "user", "content", ::ParsePrompt( ::cPrompt ) ) )
   ::cPrompt := ""
   pArr["messages"] := ::aHistory
   ::nCyclesCurr ++

   RETURN hb_jsonEncode( pArr )

METHOD ParsePrompt( cText ) CLASS LLM_Service

   LOCAL nPos := 1, nPos1, nPos2, nPos3, cTool, cParams, arr1, cResult

   DO WHILE ( nPos := hb_At( "<systool_", cText, nPos ) ) > 0
      IF ( nPos2 := hb_At( ">", cText, nPos + 9 ) ) == 0
         EXIT
      ENDIF
      cTool := Trim( Substr( cText, nPos+1, nPos2 - nPos - 1 ) )
      nPos1 := nPos2 + 1
      IF ( nPos2 := hb_At( "</systool_", cText, nPos1 ) ) == 0 .OR. ;
         ( nPos3 := hb_At( ">", cText, nPos2 + 9 ) ) == 0
         EXIT
      ENDIF
      cParams := AllTrim( Strtran( Strtran( Substr( cText,nPos1,nPos2-nPos1 ), ;
         Chr(10), " " ), Chr(13), " " ) )
      arr1 := Nil
      IF !Empty( cParams )
         hb_jsonDecode( cParams, @arr1 )
      ENDIF
      cResult := ::RunSysTool( cTool, arr1 )
      cText := Left( cText, nPos-1 ) + cResult + Substr( cText, nPos3+1 )
   ENDDO

   RETURN cText

METHOD ParseResult( cResult, nSec ) CLASS LLM_Service

   LOCAL pArr, arr, arr1, cContent, cReason, nPos, nPos2, cToolName, aTools := {}, i
   LOCAL pArr1, nPromptTokens, nComplTokens, cModel

   ::Log( cResult, "<--" )
   hb_jsonDecode( cResult, @pArr )
   IF Empty( pArr ) .OR. ;
      ( Empty( arr := hb_hGetDef( pArr, "choices", Nil ) ) .AND. ;
      ( Empty( pArr := hb_hGetDef( pArr, "result", Nil ) ) .OR. ;
      Empty( arr := hb_hGetDef( pArr, "choices", Nil ) ) ) )
      RETURN { cResult }
   ENDIF

   cContent := arr[1]["message"]["content"]
   cReason := hb_hGetDef( arr[1]["message"], "reasoning_content", "" )
   AAdd( ::aHistory, hb_hash( "role", "assistant", "content", cContent ) )

   nPos := 1
   DO WHILE ( nPos := hb_At( "<tool_call", cContent, nPos ) ) > 0
      nPos += 11
      DO WHILE Substr( cContent, nPos, 1 ) == " "; nPos ++; ENDDO
      IF Substr( cContent, nPos, 4 ) == "name"
         nPos += 4
         DO WHILE Substr( cContent, nPos, 1 ) $ [ ="']; nPos ++; ENDDO
         nPos2 := nPos + 1
         DO WHILE !(Substr( cContent, nPos2, 1 ) $ [ "']); nPos2 ++; ENDDO
         cToolName := SubStr( cContent, nPos, nPos2-nPos )
         nPos := hb_At( ">", cContent, nPos2 )
         nPos ++
         arr1 := Nil
         hb_jsonDecode( Substr( cContent, nPos ), @arr1 )
         AAdd( aTools, { cToolName, arr1 } )
      ENDIF
   ENDDO

   IF !Empty( pArr1 := hb_hGetDef( pArr, "usage", Nil ) )
      nComplTokens := pArr1["completion_tokens"]
      nPromptTokens := pArr1["prompt_tokens"]
      cModel := hb_fnameName( Strtran( hb_hGetDef( pArr, "model", "" ), '\', '/' ) )
      IF !File( ::cProjPath + "stat.dbf" )
         dbCreate( ::cProjPath + "stat.dbf", { {"URL","C",30,0}, {"MODEL","C",30,0}, {"DT","D",8,0}, {"TM","C",8,0}, {"TOK_TO","N",7,0}, {"TOK_FROM","N",7,0}, {"SECONDS","N",5,0} } )
      ENDIF
      USE (::cProjPath + "stat.dbf") NEW SHARED
      APPEND BLANK
      REPLACE URL WITH Left(::cUrl,30), MODEL WITH Left(cModel,30), DT WITH Date(), TM WITH Time(), ;
         TOK_TO WITH nPromptTokens, TOK_FROM WITH nComplTokens, SECONDS WITH nSec
      USE
   ENDIF

   FOR i := 1 TO Len( aTools )
      ::RunTool( aTools[i,1], aTools[i,2] )
   NEXT
   RETURN { cContent, cReason }

METHOD SetSystemPrompt( cText, lAddTools ) CLASS LLM_Service

   ::cSystem := Iif( Empty(cText), "", cText )
   IF ValType( lAddTools ) == "L" .AND. lAddTools
      ::cSystem += ::AddTools()
   ENDIF

   RETURN Nil

METHOD LoadTools( arr ) CLASS LLM_Service

   LOCAL cPath, i, cBuff, nPos1, nPos2, arrJson

   IF !hb_DirExists( cPath := ( ::cProjPath + ::cToolsDir ) ) .AND. ;
      !hb_DirExists( cPath := ( ::cBasePath + ::cToolsDir ) )
      RETURN Nil
   ENDIF

   IF Empty( arr )
      arr := hb_Directory( cPath + hb_ps() + "tool_*" )
      FOR i := 1 TO Len( arr )
         arr[i] := arr[i,1]
      NEXT
   ELSE
      FOR i := 1 TO Len( arr )
         arr[i] := "tool_" + arr[i] + ".prg"
      NEXT
   ENDIF
   FOR i := 1 TO Len( arr )
      IF !Empty( cBuff := MemoRead( cPath + hb_ps() + arr[i] ) ) .AND. ;
         ( nPos1 := At( "/*", cBuff ) ) > 0 .AND. ( nPos2 := hb_At( "*/", cBuff, nPos1 ) ) > 0
         cBuff := AllTrim( StrTran( StrTran( Substr( cBuff, nPos1+2, nPos2-nPos1-2 ), Chr(10), "" ), Chr(13), "" ) )
         hb_jsonDecode( cBuff, @arrJson )
         IF !Empty( arrJson ) .AND. hb_hHasKey( arrJson, "name" ) .AND. hb_hHasKey( arrJson, "description" )
            AAdd( ::aTools, { arrJson["name"], arrJson, cPath + hb_ps() + arr[i] } )
         ENDIF
      ENDIF
   NEXT

   RETURN Nil

METHOD AddTools( arr ) CLASS LLM_Service

   LOCAL s := "", aTool, cParams, oParam

   IF Empty( ::aTools )
      ::LoadTools( arr )
   ENDIF

   FOR EACH aTool IN ::aTools
      s += "- " + aTool[2]["name"] + ": " + aTool[2]["description"] + Chr(10)
      IF hb_hHasKey( aTool[2], "parameters" ) .AND. hb_hHasKey( aTool[2]["parameters"], "properties" )
         cParams := ""
         FOR EACH oParam IN aTool[2]["parameters"]["properties"]
            cParams += "    * " + oParam:__enumkey + " (" + oParam["type"] + "): " + oParam["description"] + Chr(10)
         NEXT
         IF !Empty( cParams )
            s += "  Parameters:" + Chr(10) + cParams
         ENDIF
      ENDIF
   NEXT

   IF !Empty( s )
      s := Chr(10) + "Available tools:" + Chr(10) + s
   ENDIF

   RETURN s

METHOD RunTool( cToolName, pParams ) CLASS LLM_Service

   LOCAL n := Ascan( ::aTools, {|a|a[1] == cToolName} ), acmd

   ::Log( "  runtool " + cToolName + " " + Ltrim(Str(n)) + " " + hb_ValtoExp( pParams ) )
   IF n == 0
      ::Log( "    " + str(len(::aTools)) )
      ::AddEvent( "tool_result", {"name"=>cToolName,"status"=>"error"}, ;
         "This tool does not exist" )
      RETURN Nil
   ENDIF
   IF Valtype( ::aTools[n,3] ) == "C"
      acmd := { Memoread( ::aTools[n,3] ), "harbour", "-n2", "-q2" }
      ::aTools[n,3] := { hb_compileFromBuf( hb_ArrayToParams( acmd ) ) }
   ENDIF

   hb_hrbRun( ::aTools[n,3,1], Self, pParams )

   RETURN Nil

METHOD RunSysTool( cToolName, pParams ) CLASS LLM_Service

   LOCAL n := Ascan( ::aSysTools, {|a|a[1] == cToolName} ), acmd

   IF n == 0
      RETURN Nil
   ENDIF

   IF Valtype( ::aSysTools[n,2] ) == "C"
      acmd := { Memoread( ::aSysTools[n,2] ), "harbour", "-n2", "-q2" }
      ::aSysTools[n,2] := { hb_compileFromBuf( hb_ArrayToParams( acmd ) ) }
   ENDIF

   RETURN hb_hrbRun( ::aSysTools[n,2,1], Self, pParams )

METHOD AddEvent( cType, pOpt, cValue ) CLASS LLM_Service

   LOCAL x, s := '<event type="' + cType + '"'

   IF !Empty( pOpt )
      FOR EACH x IN pOpt
         s += ' ' + x:__enumkey + '="' + x:__enumvalue + '"'
      NEXT
   ENDIF
   s += '>' + Chr(10)

   s += '  <time>' + hb_dtoc( Date(), "yyyy-mm-dd" ) + " " + Left( Time(),5 ) + '</time>' + Chr(10)
   IF !Empty( cValue )
      s += cValue + Chr(10)
   ENDIF
   s += '</event>'

   ::cPrompt += ( Iif( Empty( ::cPrompt ), "", Chr(10) ) ) + s
   RETURN Nil

METHOD AddMsgFromMan() CLASS LLM_Service

   LOCAL cFile

   IF File( cFile := ( ::cProjPath + ::cPromptsDir + hb_ps() + cMessageFromMan ) )
      ::AddEvent( "message_from_man",, Memoread( cFile ) )
      FErase( cFile )
   ENDIF

   RETURN Nil

METHOD AddSkills() CLASS LLM_Service

   LOCAL cPath, s := ""

   IF !hb_DirExists( cPath := ( ::cProjPath + ::cSkillsDir ) ) .AND. ;
      !hb_DirExists( cPath := ( ::cBasePath + ::cSkillsDir ) )
      RETURN Nil
   ENDIF

   RETURN s

METHOD ClearContext() CLASS LLM_Service

   ::aHistory := {}
   ::aTools := {}
   ::nCyclesCurr := 0

   RETURN Nil

METHOD MainCycle( pFunc, nCycles, lClear ) CLASS LLM_Service

   LOCAL n := 1, aAns, cUserPrompt := "", pArr

   ::lFinish := .F.
   IF lClear == Nil .OR. lClear
      ::ClearContext()
   ENDIF
   IF Empty( nCycles ); nCycles := ::nCyclesMax; ENDIF

   DO WHILE n <= nCycles .AND. !::lFinish
      ::AddMsgFromMan()
      aAns := ::Send()
      IF Empty( aAns )
         EXIT
      ENDIF
      IF !Empty( pFunc )
         pArr := ::aHistory[ Len(::aHistory)-1 ]
         IF hb_hGetDef( pArr, "role", "" ) == "user"
            cUserPrompt := hb_hGetDef( pArr, "content", "" )
         ENDIF
         pFunc:exec( cUserPrompt, aAns, Iif( n==nCycles, -1, n ) )
      ENDIF
      IF !Empty( ::pFuncMsg ) .AND. !Empty( ::cAskMan )
         ::pFuncMsg:exec( Self )
         ::cAskMan := ""
         EXIT
      ENDIF
      n ++
   ENDDO

   ::lFinish := .F.

   RETURN Nil

METHOD Log( cText, cTitle ) CLASS LLM_Service

   LOCAL nHand, cPath, fname

   IF ::nLogLevel == 0
      RETURN Nil
   ENDIF

   IF !hb_DirExists( cPath := ( ::cProjPath + ::cLogDir ) ) .AND. ;
      !hb_DirExists( cPath := ( ::cBasePath + ::cLogDir ) )
      hb_DirCreate( cPath )
   ENDIF
   fname := cPath + hb_ps() + "aiagent.log"

   IF !File( fname )
      nHand := FCreate( fname )
   ELSE
      nHand := FOpen( fname, 1 )
   ENDIF
   FSeek( nHand, 0, 2 )
   IF !Empty( cTitle )
      FWrite( nHand, hb_Dtoc(Date(),"yyyy-mm-dd") + " " + Time() + " " + ::id + " " + cTitle + Chr( 10 ) )
   ENDIF
   FWrite( nHand, cText + Chr( 10 ) )
   FClose( nHand )

   RETURN Nil

/*
 */
CLASS LLM_OpenAI INHERIT LLM_Service

   DATA   cFileAns
   DATA   pApp

   METHOD New( pOptions )
   METHOD Send( cModel )
   METHOD GetAnswer()
   METHOD Break()

ENDCLASS

METHOD New( pOptions ) CLASS LLM_OpenAI

   LOCAL cTmp

   ::Super:New()

   ::cEndPoint := "v1/chat/completions"
   IF hb_hHaskey( pOptions, cTmp := "id" ) .AND. !Empty( cTmp := pOptions[ cTmp ] )
      ::id := cTmp
   ENDIF
   IF hb_hHaskey( pOptions, cTmp := "key" ) .AND. !Empty( cTmp := pOptions[ cTmp ] )
      ::key := cTmp
   ENDIF
   IF hb_hHaskey( pOptions, cTmp := "url" ) .AND. !Empty( cTmp := pOptions[ cTmp ] )
      ::cUrl := cTmp
   ENDIF
   IF hb_hHaskey( pOptions, cTmp := "endpoint" ) .AND. !Empty( cTmp := pOptions[ cTmp ] )
      ::cEndPoint := cTmp
   ENDIF
   IF hb_hHaskey( pOptions, cTmp := "model_def" )
      ::cModelDef := pOptions[ cTmp ]
   ENDIF
   IF hb_hHaskey( pOptions, cTmp := "sertificat" ) .AND. !Empty( cTmp := pOptions[ cTmp ] )
      ::cSertif := cTmp
   ENDIF

   RETURN Self

METHOD Send( cModel ) CLASS LLM_OpenAI

   LOCAL cContent, cCmd, cResult, xRes

   cContent := ::SetQuery( Iif( Empty(cModel), ::cModelDef, cModel ) )
   hb_Memowrit( "body.json", cContent )
   ::cFileAns := hb_DirTemp() + "hag_" + Substr(DtoS(Date()),3) + "_" + Ltrim(Str(Seconds()))

   cCmd := "curl -s " + ::cUrl + ::cEndPoint + ;
      Iif( Empty(::cSertif), '', ' --cacert ' + hb_DirBase() + ::cSertif ) + ;
      Iif( Empty(::key), '', ' -H "Authorization: Bearer ' + ::key + '"') + ;
      ' -H "Content-Type: application/json" -H "Accept: application/json" -d @body.json -o ' + ::cFileAns
   ::Log( cCmd, Replicate( "-",10 ) + " Cycle " + Ltrim(Str(::nCyclesCurr)) + "> " + Replicate( "-",10 ) )
   ::Log( "body.json: " + cContent )
   //_RunConsoleApp( cCmd,, @cResult )
   ::pApp := _StartConsoleApp( cCmd, 2 )
   IF ( xRes :=  cedi_ReturnErrCode( ::pApp ) ) > 0
      ::Log( "Error starting app " + str(xRes) )
      cedi_EndConsoleApp( ::pApp )
      ::pApp := Nil
      RETURN .F.
   ENDIF
   ::nSecStart := Seconds()

   RETURN .T.

METHOD GetAnswer() CLASS LLM_OpenAI

   LOCAL cResult, nSec

   IF Empty( ::pApp )
      RETURN {}
   ENDIF
   IF _ReadFromConsoleApp( ::pApp ) == Nil
      _EndConsoleApp( ::pApp )
      ::pApp := Nil
      cResult := Memoread( ::cFileAns )
      FErase( "body.json" )
      FErase( ::cFileAns )
      nSec := Seconds()
      nSec := Iif( nSec > ::nSecStart, nSec - ::nSecStart, 86400 - ::nSecStart + nSec )
      RETURN ::ParseResult( cResult, nSec )
   ENDIF

   RETURN Nil

METHOD Break() CLASS LLM_OpenAI

   IF !Empty( ::pApp )
      _EndConsoleApp( ::pApp )
      ::pApp := Nil
   ENDIF
   RETURN Nil

/*
 */
CLASS LLM_Llama INHERIT LLM_OpenAI

   DATA leto_addr
#ifdef _LETO
   DATA leto_user, leto_pass
   DATA leto_path
   DATA cAns

   METHOD Send( cModel )
   METHOD GetAnswer()
   METHOD Break()
#endif

   METHOD New( pOptions )

ENDCLASS

METHOD New( pOptions ) CLASS LLM_Llama

   LOCAL cTmp

   ::id := "llama"
   ::cUrl := "http://127.0.0.1:8080/"
   ::cModelDef := "local"
   ::Super:New( pOptions )

   IF hb_hHaskey( pOptions, cTmp := "leto_address" ) .AND. !Empty( cTmp := pOptions[ cTmp ] )
      ::leto_addr := cTmp
   ENDIF
#ifdef _LETO
   IF hb_hHaskey( pOptions, cTmp := "leto_user" ) .AND. !Empty( cTmp := pOptions[ cTmp ] )
      ::leto_user := cTmp
   ENDIF
   IF hb_hHaskey( pOptions, cTmp := "leto_pass" ) .AND. !Empty( cTmp := pOptions[ cTmp ] )
      ::leto_pass := cTmp
   ENDIF
   IF hb_hHaskey( pOptions, cTmp := "leto_path" ) .AND. !Empty( cTmp := pOptions[ cTmp ] )
      IF !( Right( cTmp,1 ) $ "/\" )
         cTmp += '/'
      ENDIF
      ::leto_path := cTmp
   ENDIF
#endif

   RETURN Self

#ifdef _LETO
METHOD Send( cModel ) CLASS LLM_Llama

   LOCAL pArr, cCmd, cContent, cReason, arr, lRes, cFile

   ::cAns := ""
   IF Empty( ::leto_addr )
      RETURN ::Super:Send( cModel )

   ELSEIF leto_Connect( ::leto_addr, ::leto_user, ::leto_pass ) > 0
      cContent := ::SetQuery( ::cModelDef )
      cFile := ::leto_addr + ::leto_path + "body.json"
      lRes := leto_MemoWrite( cFile, cContent )
      IF !lRes
         ::Log( "Can't write to " + cFile, "Error" )
         RETURN .F.
      ENDIF
      ::cFileAns := "hag_" + Substr(DtoS(Date()),3) + "_" + Ltrim(Str(Seconds()))
      cCmd := "curl -s " + ::cUrl + ::cEndPoint + ;
         ' -H "Content-Type: application/json" -d @%base/' + ::leto_path + 'body.json' + ;
         ' -o %base/' + ::leto_path + ::cFileAns
      ::Log( cCmd, Replicate( "-",10 ) + " Cycle " + Ltrim(Str(::nCyclesCurr)) + "> " + Replicate( "-",10 ) )
      ::Log( "body.json: " + cContent )
      cContent := leto_RunASync( cCmd )
      leto_FErase( cFile )
      leto_Disconnect()

      ::cAns := cContent
      ::nSecStart := Seconds()
      RETURN .T.
   ENDIF

   ::Log( "Can't connect to " + ::leto_addr, "Error" )
   RETURN .F.

METHOD GetAnswer() CLASS LLM_Llama

   LOCAL cAns, nSec

   IF Empty( ::leto_addr )
      RETURN ::Super:GetAnswer()
   ENDIF

   _Sleep( 500 )
   IF leto_Connect( ::leto_addr, ::leto_user, ::leto_pass ) > 0
      IF leto_FileSize( ::leto_path + ::cFileAns ) > 0
         cAns := leto_MemoRead( ::leto_path + ::cFileAns )
         leto_FErase( ::leto_path + ::cFileAns )
         leto_Disconnect()
         nSec := Seconds()
         nSec := Iif( nSec > ::nSecStart, nSec - ::nSecStart, 86400 - ::nSecStart + nSec )
         RETURN ::ParseResult( cAns, nSec )
      ENDIF
      leto_Disconnect()
      RETURN Nil
   ENDIF
   RETURN {}

METHOD Break() CLASS LLM_Llama
   RETURN Nil
#endif

/*
 */
CLASS LLM_Gigachat INHERIT LLM_OpenAI

   DATA cUrlGetToken   INIT "https://ngw.devices.sberbank.ru:9443/api/v2/oauth"
   DATA authkey

   METHOD New( pOptions )
   METHOD Send( cModel )

ENDCLASS

METHOD New( pOptions ) CLASS LLM_Gigachat

   LOCAL cTmp

   ::id := "gigachat"
   ::cModelDef := "Gigachat-2"
   ::cUrl := "https://api.giga.chat/"
   ::Super:New( pOptions )

   IF hb_hHaskey( pOptions, cTmp := "authkey" ) .AND. !Empty( cTmp := pOptions[ cTmp ] )
      ::authkey := cTmp
   ENDIF
   IF hb_hHaskey( pOptions, cTmp := "url_gettoken" ) .AND. !Empty( cTmp := pOptions[ cTmp ] )
      ::cUrlGetToken := cTmp
   ENDIF

   RETURN Self

METHOD Send( cModel ) CLASS LLM_Gigachat

   LOCAL cCmd, cResult, pArr

   IF Empty( ::key )
      cCmd := "curl -s -X POST " + ::cUrlGetToken + ;
         Iif( Empty(::cSertif), '', ' --cacert ' + hb_DirBase() + ::cSertif ) + ;
         ' -H "Content-Type: application/x-www-form-urlencoded" -H "Accept: application/json" -H "RqUID: 6f0b1291-c7f3-43c6-bb2e-9f3efb2dc98e" -H "Authorization: Basic ' + ;
         ::authkey + '" -d "scope=GIGACHAT_API_PERS"'
      ::Log( cCmd, Replicate( "-",10 ) + " Cycle " + Ltrim(Str(::nCyclesCurr)) + "> " + Replicate( "-",10 ) )
      _RunConsoleApp( cCmd,, @cResult )
      ::Log( cResult, "<--" )
      hb_jsonDecode( cResult, @pArr )
      IF Valtype( pArr ) == "H" .AND. hb_hHasKey( pArr, "access_token" )
         ::key := pArr["access_token"]
      ELSE
         ::Log( "Can't get token", "Error" )
         RETURN .F.
      ENDIF
   ENDIF

   RETURN ::Super:Send( cModel )
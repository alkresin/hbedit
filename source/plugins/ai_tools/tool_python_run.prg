/*
{
  "name": "python_run",
  "description": "Run python script. Returns the result messages. Use it for Python only. Do not use it for C, go, etc.",
  "parameters":
  {
    "properties":
    {
      "cmd": { "type": "string", "description": "A command line to run python script" }
    }
  }
}
*/

FUNCTION tool_python_run( oService, pArr )

   LOCAL cCmd, cParam, cRes, cCurrDir, cCompiler, s

   IF Valtype( pArr ) == "H" .AND. hb_hHasKey( pArr, "cmd" )
      IF Empty( cCompiler := edi_CheckPython() )
         oService:AddEvent( "tool_result", {"name"=>"python_run","status"=>"error"}, ;
            "Python isn't found in this system" )
         RETURN .T.
      ENDIF

      cParam := cCmd := pArr["cmd"]
      s := Lower( hb_TokenGet( cCmd, 1, " " ) )
      IF s == "python" .OR. s == "python3"
         cCmd := cCompiler + Substr( cCmd, Len(s)+1 )
      ELSE
         oService:AddEvent( "tool_result", {"name"=>"python_run","status"=>"error"}, ;
            "Python call absent in your cmd parameter" )
         RETURN .T.
      ENDIF
      IF hb_Version( 20 ) .AND. !( "2>&1" $ cCmd )
         cCmd += " 2>&1"
      ENDIF

      cCurrDir := hb_ps() + Curdir()
      DirChange( oService:cProjPath + oService:cWorkDir )
      cedi_RunConsoleApp( cCmd ,, @cRes )
      DirChange( cCurrDir )

      oService:AddEvent( "tool_result", {"name"=>"python_run","cmd"=>cParam}, cRes )
   ELSE
      oService:AddEvent( "tool_result", {"name"=>"python_run","status"=>"error"}, ;
         "Cmd parameter is not passed" )
   ENDIF

   RETURN .T.
/*
{
  "name": "web_search",
  "description": "Search in Internet via DuckDuckGo",
  "parameters":
  {
    "properties":
    {
      "str": { "type": "string", "description": "String to search" }
    }
  }
}
*/

FUNCTION tool_web_search( oService, pArr )

   LOCAL cPython := edi_CheckPython( .F. )
   LOCAL cDdgr := edi_Findpath( "plugins"+hb_ps()+"python"+hb_ps()+"ddgr.py" )
   LOCAL cItems := "10", cTime := ""
   LOCAL cStr, cRes

   IF Empty( cPython ) .OR. Empty( cDdgr )
      oService:AddEvent( "tool_result", {"name"=>"web_search","status"=>"error"}, "Can't make search" )
      RETURN ""
   ENDIF

   IF Valtype( pArr ) == "H" .AND. !Empty( cStr := hb_hGetDef( pArr, "str", "" ) )

      cRes := CRun( cPython + " " + cDdgr + " -n " + Iif( Empty(cItems), "10", cItems ) + ;
      Iif( Empty(cTime) .OR. !(cTime $ "dwmy"), "", " -t " + cTime ) + ;
      " --noua --np --json -x " + cStr )

      oService:AddEvent( "tool_result", {"name"=>"web_search","url"=>cStr}, cRes )
   ELSE
      oService:AddEvent( "tool_result", {"name"=>"web_search","status"=>"error"}, "search string is not set" )
   ENDIF

   RETURN ""
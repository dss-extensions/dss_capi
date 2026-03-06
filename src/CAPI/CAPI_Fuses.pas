unit CAPI_Fuses;

interface

uses
    CAPI_Utils,
    CAPI_Types;

procedure Fuses_Get_AllNames(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
function Fuses_Get_Count(): Integer; CDECL;
function Fuses_Get_First(): Integer; CDECL;
function Fuses_Get_Name(): PAnsiChar; CDECL;
function Fuses_Get_Next(): Integer; CDECL;
procedure Fuses_Set_Name(const Value: PAnsiChar); CDECL;
function Fuses_Get_MonitoredObj(): PAnsiChar; CDECL;
function Fuses_Get_MonitoredTerm(): Integer; CDECL;
function Fuses_Get_SwitchedObj(): PAnsiChar; CDECL;
procedure Fuses_Set_MonitoredObj(const Value: PAnsiChar); CDECL;
procedure Fuses_Set_MonitoredTerm(Value: Integer); CDECL;
procedure Fuses_Set_SwitchedObj(const Value: PAnsiChar); CDECL;
function Fuses_Get_SwitchedTerm(): Integer; CDECL;
procedure Fuses_Set_SwitchedTerm(Value: Integer); CDECL;
function Fuses_Get_TCCcurve(): PAnsiChar; CDECL;
procedure Fuses_Set_TCCcurve(const Value: PAnsiChar); CDECL;
function Fuses_Get_RatedCurrent(): Double; CDECL;
procedure Fuses_Set_RatedCurrent(Value: Double); CDECL;
function Fuses_Get_Delay(): Double; CDECL;
procedure Fuses_Open(); CDECL;
procedure Fuses_Close(); CDECL;
procedure Fuses_Set_Delay(Value: Double); CDECL;
function Fuses_IsBlown(): TAPIBoolean; CDECL;
function Fuses_Get_idx(): Integer; CDECL;
procedure Fuses_Set_idx(Value: Integer); CDECL;
function Fuses_Get_NumPhases(): Integer; CDECL;
procedure Fuses_Reset(); CDECL;
procedure Fuses_Get_NormalState(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
procedure Fuses_Set_NormalState(ValuePtr: PPAnsiChar; ValueCount: TAPISize); CDECL;
procedure Fuses_Get_State(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
procedure Fuses_Set_State(ValuePtr: PPAnsiChar; ValueCount: TAPISize); CDECL;
function Fuses_Get_Pointer(): Pointer; CDECL;

// AltDSS Future Features
function Fuses_Get_CurveMultiplier(): Double; CDECL;
procedure Fuses_Set_CurveMultiplier(Value: Double); CDECL;
function Fuses_Get_InterruptingRating(): Double; CDECL;
procedure Fuses_Set_InterruptingRating(Value: Double); CDECL;

implementation

uses
    CAPI_Constants,
    ControlElem,
    Executive,
    Sysutils,
    Fuse,
    DSSPointerlist,
    DSSGlobals,
    DSSClass,
    DSSHelper,
    DSSObjectHelper,
    Math;

type
    TObj = TFuseObj;

//------------------------------------------------------------------------------
function _activeObj(DSS: TDSSContext; out obj: TObj): Boolean; inline;
begin
    Result := False;
    obj := NIL;
    if InvalidCircuit(DSS) then
        Exit;
    
    obj := DSS.ActiveCircuit.Fuses.Active;
    if obj = NIL then
    begin
        if DSS_CAPI_EXT_ERRORS then
        begin
            DoSimpleMsg(DSS, 'No active %s object found! Activate one and retry.', ['Fuse'], 8989);
        end;
        Exit;
    end;
    
    Result := True;
end;
//------------------------------------------------------------------------------
procedure Set_Parameter(DSS: TDSSContext; const idx: Integer; const val: String); overload;
var
    elem: TObj;
begin
    if not _activeObj(DSS, elem) then
        Exit;
    DSS.SetSolutionAbort(FALSE);  // Reset for commands entered from outside
    elem.ParsePropertyValue(idx, val, []);
end;
//------------------------------------------------------------------------------
procedure Set_Parameter(DSS: TDSSContext; const idx: Integer; const val: Double); overload;
var
    elem: TObj;
begin
    if not _activeObj(DSS, elem) then
        Exit;
    DSS.SetSolutionAbort(FALSE);  // Reset for commands entered from outside
    elem.SetDouble(idx, val, []);
end;
//------------------------------------------------------------------------------
procedure Set_Parameter(DSS: TDSSContext; const idx: Integer; const val: Integer); overload;
var
    elem: TObj;
begin
    if not _activeObj(DSS, elem) then
        Exit;
    DSS.SetSolutionAbort(FALSE);  // Reset for commands entered from outside
    elem.SetInteger(idx, val, []);
end;
//------------------------------------------------------------------------------
procedure Fuses_Get_AllNames(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
    begin
        DefaultResult(ResultPtr, ResultCount);
        Exit;
    end;
    Generic_Get_AllNames(ResultPtr, ResultCount, DSSPrime.ActiveCircuit.Fuses, False);
end;
//------------------------------------------------------------------------------
function Fuses_Get_Count(): Integer; CDECL;
begin
    Result := 0;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := DSSPrime.ActiveCircuit.Fuses.Count;
end;
//------------------------------------------------------------------------------
function Fuses_Get_First(): Integer; CDECL;
begin
    Result := 0;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := Generic_CktElement_Get_First(DSSPrime, DSSPrime.ActiveCircuit.Fuses);
end;
//------------------------------------------------------------------------------
function Fuses_Get_Next(): Integer; CDECL;
begin
    Result := 0;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := Generic_CktElement_Get_Next(DSSPrime, DSSPrime.ActiveCircuit.Fuses);
end;
//------------------------------------------------------------------------------
function Fuses_Get_Name(): PAnsiChar; CDECL;
var
    elem: TObj;
begin
    Result := NIL;
    if not _activeObj(DSSPrime, elem) then
        Exit;

    Result := DSS_GetAsPAnsiChar(DSSPrime, elem.Name());
end;
//------------------------------------------------------------------------------
procedure Fuses_Set_Name(const Value: PAnsiChar); CDECL;
// Set element active by name
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
    if DSSPrime.FuseClass.SetActive(Value) then
    begin
        DSSPrime.ActiveCircuit.SetActiveCktElement(DSSPrime.FuseClass.ElementList.Active);
        DSSPrime.ActiveCircuit.Fuses.Get(DSSPrime.FuseClass.ActiveIndex());
    end
    else
    begin
        DoSimpleMsg(DSSPrime, 'Fuse "%s" not found in Active Circuit.', [Value], 77003);
    end;
end;
//------------------------------------------------------------------------------
function Fuses_Get_MonitoredObj(): PAnsiChar; CDECL;
var
    elem: TObj;
begin
    Result := NIL;
    if not _activeObj(DSSPrime, elem) then
        Exit;

    if elem.MonitoredElement <> NIL then
        Result := DSS_GetAsPAnsiChar(DSSPrime, DSSLowerCase(elem.MonitoredElement.FullName()));
end;
//------------------------------------------------------------------------------
function Fuses_Get_MonitoredTerm(): Integer; CDECL;
var
    elem: TObj;
begin
    Result := 0;
    if not _activeObj(DSSPrime, elem) then
        Exit;

    Result := elem.MonitoredElementTerminal;
end;
//------------------------------------------------------------------------------
function Fuses_Get_SwitchedObj(): PAnsiChar; CDECL;
var
    elem: TObj;
begin
    Result := NIL;
    if not _activeObj(DSSPrime, elem) then
        Exit;

    if elem.controlledElement <> NIL then
        Result := DSS_GetAsPAnsiChar(DSSPrime, DSSLowerCase(elem.controlledElement.FullName()));
end;
//------------------------------------------------------------------------------
procedure Fuses_Set_MonitoredObj(const Value: PAnsiChar); CDECL;
var
    elem: TObj;
begin
    if not _activeObj(DSSPrime, elem) then
        Exit;

    Set_Parameter(DSSPrime, ord(TFuseProp.monitoredObj), Value);
end;
//------------------------------------------------------------------------------
procedure Fuses_Set_MonitoredTerm(Value: Integer); CDECL;
var
    elem: TObj;
begin
    if not _activeObj(DSSPrime, elem) then
        Exit;

    Set_Parameter(DSSPrime, ord(TFuseProp.monitoredterm), Value);
end;
//------------------------------------------------------------------------------
procedure Fuses_Set_SwitchedObj(const Value: PAnsiChar); CDECL;
var
    elem: TObj;
begin
    if not _activeObj(DSSPrime, elem) then
        Exit;

    Set_Parameter(DSSPrime, ord(TFuseProp.SwitchedObj), Value);
end;
//------------------------------------------------------------------------------
function Fuses_Get_SwitchedTerm(): Integer; CDECL;
var
    elem: TObj;
begin
    Result := 0;
    if not _activeObj(DSSPrime, elem) then
        Exit;

    Result := elem.ElementTerminal;
end;
//------------------------------------------------------------------------------
procedure Fuses_Set_SwitchedTerm(Value: Integer); CDECL;
var
    elem: TObj;
begin
    if not _activeObj(DSSPrime, elem) then
        Exit;

    Set_Parameter(DSSPrime, ord(TFuseProp.SwitchedTerm), Value);
end;
//------------------------------------------------------------------------------
function Fuses_Get_TCCcurve(): PAnsiChar; CDECL;
var
    elem: TObj;
begin
    if not _activeObj(DSSPrime, elem) then
    begin
        Result := DSS_GetAsPAnsiChar(DSSPrime, 'No Fuse Active!');
        Exit;
    end;

    If elem.FuseCurve <> NIL then
        Result := DSS_GetAsPAnsiChar(DSSPrime, elem.FuseCurve.Name())
    else
        Result := 'none';
end;
//------------------------------------------------------------------------------
procedure Fuses_Set_TCCcurve(const Value: PAnsiChar); CDECL;
var
    elem: TObj;
begin
    if not _activeObj(DSSPrime, elem) then
        Exit;

    Set_Parameter(DSSPrime, ord(TFuseProp.FuseCurve), Value);
end;
//------------------------------------------------------------------------------
function Fuses_Get_RatedCurrent(): Double; CDECL;
var
    elem: TObj;
begin
    Result := -1.0;
    if not _activeObj(DSSPrime, elem) then
        Exit;

    Result := elem.RatedCurrent
end;
//------------------------------------------------------------------------------
procedure Fuses_Set_RatedCurrent(Value: Double); CDECL;
var
    elem: TObj;
begin
    if not _activeObj(DSSPrime, elem) then
        Exit;

    Set_Parameter(DSSPrime, ord(TFuseProp.RatedCurrent), Value);
end;
//------------------------------------------------------------------------------
function Fuses_Get_Delay(): Double; CDECL;
var
    elem: TObj;
begin
    Result := -1.0;
    if not _activeObj(DSSPrime, elem) then
        Exit;

    Result := elem.DelayTime;
end;
//------------------------------------------------------------------------------
procedure Fuses_Open(); CDECL;
var
    elem: TObj;
begin
    if not _activeObj(DSSPrime, elem) then
        Exit;

    elem.controlledElement.SetConductorClosed(0, FALSE); // Open all phases
    elem.SyncState(true);
end;
//------------------------------------------------------------------------------
procedure Fuses_Close(); CDECL;
var
    elem: TObj;
    i: Integer;
begin
    if (not _activeObj(DSSPrime, elem)) then
        Exit;

    if (elem.controlledElement = NIL) then
        Exit;

    for i := 1 to elem.controlledElement.NPhases do 
        elem.PresentStates[i] := CTRL_CLOSE; // Close all phases
    elem.PropertySideEffects(ord(TFuseProp.State), 0, []);
end;
//------------------------------------------------------------------------------
procedure Fuses_Reset(); CDECL;
var
    elem: TObj;
begin
    if not _activeObj(DSSPrime, elem) then
        Exit;

    elem.Reset();
end;
//------------------------------------------------------------------------------
procedure Fuses_Set_Delay(Value: Double); CDECL;
var
    elem: TObj;
begin
    if not _activeObj(DSSPrime, elem) then
        Exit;

    Set_Parameter(DSSPrime, ord(TFuseProp.Delay), Value);
end;
//------------------------------------------------------------------------------
function Fuses_IsBlown(): TAPIBoolean; CDECL;
// Return TRUE if any phase blown
var
    elem: TObj;
    i: Integer;
begin
    Result := FALSE;
    if not _activeObj(DSSPrime, elem) then
        Exit;

    for i := 1 to elem.NPhases() do
        if not elem.controlledElement.ConductorClosed(i) then
            Result := TRUE;
end;
//------------------------------------------------------------------------------
function Fuses_Get_idx(): Integer; CDECL;
begin
    Result := 0;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := DSSPrime.ActiveCircuit.Fuses.ActiveIndex
end;
//------------------------------------------------------------------------------
procedure Fuses_Set_idx(Value: Integer); CDECL;
var
    elem: TObj;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
    elem := DSSPrime.ActiveCircuit.Fuses.Get(Value);
    if elem = NIL then
    begin
        DoSimpleMsg(DSSPrime, 'Invalid %s index: "%d".', ['Fuse', Value], 656565);
        Exit;
    end;
    DSSPrime.ActiveCircuit.SetActiveCktElement(elem);
end;
//------------------------------------------------------------------------------
function Fuses_Get_NumPhases(): Integer; CDECL;
var
    elem: TObj;
begin
    Result := 0;
    if not _activeObj(DSSPrime, elem) then
        Exit;

    Result := elem.NPhases();
end;
//------------------------------------------------------------------------------
procedure Fuses_Get_NormalState(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
var
    Result: PPAnsiCharArray0;
    elem: TObj;
    i: Integer;
begin
    if (not _activeObj(DSSPrime, elem)) then
    begin
        DefaultResult(ResultPtr, ResultCount, ''); // DDLL returns None, COM returns empty.
        Exit;
    end;
    if (elem.controlledElement = NIL) then
    begin
        DefaultResult(ResultPtr, ResultCount, '');
        Exit;
    end;

    Result := DSS_RecreateArray_PPAnsiChar(ResultPtr, ResultCount, elem.controlledElement.NPhases);
    for i := 1 to elem.controlledElement.NPhases do
        if elem.NormalStates[i] = CTRL_CLOSE then 
            Result[i - 1] := DSS_CopyStringAsPChar('closed') 
        else 
            Result[i - 1] := DSS_CopyStringAsPChar('open');
end;
//------------------------------------------------------------------------------
procedure Fuses_Get_State(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
var
    Result: PPAnsiCharArray0;
    elem: TObj;
    i: Integer;
begin
    if (not _activeObj(DSSPrime, elem)) then
    begin
        DefaultResult(ResultPtr, ResultCount, '');
        Exit;
    end;
    if (elem.controlledElement = NIL) then
    begin
        DefaultResult(ResultPtr, ResultCount, '');
        Exit;
    end;

    Result := DSS_RecreateArray_PPAnsiChar(ResultPtr, ResultCount, elem.controlledElement.NPhases);
    elem.SyncState(true);
    for i := 1 to Min(elem.FNConds, elem.controlledElement.NPhases) do
        if elem.PresentStates[i] = CTRL_CLOSE then 
            Result[i - 1] := DSS_CopyStringAsPChar('closed')
        else 
            Result[i - 1] := DSS_CopyStringAsPChar('open');
end;
//------------------------------------------------------------------------------
procedure Fuses_Set_State(ValuePtr: PPAnsiChar; ValueCount: TAPISize); CDECL;
var
    Value: PPAnsiCharArray0;
    i: Integer;
    Count: Integer;
    elem: TObj;
begin
    if (not _activeObj(DSSPrime, elem)) then
        Exit;

    if (elem.controlledElement = NIL) then
        Exit;

    Value := PPAnsiCharArray0(ValuePtr);

    Count := ValueCount;
    if (Count <> elem.controlledElement.NPhases) AND (DSS_CAPI_EXT_ERRORS) then
    begin
        DoSimpleMsg(DSSPrime, 
            'The number of states provided (%d) does not match the number of phases (%d).', 
                [ValueCount, Integer(elem.controlledElement.NPhases)],
            97896
        );
        Exit;
    end;
        
    if Count > elem.controlledElement.NPhases then
        Count := elem.controlledElement.NPhases;

    for i := 1 to Count Do 
    begin
        if Length(Value[i - 1]) > 0 then
            case AnsiLowerCase(Value[i - 1])[1] of
                'o': elem.PresentStates[i] := CTRL_OPEN;
                'c': elem.PresentStates[i] := CTRL_CLOSE;
            end;
    end;
    elem.PropertySideEffects(ord(TFuseProp.State), 0, []);
end;
//------------------------------------------------------------------------------
procedure Fuses_Set_NormalState(ValuePtr: PPAnsiChar; ValueCount: TAPISize); CDECL;
var
    Value: PPAnsiCharArray0;
    i: Integer;
    Count: Integer;
    elem: TObj;
begin
    if (not _activeObj(DSSPrime, elem)) then
        Exit;

    if (elem.controlledElement = NIL) then
        Exit;

    Value := PPAnsiCharArray0(ValuePtr);

    Count := ValueCount;
    if (Count <> elem.controlledElement.NPhases) AND (DSS_CAPI_EXT_ERRORS) then
    begin
        DoSimpleMsg(DSSPrime, 
            'The number of states provided (%d) does not match the number of phases (%d).', 
                [ValueCount, Integer(elem.controlledElement.NPhases)],
            97897
        );
        Exit;
    end;
        
    if Count > elem.controlledElement.NPhases then
        Count := elem.controlledElement.NPhases;

    for i := 1 to Count Do 
    begin
        if Length(Value[i - 1]) > 0 then
            case AnsiLowerCase(Value[i - 1])[1] of
                'o': elem.NormalStates[i] := CTRL_OPEN;
                'c': elem.NormalStates[i] := CTRL_CLOSE;
            end;
    end;
    elem.NormalStateSet := True;
end;
//------------------------------------------------------------------------------
function Fuses_Get_Pointer(): Pointer; CDECL;
begin
    Result := NIL;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := DSSPrime.ActiveCircuit.Fuses.Active
end;
//------------------------------------------------------------------------------
function Fuses_Get_CurveMultiplier(): Double; CDECL;
var
    elem: TObj;
begin
    Result := 0;
    if not _activeObj(DSSPrime, elem) then
        Exit;

    if not elem.futureFeatures Then
    begin
        DoSimpleMsg(DSSPrime, '%s: FutureFeatures is not enabled; `CurveMultiplier` is disabled.', [elem.FullName()], 97891);
        Exit;
    end;

    Result := elem.CurveMultiplier;
end;
//------------------------------------------------------------------------------
procedure Fuses_Set_CurveMultiplier(Value: Double); CDECL;
var
    elem: TObj;
begin
    if not _activeObj(DSSPrime, elem) then
        Exit;

    if not elem.futureFeatures Then
    begin
        DoSimpleMsg(DSSPrime, '%s: FutureFeatures is not enabled; `CurveMultiplier` is disabled.', [elem.FullName()], 97891);
        Exit;
    end;

    elem.CurveMultiplier := Value;
end;
//------------------------------------------------------------------------------
function Fuses_Get_InterruptingRating(): Double; CDECL;
var
    elem: TObj;
begin
    Result := 0;
    if not _activeObj(DSSPrime, elem) then
        Exit;

    if not elem.futureFeatures Then
    begin
        DoSimpleMsg(DSSPrime, '%s: FutureFeatures is not enabled; `InterruptingRating` is disabled.', [elem.FullName()], 97891);
        Exit;
    end;

    Result := elem.InterruptingRating;
end;
//------------------------------------------------------------------------------
procedure Fuses_Set_InterruptingRating(Value: Double); CDECL;
var
    elem: TObj;
begin
    if not _activeObj(DSSPrime, elem) then
        Exit;

    if not elem.futureFeatures Then
    begin
        DoSimpleMsg(DSSPrime, '%s: FutureFeatures is not enabled; `InterruptingRating` is disabled.', [elem.FullName()], 97891);
        Exit;
    end;

    elem.InterruptingRating := Value;
end;
//------------------------------------------------------------------------------
end.

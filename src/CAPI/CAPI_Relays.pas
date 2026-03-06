unit CAPI_Relays;

interface

uses
    CAPI_Utils,
    CAPI_Types;

procedure Relays_Get_AllNames(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
function Relays_Get_Count(): Integer; CDECL;
function Relays_Get_First(): Integer; CDECL;
function Relays_Get_Name(): PAnsiChar; CDECL;
function Relays_Get_Next(): Integer; CDECL;
procedure Relays_Set_Name(const Value: PAnsiChar); CDECL;
function Relays_Get_MonitoredObj(): PAnsiChar; CDECL;
procedure Relays_Set_MonitoredObj(const Value: PAnsiChar); CDECL;
function Relays_Get_MonitoredTerm(): Integer; CDECL;
function Relays_Get_SwitchedObj(): PAnsiChar; CDECL;
procedure Relays_Set_MonitoredTerm(Value: Integer); CDECL;
procedure Relays_Set_SwitchedObj(const Value: PAnsiChar); CDECL;
function Relays_Get_SwitchedTerm(): Integer; CDECL;
procedure Relays_Set_SwitchedTerm(Value: Integer); CDECL;
function Relays_Get_idx(): Integer; CDECL;
procedure Relays_Set_idx(Value: Integer); CDECL;
procedure Relays_Close(); CDECL;
procedure Relays_Open(); CDECL;
procedure Relays_Reset(); CDECL;
function Relays_Get_NormalState(): Integer; CDECL;
procedure Relays_Set_NormalState(Value: Integer); CDECL;
function Relays_Get_State(): Integer; CDECL;
procedure Relays_Set_State(Value: Integer); CDECL;
function Relays_Get_Pointer(): Pointer; CDECL;

// AltDSS Future Features
procedure Relays_Get_NormalStates(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
procedure Relays_Set_NormalStates(ValuePtr: PPAnsiChar; ValueCount: TAPISize); CDECL;
procedure Relays_Get_States(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
procedure Relays_Set_States(ValuePtr: PPAnsiChar; ValueCount: TAPISize); CDECL;

implementation

uses
    CAPI_Constants,
    DSSObject,
    CktElement,
    ControlElem,
    Executive,
    Relay,
    Relay_future,
    Circuit,
    DSSGlobals,
    Sysutils,
    DSSPointerList,
    DSSClass,
    DSSHelper,
    DSSObjectHelper;

type
    TObj = Relay.TRelayObj;
    TObj2 = Relay_future.TRelayObj;
    TProp1 = Relay.TRelayProp;
    TProp2 = Relay_future.TRelayProp;

//------------------------------------------------------------------------------
function _activeObj(DSS: TDSSContext; out obj1: TObj; out obj2: TObj2; exclusive: Integer=0): Boolean; inline;
begin
    Result := False;
    obj1 := NIL;
    obj2 := NIL;

    if InvalidCircuit(DSS) then
        Exit;

    if (DSS.ActiveCircuit.Relays.Active = NIL) then
    begin
        if DSS_CAPI_EXT_ERRORS then
        begin
            DoSimpleMsg(DSS, 'No active %s object found! Activate one and retry.', ['Relay'], 8989);
        end;
        Exit;
    end;

    if (TDSSObject(DSS.ActiveCircuit.Relays.Active) is TObj) then
        obj1 := DSS.ActiveCircuit.Relays.Active
    else if (TDSSObject(DSS.ActiveCircuit.Relays.Active) is TObj2) then
        obj2 := DSS.ActiveCircuit.Relays.Active;

    if (exclusive = 1) and (obj1 = NIL) then
    begin
        obj2 := NIL;
        DoSimpleMsg(DSS, 'This function is not available with FutureFeatures on.', 8983);
        Exit;
    end;
    if (exclusive = 2) and (obj2 = NIL) then
    begin
        obj1 := NIL;
        DoSimpleMsg(DSS, 'This function is not available with FutureFeatures off.', 8982);
        Exit;
    end;
    Result := True;
end;
//------------------------------------------------------------------------------
function _relays_get_integer(DSS: TDSSContext; const idx1: Integer; const idx2: Integer; def: Integer = 0): Integer;
var
    elem: TObj;
    elem2: TObj2;
    sel: Integer;
begin
    Result := def;
    sel := 0;
    if idx1 = 0 then
        sel := 2
    else if idx2 = 0 then
        sel := 1;

    if not _activeObj(DSS, elem, elem2, sel) then
        Exit;
    if elem <> NIL then
        Result := elem.GetInteger(idx1)
    else
        Result := elem2.GetInteger(idx2);
end;
//------------------------------------------------------------------------------
procedure Set_Parameter(DSS: TDSSContext; const idx1: Integer; const idx2: Integer; const val: String); overload;
var
    elem: TObj;
    elem2: TObj2;
    sel: Integer;
begin
    sel := 0;
    if idx1 = 0 then
        sel := 2
    else if idx2 = 0 then
        sel := 1;

    if not _activeObj(DSS, elem, elem2, sel) then
        Exit;
    DSS.SetSolutionAbort(FALSE);  // Reset for commands entered from outside
    if elem <> NIL then
        elem.ParsePropertyValue(idx1, val, [])
    else
        elem2.ParsePropertyValue(idx2, val, []);
end;
//------------------------------------------------------------------------------
procedure Set_Parameter(DSS: TDSSContext; const idx1: Integer; const idx2: Integer; const val: Double); overload;
var
    elem: TObj;
    elem2: TObj2;
    sel: Integer;
begin
    sel := 0;
    if idx1 = 0 then
        sel := 2
    else if idx2 = 0 then
        sel := 1;

    if not _activeObj(DSS, elem, elem2, sel) then
        Exit;
    DSS.SetSolutionAbort(FALSE);  // Reset for commands entered from outside
    if elem <> NIL then
        elem.SetDouble(idx1, val, [])
    else
        elem2.SetDouble(idx2, val, []);
end;
//------------------------------------------------------------------------------
procedure Set_Parameter(DSS: TDSSContext; const idx1: Integer; const idx2: Integer; const val: Integer); overload;
var
    elem: TObj;
    elem2: TObj2;
    sel: Integer;
begin
    sel := 0;
    if idx1 = 0 then
        sel := 2
    else if idx2 = 0 then
        sel := 1;

    if not _activeObj(DSS, elem, elem2, sel) then
        Exit;
    DSS.SetSolutionAbort(FALSE);  // Reset for commands entered from outside
    if elem <> NIL then
        elem.SetInteger(idx1, val, [])
    else
        elem2.SetInteger(idx2, val, []);
end;
//------------------------------------------------------------------------------
procedure Relays_Get_AllNames(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
    begin
        DefaultResult(ResultPtr, ResultCount);
        Exit;
    end;
    Generic_Get_AllNames(ResultPtr, ResultCount, DSSPrime.ActiveCircuit.Relays, False);
end;
//------------------------------------------------------------------------------
function Relays_Get_Count(): Integer; CDECL;
begin
    Result := 0;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := DSSPrime.ActiveCircuit.Relays.Count;
end;
//------------------------------------------------------------------------------
function Relays_Get_First(): Integer; CDECL;
begin
    Result := 0;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := Generic_CktElement_Get_First(DSSPrime, DSSPrime.ActiveCircuit.Relays);
end;
//------------------------------------------------------------------------------
function Relays_Get_Next(): Integer; CDECL;
begin
    Result := 0;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := Generic_CktElement_Get_Next(DSSPrime, DSSPrime.ActiveCircuit.Relays);
end;
//------------------------------------------------------------------------------
function Relays_Get_Name(): PAnsiChar; CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    Result := NIL;
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;
    if elem <> NIL then
        Result := DSS_GetAsPAnsiChar(DSSPrime, elem.Name())
    else
        Result := DSS_GetAsPAnsiChar(DSSPrime, elem2.Name());
end;
//------------------------------------------------------------------------------
procedure Relays_Set_Name(const Value: PAnsiChar); CDECL;
// Set element active by name
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
    if DSSPrime.RelayClass.SetActive(Value) then
    begin
        DSSPrime.ActiveCircuit.SetActiveCktElement(DSSPrime.RelayClass.ElementList.Active);
        DSSPrime.ActiveCircuit.Relays.Get(DSSPrime.RelayClass.ActiveIndex());
    end
    else
    begin
        DoSimpleMsg(DSSPrime, 'Relay "%s" not found in Active Circuit.', [Value], 77003);
    end;
end;
//------------------------------------------------------------------------------
function Relays_Get_MonitoredObj(): PAnsiChar; CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    Result := NIL;
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;
    if (elem <> NIL) and (elem.MonitoredElement <> NIL) then
        Result := DSS_GetAsPAnsiChar(DSSPrime, DSSLowerCase(elem.MonitoredElement.FullName()))
    else if (elem2 <> NIL) and (elem2.MonitoredElement <> NIL) then
        Result := DSS_GetAsPAnsiChar(DSSPrime, DSSLowerCase(elem2.MonitoredElement.FullName()));
end;
//------------------------------------------------------------------------------
procedure Relays_Set_MonitoredObj(const Value: PAnsiChar); CDECL;
begin
    Set_Parameter(DSSPrime, ord(TProp1.monitoredObj), ord(TProp2.monitoredObj), Value);
end;
//------------------------------------------------------------------------------
function Relays_Get_MonitoredTerm(): Integer; CDECL;
begin
    Result := _relays_get_integer(DSSPrime, ord(TProp1.MonitoredTerm), ord(TProp2.MonitoredTerm));
end;
//------------------------------------------------------------------------------
function Relays_Get_SwitchedObj(): PAnsiChar; CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    Result := NIL;
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;
    if (elem <> NIL) and (elem.controlledElement <> NIL) then
        Result := DSS_GetAsPAnsiChar(DSSPrime, DSSLowerCase(elem.controlledElement.FullName()))
    else if (elem2 <> NIL) and (elem2.controlledElement <> NIL) then
        Result := DSS_GetAsPAnsiChar(DSSPrime, DSSLowerCase(elem2.controlledElement.FullName()));
end;
//------------------------------------------------------------------------------
procedure Relays_Set_MonitoredTerm(Value: Integer); CDECL;
begin
    Set_Parameter(DSSPrime, ord(TProp1.monitoredterm), ord(TProp2.monitoredterm), Value);
end;
//------------------------------------------------------------------------------
procedure Relays_Set_SwitchedObj(const Value: PAnsiChar); CDECL;
begin
    Set_Parameter(DSSPrime, ord(TProp1.SwitchedObj), ord(TProp2.SwitchedObj), Value);
end;
//------------------------------------------------------------------------------
function Relays_Get_SwitchedTerm(): Integer; CDECL;
begin
    Result := _relays_get_integer(DSSPrime, ord(TProp1.SwitchedTerm), ord(TProp2.SwitchedTerm));
end;
//------------------------------------------------------------------------------
procedure Relays_Set_SwitchedTerm(Value: Integer); CDECL;
begin
    Set_Parameter(DSSPrime, ord(TProp1.SwitchedTerm), ord(TProp2.SwitchedTerm), Value);
end;
//------------------------------------------------------------------------------
function Relays_Get_idx(): Integer; CDECL;
begin
    Result := 0;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := DSSPrime.ActiveCircuit.Relays.ActiveIndex
end;
//------------------------------------------------------------------------------
procedure Relays_Set_idx(Value: Integer); CDECL;
var
    pRelay: TDSSCktElement;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;
    pRelay := DSSPrime.ActiveCircuit.Relays.Get(Value);
    if pRelay = NIL then
    begin
        DoSimpleMsg(DSSPrime, 'Invalid %s index: "%d".', ['Relay', Value], 656565);
    end;
    DSSPrime.ActiveCircuit.SetActiveCktElement(pRelay);
end;
//------------------------------------------------------------------------------
procedure Relays_Close(); CDECL;
begin
    Set_Parameter(DSSPrime, ord(TProp1.Action), ord(TProp2.Action), 'close');
end;
//------------------------------------------------------------------------------
procedure Relays_Open(); CDECL;
begin
    Set_Parameter(DSSPrime, ord(TProp1.Action), ord(TProp2.Action), 'open');
end;
//------------------------------------------------------------------------------
procedure Relays_Reset(); CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;
    if elem <> NIL then
        elem.Reset()
    else if elem2 <> NIL then
        elem2.Reset();
end;
//------------------------------------------------------------------------------
function Relays_Get_NormalState(): Integer; CDECL;
var
    elem: TObj;
    elem2: TObj2;
    i: Integer;
begin
    Result := 0;
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;

    if elem <> NIL then
    begin
        Result := Ord(elem.NormalState);
        Exit;
    end;

    if elem2 <> NIL then
    begin
        for i := 2 to elem2.FNConds do
        begin
            if elem2.NormalStates[i] <> elem2.NormalStates[1] then
            begin
                DoSimpleMsg(DSSPrime, 'The normal per phase states are not uniform. Use the new API for this scenario.', 8981);
                Exit;
            end;
        end;
        Result := Ord(elem2.NormalStates[1]);
    end;
end;
//------------------------------------------------------------------------------
procedure Relays_Set_NormalState(Value: Integer); CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;

    if (Value <> dssActionOpen) and (Value <> dssActionClose) then
    begin
        DoSimpleMsg(DSSPrime, 'Invalid Relay normal state: "%d".', [Value], 656566);
        Exit;
    end;

    if elem <> NIL then
    begin
        if Value = dssActionOpen then //TODO: use the same enum
            elem.NormalState := CTRL_OPEN
        else if Value = dssActionClose then
            elem.NormalState := CTRL_CLOSE;
        
        elem.NormalStateSet := True;
        Exit;
    end;
    if elem2 <> NIL then
    begin
        elem2.SetInteger(ord(TProp2.Normal), Value, [TSetterFlag.Broadcast]);
    end;
end;

//------------------------------------------------------------------------------
function Relays_Get_State(): Integer; CDECL;
var
    elem: TObj;
    elem2: TObj2;
    i: Integer;
begin
    Result := 0;
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;

    if elem <> NIL then
    begin
        Result := Ord(elem.PresentState());
        Exit;
    end;

    if elem2 <> NIL then
    begin
        for i := 2 to elem2.FNConds do
        begin
            if elem2.PresentStates[i] <> elem2.PresentStates[1] then
            begin
                DoSimpleMsg(DSSPrime, 'The current per phase states are not uniform. Use the new API for this scenario.', 8981);
                Exit;
            end;
        end;
        Result := Ord(elem2.PresentStates[1]);
    end;
end;
//------------------------------------------------------------------------------
procedure Relays_Set_State(Value: Integer); CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;

    if (Value <> dssActionOpen) and (Value <> dssActionClose) then
    begin
        DoSimpleMsg(DSSPrime, 'Invalid Relay state: "%d".', [Value], 656567);
        Exit;
    end;
    if elem <> NIL then
    begin
        if Value = dssActionOpen then
            elem.SetPresentState(CTRL_OPEN)
        else if Value = dssActionClose then
            elem.SetPresentState(CTRL_CLOSE);
        Exit;
    end;
    if elem2 <> NIL then
    begin
        elem2.SetInteger(ord(TProp2.State), Value, [TSetterFlag.Broadcast]);
    end;
end;
//------------------------------------------------------------------------------
function Relays_Get_Pointer(): Pointer; CDECL;
begin
    Result := NIL;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := DSSPrime.ActiveCircuit.Relays.Active
end;
//------------------------------------------------------------------------------
procedure Relays_Get_NormalStates(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
var
    Result: PPAnsiCharArray0;
    elem: TObj;
    elem2: TObj2;
    i: Integer;
begin
    if not _activeObj(DSSPrime, elem, elem2, 2) then
    begin
        DefaultResult(ResultPtr, ResultCount, ''); // DDLL returns None, COM returns empty.
        Exit;
    end;

    elem2.SyncState(true);

    Result := DSS_RecreateArray_PPAnsiChar(ResultPtr, ResultCount, elem2.FNConds);
    for i := 1 to elem2.FNConds do
    begin
        if elem2.NormalStates[i] = CTRL_CLOSE then 
            Result[i - 1] := DSS_CopyStringAsPChar('closed') 
        else 
            Result[i - 1] := DSS_CopyStringAsPChar('open');
    end;
    // if not ResultCount[0] then
    //     DefaultResult(ResultPtr, ResultCount, 'None');
end;
//------------------------------------------------------------------------------
procedure Relays_Set_NormalStates(ValuePtr: PPAnsiChar; ValueCount: TAPISize); CDECL;
var
    Value: PPAnsiCharArray0;
    i: Integer;
    Count: Integer;
    elem: TObj;
    elem2: TObj2;
begin
    if not _activeObj(DSSPrime, elem, elem2, 2) then
        Exit;

    Value := PPAnsiCharArray0(ValuePtr);

    Count := ValueCount;
    if (Count <> elem2.FNConds) AND (DSS_CAPI_EXT_ERRORS) then
    begin
        DoSimpleMsg(DSSPrime, 
            'The number of states provided (%d) does not match the number of phases (%d).', 
                [ValueCount, elem2.FNConds],
            97897
        );
        Exit;
    end;
        
    if Count > elem2.FNConds then
        Count := elem2.FNConds;

    for i := 1 to Count Do 
    begin
        if Length(Value[i - 1]) > 0 then
            case AnsiLowerCase(Value[i - 1])[1] of
                'o': elem2.NormalStates[i] := CTRL_OPEN;
                'c': elem2.NormalStates[i] := CTRL_CLOSE;
            end;
    end;
    elem2.NormalStateSet := True;
end;
//------------------------------------------------------------------------------
procedure Relays_Get_States(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
var
    Result: PPAnsiCharArray0;
    elem: TObj;
    elem2: TObj2;
    i: Integer;
begin
    if not _activeObj(DSSPrime, elem, elem2, 2) then
    begin
        DefaultResult(ResultPtr, ResultCount, ''); // DDLL returns None, COM returns empty.
        Exit;
    end;

    elem2.SyncState(true);

    Result := DSS_RecreateArray_PPAnsiChar(ResultPtr, ResultCount, elem2.FNConds);
    for i := 1 to elem2.FNConds do
        if elem2.PresentStates[i] = CTRL_CLOSE then 
            Result[i - 1] := DSS_CopyStringAsPChar('closed') 
        else 
            Result[i - 1] := DSS_CopyStringAsPChar('open');

    // if not ResultCount[0] then
    //     DefaultResult(ResultPtr, ResultCount, 'None');
end;
//------------------------------------------------------------------------------
procedure Relays_Set_States(ValuePtr: PPAnsiChar; ValueCount: TAPISize); CDECL;
var
    Value: PPAnsiCharArray0;
    i: Integer;
    Count: Integer;
    elem: TObj;
    elem2: TObj2;
begin
    if (not _activeObj(DSSPrime, elem, elem2, 2)) then
        Exit;

    if (elem2.controlledElement = NIL) then
        Exit;

    Value := PPAnsiCharArray0(ValuePtr);

    Count := ValueCount;
    if (Count <> elem2.FNConds) AND (DSS_CAPI_EXT_ERRORS) then
    begin
        DoSimpleMsg(DSSPrime, 
            'The number of states provided (%d) does not match the number of phases (%d).', 
                [ValueCount, elem2.FNConds],
            97896
        );
        Exit;
    end;
        
    if Count > elem2.FNConds then
        Count := elem2.FNConds;

    for i := 1 to Count Do 
    begin
        if Length(Value[i - 1]) > 0 then
            case AnsiLowerCase(Value[i - 1])[1] of
                'o': elem2.PresentStates[i] := CTRL_OPEN;
                'c': elem2.PresentStates[i] := CTRL_CLOSE;
            end;
    end;
    elem2.SyncState();
end;
//------------------------------------------------------------------------------
end.

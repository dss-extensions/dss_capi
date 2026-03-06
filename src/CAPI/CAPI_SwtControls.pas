unit CAPI_SwtControls;

interface

uses
    CAPI_Utils,
    CAPI_Types;

function SwtControls_Get_Action(): Integer; CDECL;
procedure SwtControls_Get_AllNames(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
function SwtControls_Get_Delay(): Double; CDECL;
function SwtControls_Get_First(): Integer; CDECL;
function SwtControls_Get_IsLocked(): TAPIBoolean; CDECL;
function SwtControls_Get_Name(): PAnsiChar; CDECL;
function SwtControls_Get_Next(): Integer; CDECL;
function SwtControls_Get_SwitchedObj(): PAnsiChar; CDECL;
function SwtControls_Get_SwitchedTerm(): Integer; CDECL;
procedure SwtControls_Set_Action(Value: Integer); CDECL;
procedure SwtControls_Set_Delay(Value: Double); CDECL;
procedure SwtControls_Set_IsLocked(Value: TAPIBoolean); CDECL;
procedure SwtControls_Set_Name(const Value: PAnsiChar); CDECL;
procedure SwtControls_Set_SwitchedObj(const Value: PAnsiChar); CDECL;
procedure SwtControls_Set_SwitchedTerm(Value: Integer); CDECL;
function SwtControls_Get_Count(): Integer; CDECL;
function SwtControls_Get_NormalState(): Integer; CDECL;
procedure SwtControls_Set_NormalState(Value: Integer); CDECL;
function SwtControls_Get_State(): Integer; CDECL;
procedure SwtControls_Set_State(Value: Integer); CDECL;
procedure SwtControls_Reset(); CDECL;

// API extensions
function SwtControls_Get_idx(): Integer; CDECL;
procedure SwtControls_Set_idx(Value: Integer); CDECL;
function SwtControls_Get_Pointer(): Pointer; CDECL;

// AltDSS Future Features
procedure SwtControls_Get_NormalStates(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
procedure SwtControls_Set_NormalStates(ValuePtr: PPAnsiChar; ValueCount: TAPISize); CDECL;
procedure SwtControls_Get_States(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
procedure SwtControls_Set_States(ValuePtr: PPAnsiChar; ValueCount: TAPISize); CDECL;
function SwtControls_Get_RatedCurrent(): Double; CDECL;
procedure SwtControls_Set_RatedCurrent(Value: Double); CDECL;
procedure SwtControls_Open(); CDECL;
procedure SwtControls_Close(); CDECL;


implementation

uses
    CAPI_Constants,
    DSSGlobals,
    DSSObject,
    Executive,
    CktElement,
    ControlElem,
    SwtControl,
    SwtControl_future,
    SysUtils,
    DSSPointerList,
    DSSClass,
    DSSHelper,
    DSSObjectHelper;

type
    TObj = SwtControl.TSwtControlObj;
    TObj2 = SwtControl_future.TSwtControlObj;
    TProp1 = SwtControl.TSwtControlProp;
    TProp2 = SwtControl_future.TSwtControlProp;

//------------------------------------------------------------------------------
function _activeObj(DSS: TDSSContext; out obj1: TObj; out obj2: TObj2; exclusive: Integer=0): Boolean; inline;
begin
    Result := False;
    obj1 := NIL;
    obj2 := NIL;

    if InvalidCircuit(DSS) then
        Exit;

    if (DSS.ActiveCircuit.SwtControls.Active = NIL) then
    begin
        if DSS_CAPI_EXT_ERRORS then
        begin
            DoSimpleMsg(DSS, 'No active %s object found! Activate one and retry.', ['SwtControl'], 8989);
        end;
        Exit;
    end;

    if (TDSSObject(DSS.ActiveCircuit.SwtControls.Active) is TObj) then
        obj1 := DSS.ActiveCircuit.SwtControls.Active
    else if (TDSSObject(DSS.ActiveCircuit.SwtControls.Active) is TObj2) then
        obj2 := DSS.ActiveCircuit.SwtControls.Active;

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
function _swtctrls_get_double(DSS: TDSSContext; const idx1: Integer; const idx2: Integer; def: Double = 0.0): Double;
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
        Result := elem.GetDouble(idx1)
    else
        Result := elem2.GetDouble(idx2);
end;
//------------------------------------------------------------------------------
function _swtctrls_get_integer(DSS: TDSSContext; const idx1: Integer; const idx2: Integer; def: Integer = 0): Integer;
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
function SwtControls_Get_Action(): Integer; CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    Result := dssActionNone;
    if not _activeObj(DSSPrime, elem, elem2, 1) then
        Exit;

    Result := Ord(elem.CurrentAction);
end;
//------------------------------------------------------------------------------
procedure SwtControls_Get_AllNames(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
    begin
        DefaultResult(ResultPtr, ResultCount);
        Exit;
    end;
    Generic_Get_AllNames(ResultPtr, ResultCount, DSSPrime.ActiveCircuit.SwtControls, False);
end;
//------------------------------------------------------------------------------
function SwtControls_Get_Delay(): Double; CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    Result := 0.0;
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;

    if elem <> NIL then
        Result := elem.TimeDelay
    else
        Result := elem2.TimeDelay;
end;
//------------------------------------------------------------------------------
function SwtControls_Get_First(): Integer; CDECL;
begin
    Result := 0;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := Generic_CktElement_Get_First(DSSPrime, DSSPrime.ActiveCircuit.SwtControls);
end;
//------------------------------------------------------------------------------
function SwtControls_Get_Next(): Integer; CDECL;
begin
    Result := 0;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := Generic_CktElement_Get_Next(DSSPrime, DSSPrime.ActiveCircuit.SwtControls);
end;
//------------------------------------------------------------------------------
function SwtControls_Get_IsLocked(): TAPIBoolean; CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    Result := FALSE;
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;
    
    if elem <> NIL then
        Result := elem.Locked
    else
        Result := elem2.Locked;
end;
//------------------------------------------------------------------------------
function SwtControls_Get_Name(): PAnsiChar; CDECL;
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
function SwtControls_Get_SwitchedObj(): PAnsiChar; CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    Result := NIL;
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;

    if elem <> NIL then
    begin
        if elem.controlledElement <> NIL then
            Result := DSS_GetAsPAnsiChar(DSSPrime, DSSLowerCase(elem.controlledElement.FullName()));

        Exit;
    end;
    if elem2.controlledElement <> NIL then
        Result := DSS_GetAsPAnsiChar(DSSPrime, DSSLowerCase(elem2.controlledElement.FullName()));
end;
//------------------------------------------------------------------------------
function SwtControls_Get_SwitchedTerm(): Integer; CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    Result := 0;
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;

    if elem <> NIL then
        Result := elem.ElementTerminal
    else
        Result := elem2.ElementTerminal;
end;
//------------------------------------------------------------------------------
procedure SwtControls_Set_Action(Value: Integer); CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;

    if (DSS_EXTENSIONS_COMPAT and ord(DSSCompatFlag.SkipSideEffects)) = 0 then
    begin
        case Value of
            dssActionOpen,
            dssActionClose:
                elem.SetInteger(ord(TProp1.Action), Value, []);
            dssActionReset:
                elem.SetInteger(ord(TProp1.Reset), 1, []);
            dssActionLock:
                elem.SetInteger(ord(TProp1.Lock), 1, []);
            dssActionUnlock:
                elem.SetInteger(ord(TProp1.Lock), 0, []);
        else // TapUp, TapDown, None have no effect
        end;

        Exit;
    end;

    // EPRI's implementation
    case Value of
        dssActionOpen:
            elem.CurrentAction := CTRL_OPEN;
        dssActionClose:
            elem.CurrentAction := CTRL_CLOSE;
        dssActionReset:
            elem.Reset();
        dssActionLock:
            elem.Locked := TRUE;
        dssActionUnlock:
            elem.Locked := FALSE;
    else // TapUp, TapDown, None have no effect
    end;
    
    // Make sure the NormalState has an initial value  before taking action
    if elem.NormalState = CTRL_NONE then
        case value of
            dssActionOpen:
                elem.NormalState := CTRL_OPEN;
            dssActionClose:
                elem.NormalState := CTRL_CLOSE;
        end;
end;
//------------------------------------------------------------------------------
procedure SwtControls_Set_Delay(Value: Double); CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;

    elem.TimeDelay := Value;
end;
//------------------------------------------------------------------------------
procedure SwtControls_Set_IsLocked(Value: TAPIBoolean); CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;

    if elem <> NIL then
    begin
        if (DSS_EXTENSIONS_COMPAT and ord(DSSCompatFlag.SkipSideEffects)) = 0 then
        begin
            elem.SetInteger(ord(TProp1.Lock), ord(Value), []);
            Exit;
        end;

        // EPRI's implementation
        elem.Locked := Value;
    end;
    elem2.SetInteger(ord(TProp2.Lock), ord(Value), []);
end;
//------------------------------------------------------------------------------
procedure SwtControls_Set_Name(const Value: PAnsiChar); CDECL;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;

    if DSSPrime.SwtControlClass.SetActive(Value) then
    begin
        DSSPrime.ActiveCircuit.SetActiveCktElement(DSSPrime.SwtControlClass.ElementList.Active);
        DSSPrime.ActiveCircuit.SwtControls.Get(DSSPrime.SwtControlClass.ActiveIndex());
    end
    else
    begin
        DoSimpleMsg(DSSPrime, 'SwtControl "%s" not found in Active Circuit.', [Value], 5003);
    end;
end;
//------------------------------------------------------------------------------
procedure SwtControls_Set_SwitchedObj(const Value: PAnsiChar); CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;
    DSSPrime.SetSolutionAbort(FALSE);  // Reset for commands entered from outside
    if elem <> NIL then
        elem.ParsePropertyValue(ord(TProp1.SwitchedObj), Value, [])
    else
        elem2.ParsePropertyValue(ord(TProp2.SwitchedObj), Value, []);
end;
//------------------------------------------------------------------------------
procedure SwtControls_Set_SwitchedTerm(Value: Integer); CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;
    DSSPrime.SetSolutionAbort(FALSE);  // Reset for commands entered from outside
    if elem <> NIL then
        elem.SetInteger(ord(TProp1.SwitchedTerm), Value, [])
    else
        elem2.SetInteger(ord(TProp2.SwitchedTerm), Value, []);
end;
//------------------------------------------------------------------------------
function SwtControls_Get_Count(): Integer; CDECL;
begin
    Result := 0;
    if Assigned(DSSPrime.ActiveCircuit) then
        Result := DSSPrime.ActiveCircuit.SwtControls.Count;
end;
//------------------------------------------------------------------------------
function SwtControls_Get_NormalState(): Integer; CDECL;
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
procedure SwtControls_Set_NormalState(Value: Integer); CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;

    if elem <> NIL then
    begin
        if (DSS_EXTENSIONS_COMPAT and ord(DSSCompatFlag.SkipSideEffects)) = 0 then
        begin
            elem.SetInteger(ord(TProp1.Normal), Value, []);
            Exit;
        end;

        // EPRI's implementation
        case Value of
            dssActionOpen:
                elem.NormalState := CTRL_OPEN;
        else
            elem.NormalState := CTRL_CLOSE;
        end;

        Exit;
    end;

    if elem2 <> NIL then
    begin
        elem2.SetInteger(ord(TProp2.Normal), Value, [TSetterFlag.Broadcast]);
    end;
end;
//------------------------------------------------------------------------------
function SwtControls_Get_State(): Integer; CDECL;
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
        Result := Ord(elem.PresentState);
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
procedure SwtControls_Set_State(Value: Integer); CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;

    if elem <> NIL then
    begin
        if (DSS_EXTENSIONS_COMPAT and ord(DSSCompatFlag.SkipSideEffects)) = 0 then
        begin
            elem.SetInteger(ord(TProp1.State), Value, []);
            Exit;
        end;

        // EPRI's implementation
        case value of
            dssActionOpen:
                elem.PresentState := CTRL_OPEN;
            dssActionClose:
                elem.PresentState := CTRL_CLOSE;
        end;
        Exit;
    end;

    if elem2 <> NIL then
    begin
        elem2.SetInteger(ord(TProp2.State), Value, [TSetterFlag.Broadcast]);
    end;
end;
//------------------------------------------------------------------------------
procedure SwtControls_Reset(); CDECL;
var
    elem: TObj;
    elem2: TObj2;
begin
    if not _activeObj(DSSPrime, elem, elem2, 0) then
        Exit;

    if elem <> NIL then
    begin
        elem.Locked := FALSE;
        elem.Reset();
        Exit;
    end;
    if elem2 <> NIL then
    begin
        elem2.Locked := FALSE;
        elem2.Reset();
        Exit;
    end;
end;
//------------------------------------------------------------------------------
function SwtControls_Get_idx(): Integer; CDECL;
begin
    if InvalidCircuit(DSSPrime) then
        Result := 0
    else
        Result := DSSPrime.ActiveCircuit.SwtControls.ActiveIndex;
end;
//------------------------------------------------------------------------------
procedure SwtControls_Set_idx(Value: Integer); CDECL;
var
    pSwtControl: TDSSCktElement;
begin
    if InvalidCircuit(DSSPrime) then
        Exit;

    pSwtControl := DSSPrime.ActiveCircuit.SwtControls.Get(Value);
    if pSwtControl = NIL then
    begin
        DoSimpleMsg(DSSPrime, 'Invalid %s index: "%d".', ['SwtControl', Value], 656565);
        Exit;
    end;
    DSSPrime.ActiveCircuit.SetActiveCktElement(pSwtControl);
end;
//------------------------------------------------------------------------------
function SwtControls_Get_Pointer(): Pointer; CDECL;
begin
    Result := NIL;
    if InvalidCircuit(DSSPrime) then
        Exit;
    Result := DSSPrime.ActiveCircuit.SwtControls.Active
end;
//------------------------------------------------------------------------------
procedure SwtControls_Get_NormalStates(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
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
        if elem2.NormalStates[i] = CTRL_CLOSE then 
            Result[i - 1] := DSS_CopyStringAsPChar('closed') 
        else 
            Result[i - 1] := DSS_CopyStringAsPChar('open');

    // if not ResultCount[0] then
    //     DefaultResult(ResultPtr, ResultCount, 'None');
end;
//------------------------------------------------------------------------------
procedure SwtControls_Set_NormalStates(ValuePtr: PPAnsiChar; ValueCount: TAPISize); CDECL;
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
procedure SwtControls_Get_States(var ResultPtr: PPAnsiChar; ResultCount: PAPISize); CDECL;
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
procedure SwtControls_Set_States(ValuePtr: PPAnsiChar; ValueCount: TAPISize); CDECL;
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
function SwtControls_Get_RatedCurrent(): Double; CDECL;
begin
    Result := _swtctrls_get_double(DSSPrime, 0, ord(TProp2.RatedCurrent));
end;
//------------------------------------------------------------------------------
procedure SwtControls_Set_RatedCurrent(Value: Double); CDECL;
begin
    Set_Parameter(DSSPrime, 0, ord(TProp2.RatedCurrent), Value);
end;
//------------------------------------------------------------------------------
procedure SwtControls_Open(); CDECL;
begin
    Set_Parameter(DSSPrime, ord(TProp1.Action), ord(TProp2.Action), 'open');
end;
//------------------------------------------------------------------------------
procedure SwtControls_Close(); CDECL;
begin
    Set_Parameter(DSSPrime, ord(TProp1.Action), ord(TProp2.Action), 'close');
end;
//------------------------------------------------------------------------------
end.



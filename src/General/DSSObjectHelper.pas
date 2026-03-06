unit DSSObjectHelper;

interface

uses 
    Classes,
    DSSObject,
    DSSClass,
    Circuit,
    CAPI_Types,
    fpjson,
    UComplex, DSSUcomplex;

type
{$SCOPEDENUMS ON}
    DSSJSONOptions = (
        Full = 1 shl 0,
        SkipRedundant = 1 shl 1,
        EnumAsInt = 1 shl 2,
        FullNames = 1 shl 3,
        Pretty = 1 shl 4, 
        ExcludeDisabled = 1 shl 5,
        IncludeDSSClass = 1 shl 6,
        LowercaseKeys = 1 shl 7,
        IncludeDefaultObjs = 1 shl 8,
        SkipTimestamp = 1 shl 9,
        SkipBuses = 1 shl 10,
        State = 1 shl 11, //TODO: power flow state, state variables for the given element, if applies
        Debug = 1 shl 12, // TODO
        Edit = 1 shl 13,
        ShortCircuit = 1 shl 14,
        Reliability = 1 shl 15,
        SkipInput = 1 shl 16
    );
{$SCOPEDENUMS OFF}
    
    ArrayOfDSSObject = Array of TDSSObject;

    TDSSClassHelper = class helper for TDSSClass
    private
        function GetCircuit(): TDSSCircuit; inline;
        function ValidateObjectItem(Index: Integer; InputElemName: String; obj: TDSSObject; var otherObj: TDSSObject): Boolean;
    protected
        property ActiveCircuit: TDSSCircuit read GetCircuit;
    public
        procedure AddProperties_Double(props: Array of Integer; ptrs: Array of PDouble);
        procedure AddProperties_Object(props: Array of Integer; ptrs: Array of TDSSObjectPtr; clss: Array of TDSSClass);

        function ParseObjPropertyValue(obj: Pointer; Index: Integer; const Value: String; out prevInt: Integer; setterFlags: TDSSPropertySetterFlags): Boolean;
        function GetObjPropertyValue(obj: Pointer; Index: Integer; out PropStr: String): Boolean;
        function GetObjPropertyJSONValue(obj: Pointer; Index: Integer; joptions: Integer; var val: TJSONData; preferArray: Boolean = False): Boolean;
        function SetObjPropertyJSONValue(obj: Pointer; var Index: Integer; joptions: Integer; val: TJSONData; setterFlags: TDSSPropertySetterFlags; var prevInt: Integer): Boolean;

        //TODO: add error as result for the 16 following functions

        procedure SetObjDouble(ptr: Pointer; Index: Integer; Value: Double; setterFlags: TDSSPropertySetterFlags);
        procedure SetObjInteger(ptr: Pointer; Index: Integer; Value: Integer; prevInt: PInteger; setterFlags: TDSSPropertySetterFlags);
        procedure SetObjString(ptr: Pointer; Index: Integer; Value: String; setterFlags: TDSSPropertySetterFlags);
        procedure SetObjObject(ptr: Pointer; Index: Integer; Value: TDSSObject; setterFlags: TDSSPropertySetterFlags);

        procedure SetObjDoubles(ptr: Pointer; Index: Integer; Value: PDouble; ValueCount: Integer; setterFlags: TDSSPropertySetterFlags);
        procedure SetObjIntegers(ptr: Pointer; Index: Integer; Value: PInteger; ValueCount: Integer; setterFlags: TDSSPropertySetterFlags);
        procedure SetObjStrings(ptr: Pointer; Index: Integer; Value: PPAnsiChar; ValueCount: Integer; setterFlags: TDSSPropertySetterFlags);
        procedure SetObjObjects(ptr: Pointer; Index: Integer; Value: TDSSObjectPtr; ValueCount: Integer; setterFlags: TDSSPropertySetterFlags);

        function GetObjDouble(obj: Pointer; Index: Integer): Double;
        function GetObjInteger(obj: Pointer; Index: Integer): Integer;
        function GetObjString(obj: Pointer; Index: Integer): String;
        function GetObjObject(obj: Pointer; Index: Integer): TDSSObject;

        procedure GetObjDoubles(obj: Pointer; Index: Integer; var ResultPtr: PDouble; ResultCount: PAPISize);
        procedure GetObjIntegers(obj: Pointer; Index: Integer; var ResultPtr: PInteger; ResultCount: PAPISize);
        procedure GetObjStrings(obj: Pointer; Index: Integer; var ResultPtr: PPAnsiChar; ResultCount: PAPISize);
        procedure GetObjObjects(obj: Pointer; Index: Integer; var ResultPtr: PPointer; ResultCount: PAPISize);
        
        function GetObjDoubleArrayElement(obj: Pointer; Index: Integer; ElementIndex: Integer): Double;
        function GetObjIntegerArrayElement(ptr: Pointer; Index: Integer; ElementIndex: Integer): Integer;
        function GetObjStringArrayElement(obj: Pointer; Index: Integer; ElementIndex: Integer): String;
        function GetObjObjectArrayElement(ptr: Pointer; Index: Integer; ElementIndex: Integer): TDSSObject;

        procedure SetObjDoubleArrayElement(ptr: Pointer; Index: Integer; ElementIndex: Integer; Value: Double; setterFlags: TDSSPropertySetterFlags);
        procedure SetObjIntegerArrayElement(ptr: Pointer; Index: Integer; ElementIndex: Integer; Value: Integer; setterFlags: TDSSPropertySetterFlags);
        procedure SetObjStringArrayElement(ptr: Pointer; Index: Integer; ElementIndex: Integer; Value: String; setterFlags: TDSSPropertySetterFlags);
        procedure SetObjObjectArrayElement(ptr: Pointer; Index: Integer; ElementIndex: Integer; Value: TDSSObject; setterFlags: TDSSPropertySetterFlags);

        function FillObjFromJSON(obj: Pointer; json: TJSONObject; joptions: Integer; setterFlags: TDSSPropertySetterFlags): Boolean;
    end;

    TDSSObjectHelper = class helper for TDSSObject
    private
        function GetCircuit(): TDSSCircuit; inline;
    protected
        property ActiveCircuit: TDSSCircuit read GetCircuit;
    public
        property Circuit: TDSSCircuit read GetCircuit;

        function AdjustInputFilePath(const Value: String): String;

        // Set[Property|Double|Integer|...] calls BeginEdit and EndEdit, for convenience, if not already in an active edit
        function ParsePropertyValue(Index: Integer; Value: String; setterFlags: TDSSPropertySetterFlags): Boolean;
        function SetDouble(Index: Integer; Value: Double; setterFlags: TDSSPropertySetterFlags): Boolean;
        function SetInteger(Index: Integer; Value: Integer; setterFlags: TDSSPropertySetterFlags): Boolean;
        function SetString(Index: Integer; Value: String; setterFlags: TDSSPropertySetterFlags): Boolean;
        function SetObject(Index: Integer; Value: TDSSObject; setterFlags: TDSSPropertySetterFlags): Boolean;
        function SetDoubles(Index: Integer; Value: ArrayOfDouble; setterFlags: TDSSPropertySetterFlags): Boolean; overload;
        function SetDoubles(Index: Integer; Value: PDouble; ValueCount: Integer; setterFlags: TDSSPropertySetterFlags): Boolean; overload;
        function SetIntegers(Index: Integer; Value: ArrayOfInteger; setterFlags: TDSSPropertySetterFlags): Boolean; overload;
        function SetIntegers(Index: Integer; Value: PInteger; ValueCount: Integer; setterFlags: TDSSPropertySetterFlags): Boolean; overload;
        function SetStrings(Index: Integer; Value: ArrayOfString; setterFlags: TDSSPropertySetterFlags): Boolean; overload;
        function SetObjects(Index: Integer; Value: ArrayOfDSSObject; setterFlags: TDSSPropertySetterFlags): Boolean; overload;
        function SetObjects(Index: Integer; Value: TDSSObjectPtr; ValueCount: Integer; setterFlags: TDSSPropertySetterFlags): Boolean; overload;
        function SetStrings(Index: Integer; Value: PPAnsiChar; ValueCount: Integer; setterFlags: TDSSPropertySetterFlags): Boolean; overload;

        function GetDouble(Index: Integer): Double;
        function GetInteger(Index: Integer): Integer;
        function GetString(Index: Integer): String;
        function GetObject(Index: Integer): TDSSObject;

        procedure GetDoubles(Index: Integer; var ResultPtr: PDouble; ResultCount: PAPISize);
        procedure GetIntegers(Index: Integer; var ResultPtr: PInteger; ResultCount: PAPISize);
        procedure GetStrings(Index: Integer; var ResultPtr: PPAnsiChar; ResultCount: PAPISize);
        procedure GetObjects(Index: Integer; var ResultPtr: PPointer; ResultCount: PAPISize);

        function GetComplex(Index: Integer): Complex; // wraps GetDoubles

        function GetDoubleArrayElement(Index: Integer; ElementIndex: Integer): Double;
        function GetIntegerArrayElement(Index: Integer; ElementIndex: Integer): Integer;
        function GetStringArrayElement(Index: Integer; ElementIndex: Integer): String;
        function GetObjectArrayElement(Index: Integer; ElementIndex: Integer): TDSSObject;
        function SetDoubleArrayElement(Index: Integer; ElementIndex: Integer; Value: Double; setterFlags: TDSSPropertySetterFlags): Boolean;
        function SetIntegerArrayElement(Index: Integer; ElementIndex: Integer; Value: Integer; setterFlags: TDSSPropertySetterFlags): Boolean;
        function SetStringArrayElement(Index: Integer; ElementIndex: Integer; Value: String; setterFlags: TDSSPropertySetterFlags): Boolean;
        function SetObjectArrayElement(Index: Integer; ElementIndex: Integer; Value: TDSSObject; setterFlags: TDSSPropertySetterFlags): Boolean;

        procedure BeginEdit(Activate: Boolean);
        procedure EndEdit(NumChanges: Integer);

        function PrpSpecified(idx: Integer): Boolean; inline;
    end;

    function GetDSSArray_JSON(n: Integer; ints: pIntegerArray; step: Integer = 4): TJSONData; overload;
    function GetDSSArray_JSON(n: Integer; dbls: pDoubleArray; scale: Double; step: Integer = 8): TJSONData; overload;
    function GetDSSArray_JSON(n: Integer; valsArray: pComplexArray; joptions: Integer): TJSONData; overload;
    function GetDSSArray_JSON(valsArray: ArrayOfComplex; joptions: Integer): TJSONData; overload;
    function ToJSON(c: Complex): TJSONArray;

implementation

uses
    DSSGlobals,
    DSSHelper,
    CktElement,
    PDElement,
    LineCode,
    Utilities,
    SysUtils,
    UcMatrix,
    ParserDel,
    Math,
    CAPI_Utils,
    DynEqPCE,
    ControlElem;

type
    PLongBool = ^LongBool;
    PPDouble = ^PDouble;
    PPString= ^PString;
    PPByte = ^PByte;
    TDSSObjectPtrPtr = ^TDSSObjectPtr;
    PStringList = ^TStringList;

function TDSSClassHelper.GetCircuit(): TDSSCircuit;
begin
    Result := DSS.ActiveCircuit;
end;


function constructElemName(DSS: TDSSContext; const Param: String): String;
// Construct an element name, substituting @var values if any
var
    FClassName, FObjName: String;
begin
    ParseObjectClassAndName(DSS, AnsiLowerCase(param), FClassName, FObjName);  // insert @var test
    result := Format('%s.%s', [FClassName, FObjName]);
end;

function ValidateObjectClass(parentObj: TDSSObject; const propName: String; expectedClass: TDSSClass; Value: TDSSObject; AllowNone: Boolean): Boolean;
begin
    Result := false;
    if Value = NIL then
    begin
        if not AllowNone then
        begin
            parentObj.DoSimpleMsg(
                '%s.%s: An object reference is required.', 
                [parentObj.FullName(), propName],
            25052323);
            Exit;
        end;
    end
    else
    begin
        Result := true;
        Exit;
    end;

    if (expectedClass <> NIL) then
    begin
        if expectedClass.IsValidObject(Value) then
        begin
            parentObj.DoSimpleMsg(
                '%s.%s: Invalid object type (%s). Expected %s.', 
                [parentObj.FullName(), propName, Value.DSSClassName(), expectedClass.Name],
            25052319);
            Exit;
        end;
    end
    else
    begin
        if not (Value is TDSSCktElement) then
        begin
            parentObj.DoSimpleMsg(
                '%s.%s: Invalid object type (%s). Expected %s.',
                [parentObj.FullName(), propName, Value.DSSClassName(), _('a circuit element')],
            25052320);
            Exit;
        end;
    end;
end;

function TDSSClassHelper.ParseObjPropertyValue(obj: Pointer; Index: Integer; const Value: String; out prevInt: Integer; setterFlags: TDSSPropertySetterFlags): Boolean;
// This handles most of the parsing and passes the processed values to 
// the specific functions (e.g. SetObjInteger) if possible, to reduce code duplication.
var
    doubleVal: Double;
    doubleVals: Array of Double;
    intVals: ArrayofInteger = NIL;
    doublePtr: PDouble;
    integerPtr, positionPtr: PInteger;
    complexPtr: PComplex;
    complexVal: Complex;
    i, intVal: Integer;
    dataPtr: Pointer;
    ptype: TPropertyType;
    otherObjPtr: TDSSObjectPtr;
    otherObj: TDSSObject;
    cls: TDSSClass;
    scale: Double;
    stringList: TStringList;
    stringListPtr: PStringList;
    flags: TPropertyFlags;
    DataStr: String;
    enumInfo: TDSSEnum;

    OrderFound, Norder, maxSize: Integer;
    mat, matbak: TCmatrix;
    darray: PDoubleArray;

    errCode: Word;

    ElemName: String;

    PropParser: TDSSParser;
    objs: Array of TDSSObject;

    function GetDouble(Value: String): Double;
    begin
        Val(Value, Result, errCode);
        if errCode <> 0 then
        begin
            PropParser.SetCmdString('(' + Value + ')');
            PropParser.NextParam();
            Result := PropParser.MakeDouble();
        end;
    end;
    function GetInteger(Value: String): Integer;
    begin
        Val(Value, Result, errCode);
        if errCode <> 0 then
        begin
            PropParser.SetCmdString('(' + Value + ')');
            PropParser.NextParam();
            Result := PropParser.MakeInteger();
        end;
    end;
    function GetComplex(const s: String): Complex;
    // moved from Utilities -- previously InterpretComplex
    begin
        PropParser.SetCmdString(S);
        PropParser.NextParam();
        Result.re := PropParser.MakeDouble();
        PropParser.NextParam();
        Result.im := PropParser.MakeDouble();
    end;
begin
    Result := False;
    
    if (Index < 0) or (Index > NumProperties) or
        (PropertyOffset[Index] = -1) then
        Exit;
    flags := PropertyFlags[Index];

    if TPropertyFlag.CustomSetRaw in flags then
    begin
        TDSSObject(obj).CustomSetRaw(Index, Value, setterFlags);
        Result := True;
        Exit;
    end;

    if (TPropertyFlag.ConditionalReadOnly in flags) and (ObjectReadOnlyFunc(obj)) then
    begin
        if (DSS_EXTENSIONS_COMPAT and ord(DSSCompatFlag.PermissiveProperties)) = 0 then
        begin
            DoSimpleMsg(
                '%s.%s: This DSS property is currently read-only.',
                [TDSSObject(obj).FullName(), PropertyName[Index]],
                2024106);
            Exit;
        end;
        Result := True;
        Exit;
    end;

    PropParser := DSS.PropParser;

    ptype := PropertyType[Index];
    case ptype of
        TPropertyType.DeprecatedAndRemoved:
        begin
            DoSimpleMsg(
                '%s.%s: %s', 
                [TDSSObject(obj).FullName(), PropertyName[Index], _(PropertyDeprecatedMessage[Index])],
                2020030);

            Result := False;
            Exit;
        end;
        TPropertyType.StringSilentROFunctionProperty:
        //TPropertyType.DoubleArraySilentROFunctionProperty:
        begin
            if (DSS_EXTENSIONS_COMPAT and ord(DSSCompatFlag.PermissiveProperties)) = 0 then
            begin
                DoSimpleMsg(
                    '%s.%s: This DSS property is read-only.',
                    [TDSSObject(obj).FullName(), PropertyName[Index]],
                    2024104);
                Exit;
            end;
            Result := True;
        end;
        TPropertyType.DoubleOnArrayProperty,
        TPropertyType.DoubleOnStructArrayProperty,
        TPropertyType.DoubleProperty:
        begin
            if flags = [] then
            begin
                // Most properties don't have any flags set, just skip the checks
                SetObjDouble(obj, Index, GetDouble(Value), setterFlags);
                Result := True;
                Exit;
            end;
            if TPropertyFlag.SilentReadOnly in flags then
            begin
                if (DSS_EXTENSIONS_COMPAT and ord(DSSCompatFlag.PermissiveProperties)) = 0 then
                begin
                    DoSimpleMsg(
                        '%s.%s: This DSS property is read-only.',
                        [TDSSObject(obj).FullName(), PropertyName[Index]],
                        2024101);
                    Result := False;
                    Exit;
                end;
                Result := True;
                Exit;
            end;

            if TPropertyFlag.IntervalUnits in flags then
            begin
                Val(Value, doubleVal, errCode);
                if errCode <> 0 then
                begin
                    Val(Copy(Value, 1, Length(Value) - 1), doubleVal, errCode);
                    if errCode <> 0 then
                    begin
                        DoSimpleMsg(
                            '%s.%s: Error in specification, invalid value: "%s". Units can only be h, m, or s (single char only). If omitted, "s" is assumed.', 
                            [TDSSObject(obj).FullName(), PropertyName[Index], Value],
                            2020034);
                        Exit;
                    end;
                    
                    case Value[High(Value)] of
                        'h':
                            doubleVal := doubleVal * 3600;
                        'm':
                            doubleVal := doubleVal * 60;
                        's':
                            ;
                    else
                        begin
                            DoSimpleMsg(
                                '%s.%s: Error in specification, invalid value: "%s". Units can only be h, m, or s (single char only). If omitted, "s" is assumed.', 
                                [TDSSObject(obj).FullName(), PropertyName[Index], Value],
                                2020035);
                            Exit;
                        end;
                    end;
                end;
            end
            else
                doubleVal := GetDouble(Value);

            SetObjDouble(obj, index, doubleVal, setterFlags);
            Result := True;
        end;
        TPropertyType.MappedStringEnumOnStructArrayProperty:
        begin
            SetObjInteger(obj, Index, TDSSEnum(Pointer(PropertyOffset2[Index])).StringToOrdinal(AnsiLowerCase(Value)), @prevInt, setterFlags);
            Result := True;
        end;
        TPropertyType.StringEnumActionProperty:
        begin
            SetObjInteger(obj, Index, TDSSEnum(Pointer(PropertyOffset2[Index])).StringToOrdinal(AnsiLowerCase(Value)), @prevInt, setterFlags);
            Result := True;
        end;
        TPropertyType.IntegerOnStructArrayProperty,
        TPropertyType.IntegerProperty:
        begin
            if TPropertyFlag.IntervalUnits in flags then
            begin
                Val(Value, intVal, errCode);
                if errCode <> 0 then
                begin
                    Val(Copy(Value, 1, Length(Value) - 1), intVal, errCode);
                    if errCode <> 0 then
                    begin
                        DoSimpleMsg(
                            '%s.%s: Error in specification, invalid value: "%s". Units can only be h, m, or s (single char only). If omitted, "s" is assumed.', 
                            [TDSSObject(obj).FullName(), PropertyName[Index], Value],
                        2020034);
                        Exit;
                    end;
                    
                    case Value[High(Value)] of
                        'h':
                            intVal := intVal * 3600;
                        'm':
                            intVal := intVal * 60;
                        's':
                            ;
                    else
                        begin
                            DoSimpleMsg(
                                '%s.%s: Error in specification, invalid value: "%s". Units can only be h, m, or s (single char only). If omitted, "s" is assumed.', 
                                [TDSSObject(obj).FullName(), PropertyName[Index], Value],
                            2020035);

                            Exit;
                        end;
                    end;
                end;
            end
            else
                intVal := GetInteger(Value);

            SetObjInteger(obj, Index, intVal, @prevInt, setterFlags);
            Result := True;
        end;
        TPropertyType.MappedStringEnumProperty:
        begin
            SetObjInteger(obj, Index, TDSSEnum(Pointer(PropertyOffset2[Index])).StringToOrdinal(AnsiLowerCase(Value)), @prevInt, setterFlags);
            Result := True;
        end;
        TPropertyType.MappedIntEnumProperty:
        begin
            enumInfo := TDSSEnum(PropertyOffset2[Index]);
            intVal := GetInteger(Value);
            if not (enumInfo.IsOrdinalValid(intVal)) then
            begin
                DoSimpleMsg(
                    '%s.%s: "%s" is not a valid value.',
                        [TDSSObject(obj).FullName(), PropertyName[Index], Value]
                    , 401);
                // DoSimpleMsg('Invalid value (%d).', [intVal], 5004);
                Exit;
            end;
            SetObjInteger(obj, Index, intVal, @prevInt, setterFlags);
            Result := True;
        end;
        TPropertyType.BooleanActionProperty,
        TPropertyType.BooleanProperty:
        begin
            SetObjInteger(obj, Index, Integer(InterpretYesNo(Value)), @prevInt, setterFlags);
            Result := True;
        end;
        TPropertyType.StringListProperty:
        begin
            if TPropertyFlag.WriteByFunction in flags then
                stringList := TStringList.Create()
            else
            begin
                stringListPtr := PStringList(PByte(obj) + PropertyOffset[Index]);
                stringList := stringListPtr^;
            end;
            InterpretTStringListArray(DSS, Value, stringList, TPropertyFlag.Transform_LowerCase in flags);
            if TPropertyFlag.WriteByFunction in flags then
                TWriteStringListPropertyFunction(Pointer(PropertyWriteFunction[Index]))(obj, stringList);

            Result := True;
        end;
        TPropertyType.ComplexProperty:
        begin
            complexPtr := PComplex(PByte(obj) + PropertyOffset[Index]);
            complexPtr^ := GetComplex(Value);
            Result := True;
        end;
        TPropertyType.ComplexPartsProperty:
        begin
            complexVal := GetComplex(Value);
            doublePtr := PDouble(PByte(obj) + PropertyOffset[Index]);
            doublePtr^ := complexVal.re;
            doublePtr := PDouble(PByte(obj) + PropertyOffset2[Index]);
            doublePtr^ := complexVal.im;
            Result := True;
        end;
        TPropertyType.BusProperty,
        TPropertyType.BusOnStructArrayProperty,
        TPropertyType.StringProperty,
        TPropertyType.MakeLikeProperty:
        begin
            SetObjString(obj, Index, Value, setterFlags);
            Result := True;
        end;
        TPropertyType.BusesOnStructArrayProperty:
        begin
           // Number of items
            intVal := PInteger(PByte(obj) + PropertyOffset[Index])^;
            // Current position
            positionPtr := PInteger(PByte(obj) + PropertyStructArrayIndexOffset);

            PropParser.SetCmdString(Value);  // Load up Parser

            // Loop for no more than the expected number of items;  Ignore omitted values
            for i := 1 to intVal do
            begin
                PropParser.NextParam(); // ignore any parameter name  not expecting any
                DataStr := PropParser.MakeString();
                if Length(DataStr) > 0 then
                    TDSSCktElement(obj).SetBus(i, DataStr);
            end;
            positionPtr^ := intVal; // match the effective behavior of the original code

            Result := True;
        end;
        TPropertyType.IntegerArrayProperty:
        begin
            integerPtr := PInteger(PByte(obj) + PropertyOffset2[Index]);
            dataPtr := PByte(obj) + PropertyOffset[Index];
            if PPInteger(dataPtr)^ = NIL then
            begin
                // If not initialized, allocate here.
                // Note that this should not be used with dynamic arrays
                ReAllocmem(PPInteger(dataPtr)^, Sizeof(Integer) * integerPtr^);
            end;
            integerPtr^ := InterpretIntArray(DSS, 
                Value, 
                integerPtr^, 
                pIntegerArray(PPInteger(dataPtr)^),
                setterFlags
            );
            Result := True;
        end;
        TPropertyType.MappedStringEnumArrayProperty:
        begin
            if (TPropertyFlag.SizeIsFunction in flags) then
                maxSize := TIntegerPropertyFunction(Pointer(PropertyOffset3[Index]))(obj)
            else
                maxSize := PropertyOffset3[Index];

            if not (TPropertyFlag.WriteByFunction in flags) then
                integerPtr := PPInteger(PByte(obj) + PropertyOffset[Index])^
            else
            begin
                SetLength(intVals, maxSize);
                integerPtr := PInteger(intVals);
            end;

            PropParser.SetCmdString(Value);  // Load up Parser

            if (not (TPropertyFlag.AllowBroadcastDSS in flags)) or (PropParser.IsQuotedString) then
            begin
                for i := 1 to maxSize do
                begin
                    PropParser.NextParam(); // ignore any parameter name  not expecting any
                    DataStr := PropParser.MakeString();

                    if Length(DataStr) > 0 then
                        integerPtr^ := TDSSEnum(Pointer(PropertyOffset2[Index])).StringToOrdinal(PropParser.MakeString());

                    Inc(integerPtr);
                end;
            end
            else
            begin
                PropParser.NextParam(); // ignore any parameter name  not expecting any
                intVal := TDSSEnum(Pointer(PropertyOffset2[Index])).StringToOrdinal(PropParser.MakeString());
                for i := 1 to maxSize do
                begin
                    integerPtr^ := intVal;
                    Inc(integerPtr);
                end;
            end;
            if (TPropertyFlag.WriteByFunction in flags) then
            begin
                TWriteIntegersPropertyFunction(PropertyWriteFunction[Index])(obj, PInteger(intVals), Length(intVals), -1);
            end;
            Result := True;
        end;
        TPropertyType.MappedStringEnumArrayOnStructArrayProperty:
        begin
            // Number of items
            intVal := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;

            // Current position
            positionPtr := PInteger(PByte(obj) + PropertyStructArrayIndexOffset);

            // Pointer to the first of the target fields
            integerPtr := PInteger(
                PPByte(PByte(obj) + PropertyStructArrayOffset)^ +
                PropertyOffset[Index]
            );

            PropParser.SetCmdString(Value);  // Load up Parser
            // Loop for no more than the expected number of items;  Ignore omitted values
            for i := 1 to intVal do
            begin
                PropParser.NextParam(); // ignore any parameter name  not expecting any
                DataStr := PropParser.MakeString();

                if Length(DataStr) > 0 then
                    integerPtr^ := TDSSEnum(Pointer(PropertyOffset2[Index])).StringToOrdinal(PropParser.MakeString());

                // Move to the next position
                integerPtr := PInteger(ptruint(integerPtr) + PropertyStructArrayStep);
            end;

            positionPtr^ := intVal; // match the effective behavior of the original code

            Result := True;
        end;
        TPropertyType.DoubleSymMatrixProperty:
        begin
            scale := PropertyScale[Index];
            Norder := PInteger(PByte(obj) + PropertyOffset3[Index])^; // e.g. Fnphases
            dataPtr := PByte(obj) + PropertyOffset[Index];
            darray := Allocmem(Sizeof(Double) * Norder * Norder);
            PropParser.tokenBuffer := Value;
            OrderFound := PropParser.ParseAsSymMatrix(Norder, darray, 1, scale);
            if OrderFound = Norder then
            begin
                // Replace matrix with the new pointer
                ReAllocMem(PPDouble(dataPtr)^, 0);
                PPDouble(dataPtr)^ := Pointer(darray);
            end
            else
            begin
                //TODO: Error message -- needs change in ParseAsSymMatrix first; it already handles some errors there,
                // but not if we provide too much data.
                // No changes, just dispose the temporary copy
                FreeMem(darray);
            end;
            Result := (DSS.ErrorNumber = 0);
        end;
        TPropertyType.ComplexPartSymMatrixProperty:
        begin
            if TPropertyFlag.ScaledByFunction in flags then
                scale := TPropertyScaleFunction(Pointer(PropertyOffset2[Index]))(obj, False) // False = Setter scale
            else
                scale := PropertyScale[Index];

            mat := PCMatrix(Pointer(PByte(obj) + PropertyOffset[Index]))^;
            doublePtr := PDouble(mat.GetValuesArrayPtr(Norder));
            if TPropertyFlag.ImagPart in flags then
                Inc(doublePtr);

            matbak := TCMatrix.CreateMatrix(Norder);
            matbak.CopyFrom(mat);

            PropParser.tokenBuffer := Value;
            OrderFound := PropParser.ParseAsSymMatrix(Norder, PDoubleArray(doublePtr), 2, scale);
            if OrderFound <> Norder then
            begin
                //TODO: Proper error message
                // No changes, restore the original copy
                mat.CopyFrom(matbak);
            end;
            matbak.Free;
            Result := (DSS.ErrorNumber = 0);
        end;

        TPropertyType.DoubleArrayProperty,
        // TPropertyType.DoubleDArrayProperty,
        TPropertyType.DoubleFArrayProperty,
        TPropertyType.DoubleVArrayProperty:
        begin
            integerPtr := NIL;
            if TPropertyFlag.SizeIsFunction in flags then
            begin
                intVal := TIntegerPropertyFunction(Pointer(PropertyOffset3[Index]))(obj);
                integerPtr := @intVal;
            end
            else
            if (ptype <> TPropertyType.DoubleFArrayProperty) then
                integerPtr := PInteger(PByte(obj) + PropertyOffset2[Index]); // Size pointer

            if (TPropertyFlag.AllowNone in flags) and (Length(Value) = 4) and (Comparetext(Value, 'NONE') = 0) then
            begin
                if integerPtr <> NIL then
                    integerPtr^ := 0;
                Result := True;
                Exit;
            end;

            if TPropertyFlag.WriteByFunction in flags then
            begin
                SetLength(doubleVals, integerPtr^);
                dataPtr := @doubleVals[0];
            end
            else
                dataPtr := PByte(obj) + PropertyOffset[Index];

            if ((ptype = TPropertyType.DoubleArrayProperty) or (ptype = TPropertyType.DoubleVArrayProperty)) 
                and (PPDouble(dataPtr)^ = NIL) then
            begin
                // If not initialized, allocate here.
                // Note that this should not be used with dynamic arrays
                ReAllocmem(PPDouble(dataPtr)^, Sizeof(Double) * integerPtr^);
            end;

            case ptype of
                TPropertyType.DoubleArrayProperty:
                // TPropertyType.DoubleDArrayProperty:
                begin
                    if TPropertyFlag.ArrayMaxSize in flags then
                    begin
                        maxSize := PropertyOffset3[Index];
                        Include(setterFlags, TDSSPropertySetterFlag.ImplicitSizes);
                        Include(setterFlags, TDSSPropertySetterFlag.FixedMaxSize);
                    end
                    else
                        maxSize := integerPtr^;

                    integerPtr^ := InterpretDblArray(DSS,
                        Value, 
                        maxSize, 
                        pDoubleArray(PPDouble(dataPtr)^),
                        setterFlags
                    );
                    if (TPropertyFlag.ApplyRound in flags) then
                    begin
                        darray := pDoubleArray(PPDouble(dataPtr)^);
                        for i := 1 to integerPtr^ do
                            darray[i] := Round(darray[i]);
                    end;
                end;
                TPropertyType.DoubleVArrayProperty:
                begin
                    if TPropertyFlag.ArrayMaxSize in flags then
                    begin
                        Include(setterFlags, TDSSPropertySetterFlag.ImplicitSizes);
                        Include(setterFlags, TDSSPropertySetterFlag.FixedMaxSize);
                        maxSize := PropertyOffset3[Index];
                        PropParser.tokenBuffer := Value;
                        integerPtr^ := PropParser.ParseAsVector(maxSize, pDoubleArray(PPDouble(dataPtr)^), setterFlags);
                    end
                    else
                    begin
                        PropParser.tokenBuffer := Value;
                        if integerPtr^ <> 0 then
                        begin
                            Include(setterFlags, TDSSPropertySetterFlag.StrictSize);
                        end;
                        PropParser.ParseAsVector(integerPtr^, pDoubleArray(PPDouble(dataPtr)^), setterFlags);
                    end;
                end;
                TPropertyType.DoubleFArrayProperty:
                begin
                    if (TPropertyFlag.ArrayMaxSize in flags) then
                    begin
                        Include(setterFlags, TDSSPropertySetterFlag.FixedMaxSize);
                    end
                    else
                    begin
                        Include(setterFlags, TDSSPropertySetterFlag.StrictSize);
                    end;

                    PropParser.tokenBuffer := Value;
                    prevInt := PropParser.ParseAsVector(PropertyOffset2[Index], pDoubleArray(PDouble(dataPtr)), setterFlags);
                end;
            end;

            if (TPropertyFlag.NonZero in flags) then
            begin
                doublePtr := PPDouble(dataPtr)^;
                for i := 1 to integerPtr^ do
                begin
                    if doublePtr^ = 0 then
                    begin
                        DoSimpleMsg(
                            '%s.%s: Elements cannot be zero.', 
                            [TDSSObject(obj).FullName(), PropertyName[Index]],
                        2020038);
                        Result := False;
                        Exit;
                    end;
                    Inc(doublePtr);
                end;
            end;

            Result := True;
            scale := PropertyScale[Index];

            if scale <> 1 then
            begin
                doublePtr := PPDouble(dataPtr)^;
                for i := 1 to integerPtr^ do
                begin
                    doublePtr^ := doublePtr^ * scale;
                    Inc(doublePtr);
                end;
            end;

            if TPropertyFlag.WriteByFunction in flags then
            begin
                SetLength(doubleVals, integerPtr^);
                TWriteDoublesPropertyFunction(Pointer(PropertyWriteFunction[Index]))(obj, @doubleVals[0], Length(doubleVals), -1)
            end
        end;
        TPropertyType.DoubleArrayOnStructArrayProperty:
        begin
            // Number of items
            intVal := PInteger(PByte(obj) + PropertyOffset2[Index])^;

            // Current position
            positionPtr := PInteger(PByte(obj) + PropertyStructArrayIndexOffset);

            // Pointer to the first of the target fields
            doublePtr := PDouble(
                PPByte(PByte(obj) + PropertyStructArrayOffset)^ +
                PropertyOffset[Index]
            );

            scale := PropertyScale[Index];

            PropParser.SetCmdString(Value);  // Load up Parser
            // Loop for no more than the expected number of items;  Ignore omitted values
            for i := 1 to intVal do
            begin
                PropParser.NextParam(); // ignore any parameter name  not expecting any
                DataStr := PropParser.MakeString();

                if Length(DataStr) > 0 then
                    doublePtr^ := PropParser.MakeDouble() * scale;

                // Move to the next position
                doublePtr := PDouble(ptruint(doublePtr) + PropertyStructArrayStep);
            end;

            positionPtr^ := intVal; // match the effective behavior of the original code

            Result := True;
        end;
        TPropertyType.DSSObjectReferenceProperty:
        begin
            if not (TPropertyFlag.OnArray in flags) then
                otherObjPtr := TDSSObjectPtr((PtrUint(obj) + PtrUint(PropertyOffset[Index])))
            else
            begin
                otherObjPtr := TDSSObjectPtr(PPByte(PtrUint(obj) + PropertyOffset[Index])^);
                inc(otherObjPtr, PInteger(PtrUint(obj) + PropertyStructArrayIndexOffset)^ - 1);
            end;

            cls := Pointer(PropertyOffset2[Index]);
            ElemName := Value;
            if cls <> NIL then
            begin
                if TPropertyFlag.CheckForVar in flags then
                    PropParser.CheckforVar(ElemName);

                if (Length(Value) = 0) or ((TPropertyFlag.AllowNone in flags) and (Length(ElemName) = 4) and (Comparetext(ElemName, 'NONE') = 0)) then
                    otherObj := NIL
                else
                    otherObj := cls.Find(ElemName); //TODO: add False?

                if otherObj = NIL then
                begin
                    DoSimpleMsg(
                        '%s.%s: %s object "%s" not found.',
                        [TDSSObject(obj).FullName(), PropertyName[Index], cls.Name, Value]
                        , 401);
                    //TODO: stop?
                end;
            end
            else
            begin
                ElemName := constructElemName(DSS, AnsiLowerCase(Value));  // substitute @var value if any
                intVal := GetCktElementIndex(DSS, ElemName);
                otherObj := NIL;
                if intVal > 0 then
                    otherObj := DSS.ActiveCircuit.CktElements.Get(intVal);

                if otherObj = NIL then
                begin
                    DoSimpleMsg(
                        '%s.%s: CktElement "%s" not found.',
                            [TDSSObject(obj).FullName(), PropertyName[Index], Value]
                        , 402);
                    //TODO: stop?
                end
                else if (TPropertyFlag.PDElement in flags) and not (otherObj is TPDElement) then
                begin
                    DoSimpleMsg(
                        '%s.%s: "%s" is not a PDElement.',
                            [TDSSObject(obj).FullName(), PropertyName[Index], otherObj.FullName()]
                        , 405);
                    //TODO: stop?
                end;
            end;

            // Type validation
            //TODO: add validation -- e.g. PD element for EnergyMeter
            if not ValidateObjectClass(TDSSObject(obj), PropertyName[Index], TDSSClass(PtrInt(PropertyOffset2[Index])), TDSSObject(Value), (TPropertyFlag.AllowNone in PropertyFlags[Index])) then
                Exit;

            if (TPropertyFlag.WriteByFunction in flags) then
                TWriteObjRefPropertyFunction(Pointer(PropertyWriteFunction[Index]))(obj, otherObj)
            else
                otherObjPtr^ := otherObj;

            Result := True;
        end;
        TPropertyType.DSSObjectReferenceArrayProperty:
        begin
            PropParser.SetCmdString(Value);

            // Class of the objects
            cls := Pointer(PropertyOffset2[Index]);

            if TPropertyFlag.WriteByFunction in flags then
            begin
                SetLength(objs, 0);
                PropParser.NextParam();
                if cls <> NIL then
                begin
                    while Length(PropParser.MakeString()) > 0 do
                    begin
                        ElemName := PropParser.MakeString();
                        if TPropertyFlag.CheckForVar in flags then
                            PropParser.CheckForVar(ElemName);

                        if not ValidateObjectItem(Index, ElemName, TDSSObject(obj), otherObj) then
                            Exit;

                        SetLength(objs, Length(objs) + 1);
                        objs[High(objs)] := otherObj;
                        PropParser.NextParam();
                    end;
                end
                else
                begin
                    while Length(PropParser.MakeString()) > 0 do
                    begin
                        ElemName := constructElemName(DSS, AnsiLowerCase(PropParser.MakeString()));
                        intVal := GetCktElementIndex(DSS, ElemName);
                        otherObj := NIL;
                        if intVal > 0 then
                            otherObj := DSS.ActiveCircuit.CktElements.Get(intVal);

                        if otherObj = NIL then
                        begin
                            DoSimpleMsg('%s.%s: object "%s" not found.',
                                [TDSSObject(obj).FullName(), PropertyName[Index], ElemName], 40304);
                            Exit;
                        end;
                        SetLength(objs, Length(objs) + 1);
                        objs[High(objs)] := otherObj;
                        PropParser.NextParam();
                    end;
                end;
                TWriteObjRefsPropertyFunction(Pointer(PropertyWriteFunction[Index]))(obj, PPointer(@objs[0]), Length(objs), setterFlags, -1);
                Result := True;
                Exit;
            end;

            // Number of items
            intVal := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;

            if intVal < 1 then
            begin
                DoSimpleMsg('%s.%s: No objects are expected! Check if the order of property assignments is correct.',
                    [TDSSObject(obj).FullName(), PropertyName[Index]], 402);
                Exit;
            end;

            // Current position
            positionPtr := NIL;
            if (PropertyStructArrayIndexOffset2 <> 0) or (PropertyStructArrayIndexOffset <> 0)  then
            begin
                if TPropertyFlag.AltIndex in flags then
                    positionPtr := PInteger(PByte(obj) + PropertyStructArrayIndexOffset2)
                else
                    positionPtr := PInteger(PByte(obj) + PropertyStructArrayIndexOffset);
            end;

            // Start of array
            otherObjPtr := TDSSObjectPtrPtr((PtrUint(obj) + PtrUint(PropertyOffset[Index])))^;

            // TODO: if cls = NIL,..
            i := 0;
            for i := 1 to intVal do
            begin
                PropParser.NextParam();
                if Length(PropParser.MakeString()) = 0 then
                    break;

                if not ValidateObjectItem(Index, PropParser.MakeString(), TDSSObject(obj), otherObj) then
                begin
                    //TODO: might need a compat flag to continue processing items if one fails
                    Exit;
                end;

                otherObjPtr^ := otherObj;
                Inc(otherObjPtr);
            end;

            if positionPtr <> NIL then
                positionPtr^ := i;

            //TODO: with strict, generate error if more items than expected!

            Result := True;
        end;
    end;
end;

function FloatToStrEx(v: Double): String; inline;
begin
    if IsNaN(v) then
        Result := '----'
    else
        Result := FloatToStr(v);
end;

function GetDSSArray_JSON(n: Integer; ints: pIntegerArray; step: Integer = 4): TJSONData; overload;
var
    i: Integer;
    resArray: TJSONArray;
begin
    if ints = NIL then
    begin
        Result := TJSONNull.Create();
        Exit;
    end;
    resArray := TJSONArray.Create([]);
    for i := 0 to n-1 do
        resArray.Add(PInteger(PByte(ints) + i * step)^);

    Result := resArray;
end;

function GetDSSArray_JSON(n: Integer; dbls: pDoubleArray; scale: Double; step: Integer = 8): TJSONData; overload;
var
    i: Integer;
    resArray: TJSONArray;
begin
    if dbls = NIL then
    begin
        Result := TJSONNull.Create();
        Exit;
    end;
    resArray := TJSONArray.Create([]);
    if scale = 1 then
    begin
        for i := 0 to n-1 do
        begin
            resArray.Add(PDouble(PByte(dbls) + i * step)^);
        end
    end
    else
    begin
        for i := 0 to n-1 do
        begin
            resArray.Add(PDouble(PByte(dbls) + i * step)^ / scale);
        end;
    end;
    Result := resArray;
end;

function GetDSSArray_JSON(n: Integer; valsArray: pComplexArray; joptions: Integer): TJSONData; overload;
var
    i: Integer;
    resArray: TJSONArray;
    vals: PComplex;
begin
    if valsArray = NIL then
    begin
        Result := TJSONNull.Create();
        Exit;
    end;
    vals := PComplex(valsArray);
    resArray := TJSONArray.Create([]);
    for i := 1 to n do
    begin
        resArray.Add(ToJSON(vals^));
        Inc(vals)
    end;
    Result := resArray;
end;

function GetDSSArray_JSON(valsArray: ArrayOfComplex; joptions: Integer): TJSONData; overload;
begin
    Result := GetDSSArray_JSON(Length(valsArray), pComplexArray(@valsArray[0]), joptions);
end;

function TDSSClassHelper.GetObjPropertyJSONValue(obj: Pointer; Index: Integer; joptions: Integer; var val: TJSONData; preferArray: Boolean): Boolean;
// Lots of code reused here from TDSSClassHelper.GetObjPropertyValue below.
// When ported to C++, we should address this duplication.
var
    c: PComplex;
    otherObj: TDSSObject;
    otherObjPtr, otherObjPtr0: TDSSObjectPtr;
    dval, scale: Double;
    stringList: TStringList;
    i, j, intVal, Norder, count, step: Integer;
    doublePtr: PDouble;
    integerPtr: PInteger;
    darray: PDoubleArray;
    mat: TCMatrix;
    ValueCount: Array[0..3] of TAPISize;
    valArray, valArrayItem: TJSONArray;
    ptype: TPropertyType;
    jsonArray: TJSONArray = NIL;
    enumAsInt, allowNone: Boolean;
    intVals: ArrayOfInteger = NIL;
begin
    if preferArray and (PropertyArrayAlternative[Index] <> 0) then
    begin
        // This should handle most properties that have redundant element-in-array versions.
        // For the few remaining of types below, we check later in the function:
        // DoubleOnArrayProperty, 
        // DoubleOnStructArrayProperty,
        // IntegerOnStructArrayProperty,
        // DSSObjectReferenceProperty + OnArray flag
        Result := GetObjPropertyJSONValue(obj, PropertyArrayAlternative[Index], joptions, val, True);
        Exit;
    end;

    if not ((Index > 0) and (Index <= NumProperties) and (PropertyOffset[Index] <> -1)) then
    begin
        Result := False;
        Exit;
    end;

    Result := True;
    ptype := PropertyType[Index];
    enumAsInt := (joptions and Integer(DSSJSONOptions.EnumAsInt)) <> 0;
    case ptype of
        TPropertyType.DoubleProperty,
        TPropertyType.DoubleOnArrayProperty,
        TPropertyType.DoubleOnStructArrayProperty:
        begin
            if preferArray and (ptype in [TPropertyType.DoubleOnArrayProperty, TPropertyType.DoubleOnStructArrayProperty]) then
            begin
                if TPropertyFlag.SizeIsFunction in PropertyFlags[Index] then
                begin
                    Norder := TIntegerPropertyFunction(Pointer(PropertyOffset3[Index]))(obj)
                end
                else
                    Norder := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;

                if ptype = TPropertyType.DoubleOnArrayProperty then
                begin
                    darray := pDoubleArray(PPDouble(PByte(obj) + PropertyOffset[Index])^);
                    step := SizeOf(Double);
                end
                else
                begin
                    // DoubleOnStructArrayProperty
                    darray := pDoubleArray(
                            PPByte(PByte(obj) + PropertyStructArrayOffset)^ + // Pointer to the pointer array
                            PropertyOffset[Index] // base field
                    );
                    step := PropertyStructArrayStep;
                end;
                val := GetDSSArray_JSON(Norder, darray, PropertyScale[Index], step);
                Exit;
            end;

            // if (not TPropertyFlag.... in flags) then
            dval := GetObjDouble(obj, Index);
            if IsNaN(dval) or IsInfinite(dval) then
                val := TJSONNull.Create()
            else
                val := TJSONFloatNumber.Create(GetObjDouble(obj, Index));
            // else
            Exit;
        end;
        TPropertyType.IntegerOnStructArrayProperty,
        TPropertyType.MappedIntEnumProperty,
        TPropertyType.IntegerProperty:
        begin        
            if preferArray and (ptype = TPropertyType.IntegerOnStructArrayProperty) then
            begin
                if TPropertyFlag.SizeIsFunction in PropertyFlags[Index] then
                begin
                    Norder := TIntegerPropertyFunction(Pointer(PropertyOffset3[Index]))(obj)
                end
                else
                    Norder := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;

                val := GetDSSArray_JSON(
                    Norder, 
                    pIntegerArray(
                        PPByte(PByte(obj) + PropertyStructArrayOffset)^ + // Pointer to the pointer array
                        PropertyOffset[Index] // base field
                    ),
                    PropertyStructArrayStep
                );
                Exit;
            end
            else
            begin
                val := TJSONIntegerNumber.Create(GetObjInteger(obj, Index));
            end;
            Exit;
        end;
        TPropertyType.BooleanActionProperty,
        TPropertyType.BooleanProperty:
        begin        
            val := TJSONBoolean.Create(GetObjInteger(obj, Index) <> 0);
            Exit;
        end;

        TPropertyType.ComplexProperty:
        begin
            c := PComplex(PByte(obj) + PropertyOffset[Index]);
            val := ToJSON(c^);
            Exit;
        end;

        TPropertyType.ComplexPartsProperty:
        begin
            c := PComplex(PByte(obj) + PropertyOffset[Index]);
            val := TJSONArray.Create([PDouble(PByte(obj) + PropertyOffset[Index])^, PDouble(PByte(obj) + PropertyOffset2[Index])^]);
            Exit;
        end;

        TPropertyType.BusProperty,
        TPropertyType.BusOnStructArrayProperty,
        TPropertyType.StringSilentROFunctionProperty,
        TPropertyType.StringEnumActionProperty,
        TPropertyType.StringProperty,
        TPropertyType.MakeLikeProperty,
        TPropertyType.MappedStringEnumOnStructArrayProperty,
        TPropertyType.MappedStringEnumProperty:
        begin
            if (TPropertyFlag.OnArray in PropertyFlags[Index]) or 
                (ptype in [TPropertyType.BusOnStructArrayProperty, TPropertyType.MappedStringEnumOnStructArrayProperty]) then
            begin
                valArray := TJSONArray.Create();
                val := valArray;

                if ptype = TPropertyType.BusOnStructArrayProperty then
                begin
                    for i := 1 to PInteger(PByte(obj) + PropertyStructArrayCountOffset)^ do
                        valArray.Add(TDSSCktElement(obj).GetBus(i));
                    Exit;
                end;

                if TPropertyFlag.OnArray in PropertyFlags[Index] then
                begin
                    integerPtr := PPInteger(PByte(obj) + PropertyOffset[Index])^;
                    for i := 1 to PInteger(PByte(obj) + PropertyStructArrayCountOffset)^ do
                    begin
                        if enumAsInt then
                            valArray.Add(integerPtr^)
                        else
                            valArray.Add(TDSSEnum(Pointer(PropertyOffset2[Index])).OrdinalToString(integerPtr^));

                        inc(integerPtr, 1);
                    end;
                    Exit;
                end
                else
                begin
                    integerPtr := PInteger(PPByte(PByte(obj) + PropertyStructArrayOffset)^ + PropertyOffset[Index]);
                    for i := 1 to PInteger(PByte(obj) + PropertyStructArrayCountOffset)^ do
                    begin
                        if enumAsInt then
                            valArray.Add(integerPtr^)
                        else
                            valArray.Add(TDSSEnum(Pointer(PropertyOffset2[Index])).OrdinalToString(integerPtr^));

                        inc(integerPtr, PropertyStructArrayStep);
                    end;
                    Exit;
                end;
            end;

            if ((not enumAsInt) or (not (ptype in [
                TPropertyType.MappedStringEnumOnStructArrayProperty, 
                TPropertyType.MappedStringEnumProperty
            ]))) then
            begin
                val := TJSONString.Create(GetObjString(obj, Index));
                Exit;
            end
            else
            begin
                val := TJSONIntegerNumber.Create(GetObjInteger(obj, Index));
                Exit;
            end;
        end;
        TPropertyType.DSSObjectReferenceProperty:
        begin
            if TPropertyFlag.OnArray in PropertyFlags[Index] then
            begin
                Norder := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;
                otherObjPtr := TDSSObjectPtrPtr(PByte(obj) + PropertyOffset[Index])^;
                jsonArray := TJSONArray.Create();
                val := jsonArray;
                if (TPropertyFlag.FullNameAsArray in PropertyFlags[Index]) or 
                    (Pointer(PropertyOffset2[Index]) = NIL) or 
                    ((joptions and Integer(DSSJSONOptions.FullNames)) <> 0) then
                begin
                    for i := 1 to Norder do
                    begin
                        jsonArray.Add(otherObjPtr^.FullName());
                        inc(otherObjPtr);
                    end;
                end
                else
                begin
                    for i := 1 to Norder do
                    begin
                        jsonArray.Add(otherObjPtr^.Name());
                        inc(otherObjPtr);
                    end;
                end;
                Exit;
            end;

            otherObj := GetObjObject(obj, Index);
            if otherObj = NIL then
                val := TJSONNull.Create()
            else if ((joptions and Integer(DSSJSONOptions.FullNames)) <> 0) or (
                    (PropertyOffset2[Index] = 0) or 
                    ((TDSSClass(PropertyOffset2[Index]) is TProxyClass) and 
                    TProxyClass(PropertyOffset2[Index]).FullNamesOnly)
            ) then
            begin
                val := TJSONString.Create(otherObj.FullName())
            end
            else
                val := TJSONString.Create(GetObjString(obj, Index));
            Exit;
        end;
        TPropertyType.DoubleArrayProperty,
        // TPropertyType.DoubleDArrayProperty,
        TPropertyType.DoubleVArrayProperty:
        begin
            if TPropertyFlag.SizeIsFunction in PropertyFlags[Index] then
            begin
                Norder := TIntegerPropertyFunction(Pointer(PropertyOffset3[Index]))(obj)
            end
            else
                Norder := PInteger(PByte(obj) + PropertyOffset2[Index])^;

            if (TPropertyFlag.AllowNone in PropertyFlags[Index]) and (Norder = 0) then
            begin
                val := TJSONNull.Create();
                Exit;
            end;

            if TPropertyFlag.ReadByFunction in PropertyFlags[Index] then
            begin
                ValueCount[0] := 0;
                ValueCount[1] := 0;
                if DSS_EXTENSIONS_ARRAY_DIMS then
                begin
                    ValueCount[2] := 0;
                    ValueCount[3] := 0;
                end;
                doublePtr := NIL;
                TDoublesPropertyFunction(Pointer(PropertyReadFunction[Index]))(obj, doublePtr, @ValueCount[0], -1);
                val := GetDSSArray_JSON(
                    ValueCount[0],
                    pDoubleArray(doublePtr),
                    PropertyScale[Index]
                );
                DSS_Dispose_PDouble(doublePtr);
                Exit;
            end;

            val := GetDSSArray_JSON(
                Norder, 
                pDoubleArray(PPDouble(PByte(obj) + PropertyOffset[Index])^),
                PropertyScale[Index]
            );
            Exit;
        end;
        TPropertyType.DoubleFArrayProperty:
        begin
            val := GetDSSArray_JSON(
                PropertyOffset2[Index], 
                pDoubleArray(PDouble(PByte(obj) + PropertyOffset[Index])),
                PropertyScale[Index]
            );
            Exit;
        end;
        TPropertyType.DoubleSymMatrixProperty:
        begin
            scale := PropertyScale[Index];
            Norder := PInteger(PByte(obj) + PropertyOffset3[Index])^;
            darray := PDoubleArray(PPDouble(PByte(obj) + PropertyOffset[Index])^);
            if darray = NIL then
            begin
                val := TJSONNull.Create();
                Exit;
            end;
            valArray := TJSONArray.Create([]);
            val := valArray;
            if (darray <> NIL) and (Norder > 0) then
            begin
                for i := 1 to Norder do
                begin
                    valArrayItem := TJSONArray.Create();
                    for j := 1 to Norder do
                    begin
                        valArrayItem.Add(darray[(i - 1) * Norder + j] / scale);
                    end;
                    valArray.Add(valArrayItem);
                end;
            end;
            Exit;
        end;
        TPropertyType.ComplexPartSymMatrixProperty:
        begin
            if TPropertyFlag.ScaledByFunction in PropertyFlags[Index] then
                scale := TPropertyScaleFunction(Pointer(PropertyOffset2[Index]))(obj, True) // True = Getter scale
            else
                scale := PropertyScale[Index];

            mat := PCMatrix(Pointer(PByte(obj) + PropertyOffset[Index]))^;
            if mat = NIL then
            begin
                val := TJSONNull.Create();
                Exit;
            end;

            valArray := TJSONArray.Create([]);
            val := valArray;

            if TPropertyFlag.ImagPart in PropertyFlags[Index] then
            begin
                for i := 1 to mat.order do
                begin
                    valArrayItem := TJSONArray.Create();
                    for j := 1 to mat.order do
                    begin
                        valArrayItem.Add(mat[i, j].im / scale);
                    end;
                    valArray.Add(valArrayItem);
                end
            end
            else
            begin
                for i := 1 to mat.order do
                begin
                    valArrayItem := TJSONArray.Create();
                    for j := 1 to mat.order do
                    begin
                        valArrayItem.Add(mat[i, j].re / scale);
                    end;
                    valArray.Add(valArrayItem);
                end;
            end;
            Exit;
        end;
        TPropertyType.DoubleArrayOnStructArrayProperty:
        begin
            // Number of items
            intVal := PInteger(PByte(obj) + PropertyOffset2[Index])^;

            valArray := TJSONArray.Create([]);
            val := valArray;
            if intVal <= 0 then
                Exit;

            // Pointer to the first of the target fields
            doublePtr := PDouble(
                PPByte(PByte(obj) + PropertyStructArrayOffset)^ +
                PropertyOffset[Index]
            );

            scale := PropertyScale[Index];

            for i := 1 to intVal do
            begin
                valArray.Add(doublePtr^ / scale);
                doublePtr := PDouble(ptruint(doublePtr) + PropertyStructArrayStep);
            end;
            Exit;
        end;

        TPropertyType.BusesOnStructArrayProperty:
        begin
            // Number of items
            intVal := PInteger(PByte(obj) + PropertyOffset[Index])^;

            valArray := TJSONArray.Create([]);
            val := valArray;
            if intVal <= 0 then
                Exit;

            for i := 1 to intVal do
                valArray.Add(TDSSCktElement(obj).GetBus(i));

            Exit;
        end;
        TPropertyType.MappedStringEnumArrayProperty:
        begin
            if (TPropertyFlag.SizeIsFunction in PropertyFlags[Index]) then
                intVal := TIntegerPropertyFunction(Pointer(PropertyOffset3[Index]))(obj)
            else
                intVal := PropertyOffset3[Index];

            valArray := TJSONArray.Create([]);
            val := valArray;
            if intVal <= 0 then
                Exit;

            if not (TPropertyFlag.ReadByFunction in PropertyFlags[Index]) then
                integerPtr := PPInteger(PByte(obj) + PropertyOffset[Index])^
            else
            begin
                SetLength(intVals, intVal);
                ValueCount[0] := intVal;
                ValueCount[1] := intVal;
                TIntegersPropertyFunction(PropertyReadFunction[Index])(obj, PInteger(intVals), @ValueCount[0], -1);
                integerPtr := PInteger(intVals);
            end;

            if not enumAsInt then
            begin
                for i := 1 to intVal do
                begin
                    valArray.Add(TDSSEnum(Pointer(PropertyOffset2[Index])).OrdinalToString(integerPtr^));
                    Inc(integerPtr);
                end;
            end
            else
            begin
                for i := 1 to intVal do
                begin
                    valArray.Add(integerPtr^);
                    Inc(integerPtr);
                end;
            end;
            Exit;
        end;
        TPropertyType.MappedStringEnumArrayOnStructArrayProperty:
        begin
            // Number of items
            intVal := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;

            valArray := TJSONArray.Create([]);
            val := valArray;
            if intVal <= 0 then
                Exit;

            // Pointer to the first of the target fields
            integerPtr := PInteger(
                PPByte(PByte(obj) + PropertyStructArrayOffset)^ +
                PropertyOffset[Index]
            );

            if not enumAsInt then
            begin
                for i := 1 to intVal do
                begin
                    valArray.Add(TDSSEnum(Pointer(PropertyOffset2[Index])).OrdinalToString(integerPtr^));
                    integerPtr := PInteger(ptruint(integerPtr) + PropertyStructArrayStep);
                end;
            end
            else
            begin
                for i := 1 to intVal do
                begin
                    valArray.Add(integerPtr^);
                    integerPtr := PInteger(ptruint(integerPtr) + PropertyStructArrayStep);
                end;
            end;
            Exit;
        end;

        TPropertyType.IntegerArrayProperty:
        begin
            val := GetDSSArray_JSON(
                PInteger(PByte(obj) + PropertyOffset2[Index])^, 
                pIntegerArray(PPInteger(PByte(obj) + PropertyOffset[Index])^)
            );
            Exit;
        end;
        TPropertyType.StringListProperty:
        begin
            if TPropertyFlag.ReadByFunction in PropertyFlags[Index] then
                stringList := TStringListPropertyFunction(Pointer(PropertyReadFunction[Index]))(obj)
            else
                stringList := PStringList(PByte(obj) + PropertyOffset[Index])^;

            valArray := TJSONArray.Create([]);
            val := valArray;
            for i := 0 to stringList.Count - 1 do
                valArray.Add(stringList.Strings[i]);

            if TPropertyFlag.ReadByFunction in PropertyFlags[Index] then
                stringList.Free();

            Exit;
        end;
        TPropertyType.DSSObjectReferenceArrayProperty:
        begin
            if TPropertyFlag.ReadByFunction in PropertyFlags[Index] then
            begin
                raise Exception.Create(Format('JSON/%s/%s/%s: Read-by-function flag was not expected. Aborting...', [Name, TDSSObject(obj).Name(), PropertyName[Index]]));
                Exit;
                // ValueCount[0] := 0;
                // ValueCount[1] := 0;
                // if DSS_EXTENSIONS_ARRAY_DIMS then
                // begin
                //     ValueCount[2] := 0;
                //     ValueCount[3] := 0;
                // end;
                // otherObjPtr0 := NIL;
                // TObjRefsPropertyFunction(Pointer(PropertyReadFunction[Index]))(obj, PPointer(otherObjPtr0), @ValueCount[0], -1);
                // otherObjPtr := otherObjPtr0;
                // count := ValueCount[0];
            end
            else
            begin
                // Number of items
                count := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;
                // Start of array
                otherObjPtr := TDSSObjectPtrPtr((PtrUint(obj) + PtrUint(PropertyOffset[Index])))^;
            end;

            jsonArray := TJSONArray.Create([]);
            val := jsonArray;
            Result := True;
            if count < 1 then
                Exit;

            allowNone := TPropertyFlag.AllowNoneItem in PropertyFlags[Index];
            if (Pointer(PropertyOffset2[Index]) = NIL) or 
                ((joptions and Integer(DSSJSONOptions.FullNames)) <> 0) or 
                (TPropertyFlag.FullNameAsJSONArray in PropertyFlags[Index]) then
            begin
                for i := 1 to count do
                begin
                    if (otherObjPtr^ = nil) then
                    begin
                        if (allowNone) then
                        begin
                            jsonArray.Add(TJSONNull.Create());
                        end
                        else
                        begin
                            raise Exception.Create(Format('JSON/%s/%s/%s: Unexpected null object found', [Name, TDSSObject(obj).Name(), PropertyName[Index]]));
                        end;
                    end
                    else
                    begin
                        jsonArray.Add(otherObjPtr^.FullName());
                    end;
                    Inc(otherObjPtr);
                end;
            end
            else
            begin
                for i := 1 to count do
                begin
                    jsonArray.Add(otherObjPtr^.Name());
                    Inc(otherObjPtr);
                end;
            end;

            if TPropertyFlag.ReadByFunction in PropertyFlags[Index] then                
                DSS_Dispose_PPointer(PPointer(otherObjPtr0));

            Exit;
        end;
    end;
    Result := False;
end;

function JSON_InterpretDblArrayCSV(DSS: TDSSContext; const CSVFileName: String; CSVColumn: Integer; CSVHeader: Boolean; prevCount: Integer): ArrayOfDouble;
var
    F: TStream = NIL; // input
    InputLine: String;
    iskip: Integer;
    numRead: Integer = 0;
begin
    Result := NIL;
    if prevCount <= 0 then
        prevCount := 100;
    SetLength(Result, prevCount);
    try
        F := DSS.GetInputStreamEx(CSVFileName);
    except
        SetLength(Result, 0);
        DoSimpleMsg(DSS, 'CSV file "%s" could not be opened', [CSVFileName], 70401);
        Exit;
    end;

    // load the list from a file
    try
        if CSVHeader then
            FSReadln(F, InputLine);  // skip the header row

        try
            while true do
            begin
                if (F.Position + 1) >= F.Size then
                    break;

                FSReadln(F, InputLine);
                DSS.AuxParser.SetCmdString(InputLine);
                for iskip := 1 to CSVColumn do
                    DSS.AuxParser.NextParam();

                if (numRead + 1) >= Length(Result) then
                begin
                    SetLength(Result, Length(Result) * 3 div 2); // 100, 150, 225, 337, 505, 757, 1135, 1702...
                end;
                Result[numRead] := DSS.AuxParser.MakeDouble();
                inc(numRead);
            end;
        except
            On E: Exception do
            begin
                SetLength(Result, 0);
                DoSimpleMsg(DSS, 'Error reading %d-th numeric array value from file: "%s" Error is:', [numRead, CSVFileName, E.message], 705);
                Exit;
            end;
        end;
    finally
        FreeAndNil(F);
    end;
    SetLength(Result, numRead);
end;

function JSON_InterpretDblArraySngFile(DSS: TDSSContext; const fileName: String): ArrayOfDouble;
var
    MStream: TMemoryStream = NIL;
    F: TStream = NIL; // input
    i: Integer;
    // Temp: Single;
    sngArray: CAPI_Types.PSingleArray;
    ValueCount: Integer;
begin
    Result := NIL;
    try    
        // load the list from a file of singles (no checking done on type of data)
        try
            F := DSS.GetInputStreamEx(fileName)
        except
            DoSimpleMsg(DSS, 'File of Singles "%s" could not be opened.', [fileName], 70502);
            Exit;
        end;
        MStream := TMemoryStream.Create;
        MStream.LoadFromStream(F);
        FreeAndNil(F);
        sngArray := CAPI_Types.PSingleArray(MStream.Memory);
        // Now move the singles from the file into the destination array
        ValueCount := MStream.Size div sizeof(Single);  // no. of singles
        SetLength(Result, ValueCount);
        for i := 1 to ValueCount do
        begin
            Result[i - 1] := sngArray[i];  // Single to Double
        end;
    finally
        FreeAndNil(F);
        FreeAndNil(MStream);
    end;
end;

function JSON_InterpretDblArrayDblFile(DSS: TDSSContext; const fileName: String): ArrayOfDouble;
var
    F: TStream = NIL; // input
    ValueCount: Integer;
begin
    Result := NIL;
    try
         // load the list from a file of doubles (no checking done on type of data)
        try
            F := DSS.GetInputStreamEx(fileName);
        except
            DoSimpleMsg(DSS, 'File of doubles "%s" could not be opened.', [fileName], 70501);
            Exit;
        end;
        ValueCount := F.Size div sizeof(Double);  // no. of doubles
        SetLength(Result, ValueCount);
        F.ReadBuffer(Result[0], SizeOf(Double) * ValueCount);
    finally
        FreeAndNil(F);
    end;
end;

// function JSON_InterpretIntArrayFile(DSS: TDSSContext; const filePath: String; prevCount: Integer): ArrayOfInteger;
// //  Get numeric values from an array specified in a text file.
// //  File is assumed to have one value per line.
// var
//     F: TStream = nil;
//     line: String;
//     numRead: Integer = 0;
// begin
//     SetLength(Result, 0);
//     if prevCount <= 0 then
//     begin
//         prevCount := 100;
//     end;
//     SetLength(Result, prevCount);

//     // Syntax can be either a list of numeric values or a file specification:  File= ...
//     // load the list from a file
//     try
//         F := DSS.GetInputStreamEx(filePath);
//         while true do
//         begin
//             if (F.Position + 1) >= F.Size then
//                 break;

//             FSReadln(F, line);
//             if (numRead + 1) >= Length(Result) then
//             begin
//                 SetLength(Result, Length(Result) * 3 div 2); // 100, 150, 225, 337, 505, 757, 1135, 1702...
//             end;
//             Result[numRead] := StrToInt(line);
//             inc(numRead);
//         end;
//         FreeAndNil(F);
//     except
//         On E: Exception do
//         begin
//             FreeAndNil(F);
//             SetLength(Result, 0);
//             DoSimpleMsg(DSS, 'Error trying to read numeric array values from file "%s". Error is: %s', [filePath, E.Message], 706);
//             Exit;
//         end;
//     end;
//     SetLength(Result, numRead);
// end;

function JSON_InterpretStringArray(DSS: TDSSContext; obj: TJSONObject; ApplyLower: Boolean = False): ArrayOfString;
// Get string values from an array specified either as a list on strings or a text file spec.
// ResultList is allocated as needed.
// File is assumed to have one value per line.
var
    Param,
    NextParam: String;
    F: TStream = nil;
    numRead: Integer = 0;
    jfn: TJSONString = NIL;
begin
    Result := NIL;

    if (obj = NIL) or (not obj.Find('File', jfn)) then
        raise Exception.Create('String list is not correctly specified');

    // load the list from a file
    try
        F := DSS.GetInputStreamEx(jfn.AsString);
        while (F.Position + 1) < F.Size do
        begin
            FSReadln(F, Param);
            DSS.AuxParser.SetCmdString(Param);
            DSS.AuxParser.NextParam();
            NextParam := DSS.AuxParser.MakeString();
            if Length(NextParam) <= 0 then
                continue; // Ignore Blank Lines in File

            if (numRead + 1) >= Length(Result) then
            begin
                SetLength(Result, Length(Result) * 3 div 2); // 100, 150, 225, 337, 505, 757, 1135, 1702...
            end;
            if ApplyLower then
                Result[numRead] := AnsiLowerCase(NextParam)
            else
                Result[numRead] := NextParam;
            
            inc(numRead);
        end;
        FreeAndNil(F);
    except
        On E: Exception do
        begin
            FreeAndNil(F);
            SetLength(Result, 0);
            DoSimpleMsg(DSS, 'Error trying to read lines from a file. Error is: %s', [E.message], 708);
        end;
    end;
    SetLength(Result, numRead);
end;

function JSON_NumberArrayFilePath(DSS: TDSSContext; obj: TJSONObject; prevCount: Integer): ArrayOfDouble;
var
    col: Integer = 1;
    header: Boolean = false;
    jfn: TJSONString = NIL;
begin
    Result := NIL;
    if obj = NIL then
        raise Exception.Create('Array is not correctly specified');

    if obj.Find('DblFile', jfn) then
    begin
        Result := JSON_InterpretDblArrayDblFile(DSS, jfn.AsString);
        Exit;
    end;
    if obj.Find('SngFile', jfn) then
    begin
        Result := JSON_InterpretDblArraySngFile(DSS, jfn.AsString);
        Exit;
    end;
    if not obj.Find('CSVFile', jfn) then
        raise Exception.Create('Array is not correctly specified');

    col := obj.Get('Column', col);
    header := obj.Get('Header', header);

    Result := JSON_InterpretDblArrayCSV(DSS, jfn.AsString, col, header, prevCount);
end;


function TDSSClassHelper.SetObjPropertyJSONValue(obj: Pointer; var Index: Integer; joptions: Integer; val: TJSONData; setterFlags: TDSSPropertySetterFlags; var prevInt: Integer): Boolean;
var
    doublePtr: PDouble;
    dataPtr: PPDouble = NIL;
    mat: TCMatrix;

    i, j: Integer;

    boolVal: Boolean;
    // arrayItem: TJSONData;
    arrayVal, arrayVal2: TJSONArray;
    doubleVal: Double;
    scale: Double;
    ints: ArrayOfInteger = NIL;
    doubles: ArrayOfDouble = NIL;
    strs: ArrayOfString;
    complexVal: Complex;
    // objs: Array of TDSSObject;
    // otherObj: TDSSObject = NIL;
    // otherName: String;
    sizingPropIndex, iteratorPropIndex: Integer;
    allowSetSize: Boolean;
    nmult: Integer; // for matrices
    ValueCount: Integer;
    dssObj: TDSSObject;
    Norder: Integer;
    
    flags: TPropertyFlags;
    ptype: TPropertyType;
begin
    dssObj := TDSSObject(obj);
    if (PropertyArrayAlternative[Index] <> 0) then
    begin
        // This should handle most properties that have redundant element-in-array versions.
        // For the few remaining of types below, we check later in the function:
        // DoubleOnArrayProperty, 
        // DoubleOnStructArrayProperty,
        // IntegerOnStructArrayProperty,
        // DSSObjectReferenceProperty + OnArray flag
        Index := PropertyArrayAlternative[Index];
        Result := SetObjPropertyJSONValue(obj, Index, joptions, val, setterFlags, prevInt);
        Exit;
    end;
    if not ((Index > 0) and (Index <= NumProperties) and (PropertyOffset[Index] <> -1)) then
    begin
        Result := False;
        Exit;
    end;
    iteratorPropIndex := PropertyIteratorPropertyIndex[Index];
    if iteratorPropIndex <> 0 then
        dssObj.SetAsNextSeq(iteratorPropIndex);

    sizingPropIndex := PropertySizingPropertyIndex[Index];
    allowSetSize := (sizingPropIndex > 0) and 
        // Disallow overwriting the size with different properties
        (not dssObj.PrpSpecified(sizingPropIndex)) and 
        // Only allow resizing if no explicit sizing property is actually exposed
        ((TPropertyFlag.SuppressJSON in PropertyFlags[sizingPropIndex]));
    //TODO: setterFlags := DSS.DefaultSetterFlags;
    if (not allowSetSize) and (TSetterFlag.ImplicitSizes in setterFlags) then
        Exclude(setterFlags, TSetterFlag.ImplicitSizes);

    flags := PropertyFlags[Index];

    Result := True;
    ptype := PropertyType[Index];
    
    if not (TPropertyFlag.OnArray in flags) then
    begin
        case ptype of
            TPropertyType.DoubleProperty:
            begin
                SetObjDouble(obj, index, val.AsFloat, setterFlags);
                Exit;
            end;
            TPropertyType.MappedIntEnumProperty,
            TPropertyType.IntegerProperty:
            begin        
                SetObjInteger(obj, index, val.AsInteger, @prevInt, setterFlags);
                Exit;
            end;
            TPropertyType.StringEnumActionProperty,
            TPropertyType.MappedStringEnumProperty:
            begin
                if (joptions and Integer(DSSJSONOptions.EnumAsInt)) = 0 then
                begin
                    SetObjString(obj, index, val.AsString, setterFlags);
                    Exit;
                end
                else
                begin
                    SetObjInteger(obj, index, val.AsInteger, @prevInt, setterFlags);
                    Exit;
                end;
            end;
            TPropertyType.BusProperty,
            TPropertyType.StringProperty,
            TPropertyType.MakeLikeProperty,
            TPropertyType.DSSObjectReferenceProperty:
            begin
                SetObjString(obj, index, val.AsString, setterFlags);
                Exit;
            end;
        end;
    end;

    case ptype of
        TPropertyType.BooleanActionProperty,
        TPropertyType.BooleanProperty:
        begin
            boolVal := val.AsBoolean;
            if boolVal then
                SetObjInteger(obj, index, 1, @prevInt, setterFlags)
            else
                SetObjInteger(obj, index, 0, @prevInt, setterFlags);
            Exit;
        end;
        TPropertyType.ComplexProperty,
        TPropertyType.ComplexPartsProperty:
        begin
            arrayVal := val as TJSONArray;
            if (val = NIL) or (val.Count <> 2) then
                raise Exception.Create(_('Expected an array of two numbers for complex property.'));

            complexVal := cmplx(val.Items[0].AsFloat, val.Items[1].AsFloat);
            SetObjDoubles(obj, index, PDouble(@complexVal), 2, setterFlags);
            Exit;
        end;

        TPropertyType.IntegerProperty, // onArray...
        TPropertyType.IntegerOnStructArrayProperty,
        TPropertyType.IntegerArrayProperty:
        begin
            Norder := PInteger(PByte(obj) + PropertyOffset2[Index])^;
            // if val is TJSONObject then
            // begin
            //     ints := JSON_InterpretIntArray();
            //     if (Length(ints) <> Norder) then
            //     begin
            //         if allowSetSize then
            //         begin
            //             dssObj.SetInteger(sizingPropIndex, arrayVal.Count, Norder, setterFlags);
            //         end
            //         else
            //         begin
            //             //TODO: update size etc.
            //             raise Exception.Create(Format(_('Expected an array of %d numbers, got %d items.'), [Norder, Length(ints)]));
            //         end;
            //     end;
            // end
            // else
            // begin
            arrayVal := val as TJSONArray;
            ValueCount := arrayVal.Count;
            if (not allowSetSize) and (ValueCount <> Norder) then
            begin
                // if allowSetSize then
                // begin
                //     dssObj.SetInteger(sizingPropIndex, arrayVal.Count, Norder, setterFlags);
                // end
                raise Exception.Create(Format(_('Expected an array of %d elements (maximum length), got %d.'), [Norder, ValueCount]));
            end;
            // end;
            SetLength(ints, arrayVal.Count);
            for i := 0 to arrayVal.Count - 1 do
            begin
                ints[i] := arrayVal.Items[i].AsInteger;
            end;
            SetObjIntegers(obj, index, PInteger(@ints[0]), Length(ints), setterFlags);
            Exit;
        end;

        // All "on array" versions
        TPropertyType.BusProperty,
        TPropertyType.BusOnStructArrayProperty,
        TPropertyType.BusesOnStructArrayProperty,
        TPropertyType.StringEnumActionProperty,
        TPropertyType.StringProperty,
        TPropertyType.MappedStringEnumOnStructArrayProperty,
        TPropertyType.MappedStringEnumArrayOnStructArrayProperty,
        TPropertyType.MappedStringEnumArrayProperty,
        TPropertyType.MappedStringEnumProperty,
        TPropertyType.StringListProperty,
        TPropertyType.DSSObjectReferenceArrayProperty,
        TPropertyType.DSSObjectReferenceProperty:
        begin
            if ((ptype = TPropertyType.StringListProperty) and (val is TJSONObject)) then
            begin
                strs := JSON_InterpretStringArray(DSS, val as TJSONObject, TPropertyFlag.Transform_LowerCase in flags);
                SetObjStrings(obj, index, PPAnsiChar(@strs[0]), Length(strs), setterFlags);
                Exit;
            end;

            if (val is TJSONArray) then
            begin
                arrayVal := val as TJSONArray;
                ValueCount := arrayVal.Count;
                if ValueCount = 0 then
                begin
                    SetObjStrings(obj, index, NIL, 0, setterFlags);
                    Exit;
                end;
                // arrayItem := arrayVal[0];
                // if (arrayItem.JSONtype = jtString) then
                // begin
                // Array of strings
                SetLength(strs, ValueCount);
                if TPropertyFlag.Transform_LowerCase in flags then
                begin
                    for i := 0 to ValueCount - 1 do
                    begin
                        if arrayVal[i].IsNull then
                            strs[i] := ''
                        else
                            strs[i] := AnsiLowerCase(arrayVal[i].AsString)
                    end;
                end
                else
                begin
                    for i := 0 to ValueCount - 1 do
                    begin
                        strs[i] := arrayVal[i].Value;
                    end;
                end;
                SetObjStrings(obj, index, PPAnsiChar(@strs[0]), Length(strs), setterFlags);
                Exit;
                // end
                // else
                // begin
                //     if (TPropertyFlag.OnArray in flags) then
                //     begin
                //         // Array of strings
                //         arrayVal := val as TJSONArray;
                //         SetLength(ints, ValueCount);
                //         for i := 0 to ValueCount - 1 do
                //         begin
                //             ints[i] := arrayVal[i].Value;
                //         end;
                //         SetObjIntegers(obj, index, PInteger(@ints[0]), Length(ints), setterFlags);
                //         Exit;
                //     end;
                //     raise Exception.Create(_('Expected a single value, got array.'));
                // end;
            end;

            if (TPropertyFlag.OnArray in flags) or (ptype in [
                TPropertyType.StringListProperty,
                TPropertyType.BusOnStructArrayProperty,
                TPropertyType.BusesOnStructArrayProperty,
                TPropertyType.MappedStringEnumOnStructArrayProperty,
                TPropertyType.MappedStringEnumArrayOnStructArrayProperty,
                TPropertyType.MappedStringEnumArrayProperty,
                TPropertyType.DSSObjectReferenceArrayProperty
            ]) then
                raise Exception.Create(_('Expected array.'));

            raise Exception.Create(_('Something is not implemented! Ref:1988-OH'));
        end;

        TPropertyType.DoubleSymMatrixProperty,
        TPropertyType.ComplexPartSymMatrixProperty:
        begin
            // This is a specialized version for JSON matrix (array of arrays),
            // since SetObjDoubles expects a plain array.

            Norder := PInteger(PByte(obj) + PropertyOffset3[Index])^;
            arrayVal := val as TJSONArray;
            // First size check, which may allow resizing; we do resize here for matrices,
            // all the rest resize in the generic setters
            if (arrayVal.Count <> Norder) then
            begin
                if allowSetSize then
                begin
                    dssObj.SetInteger(sizingPropIndex, arrayVal.Count, setterFlags);
                    if DSS.ErrorNumber <> 0 then
                    begin
                        raise Exception.Create(Format(_('Could not resize structures to match provided matrix order (%d).'), [arrayVal.Count]));
                    end;
                    Norder := arrayVal.Count;
                end
                else
                begin
                    raise Exception.Create(Format(_('Expected a square matrix of order %d.'), [Norder]));
                end;
            end;
            if TPropertyFlag.ScaledByFunction in flags then
                scale := TPropertyScaleFunction(Pointer(PropertyOffset2[Index]))(obj, False) // False = Setter scale
            else
                scale := PropertyScale[Index];

            if (ptype = TPropertyType.ComplexPartSymMatrixProperty) then
            begin
                nmult := 2; // part of a complex matrix, double the number of elements
                mat := PCMatrix(Pointer(PByte(obj) + PropertyOffset[Index]))^;
                doublePtr := PDouble(mat.GetValuesArrayPtr(Norder));
                if TPropertyFlag.ImagPart in flags then
                    Inc(doublePtr);
            end
            else
            // if (ptype = TPropertyType.DoubleSymMatrixProperty) then
            begin
                nmult := 1; // simple real matrix
                dataPtr := PPDouble(PByte(obj) + PropertyOffset[Index]);
                doublePtr := PPDouble(dataPtr)^;
                if doublePtr = NIL then
                begin
                    ReAllocMem(dataPtr^, 0);
                    doublePtr := Allocmem(Sizeof(Double) * Norder * Norder);
                    dataPtr^ := doublePtr;
                end;
            end;

            // Count elements
            ValueCount := 0;
            for i := 0 to arrayVal.Count - 1 do
            begin
                ValueCount += arrayVal.Arrays[i].Count;
            end;

            // Second size check, including element count. 
            // No need to recheck the outer size again.
            // Allow both the full matrix or the triangle
            if (ValueCount <> (Norder * Norder)) and (ValueCount <> (Norder * (Norder + 1)) div 2) then
            begin
                raise Exception.Create(Format(
                    _('%s.%s: Invalid number of elements. Provide either the full matrix or a triangle (lower or upper).'), 
                    [TDSSObject(obj).FullName(), PropertyName[Index]]
                ));
                Exit;
            end;

            // Copy... at this point, we should be safe to copy directly. If errors
            // here are common, we could copy and restore the original matrix when
            // errors happen.
            for i := 0 to Norder - 1 do
            begin
                arrayVal2 := arrayVal.Arrays[i]; // we should be safe to do this, size already checked
                for j := 0 to arrayVal2.Count - 1 do
                begin
                    doubleVal := arrayVal2.Floats[j];
                    doublePtr[(i * Norder + j) * nmult] := doubleVal;
                    if i <> j then
                        doublePtr[(j * Norder + i) * nmult] := doubleVal;
                end;
            end;

            if scale = 1 then
                Exit;

            // Apply scale
            for i := 0 to Norder - 1 do
                for j := 0 to Norder - 1 do
                    doublePtr[(i * Norder + j) * nmult] *= scale;

            Exit;
        end;
        TPropertyType.DoubleProperty, // onArray
        TPropertyType.DoubleOnArrayProperty,
        TPropertyType.DoubleOnStructArrayProperty,
        TPropertyType.DoubleArrayProperty,
        // TPropertyType.DoubleDArrayProperty,
        TPropertyType.DoubleVArrayProperty,
        TPropertyType.DoubleArrayOnStructArrayProperty,
        TPropertyType.DoubleFArrayProperty:
        begin
            if ptype = TPropertyType.DoubleFArrayProperty then
            begin
                Norder := PropertyOffset2[Index];
            end
            else
            begin
                if TPropertyFlag.SizeIsFunction in flags then
                begin
                    Norder := TIntegerPropertyFunction(Pointer(PropertyOffset3[Index]))(obj)
                end
                else
                if ptype in [TPropertyType.DoubleOnArrayProperty, TPropertyType.DoubleOnStructArrayProperty] then
                begin
                    Norder := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;
                end
                else
                begin
                    Norder := PInteger(PByte(obj) + PropertyOffset2[Index])^;
                end;
            end;

            ValueCount := 0;
            if (val is TJSONObject) then
            begin
                // if (ptype in [TPropertyType.DoubleArrayProperty, TPropertyType.DoubleDArrayProperty]) then
                if ptype = TPropertyType.DoubleArrayProperty then
                begin
                    doubles := JSON_NumberArrayFilePath(DSS, (val as TJSONObject), Norder);
                    ValueCount := Length(doubles);
                end
                else
                begin
                    raise Exception.Create(_('Expected an array of numbers, not an object.'));
                end;
            end
            else if not val.IsNull then
            begin
                arrayVal := val as TJSONArray;
                if not ((arrayVal = NIL) or (val.IsNull)) then
                    ValueCount := arrayVal.Count;

                SetLength(doubles, ValueCount);
                for i := 0 to ValueCount - 1 do
                begin
                    doubles[i] := arrayVal.Items[i].AsFloat;
                end;
            end;
            if (TPropertyFlag.AllowNone in flags) and (val.IsNull or (ValueCount = 0)) then
            begin
                SetObjDoubles(obj, index, NIL, 0, setterFlags);
                Exit;
            end;

            //TODO: remove some checks like this since now there's logic in SetObjDoubles
            if (not allowSetSize) and (ValueCount <> Norder) then
            begin
                // if allowSetSize then
                // begin
                //     dssObj.SetInteger(sizingPropIndex, ValueCount, Norder);
                //     if DSS.ErrorNumber <> 0 then
                //     begin
                //         raise Exception.Create(Format(_('Could not resize structures to match provided array length (%d).'), [ValueCount]));
                //     end;
                //     Norder := ValueCount;
                // end
                // else
                // begin
                raise Exception.Create(Format(_('Expected an array of %d numbers (maximum length), got %d.'), [Norder, ValueCount]));
                // end;
            end;

            if TPropertyFlag.ApplyRound in flags then
            begin
                for i := 0 to ValueCount - 1 do
                begin
                    doubles[i] := Round(doubles[i]);
                end;
            end;
            SetObjDoubles(obj, index, PDouble(@doubles[0]), Length(doubles), setterFlags);
            Exit;
        end;
    end;
    Result := False;
end;

function TDSSClassHelper.GetObjPropertyValue(obj: Pointer; Index: Integer; out PropStr: String): Boolean;
var
    c: PComplex;
    otherObj: TDSSObject;
    otherObjPtr, otherObjPtr0: TDSSObjectPtr;
    scale: Double;
    stringList: TStringList;
    i, j, intVal, Norder, count: Integer;
    doublePtr: PDouble;
    integerPtr: PInteger;
    darray: PDoubleArray;
    mat: TCMatrix;
    intVals: ArrayOfInteger = NIL;
    ValueCount: Array[0..3] of Integer;
begin
    if (Index > 0) and (Index <= NumProperties) and 
       (PropertyOffset[Index] <> -1) then
    begin
        case PropertyType[Index] of
            TPropertyType.DoubleProperty,
            TPropertyType.DoubleOnArrayProperty,
            TPropertyType.DoubleOnStructArrayProperty:
                PropStr := FloatToStrEx(GetObjDouble(obj, Index));

            TPropertyType.BusProperty,
            TPropertyType.BusOnStructArrayProperty,
            TPropertyType.StringSilentROFunctionProperty,
            TPropertyType.StringEnumActionProperty,
            TPropertyType.MappedStringEnumOnStructArrayProperty,
            TPropertyType.MappedStringEnumProperty,
            TPropertyType.StringProperty,
            TPropertyType.MakeLikeProperty:
                PropStr := GetObjString(obj, Index);

            TPropertyType.IntegerOnStructArrayProperty,
            TPropertyType.MappedIntEnumProperty,
            TPropertyType.IntegerProperty:
                PropStr := IntToStr(GetObjInteger(obj, Index));

            TPropertyType.BooleanActionProperty,
            TPropertyType.BooleanProperty:
                PropStr := StrYOrN(Boolean(GetObjInteger(obj, Index) <> 0));


            TPropertyType.ComplexProperty:
            begin
                c := PComplex(PByte(obj) + PropertyOffset[Index]);
                PropStr := Format('[%g, %g]', [c.re, c.im]);
            end;

            TPropertyType.ComplexPartsProperty:
                PropStr := Format('[%g, %g]', [
                    PDouble(PByte(obj) + PropertyOffset[Index])^,
                    PDouble(PByte(obj) + PropertyOffset2[Index])^
                ]);
            
            TPropertyType.DoubleArrayProperty,
            // TPropertyType.DoubleDArrayProperty,
            TPropertyType.DoubleVArrayProperty:
            begin
                if TPropertyFlag.SizeIsFunction in PropertyFlags[Index] then
                begin
                    Norder := TIntegerPropertyFunction(Pointer(PropertyOffset3[Index]))(obj);
                end
                else
                    Norder := PInteger(PByte(obj) + PropertyOffset2[Index])^;

                if (TPropertyFlag.AllowNone in PropertyFlags[Index]) and (Norder = 0) then
                begin
                    PropStr := '[NONE]';
                    Result := true;
                    Exit;
                end;

                if TPropertyFlag.ReadByFunction in PropertyFlags[Index] then
                begin
                    ValueCount[0] := 0;
                    ValueCount[1] := 0;
                    if DSS_EXTENSIONS_ARRAY_DIMS then
                    begin
                        ValueCount[2] := 0;
                        ValueCount[3] := 0;
                    end;
                    doublePtr := NIL;
                    TDoublesPropertyFunction(Pointer(PropertyReadFunction[Index]))(obj, doublePtr, @ValueCount[0], -1);
                    PropStr := GetDSSArray(
                        ValueCount[0],
                        pDoubleArray(doublePtr),
                        PropertyScale[Index]
                    );
                    DSS_Dispose_PDouble(doublePtr);
                    Result := true;
                    Exit;
                end;

                PropStr := GetDSSArray(
                    Norder, 
                    pDoubleArray(PPDouble(PByte(obj) + PropertyOffset[Index])^),
                    PropertyScale[Index]
                );
            end;
            TPropertyType.DoubleFArrayProperty:
                PropStr := GetDSSArray(
                    PropertyOffset2[Index], 
                    pDoubleArray(PDouble(PByte(obj) + PropertyOffset[Index])),
                    PropertyScale[Index]
                );
            TPropertyType.DoubleSymMatrixProperty:
            begin
                scale := PropertyScale[Index];
                Norder := PInteger(PByte(obj) + PropertyOffset3[Index])^;
                darray := PDoubleArray(PPDouble(PByte(obj) + PropertyOffset[Index])^);
                PropStr := '(';
                if (darray <> NIL) and (Norder > 0) then
                    for i := 1 to Norder do
                    begin
                        for j := 1 to i do
                        begin
                            PropStr := PropStr + Format('%g', [darray[(i - 1) * Norder + j] / scale]) + ' ';
                        end;
                        if i < Norder then
                            PropStr := PropStr + '|';
                    end;
                PropStr := PropStr + ')';
            end;
            TPropertyType.ComplexPartSymMatrixProperty:
            begin
                if TPropertyFlag.ScaledByFunction in PropertyFlags[Index] then
                    scale := TPropertyScaleFunction(Pointer(PropertyOffset2[Index]))(obj, True) // True = Getter scale
                else
                    scale := PropertyScale[Index];

                mat := PCMatrix(Pointer(PByte(obj) + PropertyOffset[Index]))^;
                if mat = NIL then
                begin
                    PropStr := '';
                    Result := True;                    
                    Exit;
                end;
                PropStr := '[';
                if TPropertyFlag.ImagPart in PropertyFlags[Index] then
                    for i := 1 to mat.order do
                    begin
                        for j := 1 to i do
                            PropStr := PropStr + Format('%g ', [mat[i, j].im / scale]);
                        if i < mat.order then
                            PropStr := PropStr + '|';
                    end
                else
                    for i := 1 to mat.order do
                    begin
                        for j := 1 to i do
                            PropStr := PropStr + Format('%g ', [mat[i, j].re / scale]);
                        if i < mat.order then
                            PropStr := PropStr + '|';
                    end;
                PropStr := PropStr + ']';
            end;
            TPropertyType.DoubleArrayOnStructArrayProperty:
            begin
                // Number of items
                intVal := PInteger(PByte(obj) + PropertyOffset2[Index])^;

                if intVal <= 0 then
                begin
                    PropStr := '[]';
                    Result := True;
                    Exit;
                end;

                // Pointer to the first of the target fields
                doublePtr := PDouble(
                    PPByte(PByte(obj) + PropertyStructArrayOffset)^ +
                    PropertyOffset[Index]
                );

                scale := PropertyScale[Index];
                
                propStr := '[';
                for i := 1 to intVal do
                begin
                    PropStr := PropStr + Format('%g, ', [doublePtr^ / scale]);
                    doublePtr := PDouble(ptruint(doublePtr) + PropertyStructArrayStep);
                end;
                propStr := propStr + ']';
            end;

            TPropertyType.BusesOnStructArrayProperty:
            begin
                // Number of items
                intVal := PInteger(PByte(obj) + PropertyOffset[Index])^;

                if intVal <= 0 then
                begin
                    PropStr := '[]';
                    Result := True;                    
                    Exit;
                end;

                propStr := '[';
                for i := 1 to intVal do
                    PropStr := PropStr + Format('%s, ', [TDSSCktElement(obj).GetBus(i)]);

                propStr := propStr + ']';
            end;
            TPropertyType.MappedStringEnumArrayProperty:
            begin
                if (TPropertyFlag.SizeIsFunction in PropertyFlags[Index]) then
                    intVal := TIntegerPropertyFunction(Pointer(PropertyOffset3[Index]))(obj)
                else
                    intVal := PropertyOffset3[Index];

                if intVal <= 0 then
                begin
                    PropStr := '[]';
                    Result := True;
                    Exit;
                end;

                if not (TPropertyFlag.ReadByFunction in PropertyFlags[Index]) then
                    integerPtr := PPInteger(PByte(obj) + PropertyOffset[Index])^
                else
                begin
                    SetLength(intVals, intVal);
                    ValueCount[0] := intVal;
                    ValueCount[1] := intVal;
                    TIntegersPropertyFunction(PropertyReadFunction[Index])(obj, PInteger(intVals), @ValueCount[0], -1);
                    integerPtr := PInteger(intVals);
                end;

                propStr := '[';
                for i := 1 to intVal do
                begin
                    PropStr := PropStr + TDSSEnum(Pointer(PropertyOffset2[Index])).OrdinalToString(integerPtr^) + ', ';
                    Inc(integerPtr);
                end;
                propStr := propStr + ']';
                Result := True;
            end;
            TPropertyType.MappedStringEnumArrayOnStructArrayProperty:
            begin
                // Number of items
                intVal := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;

                if intVal <= 0 then
                begin
                    PropStr := '[]';
                    Result := True;
                    Exit;
                end;

                // Pointer to the first of the target fields
                integerPtr := PInteger(
                    PPByte(PByte(obj) + PropertyStructArrayOffset)^ +
                    PropertyOffset[Index]
                );

                propStr := '[';

                for i := 1 to intVal do
                begin
                    PropStr := PropStr + TDSSEnum(Pointer(PropertyOffset2[Index])).OrdinalToString(integerPtr^) + ', ';
                    integerPtr := PInteger(ptruint(integerPtr) + PropertyStructArrayStep);
                end;

                propStr := propStr + ']';
            end;

            TPropertyType.IntegerArrayProperty:
                PropStr := GetDSSArray(
                    PInteger(PByte(obj) + PropertyOffset2[Index])^, 
                    pIntegerArray(PPInteger(PByte(obj) + PropertyOffset[Index])^)
                );

            TPropertyType.DSSObjectReferenceProperty:
            begin
                otherObj := GetObjObject(obj, Index);
                if otherObj <> NIL then
                begin
                    if (PropertyOffset2[Index] = 0) or 
                        ((TDSSClass(PropertyOffset2[Index]) is TProxyClass) and 
                        TProxyClass(PropertyOffset2[Index]).FullNamesOnly)
                    then
                        PropStr := otherObj.FullName()
                    else
                        PropStr := otherObj.Name()
                end
                else
                    PropStr := '';
            end;
            TPropertyType.StringListProperty:
            begin
                if TPropertyFlag.ReadByFunction in PropertyFlags[Index] then
                    stringList := TStringListPropertyFunction(Pointer(PropertyReadFunction[Index]))(obj)
                else
                    stringList := PStringList(PByte(obj) + PropertyOffset[Index])^;

                PropStr := StringListToString(stringList);
                if TPropertyFlag.ReadByFunction in PropertyFlags[Index] then
                    stringList.Free();
            end;
            TPropertyType.DSSObjectReferenceArrayProperty:
            begin
                if TPropertyFlag.ReadByFunction in PropertyFlags[Index] then
                begin
                    raise Exception.Create(Format('JSON/%s/%s/%s: Read-by-function flag was not expected. Aborting...', [Name, TDSSObject(obj).Name(), PropertyName[Index]]));
                    Exit;
                    // ValueCount[0] := 0;
                    // ValueCount[1] := 0;
                    // if DSS_EXTENSIONS_ARRAY_DIMS then
                    // begin
                    //     ValueCount[2] := 0;
                    //     ValueCount[3] := 0;
                    // end;
                    // otherObjPtr0 := NIL;
                    // TObjRefsPropertyFunction(Pointer(PropertyReadFunction[Index]))(obj, PPointer(otherObjPtr0), @ValueCount[0], -1);
                    // otherObjPtr := otherObjPtr0;
                    // count := ValueCount[0];
                end
                else
                begin
                    // Number of items
                    count := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;
                    // Start of array
                    otherObjPtr := TDSSObjectPtrPtr((PtrUint(obj) + PtrUint(PropertyOffset[Index])))^;
                end;

                if count < 1 then
                begin
                    PropStr := '[]';
                    Result := true;
                    Exit;
                end;

                PropStr := '[';
                if Pointer(PropertyOffset2[Index]) = NIL then
                begin
                    for i := 1 to count do
                    begin
                        PropStr := PropStr + CheckForBlanks(otherObjPtr^.FullName());
                        if i <> count then
                            PropStr := PropStr + ', ';
                        Inc(otherObjPtr);
                    end;
                end
                else
                begin
                    for i := 1 to count do
                    begin
                        PropStr := PropStr + CheckForBlanks(otherObjPtr^.Name());
                        if i <> count then
                            PropStr := PropStr + ', ';
                        Inc(otherObjPtr);
                    end;
                end;
                PropStr := PropStr + ']';

                if TPropertyFlag.ReadByFunction in PropertyFlags[Index] then                
                    DSS_Dispose_PPointer(PPointer(otherObjPtr0))
            end;           
        end;
        Result := True;
    end;
    Result := False;
end;

procedure TDSSClassHelper.AddProperties_Double(props: Array of Integer; ptrs: Array of PDouble);
var
    i: Integer;
begin
    if Length(props) <> Length(ptrs) then
        raise Exception.Create('Number of properties must match number of pointers');

    for i := 0 to High(Props) do
    begin
        PropertyType[props[i]] := TPropertyType.DoubleProperty;
        PropertyOffset[props[i]] := ptrint(ptrs[i]);
    end;
end;

procedure TDSSClassHelper.AddProperties_Object(props: Array of Integer; ptrs: Array of TDSSObjectPtr; clss: Array of TDSSClass);
var
    i: Integer;
begin
    if (Length(props) <> Length(ptrs)) or (Length(props) <> Length(clss)) then
        raise Exception.Create('Number of properties must match number of pointers');

    for i := 0 to High(Props) do
    begin
        PropertyType[props[i]] := TPropertyType.DSSObjectReferenceProperty;
        PropertyOffset[props[i]] := ptrint(ptrs[i]);
        PropertyOffset2[props[i]] := ptrint(clss[i]);
    end;
end;

procedure TDSSClassHelper.SetObjObjects(ptr: Pointer;Index: Integer; Value: TDSSObjectPtr; ValueCount: Integer; setterFlags: TDSSPropertySetterFlags);
// Note: there is some duplication between this and ParseObjPropertyValue
var
    otherObjPtr, tmpValue: TDSSObjectPtr;
    i, maxCount: Integer;
    positionPtr: PInteger;
    flags: TPropertyFlags;
    obj, ovalue: TDSSObject;
begin
    obj := TDSSObject(ptr);
    flags := PropertyFlags[Index];

    if (TPropertyFlag.ConditionalReadOnly in flags) and ObjectReadOnlyFunc(obj) then
    begin
        if (DSS_EXTENSIONS_COMPAT and ord(DSSCompatFlag.PermissiveProperties)) = 0 then
        begin
            DoSimpleMsg(
                '%s.%s: This DSS property is currently read-only.',
                [obj.FullName(), PropertyName[Index]],
                2024105);
        end;
        Exit;
    end;

    if TPropertyType.DSSObjectReferenceArrayProperty <> PropertyType[Index] then
    begin
        if (PropertyArrayAlternative[Index] = 0) then
        begin
            Exit;
        end;

        Index := PropertyArrayAlternative[Index];
        if TPropertyType.DSSObjectReferenceArrayProperty <> PropertyType[Index] then
        begin
            Exit;
        end;
    end;

    if TPropertyFlag.WriteByFunction in flags then
    begin
        TWriteObjRefsPropertyFunction(PropertyWriteFunction[Index])(obj, PPointer(Value), ValueCount, setterFlags, -1);
        Exit;
    end;

    // Number of items
    maxCount := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;

    if maxCount < 1 then
    begin
        DoSimpleMsg(
            '%s.%s: No objects are expected! Check if the order of property assignments is correct.',
                [TDSSObject(obj).FullName(), PropertyName[Index]]
            , 402);
        Exit;
    end;

    // Current position
    positionPtr := NIL;
    if (PropertyStructArrayIndexOffset2 <> 0) or (PropertyStructArrayIndexOffset <> 0)  then
    begin
        if TPropertyFlag.AltIndex in flags then
            positionPtr := PInteger(PByte(obj) + PropertyStructArrayIndexOffset2)
        else
            positionPtr := PInteger(PByte(obj) + PropertyStructArrayIndexOffset);
    end;

    // Start of array
    otherObjPtr := TDSSObjectPtrPtr((PtrUint(obj) + PtrUint(PropertyOffset[Index])))^;

    // Disallow incomplete arrays
    if ValueCount <> maxCount then
    begin
        DoSimpleMsg(
            '%s.%s: The number of objects provided (%d) needs to match the expected count (%d).',
                [TDSSObject(obj).FullName(), PropertyName[Index], ValueCount, maxCount]
            , 25052310);
        Exit;
    end;

    // maxCount := Min(ValueCount, maxCount);

    // Validate items before copying
    tmpValue := Value;
    for i := 1 to ValueCount do
    begin
        ovalue := TDSSObject(tmpValue^);
        if not ValidateObjectClass(TDSSObject(obj), PropertyName[Index], TDSSClass(PtrInt(PropertyOffset2[Index])), ovalue, (TPropertyFlag.AllowNoneItem in PropertyFlags[Index])) then
            Exit;
        
        Inc(tmpValue);
    end;

    for i := 1 to maxCount do
    begin
        otherObjPtr^ := Value^;
        Inc(otherObjPtr);
        Inc(Value);
    end;

    if positionPtr <> NIL then
        positionPtr^ := maxCount;
end;

procedure TDSSClassHelper.SetObjObject(ptr: Pointer; Index: Integer; Value: TDSSObject; setterFlags: TDSSPropertySetterFlags);
var
    otherObjPtr: TDSSObjectPtr;
    flags: TPropertyFlags;
    posPtr: PInteger;
    obj: TDSSObject;
begin
    obj := TDSSObject(ptr);
    flags := PropertyFlags[Index];

    if TPropertyType.DSSObjectReferenceProperty <> PropertyType[Index] then
        Exit;

    if (TPropertyFlag.ConditionalReadOnly in flags) and ObjectReadOnlyFunc(obj) then
    begin
        if (DSS_EXTENSIONS_COMPAT and ord(DSSCompatFlag.PermissiveProperties)) = 0 then
        begin
            DoSimpleMsg(
                '%s.%s: This DSS property is currently read-only.',
                [obj.FullName(), PropertyName[Index]],
                2024105);
        end;
        Exit;
    end;

    //TODO: add type validation -- e.g. PD element for EnergyMeter
    if (TPropertyFlag.WriteByFunction in flags) then
        TWriteObjRefPropertyFunction(Pointer(PropertyWriteFunction[Index]))(obj, Value)
    else if not (TPropertyFlag.OnArray in flags) then
    begin
        otherObjPtr := TDSSObjectPtr((PtrUint(obj) + PtrUint(PropertyOffset[Index])));
        otherObjPtr^ := Value;
    end
    else // if TPropertyFlag.OnArray in flags then
    begin
        otherObjPtr := TDSSObjectPtr(PPByte(PtrUint(obj) + PropertyOffset[Index])^); // start of array
        posPtr := PInteger(PtrUint(obj) + PropertyStructArrayIndexOffset);
        inc(otherObjPtr, posPtr^ - 1);
        otherObjPtr^ := Value;
    end;
end;

procedure TDSSClassHelper.SetObjString(ptr: Pointer; Index: Integer; Value: String; setterFlags: TDSSPropertySetterFlags);
var
    stringPtr: PString;
    otherObj: TDSSObject;
    prevInt: Integer;
    flags: TPropertyFlags;
    obj: TDSSObject;
    pvalue: PAnsiChar;
begin
    obj := TDSSObject(ptr);
    flags := PropertyFlags[Index];

    if (TDSSPropertySetterFlag.Broadcast in setterFlags) then
    begin
        pvalue := PAnsiChar(Value);
        SetObjStrings(ptr, Index, @pvalue, 1, setterFlags);
        Exit;
    end;

    if (TPropertyFlag.ConditionalReadOnly in flags) and ObjectReadOnlyFunc(obj) then
    begin
        if (DSS_EXTENSIONS_COMPAT and ord(DSSCompatFlag.PermissiveProperties)) = 0 then
        begin
            DoSimpleMsg(
                '%s.%s: This DSS property is currently read-only.',
                [obj.FullName(), PropertyName[Index]],
                2024107);
        end;
        Exit;
    end;

    //TODO: if IsFilename, validate path here
    if TPropertyFlag.Transform_LowerCase in flags then
        Value := AnsiLowerCase(Value);

    case PropertyType[Index] of
        TPropertyType.DSSObjectReferenceProperty:
            ParseObjPropertyValue(obj, Index, Value, prevInt, setterFlags);

        TPropertyType.MakeLikeProperty:
        begin
            otherObj := obj.ParentClass.Find(Value);
            if otherObj = NIL then
            begin
                DoSimpleMsg('Error in %s MakeLike: "%s" not found.', [obj.ParentClass.Name, Value], 383);
                Exit;
            end;
            obj.MakeLike(otherObj);
        end;
        TPropertyType.StringProperty:
        begin
            if TPropertyFlag.WriteByFunction in flags then
                TWriteStringPropertyFunction(Pointer(PropertyWriteFunction[Index]))(obj, Value)
            else
            begin
                //TODO: if IsFilename, validate path here
                stringPtr := PString(PByte(obj) + PropertyOffset[Index]);
                stringPtr^ := Value;
            end;
        end;
        TPropertyType.BusProperty:
        begin
            if TPropertyFlag.WriteByFunction in flags then
                TWriteStringPropertyFunction(Pointer(PropertyWriteFunction[Index]))(obj, Value)
            else
            begin
                TDSSCktElement(obj).SetBus(PropertyOffset[Index], Value);
            end;
        end;
        TPropertyType.BusOnStructArrayProperty:
            TDSSCktElement(obj).SetBus(PInteger(PByte(obj) + PropertyStructArrayIndexOffset)^, Value);
        TPropertyType.StringEnumActionProperty,
        TPropertyType.MappedStringEnumProperty:
        begin
            SetObjInteger(obj, Index, TDSSEnum(Pointer(PropertyOffset2[Index])).StringToOrdinal(AnsiLowerCase(Value)), @prevInt, setterFlags);
        end;
    end;
end;

procedure TDSSClassHelper.SetObjDouble(ptr: Pointer; Index: Integer; Value: Double; setterFlags: TDSSPropertySetterFlags);
var
    flags: TPropertyFlags;
    scale: Double;
    doublePtr: PDouble;
    obj: TDSSObject;
begin
    obj := TDSSObject(ptr);
    flags := PropertyFlags[Index];
    scale := PropertyScale[Index];

    if (TDSSPropertySetterFlag.Broadcast in setterFlags) then
    begin
        DoSimpleMsg('%s.%s: "Broadcast" is not implemented for this property.', [TDSSObject(obj).FullName(), PropertyName[Index]], 202502);
        Exit;
    end;

    if (flags = []) and (PropertyType[Index] = TPropertyType.DoubleProperty) then
    begin
        // Most properties don't have any flags set, just skip the checks
        doublePtr := PDouble(PByte(obj) + PropertyOffset[Index]);
        doublePtr^ := Value * scale;
        Exit;
    end;

    if TPropertyFlag.SilentReadOnly in flags then
    begin
        if (DSS_EXTENSIONS_COMPAT and ord(DSSCompatFlag.PermissiveProperties)) = 0 then
        begin
            DoSimpleMsg(
                '%s.%s: This DSS property is read-only.',
                [obj.FullName(), PropertyName[Index]],
                2024102);
            Exit;
        end;
        Exit; // Just in case a user calls this by error, no need to do anything
    end;

    if TPropertyFlag.ScaledByFunction in flags then
        scale := TPropertyScaleFunction(Pointer(PropertyOffset2[Index]))(obj, False); // False = Setter scale

    if flags <> [] then
    begin
        if (TPropertyFlag.ReplaceZero in flags) and (Value = 0) then
        begin
            // Only replace zeros when using the compatibility flag
            if (DSS_EXTENSIONS_COMPAT and ord(DSSCompatFlag.PermissiveProperties)) <> 0 then
            begin
                Value := 1e-8;
            end;
            // Commented this code block since we decided to handle NonZero on its own
            // else
            // begin
            //     if not (TPropertyFlag.IgnoreInvalid in flags) then
            //     begin
            //         DoSimpleMsg(
            //             '%s.%s: Value cannot be zero.', 
            //             [obj.FullName(), PropertyName[Index]],
            //         2020031);
            //     end;
            //     Exit;
            // end;
        end;
        if (TPropertyFlag.GreaterThanOne in flags) and (Value <= 1) then
        begin
            if not (TPropertyFlag.IgnoreInvalid in flags) then
                DoSimpleMsg(
                    '%s.%s: Value (%g) must be greater than one.', 
                    [obj.FullName(), PropertyName[Index], Value],
                2020031);
            Exit;
        end;
        if (TPropertyFlag.NonZero in flags) and (Value = 0) then
        begin
            if not (TPropertyFlag.IgnoreInvalid in flags) then
                DoSimpleMsg(
                    '%s.%s: Value cannot be zero.', 
                    [obj.FullName(), PropertyName[Index]],
                2020031);

            Exit;
        end;
        if (TPropertyFlag.NonNegative in flags) and (Value < 0) then
        begin
            if not (TPropertyFlag.IgnoreInvalid in flags) then
                DoSimpleMsg(
                    '%s.%s: Value (%g) cannot be negative.', 
                    [obj.FullName(), PropertyName[Index], Value],
                2020032);
                
            Exit;
        end;
        if (TPropertyFlag.NonPositive in flags) and (Value > 0) then
        begin
            if not (TPropertyFlag.IgnoreInvalid in flags) then
                DoSimpleMsg(
                    '%s.%s: Value (%g) cannot be positive.', 
                    [obj.FullName(), PropertyName[Index], Value],
                2020033);
                
            Exit;
        end;
    end;

    Value := Value * scale;

    if (Value = 0) and (PropertyTrapZero[Index] <> 0) then
    begin
        // DoSimpleMsg('Zero Reactance specified for ......' + DSS.ActiveAutoTransObj.Name(), 1011201);
        Value := PropertyTrapZero[Index];
    end;

    if (Value <> 0) and (TPropertyFlag.InverseValue in flags) then
        Value := 1.0 / Value;

    if (TPropertyFlag.WriteByFunction in flags) then
        TWriteDoublePropertyFunction(Pointer(PropertyWriteFunction[Index]))(obj, Value)
    else
    case PropertyType[Index] of
        TPropertyType.DoubleProperty:
        begin
            doublePtr := PDouble(PByte(obj) + PropertyOffset[Index]);
            doublePtr^ := Value;
        end;
        TPropertyType.DoubleOnArrayProperty:
        begin
            doublePtr := PPDouble(PByte(obj) + PropertyOffset[Index])^;
            doublePtr[PInteger(PByte(obj) + PropertyOffset2[Index])^ - 1] := Value;
        end;
        TPropertyType.DoubleOnStructArrayProperty:
        begin
            doublePtr := PDouble(
                PPByte(PByte(obj) + PropertyStructArrayOffset)^ + // Pointer to the pointer array
                PropertyOffset[Index] + PtrInt(// base field
                    PropertyStructArrayStep * // step size
                    (PInteger(PByte(obj) + PropertyStructArrayIndexOffset)^ - 1) // index
                ) 
            );
            doublePtr^ := Value;
        end;
    end;
end;

procedure TDSSClassHelper.SetObjInteger(ptr: Pointer; Index: Integer; Value: Integer; prevInt: PInteger; setterFlags: TDSSPropertySetterFlags);
var
    flags: TPropertyFlags;
    integerPtr: PInteger = NIL;
    boolPtr: PLongBool;
    ptype: TPropertyType;
    obj: TDSSObject;
begin
    obj := TDSSObject(ptr);
    flags := PropertyFlags[Index];
    ptype := PropertyType[Index];

    if (TDSSPropertySetterFlag.Broadcast in setterFlags) then
    begin
        SetObjIntegers(ptr, Index, @Value, 1, setterFlags);
        Exit;
    end;

    if (TPropertyFlag.ConditionalReadOnly in flags) and ObjectReadOnlyFunc(obj) then
    begin
        if (DSS_EXTENSIONS_COMPAT and ord(DSSCompatFlag.PermissiveProperties)) = 0 then
        begin
            DoSimpleMsg(
                '%s.%s: This DSS property is currently read-only.',
                [obj.FullName(), PropertyName[Index]],
                2024105);
        end;
        Exit;
    end;

    if ptype in [TPropertyType.BooleanProperty, TPropertyType.BooleanActionProperty] then
    begin
        Value := Integer(LongBool(value <> 0));
    end;

    if flags = [] then
    begin
        // Most properties don't have any flags set, just skip the checks
        if ptype = TPropertyType.BooleanProperty then
        begin
            boolPtr := PLongBool(PByte(obj) + PropertyOffset[Index]);
            if prevInt <> NIL then
                prevInt^ := Integer(boolPtr^);
            boolPtr^ := Value <> 0;
            Exit;
        end
        else 
        if ptype in [TPropertyType.IntegerProperty, TPropertyType.MappedIntEnumProperty, TPropertyType.MappedStringEnumProperty] then
        begin
            integerPtr := PInteger(PByte(obj) + PropertyOffset[Index]);
            if prevInt <> NIL then
                prevInt^ := integerPtr^;
            integerPtr^ := Value;
            Exit;
        end;
    end;
    if (TPropertyFlag.IntegerStructIndex in flags) and ((Value < 1) or (Value > PInteger(PByte(obj) + PropertyStructArrayCountOffset)^)) then
    begin
        if not (TPropertyFlag.IgnoreInvalid in flags) then
            DoSimpleMsg(
                '%s.%s: Invalid value (%d).', 
                [TDSSObject(obj).FullName(), PropertyName[Index], Value],
            2020031);

        Exit;
    end;
    if (TPropertyFlag.GreaterThanOne in flags) and (Value <= 1) then
    begin
        if not (TPropertyFlag.IgnoreInvalid in flags) then
            DoSimpleMsg(
                '%s.%s: Value (%d) must be greater than one.', 
                [TDSSObject(obj).FullName(), PropertyName[Index], Value],
            2020031);

        Exit;
    end;
    if (TPropertyFlag.NonZero in flags) and (Value = 0) then
    begin
        if not (TPropertyFlag.IgnoreInvalid in flags) then
            DoSimpleMsg(
                '%s.%s: Value cannot be zero.', 
                [TDSSObject(obj).FullName(), PropertyName[Index]],
            2020031);

        Exit;
    end;
    if (TPropertyFlag.NonNegative in flags) and (Value < 0) then
    begin
        if not (TPropertyFlag.IgnoreInvalid in flags) then
            DoSimpleMsg(
                '%s.%s: Value (%d) cannot be negative.', 
                [TDSSObject(obj).FullName(), PropertyName[Index], Value],
            2020032);
            
        Exit;
    end;
    if (TPropertyFlag.NonPositive in flags) and (Value > 0) then
    begin
        if not (TPropertyFlag.IgnoreInvalid in flags) then
            DoSimpleMsg(
                '%s.%s: Value (%d) cannot be positive.', 
                [TDSSObject(obj).FullName(), PropertyName[Index], Value],
            2020033);
            
        Exit;
    end;
    if TPropertyFlag.ValueOffset in flags then
        Value := Value + Round(PropertyValueOffset[Index]);

    case ptype of
        TPropertyType.BooleanActionProperty:
        begin
            if Value <> 0 then
                TActionProcedure(PropertyOffset[Index])(obj);
            Exit;
        end;
        TPropertyType.IntegerOnStructArrayProperty:
        begin
            integerPtr := PInteger(
                PPByte(PByte(obj) + PropertyStructArrayOffset)^ + // Pointer to the pointer array
                PropertyOffset[Index] + PtrInt(// base field
                    PropertyStructArrayStep * // step size
                    (PInteger(PByte(obj) + PropertyStructArrayIndexOffset)^ - 1) // index
                ) 
            );
        end;
        TPropertyType.MappedStringEnumOnStructArrayProperty:
        begin
            integerPtr := PInteger(
                PPByte(PByte(obj) + PropertyStructArrayOffset)^ + // Pointer to the pointer array
                PropertyOffset[Index] + PtrInt(// base field
                    PropertyStructArrayStep * // step size
                    (PInteger(PByte(obj) + PropertyStructArrayIndexOffset)^ - 1) // index
                ) 
            );
        end;
        TPropertyType.MappedIntEnumProperty:
        begin
            integerPtr := PInteger(PByte(obj) + PropertyOffset[Index]);
        end;
        TPropertyType.MappedStringEnumProperty:
        begin
            if TPropertyFlag.OnArray in flags then
            begin
                integerPtr := PPInteger(PByte(obj) + PropertyOffset[Index])^;
                Inc(integerPtr, PInteger(PByte(obj) + PropertyStructArrayIndexOffset)^ - 1);
            end
            else
                integerPtr := PInteger(PByte(obj) + PropertyOffset[Index]);
        end;
        TPropertyType.StringEnumActionProperty:
        begin
            TEnumActionProcedure(PropertyOffset[Index])(obj, Value);
            Exit;
        end;
        TPropertyType.BooleanProperty:
        begin
            if TPropertyFlag.WriteByFunction in flags then
            begin
                TWriteBooleanPropertyFunction(Pointer(PropertyWriteFunction[Index]))(obj, Value <> 0);
                Exit;
            end;
            boolPtr := PLongBool(PByte(obj) + PropertyOffset[Index]);
            if prevInt <> NIL then
                prevInt^ := Integer(boolPtr^);
            boolPtr^ := Value <> 0;
            Exit;
        end;
        TPropertyType.IntegerProperty:
        begin
            if not (TPropertyFlag.ReadByFunction in flags) then
            begin
                integerPtr := PInteger(PByte(obj) + PropertyOffset[Index]);
            end;
            if not (TPropertyFlag.WriteByFunction in flags) then
            begin
                if prevInt <> NIL then
                    prevInt^ := integerPtr^;
                integerPtr^ := Value;
                Exit;
            end;
        end;
    else
        //TODO: error?
        Exit;
    end;

    if (prevInt <> NIL) and (integerPtr <> NIL) then
        prevInt^ := integerPtr^;
    
    if (TPropertyFlag.WriteByFunction in flags) then
        TWriteIntegerPropertyFunction(Pointer(PropertyWriteFunction[Index]))(obj, Value)
    else
        integerPtr^ := Value;
end;

function TDSSObjectHelper.GetCircuit(): TDSSCircuit;
begin
    Result := DSS.ActiveCircuit;
end;

function TDSSObjectHelper.AdjustInputFilePath(const Value: String): String;
begin
    Result := Utilities.AdjustInputFilePath(DSS, Value)
end;

function TDSSObjectHelper.ParsePropertyValue(Index: Integer; Value: String; setterFlags: TDSSPropertySetterFlags): Boolean;
var
    prevInt: Integer;
    singleEdit: Boolean;
begin
    singleEdit := not (Flg.EditingActive in Flags);
    if singleEdit then
        BeginEdit(True);
    ParentClass.ParseObjPropertyValue(self, Index, Value, prevInt, setterFlags);
    Result := (DSS.ErrorNumber = 0);
    if Result then
    begin
        SetAsNextSeq(Index);
        PropertySideEffects(Index, prevInt, setterFlags);
    end;
    if singleEdit then
        EndEdit(1);
end;

function TDSSObjectHelper.SetDouble(Index: Integer; Value: Double; setterFlags: TDSSPropertySetterFlags): Boolean;
var
    singleEdit: Boolean;
begin
    singleEdit := not (Flg.EditingActive in Flags);
    if singleEdit then
        BeginEdit(True);
    ParentClass.SetObjDouble(self, Index, Value, setterFlags);
    Result := (DSS.ErrorNumber = 0);
    if Result then
    begin
        SetAsNextSeq(Index);
        PropertySideEffects(Index, 0, setterFlags);
    end;
    if singleEdit then
        EndEdit(1);
end;

function TDSSObjectHelper.SetString(Index: Integer; Value: String; setterFlags: TDSSPropertySetterFlags): Boolean;
var
    singleEdit: Boolean;
begin
    singleEdit := not (Flg.EditingActive in Flags);
    if singleEdit then
        BeginEdit(True);

    ParentClass.SetObjString(self, Index, Value, setterFlags);

    Result := (DSS.ErrorNumber = 0);
    if Result then
    begin
        if not (ParentClass.PropertyType[Index] in [TPropertyType.StringEnumActionProperty, TPropertyType.BooleanActionProperty]) then
            SetAsNextSeq(Index);

        PropertySideEffects(Index, 0, setterFlags);
    end;
    if singleEdit then
        EndEdit(1);
end;

function TDSSObjectHelper.SetInteger(Index: Integer; Value: Integer; setterFlags: TDSSPropertySetterFlags): Boolean;
var
    prevInt: Integer;
    singleEdit: Boolean;
begin
    singleEdit := not (Flg.EditingActive in Flags);
    if singleEdit then
        BeginEdit(True);

    ParentClass.SetObjInteger(self, Index, Value, @prevInt, setterFlags);

    Result := (DSS.ErrorNumber = 0);
    if Result then
    begin
        if not (ParentClass.PropertyType[Index] in [TPropertyType.StringEnumActionProperty, TPropertyType.BooleanActionProperty]) then
            SetAsNextSeq(Index);

        PropertySideEffects(Index, prevInt, setterFlags);
    end;
    if singleEdit then
        EndEdit(1);
end;

function TDSSObjectHelper.SetObject(Index: Integer; Value: TDSSObject; setterFlags: TDSSPropertySetterFlags): Boolean;
var
    singleEdit: Boolean;
begin
    singleEdit := not (Flg.EditingActive in Flags);
    if singleEdit then
        BeginEdit(True);

    ParentClass.SetObjObject(self, Index, Value, setterFlags);

    Result := (DSS.ErrorNumber = 0);
    if Result then
    begin
        SetAsNextSeq(Index);
        PropertySideEffects(Index, 0, setterFlags);
    end;
    if singleEdit then
        EndEdit(1);
end;

function TDSSObjectHelper.SetObjects(Index: Integer; Value: ArrayOfDSSObject; setterFlags: TDSSPropertySetterFlags): Boolean;
begin
    Result := SetObjects(Index, @Value[0], Length(Value), setterFlags);
end;

function TDSSObjectHelper.SetObjects(Index: Integer; Value: TDSSObjectPtr; ValueCount: Integer; setterFlags: TDSSPropertySetterFlags): Boolean;
var
    singleEdit: Boolean;
begin
    singleEdit := not (Flg.EditingActive in Flags);
    if singleEdit then
        BeginEdit(True);

    ParentClass.SetObjObjects(self, Index, Value, ValueCount, setterFlags);

    Result := (DSS.ErrorNumber = 0);
    if Result then
    begin
        SetAsNextSeq(Index);
        PropertySideEffects(Index, 0, setterFlags);
    end;
    if singleEdit then
        EndEdit(1);
end;

function TDSSObjectHelper.SetIntegers(Index: Integer; Value: ArrayOfInteger; setterFlags: TDSSPropertySetterFlags): Boolean;
begin
    Result := SetIntegers(Index, @Value[0], Length(Value), setterFlags);
end;

function TDSSObjectHelper.SetIntegers(Index: Integer; Value: PInteger; ValueCount: Integer; setterFlags: TDSSPropertySetterFlags): Boolean;
var
    singleEdit: Boolean;
begin
    singleEdit := not (Flg.EditingActive in Flags);
    if singleEdit then
        BeginEdit(True);

    ParentClass.SetObjIntegers(self, Index, Value, ValueCount, setterFlags);

    Result := (DSS.ErrorNumber = 0);
    if Result then
    begin
        SetAsNextSeq(Index);
        PropertySideEffects(Index, 0, setterFlags);
    end;
    if singleEdit then
        EndEdit(1);
end;

function TDSSObjectHelper.SetDoubles(Index: Integer; Value: ArrayOfDouble; setterFlags: TDSSPropertySetterFlags): Boolean;
begin
    Result := SetDoubles(Index, @Value[0], Length(Value), setterFlags);
end;

function TDSSObjectHelper.SetDoubles(Index: Integer; Value: PDouble; ValueCount: Integer; setterFlags: TDSSPropertySetterFlags): Boolean;
var
    singleEdit: Boolean;
begin
    singleEdit := not (Flg.EditingActive in Flags);
    if singleEdit then
        BeginEdit(True);

    ParentClass.SetObjDoubles(self, Index, Value, ValueCount, setterFlags);

    Result := (DSS.ErrorNumber = 0);
    if Result then
    begin
        SetAsNextSeq(Index);
        PropertySideEffects(Index, 0, setterFlags);
    end;
    if singleEdit then
        EndEdit(1);
end;

function TDSSObjectHelper.SetStrings(Index: Integer; Value: ArrayOfString; setterFlags: TDSSPropertySetterFlags): Boolean;
var
    ValuePChar: Array of PChar = NIL;
    i: Integer;
    singleEdit: Boolean;
begin
    singleEdit := not (Flg.EditingActive in Flags);
    if singleEdit then
        BeginEdit(True);
    Setlength(ValuePChar, Length(Value));
    for i := 0 to High(Value) do
        ValuePChar[i] := PChar(Value[i]);

    ParentClass.SetObjStrings(self, Index, @ValuePChar[0], Length(Value), setterFlags);

    Result := (DSS.ErrorNumber = 0);
    if Result then
    begin
        SetAsNextSeq(Index);
        PropertySideEffects(Index, 0, setterFlags);
    end;
    if singleEdit then
        EndEdit(1);
end;

function TDSSObjectHelper.SetStrings(Index: Integer; Value: PPAnsiChar; ValueCount: Integer; setterFlags: TDSSPropertySetterFlags): Boolean; overload;
var
    singleEdit: Boolean;
begin
    singleEdit := not (Flg.EditingActive in Flags);
    if singleEdit then
        BeginEdit(True);
    ParentClass.SetObjStrings(self, Index, Value, ValueCount, setterFlags);
    Result := (DSS.ErrorNumber = 0);
    if Result then
    begin
        SetAsNextSeq(Index);
        PropertySideEffects(Index, 0, setterFlags);
    end;
    if singleEdit then
        EndEdit(1);
end;

procedure TDSSObjectHelper.BeginEdit(Activate: Boolean);
begin
    ParentClass.BeginEdit(self, Activate);
end;

procedure TDSSObjectHelper.EndEdit(NumChanges: Integer);
begin
    ParentClass.EndEdit(self, NumChanges);
end;

function TDSSObjectHelper.GetDouble(Index: Integer): Double;
begin
    Result := ParentClass.GetObjDouble(self, Index);
end;

function TDSSObjectHelper.GetInteger(Index: Integer): Integer;
begin
    Result := ParentClass.GetObjInteger(self, Index);
end;

function TDSSObjectHelper.GetString(Index: Integer): String;
begin
    Result := ParentClass.GetObjString(self, Index);
end;

function TDSSObjectHelper.GetObject(Index: Integer): TDSSObject;
begin
    Result := ParentClass.GetObjObject(self, Index);
end;

function TDSSObjectHelper.GetDoubleArrayElement(Index: Integer; ElementIndex: Integer): Double;
begin
    Result := ParentClass.GetObjDoubleArrayElement(self, Index, ElementIndex);
end;

function TDSSObjectHelper.GetIntegerArrayElement(Index: Integer; ElementIndex: Integer): Integer;
begin
    Result := ParentClass.GetObjIntegerArrayElement(self, Index, ElementIndex);
end;

function TDSSObjectHelper.GetStringArrayElement(Index: Integer; ElementIndex: Integer): String;
begin
    Result := ParentClass.GetObjStringArrayElement(self, Index, ElementIndex);
end;

function TDSSObjectHelper.GetObjectArrayElement(Index: Integer; ElementIndex: Integer): TDSSObject;
begin
    Result := ParentClass.GetObjObjectArrayElement(self, Index, ElementIndex);
end;

function TDSSObjectHelper.SetDoubleArrayElement(Index: Integer; ElementIndex: Integer; Value: Double; setterFlags: TDSSPropertySetterFlags): Boolean;
var
    singleEdit: Boolean;
begin
    singleEdit := not (Flg.EditingActive in Flags);
    Include(setterFlags, TDSSPropertySetterFlag.SingleElement);
    if singleEdit then
        BeginEdit(True);

    ParentClass.SetObjDoubleArrayElement(self, Index, ElementIndex, Value, setterFlags);

    Result := (DSS.ErrorNumber = 0);
    if Result then
    begin
        SetAsNextSeq(Index);
        PropertySideEffects(Index, ElementIndex, setterFlags);
    end;
    if singleEdit then
        EndEdit(1);
end;

function TDSSObjectHelper.SetIntegerArrayElement(Index: Integer; ElementIndex: Integer; Value: Integer; setterFlags: TDSSPropertySetterFlags): Boolean;
var
    singleEdit: Boolean;
begin
    singleEdit := not (Flg.EditingActive in Flags);
    Include(setterFlags, TDSSPropertySetterFlag.SingleElement);
    if singleEdit then
        BeginEdit(True);

    ParentClass.SetObjIntegerArrayElement(self, Index, ElementIndex, Value, setterFlags);

    Result := (DSS.ErrorNumber = 0);
    if Result then
    begin
        SetAsNextSeq(Index);
        PropertySideEffects(Index, ElementIndex, setterFlags);
    end;
    if singleEdit then
        EndEdit(1);
end;

function TDSSObjectHelper.SetStringArrayElement(Index: Integer; ElementIndex: Integer; Value: String; setterFlags: TDSSPropertySetterFlags): Boolean;
var
    singleEdit: Boolean;
begin
    singleEdit := not (Flg.EditingActive in Flags);
    Include(setterFlags, TDSSPropertySetterFlag.SingleElement);
    if singleEdit then
        BeginEdit(True);

    ParentClass.SetObjStringArrayElement(self, Index, ElementIndex, Value, setterFlags);

    Result := (DSS.ErrorNumber = 0);
    if Result then
    begin
        SetAsNextSeq(Index);
        PropertySideEffects(Index, ElementIndex, setterFlags);
    end;
    if singleEdit then
        EndEdit(1);
end;

function TDSSObjectHelper.SetObjectArrayElement(Index: Integer; ElementIndex: Integer; Value: TDSSObject; setterFlags: TDSSPropertySetterFlags): Boolean;
var
    singleEdit: Boolean;
begin
    singleEdit := not (Flg.EditingActive in Flags);
    Include(setterFlags, TDSSPropertySetterFlag.SingleElement);
    if singleEdit then
        BeginEdit(True);

    ParentClass.SetObjObjectArrayElement(self, Index, ElementIndex, Value, setterFlags);

    Result := (DSS.ErrorNumber = 0);
    if Result then
    begin
        SetAsNextSeq(Index);
        PropertySideEffects(Index, ElementIndex, setterFlags);
    end;
    if singleEdit then
        EndEdit(1);
end;

procedure TDSSObjectHelper.GetDoubles(Index: Integer; var ResultPtr: PDouble; ResultCount: PAPISize);
begin
    ParentClass.GetObjDoubles(self, Index, ResultPtr, ResultCount);
end;

function TDSSObjectHelper.GetComplex(Index: Integer): Complex;
var
    resultPtr: PDouble = NIL;
    resultCount: Array[0..3] of TAPISize;
begin
    resultCount[0] := 0;
    resultCount[1] := 0;
    resultCount[2] := 0;
    resultCount[3] := 0;
    GetDoubles(Index, resultPtr, PAPISize(@resultCount));
    if resultCount[0] <> 2 then
    begin
        Result := NaN;
    end
    else
    begin
        Result := PComplex(resultPtr)^;
    end;
    DSS_Dispose_PDouble(resultPtr);
end;

procedure TDSSObjectHelper.GetIntegers(Index: Integer; var ResultPtr: PInteger; ResultCount: PAPISize);
begin
    ParentClass.GetObjIntegers(self, Index, ResultPtr, ResultCount);
end;

procedure TDSSObjectHelper.GetStrings(Index: Integer; var ResultPtr: PPAnsiChar; ResultCount: PAPISize);
begin
    ParentClass.GetObjStrings(self, Index, ResultPtr, ResultCount);
end;

procedure TDSSObjectHelper.GetObjects(Index: Integer; var ResultPtr: PPointer; ResultCount: PAPISize);
begin
    ParentClass.GetObjObjects(self, Index, ResultPtr, ResultCount);
end;

function TDSSObjectHelper.PrpSpecified(idx: Integer): Boolean; inline;
begin
    Result := PrpSequence[idx] <> 0;
end;

procedure TDSSClassHelper.SetObjIntegers(ptr: Pointer; Index: Integer; Value: PInteger; ValueCount: Integer; setterFlags: TDSSPropertySetterFlags);
var
    i, sizingPropIndex, maxSize, step, ivalue: Integer;
    integerPtr, positionPtr, sizePtr: PInteger;
    dataPtr: PPInteger;
    flags: TPropertyFlags;
    obj: TDSSObject;
    valuePtrIncr: Integer = 1;
    intVals: ArrayOfInteger = NIL;

    function checkSize(): Boolean;
    begin
        Result := false;

        if (TDSSPropertySetterFlag.Broadcast in setterFlags) then
        begin
            Result := true;
            Exit;
        end;

        if ((TPropertyFlag.ArrayMaxSize in flags) and (maxSize >= ValueCount)) or // Allow fewer elements for some properties
            ((not (TPropertyFlag.ArrayMaxSize in flags)) and (maxSize <> ValueCount)) then 
        begin
            if TSetterFlag.ImplicitSizes in setterFlags then
            begin
                sizingPropIndex := PropertySizingPropertyIndex[Index];
                if (sizingPropIndex > 0) and 
                    // Disallow overwriting the size with different properties
                    (not obj.PrpSpecified(sizingPropIndex)) and 
                    // Only allow resizing if no explicit sizing property is actually exposed
                    ((TPropertyFlag.SuppressJSON in PropertyFlags[sizingPropIndex])) then
                begin
                    // Resize!
                    if obj.SetInteger(sizingPropIndex, ValueCount - Round(PropertyValueOffset[sizingPropIndex]), setterFlags) and (DSS.ErrorNumber = 0) then
                    begin
                        // If successful, retry from the start, since the pointer may have changed
                        Exclude(setterFlags, TSetterFlag.ImplicitSizes);
                        SetObjIntegers(ptr, Index, Value, ValueCount, setterFlags);
                        Exit;
                    end;
                end;
            end;
            if maxSize <> ValueCount then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid number of elements. Expected %d elements, got %d.', 
                    [TDSSObject(obj).FullName(), PropertyName[Index], maxSize, ValueCount],
                20200421);
                Exit;
            end;
        end;
        Result := true;
    end;

begin
    if (PropertyArrayAlternative[Index] <> 0) then
    begin
        Index := PropertyArrayAlternative[Index];
    end;
    obj := TDSSObject(ptr);
    flags := PropertyFlags[Index];

    if (not (TPropertyFlag.AllowBroadcast in flags)) and (TDSSPropertySetterFlag.Broadcast in setterFlags) then
    begin
        DoSimpleMsg('%s.%s: "Broadcast" is not implemented for this property.', [TDSSObject(obj).FullName(), PropertyName[Index]], 202503);
        Exit;
    end;

    if (TPropertyFlag.ConditionalReadOnly in flags) and ObjectReadOnlyFunc(obj) then
    begin
        if (DSS_EXTENSIONS_COMPAT and ord(DSSCompatFlag.PermissiveProperties)) = 0 then
        begin
            DoSimpleMsg(
                '%s.%s: This DSS property is currently read-only.',
                [obj.FullName(), PropertyName[Index]],
                2024105);
        end;
        Exit;
    end;

    if (TDSSPropertySetterFlag.Broadcast in setterFlags) then
    begin
        if ValueCount <> 1 then
        begin
            Exclude(setterFlags, TDSSPropertySetterFlag.Broadcast);
        end
        else
        begin
            valuePtrIncr := 0;
        end;
    end;

    case PropertyType[Index] of
        TPropertyType.IntegerArrayProperty:
        begin
            sizePtr := PInteger(PByte(obj) + PropertyOffset2[Index]);
            dataPtr := PPInteger(PByte(obj) + PropertyOffset[Index]);
            maxSize := sizePtr^;
            if not checkSize() then
                Exit;
                
            if dataPtr^ = NIL then
            begin
                // If not initialized, allocate here.
                // Note that this should not be used with dynamic arrays
                ReAllocmem(dataPtr^, Sizeof(Integer) * maxSize);
            end;
            integerPtr := dataPtr^;
            if (valuePtrIncr <> 0) then
            begin
                Move(Value^, integerPtr^, SizeOf(Integer) * ValueCount);
                Exit;
            end;
            // Broadcast needs a loop (**could broadcast*)
            for i := 1 to maxSize do
            begin
                integerPtr^ := Value^;
                Inc(integerPtr);
            end;
        end;
        TPropertyType.MappedStringEnumArrayProperty:
        begin
            if (TPropertyFlag.SizeIsFunction in flags) then
                maxSize := TIntegerPropertyFunction(Pointer(PropertyOffset3[Index]))(obj)
            else
                maxSize := PropertyOffset3[Index];

            if not checkSize() then
                Exit;

            // Validate items before copying
            for i := 1 to ValueCount do
            begin
                ivalue := Value[i - 1];
                if not TDSSEnum(Pointer(PropertyOffset2[Index])).IsOrdinalValid(ivalue) then
                begin
                    DoSimpleMsg(
                        '%s.%s: Invalid ordinal (%d) for enumeration (%s).', 
                        [TDSSObject(obj).FullName(), PropertyName[Index], ivalue, TDSSEnum(Pointer(PropertyOffset2[Index])).Name],
                    25052311);
                    Exit;
                end;
            end;
            if not (TPropertyFlag.WriteByFunction in flags) then
                integerPtr := PPInteger(PByte(obj) + PropertyOffset[Index])^
            else
            begin
                SetLength(intVals, maxSize);
                integerPtr := PInteger(intVals);
            end;
                        
            if (valuePtrIncr <> 0) then
            begin
                Move(Value^, integerPtr^, SizeOf(Integer) * ValueCount);
                if (TPropertyFlag.WriteByFunction in flags) then
                begin
                    TWriteIntegersPropertyFunction(PropertyWriteFunction[Index])(obj, PInteger(intVals), Length(intVals), -1);
                end;
                Exit;
            end;
            // Broadcast needs a loop (**could broadcast*)
            for i := 1 to maxSize do
            begin
                integerPtr^ := Value^;
                Inc(integerPtr);
            end;
            if (TPropertyFlag.WriteByFunction in flags) then
            begin
                TWriteIntegersPropertyFunction(PropertyWriteFunction[Index])(obj, PInteger(intVals), Length(intVals), -1);
            end;
        end;
        TPropertyType.MappedStringEnumArrayOnStructArrayProperty:
        begin
            // Number of items
            maxSize := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;

            if not checkSize() then
                Exit;

            // Current position
            positionPtr := PInteger(PByte(obj) + PropertyStructArrayIndexOffset);

            // Pointer to the first of the target fields
            integerPtr := PInteger(PPByte(PByte(obj) + PropertyStructArrayOffset)^ + PropertyOffset[Index]);

            // Validate items before copying
            for i := 1 to ValueCount do
            begin
                ivalue := Value[i - 1];
                if not TDSSEnum(Pointer(PropertyOffset2[Index])).IsOrdinalValid(ivalue) then
                begin
                    DoSimpleMsg(
                        '%s.%s: Invalid ordinal (%d) for enumeration (%s).', 
                        [TDSSObject(obj).FullName(), PropertyName[Index], ivalue, TDSSEnum(Pointer(PropertyOffset2[Index])).Name],
                    25052312);
                    Exit;
                end;
            end;

            for i := 1 to maxSize do
            begin
                integerPtr^ := Value^;
                // Move to the next position
                integerPtr := PInteger(ptruint(integerPtr) + PropertyStructArrayStep);
                Inc(Value, valuePtrIncr); // **could broadcast**
            end;

            positionPtr^ := maxSize; // match the effective behavior of the original code
        end;
        TPropertyType.MappedStringEnumProperty, // shortcut
        TPropertyType.IntegerOnStructArrayProperty, // shortcut
        TPropertyType.MappedStringEnumOnStructArrayProperty: // shortcut
        begin
            if (PropertyType[Index] = TPropertyType.MappedStringEnumProperty) and not (TPropertyFlag.OnArray in PropertyFlags[Index]) then
                Exit;

            // Number of items
            maxSize := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;

            if not checkSize() then
                Exit;

            if (PropertyType[Index] = TPropertyType.MappedStringEnumProperty) and (TPropertyFlag.OnArray in PropertyFlags[Index]) then
            begin
                step := SizeOf(Integer);
                integerPtr := PInteger(PPByte(PByte(obj) + PropertyOffset[Index])^);
            end
            else
            begin
                step := PropertyStructArrayStep;
                integerPtr := PInteger(
                    PPByte(PByte(obj) + PropertyStructArrayOffset)^ +
                    PropertyOffset[Index]
                );
            end;

            // Validate enum items before copying
            if TPropertyType.IntegerOnStructArrayProperty <> PropertyType[Index] then
            begin
                for i := 1 to ValueCount do
                begin
                    ivalue := Value[i - 1];
                    if not TDSSEnum(Pointer(PropertyOffset2[Index])).IsOrdinalValid(ivalue) then
                    begin
                        DoSimpleMsg(
                            '%s.%s: Invalid ordinal (%d) for enumeration (%s).', 
                            [TDSSObject(obj).FullName(), PropertyName[Index], ivalue, TDSSEnum(Pointer(PropertyOffset2[Index])).Name],
                        25052313);
                        Exit;
                    end;
                end;
            end;

            for i := 1 to maxSize do
            begin
                integerPtr^ := Value^;
                // Move to the next position
                integerPtr := PInteger(ptruint(integerPtr) + step);
                Inc(Value, valuePtrIncr); // **could broadcast**
            end;
        end;
    end;
end;

procedure TDSSClassHelper.SetObjDoubles(ptr: Pointer; Index: Integer; Value: PDouble; ValueCount: Integer; setterFlags: TDSSPropertySetterFlags);
var
    i, j, sizingPropIndex, currentSize, maxSize, Norder, intVal, step: Integer;
    positionPtr, sizePtr: PInteger;
    scale: Double;
    doublePtr: PDouble;
    dataPtr: PPDouble = NIL;
    complexPtr: PComplex;
    ptype: TPropertyType;
    flags: TPropertyFlags;
    doubleVals: Array of Double = NIL;
    mat: TCMatrix;
    obj: TDSSObject;

    function checkSize(): Boolean;
    begin
        Result := false;

        if ((TPropertyFlag.ArrayMaxSize in flags) and ((maxSize >= ValueCount) and (currentSize <> ValueCount))) or // Allow fewer elements for some properties
            ((not (TPropertyFlag.ArrayMaxSize in flags)) and (maxSize <> ValueCount)) then 
        begin
            if TSetterFlag.ImplicitSizes in setterFlags then
            begin
                sizingPropIndex := PropertySizingPropertyIndex[Index];
                if (sizingPropIndex > 0) and 
                    // Disallow overwriting the size with different properties
                    (not obj.PrpSpecified(sizingPropIndex)) and 
                    // Only allow resizing if no explicit sizing property is actually exposed
                    ((TPropertyFlag.SuppressJSON in PropertyFlags[sizingPropIndex])) then
                begin
                    // Resize!
                    if obj.SetInteger(sizingPropIndex, ValueCount - Round(PropertyValueOffset[sizingPropIndex]), setterFlags) and (DSS.ErrorNumber = 0) then
                    begin
                        // If successful, retry from the start, since the pointer may have changed
                        Exclude(setterFlags, TSetterFlag.ImplicitSizes);
                        SetObjDoubles(ptr, Index, Value, ValueCount, setterFlags);
                        Exit;
                    end;
                end;
            end;
            if maxSize <> ValueCount then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid number of elements. Expected %d elements, got %d.', 
                    [TDSSObject(obj).FullName(), PropertyName[Index], maxSize, ValueCount],
                20200425);
                Exit;
            end;
        end;
        Result := true;
    end;    
begin
    if (PropertyArrayAlternative[Index] <> 0) then
    begin
        Index := PropertyArrayAlternative[Index];
    end;
    obj := TDSSObject(ptr);
    ptype := PropertyType[Index];
    flags := PropertyFlags[Index];

    if (TPropertyFlag.ConditionalReadOnly in flags) and ObjectReadOnlyFunc(obj) then
    begin
        if (DSS_EXTENSIONS_COMPAT and ord(DSSCompatFlag.PermissiveProperties)) = 0 then
        begin
            DoSimpleMsg(
                '%s.%s: This DSS property is currently read-only.',
                [obj.FullName(), PropertyName[Index]],
                2024105);
        end;
        Exit;
    end;

    case ptype of
        TPropertyType.ComplexProperty:
            if ValueCount = 2 then
            begin
                complexPtr := PComplex(PByte(obj) + PropertyOffset[Index]);
                complexPtr^ := PComplex(Value)^;
            end
            else
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid number of elements. Provide a complex number (pair of two float64 values).', 
                    [TDSSObject(obj).FullName(), PropertyName[Index]],
                2020040);
                Exit;
            end;
        TPropertyType.ComplexPartsProperty:
            if ValueCount = 2 then
            begin
                doublePtr := PDouble(PByte(obj) + PropertyOffset[Index]);
                doublePtr^ := Value^;
                doublePtr := PDouble(PByte(obj) + PropertyOffset2[Index]);
                Inc(Value);
                doublePtr^ := Value^;
            end
            else
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid number of elements. Provide a complex number (pair of two float64 values).', 
                    [TDSSObject(obj).FullName(), PropertyName[Index]],
                2020039);
                Exit;
            end;
        TPropertyType.DoubleSymMatrixProperty:
        begin
            scale := PropertyScale[Index];
            Norder := PInteger(PByte(obj) + PropertyOffset3[Index])^; // e.g. Fnphases
            dataPtr := PPDouble(PByte(obj) + PropertyOffset[Index]);
            
            // Allow both the full matrix or the triangle
            // NOTE: we cannot allow resizing here since the values are ambiguous,
            // e.g. 6*6 (full matrix of order 6) = 36 = 8*(8+1)/2 (triangular matrix of order 8)
            if (ValueCount <> (Norder * Norder)) and (ValueCount <> (Norder * (Norder + 1)) div 2) then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid number of elements. Provide either the full matrix or the lower triangle.', 
                    [TDSSObject(obj).FullName(), PropertyName[Index]],
                2020036);
                Exit;
            end;

            doublePtr := PPDouble(dataPtr)^;
            if doublePtr = NIL then
            begin
                ReAllocMem(dataPtr^, 0);
                doublePtr := Allocmem(Sizeof(Double) * Norder * Norder);
                dataPtr^ := doublePtr;
            end;

            if ValueCount = (Norder * Norder) then
                Move(Value^, doublePtr^, ValueCount * SizeOf(Double))
            else
            begin
                for i := 0 to Norder - 1 do
                    for j := 0 to i do
                    begin
                        doublePtr[i * Norder + j] := Value^;
                        if i <> j then
                            doublePtr[j * Norder + i] := Value^;

                        Inc(Value);
                    end;
            end;
            if scale <> 1 then
            begin
                for i := 0 to Norder - 1 do
                    for j := 0 to Norder - 1 do
                        doublePtr[i * Norder + j] *= scale;
            end;
        end;
        TPropertyType.ComplexPartSymMatrixProperty:
        begin
            if TPropertyFlag.ScaledByFunction in flags then
                scale := TPropertyScaleFunction(Pointer(PropertyOffset2[Index]))(obj, False) // False = Setter scale
            else
                scale := PropertyScale[Index];

            mat := PCMatrix(Pointer(PByte(obj) + PropertyOffset[Index]))^;
            doublePtr := PDouble(mat.GetValuesArrayPtr(Norder));
            if TPropertyFlag.ImagPart in flags then
                Inc(doublePtr);

            // Allow both the full matrix or the triangle.
            // See above (DoubleSymMatrixProperty) for why we cannot resize.
            if (ValueCount <> (Norder * Norder)) and (ValueCount <> (Norder * (Norder + 1)) div 2) then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid number of elements. Provide either the full matrix or the lower triangle.', 
                    [TDSSObject(obj).FullName(), PropertyName[Index], Value],
                2020037);
                Exit;
            end;

            if ValueCount = (Norder * Norder) then
            begin
                // Full matrix, but still need to copy elements one by one. 
                for i := 0 to Norder - 1 do
                    for j := 0 to Norder - 1 do
                    begin
                        doublePtr[(i * Norder + j) * 2] := Value^;
                        Inc(Value);
                    end;
            end
            else
            begin
                for i := 0 to Norder - 1 do
                    for j := 0 to i do
                    begin
                        doublePtr[(i * Norder + j) * 2] := Value^;
                        if i <> j then
                            doublePtr[(j * Norder + i) * 2] := Value^;
                        Inc(Value);
                    end;
            end;
            if scale <> 1 then
            begin
                for i := 0 to Norder - 1 do
                    for j := 0 to Norder - 1 do
                        doublePtr[(i * Norder + j) * 2] *= scale;
            end;
        end;
        TPropertyType.DoubleArrayProperty,
        // TPropertyType.DoubleDArrayProperty,
        TPropertyType.DoubleFArrayProperty,
        TPropertyType.DoubleVArrayProperty:
        begin
            scale := PropertyScale[Index];

            sizePtr := NIL;
            if TPropertyFlag.SizeIsFunction in flags then
            begin
                intVal := TIntegerPropertyFunction(Pointer(PropertyOffset3[Index]))(obj);
                sizePtr := @intVal;
                // Cannot resize even if allowed
                if TSetterFlag.ImplicitSizes in setterFlags then
                begin
                    Exclude(setterFlags, TSetterFlag.ImplicitSizes);
                end;
            end
            else
            if (ptype <> TPropertyType.DoubleFArrayProperty) then
            begin
                sizePtr := PInteger(PByte(obj) + PropertyOffset2[Index]); // Size pointer
            end
            else
            begin
                // Cannot resize even if allowed
                if TSetterFlag.ImplicitSizes in setterFlags then
                begin
                    Exclude(setterFlags, TSetterFlag.ImplicitSizes);
                end;
            end;

            if (TPropertyFlag.AllowNone in flags) and (ValueCount = 0) then
            begin
                if sizePtr <> NIL then
                    sizePtr^ := 0;
                Exit;
            end;

            if TPropertyFlag.WriteByFunction in flags then
            begin
                doublePtr := Value;
            end
            else
            begin
                dataPtr := PPDouble(PByte(obj) + PropertyOffset[Index]);
                if (ptype <> TPropertyType.DoubleFArrayProperty) then
                    doublePtr := dataPtr^
                else
                    doublePtr := PDouble(dataPtr);
            end;

            if ((ptype = TPropertyType.DoubleArrayProperty) or (ptype = TPropertyType.DoubleVArrayProperty)) and (doublePtr = NIL) then
            begin
                // If not initialized, allocate here.
                // Note that this should not be used with dynamic arrays
                ReAllocmem(dataPtr^, Sizeof(Double) * sizePtr^);
                doublePtr := dataPtr^;
            end;

            case ptype of
                TPropertyType.DoubleArrayProperty,
                // TPropertyType.DoubleDArrayProperty,
                TPropertyType.DoubleVArrayProperty:
                begin
                    if TPropertyFlag.ArrayMaxSize in flags then
                    begin
                        maxSize := PropertyOffset3[Index];
                        currentSize := sizePtr^;
                        // Cannot resize even if allowed
                        if TSetterFlag.ImplicitSizes in setterFlags then
                        begin
                            Exclude(setterFlags, TSetterFlag.ImplicitSizes);
                        end;
                    end
                    else
                        maxSize := sizePtr^;

                    if not checkSize() then
                        Exit;
                    if not (TPropertyFlag.WriteByFunction in flags) then
                        Move(Value^, doublePtr^, maxSize * SizeOf(Double));
                end;
                TPropertyType.DoubleFArrayProperty:
                begin
                    maxSize := PropertyOffset2[Index];
                    if maxSize <> ValueCount then  //TODO: allow less elements?
                    begin
                        DoSimpleMsg(
                            '%s.%s: Invalid number of elements. Expected %d elements, got %d.', 
                            [TDSSObject(obj).FullName(), PropertyName[Index], maxSize, ValueCount],
                        20200423);
                        Exit;
                    end;
                    if not (TPropertyFlag.WriteByFunction in flags) then
                        Move(Value^, doublePtr^, ValueCount * SizeOf(Double));
                end;
            end;

            if (scale <> 1) and not (TPropertyFlag.WriteByFunction in flags) then
            begin
                for i := 1 to sizePtr^ do
                begin
                    doublePtr^ := doublePtr^ * scale;
                    Inc(doublePtr);
                end;
            end;

            if TPropertyFlag.WriteByFunction in flags then
            begin
                SetLength(doubleVals, sizePtr^);
                Move(Value^, doubleVals[0], sizePtr^ * SizeOf(Double));
                TWriteDoublesPropertyFunction(Pointer(PropertyWriteFunction[Index]))(obj, @doubleVals[0], Length(doubleVals), -1)
            end
        end;
        TPropertyType.DoubleOnStructArrayProperty, // shortcut
        TPropertyType.DoubleOnArrayProperty: // shortcut
        begin
            // Number of items
            maxSize := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;
            if not checkSize() then
                Exit;
            if PropertyType[Index] = TPropertyType.DoubleOnStructArrayProperty then
            begin
                step := PropertyStructArrayStep;
                doublePtr := PDouble(
                    PPByte(PByte(obj) + PropertyStructArrayOffset)^ + // Pointer to the pointer struct array
                    PropertyOffset[Index] // base field
                );
            end
            else
            begin
                step := SizeOf(Double);
                doublePtr := PDouble(
                    PPByte(PByte(obj) + PropertyOffset[Index])^ // Pointer to the pointer array
                );
            end;

            scale := PropertyScale[Index];
            if scale <> 1 then
            begin
                for i := 1 to maxSize do
                begin
                    doublePtr^ := Value^ * scale;
                    doublePtr := PDouble(PByte(doublePtr) + step);
                    Inc(Value);
                end;
            end
            else
            begin
                for i := 1 to maxSize do
                begin
                    doublePtr^ := Value^;
                    doublePtr := PDouble(PByte(doublePtr) + step);
                    Inc(Value);
                end;
            end;
        end;
        TPropertyType.DoubleArrayOnStructArrayProperty:
        begin
            // Number of items
            maxSize := PInteger(PByte(obj) + PropertyOffset2[Index])^;
            if not checkSize() then
                Exit;

            // Current position
            positionPtr := PInteger(PByte(obj) + PropertyStructArrayIndexOffset);

            // Pointer to the first of the target fields
            doublePtr := PDouble(
                PPByte(PByte(obj) + PropertyStructArrayOffset)^ + PropertyOffset[Index]
            );

            scale := PropertyScale[Index];
            
            // Loop for no more than the expected number of items;  Ignore omitted values
            for i := 1 to maxSize do
            begin
                doublePtr^ := Value^ * scale;
                // Move to the next position
                doublePtr := PDouble(ptruint(doublePtr) + PropertyStructArrayStep);
                Inc(Value);
            end;
            positionPtr^ := maxSize; // match the effective behavior of the original code
        end;
    end;
end;

procedure TDSSClassHelper.SetObjStrings(ptr: Pointer; Index: Integer; Value: PPAnsiChar; ValueCount: Integer; setterFlags: TDSSPropertySetterFlags);
var
    i, sizingPropIndex, maxSize, step, intVal: Integer;
    positionPtr, integerPtr: PInteger;
    flags: TPropertyFlags;
    stringListPtr: PStringList;
    stringList: TStringList;
    // stringPtr: PString;
    obj: TDSSObject;
    cls: TDSSClass;
    // elemClassName: String;
    ElemName: String;
    objs: Array of TDSSObject = NIL;
    otherObj: TDSSObject;
    otherObjPtr: TDSSObjectPtr;
    allowNone: Boolean;
    valuePtrIncr: Integer = 1;
    intVals: ArrayOfInteger = NIL;

    function checkSize(): Boolean;
    begin
        Result := false;

        if (TDSSPropertySetterFlag.Broadcast in setterFlags) then
        begin
            Result := true;
            Exit;
        end;

        if ((TPropertyFlag.ArrayMaxSize in flags) and (maxSize >= ValueCount)) or // Allow fewer elements for some properties
            ((not (TPropertyFlag.ArrayMaxSize in flags)) and (maxSize <> ValueCount)) then 
        begin
            if TSetterFlag.ImplicitSizes in setterFlags then
            begin
                sizingPropIndex := PropertySizingPropertyIndex[Index];
                if (sizingPropIndex > 0) and 
                    // Disallow overwriting the size with different properties
                    (not obj.PrpSpecified(sizingPropIndex)) and 
                    // Only allow resizing if no explicit sizing property is actually exposed
                    ((TPropertyFlag.SuppressJSON in PropertyFlags[sizingPropIndex])) then
                begin
                    // Resize!
                    if obj.SetInteger(sizingPropIndex, ValueCount - Round(PropertyValueOffset[sizingPropIndex]), setterFlags) and (DSS.ErrorNumber = 0) then
                    begin
                        // If successful, retry from the start, since the pointer may have changed
                        Exclude(setterFlags, TSetterFlag.ImplicitSizes);
                        SetObjStrings(ptr, Index, Value, ValueCount, setterFlags);
                        Exit;
                    end;
                end;
            end;
            if maxSize <> ValueCount then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid number of elements. Expected %d elements, got %d.', 
                    [TDSSObject(obj).FullName(), PropertyName[Index], maxSize, ValueCount],
                20200424);
                Exit;
            end;
        end;
        Result := true;
    end;

begin
    obj := TDSSObject(ptr);

    if (PropertyArrayAlternative[Index] <> 0) then
    begin
        Index := PropertyArrayAlternative[Index];
    end;

    flags := PropertyFlags[Index];

    if (not (TPropertyFlag.AllowBroadcast in flags)) and (TDSSPropertySetterFlag.Broadcast in setterFlags) then
    begin
        DoSimpleMsg('%s.%s: "Broadcast" is not implemented for this property.', [TDSSObject(obj).FullName(), PropertyName[Index]], 202501);
        Exit;
    end;
    if (TDSSPropertySetterFlag.Broadcast in setterFlags) then
    begin
        if ValueCount <> 1 then
        begin
            Exclude(setterFlags, TDSSPropertySetterFlag.Broadcast);
        end
        else
        begin
            valuePtrIncr := 0;
        end;
    end;

    if (TPropertyFlag.ConditionalReadOnly in flags) and ObjectReadOnlyFunc(obj) then
    begin
        if (DSS_EXTENSIONS_COMPAT and ord(DSSCompatFlag.PermissiveProperties)) = 0 then
        begin
            DoSimpleMsg(
                '%s.%s: This DSS property is currently read-only.',
                [obj.FullName(), PropertyName[Index]],
                2024105);
        end;
        Exit;
    end;

    case PropertyType[Index] of 
        TPropertyType.DSSObjectReferenceArrayProperty:
        begin
            // Class of the objects
            cls := Pointer(PropertyOffset2[Index]);

            if TPropertyFlag.WriteByFunction in flags then
            begin
                SetLength(objs, ValueCount);
                if cls <> NIL then
                begin
                    for i := 1 to ValueCount do
                    begin
                        ElemName := Value^;
                        // if TPropertyFlag.CheckForVar in flags then
                        //     PropParser.CheckforVar(ElemName);

                        otherObj := cls.Find(ElemName, False);
                        if otherObj = NIL then
                        begin
                            DoSimpleMsg(
                                '%s.%s: %s object "%s" not found.',
                                    [TDSSObject(obj).FullName(), PropertyName[Index], cls.Name, ElemName]
                                , 40306);
                            Exit;
                        end;
                        objs[i - 1] := otherObj;
                        Inc(Value);
                    end;
                end
                else
                begin // here, CktElements only
                    for i := 1 to ValueCount do
                    begin
                        ElemName := constructElemName(DSS, AnsiLowerCase(Value^));
                        intVal := GetCktElementIndex(DSS, ElemName);
                        otherObj := NIL;
                        if intVal > 0 then
                            otherObj := DSS.ActiveCircuit.CktElements.Get(intVal);

                        if otherObj = NIL then
                        begin
                            DoSimpleMsg(
                                '%s.%s: object "%s" not found.',
                                    [TDSSObject(obj).FullName(), PropertyName[Index], ElemName]
                                , 40301);
                            Exit;
                        end;
                        objs[i - 1] := otherObj;
                        Inc(Value);
                    end;
                end;
                TWriteObjRefsPropertyFunction(Pointer(PropertyWriteFunction[Index]))(obj, PPointer(@objs[0]), Length(objs), setterFlags, -1);
                // Result := True;
                Exit;
            end;

            // Number of items
            intVal := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;

            if intVal < 1 then
            begin
                DoSimpleMsg(
                    '%s.%s: No objects are expected! Check if the order of property assignments is correct.',
                        [TDSSObject(obj).FullName(), PropertyName[Index]]
                    , 402);
                Exit;
            end;
            if intVal <> ValueCount then
            begin
                DoSimpleMsg(
                    '%s.%s: Number of elements expected (%d) does not match the number of provided elements (%d).',
                        [TDSSObject(obj).FullName(), PropertyName[Index], intVal, ValueCount]
                    , 406);
                Exit;
            end;

            // Current position
            positionPtr := NIL;
            if (PropertyStructArrayIndexOffset2 <> 0) or (PropertyStructArrayIndexOffset <> 0)  then
            begin
                if TPropertyFlag.AltIndex in flags then
                    positionPtr := PInteger(PByte(obj) + PropertyStructArrayIndexOffset2)
                else
                    positionPtr := PInteger(PByte(obj) + PropertyStructArrayIndexOffset);
            end;

            // Start of array
            otherObjPtr := TDSSObjectPtrPtr((PtrUint(obj) + PtrUint(PropertyOffset[Index])))^;

            // TODO: if cls = NIL,..
            i := 0;
            allowNone := TPropertyFlag.AllowNoneItem in PropertyFlags[Index];
            for i := 1 to intVal do
            begin
                if (Value^ <> NIL) and (Value^^ <> #0) then
                    otherObj := cls.Find(Value^, False)
                else
                    otherObj := NIL;

                if (otherObj = NIL) and (not allowNone) then
                begin
                    DoSimpleMsg(
                        '%s.%s: %s object "%s" not found or invalid object type.',
                            [TDSSObject(obj).FullName(), PropertyName[Index], cls.Name, Value^]
                        , 40302);
                    Exit;
                end;

                otherObjPtr^ := otherObj;
                Inc(otherObjPtr);
                Inc(Value, valuePtrIncr); // **could broadcast**
            end;

            if positionPtr <> NIL then
                positionPtr^ := i;

            // Result := True;
        end;
        TPropertyType.StringListProperty:
        begin
            if (TPropertyFlag.WriteByFunction in flags) then
                stringList := TStringList.Create()
            else
            begin
                stringListPtr := PStringList(PByte(obj) + PropertyOffset[Index]);
                stringList := stringListPtr^;
            end;

            stringList.Clear();
            if TPropertyFlag.Transform_LowerCase in flags then
            begin
                for i := 1 to ValueCount do
                begin
                    stringList.Add(AnsiLowerCase(Value^));
                    Inc(Value);
                end;
            end
            else
            begin
                for i := 1 to ValueCount do
                begin
                    stringList.Add(Value^);
                    Inc(Value);
                end;
            end;

            if (TPropertyFlag.WriteByFunction in flags) then
                TWriteStringListPropertyFunction(Pointer(PropertyWriteFunction[Index]))(obj, stringList)
        end;
        TPropertyType.BusesOnStructArrayProperty,
        TPropertyType.BusOnStructArrayProperty: // allow this one as a shortcut
        begin
            // Number of items
            maxSize := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;
            // Current position
            positionPtr := PInteger(PByte(obj) + PropertyStructArrayIndexOffset);

            if not checkSize() then
                Exit;

            // Loop for no more than the expected number of items;  Ignore omitted values
            for i := 1 to maxSize do
            begin
                if Length(Value^) > 0 then
                    TDSSCktElement(obj).SetBus(i, Value^);
                Inc(Value, valuePtrIncr); // **could broadcast**
            end;
            positionPtr^ := maxSize; // match the effective behavior of the original code
        end;
        TPropertyType.MappedStringEnumArrayProperty:
        begin
            if (TPropertyFlag.SizeIsFunction in flags) then
                maxSize := TIntegerPropertyFunction(Pointer(PropertyOffset3[Index]))(obj)
            else
                maxSize := PropertyOffset3[Index];

            if not (TPropertyFlag.WriteByFunction in flags) then
                integerPtr := PPInteger(PByte(obj) + PropertyOffset[Index])^
            else
            begin
                SetLength(intVals, maxSize);
                integerPtr := PInteger(intVals);
            end;

            if not checkSize() then
                Exit;

            for i := 1 to maxSize do
            begin
                if Length(Value^) > 0 then
                    integerPtr^ := TDSSEnum(Pointer(PropertyOffset2[Index])).StringToOrdinal(Value^);
                Inc(Value, valuePtrIncr); // **could broadcast**
                Inc(integerPtr);
            end;

            if (TPropertyFlag.WriteByFunction in flags) then
            begin
                TWriteIntegersPropertyFunction(PropertyWriteFunction[Index])(obj, PInteger(intVals), Length(intVals), -1);
            end;
        end;
        TPropertyType.MappedStringEnumProperty, // shortcut
        TPropertyType.MappedStringEnumOnStructArrayProperty, // shortcut
        TPropertyType.MappedStringEnumArrayOnStructArrayProperty:
        begin
            if (PropertyType[Index] = TPropertyType.MappedStringEnumProperty) and not (TPropertyFlag.OnArray in PropertyFlags[Index]) then
                Exit;

            // Number of items
            maxSize := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;
            if not checkSize() then
                Exit;

            // Current position
            positionPtr := PInteger(PByte(obj) + PropertyStructArrayIndexOffset);

            // Pointer to the first of the target fields
            if (PropertyType[Index] = TPropertyType.MappedStringEnumProperty) and (TPropertyFlag.OnArray in PropertyFlags[Index]) then
            begin
                step := SizeOf(Integer);
                integerPtr := PInteger(PPByte(PByte(obj) + PropertyOffset[Index])^);
            end
            else
            begin
                step := PropertyStructArrayStep;
                integerPtr := PInteger(
                    PPByte(PByte(obj) + PropertyStructArrayOffset)^ +
                    PropertyOffset[Index]
                );
            end;

            for i := 1 to maxSize do
            begin
                if Length(Value^) > 0 then
                    integerPtr^ := TDSSEnum(Pointer(PropertyOffset2[Index])).StringToOrdinal(Value^);

                // Move to the next position
                Inc(Value, valuePtrIncr); // **could broadcast**
                integerPtr := PInteger(ptruint(integerPtr) + step);
            end;
            if PropertyType[Index] = TPropertyType.MappedStringEnumArrayOnStructArrayProperty then
                positionPtr^ := maxSize; // match the effective behavior of the original code
        end;
    end;
end;

function TDSSClassHelper.GetObjDouble(obj: Pointer; Index: Integer): Double;
var
    scale: Double;
begin
    Result := NaN;
    if not ((Index > 0) and (Index <= NumProperties) and (PropertyOffset[Index] <> -1)) then
        Exit;

    case PropertyType[Index] of
        TPropertyType.DoubleProperty:
        begin
            if TPropertyFlag.ConditionalValue in PropertyFlags[index] then
                if not PLongBool(PtrUint(obj) + PropertyOffset3[Index])^ then
                begin
                    Result := NaN;
                    Exit;
                end;

            scale := PropertyScale[Index];

            if TPropertyFlag.ReadByFunction in PropertyFlags[index] then
                Result := TDoublePropertyFunction(Pointer(PropertyReadFunction[Index]))(obj)
            else
                Result := PDouble(PByte(obj) + PropertyOffset[Index])^;

            if TPropertyFlag.ScaledByFunction in PropertyFlags[index] then
                scale := TPropertyScaleFunction(Pointer(PropertyOffset2[Index]))(obj, True); // True = Getter scale

            if TPropertyFlag.InverseValue in PropertyFlags[index] then
                Result := 1 / (Result / scale)
            else
                Result := Result / scale;
        end;
        TPropertyType.DoubleOnArrayProperty:
            Result := (
                (PPDouble(PByte(obj) + PropertyOffset[Index])^) // base array
                    [PInteger(PByte(obj) + PropertyOffset2[Index])^ - 1] // element index
            );
        TPropertyType.DoubleOnStructArrayProperty:
            if PropertyScale[Index] <> 1 then
                Result := (PDouble(
                    PPByte(PByte(obj) + PropertyStructArrayOffset)^ + // Pointer to the pointer array
                    PropertyOffset[Index] + PtrInt(// base field
                        PropertyStructArrayStep * // step size
                        (PInteger(PByte(obj) + PropertyStructArrayIndexOffset)^ - 1) // index
                    ) 
                )^ / PropertyScale[Index])
            else
                Result := PDouble(
                    PPByte(PByte(obj) + PropertyStructArrayOffset)^ + // Pointer to the pointer array
                    PropertyOffset[Index] + PtrInt(// base field
                        PropertyStructArrayStep * // step size
                        (PInteger(PByte(obj) + PropertyStructArrayIndexOffset)^ - 1) // index
                    ) 
                )^;
    end;
end;

function TDSSClassHelper.GetObjString(obj: Pointer; Index: Integer): String;
var
    integerPtr: PInteger;
    otherObj: TDSSObject;
begin
    Result := '';
    if not ((Index > 0) and (Index <= NumProperties) and (PropertyOffset[Index] <> -1)) then
        Exit;

    if (TPropertyFlag.SyncState in PropertyFlags[Index]) then
    begin
        TControlElem(obj).SyncState(true);
    end;

    case PropertyType[Index] of
        TPropertyType.BusProperty:
            Result := TDSSCktElement(obj).GetBus(PropertyOffset[Index]);
        TPropertyType.BusOnStructArrayProperty:
            Result := TDSSCktElement(obj).GetBus(PInteger(PByte(obj) + PropertyStructArrayIndexOffset)^);
        TPropertyType.StringSilentROFunctionProperty:
            Result := TStringPropertyFunction(Pointer(PropertyOffset[Index]))(obj);
        TPropertyType.MappedStringEnumOnStructArrayProperty:
            Result := TDSSEnum(Pointer(PropertyOffset2[Index])).OrdinalToString(PInteger(
                PPByte(PByte(obj) + PropertyStructArrayOffset)^ + // Pointer to the pointer array
                PropertyOffset[Index] + PtrInt(// base field
                    PropertyStructArrayStep * // step size
                    (PInteger(PByte(obj) + PropertyStructArrayIndexOffset)^ - 1) // index
                )
            )^);
        TPropertyType.StringProperty:
            if TPropertyFlag.ReadByFunction in PropertyFlags[index] then
                Result := TStringPropertyFunction(Pointer(PropertyReadFunction[Index]))(obj)
            else
                Result := PString(PByte(obj) + PropertyOffset[Index])^;
        TPropertyType.MakeLikeProperty:
            Result := '';//TODO? or should leave empty?
        TPropertyType.MappedStringEnumProperty:
        begin
            if TPropertyFlag.OnArray in PropertyFlags[Index] then
            begin
                integerPtr := PPInteger(PByte(obj) + PropertyOffset[Index])^;
                Inc(integerPtr, PInteger(PByte(obj) + PropertyStructArrayIndexOffset)^ - 1);
            end
            else
                integerPtr := PInteger(PByte(obj) + PropertyOffset[Index]);

            Result := TDSSEnum(Pointer(PropertyOffset2[Index])).OrdinalToString(integerPtr^);
        end;
        TPropertyType.StringEnumActionProperty:
            Result := '';

        TPropertyType.DSSObjectReferenceProperty:
        begin
            otherObj := GetObjObject(obj, Index);
            if otherObj <> NIL then
                Result := otherObj.Name()
            else
                Result := '';
        end;
    end;
end;

function TDSSClassHelper.GetObjInteger(obj: Pointer; Index: Integer): Integer;
begin
    Result := -1;
    if not ((Index > 0) and (Index <= NumProperties) and (PropertyOffset[Index] <> -1)) then
        Exit;

    if (TPropertyFlag.SyncState in PropertyFlags[Index]) then
    begin
        TControlElem(obj).SyncState(true);
    end;

    case PropertyType[Index] of
        TPropertyType.IntegerOnStructArrayProperty:
            Result := PInteger(
                PPByte(PByte(obj) + PropertyStructArrayOffset)^ + // Pointer to the pointer array
                PropertyOffset[Index] + PtrInt(// base field
                    PropertyStructArrayStep * // step size
                    (PInteger(PByte(obj) + PropertyStructArrayIndexOffset)^ - 1) // index
                ) 
            )^;

        TPropertyType.MappedStringEnumOnStructArrayProperty:
            Result := PInteger(
                PPByte(PByte(obj) + PropertyStructArrayOffset)^ + // Pointer to the pointer array
                PropertyOffset[Index] + PtrInt(// base field
                    PropertyStructArrayStep * // step size
                    (PInteger(PByte(obj) + PropertyStructArrayIndexOffset)^ - 1) // index
                )
            )^;


        TPropertyType.MappedIntEnumProperty,
        TPropertyType.IntegerProperty,
        TPropertyType.MappedStringEnumProperty:
        begin
            if (TPropertyFlag.ReadByFunction in PropertyFlags[Index]) then
                Result := TIntegerPropertyFunction(Pointer(PropertyReadFunction[Index]))(obj)
            else
                Result := PInteger(PByte(obj) + PropertyOffset[Index])^;

            Result := Result - Round(PropertyValueOffset[Index]);
        end;

        TPropertyType.BooleanProperty:
            Result := Integer(PLongBool(PByte(obj) + PropertyOffset[Index])^);


        TPropertyType.BooleanActionProperty:
            Result := 0;
    end;
end;

function TDSSClassHelper.GetObjObject(obj: Pointer; Index: Integer): TDSSObject;
var
    otherObjPtr: TDSSObjectPtr;
    posPtr: PInteger;
begin
    Result := NIL;
    if not ((Index > 0) and (Index <= NumProperties) and (PropertyOffset[Index] <> -1)) then
        Exit;

    case PropertyType[Index] of
        TPropertyType.DSSObjectReferenceProperty:
            if not (TPropertyFlag.OnArray in PropertyFlags[Index]) then
                Result := TDSSObjectPtr((PtrUint(obj) + PtrUint(PropertyOffset[Index])))^
            else // if TPropertyFlag.OnArray in flags then
            begin
                otherObjPtr := TDSSObjectPtr(PPByte(PtrUint(obj) + PropertyOffset[Index])^); // start of array
                if otherObjPtr = NIL then
                    Exit;
                posPtr := PInteger(PtrUint(obj) + PropertyStructArrayIndexOffset);
                inc(otherObjPtr, posPtr^ - 1);
                Result := otherObjPtr^;
            end;
    end;
end;

procedure TDSSClassHelper.GetObjDoubles(obj: Pointer; Index: Integer; var ResultPtr: PDouble; ResultCount: PAPISize); //TODO: check for missing array sizes, especially when ReadByFunction
var
    c: PComplex;
    i, j, count, dim1, dim2, step: Integer;
    doublePtr, outPtr: PDouble;
    mat: TCMatrix;
    scale: Double;
    Result: PDoubleArray0;
begin
    if not ((Index > 0) and (Index <= NumProperties) and (PropertyOffset[Index] <> -1)) then
    begin
        Result := DSS_RecreateArray_PDouble(ResultPtr, ResultCount, 0);
        Exit;
    end;

    if (TPropertyFlag.SyncState in PropertyFlags[Index]) then
    begin
        TControlElem(obj).SyncState(true);
    end;

    case PropertyType[Index] of
        TPropertyType.ComplexProperty:
        begin
            Result := DSS_RecreateArray_PDouble(ResultPtr, ResultCount, 2);
            c := PComplex(PByte(obj) + PropertyOffset[Index]);
            Result[0] := c.re;
            Result[1] := c.im;
        end;
        TPropertyType.ComplexPartsProperty:
        begin
            Result := DSS_RecreateArray_PDouble(ResultPtr, ResultCount, 2);
            Result[0] := PDouble(PByte(obj) + PropertyOffset[Index])^;
            Result[1] := PDouble(PByte(obj) + PropertyOffset2[Index])^;
        end;
        TPropertyType.DoubleArrayProperty,
        // TPropertyType.DoubleDArrayProperty,
        TPropertyType.DoubleVArrayProperty,
        TPropertyType.DoubleFArrayProperty,
        TPropertyType.DoubleSymMatrixProperty:
        begin
            doublePtr := NIL;
            if PropertyType[Index] = TPropertyType.DoubleFArrayProperty then
            begin
                doublePtr := PDouble(PByte(obj) + PropertyOffset[Index]);
                count := PropertyOffset2[Index]
            end
            else if TPropertyFlag.SizeIsFunction in PropertyFlags[Index] then
                count := TIntegerPropertyFunction(Pointer(PropertyOffset3[Index]))(obj) //TODO: check if we can use a simple flag for this
            else
            if PropertyType[Index] = TPropertyType.DoubleSymMatrixProperty then
                count := PInteger(PByte(obj) + PropertyOffset3[Index])^
            else
                count := PInteger(PByte(obj) + PropertyOffset2[Index])^;

            dim1 := 0;
            dim2 := 0;

            if TPropertyFlag.ReadByFunction in PropertyFlags[Index] then
            begin
                TDoublesPropertyFunction(Pointer(PropertyReadFunction[Index]))(obj, ResultPtr, ResultCount, -1);
                Result := PDoubleArray0(ResultPtr);
                if PropertyScale[Index] <> 1 then
                    for i := 0 to ResultCount^ do
                        Result[i - 1] := Result[i - 1] / PropertyScale[Index];
                Exit;
            end;
            
            if doublePtr = NIL then
                doublePtr := PPDouble(PByte(obj) + PropertyOffset[Index])^;

            if PropertyType[Index] = TPropertyType.DoubleSymMatrixProperty then
            begin
                dim1 := count;
                dim2 := count;
                count := count * count;
            end;

            if (count <= 0) or (doublePtr = NIL) then
                Exit;

            Result := DSS_RecreateArray_PDouble(ResultPtr, ResultCount, count, dim1, dim2);
            if PropertyScale[Index] <> 1 then
            begin
                for i := 1 to count do
                begin
                    Result[i - 1] := doublePtr^ / PropertyScale[Index];
                    Inc(doublePtr);
                end;
            end
            else
                Move(doublePtr^, Result[0], count * SizeOf(Double));
        end;
        TPropertyType.ComplexPartSymMatrixProperty:
        begin
            if TPropertyFlag.ScaledByFunction in PropertyFlags[Index] then
                scale := TPropertyScaleFunction(Pointer(PropertyOffset2[Index]))(obj, True) // True = Getter scale
            else
                scale := PropertyScale[Index];

            mat := PCMatrix(Pointer(PByte(obj) + PropertyOffset[Index]))^;
            if mat = NIL then
                Exit;

            Result := DSS_RecreateArray_PDouble(ResultPtr, ResultCount, mat.order * mat.order, mat.order, mat.order);
            outPtr := @Result[0];

            if TPropertyFlag.ImagPart in PropertyFlags[Index] then
                for i := 1 to mat.order do
                begin
                    for j := 1 to mat.order do
                    begin
                        outPtr^ := mat[i, j].im / scale;
                        Inc(outPtr);
                    end;
                end
            else
                for i := 1 to mat.order do
                begin
                    for j := 1 to mat.order do
                    begin
                        outPtr^ := mat[i, j].re / scale;
                        Inc(outPtr);
                    end;
                end;
        end;
        TPropertyType.DoubleOnStructArrayProperty, // shortcut
        TPropertyType.DoubleOnArrayProperty: // shortcut
        begin
            // Number of items
            count := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;
            if count <= 0 then
                Exit;

            Result := DSS_RecreateArray_PDouble(ResultPtr, ResultCount, count);
            scale := PropertyScale[Index];
            if PropertyType[Index] = TPropertyType.DoubleOnStructArrayProperty then
            begin
                step := PropertyStructArrayStep;
                doublePtr := PDouble(
                    PPByte(PByte(obj) + PropertyStructArrayOffset)^ + // Pointer to the pointer struct array
                    PropertyOffset[Index] // base field
                );
            end
            else
            begin
                step := SizeOf(Double);
                doublePtr := PDouble(
                    PPByte(PByte(obj) + PropertyOffset[Index])^ // Pointer to the pointer array
                );
            end;

            if scale <> 1 then
            begin
                for i := 1 to count do
                begin
                    Result[i - 1] := doublePtr^ / scale;
                    doublePtr := PDouble(ptruint(doublePtr) + step);
                end
            end
            else
            begin
                for i := 1 to count do
                begin
                    Result[i - 1] := doublePtr^;
                    doublePtr := PDouble(ptruint(doublePtr) + step);
                end
            end;
        end;
        TPropertyType.DoubleArrayOnStructArrayProperty:
        begin
            // Number of items
            count := PInteger(PByte(obj) + PropertyOffset2[Index])^;
            if count <= 0 then
                Exit;

            // Pointer to the first of the target fields
            doublePtr := PDouble(
                PPByte(PByte(obj) + PropertyStructArrayOffset)^ +
                PropertyOffset[Index]
            );
            scale := PropertyScale[Index];
            Result := DSS_RecreateArray_PDouble(ResultPtr, ResultCount, count);
            for i := 1 to count do
            begin
                Result[i - 1] := doublePtr^ / scale;
                doublePtr := PDouble(ptruint(doublePtr) + PropertyStructArrayStep);
            end;
        end;
    end;
end;

procedure TDSSClassHelper.GetObjIntegers(obj: Pointer; Index: Integer; var ResultPtr: PInteger; ResultCount: PAPISize);
var
    integerPtr: PInteger;
    i, count, step: Integer;
    Result: PIntegerArray0;
begin
    Result := NIL;
    if not ((Index > 0) and (Index <= NumProperties) and (PropertyOffset[Index] <> -1)) then
    begin
        Result := DSS_RecreateArray_PInteger(ResultPtr, ResultCount, 0);
        Exit;
    end;

    if (TPropertyFlag.SyncState in PropertyFlags[Index]) then
    begin
        TControlElem(obj).SyncState(true);
    end;

    case PropertyType[Index] of
        TPropertyType.IntegerArrayProperty:
        begin
            count := PInteger(PByte(obj) + PropertyOffset2[Index])^;
            Result := DSS_RecreateArray_PInteger(ResultPtr, ResultCount, count);
            Move((PPInteger(PByte(obj) + PropertyOffset[Index])^)^, Result[0], count * SizeOf(Integer));
        end;
        TPropertyType.MappedStringEnumArrayProperty:
        begin
            if (TPropertyFlag.SizeIsFunction in PropertyFlags[Index]) then
                count := TIntegerPropertyFunction(Pointer(PropertyOffset3[Index]))(obj)
            else
                count := PropertyOffset3[Index];

            if count <= 0 then
                Exit;

            integerPtr := PPInteger(PByte(obj) + PropertyOffset[Index])^;
            Result := DSS_RecreateArray_PInteger(ResultPtr, ResultCount, count);
            Move(integerPtr^, Result[0], count * SizeOf(Integer));
        end;
        TPropertyType.MappedStringEnumArrayOnStructArrayProperty:
        begin
            // Number of items
            count := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;
            if count <= 0 then
                Exit;
            // Pointer to the first of the target fields
            integerPtr := PInteger(
                PPByte(PByte(obj) + PropertyStructArrayOffset)^ +
                PropertyOffset[Index]
            );
            Result := DSS_RecreateArray_PInteger(ResultPtr, ResultCount, count);
            for i := 1 to count do
            begin
                Result[i - 1] := integerPtr^;
                integerPtr := PInteger(ptruint(integerPtr) + PropertyStructArrayStep);
            end;
        end;
        TPropertyType.MappedStringEnumProperty, // shortcut
        TPropertyType.IntegerOnStructArrayProperty, // shortcut
        TPropertyType.MappedStringEnumOnStructArrayProperty: // shortcut
        begin
            if (PropertyType[Index] = TPropertyType.MappedStringEnumProperty) and not (TPropertyFlag.OnArray in PropertyFlags[Index]) then
                Exit;

            count := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;
            if count <= 0 then
                Exit;

            if (PropertyType[Index] = TPropertyType.MappedStringEnumProperty) and (TPropertyFlag.OnArray in PropertyFlags[Index]) then
            begin
                step := SizeOf(Integer);
                integerPtr := PInteger(PPByte(PByte(obj) + PropertyOffset[Index])^);
            end
            else
            begin
                step := PropertyStructArrayStep;
                integerPtr := PInteger(
                    PPByte(PByte(obj) + PropertyStructArrayOffset)^ +
                    PropertyOffset[Index]
                );
            end;

            Result := DSS_RecreateArray_PInteger(ResultPtr, ResultCount, count);
            for i := 1 to count do
            begin
                Result[i - 1] := integerPtr^;
                integerPtr := PInteger(ptruint(integerPtr) + step);
            end;
            // Inc(integerPtr, PInteger(PByte(obj) + PropertyStructArrayIndexOffset)^ - 1);
        end;
    end;
end;

procedure TDSSClassHelper.GetObjStrings(obj: Pointer; Index: Integer; var ResultPtr: PPAnsiChar; ResultCount: PAPISize);
var
    i, count: Integer;
    // step: Integer;
    stringList: TStringList;
    ptype: TPropertyType;
    integerPtr: PInteger;
    // stringPtr: PString;
    otherObjPtr: TDSSObjectPtr;
    Result: PPAnsiCharArray0;
    intVals: ArrayOfInteger;
    ValueCount: Array[0..3] of TAPISize;
    // ObjResultPtr: TDSSObjectPtr; 
    // ObjResultCount: Array[0..3] of TAPISize;
begin
    if not ((Index > 0) and (Index <= NumProperties) and (PropertyOffset[Index] <> -1)) then
    begin
        Result := DSS_RecreateArray_PPAnsiChar(ResultPtr, ResultCount, 0);
        Exit;
    end;

    if (TPropertyFlag.SyncState in PropertyFlags[Index]) then
    begin
        TControlElem(obj).SyncState(true);
    end;

    ptype := PropertyType[Index];
    case ptype of
        TPropertyType.BusesOnStructArrayProperty,
        TPropertyType.BusOnStructArrayProperty: // allow this one as a shortcut
        begin
            // Number of items
            count := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;
            if count <= 0 then
                Exit;
            Result := DSS_RecreateArray_PPAnsiChar(ResultPtr, ResultCount, count);
            for i := 1 to count do
                Result[i - 1] := DSS_CopyStringAsPChar(TDSSCktElement(obj).GetBus(i));
        end;
        TPropertyType.StringListProperty:
        begin
            if TPropertyFlag.ReadByFunction in PropertyFlags[Index] then
                stringList := TStringListPropertyFunction(Pointer(PropertyReadFunction[Index]))(obj)
            else
                stringList := PStringList(PByte(obj) + PropertyOffset[Index])^;

            if stringList = NIL then
                Exit;

            count := stringList.Count;
            Result := DSS_RecreateArray_PPAnsiChar(ResultPtr, ResultCount, count);
            for i := 1 to count do
                Result[i - 1] := DSS_CopyStringAsPChar(stringList.Strings[i - 1]);

            if TPropertyFlag.ReadByFunction in PropertyFlags[Index] then
                stringList.Free();
        end;
        TPropertyType.MappedStringEnumProperty, // shortcut
        TPropertyType.MappedStringEnumOnStructArrayProperty: // shortcut
        begin
            if (PropertyType[Index] = TPropertyType.MappedStringEnumProperty) and not (TPropertyFlag.OnArray in PropertyFlags[Index]) then
                Exit;

            count := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;
            if count <= 0 then
                Exit;

            if (PropertyType[Index] = TPropertyType.MappedStringEnumProperty) and (TPropertyFlag.OnArray in PropertyFlags[Index]) then
            begin
                // step := SizeOf(Integer);
                integerPtr := PInteger(PPByte(PByte(obj) + PropertyOffset[Index])^);
            end
            else
            begin
                // step := PropertyStructArrayStep;
                integerPtr := PInteger(
                    PPByte(PByte(obj) + PropertyStructArrayOffset)^ +
                    PropertyOffset[Index]
                );
            end;

            Result := DSS_RecreateArray_PPAnsiChar(ResultPtr, ResultCount, count);
            for i := 1 to count do
            begin
                Result[i - 1] := DSS_CopyStringAsPChar(TDSSEnum(Pointer(PropertyOffset2[Index])).OrdinalToString(integerPtr^));
                integerPtr := PInteger(ptruint(integerPtr) + PropertyStructArrayStep);
            end;
        end;

        TPropertyType.DSSObjectReferenceProperty:
        begin
            if not (TPropertyFlag.OnArray in PropertyFlags[Index]) then
                Exit;

            count := PInteger(PtrUint(obj) + PropertyStructArrayCountOffset)^;
            if count <= 0 then
                Exit;

            otherObjPtr := TDSSObjectPtr(PPByte(PtrUint(obj) + PropertyOffset[Index])^);
            Result := DSS_RecreateArray_PPAnsiChar(ResultPtr, ResultCount, count);
            if TPropertyFlag.FullNameAsArray in PropertyFlags[Index] then
                for i := 1 to count do
                begin
                    if otherObjPtr^ <> NIL then
                        Result[i - 1] := DSS_CopyStringAsPChar(otherObjPtr^.FullName())
                    else
                        Result[i - 1] := NIL;

                    inc(otherObjPtr);
                end
            else
                for i := 1 to count do
                begin
                    if otherObjPtr^ <> NIL then
                        Result[i - 1] := DSS_CopyStringAsPChar(otherObjPtr^.Name())
                    else
                        Result[i - 1] := NIL;

                    inc(otherObjPtr);
                end;
        end;
        TPropertyType.DSSObjectReferenceArrayProperty:
        begin
            // ObjResultPtr := NIL;
            if TPropertyFlag.ReadByFunction in PropertyFlags[Index] then
            begin
                raise Exception.Create(Format('JSON/%s/%s/%s: Read-by-function flag was not expected. Aborting...', [Name, TDSSObject(obj).Name(), PropertyName[Index]]));
                Exit;
                // ObjResultCount[0] := 0;
                // ObjResultCount[1] := 0;
                // if DSS_EXTENSIONS_ARRAY_DIMS then
                // begin
                //     ObjResultCount[2] := 0;
                //     ObjResultCount[3] := 0;
                // end;
                // TObjRefsPropertyFunction(Pointer(PropertyReadFunction[Index]))(obj, PPointer(ObjResultPtr), PAPISize(ObjResultCount), -1);
                // count := ObjResultCount[0];
                // otherObjPtr := ObjResultPtr;
            end
            else
            begin
                // Number of items
                count := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;
                // Start of array
                otherObjPtr := TDSSObjectPtrPtr((PtrUint(obj) + PtrUint(PropertyOffset[Index])))^;
            end;
            Result := DSS_RecreateArray_PPAnsiChar(ResultPtr, ResultCount, count);

            
            for i := 1 to count do
            begin
                if otherObjPtr^ <> NIL then
                begin
                    if (PropertyOffset2[Index] = 0) or (TPropertyFlag.FullNameAsArray in PropertyFlags[Index]) then
                        Result[i - 1] := DSS_CopyStringAsPChar(otherObjPtr^.FullName())
                    else
                        Result[i - 1] := DSS_CopyStringAsPChar(otherObjPtr^.Name())
                end
                else
                    Result[i - 1] := NIL;
                Inc(otherObjPtr);
            end;

            // if ObjResultPtr <> NIL then
            //     FreeMem(ObjResultPtr);
        end;
        TPropertyType.MappedStringEnumArrayProperty:
        begin
            if (TPropertyFlag.SizeIsFunction in PropertyFlags[Index]) then
                count := TIntegerPropertyFunction(Pointer(PropertyOffset3[Index]))(obj)
            else
                count := PropertyOffset3[Index];

            if count <= 0 then
                Exit;

            if not (TPropertyFlag.ReadByFunction in PropertyFlags[Index]) then
                integerPtr := PPInteger(PByte(obj) + PropertyOffset[Index])^
            else
            begin
                SetLength(intVals, count);
                ValueCount[0] := count;
                ValueCount[1] := count;
                TIntegersPropertyFunction(PropertyReadFunction[Index])(obj, PInteger(intVals), @ValueCount[0], -1);
                integerPtr := PInteger(intVals);
            end;

            if integerPtr = NIL then
                Result := DSS_RecreateArray_PPAnsiChar(ResultPtr, ResultCount, 0)
            else
            begin
                Result := DSS_RecreateArray_PPAnsiChar(ResultPtr, ResultCount, count);
                for i := 1 to count do
                begin
                    Result[i - 1] := DSS_CopyStringAsPChar(TDSSEnum(Pointer(PropertyOffset2[Index])).OrdinalToString(integerPtr^));
                    Inc(integerPtr);
                end;
            end;
        end;
        TPropertyType.MappedStringEnumArrayOnStructArrayProperty:
        begin
            // Number of items
            count := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;

            if count <= 0 then
                Exit;

            // Pointer to the first of the target fields
            integerPtr := PInteger(
                PPByte(PByte(obj) + PropertyStructArrayOffset)^ +
                PropertyOffset[Index]
            );

            Result := DSS_RecreateArray_PPAnsiChar(ResultPtr, ResultCount, count);
            for i := 1 to count do
            begin
                Result[i - 1] := DSS_CopyStringAsPChar(TDSSEnum(Pointer(PropertyOffset2[Index])).OrdinalToString(integerPtr^));
                integerPtr := PInteger(ptruint(integerPtr) + PropertyStructArrayStep);
            end;
        end;
    end;
end;

procedure TDSSClassHelper.GetObjObjects(obj: Pointer; Index: Integer; var ResultPtr: PPointer; ResultCount: PAPISize);
var
    i, count: Integer;
    otherObjPtr: TDSSObjectPtr;
    Result: PPointerArray0;
begin
    Result := NIL;
    if not ((Index > 0) and (Index <= NumProperties) and (PropertyOffset[Index] <> -1)) then
        Exit;

    if (TPropertyFlag.SyncState in PropertyFlags[Index]) then
    begin
        TControlElem(obj).SyncState(true);
    end;

    case PropertyType[Index] of
        TPropertyType.DSSObjectReferenceProperty:
        begin
            if not (TPropertyFlag.OnArray in PropertyFlags[Index]) then
                Exit;

            count := PInteger(PtrUint(obj) + PropertyStructArrayCountOffset)^;
            if count <= 0 then
            begin
                ResultCount^ := count;
                Exit;
            end;

            otherObjPtr := TDSSObjectPtr(PPByte(PtrUint(obj) + PropertyOffset[Index])^); // start of array
            Result := DSS_RecreateArray_PPointer(ResultPtr, ResultCount, count);
            for i := 1 to count do
            begin
                Result[i - 1] := otherObjPtr^;
                inc(otherObjPtr);
            end;
        end;
        TPropertyType.DSSObjectReferenceArrayProperty:
        begin
            if TPropertyFlag.ReadByFunction in PropertyFlags[Index] then
            begin
                // TObjRefsPropertyFunction(Pointer(PropertyReadFunction[Index]))(obj, ResultPtr, ResultCount, -1);
                raise Exception.Create(Format('%s/%s/%s: Read-by-function flag was not expected. Aborting...', [Name, TDSSObject(obj).Name(), PropertyName[Index]]));                
                Exit;
            end;

            // Number of items
            count := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;

            // Start of array
            otherObjPtr := TDSSObjectPtrPtr((PtrUint(obj) + PtrUint(PropertyOffset[Index])))^;

            Result := DSS_RecreateArray_PPointer(ResultPtr, ResultCount, count);

            for i := 1 to count do
            begin
                Result[i - 1] := otherObjPtr^;
                Inc(otherObjPtr);
            end;
        end;
    end;
end;

function TDSSClassHelper.GetObjDoubleArrayElement(obj: Pointer; Index: Integer; ElementIndex: Integer): Double;
// LOTS of properties (91+ total)
var
    c: PComplex;
    count, step: Integer;
    doublePtr: PDouble;
    mat: TCMatrix;
    scale: Double;
begin
    Result := NaN;
    if not ((Index > 0) and (Index <= NumProperties) and (PropertyOffset[Index] <> -1)) then
    begin
        Exit;
    end;

    case PropertyType[Index] of
        TPropertyType.ComplexProperty:
        begin
            if (ElementIndex < 0) or (ElementIndex >= 2) then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid index (%d). Expected range: 0-%d.',
                        [TDSSObject(obj).FullName(), PropertyName[Index], ElementIndex, 1]
                    , 25052307);
                Exit;
            end;
            c := PComplex(PByte(obj) + PropertyOffset[Index]);
            if ElementIndex = 0 then
                Result := c.re
            else
                Result := c.im;
        end;
        TPropertyType.ComplexPartsProperty:
        begin
            if (ElementIndex < 0) or (ElementIndex >= 2) then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid index (%d). Expected range: 0-%d.',
                        [TDSSObject(obj).FullName(), PropertyName[Index], ElementIndex, 1]
                    , 25052307);
                Exit;
            end;
            if ElementIndex = 0 then
                Result := PDouble(PByte(obj) + PropertyOffset[Index])^
            else
                Result := PDouble(PByte(obj) + PropertyOffset2[Index])^;;
        end;
        TPropertyType.DoubleArrayProperty,
        // TPropertyType.DoubleDArrayProperty,
        TPropertyType.DoubleVArrayProperty,
        TPropertyType.DoubleFArrayProperty,
        TPropertyType.DoubleSymMatrixProperty:
        begin
            doublePtr := NIL;
            if PropertyType[Index] = TPropertyType.DoubleFArrayProperty then
            begin
                doublePtr := PDouble(PByte(obj) + PropertyOffset[Index]);
                count := PropertyOffset2[Index]
            end
            else if TPropertyFlag.SizeIsFunction in PropertyFlags[Index] then
                count := TIntegerPropertyFunction(Pointer(PropertyOffset3[Index]))(obj) //TODO: check if we can use a simple flag for this
            else
            if PropertyType[Index] = TPropertyType.DoubleSymMatrixProperty then
                count := PInteger(PByte(obj) + PropertyOffset3[Index])^
            else
                count := PInteger(PByte(obj) + PropertyOffset2[Index])^;

            if (ElementIndex < 0) or (ElementIndex >= count) then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid index (%d). Expected range: 0-%d.',
                        [TDSSObject(obj).FullName(), PropertyName[Index], ElementIndex, count - 1]
                    , 25052307);
                Exit;
            end;

            if TPropertyFlag.ReadByFunction in PropertyFlags[Index] then
            begin
                doublePtr := @Result;
                TDoublesPropertyFunction(Pointer(PropertyReadFunction[Index]))(obj, doublePtr, NIL, ElementIndex);
                if PropertyScale[Index] <> 1 then
                    Result := Result / PropertyScale[Index];
                Exit;
            end;
            
            if doublePtr = NIL then
                doublePtr := PPDouble(PByte(obj) + PropertyOffset[Index])^;

            if PropertyType[Index] = TPropertyType.DoubleSymMatrixProperty then
            begin
                count := count * count;
            end;

            if (count <= 0) or (doublePtr = NIL) then
                Exit;

            inc(doublePtr, ElementIndex);
            if PropertyScale[Index] <> 1 then
            begin
                Result := doublePtr^ / PropertyScale[Index];
            end
            else
            begin
                Result := doublePtr^;
            end;
        end;
        TPropertyType.ComplexPartSymMatrixProperty:
        begin
            if TPropertyFlag.ScaledByFunction in PropertyFlags[Index] then
                scale := TPropertyScaleFunction(Pointer(PropertyOffset2[Index]))(obj, True) // True = Getter scale
            else
                scale := PropertyScale[Index];

            mat := PCMatrix(Pointer(PByte(obj) + PropertyOffset[Index]))^;
            if mat = NIL then
                Exit;

            count := mat.order * mat.order;
            if (ElementIndex < 0) or (ElementIndex >= count) then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid index (%d). Expected range: 0-%d.',
                        [TDSSObject(obj).FullName(), PropertyName[Index], ElementIndex, count - 1]
                    , 25052307);
                Exit;
            end;

            c := PComplex(mat.GetValuesArrayPtr(count));
            Inc(c, elementIndex);
            if TPropertyFlag.ImagPart in PropertyFlags[Index] then
            begin
                Result := c^.im / scale;
            end
            else
            begin
                Result := c^.re / scale;
            end;
        end;
        TPropertyType.DoubleOnStructArrayProperty, // shortcut
        TPropertyType.DoubleOnArrayProperty: // shortcut
        begin
            // Number of items
            count := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;
            if count <= 0 then
                Exit;

            if (ElementIndex < 0) or (ElementIndex >= count) then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid index (%d). Expected range: 0-%d.',
                        [TDSSObject(obj).FullName(), PropertyName[Index], ElementIndex, count - 1]
                    , 25052307);
                Exit;
            end;

            scale := PropertyScale[Index];
            if PropertyType[Index] = TPropertyType.DoubleOnStructArrayProperty then
            begin
                step := PropertyStructArrayStep;
                doublePtr := PDouble(
                    PPByte(PByte(obj) + PropertyStructArrayOffset)^ + // Pointer to the pointer struct array
                    PropertyOffset[Index] // base field
                );
            end
            else
            begin
                step := SizeOf(Double);
                doublePtr := PDouble(
                    PPByte(PByte(obj) + PropertyOffset[Index])^ // Pointer to the pointer array
                );
            end;
            doublePtr := PDouble(ptruint(doublePtr) + step * ElementIndex);
            if scale <> 1 then
            begin
                Result := doublePtr^ / scale;
            end
            else
            begin
                Result := doublePtr^;
            end;
        end;
        TPropertyType.DoubleArrayOnStructArrayProperty:
        begin
            // Number of items
            count := PInteger(PByte(obj) + PropertyOffset2[Index])^;
            if count <= 0 then
                Exit;

            if (ElementIndex < 0) or (ElementIndex >= count) then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid index (%d). Expected range: 0-%d.',
                        [TDSSObject(obj).FullName(), PropertyName[Index], ElementIndex, count - 1]
                    , 25052307);
                Exit;
            end;

            // Pointer to the first of the target fields
            doublePtr := PDouble(
                PPByte(PByte(obj) + PropertyStructArrayOffset)^ +
                PropertyOffset[Index]
            );
            scale := PropertyScale[Index];
            doublePtr := PDouble(ptruint(doublePtr) + PropertyStructArrayStep * ElementIndex);
            Result := doublePtr^ / scale;
        end;
    end;
end;

function TDSSClassHelper.GetObjIntegerArrayElement(ptr: Pointer; Index: Integer; ElementIndex: Integer): Integer;
// Transformer/AutoTrans/XfmrCode.NumTaps, Transformer/AutoTrans/XfmrCode.Conns: All have element versions maybe we could reuse it
// Capacitor.States/Fuse.Normal/Fuse.State: whole array, can change single element without issues
var
    integerPtr: PInteger;
    count, step: Integer;
    obj: TDSSObject;
    ValueCount: Array[0..3] of TAPISize;
begin
    Result := -1;
    if not ((Index > 0) and (Index <= NumProperties) and (PropertyOffset[Index] <> -1)) then
    begin
        Exit;
    end;
    obj := TDSSObject(ptr);

    case PropertyType[Index] of
        TPropertyType.IntegerArrayProperty:
        begin
            count := PInteger(PByte(obj) + PropertyOffset2[Index])^;
            if (ElementIndex < 0) or (ElementIndex >= count) then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid index (%d). Expected range: 0-%d.',
                        [TDSSObject(obj).FullName(), PropertyName[Index], ElementIndex, count - 1]
                    , 25052305);
                Exit;
            end;
            integerPtr := PPInteger(PByte(obj) + PropertyOffset[Index])^;
            inc(integerPtr, ElementIndex);
            Result := integerPtr^;
        end;
        TPropertyType.MappedStringEnumArrayProperty:
        begin
            if (TPropertyFlag.SizeIsFunction in PropertyFlags[Index]) then
                count := TIntegerPropertyFunction(Pointer(PropertyOffset3[Index]))(obj)
            else
                count := PropertyOffset3[Index];

            if count <= 0 then
                Exit;

            if (ElementIndex < 0) or (ElementIndex >= count) then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid index (%d). Expected range: 0-%d.',
                        [TDSSObject(obj).FullName(), PropertyName[Index], ElementIndex, count - 1]
                    , 25052305);
                Exit;
            end;

            if not (TPropertyFlag.ReadByFunction in PropertyFlags[Index]) then
            begin
                integerPtr := PPInteger(PByte(obj) + PropertyOffset[Index])^;
                inc(integerPtr, ElementIndex);
                Result := integerPtr^;
            end
            else
            begin
                ValueCount[0] := 1;
                ValueCount[1] := 1;
                integerPtr := PInteger(@Result);
                TIntegersPropertyFunction(PropertyReadFunction[Index])(obj, integerPtr, @ValueCount[0], ElementIndex);
            end;            
        end;
        TPropertyType.MappedStringEnumArrayOnStructArrayProperty:
        begin
            // Number of items
            count := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;
            if count <= 0 then
                Exit;

            // Pointer to the first of the target fields
            integerPtr := PInteger(
                PPByte(PByte(obj) + PropertyStructArrayOffset)^ +
                PropertyOffset[Index]
            );

            if (ElementIndex < 0) or (ElementIndex >= count) then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid index (%d). Expected range: 0-%d.',
                        [TDSSObject(obj).FullName(), PropertyName[Index], ElementIndex, count - 1]
                    , 25052305);
                Exit;
            end;
            integerPtr := PInteger(ptruint(integerPtr) + ElementIndex * PropertyStructArrayStep);
            Result := integerPtr^;
        end;
        TPropertyType.MappedStringEnumProperty, // shortcut
        TPropertyType.IntegerOnStructArrayProperty, // shortcut
        TPropertyType.MappedStringEnumOnStructArrayProperty: // shortcut
        begin
            if (PropertyType[Index] = TPropertyType.MappedStringEnumProperty) and not (TPropertyFlag.OnArray in PropertyFlags[Index]) then
                Exit;

            count := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;
            if count <= 0 then
                Exit;

            if (PropertyType[Index] = TPropertyType.MappedStringEnumProperty) and (TPropertyFlag.OnArray in PropertyFlags[Index]) then
            begin
                step := SizeOf(Integer);
                integerPtr := PInteger(PPByte(PByte(obj) + PropertyOffset[Index])^);
            end
            else
            begin
                step := PropertyStructArrayStep;
                integerPtr := PInteger(
                    PPByte(PByte(obj) + PropertyStructArrayOffset)^ +
                    PropertyOffset[Index]
                );
            end;

            if (ElementIndex < 0) or (ElementIndex >= count) then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid index (%d). Expected range: 0-%d.',
                        [TDSSObject(obj).FullName(), PropertyName[Index], ElementIndex, count - 1]
                    , 25052305);
                Exit;
            end;
            integerPtr := PInteger(ptruint(integerPtr) + ElementIndex * step);
            Result := integerPtr^;
        end;
    end;
end;

function TDSSClassHelper.GetObjStringArrayElement(obj: Pointer; Index: Integer; ElementIndex: Integer): String;
    // Transformer/AutoTrans/XfmrCode.Conns as str: All have element versions maybe we could reuse it
    // Fuse.Normal/Fuse.State: whole array, can change single element without issues
    // Line/LineGeometry.Conductors as str
var
    intVal, count: Integer;
    // step: Integer;
    stringList: TStringList;
    ptype: TPropertyType;
    integerPtr: PInteger;
    // stringPtr: PString;
    otherObjPtr: TDSSObjectPtr;
    ValueCount: Array[0..3] of TAPISize;
    // ObjResultCount: Array[0..3] of TAPISize;
begin
    Result := '';
    if not ((Index > 0) and (Index <= NumProperties) and (PropertyOffset[Index] <> -1)) then
    begin
        Exit;
    end;
    ptype := PropertyType[Index];
    case ptype of
        TPropertyType.BusesOnStructArrayProperty,
        TPropertyType.BusOnStructArrayProperty: // allow this one as a shortcut
        begin
            // Number of items
            count := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;
            if count <= 0 then
                Exit;
            if (ElementIndex < 0) or (ElementIndex >= count) then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid index (%d). Expected range: 0-%d.',
                        [TDSSObject(obj).FullName(), PropertyName[Index], ElementIndex, count - 1]
                    , 25052306);
                Exit;
            end;
            Result := TDSSCktElement(obj).GetBus(ElementIndex + 1);
        end;
        TPropertyType.StringListProperty:
        begin
            if TPropertyFlag.ReadByFunction in PropertyFlags[Index] then
                stringList := TStringListPropertyFunction(Pointer(PropertyReadFunction[Index]))(obj) //TODO: read single item
            else
                stringList := PStringList(PByte(obj) + PropertyOffset[Index])^;

            if stringList = NIL then
                Exit;

            count := stringList.Count;
            if (ElementIndex < 0) or (ElementIndex >= count) then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid index (%d). Expected range: 0-%d.',
                        [TDSSObject(obj).FullName(), PropertyName[Index], ElementIndex, count - 1]
                    , 25052306);
                Exit;
            end;
            Result := stringList.Strings[ElementIndex];
            if TPropertyFlag.ReadByFunction in PropertyFlags[Index] then
                stringList.Free();
        end;
        TPropertyType.MappedStringEnumProperty, // shortcut
        TPropertyType.MappedStringEnumOnStructArrayProperty: // shortcut
        begin
            if (PropertyType[Index] = TPropertyType.MappedStringEnumProperty) and not (TPropertyFlag.OnArray in PropertyFlags[Index]) then
                Exit;

            count := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;
            if count <= 0 then
                Exit;

            if (ElementIndex < 0) or (ElementIndex >= count) then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid index (%d). Expected range: 0-%d.',
                        [TDSSObject(obj).FullName(), PropertyName[Index], ElementIndex, count - 1]
                    , 25052306);
                Exit;
            end;

            if (PropertyType[Index] = TPropertyType.MappedStringEnumProperty) and (TPropertyFlag.OnArray in PropertyFlags[Index]) then
            begin
                // step := SizeOf(Integer);
                integerPtr := PInteger(PPByte(PByte(obj) + PropertyOffset[Index])^);
            end
            else
            begin
                // step := PropertyStructArrayStep;
                integerPtr := PInteger(
                    PPByte(PByte(obj) + PropertyStructArrayOffset)^ +
                    PropertyOffset[Index]
                );
            end;
            integerPtr := PInteger(ptruint(integerPtr) + PropertyStructArrayStep * ElementIndex);
            Result := TDSSEnum(Pointer(PropertyOffset2[Index])).OrdinalToString(integerPtr^);
        end;

        TPropertyType.DSSObjectReferenceProperty:
        begin
            if not (TPropertyFlag.OnArray in PropertyFlags[Index]) then
                Exit;

            count := PInteger(PtrUint(obj) + PropertyStructArrayCountOffset)^;
            if count <= 0 then
                Exit;

            otherObjPtr := TDSSObjectPtr(PPByte(PtrUint(obj) + PropertyOffset[Index])^);

            if (ElementIndex < 0) or (ElementIndex >= count) then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid index (%d). Expected range: 0-%d.',
                        [TDSSObject(obj).FullName(), PropertyName[Index], ElementIndex, count - 1]
                    , 25052306);
                Exit;
            end;
            inc(otherObjPtr, ElementIndex);
            if TPropertyFlag.FullNameAsArray in PropertyFlags[Index] then
            begin
                if otherObjPtr^ <> NIL then
                    Result := otherObjPtr^.FullName()
                else
                    Result := '';
            end
            else
            begin
                if otherObjPtr^ <> NIL then
                    Result := otherObjPtr^.Name()
                else
                    Result := '';
            end;
        end;
        TPropertyType.DSSObjectReferenceArrayProperty:
        begin
            if TPropertyFlag.ReadByFunction in PropertyFlags[Index] then
            begin
                // ObjResultCount[0] := 0;
                // ObjResultCount[1] := 0;
                // if DSS_EXTENSIONS_ARRAY_DIMS then
                // begin
                //     ObjResultCount[2] := 0;
                //     ObjResultCount[3] := 0;
                // end;
                // TObjRefsPropertyFunction(Pointer(PropertyReadFunction[Index]))(obj, PPointer(@otherObjPtr), PAPISize(ObjResultCount), ElementIndex);
                // count := ObjResultCount[0];
            end
            else
            begin
                // Number of items
                count := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;
                // Start of array
                otherObjPtr := TDSSObjectPtrPtr((PtrUint(obj) + PtrUint(PropertyOffset[Index])))^;
            end;

            if (ElementIndex < 0) or (ElementIndex >= count) then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid index (%d). Expected range: 0-%d.',
                        [TDSSObject(obj).FullName(), PropertyName[Index], ElementIndex, count - 1]
                    , 25052306);
                Exit;
            end;
            inc(otherObjPtr, ElementIndex);

            if otherObjPtr^ <> NIL then
            begin
                if (PropertyOffset2[Index] = 0) or (TPropertyFlag.FullNameAsArray in PropertyFlags[Index]) then
                    Result := otherObjPtr^.FullName()
                else
                    Result := otherObjPtr^.Name()
            end
            else
            begin
                Result := '';
            end;
        end;
        TPropertyType.MappedStringEnumArrayProperty:
        begin
            if (TPropertyFlag.SizeIsFunction in PropertyFlags[Index]) then
                count := TIntegerPropertyFunction(Pointer(PropertyOffset3[Index]))(obj)
            else
                count := PropertyOffset3[Index];

            if count <= 0 then
                Exit;

            if (ElementIndex < 0) or (ElementIndex >= count) then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid index (%d). Expected range: 0-%d.',
                        [TDSSObject(obj).FullName(), PropertyName[Index], ElementIndex, count - 1]
                    , 25052306);
                Exit;
            end;

            integerPtr := PPInteger(PByte(obj) + PropertyOffset[Index])^;
            if not (TPropertyFlag.ReadByFunction in PropertyFlags[Index]) then
            begin
                integerPtr := PPInteger(PByte(obj) + PropertyOffset[Index])^;
                if integerPtr = NIL then
                begin
                    Result := '';
                    Exit;
                end;
                inc(integerPtr, ElementIndex);
            end
            else
            begin
                ValueCount[0] := 1;
                ValueCount[1] := 1;
                integerPtr := PInteger(@intVal);
                TIntegersPropertyFunction(PropertyReadFunction[Index])(obj, integerPtr, ValueCount, ElementIndex);
            end;            
            Result := TDSSEnum(Pointer(PropertyOffset2[Index])).OrdinalToString(integerPtr^);
        end;
        TPropertyType.MappedStringEnumArrayOnStructArrayProperty:
        begin
            // Number of items
            count := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;

            if count <= 0 then
                Exit;

            if (ElementIndex < 0) or (ElementIndex >= count) then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid index (%d). Expected range: 0-%d.',
                        [TDSSObject(obj).FullName(), PropertyName[Index], ElementIndex, count - 1]
                    , 25052306);
                Exit;
            end;

            // Pointer to the first of the target fields
            integerPtr := PInteger(
                PPByte(PByte(obj) + PropertyStructArrayOffset)^ +
                PropertyOffset[Index]
            );

            integerPtr := PInteger(ptruint(integerPtr) + PropertyStructArrayStep * elementIndex);
            Result := TDSSEnum(Pointer(PropertyOffset2[Index])).OrdinalToString(integerPtr^);
        end;
    end;
end;

function TDSSClassHelper.GetObjObjectArrayElement(ptr: Pointer; Index: Integer; ElementIndex: Integer): TDSSObject;
// Currently used only by Line.Conductors, LineGeometry.Conductors
var
    otherObjPtr: TDSSObjectPtr;
    maxCount: Integer;
    flags: TPropertyFlags;
    obj: TDSSObject;
begin
    Result := NIL;
    obj := TDSSObject(ptr);
    flags := PropertyFlags[Index];
    if TPropertyType.DSSObjectReferenceArrayProperty <> PropertyType[Index] then
    begin
        if (PropertyArrayAlternative[Index] = 0) then
        begin
            Exit;
        end;

        Index := PropertyArrayAlternative[Index];
        if TPropertyType.DSSObjectReferenceArrayProperty <> PropertyType[Index] then
        begin
            Exit;
        end;
    end;

    if TPropertyFlag.ReadByFunction in flags then
    begin
        DoSimpleMsg(
            '%s.%s: Cannot get individual elements of this property.',
                [TDSSObject(obj).FullName(), PropertyName[Index]]
            , 25052304);
        Exit;
    end;

    // Number of items
    maxCount := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;

    if maxCount < 1 then
    begin
        DoSimpleMsg(
            '%s.%s: No objects are expected! Check if the order of property assignments is correct.',
                [TDSSObject(obj).FullName(), PropertyName[Index]]
            , 402);
        Exit;
    end;
    if (ElementIndex < 0) or (ElementIndex >= maxCount) then
    begin
        DoSimpleMsg(
            '%s.%s: Invalid index (%d). Expected range: 0-%d.',
                [TDSSObject(obj).FullName(), PropertyName[Index], ElementIndex, maxCount - 1]
            , 25052303);
        Exit;
    end;

    // Directly to the element position
    otherObjPtr := TDSSObjectPtrPtr((PtrUint(obj) + PtrUint(PropertyOffset[Index])))^;
    inc(otherObjPtr, ElementIndex);

    Result := otherObjPtr^;
end;

procedure TDSSClassHelper.SetObjDoubleArrayElement(ptr: Pointer; Index: Integer; ElementIndex: Integer; Value: Double; setterFlags: TDSSPropertySetterFlags);
// LOTS of properties (91+ total)
var
    maxSize, Norder, intVal, step: Integer;
    positionPtr, sizePtr: PInteger;
    scale: Double;
    doublePtr: PDouble;
    dataPtr: PPDouble = NIL;
    complexPtr: PComplex;
    ptype: TPropertyType;
    flags: TPropertyFlags;
    mat: TCMatrix;
    obj: TDSSObject;

    function checkSize(): Boolean;
    begin
        Result := false;
        if (ElementIndex < 0) or (ElementIndex >= maxSize) then
        begin
            DoSimpleMsg(
                '%s.%s: Invalid index (%d). Expected range: 0-%d.',
                    [TDSSObject(obj).FullName(), PropertyName[Index], ElementIndex, maxSize - 1]
                , 25052309);
            Exit;
        end;
        Result := true;
    end;    
begin
    if (PropertyArrayAlternative[Index] <> 0) then
    begin
        Index := PropertyArrayAlternative[Index];
    end;
    obj := TDSSObject(ptr);
    ptype := PropertyType[Index];
    flags := PropertyFlags[Index];

    if (TPropertyFlag.ConditionalReadOnly in flags) and ObjectReadOnlyFunc(obj) then
    begin
        if (DSS_EXTENSIONS_COMPAT and ord(DSSCompatFlag.PermissiveProperties)) = 0 then
        begin
            DoSimpleMsg(
                '%s.%s: This DSS property is currently read-only.',
                [obj.FullName(), PropertyName[Index]],
                2024105);
        end;
        Exit;
    end;

    // Note: If the users tries to write to data from a shared memory slice, it will crash with a seg fault and that's expected.

    case ptype of
        TPropertyType.ComplexProperty:
        begin
            maxSize := 2;
            if not checkSize() then
                Exit;
            complexPtr := PComplex(PByte(obj) + PropertyOffset[Index]);
            if ElementIndex = 0 then
            begin
                complexPtr^.re := Value;
            end
            else
            begin
                complexPtr^.im := Value;
            end;
        end;
        TPropertyType.ComplexPartsProperty:
        begin
            maxSize := 2;
            if not checkSize() then
                Exit;
            if ElementIndex = 0 then
            begin
                doublePtr := PDouble(PByte(obj) + PropertyOffset[Index]);
                doublePtr^ := Value;
            end
            else
            begin
                doublePtr := PDouble(PByte(obj) + PropertyOffset2[Index]);
                doublePtr^ := Value;
            end;
        end;
        TPropertyType.DoubleSymMatrixProperty:
        begin
            scale := PropertyScale[Index];
            Norder := PInteger(PByte(obj) + PropertyOffset3[Index])^; // e.g. Fnphases
            dataPtr := PPDouble(PByte(obj) + PropertyOffset[Index]);
            maxSize := (Norder * Norder);
            if not checkSize() then
                Exit;

            doublePtr := PPDouble(dataPtr)^;
            if doublePtr = NIL then
            begin
                ReAllocMem(dataPtr^, 0);
                doublePtr := Allocmem(Sizeof(Double) * Norder * Norder);
                dataPtr^ := doublePtr;
            end;

            Inc(doublePtr, ElementIndex);
            doublePtr^ := Value * scale;
        end;
        TPropertyType.ComplexPartSymMatrixProperty:
        begin
            if TPropertyFlag.ScaledByFunction in flags then
                scale := TPropertyScaleFunction(Pointer(PropertyOffset2[Index]))(obj, False) // False = Setter scale
            else
                scale := PropertyScale[Index];

            mat := PCMatrix(Pointer(PByte(obj) + PropertyOffset[Index]))^;
            doublePtr := PDouble(mat.GetValuesArrayPtr(Norder));
            if TPropertyFlag.ImagPart in flags then
                Inc(doublePtr);

            maxSize := Norder * Norder;
            if not checkSize() then
                Exit;

            Inc(doublePtr, ElementIndex * 2);
            doublePtr^ := Value * scale;
        end;
        TPropertyType.DoubleArrayProperty,
        // TPropertyType.DoubleDArrayProperty,
        TPropertyType.DoubleFArrayProperty,
        TPropertyType.DoubleVArrayProperty:
        begin
            scale := PropertyScale[Index];

            sizePtr := NIL;
            if TPropertyFlag.SizeIsFunction in flags then
            begin
                intVal := TIntegerPropertyFunction(Pointer(PropertyOffset3[Index]))(obj);
                sizePtr := @intVal;
            end
            else
            if (ptype <> TPropertyType.DoubleFArrayProperty) then
            begin
                sizePtr := PInteger(PByte(obj) + PropertyOffset2[Index]); // Size pointer
            end;

            if TPropertyFlag.WriteByFunction in flags then
            begin
                // doublePtr := Value;
            end
            else
            begin
                dataPtr := PPDouble(PByte(obj) + PropertyOffset[Index]);
                if (ptype <> TPropertyType.DoubleFArrayProperty) then
                    doublePtr := dataPtr^
                else
                    doublePtr := PDouble(dataPtr);
            end;

            if ((ptype = TPropertyType.DoubleArrayProperty) or (ptype = TPropertyType.DoubleVArrayProperty)) and (doublePtr = NIL) then
            begin
                // If not initialized, allocate here.
                // Note that this should not be used with dynamic arrays
                ReAllocmem(dataPtr^, Sizeof(Double) * sizePtr^);
                doublePtr := dataPtr^;
            end;

            case ptype of
                TPropertyType.DoubleArrayProperty,
                // TPropertyType.DoubleDArrayProperty,
                TPropertyType.DoubleVArrayProperty:
                begin
                    maxSize := sizePtr^;
                    if not checkSize() then
                        Exit;
                    Inc(doublePtr, ElementIndex);
                    doublePtr^ := Value * scale;
                end;
                TPropertyType.DoubleFArrayProperty:
                begin
                    maxSize := PropertyOffset2[Index];
                    if not checkSize() then
                        Exit;
                    if not (TPropertyFlag.WriteByFunction in flags) then
                    begin
                        Inc(doublePtr, ElementIndex);
                        doublePtr^ := Value * scale;
                    end;
                end;
            end;

            if TPropertyFlag.WriteByFunction in flags then
            begin
                TWriteDoublesPropertyFunction(Pointer(PropertyWriteFunction[Index]))(obj, @Value, 0, ElementIndex)
            end
        end;
        TPropertyType.DoubleOnStructArrayProperty, // shortcut
        TPropertyType.DoubleOnArrayProperty: // shortcut
        begin
            // Number of items
            maxSize := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;
            if not checkSize() then
                Exit;
            if PropertyType[Index] = TPropertyType.DoubleOnStructArrayProperty then
            begin
                step := PropertyStructArrayStep;
                doublePtr := PDouble(
                    PPByte(PByte(obj) + PropertyStructArrayOffset)^ + // Pointer to the pointer struct array
                    PropertyOffset[Index] // base field
                );
            end
            else
            begin
                step := SizeOf(Double);
                doublePtr := PDouble(
                    PPByte(PByte(obj) + PropertyOffset[Index])^ // Pointer to the pointer array
                );
            end;

            scale := PropertyScale[Index];
            doublePtr := PDouble(PByte(doublePtr) + step * ElementIndex);
            doublePtr^ := Value * scale;
        end;
        TPropertyType.DoubleArrayOnStructArrayProperty:
        begin
            // Number of items
            maxSize := PInteger(PByte(obj) + PropertyOffset2[Index])^;
            if not checkSize() then
                Exit;

            // Current position
            positionPtr := PInteger(PByte(obj) + PropertyStructArrayIndexOffset);

            // Pointer to the first of the target fields
            doublePtr := PDouble(
                PPByte(PByte(obj) + PropertyStructArrayOffset)^ + PropertyOffset[Index]
            );

            scale := PropertyScale[Index];
            doublePtr := PDouble(PByte(doublePtr) + PropertyStructArrayStep * ElementIndex);
            doublePtr^ := Value * scale;
            positionPtr^ := ElementIndex + 1; // match the effective behavior of the original code
        end;
    end;
end;

procedure TDSSClassHelper.SetObjIntegerArrayElement(ptr: Pointer; Index: Integer; ElementIndex: Integer; Value: Integer; setterFlags: TDSSPropertySetterFlags);
// Transformer/AutoTrans/XfmrCode.NumTaps, Transformer/AutoTrans/XfmrCode.Conns: All have element versions maybe we could reuse it
// Capacitor.States/Fuse.Normal/Fuse.State: whole array, can change single element without issues
var
    maxSize, step: Integer;
    integerPtr, positionPtr, sizePtr: PInteger;
    dataPtr: PPInteger;
    flags: TPropertyFlags;
    obj: TDSSObject;

    function checkSize(): Boolean;
    begin
        if (ElementIndex < 0) or (ElementIndex >= maxSize) then
        begin
            Result := false;
            DoSimpleMsg(
                '%s.%s: Invalid index (%d). Expected range: 0-%d.',
                    [TDSSObject(obj).FullName(), PropertyName[Index], ElementIndex, maxSize - 1]
                , 25052308);
            Exit;
        end;
        Result := true;
    end;

begin
    if (PropertyArrayAlternative[Index] <> 0) then
    begin
        Index := PropertyArrayAlternative[Index];
    end;
    obj := TDSSObject(ptr);
    flags := PropertyFlags[Index];

    if (TPropertyFlag.ConditionalReadOnly in flags) and ObjectReadOnlyFunc(obj) then
    begin
        if (DSS_EXTENSIONS_COMPAT and ord(DSSCompatFlag.PermissiveProperties)) = 0 then
        begin
            DoSimpleMsg(
                '%s.%s: This DSS property is currently read-only.',
                [obj.FullName(), PropertyName[Index]],
                2024105);
        end;
        Exit;
    end;

    case PropertyType[Index] of
        TPropertyType.IntegerArrayProperty:
        begin
            sizePtr := PInteger(PByte(obj) + PropertyOffset2[Index]);
            dataPtr := PPInteger(PByte(obj) + PropertyOffset[Index]);
            maxSize := sizePtr^;
            if not checkSize() then
                Exit;
                
            if dataPtr^ = NIL then
            begin
                // If not initialized, allocate here.
                // Note that this should not be used with dynamic arrays
                ReAllocmem(dataPtr^, Sizeof(Integer) * maxSize);
            end;
            integerPtr := dataPtr^;
            inc(integerPtr, ElementIndex);
            integerPtr^ := Value;
        end;
        TPropertyType.MappedStringEnumArrayProperty:
        begin
            if (TPropertyFlag.SizeIsFunction in flags) then
                maxSize := TIntegerPropertyFunction(Pointer(PropertyOffset3[Index]))(obj)
            else
                maxSize := PropertyOffset3[Index];

            if not checkSize() then
                Exit;

            // Validate item before copying
            if not TDSSEnum(Pointer(PropertyOffset2[Index])).IsOrdinalValid(Value) then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid ordinal (%d) for enumeration (%s).', 
                    [TDSSObject(obj).FullName(), PropertyName[Index], Value, TDSSEnum(Pointer(PropertyOffset2[Index])).Name],
                25052314);
                Exit;
            end;

            if not (TPropertyFlag.WriteByFunction in flags) then
            begin
                integerPtr := PPInteger(PByte(obj) + PropertyOffset[Index])^;
                inc(integerPtr, ElementIndex);
                integerPtr^ := Value;
            end
            else
            begin
                TWriteIntegersPropertyFunction(PropertyWriteFunction[Index])(obj, @Value, 1, ElementIndex);
            end;
        end;
        TPropertyType.MappedStringEnumArrayOnStructArrayProperty:
        begin
            // Number of items
            maxSize := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;

            if not checkSize() then
                Exit;

            // Validate item before copying
            if not TDSSEnum(Pointer(PropertyOffset2[Index])).IsOrdinalValid(Value) then
            begin
                DoSimpleMsg(
                    '%s.%s: Invalid ordinal (%d) for enumeration (%s).', 
                    [TDSSObject(obj).FullName(), PropertyName[Index], Value, TDSSEnum(Pointer(PropertyOffset2[Index])).Name],
                25052315);
                Exit;
            end;

            // Current position
            positionPtr := PInteger(PByte(obj) + PropertyStructArrayIndexOffset);

            // Pointer to the first of the target fields
            integerPtr := PInteger(PPByte(PByte(obj) + PropertyStructArrayOffset)^ + PropertyOffset[Index]);
            integerPtr := PInteger(ptruint(integerPtr) + ElementIndex * PropertyStructArrayStep);
            integerPtr^ := Value;
            positionPtr^ := ElementIndex + 1; // match the effective behavior of the original code
        end;
        TPropertyType.MappedStringEnumProperty, // shortcut
        TPropertyType.IntegerOnStructArrayProperty, // shortcut
        TPropertyType.MappedStringEnumOnStructArrayProperty: // shortcut
        begin
            if (PropertyType[Index] = TPropertyType.MappedStringEnumProperty) and not (TPropertyFlag.OnArray in PropertyFlags[Index]) then
                Exit;

            // Number of items
            maxSize := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;

            if not checkSize() then
                Exit;

            if (PropertyType[Index] = TPropertyType.MappedStringEnumProperty) and (TPropertyFlag.OnArray in PropertyFlags[Index]) then
            begin
                step := SizeOf(Integer);
                integerPtr := PInteger(PPByte(PByte(obj) + PropertyOffset[Index])^);
            end
            else
            begin
                step := PropertyStructArrayStep;
                integerPtr := PInteger(
                    PPByte(PByte(obj) + PropertyStructArrayOffset)^ +
                    PropertyOffset[Index]
                );
            end;

            // Validate enum item before copying
            if TPropertyType.IntegerOnStructArrayProperty <> PropertyType[Index] then
            begin
                if not TDSSEnum(Pointer(PropertyOffset2[Index])).IsOrdinalValid(Value) then
                begin
                    DoSimpleMsg(
                        '%s.%s: Invalid ordinal (%d) for enumeration (%s).', 
                        [TDSSObject(obj).FullName(), PropertyName[Index], Value, TDSSEnum(Pointer(PropertyOffset2[Index])).Name],
                    25052316);
                    Exit;
                end;
            end;
            integerPtr := PPInteger(PByte(obj) + PropertyOffset[Index])^;
            integerPtr := PInteger(ptruint(integerPtr) + ElementIndex * step);
            integerPtr^ := Value;
        end;
    end;
end;

procedure TDSSClassHelper.SetObjStringArrayElement(ptr: Pointer; Index: Integer; ElementIndex: Integer; Value: String; setterFlags: TDSSPropertySetterFlags); //TODO
begin
    // Transformer/AutoTrans/XfmrCode.Conns as str: All have element versions maybe we could reuse it
    // Fuse.Normal/Fuse.State: whole array, can change single element without issues
    // Line/LineGeometry.Conductors as str
    // States for Fuse, and future Relay, Recloser, SwtControl.
    DoSimpleMsg(
        '%s.%s: NOT IMPLEMENTED! Cannot set individual elements of this property (yet).',
            [TDSSObject(ptr).FullName(), PropertyName[Index]]
        , 99999999);
end;

procedure TDSSClassHelper.SetObjObjectArrayElement(ptr: Pointer; Index: Integer; ElementIndex: Integer; Value: TDSSObject; setterFlags: TDSSPropertySetterFlags);
// Note: there is some duplication between this and ParseObjPropertyValue
var
    otherObjPtr: TDSSObjectPtr;
    maxCount: Integer;
    positionPtr: PInteger;
    flags: TPropertyFlags;
    obj: TDSSObject;
begin
    // Currently used only by Line.Conductors, LineGeometry.Conductors
    obj := TDSSObject(ptr);
    flags := PropertyFlags[Index];
    if TPropertyType.DSSObjectReferenceArrayProperty <> PropertyType[Index] then
    begin
        if (PropertyArrayAlternative[Index] = 0) then
        begin
            Exit;
        end;

        Index := PropertyArrayAlternative[Index];
        if TPropertyType.DSSObjectReferenceArrayProperty <> PropertyType[Index] then
        begin
            Exit;
        end;
    end;

    if TPropertyFlag.WriteByFunction in flags then
    begin
        TWriteObjRefsPropertyFunction(PropertyWriteFunction[Index])(obj, PPointer(@Value), -1, setterFlags, ElementIndex);
        Exit;
    end;

    // Number of items
    maxCount := PInteger(PByte(obj) + PropertyStructArrayCountOffset)^;

    if maxCount < 1 then
    begin
        DoSimpleMsg(
            '%s.%s: No objects are expected! Check if the order of property assignments is correct.',
                [TDSSObject(obj).FullName(), PropertyName[Index]]
            , 402);
        Exit;
    end;
    if (ElementIndex < 0) or (ElementIndex >= maxCount) then
    begin
        DoSimpleMsg(
            '%s.%s: Invalid index (%d). Expected range: 0-%d.',
                [TDSSObject(obj).FullName(), PropertyName[Index], ElementIndex, maxCount - 1]
            , 25052301);
        Exit;
    end;

    // Current position
    positionPtr := NIL;
    if (PropertyStructArrayIndexOffset2 <> 0) or (PropertyStructArrayIndexOffset <> 0)  then
    begin
        if TPropertyFlag.AltIndex in flags then
            positionPtr := PInteger(PByte(obj) + PropertyStructArrayIndexOffset2)
        else
            positionPtr := PInteger(PByte(obj) + PropertyStructArrayIndexOffset);
    end;

    // Directly to the element position
    otherObjPtr := TDSSObjectPtrPtr((PtrUint(obj) + PtrUint(PropertyOffset[Index])))^;
    inc(otherObjPtr, ElementIndex);

    // Type validation
    if not ValidateObjectClass(obj, PropertyName[Index], TDSSClass(PtrInt(PropertyOffset2[Index])), TDSSObject(Value), (TPropertyFlag.AllowNone in PropertyFlags[Index])) then
        Exit;

    otherObjPtr^ := Value;

    if positionPtr <> NIL then
        positionPtr^ := ElementIndex + 1;
end;

function TDSSClassHelper.ValidateObjectItem(Index: Integer; InputElemName: String; obj: TDSSObject; var otherObj: TDSSObject): Boolean;
var
    elemClassName, validClasses: String;
    flags: TPropertyFlags;
    cls, subcls: TDSSClass;
    elemName: String;
begin
    Result := false;
    elemName := InputElemName;
    cls := Pointer(PropertyOffset2[Index]);
    subcls := cls;
    flags := PropertyFlags[Index];
    if (TPropertyFlag.AllowNoneItem in flags) and (LowerCase(elemName) = 'none') then
    begin
        otherObj := NIL;
        Result := true;
        Exit;
    end;

    if (TPropertyFlag.FullNameAsArray in flags) then
    begin
        ParseObjectClassAndName(DSS, AnsiLowerCase(InputElemName), elemClassName, elemName);
        if elemClassName = '' then
        begin
            validClasses := '';
            if (TPropertyFlag.AllowNoneItem in flags) then
            begin
                DoSimpleMsg('%s.%s: You must define the %s class for all the valid items in the array.',
                    [TDSSObject(obj).FullName(), PropertyName[Index], cls.Name], 10103);
            end
            else
            begin
                DoSimpleMsg('%s.%s: You must define the %s class for all the items in the array.',
                    [TDSSObject(obj).FullName(), PropertyName[Index], cls.Name], 10103);
            end;
            Exit;
        end;
        validClasses := '';
        if cls is TProxyClass then
        begin
            subcls := TProxyClass(cls).GetDSSClass(elemClassName);
            validClasses := ' Valid classes: ' + TProxyClass(cls).TargetClassNamesStr;
        end
        else
        begin
            subcls := cls;
            validClasses := '';
        end;
        if subcls = NIL then
        begin
            DoSimpleMsg('%s.%s: Invalid class (%s) for item.%s', 
                [obj.FullName(), PropertyName[Index], elemClassName, validClasses], 10103);
            Exit;
        end;
    end;

    otherObj := subcls.Find(elemName, False);
    if otherObj = NIL then
    begin
        DoSimpleMsg('%s.%s: %s object "%s" not found.', 
            [obj.FullName(), PropertyName[Index], subcls.Name, InputElemName], 40305);
        Exit;
    end;

    Result := true;
end;

function TDSSClassHelper.FillObjFromJSON(obj: Pointer; json: TJSONObject; joptions: Integer; setterFlags: TDSSPropertySetterFlags): Boolean;
var
    propIndex: Integer;
    // propIndex0: Integer;
    propName: String;
    // jsonProp: TJSONEnum;
    propData: TJSONData = NIL;
    propFlags: TPropertyFlags;
    dssObj: TDSSObject;
    ptype: TPropertyType;
    numChanges: Integer = 0;
    prevInt: Integer;
    i: Integer;
    dynObj: TDynEqPCE;
    dynInitData: TJSONData;
begin
    propIndex := -1;
    Result := false;
    dssObj := TDSSObject(obj);
    if not (TSetterFlag.ImplicitSizes in setterFlags) then
        Include(setterFlags, TSetterFlag.ImplicitSizes);

    for i := 1 to High(AltPropertyOrder) do
    begin
        //TODO: flag to lowercase transform key? legacy etc.?
        //TODO: flag to error on extra keys
        propIndex := AltPropertyOrder[i];
        propName := PropertyNameJSON[propIndex];
        propFlags := PropertyFlags[propIndex];
        ptype := PropertyType[propIndex];
        // WriteLn(dssObj.FullName(), '  -  ', propName, '  -  ', ptype); SysFlushStdIO();
        if (not json.Find(propName, propData)) then
        begin
            if TPropertyFlag.Required in propFlags then
                raise Exception.Create(Format('JSON/%s/%s: required property not provided: "%s".', [Name, dssObj.Name(), propName]));

            continue;
        end;
        if (ptype = TPropertyType.StringSilentROFunctionProperty) or (TPropertyFlag.SilentReadOnly in propFlags) then
        begin
            if (DSS_EXTENSIONS_COMPAT and ord(DSSCompatFlag.PermissiveProperties)) = 0 then
            begin
                DoSimpleMsg(
                    '%s.%s: This DSS property is read-only.',
                    [dssObj.FullName(), propName],
                    2024103);
                Exit;
            end;
            continue; // ignore on compatibility mode...
        end;        

        if propData.IsNull and (not (TPropertyFlag.AllowNone in PropertyFlags[propIndex])) then
            continue;

        // WriteLn('-> ', dssObj.FullName(), '.', propName, ' = ', propData.FormatJSON()); SysFlushStdIO();
        prevInt := 0;
        // Note: propIndex may be replaced/redirected in SetObjPropertyJSONValue
        if (not SetObjPropertyJSONValue(obj, propIndex, joptions, propData, setterFlags, prevInt)) or (DSS.ErrorNumber <> 0) then
        begin
            EndEdit(dssObj, numChanges);
            Exit;
        end;
        dssObj.SetAsNextSeq(propIndex);
        dssObj.PropertySideEffects(propIndex, prevInt, setterFlags);
        // WriteLn('<-'); SysFlushStdIO();
        numChanges += 1;
    end;
    if (dssObj is TDynEqPCE) then
    begin
        dynObj := dssObj as TDynEqPCE;
        dynInitData := json.Extract('DynInit');
        if dynInitData <> NIL then
        begin
            if not (dynInitData is TJSONObject) then
            begin
                dynInitData.Free;
                raise Exception.Create(Format('JSON/%s/%s: if provided, "DynInit" must be a JSON object.', [Name, dssObj.Name()]));
            end;
        end;
        if dynInitData <> NIL then
        begin
            if not dynObj.SetDynVars(DSS.AuxParser, TJSONObject(dynInitData)) then
                dynInitData.Free; // it will only take ownership on success
        end;
    end;
    EndEdit(dssObj, numChanges);
    Result := true;
end;

function ToJSON(c: Complex): TJSONArray;
begin
    Result := TJSONArray.Create([c.re, c.im])
end;


end.

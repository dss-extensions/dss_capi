// SPDX-FileCopyrightText: (C) 2024-2026 Paulo Meira & contributors to DSS-Extensions
// SPDX-License-Identifier: LGPL-3.0-or-later

typedef struct {
    int resType;
    int argType;
    int collectionIdx;
    int funcIdxDim1;
    int funcIdxDim2;
    size_t c_funcOffset;
    void *func;
    size_t attrOffset;
    char const* fname;
} FastDSSFuncInfo;

typedef struct {
    int funcIdxCount;
    int funcIdxFirst;
    int funcIdxNext;
    int funcIdxSetIdx;
    int funcIdxGetIdx;
    int elementType;
    int oddieHasIdx;
    char const* collectionName;
} FastDSSCollectionInfo;

typedef struct {
    AltDSSCAPI* dss;
    void *ctx;
    int32_t *errorPtr;

    char const* collectionName;
    char const* dssClass;
    int collectionIdx;
    bool terminalOwner;
    bool oddieHasIdx;

    int32_t* idxPtr;
    int32_t* idxPtrIt;
    int32_t idxCnt;

    altdss_func_i32_cvp ffirst;
    altdss_func_i32_cvp fnext;
    altdss_func_i32_cvp fcount;
    altdss_func_v_cvp_i32 fsetIdx;
    altdss_func_i32_cvp fgetIdx;
    altdss_func_cstr_cvp fgetName;
    altdss_func_v_cvp_cstr fsetName;

    double fillValue;
    int32_t elementType;
    int32_t mode;
    int32_t limit;
    int32_t settings;

    double** f64Ptr;
    int32_t* f64Dims;

    int32_t** i32Ptr;
    int32_t* i32Dims;

    int8_t** i8Ptr;
    int32_t* i8Dims;

    char*** strPtr;
    int32_t* strDims;

    int32_t *auxi32Ptr;
    void *grDataPtr;
    int32_t *grCountPtr;

    ALTDSS_CAPI_FASTDSSBATCHAUX_FOOTER
} FastDSSBatchAux;

enum {
    fastdss_types_void = 0,
    fastdss_types_u16,
    fastdss_types_f32,
    fastdss_types_f64,
    fastdss_types_f64_f64_i32,
    fastdss_types_gr_f64s,
    fastdss_types_gr_i32s,
    fastdss_types_gr_i8s,
    fastdss_types_gr_z128,
    fastdss_types_gr_z128s,
    fastdss_types_i32,
    fastdss_types_i32_i32,
    fastdss_types_str,
    fastdss_types_strs,
    fastdss_types_z128,
    fastdss_types_z128s,
    fastdss_types_f64s,
    fastdss_types_i32s
};

enum FastDSSCollection {
    Collection_MIN = 0,
    Collection_None = 0,
    Collection_Any = 1,
    Collection_Buses = 2,
    Collection_ActiveClass = 3,
    Collection_PCElements = 4,
    Collection_PDElements = 5,
    Collection_CktElement = 6,
    Collection_Capacitors = 7,
    Collection_CapControls = 8,
    Collection_CNData = 9,
    Collection_Fuses = 10,
    Collection_Generators = 11,
    Collection_GICSources = 12,
    Collection_ISources = 13,
    Collection_LineCodes = 14,
    Collection_LineGeometries = 15,
    Collection_Lines = 16,
    Collection_LineSpacings = 17,
    Collection_Loads = 18,
    Collection_LoadShapes = 19,
    Collection_Meters = 20,
    Collection_Monitors = 21,
    Collection_PVSystems = 22,
    Collection_Reactors = 23,
    Collection_Reclosers = 24,
    Collection_RegControls = 25,
    Collection_Relays = 26,
    Collection_Sensors = 27,
    Collection_Storages = 28,
    Collection_SwtControls = 29,
    Collection_Transformers = 30,
    Collection_TSData = 31,
    Collection_Vsources = 32,
    Collection_WindGens = 33,
    Collection_WireData = 34,
    Collection_XYCurves = 35,
    Collection_MAX = 35
};

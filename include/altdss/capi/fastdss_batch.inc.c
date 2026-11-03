// SPDX-FileCopyrightText: (C) 2024-2026 Paulo Meira & contributors to DSS-Extensions
// SPDX-License-Identifier: LGPL-3.0-or-later

#pragma region SimpleBatch_aux_iteration_functions    
int SimpleBatch_First_Direct(FastDSSBatchAux* batch)
{
    return batch->ffirst(batch->ctx);
}

int SimpleBatch_Next_Direct(FastDSSBatchAux* batch)
{
    return batch->fnext(batch->ctx);
}

int SimpleBatch_Count_Direct(FastDSSBatchAux* batch)
{
    if (batch->fcount)
    {
        return batch->fcount(batch->ctx);
    }
    int cnt = 0;
    int i = batch->ffirst(batch->ctx);
    while (i)
    {
        ++cnt;
        i = batch->fnext(batch->ctx);
    }
    return cnt;
}

int SimpleBatch_First_Bus(FastDSSBatchAux* batch)
{
    return batch->dss->Circuit_SetActiveBusi(batch->ctx, 0) + 1;
}

int SimpleBatch_Next_Bus(FastDSSBatchAux* batch)
{
    return batch->fnext(batch->ctx) + 1;
}

int SimpleBatch_Count_Bus(FastDSSBatchAux* batch)
{
    return batch->fcount(batch->ctx);
}

int SimpleBatch_First_CE(FastDSSBatchAux* batch)
{
    batch->dss->Circuit_SetCktElementIndex(batch->ctx, 0); //0-based
    if (*batch->errorPtr)
    {
        return 0;
    }
    return 1;
}

int SimpleBatch_Next_CE(FastDSSBatchAux* batch)
{
    int idx = batch->dss->CktElement_Get_Handle(batch->ctx); //1-based, already offset
    if (idx >= batch->dss->Circuit_Get_NumCktElements(batch->ctx))
    {
        return 0;
    }
    batch->dss->Circuit_SetCktElementIndex(batch->ctx, idx);
    if (*batch->errorPtr)
    {
        return 0;
    }
    return idx;
}

int SimpleBatch_Count_CE(FastDSSBatchAux* batch)
{
    return batch->dss->Circuit_Get_NumCktElements(batch->ctx);
}

int SimpleBatch_First_Idx(FastDSSBatchAux* batch)
{
    batch->idxPtrIt = batch->idxPtr;
    batch->fsetIdx(batch->ctx, *batch->idxPtrIt++);
    if (*batch->errorPtr)
    {
        return 0;
    }
    return 1;
}

int SimpleBatch_Next_Idx(FastDSSBatchAux* batch)
{
    if ((batch->idxPtrIt - batch->idxPtr) >= batch->idxCnt)
    {
        return 0;
    }
    batch->fsetIdx(batch->ctx, *batch->idxPtrIt++);
    return !(*batch->errorPtr);
}

int SimpleBatch_Count_Idx(FastDSSBatchAux* batch)
{
    return batch->idxCnt;
}

int SimpleBatch_SetupFuncs(FastDSSBatchAux* batch, altdss_func_i32_cvp* ffirst, altdss_func_i32_cvp* fnext, altdss_func_i32_cvp* fcount)
{
    if (batch->idxPtr && batch->idxCnt)
    {
        if (!batch->dss->isAltDSS && batch->oddieHasIdx != 1)
        {
            batch->dss->Error_Set_Description(batch->ctx, "Batch: the target collection does not implement `idx` properties in EPRI's OpenDSS and OpenDSS-C engines. If you want to target elements by index, try the AltDSS engine instead.");
            *batch->errorPtr = -1;
            return 0;
        }
        *ffirst = (altdss_func_i32_cvp) SimpleBatch_First_Idx;
        *fnext = (altdss_func_i32_cvp) SimpleBatch_Next_Idx;
        *fcount = (altdss_func_i32_cvp) SimpleBatch_Count_Idx;
        return 1;
    }

    if (batch->collectionIdx == Collection_Buses)
    {
        *ffirst = (altdss_func_i32_cvp) SimpleBatch_First_Bus;
        *fnext = (altdss_func_i32_cvp) SimpleBatch_Next_Bus;
        *fcount = (altdss_func_i32_cvp) SimpleBatch_Count_Bus;
        return 1;
    }
    else if (batch->collectionIdx == Collection_CktElement)
    {
        *ffirst = (altdss_func_i32_cvp) SimpleBatch_First_CE;
        *fnext = (altdss_func_i32_cvp) SimpleBatch_Next_CE;
        *fcount = (altdss_func_i32_cvp) SimpleBatch_Count_CE;
        return 1;
    }

    *ffirst = (altdss_func_i32_cvp) SimpleBatch_First_Direct;
    *fnext = (altdss_func_i32_cvp) SimpleBatch_Next_Direct;
    *fcount = (altdss_func_i32_cvp) SimpleBatch_Count_Direct;
    return (batch->ffirst && batch->fnext);
}
#pragma endregion SimpleBatch_aux_iteration_functions

void SimpleBatch_Get_Str(FastDSSBatchAux* batch, altdss_func_cstr_cvp scalarFunc)
{
    /*
    Example function: ActiveClass_Get_ActiveClassName 
    Total functions: 91
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }
    
    void *ctx = batch->ctx;
    int32_t expectedCount = fcount(batch);
    char const* s;
    int32_t idx, i = 0;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);

    if (*errorPtr)
    {
        return;
    }
    if (expectedCount <= 0)
    {
        simpleBatch_EmptyStrs(batch);
        return;
    }
    simpleBatch_InitCellArray(batch, expectedCount);
    for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
    {
        s = scalarFunc(ctx);
        if (*errorPtr)
        {
            break;
        }
        if (!simpleBatch_SetCellStr(batch, i, s))
        {
            break;
        }
        ++i;
    }
    simpleBatch_CellArrayTruncate(batch, *errorPtr, i);
}

void SimpleBatch_Get_Str_I32(FastDSSBatchAux* batch, altdss_func_cstr_cvp_i32 scalarFunc, int32_t valueCount, int32_t* arg1)
{
    /*
    Example function: CktElement_Get_Controller 
    Total functions: 1
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }
    
    void *ctx = batch->ctx;
    int32_t expectedCount = fcount(batch);
    char const* s;
    int32_t idx, i = 0;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);
    ptrdiff_t valuePtrStep = (valueCount != -1) ? 1 : 0;

    if (*errorPtr)
    {
        return;
    }
    if (expectedCount <= 0)
    {
        simpleBatch_EmptyStrs(batch);
        return;
    }
    if (((valueCount != -1) && (valueCount < expectedCount)))
    {
        simpleBatch_ErrorArgSizes(dss, ctx, errorPtr);
        return;
    }
    simpleBatch_InitCellArray(batch, expectedCount);
    for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
    {
        s = scalarFunc(ctx, *arg1);
        if (*errorPtr)
        {
            break;
        }
        if (!simpleBatch_SetCellStr(batch, i, s))
        {
            break;
        }
        ++i;
        arg1 += valuePtrStep;
    }
    simpleBatch_CellArrayTruncate(batch, *errorPtr, i);
}

void SimpleBatch_Set_Str(FastDSSBatchAux* batch, altdss_func_v_cvp_cstr scalarFunc, int32_t valueCount, const char** arg1)
{
    /*
    Example function: ActiveClass_Set_Name 
    Total functions: 78
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }
    
    void *ctx = batch->ctx;
    int32_t expectedCount = fcount(batch);
    int32_t idx;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);
    ptrdiff_t valuePtrStep = (valueCount != -1) ? 1 : 0;

    if (*errorPtr)
    {
        return;
    }
    if (expectedCount <= 0)
    {
        return;
    }
    if (((valueCount != -1) && (valueCount < expectedCount)))
    {
        simpleBatch_ErrorArgSizes(dss, ctx, errorPtr);
        return;
    }
    for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
    {
        scalarFunc(ctx, *arg1);
        if (*errorPtr)
        {
            break;
        }
        arg1 += valuePtrStep;
    }
}

void SimpleBatch_Get_Strs(FastDSSBatchAux* batch, altdss_func_v_cvp_strs_i32p arrayFunc)
{
    /*
    Example function: Bus_Get_AllPCEatBus 
    Total functions: 25
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }

    void *ctx = batch->ctx;
    int32_t expectedCount = fcount(batch);
    int32_t idx;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);
    int i;
    char** dataPtr = NULL;
    int32_t countPtr[4] = {0, 0, 0, 0};

    if (!simpleBatch_InitCellArray(batch, expectedCount))
    {
        return;
    }
    for (idx = ffirst(batch), i = 0; idx && !*errorPtr; idx = fnext(batch), ++i)
    {
        arrayFunc(ctx, &dataPtr, &countPtr[0]);
        if (*errorPtr)
        {
            break;
        }
        if (!simpleBatch_SetCellStrs(batch, i, &dataPtr, &countPtr[0]))
        {
            break;
        }
    }
    simpleBatch_CellArrayTruncate(batch, *errorPtr, i);
    dss->DSS_Dispose_PPAnsiChar(&dataPtr, countPtr[1]);
}

void SimpleBatch_Get_Strs_U16(FastDSSBatchAux* batch, altdss_func_v_cvp_strs_i32p_u16 arrayFunc, int32_t valueCount, uint16_t* arg1)
{
    /*
    Example function: CktElement_Get_BusNames 
    Total functions: 1
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }

    void *ctx = batch->ctx;
    ptrdiff_t valuePtrStep = (valueCount != -1) ? 1 : 0;
    int32_t expectedCount = fcount(batch);
    int32_t idx;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);
    int i;
    char** dataPtr = NULL;
    int32_t countPtr[4] = {0, 0, 0, 0};

    if (!simpleBatch_InitCellArray(batch, expectedCount))
    {
        return;
    }
    for (idx = ffirst(batch), i = 0; idx && !*errorPtr; idx = fnext(batch), ++i)
    {
        arrayFunc(ctx, &dataPtr, &countPtr[0], *arg1);
        if (*errorPtr)
        {
            break;
        }
        if (!simpleBatch_SetCellStrs(batch, i, &dataPtr, &countPtr[0]))
        {
            break;
        }
        arg1 += valuePtrStep;
    }
    simpleBatch_CellArrayTruncate(batch, *errorPtr, i);
    dss->DSS_Dispose_PPAnsiChar(&dataPtr, countPtr[1]);
}

void SimpleBatch_Get_F64s(FastDSSBatchAux* batch, altdss_func_v_cvp arrayFunc)
{
    /*
    Example function: Bus_Get_SeqVoltages 
    Total functions: 44
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }

    void *ctx = batch->ctx;
    int32_t expectedCount = fcount(batch);
    int32_t idx;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);
    double **dataPtr = (double**)batch->grDataPtr;
    int32_t *countPtr = batch->grCountPtr;
    int32_t i;
    size_t currentSize;
    int32_t currentStepSize;
    double *outPtr;
    double *outPtrEnd;
    double *outPtrNext;
    int32_t *ownerIdxPtr;
    int32_t c;
    int32_t condOffset;
    double* tmpDataPtr;
    int32_t limit = batch->limit;
    if (*errorPtr)
    {
        return;
    }
    if (expectedCount <= 0)
    {
        return simpleBatch_EmptyF64s(batch);
    }
    switch (batch->mode)
    {
        case BatchMode_Cell:
            if (!simpleBatch_InitCellArray(batch, expectedCount))
            {
                return;
            }
            for (idx = ffirst(batch), i = 0; idx && !*errorPtr; idx = fnext(batch), ++i)
            {
                arrayFunc(ctx);
                if (*errorPtr)
                {
                    break;
                }
                if (!simpleBatch_SetCellF64(batch, i, dataPtr, countPtr))
                {
                    break;
                }
            }
            simpleBatch_CellArrayTruncate(batch, *errorPtr, i);
            return;
        case BatchMode_Concat:
            simpleBatch_InitConcatArrayF64(batch, expectedCount, &currentSize);
            outPtr = *batch->f64Ptr; // outPtr slides through batch->*Ptr
            outPtrEnd = *batch->f64Ptr + currentSize;
            for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch), outPtr = outPtrNext)
            {
                arrayFunc(ctx);
                if (*errorPtr)
                {
                    return;
                }
                currentStepSize = *countPtr;
                if (limit > 0 && currentStepSize > limit)
                {
                    currentStepSize = limit;
                }
                outPtrNext = outPtr + currentStepSize;
                if (outPtrNext > outPtrEnd)
                {
                    outPtr = simpleBatch_GrowConcatArrayF64(batch, &currentSize, outPtr, currentStepSize);
                    outPtrNext = outPtr + currentStepSize;
                    outPtrEnd = *batch->f64Ptr + currentSize;
                }
                memcpy(outPtr, *dataPtr, currentStepSize * sizeof(double));
            }
            simpleBatch_FinishConcatArrayF64(batch, *errorPtr, outPtr - *batch->f64Ptr);
            return;
        case BatchMode_Matrix:
            if (limit <= 0)
            {
                batch->limit = limit = 3;
            }
            simpleBatch_InitMatrixF64(batch, expectedCount, false);
            outPtr = *batch->f64Ptr;
            for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
            {
                arrayFunc(ctx);
                if (*errorPtr)
                {
                    break;
                }
                currentStepSize = *countPtr;
                if ((int32_t)currentStepSize > limit)
                {
                    currentStepSize = limit;
                }

                memcpy(outPtr, *dataPtr, currentStepSize * sizeof(double));
                outPtr += limit;
            }
            simpleBatch_FinishMatrixF64(batch, *errorPtr);
            return;
        case BatchMode_TerminalMatrix:
        case BatchMode_TerminalMatrixNN:
        {
            // First pass, extract info
            int totalTerms = 0;
            int maxConductors = 0;
            int conductors = 0;
            int terminals = 0;
            int maxNodeNum = 0;
            int nodeNum, n;
            const bool nodeNumAsPosition = (batch->mode == BatchMode_TerminalMatrixNN);
            batch->terminalOwner = 0;
            const bool collectTerminalOwner = batch->terminalOwner;
            int32_t *i32Dims;
            int32_t **i32Data;

            dss->DSS_GetGRPointers(ctx, NULL, &i32Data, NULL, NULL, &i32Dims, NULL);
            for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
            {
                totalTerms += dss->CktElement_Get_NumTerminals(ctx);
                conductors = dss->CktElement_Get_NumConductors(ctx);
                if (conductors > maxConductors)
                {
                    maxConductors = conductors;
                }
                if (!nodeNumAsPosition)
                {
                    continue;
                }
                dss->CktElement_Get_NodeOrder_GR(ctx);
                int32_t *intDataPtr = *i32Data;
                for (n = 0; n < *i32Dims; ++n)
                {
                    nodeNum = intDataPtr[n];
                    if (nodeNum > maxNodeNum)
                    {
                        // *ownerIdxPtr = idx; //TODO: workaround for collections that return 1 in Next?
                        maxNodeNum = nodeNum;
                    }
                }
            }

            if (!nodeNumAsPosition)
            {
                limit = maxConductors;
            }
            else
            {
                limit = maxNodeNum;
            }
            if (batch->limit > 0 && batch->limit < limit)
            {
                limit = batch->limit;
            }
            batch->limit = limit;

            // Allocate outputs
            simpleBatch_InitMatrixF64(batch, totalTerms, collectTerminalOwner);
            outPtr = *batch->f64Ptr;
            ownerIdxPtr = batch->auxi32Ptr;
            if (!nodeNumAsPosition) // batch->mode == BatchMode_TerminalMatrix
            {
                for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
                {
                    arrayFunc(ctx);
                    if (*errorPtr)
                    {
                        break;
                    }
                    conductors = countPtr[2];
                    if (conductors > limit)
                    {
                        conductors = limit;
                    }
                    terminals = countPtr[3];
                    tmpDataPtr = *dataPtr;
                    for (n = 0; n < terminals; n++)
                    {
                        for (c = 0; c < conductors; c++, outPtr++, tmpDataPtr++)
                        {
                            *outPtr = *tmpDataPtr;
                        }
                        outPtr += (limit - conductors);
                    }
                    if (!ownerIdxPtr)
                    {
                        continue;
                    }
                    for (n = 0; n < terminals; n++, ownerIdxPtr++)
                    {
                        *ownerIdxPtr = idx; //TODO: workaround for collections that return 1 in Next?
                    }
                }
                simpleBatch_FinishMatrixF64(batch, *errorPtr);
                return;
            }

            // batch->mode == BatchMode_TerminalMatrixNN
            int32_t *nodeOrderPtr = NULL;
            int32_t nodeOrderCnt[4] = {0, 0, 0, 0};
            for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
            {
                arrayFunc(ctx);
                if (*errorPtr)
                {
                    break;
                }
                conductors = countPtr[2];
                terminals = countPtr[3];
                tmpDataPtr = *dataPtr;
                dss->CktElement_Get_NodeOrder(ctx, &nodeOrderPtr, nodeOrderCnt);

                for (n = 0; n < terminals; n++)
                {
                    for (c = 0; c < conductors; ++c)
                    {
                        condOffset = (nodeOrderPtr[n * conductors + c] - 1);
                        if (condOffset < limit)
                        {
                            *(outPtr + condOffset) = *(tmpDataPtr + c);
                        }
                    }
                    tmpDataPtr += conductors;
                    outPtr += limit;
                }
                if (!ownerIdxPtr)
                {
                    continue;
                }
                for (n = 0; n < terminals; n++, ownerIdxPtr++)
                {
                    *ownerIdxPtr = idx; //TODO: workaround for collections that return 1 in Next?
                }
            }
            dss->DSS_Dispose_PInteger(&nodeOrderPtr);
            simpleBatch_FinishMatrixF64(batch, *errorPtr);
            return;
        }
        default:
            dss->Error_Set_Description(ctx, "Batch: invalid batch mode.");
            *errorPtr = -1;
            return;
    }
}

void SimpleBatch_Get_F64s_F64F64I32(FastDSSBatchAux* batch, altdss_func_v_cvp_f64_f64_i32 arrayFunc, int32_t valueCount, double* arg1, double* arg2, int32_t* arg3)
{
    /*
    Example function: LineGeometries_Get_Cmatrix 
    Total functions: 3
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }

    void *ctx = batch->ctx;
    ptrdiff_t valuePtrStep = (valueCount != -1) ? 1 : 0;
    int32_t expectedCount = fcount(batch);
    int32_t idx;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);
    double **dataPtr = (double**)batch->grDataPtr;
    int32_t *countPtr = batch->grCountPtr;
    int32_t i;
    size_t currentSize;
    int32_t currentStepSize;
    double *outPtr;
    double *outPtrEnd;
    double *outPtrNext;
    int32_t *ownerIdxPtr;
    int32_t c;
    int32_t condOffset;
    double* tmpDataPtr;
    int32_t limit = batch->limit;
    if (*errorPtr)
    {
        return;
    }
    if (expectedCount <= 0)
    {
        return simpleBatch_EmptyF64s(batch);
    }
    if (((valueCount != -1) && (valueCount < expectedCount)))
    {
        simpleBatch_ErrorArgSizes(dss, ctx, errorPtr);
        return;
    }
    switch (batch->mode)
    {
        case BatchMode_Cell:
            if (!simpleBatch_InitCellArray(batch, expectedCount))
            {
                return;
            }
            for (idx = ffirst(batch), i = 0; idx && !*errorPtr; idx = fnext(batch), ++i)
            {
                arrayFunc(ctx, *arg1, *arg2, *arg3);
                if (*errorPtr)
                {
                    break;
                }
                if (!simpleBatch_SetCellF64(batch, i, dataPtr, countPtr))
                {
                    break;
                }
                arg1 += valuePtrStep;
                arg2 += valuePtrStep;
                arg3 += valuePtrStep;
            }
            simpleBatch_CellArrayTruncate(batch, *errorPtr, i);
            return;
        case BatchMode_Concat:
            simpleBatch_InitConcatArrayF64(batch, expectedCount, &currentSize);
            outPtr = *batch->f64Ptr; // outPtr slides through batch->*Ptr
            outPtrEnd = *batch->f64Ptr + currentSize;
            for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch), outPtr = outPtrNext)
            {
                arrayFunc(ctx, *arg1, *arg2, *arg3);
                if (*errorPtr)
                {
                    return;
                }
                currentStepSize = *countPtr;
                if (limit > 0 && currentStepSize > limit)
                {
                    currentStepSize = limit;
                }
                outPtrNext = outPtr + currentStepSize;
                if (outPtrNext > outPtrEnd)
                {
                    outPtr = simpleBatch_GrowConcatArrayF64(batch, &currentSize, outPtr, currentStepSize);
                    outPtrNext = outPtr + currentStepSize;
                    outPtrEnd = *batch->f64Ptr + currentSize;
                }
                memcpy(outPtr, *dataPtr, currentStepSize * sizeof(double));
                arg1 += valuePtrStep;
                arg2 += valuePtrStep;
                arg3 += valuePtrStep;
            }
            simpleBatch_FinishConcatArrayF64(batch, *errorPtr, outPtr - *batch->f64Ptr);
            return;
        case BatchMode_Matrix:
            if (limit <= 0)
            {
                batch->limit = limit = 3;
            }
            simpleBatch_InitMatrixF64(batch, expectedCount, false);
            outPtr = *batch->f64Ptr;
            for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
            {
                arrayFunc(ctx, *arg1, *arg2, *arg3);
                if (*errorPtr)
                {
                    break;
                }
                currentStepSize = *countPtr;
                if ((int32_t)currentStepSize > limit)
                {
                    currentStepSize = limit;
                }

                memcpy(outPtr, *dataPtr, currentStepSize * sizeof(double));
                outPtr += limit;
                arg1 += valuePtrStep;
                arg2 += valuePtrStep;
                arg3 += valuePtrStep;
            }
            simpleBatch_FinishMatrixF64(batch, *errorPtr);
            return;
        case BatchMode_TerminalMatrix:
        case BatchMode_TerminalMatrixNN:
        {
            // First pass, extract info
            int totalTerms = 0;
            int maxConductors = 0;
            int conductors = 0;
            int terminals = 0;
            int maxNodeNum = 0;
            int nodeNum, n;
            const bool nodeNumAsPosition = (batch->mode == BatchMode_TerminalMatrixNN);
            batch->terminalOwner = 0;
            const bool collectTerminalOwner = batch->terminalOwner;
            int32_t *i32Dims;
            int32_t **i32Data;

            dss->DSS_GetGRPointers(ctx, NULL, &i32Data, NULL, NULL, &i32Dims, NULL);
            for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
            {
                totalTerms += dss->CktElement_Get_NumTerminals(ctx);
                conductors = dss->CktElement_Get_NumConductors(ctx);
                if (conductors > maxConductors)
                {
                    maxConductors = conductors;
                }
                if (!nodeNumAsPosition)
                {
                    continue;
                }
                dss->CktElement_Get_NodeOrder_GR(ctx);
                int32_t *intDataPtr = *i32Data;
                for (n = 0; n < *i32Dims; ++n)
                {
                    nodeNum = intDataPtr[n];
                    if (nodeNum > maxNodeNum)
                    {
                        // *ownerIdxPtr = idx; //TODO: workaround for collections that return 1 in Next?
                        maxNodeNum = nodeNum;
                    }
                }
            }

            if (!nodeNumAsPosition)
            {
                limit = maxConductors;
            }
            else
            {
                limit = maxNodeNum;
            }
            if (batch->limit > 0 && batch->limit < limit)
            {
                limit = batch->limit;
            }
            batch->limit = limit;

            // Allocate outputs
            simpleBatch_InitMatrixF64(batch, totalTerms, collectTerminalOwner);
            outPtr = *batch->f64Ptr;
            ownerIdxPtr = batch->auxi32Ptr;
            if (!nodeNumAsPosition) // batch->mode == BatchMode_TerminalMatrix
            {
                for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
                {
                    arrayFunc(ctx, *arg1, *arg2, *arg3);
                    if (*errorPtr)
                    {
                        break;
                    }
                    conductors = countPtr[2];
                    if (conductors > limit)
                    {
                        conductors = limit;
                    }
                    terminals = countPtr[3];
                    tmpDataPtr = *dataPtr;
                    for (n = 0; n < terminals; n++)
                    {
                        for (c = 0; c < conductors; c++, outPtr++, tmpDataPtr++)
                        {
                            *outPtr = *tmpDataPtr;
                        }
                        outPtr += (limit - conductors);
                    }
                    arg1 += valuePtrStep;
                    arg2 += valuePtrStep;
                    arg3 += valuePtrStep;
                    if (!ownerIdxPtr)
                    {
                        continue;
                    }
                    for (n = 0; n < terminals; n++, ownerIdxPtr++)
                    {
                        *ownerIdxPtr = idx; //TODO: workaround for collections that return 1 in Next?
                    }
                }
                simpleBatch_FinishMatrixF64(batch, *errorPtr);
                return;
            }

            // batch->mode == BatchMode_TerminalMatrixNN
            int32_t *nodeOrderPtr = NULL;
            int32_t nodeOrderCnt[4] = {0, 0, 0, 0};
            for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
            {
                arrayFunc(ctx, *arg1, *arg2, *arg3);
                if (*errorPtr)
                {
                    break;
                }
                conductors = countPtr[2];
                terminals = countPtr[3];
                tmpDataPtr = *dataPtr;
                dss->CktElement_Get_NodeOrder(ctx, &nodeOrderPtr, nodeOrderCnt);

                for (n = 0; n < terminals; n++)
                {
                    for (c = 0; c < conductors; ++c)
                    {
                        condOffset = (nodeOrderPtr[n * conductors + c] - 1);
                        if (condOffset < limit)
                        {
                            *(outPtr + condOffset) = *(tmpDataPtr + c);
                        }
                    }
                    tmpDataPtr += conductors;
                    outPtr += limit;
                }
                arg1 += valuePtrStep;
                arg2 += valuePtrStep;
                arg3 += valuePtrStep;
                if (!ownerIdxPtr)
                {
                    continue;
                }
                for (n = 0; n < terminals; n++, ownerIdxPtr++)
                {
                    *ownerIdxPtr = idx; //TODO: workaround for collections that return 1 in Next?
                }
            }
            dss->DSS_Dispose_PInteger(&nodeOrderPtr);
            simpleBatch_FinishMatrixF64(batch, *errorPtr);
            return;
        }
        default:
            dss->Error_Set_Description(ctx, "Batch: invalid batch mode.");
            *errorPtr = -1;
            return;
    }
}

void SimpleBatch_Get_Z128s(FastDSSBatchAux* batch, altdss_func_v_cvp arrayFunc)
{
    /*
    Example function: Bus_Get_CplxSeqVoltages 
    Total functions: 25
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }

    void *ctx = batch->ctx;
    int32_t expectedCount = fcount(batch);
    int32_t idx;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);
    double **dataPtr = (double**)batch->grDataPtr;
    int32_t *countPtr = batch->grCountPtr;
    int32_t i;
    size_t currentSize;
    int32_t currentStepSize;
    double *outPtr;
    double *outPtrEnd;
    double *outPtrNext;
    int32_t *ownerIdxPtr;
    int32_t c;
    int32_t condOffset;
    double* tmpDataPtr;
    double* tmpOutPtr;
    int32_t limit = batch->limit * 2;
    if (*errorPtr)
    {
        return;
    }
    if (expectedCount <= 0)
    {
        return simpleBatch_EmptyZ128s(batch);
    }
    switch (batch->mode)
    {
        case BatchMode_Cell:
            if (!simpleBatch_InitCellArray(batch, expectedCount))
            {
                return;
            }
            for (idx = ffirst(batch), i = 0; idx && !*errorPtr; idx = fnext(batch), ++i)
            {
                arrayFunc(ctx);
                if (*errorPtr)
                {
                    break;
                }
                if (!simpleBatch_SetCellZ128(batch, i, dataPtr, countPtr))
                {
                    break;
                }
            }
            simpleBatch_CellArrayTruncate(batch, *errorPtr, i);
            return;
        case BatchMode_Concat:
            simpleBatch_InitConcatArrayZ128(batch, expectedCount, &currentSize);
            outPtr = *batch->f64Ptr; // outPtr slides through batch->*Ptr
            outPtrEnd = *batch->f64Ptr + currentSize;
            for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch), outPtr = outPtrNext)
            {
                arrayFunc(ctx);
                if (*errorPtr)
                {
                    return;
                }
                currentStepSize = *countPtr;
                if (limit > 0 && currentStepSize > limit)
                {
                    currentStepSize = limit;
                }
                outPtrNext = outPtr + currentStepSize;
                if (outPtrNext > outPtrEnd)
                {
                    outPtr = simpleBatch_GrowConcatArrayZ128(batch, &currentSize, outPtr, currentStepSize);
                    outPtrNext = outPtr + currentStepSize;
                    outPtrEnd = *batch->f64Ptr + currentSize;
                }
                memcpy(outPtr, *dataPtr, currentStepSize * sizeof(double));
            }
            simpleBatch_FinishConcatArrayZ128(batch, *errorPtr, outPtr - *batch->f64Ptr);
            return;
        case BatchMode_Matrix:
            if (limit <= 0)
            {
                batch->limit = 3;
                limit = batch->limit * 2;
            }
            simpleBatch_InitMatrixZ128(batch, expectedCount, false);
            outPtr = *batch->f64Ptr;
            for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
            {
                arrayFunc(ctx);
                if (*errorPtr)
                {
                    break;
                }
                currentStepSize = *countPtr;
                if ((int32_t)currentStepSize > limit)
                {
                    currentStepSize = limit;
                }

                memcpy(outPtr, *dataPtr, currentStepSize * sizeof(double));
                outPtr += limit;
            }
            simpleBatch_FinishMatrixZ128(batch, *errorPtr);
            return;
        case BatchMode_TerminalMatrix:
        case BatchMode_TerminalMatrixNN:
        {
            // First pass, extract info
            int totalTerms = 0;
            int maxConductors = 0;
            int conductors = 0;
            int terminals = 0;
            int maxNodeNum = 0;
            int nodeNum, n;
            const bool nodeNumAsPosition = (batch->mode == BatchMode_TerminalMatrixNN);
            batch->terminalOwner = 0;
            const bool collectTerminalOwner = batch->terminalOwner;
            int32_t *i32Dims;
            int32_t **i32Data;

            dss->DSS_GetGRPointers(ctx, NULL, &i32Data, NULL, NULL, &i32Dims, NULL);
            for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
            {
                totalTerms += dss->CktElement_Get_NumTerminals(ctx);
                conductors = dss->CktElement_Get_NumConductors(ctx);
                if (conductors > maxConductors)
                {
                    maxConductors = conductors;
                }
                if (!nodeNumAsPosition)
                {
                    continue;
                }
                dss->CktElement_Get_NodeOrder_GR(ctx);
                int32_t *intDataPtr = *i32Data;
                for (n = 0; n < *i32Dims; ++n)
                {
                    nodeNum = intDataPtr[n];
                    if (nodeNum > maxNodeNum)
                    {
                        // *ownerIdxPtr = idx; //TODO: workaround for collections that return 1 in Next?
                        maxNodeNum = nodeNum;
                    }
                }
            }

            if (!nodeNumAsPosition)
            {
                limit = maxConductors;
            }
            else
            {
                limit = maxNodeNum;
            }
            if (batch->limit > 0 && batch->limit < limit)
            {
                limit = batch->limit;
            }
            batch->limit = limit;
            limit *= 2;

            // Allocate outputs
            simpleBatch_InitMatrixZ128(batch, totalTerms, collectTerminalOwner);
            outPtr = *batch->f64Ptr;
            ownerIdxPtr = batch->auxi32Ptr;
            if (!nodeNumAsPosition) // batch->mode == BatchMode_TerminalMatrix
            {
                for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
                {
                    arrayFunc(ctx);
                    if (*errorPtr)
                    {
                        break;
                    }
                    conductors = countPtr[2];
                    if (conductors > limit)
                    {
                        conductors = limit;
                    }
                    terminals = countPtr[3];
                    tmpDataPtr = *dataPtr;
                    for (n = 0; n < terminals; n++)
                    {
                        tmpOutPtr = outPtr;
                        for (c = 0; c < 2 * conductors; c++, tmpOutPtr++, tmpDataPtr++)
                        {
                            *tmpOutPtr = *tmpDataPtr;
                        }
                        outPtr += limit;
                    }
                    if (!ownerIdxPtr)
                    {
                        continue;
                    }
                    for (n = 0; n < terminals; n++, ownerIdxPtr++)
                    {
                        *ownerIdxPtr = idx; //TODO: workaround for collections that return 1 in Next?
                    }
                }
                simpleBatch_FinishMatrixZ128(batch, *errorPtr);
                return;
            }

            // batch->mode == BatchMode_TerminalMatrixNN
            int32_t *nodeOrderPtr = NULL;
            int32_t nodeOrderCnt[4] = {0, 0, 0, 0};

            for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
            {
                arrayFunc(ctx);
                if (*errorPtr)
                {
                    break;
                }
                conductors = countPtr[2];
                terminals = countPtr[3];
                tmpDataPtr = *dataPtr;
                dss->CktElement_Get_NodeOrder(ctx, &nodeOrderPtr, nodeOrderCnt);

                for (n = 0; n < terminals; n++)
                {
                    for (c = 0; c < conductors; ++c)
                    {
                        condOffset = 2 * (nodeOrderPtr[n * conductors + c] - 1);
                        if (condOffset < limit)
                        {
                            tmpOutPtr = outPtr + condOffset;
                            *tmpOutPtr++ = *(tmpDataPtr + 2 * c);
                            *tmpOutPtr = *(tmpDataPtr + 2 * c + 1);
                        }
                    }
                    tmpDataPtr += 2 * conductors;
                    outPtr += limit;
                }
                if (!ownerIdxPtr)
                {
                    continue;
                }
                for (n = 0; n < terminals; n++, ownerIdxPtr++)
                {
                    *ownerIdxPtr = idx; //TODO: workaround for collections that return 1 in Next?
                }
            }
            dss->DSS_Dispose_PInteger(&nodeOrderPtr);
            simpleBatch_FinishMatrixZ128(batch, *errorPtr);
            return;
        }
        default:
            dss->Error_Set_Description(ctx, "Batch: invalid batch mode.");
            *errorPtr = -1;
            return;
    }
}

void SimpleBatch_Get_Z128s_F64F64I32(FastDSSBatchAux* batch, altdss_func_v_cvp_f64_f64_i32 arrayFunc, int32_t valueCount, double* arg1, double* arg2, int32_t* arg3)
{
    /*
    Example function: LineGeometries_Get_Zmatrix 
    Total functions: 1
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }

    void *ctx = batch->ctx;
    ptrdiff_t valuePtrStep = (valueCount != -1) ? 1 : 0;
    int32_t expectedCount = fcount(batch);
    int32_t idx;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);
    double **dataPtr = (double**)batch->grDataPtr;
    int32_t *countPtr = batch->grCountPtr;
    int32_t i;
    size_t currentSize;
    int32_t currentStepSize;
    double *outPtr;
    double *outPtrEnd;
    double *outPtrNext;
    int32_t *ownerIdxPtr;
    int32_t c;
    int32_t condOffset;
    double* tmpDataPtr;
    double* tmpOutPtr;
    int32_t limit = batch->limit * 2;
    if (*errorPtr)
    {
        return;
    }
    if (expectedCount <= 0)
    {
        return simpleBatch_EmptyZ128s(batch);
    }
    if (((valueCount != -1) && (valueCount < expectedCount)))
    {
        simpleBatch_ErrorArgSizes(dss, ctx, errorPtr);
        return;
    }
    switch (batch->mode)
    {
        case BatchMode_Cell:
            if (!simpleBatch_InitCellArray(batch, expectedCount))
            {
                return;
            }
            for (idx = ffirst(batch), i = 0; idx && !*errorPtr; idx = fnext(batch), ++i)
            {
                arrayFunc(ctx, *arg1, *arg2, *arg3);
                if (*errorPtr)
                {
                    break;
                }
                if (!simpleBatch_SetCellZ128(batch, i, dataPtr, countPtr))
                {
                    break;
                }
                arg1 += valuePtrStep;
                arg2 += valuePtrStep;
                arg3 += valuePtrStep;
            }
            simpleBatch_CellArrayTruncate(batch, *errorPtr, i);
            return;
        case BatchMode_Concat:
            simpleBatch_InitConcatArrayZ128(batch, expectedCount, &currentSize);
            outPtr = *batch->f64Ptr; // outPtr slides through batch->*Ptr
            outPtrEnd = *batch->f64Ptr + currentSize;
            for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch), outPtr = outPtrNext)
            {
                arrayFunc(ctx, *arg1, *arg2, *arg3);
                if (*errorPtr)
                {
                    return;
                }
                currentStepSize = *countPtr;
                if (limit > 0 && currentStepSize > limit)
                {
                    currentStepSize = limit;
                }
                outPtrNext = outPtr + currentStepSize;
                if (outPtrNext > outPtrEnd)
                {
                    outPtr = simpleBatch_GrowConcatArrayZ128(batch, &currentSize, outPtr, currentStepSize);
                    outPtrNext = outPtr + currentStepSize;
                    outPtrEnd = *batch->f64Ptr + currentSize;
                }
                memcpy(outPtr, *dataPtr, currentStepSize * sizeof(double));
                arg1 += valuePtrStep;
                arg2 += valuePtrStep;
                arg3 += valuePtrStep;
            }
            simpleBatch_FinishConcatArrayZ128(batch, *errorPtr, outPtr - *batch->f64Ptr);
            return;
        case BatchMode_Matrix:
            if (limit <= 0)
            {
                batch->limit = 3;
                limit = batch->limit * 2;
            }
            simpleBatch_InitMatrixZ128(batch, expectedCount, false);
            outPtr = *batch->f64Ptr;
            for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
            {
                arrayFunc(ctx, *arg1, *arg2, *arg3);
                if (*errorPtr)
                {
                    break;
                }
                currentStepSize = *countPtr;
                if ((int32_t)currentStepSize > limit)
                {
                    currentStepSize = limit;
                }

                memcpy(outPtr, *dataPtr, currentStepSize * sizeof(double));
                outPtr += limit;
                arg1 += valuePtrStep;
                arg2 += valuePtrStep;
                arg3 += valuePtrStep;
            }
            simpleBatch_FinishMatrixZ128(batch, *errorPtr);
            return;
        case BatchMode_TerminalMatrix:
        case BatchMode_TerminalMatrixNN:
        {
            // First pass, extract info
            int totalTerms = 0;
            int maxConductors = 0;
            int conductors = 0;
            int terminals = 0;
            int maxNodeNum = 0;
            int nodeNum, n;
            const bool nodeNumAsPosition = (batch->mode == BatchMode_TerminalMatrixNN);
            batch->terminalOwner = 0;
            const bool collectTerminalOwner = batch->terminalOwner;
            int32_t *i32Dims;
            int32_t **i32Data;

            dss->DSS_GetGRPointers(ctx, NULL, &i32Data, NULL, NULL, &i32Dims, NULL);
            for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
            {
                totalTerms += dss->CktElement_Get_NumTerminals(ctx);
                conductors = dss->CktElement_Get_NumConductors(ctx);
                if (conductors > maxConductors)
                {
                    maxConductors = conductors;
                }
                if (!nodeNumAsPosition)
                {
                    continue;
                }
                dss->CktElement_Get_NodeOrder_GR(ctx);
                int32_t *intDataPtr = *i32Data;
                for (n = 0; n < *i32Dims; ++n)
                {
                    nodeNum = intDataPtr[n];
                    if (nodeNum > maxNodeNum)
                    {
                        // *ownerIdxPtr = idx; //TODO: workaround for collections that return 1 in Next?
                        maxNodeNum = nodeNum;
                    }
                }
            }

            if (!nodeNumAsPosition)
            {
                limit = maxConductors;
            }
            else
            {
                limit = maxNodeNum;
            }
            if (batch->limit > 0 && batch->limit < limit)
            {
                limit = batch->limit;
            }
            batch->limit = limit;
            limit *= 2;

            // Allocate outputs
            simpleBatch_InitMatrixZ128(batch, totalTerms, collectTerminalOwner);
            outPtr = *batch->f64Ptr;
            ownerIdxPtr = batch->auxi32Ptr;
            if (!nodeNumAsPosition) // batch->mode == BatchMode_TerminalMatrix
            {
                for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
                {
                    arrayFunc(ctx, *arg1, *arg2, *arg3);
                    if (*errorPtr)
                    {
                        break;
                    }
                    conductors = countPtr[2];
                    if (conductors > limit)
                    {
                        conductors = limit;
                    }
                    terminals = countPtr[3];
                    tmpDataPtr = *dataPtr;
                    for (n = 0; n < terminals; n++)
                    {
                        tmpOutPtr = outPtr;
                        for (c = 0; c < 2 * conductors; c++, tmpOutPtr++, tmpDataPtr++)
                        {
                            *tmpOutPtr = *tmpDataPtr;
                        }
                        outPtr += limit;
                    }
                    arg1 += valuePtrStep;
                    arg2 += valuePtrStep;
                    arg3 += valuePtrStep;
                    if (!ownerIdxPtr)
                    {
                        continue;
                    }
                    for (n = 0; n < terminals; n++, ownerIdxPtr++)
                    {
                        *ownerIdxPtr = idx; //TODO: workaround for collections that return 1 in Next?
                    }
                }
                simpleBatch_FinishMatrixZ128(batch, *errorPtr);
                return;
            }

            // batch->mode == BatchMode_TerminalMatrixNN
            int32_t *nodeOrderPtr = NULL;
            int32_t nodeOrderCnt[4] = {0, 0, 0, 0};

            for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
            {
                arrayFunc(ctx, *arg1, *arg2, *arg3);
                if (*errorPtr)
                {
                    break;
                }
                conductors = countPtr[2];
                terminals = countPtr[3];
                tmpDataPtr = *dataPtr;
                dss->CktElement_Get_NodeOrder(ctx, &nodeOrderPtr, nodeOrderCnt);

                for (n = 0; n < terminals; n++)
                {
                    for (c = 0; c < conductors; ++c)
                    {
                        condOffset = 2 * (nodeOrderPtr[n * conductors + c] - 1);
                        if (condOffset < limit)
                        {
                            tmpOutPtr = outPtr + condOffset;
                            *tmpOutPtr++ = *(tmpDataPtr + 2 * c);
                            *tmpOutPtr = *(tmpDataPtr + 2 * c + 1);
                        }
                    }
                    tmpDataPtr += 2 * conductors;
                    outPtr += limit;
                }
                arg1 += valuePtrStep;
                arg2 += valuePtrStep;
                arg3 += valuePtrStep;
                if (!ownerIdxPtr)
                {
                    continue;
                }
                for (n = 0; n < terminals; n++, ownerIdxPtr++)
                {
                    *ownerIdxPtr = idx; //TODO: workaround for collections that return 1 in Next?
                }
            }
            dss->DSS_Dispose_PInteger(&nodeOrderPtr);
            simpleBatch_FinishMatrixZ128(batch, *errorPtr);
            return;
        }
        default:
            dss->Error_Set_Description(ctx, "Batch: invalid batch mode.");
            *errorPtr = -1;
            return;
    }
}

void SimpleBatch_Get_I32s(FastDSSBatchAux* batch, altdss_func_v_cvp arrayFunc)
{
    /*
    Example function: Bus_Get_Nodes 
    Total functions: 5
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }

    void *ctx = batch->ctx;
    int32_t expectedCount = fcount(batch);
    int32_t idx;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);
    int32_t **dataPtr = (int32_t**)batch->grDataPtr;
    int32_t *countPtr = batch->grCountPtr;
    int32_t i;
    size_t currentSize;
    int32_t currentStepSize;
    int32_t *outPtr;
    int32_t *outPtrEnd;
    int32_t *outPtrNext;
    int32_t *ownerIdxPtr;
    int32_t c;
    int32_t condOffset;
    int32_t* tmpDataPtr;
    int32_t limit = batch->limit;
    if (*errorPtr)
    {
        return;
    }
    if (expectedCount <= 0)
    {
        return simpleBatch_EmptyI32s(batch);
    }
    switch (batch->mode)
    {
        case BatchMode_Cell:
            if (!simpleBatch_InitCellArray(batch, expectedCount))
            {
                return;
            }
            for (idx = ffirst(batch), i = 0; idx && !*errorPtr; idx = fnext(batch), ++i)
            {
                arrayFunc(ctx);
                if (*errorPtr)
                {
                    break;
                }
                if (!simpleBatch_SetCellI32(batch, i, dataPtr, countPtr))
                {
                    break;
                }
            }
            simpleBatch_CellArrayTruncate(batch, *errorPtr, i);
            return;
        case BatchMode_Concat:
            simpleBatch_InitConcatArrayI32(batch, expectedCount, &currentSize);
            outPtr = *batch->i32Ptr; // outPtr slides through batch->*Ptr
            outPtrEnd = *batch->i32Ptr + currentSize;
            for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch), outPtr = outPtrNext)
            {
                arrayFunc(ctx);
                if (*errorPtr)
                {
                    return;
                }
                currentStepSize = *countPtr;
                if (limit > 0 && currentStepSize > limit)
                {
                    currentStepSize = limit;
                }
                outPtrNext = outPtr + currentStepSize;
                if (outPtrNext > outPtrEnd)
                {
                    outPtr = simpleBatch_GrowConcatArrayI32(batch, &currentSize, outPtr, currentStepSize);
                    outPtrNext = outPtr + currentStepSize;
                    outPtrEnd = *batch->i32Ptr + currentSize;
                }
                memcpy(outPtr, *dataPtr, currentStepSize * sizeof(int32_t));
            }
            simpleBatch_FinishConcatArrayI32(batch, *errorPtr, outPtr - *batch->i32Ptr);
            return;
        case BatchMode_Matrix:
            if (limit <= 0)
            {
                batch->limit = limit = 3;
            }
            simpleBatch_InitMatrixI32(batch, expectedCount, false);
            outPtr = *batch->i32Ptr;
            for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
            {
                arrayFunc(ctx);
                if (*errorPtr)
                {
                    break;
                }
                currentStepSize = *countPtr;
                if ((int32_t)currentStepSize > limit)
                {
                    currentStepSize = limit;
                }

                memcpy(outPtr, *dataPtr, currentStepSize * sizeof(int32_t));
                outPtr += limit;
            }
            simpleBatch_FinishMatrixI32(batch, *errorPtr);
            return;
        case BatchMode_TerminalMatrix:
        case BatchMode_TerminalMatrixNN:
        {
            // First pass, extract info
            int totalTerms = 0;
            int maxConductors = 0;
            int conductors = 0;
            int terminals = 0;
            int maxNodeNum = 0;
            int nodeNum, n;
            const bool nodeNumAsPosition = (batch->mode == BatchMode_TerminalMatrixNN);
            batch->terminalOwner = 0;
            const bool collectTerminalOwner = batch->terminalOwner;
            int32_t *i32Dims;
            int32_t **i32Data;

            dss->DSS_GetGRPointers(ctx, NULL, &i32Data, NULL, NULL, &i32Dims, NULL);
            for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
            {
                totalTerms += dss->CktElement_Get_NumTerminals(ctx);
                conductors = dss->CktElement_Get_NumConductors(ctx);
                if (conductors > maxConductors)
                {
                    maxConductors = conductors;
                }
                if (!nodeNumAsPosition)
                {
                    continue;
                }
                dss->CktElement_Get_NodeOrder_GR(ctx);
                int32_t *intDataPtr = *i32Data;
                for (n = 0; n < *i32Dims; ++n)
                {
                    nodeNum = intDataPtr[n];
                    if (nodeNum > maxNodeNum)
                    {
                        // *ownerIdxPtr = idx; //TODO: workaround for collections that return 1 in Next?
                        maxNodeNum = nodeNum;
                    }
                }
            }

            if (!nodeNumAsPosition)
            {
                limit = maxConductors;
            }
            else
            {
                limit = maxNodeNum;
            }
            if (batch->limit > 0 && batch->limit < limit)
            {
                limit = batch->limit;
            }
            batch->limit = limit;

            // Allocate outputs
            simpleBatch_InitMatrixI32(batch, totalTerms, collectTerminalOwner);
            outPtr = *batch->i32Ptr;
            ownerIdxPtr = batch->auxi32Ptr;
            if (!nodeNumAsPosition) // batch->mode == BatchMode_TerminalMatrix
            {
                for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
                {
                    arrayFunc(ctx);
                    if (*errorPtr)
                    {
                        break;
                    }
                    conductors = countPtr[3];
                    if (conductors > limit)
                    {
                        conductors = limit;
                    }
                    terminals = countPtr[2];
                    tmpDataPtr = *dataPtr;
                    for (n = 0; n < terminals; n++)
                    {
                        for (c = 0; c < conductors; c++, outPtr++, tmpDataPtr++)
                        {
                            *outPtr = *tmpDataPtr;
                        }
                        outPtr += (limit - conductors);
                    }
                    if (!ownerIdxPtr)
                    {
                        continue;
                    }
                    for (n = 0; n < terminals; n++, ownerIdxPtr++)
                    {
                        *ownerIdxPtr = idx; //TODO: workaround for collections that return 1 in Next?
                    }
                }
                simpleBatch_FinishMatrixI32(batch, *errorPtr);
                return;
            }

            // batch->mode == BatchMode_TerminalMatrixNN
            int32_t *nodeOrderPtr = NULL;
            int32_t nodeOrderCnt[4] = {0, 0, 0, 0};
            for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
            {
                arrayFunc(ctx);
                if (*errorPtr)
                {
                    break;
                }
                conductors = countPtr[3];
                terminals = countPtr[2];
                tmpDataPtr = *dataPtr;
                dss->CktElement_Get_NodeOrder(ctx, &nodeOrderPtr, nodeOrderCnt);

                for (n = 0; n < terminals; n++)
                {
                    for (c = 0; c < conductors; ++c)
                    {
                        condOffset = (nodeOrderPtr[n * conductors + c] - 1);
                        if (condOffset < limit)
                        {
                            *(outPtr + condOffset) = *(tmpDataPtr + c);
                        }
                    }
                    tmpDataPtr += conductors;
                    outPtr += limit;
                }
                if (!ownerIdxPtr)
                {
                    continue;
                }
                for (n = 0; n < terminals; n++, ownerIdxPtr++)
                {
                    *ownerIdxPtr = idx; //TODO: workaround for collections that return 1 in Next?
                }
            }
            dss->DSS_Dispose_PInteger(&nodeOrderPtr);
            simpleBatch_FinishMatrixI32(batch, *errorPtr);
            return;
        }
        default:
            dss->Error_Set_Description(ctx, "Batch: invalid batch mode.");
            *errorPtr = -1;
            return;
    }
}

void SimpleBatch_Get_I32(FastDSSBatchAux* batch, altdss_func_i32_cvp scalarFunc)
{
    /*
    Example function: ActiveClass_Get_NumElements 
    Total functions: 147
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }
    
    void *ctx = batch->ctx;
    int32_t expectedCount = fcount(batch);
    int32_t idx;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);
    int32_t* ptr;

    if (*errorPtr)
    {
        return;
    }
    if (expectedCount <= 0)
    {
        simpleBatch_EmptyI32s(batch);
        return;
    }
    size_t currentSize;
    simpleBatch_InitConcatArrayI32(batch, expectedCount, &currentSize);
    ptr = *batch->i32Ptr;
    for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
    {
        *ptr = scalarFunc(ctx);
        if (*errorPtr)
        {
            break;
        }
        ++ptr;
    }
    simpleBatch_FinishConcatArrayI32(batch, *errorPtr, ptr - *batch->i32Ptr);
}

void SimpleBatch_Set_I32(FastDSSBatchAux* batch, altdss_func_v_cvp_i32 scalarFunc, int32_t valueCount, int32_t* arg1)
{
    /*
    Example function: ActiveClass_Set_idx 
    Total functions: 107
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }
    
    void *ctx = batch->ctx;
    int32_t expectedCount = fcount(batch);
    int32_t idx;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);
    ptrdiff_t valuePtrStep = (valueCount != -1) ? 1 : 0;

    if (*errorPtr)
    {
        return;
    }
    if (expectedCount <= 0)
    {
        return;
    }
    if (((valueCount != -1) && (valueCount < expectedCount)))
    {
        simpleBatch_ErrorArgSizes(dss, ctx, errorPtr);
        return;
    }
    for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
    {
        scalarFunc(ctx, *arg1);
        if (*errorPtr)
        {
            break;
        }
        arg1 += valuePtrStep;
    }
}

void SimpleBatch_Set_I32I32(FastDSSBatchAux* batch, altdss_func_v_cvp_i32_i32 scalarFunc, int32_t valueCount, int32_t* arg1, int32_t* arg2)
{
    /*
    Example function: CktElement_Close 
    Total functions: 2
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }
    
    void *ctx = batch->ctx;
    int32_t expectedCount = fcount(batch);
    int32_t idx;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);
    ptrdiff_t valuePtrStep = (valueCount != -1) ? 1 : 0;

    if (*errorPtr)
    {
        return;
    }
    if (expectedCount <= 0)
    {
        return;
    }
    if (((valueCount != -1) && (valueCount < expectedCount)))
    {
        simpleBatch_ErrorArgSizes(dss, ctx, errorPtr);
        return;
    }
    for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
    {
        scalarFunc(ctx, *arg1, *arg2);
        if (*errorPtr)
        {
            break;
        }
        arg1 += valuePtrStep;
        arg2 += valuePtrStep;
    }
}

void SimpleBatch_Get_F64(FastDSSBatchAux* batch, altdss_func_f64_cvp scalarFunc)
{
    /*
    Example function: Bus_Get_Cust_Duration 
    Total functions: 250
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }
    
    void *ctx = batch->ctx;
    int32_t expectedCount = fcount(batch);
    int32_t idx;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);
    double* ptr;

    if (*errorPtr)
    {
        return;
    }
    if (expectedCount <= 0)
    {
        simpleBatch_EmptyF64s(batch);
        return;
    }
    size_t currentSize;
    simpleBatch_InitConcatArrayF64(batch, expectedCount, &currentSize);
    ptr = *batch->f64Ptr;
    for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
    {
        *ptr = scalarFunc(ctx);
        if (*errorPtr)
        {
            break;
        }
        ++ptr;
    }
    simpleBatch_FinishConcatArrayF64(batch, *errorPtr, ptr - *batch->f64Ptr);
}

void SimpleBatch_Set_F64(FastDSSBatchAux* batch, altdss_func_v_cvp_f64 scalarFunc, int32_t valueCount, double* arg1)
{
    /*
    Example function: Bus_Set_Latitude 
    Total functions: 229
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }
    
    void *ctx = batch->ctx;
    int32_t expectedCount = fcount(batch);
    int32_t idx;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);
    ptrdiff_t valuePtrStep = (valueCount != -1) ? 1 : 0;

    if (*errorPtr)
    {
        return;
    }
    if (expectedCount <= 0)
    {
        return;
    }
    if (((valueCount != -1) && (valueCount < expectedCount)))
    {
        simpleBatch_ErrorArgSizes(dss, ctx, errorPtr);
        return;
    }
    for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
    {
        scalarFunc(ctx, *arg1);
        if (*errorPtr)
        {
            break;
        }
        arg1 += valuePtrStep;
    }
}

void SimpleBatch_Get_U16(FastDSSBatchAux* batch, altdss_func_u16_cvp scalarFunc)
{
    /*
    Example function: Bus_Get_Coorddefined 
    Total functions: 31
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }
    
    void *ctx = batch->ctx;
    int32_t expectedCount = fcount(batch);
    int32_t idx;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);
    int8_t* ptr;

    if (*errorPtr)
    {
        return;
    }
    if (expectedCount <= 0)
    {
        simpleBatch_EmptyI8s(batch);
        return;
    }
    size_t currentSize;
    simpleBatch_InitConcatArrayI8(batch, expectedCount, &currentSize);
    ptr = *batch->i8Ptr;
    for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
    {
        *ptr = scalarFunc(ctx);
        if (*errorPtr)
        {
            break;
        }
        ++ptr;
    }
    simpleBatch_FinishConcatArrayI8(batch, *errorPtr, ptr - *batch->i8Ptr);
}

void SimpleBatch_Get_U16_I32I32(FastDSSBatchAux* batch, altdss_func_u16_cvp_i32_i32 scalarFunc, int32_t valueCount, int32_t* arg1, int32_t* arg2)
{
    /*
    Example function: CktElement_IsOpen 
    Total functions: 1
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }
    
    void *ctx = batch->ctx;
    int32_t expectedCount = fcount(batch);
    int32_t idx;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);
    ptrdiff_t valuePtrStep = (valueCount != -1) ? 1 : 0;
    int8_t* ptr;

    if (*errorPtr)
    {
        return;
    }
    if (expectedCount <= 0)
    {
        simpleBatch_EmptyI8s(batch);
        return;
    }
    if (((valueCount != -1) && (valueCount < expectedCount)))
    {
        simpleBatch_ErrorArgSizes(dss, ctx, errorPtr);
        return;
    }
    size_t currentSize;
    simpleBatch_InitConcatArrayI8(batch, expectedCount, &currentSize);
    ptr = *batch->i8Ptr;
    for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
    {
        *ptr = scalarFunc(ctx, *arg1, *arg2);
        if (*errorPtr)
        {
            break;
        }
        ++ptr;
        arg1 += valuePtrStep;
        arg2 += valuePtrStep;
    }
    simpleBatch_FinishConcatArrayI8(batch, *errorPtr, ptr - *batch->i8Ptr);
}

void SimpleBatch_Set_U16(FastDSSBatchAux* batch, altdss_func_v_cvp_u16 scalarFunc, int32_t valueCount, uint16_t* arg1)
{
    /*
    Example function: CapControls_Set_UseVoltOverride 
    Total functions: 20
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }
    
    void *ctx = batch->ctx;
    int32_t expectedCount = fcount(batch);
    int32_t idx;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);
    ptrdiff_t valuePtrStep = (valueCount != -1) ? 1 : 0;

    if (*errorPtr)
    {
        return;
    }
    if (expectedCount <= 0)
    {
        return;
    }
    if (((valueCount != -1) && (valueCount < expectedCount)))
    {
        simpleBatch_ErrorArgSizes(dss, ctx, errorPtr);
        return;
    }
    for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
    {
        scalarFunc(ctx, *arg1);
        if (*errorPtr)
        {
            break;
        }
        arg1 += valuePtrStep;
    }
}

void SimpleBatch_Call(FastDSSBatchAux* batch, altdss_func_v_cvp scalarFunc)
{
    /*
    Example function: CapControls_Reset 
    Total functions: 28
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }
    
    void *ctx = batch->ctx;
    int32_t expectedCount = fcount(batch);
    int32_t idx;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);

    if (*errorPtr)
    {
        return;
    }
    if (expectedCount <= 0)
    {
        return;
    }
    for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
    {
        scalarFunc(ctx);
        if (*errorPtr)
        {
            break;
        }
    }
}

void SimpleBatch_Set_Z128(FastDSSBatchAux* batch, altdss_func_v_cvp_cf64p_i32 scalarFunc, int32_t valueCount, double* arg1)
{
    /*
    Example function: Reactors_Set_Z 
    Total functions: 4
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }
    
    void *ctx = batch->ctx;
    int32_t expectedCount = fcount(batch);
    int32_t idx;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);
    ptrdiff_t valuePtrStep = (valueCount != -1) ? 2 : 0;

    if (*errorPtr)
    {
        return;
    }
    if (expectedCount <= 0)
    {
        return;
    }
    if (((valueCount != -1) && (valueCount < expectedCount)))
    {
        simpleBatch_ErrorArgSizes(dss, ctx, errorPtr);
        return;
    }
    for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
    {
        scalarFunc(ctx, arg1, 2);
        if (*errorPtr)
        {
            break;
        }
        arg1 += valuePtrStep;
    }
}

void SimpleBatch_Set_Z128s(FastDSSBatchAux* batch, altdss_func_v_cvp_cf64p_i32 scalarFunc, int32_t valueCount, double** arg1, int32_t* arg2)
{
    /*
    Example function: Lines_Set_Yprim 
    Total functions: 1
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }
    
    void *ctx = batch->ctx;
    int32_t expectedCount = fcount(batch);
    int32_t idx;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);
    ptrdiff_t valuePtrStep = (valueCount != -1) ? 1 : 0;

    if (*errorPtr)
    {
        return;
    }
    if (expectedCount <= 0)
    {
        return;
    }
    if (((valueCount != -1) && (valueCount < expectedCount)))
    {
        simpleBatch_ErrorArgSizes(dss, ctx, errorPtr);
        return;
    }
    for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
    {
        scalarFunc(ctx, *arg1, *arg2);
        if (*errorPtr)
        {
            break;
        }
        arg1 += valuePtrStep;
        arg2 += valuePtrStep;
    }
}

void SimpleBatch_Set_F64s(FastDSSBatchAux* batch, altdss_func_v_cvp_cf64p_i32 scalarFunc, int32_t valueCount, double** arg1, int32_t* arg2)
{
    /*
    Example function: LineCodes_Set_Cmatrix 
    Total functions: 25
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }
    
    void *ctx = batch->ctx;
    int32_t expectedCount = fcount(batch);
    int32_t idx;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);
    ptrdiff_t valuePtrStep = (valueCount != -1) ? 1 : 0;

    if (*errorPtr)
    {
        return;
    }
    if (expectedCount <= 0)
    {
        return;
    }
    if (((valueCount != -1) && (valueCount < expectedCount)))
    {
        simpleBatch_ErrorArgSizes(dss, ctx, errorPtr);
        return;
    }
    for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
    {
        scalarFunc(ctx, *arg1, *arg2);
        if (*errorPtr)
        {
            break;
        }
        arg1 += valuePtrStep;
        arg2 += valuePtrStep;
    }
}

void SimpleBatch_Set_I32s(FastDSSBatchAux* batch, altdss_func_v_cvp_ci32p_i32 scalarFunc, int32_t valueCount, int32_t** arg1, int32_t* arg2)
{
    /*
    Example function: Capacitors_Set_States 
    Total functions: 2
    */
    altdss_func_i32_cvp ffirst, fnext, fcount;
    if (!SimpleBatch_SetupFuncs(batch, &ffirst, &fnext, &fcount))
    {
        return;
    }
    
    void *ctx = batch->ctx;
    int32_t expectedCount = fcount(batch);
    int32_t idx;
    const AltDSSCAPI* dss = batch->dss;
    int32_t *errorPtr = dss->Error_Get_NumberPtr(ctx);
    ptrdiff_t valuePtrStep = (valueCount != -1) ? 1 : 0;

    if (*errorPtr)
    {
        return;
    }
    if (expectedCount <= 0)
    {
        return;
    }
    if (((valueCount != -1) && (valueCount < expectedCount)))
    {
        simpleBatch_ErrorArgSizes(dss, ctx, errorPtr);
        return;
    }
    for (idx = ffirst(batch); idx && !*errorPtr; idx = fnext(batch))
    {
        scalarFunc(ctx, *arg1, *arg2);
        if (*errorPtr)
        {
            break;
        }
        arg1 += valuePtrStep;
        arg2 += valuePtrStep;
    }
}


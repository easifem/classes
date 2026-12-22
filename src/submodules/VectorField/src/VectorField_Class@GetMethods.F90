! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>

SUBMODULE(VectorField_Class) GetMethods
USE AbstractFE_Class, ONLY: AbstractFE_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeFEVariableSpace
USE BaseType, ONLY: TypeFEVariableVector
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE DOF_Method, ONLY: GetNodeLoc
USE DOF_Method, ONLY: GetNodeLoc_
USE DOF_Method, ONLY: OPERATOR(.tnodes.)
USE ElemshapeData_Method, ONLY: ElemshapeData_GetInterpolation => &
                                GetInterpolation
USE ElemshapeData_Method, ONLY: ElemshapeData_Deallocate => &
                                DEALLOCATE
USE FEVariable_Method, ONLY: FEVariable_Set => Set
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: NODES_FMT
USE InputUtility, ONLY: Input
USE MeshField_Class, ONLY: VectorMeshFieldInitiate
USE QuadraturePoint_Method, ONLY: QuadraturePoint_Initiate => Initiate
USE QuadraturePoint_Method, ONLY: QuadraturePoint_Deallocate => &
                                  DEALLOCATE
USE ReallocateUtility, ONLY: Reallocate
USE RealVector_Method, ONLY: GetValue_
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "VectorField_Class@GetMethods.F90"
#endif
CONTAINS

!----------------------------------------------------------------------------
!                                                                        Get
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Get1()"
LOGICAL(LGT) :: isok
#endif

LOGICAL(LGT) :: bool1, bool2
INTEGER(I4B) :: s(3), indx(obj%spaceCompo)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

bool1 = PRESENT(globalNode)
bool2 = PRESENT(spaceCompo)

#ifdef DEBUG_VER

isok = .NOT. (bool1 .AND. bool2)

CALL AssertError1(isok, myName, &
                  "Both globalNode and spaceCompo cannot be present")

isok = bool1 .OR. bool2
CALL AssertError1(isok, myName, &
                  "Either globalNode or spaceCompo should be present")

IF (bool1) THEN
  isok = SIZE(VALUE) .GE. obj%spaceCompo
  CALL AssertError1(isok, myName, "Size of value is not enough")
END IF

IF (bool2) THEN
  isok = SIZE(VALUE) .GE. (obj%dof .tNodes. 1_I4B)
  CALL AssertError1(isok, myName, "Size of value is not enough")
END IF

#endif

! globalnode present
IF (bool1) THEN
  CALL GetNodeLoc_(obj=obj%dof, idof=obj%idofs, nodenum=globalNode, &
                   ans=indx, tsize=tsize)

  CALL obj%GetMultiple(indx=indx, VALUE=VALUE, tsize=tsize)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN

END IF

!> Get all values ofspaceCompo
! IF (bool2) THEN

tsize = obj%dof .tNodes. 1_I4B

s = GetNodeLoc(obj=obj%dof, idof=spaceCompo)

CALL obj%GetMultiple(istart=s(1), iend=s(2), stride=s(3), VALUE=VALUE, &
                     tsize=tsize)

! END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Get1

!----------------------------------------------------------------------------
!                                                                        Get
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Get2()"
#endif

LOGICAL(LGT) :: isok, isDOF
INTEGER(I4B) :: s(3), jj, tnodes, tcompo, ii, kk

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%isInitiated(), myName, &
                  "VectorField_:: obj is not initiated")
#endif

tnodes = obj%dof .tNodes. 1_I4B
tcompo = obj%spaceCompo
isok = Input(option=force3D, DEFAULT=math%no)
IF (isok) tcompo = MAX(math%three_i, tcompo)

isDOF = storageFMT .EQ. obj%GetStorageFMT()
IF (isDOF) THEN
  nrow = tnodes
  ncol = tcompo
ELSE
  nrow = tcompo
  ncol = tnodes
END IF

#ifdef DEBUG_VER
isok = SIZE(VALUE, 1) .GE. nrow
CALL AssertError1(isok, myName, "Number of rows in value is not enough")

isok = SIZE(VALUE, 2) .GE. ncol
CALL AssertError1(isok, myName, "Number of cols in value is not enough")
#endif

IF (obj%engine%chars() .EQ. "NATIVE_SERIAL") THEN
  CALL GetValue_(obj=obj%realVec, dofobj=obj%dof, idof=obj%idofs, &
                 VALUE=VALUE, nrow=ii, ncol=kk, storageFMT=storageFMT)

ELSE
  DO jj = 1, obj%spaceCompo
    s = GetNodeLoc(obj=obj%dof, idof=jj)

    IF (isDOF) THEN
      CALL obj%GetMultiple(istart=s(1), iend=s(2), stride=s(3), &
                           VALUE=VALUE(1:tnodes, jj), tsize=ii)
    ELSE
      CALL obj%GetMultiple(istart=s(1), iend=s(2), stride=s(3), &
                           VALUE=VALUE(jj, 1:tnodes), tsize=ii)
    END IF
  END DO
END IF

! set the extra components of force3D to zero
IF (isDOF) THEN
  VALUE(1:nrow, obj%spaceCompo + 1:ncol) = math%zero
ELSE
  VALUE(obj%spaceCompo + 1:nrow, 1:ncol) = math%zero
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Get2

!----------------------------------------------------------------------------
!                                                                        Get
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Get3()"
#endif

LOGICAL(LGT) :: isok, isDOF
INTEGER(I4B) :: jj, tnodes, tcompo, ii, kk

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%isInitiated(), myName, &
                  "VectorField_:: obj is not initiated")
#endif

#include "../../include/localNodeError.F90"

tnodes = SIZE(globalNode)
tcompo = obj%spaceCompo
isok = Input(option=force3D, DEFAULT=math%no)
IF (isok) tcompo = MAX(math%three_i, tcompo)

isDOF = storageFMT .EQ. obj%GetStorageFMT()
IF (isDOF) THEN
  nrow = tnodes
  ncol = tcompo
ELSE
  nrow = tcompo
  ncol = tnodes
END IF

#ifdef DEBUG_VER
isok = SIZE(VALUE, 1) .GE. nrow
CALL AssertError1(isok, myName, "Number of rows in value is not enough")

isok = SIZE(VALUE, 2) .GE. ncol
CALL AssertError1(isok, myName, "Number of cols in value is not enough")
#endif

IF (obj%engine%chars() .EQ. "NATIVE_SERIAL") THEN
  CALL GetValue_(obj=obj%realVec, dofobj=obj%dof, idof=obj%idofs, &
                 VALUE=VALUE, nrow=ii, ncol=kk, storageFMT=storageFMT, &
                 nodenum=globalNode)

ELSE
  DO jj = 1, obj%spaceCompo
    IF (isDOF) THEN
      CALL obj%Get(globalNode=globalNode, islocal=islocal, &
                   VALUE=VALUE(1:tnodes, jj), tsize=ii, spaceCompo=jj)
    ELSE
      CALL obj%Get(globalNode=globalNode, islocal=islocal, &
                   VALUE=VALUE(jj, 1:tnodes), tsize=ii, spaceCompo=jj)
    END IF
  END DO
END IF

! set the extra components of force3D to zero
IF (isDOF) THEN
  VALUE(1:nrow, obj%spaceCompo + 1:ncol) = math%zero
ELSE
  VALUE(obj%spaceCompo + 1:nrow, 1:ncol) = math%zero
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Get3

!----------------------------------------------------------------------------
!                                                                        Get
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Get4()"
#endif

INTEGER(I4B) :: indx(SIZE(globalNode))

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#include "../../include/localNodeError.F90"

IF (obj%engine%chars() .EQ. "NATIVE_SERIAL") THEN
  CALL GetValue_(obj=obj%realVec, dofobj=obj%dof, ivar=1, &
                 idof=spaceCompo, VALUE=VALUE, tsize=tsize, &
                 nodenum=globalNode)

ELSE
  CALL GetNodeLoc_(obj=obj%dof, nodenum=globalNode, idof=spaceCompo, &
                   ans=indx, tsize=tsize)
  CALL obj%GetMultiple(indx=indx, VALUE=VALUE, tsize=tsize)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Get4

!----------------------------------------------------------------------------
!                                                                        Get
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get5
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Get5()"
#endif

INTEGER(I4B) :: indx

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%isInitiated(), myName, &
                  'VectorField_::obj is not initiated')

CALL AssertError3(spaceCompo, obj%spaceCompo, myName, &
                  'a=spaceCompo, b=obj%spaceCompo')

#endif

#include "../../include/localNodeError.F90"

indx = GetNodeLoc(obj=obj%dof, nodenum=globalNode, idof=spaceCompo)
CALL obj%GetSingle(VALUE=VALUE, indx=indx)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Get5

!----------------------------------------------------------------------------
!                                                                        Get
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get6
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Get6()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%GetFEVariable(VALUE=VALUE, globalNode=globalNode, islocal=islocal)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Get6

!----------------------------------------------------------------------------
!                                                                       Get
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get7
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Get7()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%isInitiated(), myName, &
                  'VectorField_::obj is not initiated')
#endif

#ifdef DEBUG_VER
CALL AssertError1(VALUE%isInitiated(), myName, &
                  'VectorField_::value is not initiated')
#endif

! Set13 of VALUE copies the values whatever the engines are; COPY
! needs the same engine
CALL VALUE%Set(VALUE=obj)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Get7

!----------------------------------------------------------------------------
!                                                           GetFEVariable
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetFEVariable
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetFEVariable()"
#endif
REAL(DFP) :: v(obj%spaceCompo, SIZE(globalNode))
INTEGER(I4B) :: nrow, ncol

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%Get(VALUE=v, nrow=nrow, ncol=ncol, globalNode=globalNode, &
             islocal=islocal, storageFMT=TypeFieldOpt%storageFormatNodes)

VALUE = NodalVariable(v, TypeFEVariableVector, TypeFEVariableSpace)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetFEVariable

!----------------------------------------------------------------------------
!                                                                  MeshField
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetMeshField
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetMeshField()"
#endif

LOGICAL(LGT) :: isMeshFieldInit
CHARACTER(:), ALLOCATABLE :: name, engine
INTEGER(I4B) :: spaceCompo(1), maxCon, tElements, iel, ii, maxNNE, &
                xij_i, xij_j, elemCoord_i, elemCoord_j, tSolCon, &
                refElemCoord_i, refElemCoord_j, maxFedofCon, nrow, &
                ncol
TYPE(FEVariable_) :: fevar, sol_fevar
TYPE(QuadraturePoint_) :: quad
TYPE(ElemShapeData_) :: elemsd, geoelemsd
REAL(DFP), ALLOCATABLE :: xij(:, :), elemCoord(:, :), sol(:, :), &
                          refElemCoord(:, :)
INTEGER(I4B), ALLOCATABLE :: solCon(:)
CLASS(AbstractMesh_), POINTER :: mesh
CLASS(AbstractFE_), POINTER :: feptr, geofeptr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

isMeshFieldInit = meshField%IsInitiated()
name = obj%GetName()
engine = obj%GetEngineName()

spaceCompo = obj%GetSpaceCompo(1)
IF (spaceCompo(1) .LT. 3) spaceCompo = math%three_i

mesh => obj%fedof%GetMeshPointer()
maxNNE = mesh%GetMaxNNE()
! maxNNE is the maximum number of nodes in an element of a mesh
! It will be used for allocating geocon, refElemCoord, and elemCoord
tElements = mesh%GetTotalElements()
! tElements is the total number of elements in the mesh
maxFedofCon = obj%fedof%GetMaxTotalConnectivity()
! maxFedofCon is the maximum number of connectivity in the fedof
! It will be used to allocate sol and solCon

maxCon = 0
DO iel = 1, tElements
  feptr => obj%fedof%GetFEPointer(globalElement=iel, islocal=math%yes)
  ii = feptr%GetTotalInterpolationPoints(order=order, ipType=ipType)
  maxCon = MAX(maxCon, ii)
END DO
! maxCon is the maximum number of interpolation points in
! in the fedof, it will be used to allocate xij, quad, fevar

IF (.NOT. isMeshFieldInit) THEN
  CALL VectorMeshFieldInitiate( &
    obj=meshField, name=name, fieldType=TypeFieldOpt%normal, &
    varType=TypeFieldOpt%space, engine=engine, &
    defineOn=TypeFieldOpt%nodal, nns=maxCon, mesh=mesh, &
    spaceCompo=spaceCompo(1))
END IF

CALL Reallocate(elemCoord, 3, maxNNE)
CALL Reallocate(refElemCoord, 3, maxNNE)
CALL Reallocate(sol, spaceCompo(1), maxFedofCon)
CALL Reallocate(solCon, maxFedofCon)
CALL Reallocate(xij, 4, maxCon)
CALL QuadraturePoint_Initiate(obj=quad, txi=math%three_i, tpoints=maxCon)

fevar = QuadratureVariable(nrow=spaceCompo(1), ncol=maxCon, &
                           RANK=TypeFEVariableVector, &
                           varType=TypeFEVariableSpace)

sol_fevar = NodalVariable(nrow=spaceCompo(1), ncol=maxFedofCon, &
                          RANK=TypeFEVariableVector, &
                          varType=TypeFEVariableSpace)

DO iel = 1, tElements
  IF (.NOT. mesh%isElementActive(globalElement=iel, islocal=math%yes)) CYCLE

  CALL obj%geofedof%SetFE(globalElement=iel, islocal=math%yes)
  CALL obj%fedof%SetFE(globalElement=iel, islocal=math%yes)

  feptr => obj%fedof%GetFEPointer(globalElement=iel, islocal=math%yes)
  geofeptr => obj%geofedof%GetFEPointer(globalElement=iel, islocal=math%yes)

  CALL feptr%GetRefElemCoord(ans=refElemCoord, nrow=refElemCoord_i, &
                             ncol=refElemCoord_j)

  CALL feptr%GetInterpolationPoints( &
    xij=refElemCoord, ans=xij, nrow=xij_i, ncol=xij_j, order=order, &
    ipType=ipType)

  CALL QuadraturePoint_Initiate(obj=quad, points=xij(1:4, 1:xij_j))

  CALL feptr%GetLocalElemShapeData(elemsd=elemsd, quad=quad)

  CALL geofeptr%GetLocalElemShapeData(elemsd=geoelemsd, quad=quad)

  CALL mesh%GetNodeCoord(globalElement=iel, nodeCoord=elemCoord, &
                         nrow=elemCoord_i, ncol=elemCoord_j, &
                         islocal=math%yes)

  ! This step is necessary to fix the orientation in Lagrange elements
  CALL feptr%GetGlobalElemShapeData( &
    elemsd=elemsd, geoelemsd=geoelemsd, &
    xij=elemCoord(1:elemCoord_i, 1:elemCoord_j))

  CALL obj%fedof%GetConnectivity_( &
    ans=solCon, tsize=tSolCon, globalElement=iel, &
    islocal=math%yes, opt='A')

  ! nrow is at least 3 because force3D is true
  CALL obj%Get(VALUE=sol, nrow=nrow, ncol=ncol, &
               globalNode=solCon(1:tSolCon), storageFMT=NODES_FMT, &
               islocal=math%yes, force3D=math%yes)

  CALL FEVariable_Set(obj=sol_fevar, val=sol(1:nrow, 1:ncol), &
                      RANK=TypeFEVariableVector, &
                      varType=TypeFEVariableSpace, &
                      scale=math%one, addContribution=math%no)

  CALL ElemshapeData_GetInterpolation(obj=elemsd, ans=fevar, val=sol_fevar)

  CALL meshField%Insert(globalElement=iel, islocal=math%yes, &
                        fevar=fevar)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetMeshField

!----------------------------------------------------------------------------
!                                                   GetVtkUnstructuredValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetVtkUnstructuredValue1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetVtkUnstructuredValue1()"
#endif
REAL(DFP), ALLOCATABLE :: refElemCoord(:, :), xij(:, :), &
                          nodalValue(:, :)
INTEGER(I4B), ALLOCATABLE :: fecon(:)
INTEGER(I4B) :: maxNNE, maxCon, tsize, nrow, ncol

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

maxNNE = obj%geofedof%GetMaxTotalConnectivity()
maxCon = obj%fedof%GetMaxTotalConnectivity()
tsize = obj%fedof%GetSumElemTotalDOF()

CALL Reallocate(VALUE, 3, tsize)
CALL Reallocate(nodalValue, obj%spaceCompo, maxCon)
CALL Reallocate(fecon, maxCon)
CALL Reallocate(xij, 4, maxCon)
CALL Reallocate(refElemCoord, 3, maxNNE)

CALL obj%GetVtkUnstructuredValue(VALUE=VALUE, nrow=nrow, ncol=ncol, &
                                 refElemCoord=refElemCoord, xij=xij, &
                                 nodalValue=nodalValue, fecon=fecon)

IF (ALLOCATED(nodalValue)) DEALLOCATE (nodalValue)
IF (ALLOCATED(fecon)) DEALLOCATE (fecon)
IF (ALLOCATED(xij)) DEALLOCATE (xij)
IF (ALLOCATED(refElemCoord)) DEALLOCATE (refElemCoord)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetVtkUnstructuredValue1

!----------------------------------------------------------------------------
!                                                   GetVtkUnstructuredValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetVtkUnstructuredValue2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetVtkUnstructuredValue2()"
#endif
CLASS(AbstractMesh_), POINTER :: mesh
CLASS(AbstractFE_), POINTER :: feptr
TYPE(QuadraturePoint_) :: quad
TYPE(ElemShapeData_) :: elemsd
INTEGER(I4B) :: tElements, iel, ii, ip0, cellOrder(3), ipType(3), &
                xij_nrow, xij_ncol, refElemCoord_nrow, refElemCoord_ncol, &
                nodalValue_nrow, nodalValue_ncol, tfecon, spaceCompo, &
                maxNNE, maxCon, topoIndx, lastTopoIndx, lastOrder
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

mesh => obj%fedof%GetMeshPointer()
tElements = mesh%GetTotalElements()
spaceCompo = obj%spaceCompo
ipType = TypeInterpolationOpt%equidistance

! lazy compute and cached
nrow = 3
ncol = obj%fedof%GetSumElemTotalDOF()
maxNNE = obj%geofedof%GetMaxTotalConnectivity()
maxCon = obj%fedof%GetMaxTotalConnectivity()

#ifdef DEBUG_VER
CALL AssertError3(nrow, SIZE(VALUE, 1), myName, &
                  "a=3, b=size(value,1)")
CALL AssertError3(ncol, SIZE(VALUE, 2), myName, &
                  "a=GetSumElemTotalDOF, b=size(value,2)")
CALL AssertError3(spaceCompo, SIZE(nodalValue, 1), myName, &
                  "a=spaceCompo, b=size(nodalValue,1)")
CALL AssertError3(maxCon, SIZE(nodalValue, 2), myName, &
                  "a=maxCon, b=size(nodalValue,2)")
CALL AssertError3(maxCon, SIZE(fecon), myName, &
                  "a=maxCon, b=size(fecon)")
CALL AssertError3(math%four_i, SIZE(xij, 1), myName, &
                  "a=4, b=size(xij,1)")
CALL AssertError3(maxCon, SIZE(xij, 2), myName, &
                  "a=maxCon, b=size(xij,2)")
CALL AssertError3(math%three_i, SIZE(refElemCoord, 1), myName, &
                  "a=3, b=size(refElemCoord,1)")
CALL AssertError3(maxNNE, SIZE(refElemCoord, 2), myName, &
                  "a=maxNNE, b=size(refElemCoord,2)")
#endif

xij(1:4, 1:maxCon) = math%zero
refElemCoord(1:3, 1:maxNNE) = math%zero

! rows after spaceCompo stay zero
VALUE(spaceCompo + 1:nrow, 1:ncol) = math%zero

ip0 = 0
lastTopoIndx = 0
lastOrder = -1

elemLoop: DO iel = 1, tElements

  isok = mesh%isElementActive(globalElement=iel, islocal=math%yes)
  IF (.NOT. isok) CYCLE elemLoop

  ! order of the VTK cell
  CALL obj%fedof%GetCellOrder(ans=cellOrder, tsize=ii, &
                              globalElement=iel, islocal=math%yes)
  cellOrder(2:3) = cellOrder(1)
  topoIndx = mesh%GetElemTopologyIndx(globalElement=iel, islocal=math%yes)

  ! finite element of fedof, SetFE also sets the orientation of the
  ! element, which is used by FixOrientOfNptrs below
  CALL obj%fedof%SetFE(globalElement=iel, islocal=math%yes)
  feptr => obj%fedof%GetFEPointer(globalElement=iel, islocal=math%yes)

  ! The local shape data at the VTK points depends only on the finite
  ! element (topology) and the cell order, so it is computed again only
  ! when one of them changes
  isok = (topoIndx .NE. lastTopoIndx) .OR. (cellOrder(1) .NE. lastOrder)
  IF (isok) THEN
    lastTopoIndx = topoIndx
    lastOrder = cellOrder(1)

    ! Get nodal coordinates of reference element
    CALL feptr%GetRefElemCoord(ans=refElemCoord, nrow=refElemCoord_nrow, &
                               ncol=refElemCoord_ncol)

    CALL feptr%GetInterpolationPoints( &
      xij=refElemCoord(1:refElemCoord_nrow, 1:refElemCoord_ncol), &
      ans=xij, nrow=xij_nrow, ncol=xij_ncol, order=cellOrder, &
      ipType=ipType)

    CALL QuadraturePoint_Initiate(obj=quad, points=xij(1:4, 1:xij_ncol))

    ! local shape functions, the orientation is fixed in the connectivity
    CALL feptr%GetLocalElemShapeData(elemsd=elemsd, quad=quad)
  END IF

  ! Get the connectivity and fix the connectivity
  CALL obj%fedof%GetConnectivity_(ans=fecon, tsize=tfecon, opt="A", &
                                  globalElement=iel, islocal=math%yes)
  CALL feptr%FixOrientOfNptrs(fecon, tfecon)

  CALL obj%Get(VALUE=nodalValue, nrow=nodalValue_nrow, ncol=nodalValue_ncol, &
               globalNode=fecon(1:tfecon), &
               storageFMT=TypeFieldOpt%storageFormatNodes, &
               islocal=math%yes)

#ifdef DEBUG_VER
  CALL AssertError3(nodalValue_ncol, elemsd%nns, myName, &
                    "a=nodalValue_ncol, b=elemsd%nns")
  CALL AssertError3(xij_ncol, elemsd%nips, myName, &
                    "a=xij_ncol, b=elemsd%nips")
#endif
  VALUE(1:nodalValue_nrow, ip0 + 1:ip0 + xij_ncol) = &
    MATMUL(nodalValue(1:nodalValue_nrow, 1:nodalValue_ncol), &
           elemsd%N(1:nodalValue_ncol, 1:xij_ncol))

  ip0 = ip0 + xij_ncol
END DO elemLoop

NULLIFY (mesh, feptr)
CALL QuadraturePoint_Deallocate(quad)
CALL ElemShapeData_Deallocate(elemsd)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetVtkUnstructuredValue2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE GetMethods

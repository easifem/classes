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

SUBMODULE(AbstractMeshField_Class) ConstructorMethods
USE AbstractFE_Class, ONLY: AbstractFE_
USE BaseType, ONLY: CellFEWorkData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableScalar
USE BaseType, ONLY: TypeFEVariableSpace
USE CellFEWorkData_Method, ONLY: CellFEWorkDataDeallocate => DEALLOCATE
USE CellFEWorkData_Method, ONLY: CellFEWorkDataInitiate => Initiate
USE Display_Method, ONLY: ToString
USE ElemshapeData_Method, ONLY: GetSumEffectiveWeight
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
USE ReallocateUtility, ONLY: Reallocate
USE SafeSizeUtility, ONLY: SafeSize
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "AbstractMeshField_Class@ConstructorMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%isInit = math%no
obj%fieldType = typefield%normal
obj%name = ""
obj%engine = ""
obj%tSize = 0
obj%defineOn = 0
obj%varType = 0
obj%RANK = 0
obj%totalShape = 0

IF (ALLOCATED(obj%val)) DEALLOCATE (obj%val)
IF (ALLOCATED(obj%indxVal)) DEALLOCATE (obj%indxVal)

IF (ALLOCATED(obj%ss)) DEALLOCATE (obj%ss)
IF (ALLOCATED(obj%indxShape)) DEALLOCATE (obj%indxShape)

obj%mesh => NULL()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate1()"
#endif

INTEGER(I4B) :: ii, tsize

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%isInit = obj2%isInit
obj%fieldType = obj2%fieldType
obj%name = obj2%name
obj%engine = obj2%engine
obj%tSize = obj2%tSize
obj%defineOn = obj2%defineOn
obj%RANK = obj2%RANK
obj%varType = obj2%varType
obj%totalShape = obj2%totalShape
obj%maxShape = obj2%maxShape

tsize = SafeSize(obj2%ss)
CALL Reallocate(obj%ss, tsize)
DO CONCURRENT(ii=1:tsize)
  obj%ss(ii) = obj2%ss(ii)
END DO

tsize = SafeSize(obj2%indxShape)
CALL Reallocate(obj%indxShape, tsize)
DO CONCURRENT(ii=1:tsize)
  obj%indxShape(ii) = obj2%indxShape(ii)
END DO

tsize = SafeSize(obj2%indxVal)
CALL Reallocate(obj%indxVal, tsize)
DO CONCURRENT(ii=1:tsize)
  obj%indxVal(ii) = obj2%indxVal(ii)
END DO

tsize = SafeSize(obj2%val)
CALL Reallocate(obj%val, tsize)
DO CONCURRENT(ii=1:tsize)
  obj%val(ii) = obj2%val(ii)
END DO

obj%mesh => obj2%mesh

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate1

!----------------------------------------------------------------------------
!                                                                   Iniitate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate2()"
LOGICAL(LGT) :: isok
#endif

CLASS(UserFunction_), POINTER :: func

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = material%IsMaterialPresent(name)
CALL AssertError1(isok, myname, 'Material name = '//name//" not found.")
#endif

func => NULL()
func => material%GetMaterialPointer(name)

#ifdef DEBUG_VER
isok = ASSOCIATED(func)
CALL AssertError1(isok, myname, 'Material pointer not found.')
#endif

CALL obj%Initiate(name=name, func=func, engine=engine, nnt=nnt, mesh=mesh)

NULLIFY (func)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate2

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate3()"
#endif

INTEGER(I4B) :: RANK, nns, varType, fieldType, &
                spaceCompo, dims(2), s(4), tsize

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nns = mesh%GetMaxNNE()
RANK = func%GetReturnType()
varType = func%GetArgType()
spaceCompo = func%GetNumReturns()
dims = func%GetReturnShape()

fieldType = typefield%normal
! IF (varType .EQ. typefield%constant) fieldType = varType
! I have commented above line as it causes issue when we have multiple
! domains with constant varType

CALL AbstractMeshFieldGetShapeAndSize( &
  RANK=RANK, varType=varType, s=s, tsize=tsize, nns=nns, &
  spaceCompo=spaceCompo, dim1=dims(1), dim2=dims(2), nnt=nnt)

CALL obj%Initiate( &
  name=name, fieldType=fieldType, varType=varType, &
  engine=engine, defineOn=typefield%nodal, &
  RANK=RANK, s=s(1:tsize), mesh=mesh)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate3

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate4()"
#endif

INTEGER(I4B) :: tsize

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()
obj%isInit = math%yes
obj%fieldType = fieldType
obj%name = name
obj%engine = engine
obj%defineOn = defineOn
obj%varType = varType
obj%RANK = RANK
obj%totalShape = SIZE(s)

#ifdef DEBUG_VER
CALL AssertError3(obj%totalShape, fevaropt%maxRank, myName, &
                  "a=obj%totalShape, b=fevaropt%maxRank")
#endif

obj%maxShape(1:obj%totalShape) = s(1:obj%totalShape)

! tSize
IF (obj%fieldType .EQ. typefield%constant) THEN
  obj%tSize = 1
ELSE
  obj%tSize = mesh%GetTotalElements()
END IF

! indxVal
CALL Reallocate(obj%indxVal, obj%tSize + 1)
obj%indxVal = 1

! val
tsize = PRODUCT(s(1:obj%totalShape))
CALL Reallocate(obj%val, tsize * obj%tSize)

! indxShape
CALL Reallocate(obj%indxShape, obj%tSize + 1)
obj%indxShape = 1

! ss
CALL Reallocate(obj%ss, obj%totalShape * obj%tSize)

! mesh
obj%mesh => mesh

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate4

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate7
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate7()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: iel, jj, nshape
LOGICAL(LGT) :: isSame

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()
obj%isInit = math%yes
obj%fieldType = fieldType
obj%name = name
obj%engine = engine
obj%defineOn = defineOn
obj%varType = varType
obj%RANK = RANK
nshape = SIZE(elemShape, 1)
obj%totalShape = nshape

IF (obj%fieldType .EQ. typefield%constant) THEN
  obj%tSize = 1
ELSE
  obj%tSize = mesh%GetTotalElements()
END IF

#ifdef DEBUG_VER
CALL AssertError3(nshape, fevaropt%maxRank, myName, &
                  "a=SIZE(elemShape, 1), b=fevaropt%maxRank")
#endif

! one column: all elements have the same shape
isSame = SIZE(elemShape, 2) .EQ. 1

#ifdef DEBUG_VER
IF (.NOT. isSame) THEN
  CALL AssertError2(SIZE(elemShape, 2), obj%tSize, myName, &
                    "number of col in elemShape is not 1, a=SIZE(elemShape, 2), "// &
                    "b=obj%tSize, ")
END IF
#endif

#ifdef DEBUG_VER
isok = ALL(elemShape .GE. 0)
CALL AssertError1(isok, myName, "elemShape should not be negative.")
#endif

obj%maxShape(1:nshape) = MAXVAL(elemShape, DIM=2)

CALL Reallocate(obj%indxVal, obj%tSize + 1)
CALL Reallocate(obj%indxShape, obj%tSize + 1)
CALL Reallocate(obj%ss, nshape * obj%tSize)

obj%indxVal(1) = 1
obj%indxShape(1) = 1
DO iel = 1, obj%tSize
  jj = MERGE(1_I4B, iel, isSame)
  obj%indxVal(iel + 1) = obj%indxVal(iel) + PRODUCT(elemShape(:, jj))
  obj%indxShape(iel + 1) = obj%indxShape(iel) + nshape
  obj%ss(obj%indxShape(iel):obj%indxShape(iel + 1) - 1) = elemShape(:, jj)
END DO

ALLOCATE (obj%val(obj%indxVal(obj%tSize + 1) - 1))
obj%val = math%zero

obj%mesh => mesh

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate7

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate5
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate5()"
LOGICAL(LGT) :: isok
#endif

CLASS(UserFunction_), POINTER :: func

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = material%IsMaterialPresent(name)
CALL AssertError1(isok, myname, 'Material name = '//name//" not found.")
#endif

func => NULL()
func => material%GetMaterialPointer(name)

#ifdef DEBUG_VER
isok = ASSOCIATED(func)
CALL AssertError1(isok, myname, 'Material pointer not found.')
#endif

CALL obj%Initiate(name=name, func=func, engine=engine, nnt=nnt, &
                  quadField=quadField)

NULLIFY (func)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate5

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate6
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate6()"
#endif

INTEGER(I4B) :: RANK, nns, varType, fieldType, &
                spaceCompo, dims(2), s(4), tsize
CLASS(AbstractMesh_), POINTER :: mesh

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

mesh => quadField%GetMeshPointer()

! nns should be maximum number of quadrature points in quadField
nns = quadField%GetMaxNNE()
RANK = func%GetReturnType()
varType = func%GetArgType()
spaceCompo = func%GetNumReturns()
dims = func%GetReturnShape()

fieldType = typefield%normal

CALL AbstractMeshFieldGetShapeAndSize( &
  RANK=RANK, varType=varType, s=s, tsize=tsize, nns=nns, &
  spaceCompo=spaceCompo, dim1=dims(1), dim2=dims(2), nnt=nnt)

CALL obj%Initiate( &
  name=name, fieldType=fieldType, varType=varType, &
  engine=engine, defineOn=typefield%quadrature, &
  RANK=RANK, s=s(1:tsize), mesh=mesh)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate6

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate8
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate8()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: iel, nelem, imat, rank0, nshape
LOGICAL(LGT), ALLOCATABLE :: isVarying(:)
INTEGER(I4B), ALLOCATABLE :: elemShape(:, :), nptrs(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

rank0 = typefield%vector
IF (PRESENT(RANK)) rank0 = RANK

#ifdef DEBUG_VER
CALL CheckPropNames(material=material, propNames=propNames, &
                    myName=myName)
isok = rank0 .EQ. typefield%vector .OR. rank0 .EQ. typefield%scalar
CALL AssertError1(isok, myName, "rank should be vector or scalar.")
IF (rank0 .EQ. typefield%scalar) THEN
  CALL AssertError2(SIZE(propNames), 1, myName, &
                    "a=SIZE(propNames), b=1 (scalar field)")
END IF
#endif

! a material varies if one of its functions depends on space
ALLOCATE (isVarying(SIZE(material)))
CALL MaterialIsVarying(material=material, propNames=propNames, &
                       ans=isVarying)

#ifdef DEBUG_VER
IF (defineOn .EQ. typefield%quadrature .AND. ANY(isVarying)) THEN
  isok = PRESENT(quadField)
  IF (isok) isok = quadField%IsInitiated()
  CALL AssertError1(isok, myName, "quadField should hold the "// &
                    "quadrature points: a property varies in space.")
END IF
#endif

! a vector block is [n, columns], a scalar block [columns]
nshape = MERGE(1, 2, rank0 .EQ. typefield%scalar)
nelem = mesh%GetTotalElements()
ALLOCATE (elemShape(nshape, nelem), nptrs(mesh%GetMaxNNE()))
elemShape(1, :) = SIZE(propNames)
elemShape(nshape, :) = 0

iel_loop: DO iel = 1, nelem
  IF (.NOT. mesh%isElementActive(globalElement=iel, islocal=math%yes)) THEN
    CYCLE iel_loop
  END IF
  imat = mesh%GetMaterial(medium=medium, globalElement=iel, &
                          islocal=math%yes)
  IF (imat .LT. 1 .OR. imat .GT. SIZE(material)) CYCLE iel_loop

  elemShape(nshape, iel) = 1
  IF (.NOT. isVarying(imat)) CYCLE iel_loop
  elemShape(nshape, iel) = ElementColumns(mesh=mesh, iel=iel, &
                                          defineOn=defineOn, nptrs=nptrs, &
                                          quadField=quadField)
END DO iel_loop

CALL obj%Initiate(name=name, fieldType=typefield%normal, engine=engine, &
                  defineOn=defineOn, varType=typefield%space, &
                  RANK=rank0, elemShape=elemShape, mesh=mesh)

DEALLOCATE (isVarying, elemShape, nptrs)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate8

!----------------------------------------------------------------------------
!                                                        InitiateCellMeasure
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_InitiateCellMeasure
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_InitiateCellMeasure()"
#endif

TYPE(CellFEWorkData_) :: cell
CLASS(AbstractMesh_), POINTER :: meshptr
CLASS(AbstractFE_), POINTER :: feptr, geofeptr
INTEGER(I4B) :: iel, telements
INTEGER(I4B) :: elemShape(1, 1)
REAL(DFP) :: val(1, 1)
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

meshptr => fedof%GetMeshPointer()
telements = meshptr%GetTotalElements()

! one column: the same shape [1] in every cell
elemShape = 1

CALL obj%Initiate( &
  name=name, fieldType=typefield%normal, engine=engine, &
  defineOn=typefield%quadrature, varType=fevaropt%constant, &
  RANK=fevaropt%scalar, elemShape=elemShape, mesh=meshptr)

CALL CellFEWorkDataInitiate( &
  obj=cell, maxFeCon=fedof%GetMaxTotalConnectivity(), &
  maxGeoFeCon=geofedof%GetMaxTotalConnectivity())

cellLoop: DO iel = 1, telements
  isok = meshptr%IsElementActive(globalElement=iel, islocal=math%yes)
  IF (.NOT. isok) CYCLE cellLoop

  CALL fedof%GetCellFEWorkData_(geofedof=geofedof, work=cell, &
                                feptr=feptr, geofeptr=geofeptr, &
                                globalElement=iel, islocal=math%yes)

  val(1, 1) = GetSumEffectiveWeight(cell%elemsd)
  CALL obj%SetElementValue(globalElement=iel, islocal=math%yes, val=val)
END DO cellLoop

CALL CellFEWorkDataDeallocate(cell)
NULLIFY (meshptr, feptr, geofeptr)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_InitiateCellMeasure

!----------------------------------------------------------------------------
!                                                InitiateScalarSpaceFEVariable
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_InitiateScalarSpaceFEVariable
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_InitiateScalarSpaceFEVariable()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (obj%defineOn .EQ. fevaropt%nodal) THEN
  ans = NodalVariable(tsize=tsize, RANK=TypeFEVariableScalar, &
                      vartype=TypeFEVariableSpace)
ELSE
  ans = QuadratureVariable(tsize=tsize, RANK=TypeFEVariableScalar, &
                           vartype=TypeFEVariableSpace)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_InitiateScalarSpaceFEVariable

!----------------------------------------------------------------------------
!                                                          MaterialIsVarying
!----------------------------------------------------------------------------

!> True for a material whose function of some property depends on space

SUBROUTINE MaterialIsVarying(material, propNames, ans)
  CLASS(AbstractMaterialPointer_), INTENT(INOUT) :: material(:)
  TYPE(String), INTENT(IN) :: propNames(:)
  LOGICAL(LGT), INTENT(INOUT) :: ans(:)

  INTEGER(I4B) :: imat

  mat_loop: DO imat = 1, SIZE(material)
    ans(imat) = material(imat)%ptr%HasPropArgType(propNames=propNames, &
                                                  argType=fevaropt%space)
  END DO mat_loop
END SUBROUTINE MaterialIsVarying

!----------------------------------------------------------------------------
!                                                             ElementColumns
!----------------------------------------------------------------------------

!> Columns of an element whose material varies in space: its number of
! nodes (nodal) or of quadrature points (quadrature)

FUNCTION ElementColumns(mesh, iel, defineOn, nptrs, quadField) RESULT(ans)
  CLASS(AbstractMesh_), INTENT(IN) :: mesh
  INTEGER(I4B), INTENT(IN) :: iel
  INTEGER(I4B), INTENT(IN) :: defineOn
  INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
  CLASS(AbstractMeshField_), OPTIONAL, INTENT(IN) :: quadField
  INTEGER(I4B) :: ans

  INTEGER(I4B) :: blockShape(4), tsize

  IF (defineOn .EQ. typefield%quadrature) THEN
    CALL quadField%GetShape(globalElement=iel, islocal=math%yes, &
                            ans=blockShape, tsize=tsize)
    ans = blockShape(tsize)
  ELSE
    CALL mesh%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                               ans=nptrs, tsize=ans)
  END IF
END FUNCTION ElementColumns

!----------------------------------------------------------------------------
!                                                              Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"
#include "./include/CheckPropNames.F90"

END SUBMODULE ConstructorMethods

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

SUBMODULE(AbstractMeshField_Class) SetMethods
USE Display_Method, ONLY: ToString
USE FEVariable_Method, ONLY: FEVariable_Deallocate => DEALLOCATE
USE FEVariable_Method, ONLY: FEVariable_SIZE => Size
USE FEVariable_Method, ONLY: FEVariable_Shape => Shape
USE ReallocateUtility, ONLY: Reallocate
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE UserFunction_Class, ONLY: UserFunctionPointer_
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "AbstractMeshField_Class@SetMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                   MasterSet
!----------------------------------------------------------------------------

SUBROUTINE MasterSet(val, indxVal, set_val, indx, tsize, ss, indxShape, s, &
                     tshape)
  REAL(DFP), INTENT(INOUT) :: val(:)
  INTEGER(I4B), INTENT(IN) :: indxVal(:)
  REAL(DFP), INTENT(IN) :: set_val(:)
  INTEGER(I4B), INTENT(IN) :: indx
  INTEGER(I4B), INTENT(IN) :: tsize
  INTEGER(I4B), INTENT(INOUT) :: ss(:)
  INTEGER(I4B), INTENT(IN) :: indxShape(:)
  INTEGER(I4B), INTENT(IN) :: s(:)
  INTEGER(I4B), INTENT(IN) :: tshape

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "MasterSet()"
  INTEGER(I4B) :: myint1
  LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  myint1 = indxVal(indx + 1) - indxVal(indx)
  isok = myint1 .EQ. tsize
  CALL AssertError2(myint1, tsize, myName, &
                    "Size mismatch in val array assignment, "// &
                    "a=actualSize, b=expectedSize,")
#endif

#ifdef DEBUG_VER
  myint1 = indxShape(indx + 1) - indxShape(indx)
  isok = myint1 .EQ. tshape
  CALL AssertError2(myint1, tshape, myName, &
                    "Size mismatch in ss array assignment, "// &
                    " a=actualSize,b=expectedSize")
#endif

#ifdef DEBUG_VER
  myint1 = SIZE(val)
  CALL AssertError3(indxVal(indx), myint1, myName, &
                    "error in val, a=indxVal(indx), b=size(val)")

  CALL AssertError3(indxVal(indx + 1) - 1, myint1, myName, &
                    "error in val, a=indxVal(indx+1)-1, b=size(val)")
#endif

  val(indxVal(indx):indxVal(indx + 1) - 1) = set_val(1:tsize)

#ifdef DEBUG_VER
  myint1 = SIZE(ss)
  CALL AssertError3(indxShape(indx), myint1, myName, &
                    "error in ss, a=indxShape(indx), b=size(ss)")

  CALL AssertError3(indxShape(indx + 1) - 1, myint1, myName, &
                    "error in ss, a=indxShape(indx+1)-1, b=size(ss)")
#endif

  ss(indxShape(indx):indxShape(indx + 1) - 1) = s(1:tshape)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE MasterSet

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set1()"
#endif

LOGICAL(LGT) :: isok
INTEGER(I4B) :: iel, tsize, tshape, s(fevaropt%maxRank)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

iel = ElementIndex(obj, globalElement, islocal)

tsize = FEVariable_SIZE(fevar)
tshape = GetTotalRow(rank=obj%rank, varType=obj%varType)

#ifdef DEBUG_VER
isok = tshape .NE. 0
CALL AssertError1(isok, myName, &
        "tshape is zero from GetTotalRow(&
        &rank=obj%rank, varType=obj%varType)")
#endif

s(1:tshape) = FEVariable_Shape(fevar)

CALL MasterSet(val=obj%val, indxVal=obj%indxVal, set_val=fevar%val, &
               indx=iel, tsize=tsize, ss=obj%ss, &
               indxShape=obj%indxShape, s=s, tshape=tshape)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set1

!----------------------------------------------------------------------------
!                                                                       Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set2()"
#endif

INTEGER(I4B) :: iel, telem, nns, tsize, nrow, ncol
LOGICAL(LGT) :: bool1
REAL(DFP), ALLOCATABLE :: xij(:, :)
INTEGER(I4B), ALLOCATABLE :: nptrs(:)
CLASS(AbstractMesh_), POINTER :: mesh
TYPE(FEVariable_) :: fevar

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

bool1 = obj%fieldType .EQ. typefield%Constant
IF (bool1) THEN
  CALL func%Get(fevar=fevar)
  CALL obj%Set(fevar=fevar, globalElement=1, islocal=math%yes)
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

mesh => obj%mesh
telem = mesh%GetTotalElements()

nns = mesh%GetMaxNNE()
! GetNodeCoord writes 3 coordinates per node, also in 2D
ALLOCATE (nptrs(nns), xij(math%three_i, nns))

DO iel = 1, telem
  CALL mesh%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                             ans=nptrs, tsize=tsize)

  CALL mesh%GetNodeCoord( &
    nodeCoord=xij(1:math%three_i, 1:tsize), nrow=nrow, &
    ncol=ncol, globalNode=nptrs(1:tsize), islocal=math%no)

  ! func takes (x, y, z), or (x, y, z, t) for a space-time function
  CALL func%Get(fevar=fevar, xij=xij(1:math%three_i, 1:tsize), &
                times=times)

  CALL obj%Set(fevar=fevar, globalElement=iel, islocal=math%yes)
END DO

IF (ALLOCATED(xij)) DEALLOCATE (xij)
IF (ALLOCATED(nptrs)) DEALLOCATE (nptrs)
CALL FEVariable_Deallocate(fevar)

mesh => NULL()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set2

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set3()"
LOGICAL(LGT) :: isok
#endif

CLASS(UserFunction_), POINTER :: func

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = material%IsMaterialPresent(name)
CALL AssertError1(isok, myName, &
                  'material name = '//name//" not found.")
#endif

#ifdef DEBUG_VER
func => NULL()
#endif

func => material%GetMaterialPointer(name)

#ifdef DEBUG_VER
isok = ASSOCIATED(func)
CALL AssertError1(isok, myName, 'material pointer not found.')
#endif

CALL obj%Set(func=func, times=times)

func => NULL()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set3

!----------------------------------------------------------------------------
!                                                                       Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set4()"
#endif

INTEGER(I4B) :: iel, telem

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (obj%fieldType .EQ. typefield%Constant) THEN
  telem = 1
ELSE
  telem = obj%mesh%GetTotalElements()
END IF

DO iel = 1, telem
  CALL obj%Set(globalElement=iel, islocal=math%yes, fevar=fevar)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set4

!----------------------------------------------------------------------------
!                                                                       Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set5
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set5()"
#endif

INTEGER(I4B) :: iel, nns, tsize, nrow, ncol

LOGICAL(LGT) :: isok
REAL(DFP), ALLOCATABLE :: xij(:, :)
INTEGER(I4B), ALLOCATABLE :: nptrs(:)
TYPE(FEVariable_) :: fevar
CLASS(AbstractMesh_), POINTER :: mesh

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

isok = obj%fieldType .EQ. typefield%Constant
IF (isok) THEN
#ifdef DEBUG_VER
  CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                    'obj%fieldType is Constant... ')
#endif

  CALL func%Get(fevar=fevar)
  CALL obj%Set(fevar=fevar, globalElement=1, islocal=math%yes)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

  RETURN
END IF

mesh => obj%mesh

nns = mesh%GetMaxNNE()

! GetNodeCoord writes 3 coordinates per node, also in 2D
ALLOCATE (nptrs(nns), xij(math%three_i, nns))

iel = mesh%GetLocalElemNumber(globalElement=globalElement, islocal=islocal)

CALL mesh%GetConnectivity_(globalElement=iel, islocal=math%yes, ans=nptrs, &
                           tsize=tsize)

CALL mesh%GetNodeCoord(nodeCoord=xij(1:math%three_i, 1:tsize), nrow=nrow, &
                       ncol=ncol, globalNode=nptrs(1:tsize), islocal=math%no)

! func takes (x, y, z), or (x, y, z, t) for a space-time function
CALL func%Get(fevar=fevar, xij=xij(1:math%three_i, 1:tsize), times=times)

CALL obj%Set(fevar=fevar, globalElement=iel, islocal=math%yes)

CALL FEVariable_Deallocate(fevar)
DEALLOCATE (xij, nptrs)

mesh => NULL()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set5

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set6
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set6()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: tsize, ii
TYPE(UserFunctionPointer_), ALLOCATABLE :: func(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

tsize = SIZE(material)
ALLOCATE (func(tsize))

DO ii = 1, tsize

! Check if material(ii)%ptr is associated or not
#ifdef DEBUG_VER
  isok = ASSOCIATED(material(ii)%ptr)
  CALL AssertError1(isok, myName, &
                    'material('//ToString(ii)//')%ptr is not associated')
#endif

! Check if material(ii)%ptr has the name or not
#ifdef DEBUG_VER
  isok = material(ii)%ptr%IsMaterialPresent(name)
  CALL AssertError1(isok, myName, &
                    'material name = '//name//' not found in material('// &
                    ToString(ii)//')')
#endif

  func(ii)%ptr => material(ii)%ptr%GetMaterialPointer(name)

END DO

CALL obj%Set(medium=medium, func=func, times=times)

! Clean up func
DO ii = 1, tsize
  func(ii)%ptr => NULL()
END DO
DEALLOCATE (func)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set6

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set7
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set7()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: tsize, ii, telements, jj

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

tsize = SIZE(func)

! Check if func(ii)%ptr is associated or not
#ifdef DEBUG_VER
DO ii = 1, tsize
  isok = ASSOCIATED(func(ii)%ptr)
  CALL AssertError1(isok, myName, &
                    'func('//ToString(ii)//')%ptr is not associated')
END DO
#endif

telements = obj%mesh%GetTotalElements()

DO ii = 1, telements
  jj = obj%mesh%GetMaterial(globalElement=ii, islocal=math%yes, &
                            medium=medium)

  ! Check if material index is out of bound or not
#ifdef DEBUG_VER
  isok = (jj .LE. tsize) .AND. (jj .NE. 0)
  CALL AssertError1(isok, myName, &
                    'material index '//ToString(jj)// &
                    ' is out of bounds for func size '// &
                    ToString(tsize)//' for local element = '// &
                    ToString(ii))
#endif

  CALL obj%Set(func=func(jj)%ptr, globalElement=ii, islocal=math%yes, &
               times=times)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set7

!----------------------------------------------------------------------------
!                                                                  CopyValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_CopyValue
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_CopyValue()"
LOGICAL(LGT) :: isok
INTEGER(I4B) :: n1, nshape
#endif

INTEGER(I4B) :: ii, tsize

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%isInit .AND. obj2%isInit
CALL AssertError1(isok, myName, "obj or obj2 is not initiated.")

IF (isok) THEN
  isok = obj%tSize .EQ. obj2%tSize
  CALL AssertError1(isok, myName, &
                    "obj and obj2 have different numbers of elements.")
END IF

IF (isok) THEN
  n1 = obj2%tSize + 1
  isok = ALL(obj%indxVal(1:n1) .EQ. obj2%indxVal(1:n1))
  IF (isok) isok = ALL(obj%indxShape(1:n1) .EQ. obj2%indxShape(1:n1))
  IF (isok) THEN
    nshape = obj2%indxShape(n1) - 1
    isok = ALL(obj%ss(1:nshape) .EQ. obj2%ss(1:nshape))
  END IF
  CALL AssertError1(isok, myName, &
                    "obj and obj2 have different blocks.")
END IF
#endif

tsize = obj2%indxVal(obj2%tSize + 1) - 1

DO CONCURRENT(ii=1:tsize)
  obj%val(ii) = obj2%val(ii)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_CopyValue

!----------------------------------------------------------------------------
!                                                             SetElementValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetElementValue1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetElementValue1()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: iel, a, ii, jj, nrow, ncol

iel = ElementIndex(obj, globalElement, islocal)
CALL ElementBlockShape(obj, iel, nrow, ncol)

#ifdef DEBUG_VER
isok = SIZE(val, 1) .GE. nrow .AND. SIZE(val, 2) .GE. ncol
CALL AssertError1(isok, myName, "val is smaller than the block.")
#endif

a = obj%indxVal(iel) - 1
DO jj = 1, ncol
  DO ii = 1, nrow
    obj%val(a + ii) = val(ii, jj)
  END DO
  a = a + nrow
END DO
END PROCEDURE obj_SetElementValue1

!----------------------------------------------------------------------------
!                                                             SetElementValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetElementValue2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetElementValue2()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: k, n, iel

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

n = obj%tSize
IF (PRESENT(globalElement)) n = SIZE(globalElement)

#ifdef DEBUG_VER
isok = SIZE(val, 3) .GE. n
CALL AssertError1(isok, myName, &
                  "SIZE(val, 3) is smaller than the number of elements.")
#endif

k_loop: DO k = 1, n
  iel = k
  IF (PRESENT(globalElement)) THEN
    iel = ElementIndex(obj, globalElement(k), islocal)

#ifdef DEBUG_VER
    isok = iel .GE. 1 .AND. iel .LE. obj%tSize
    CALL AssertError1(isok, myName, &
                      "An element of globalElement is out of range.")
#endif

  END IF

  CALL obj_SetElementValue1(obj=obj, globalElement=iel, islocal=math%yes, &
                            val=val(:, :, k))
END DO k_loop

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetElementValue2

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set8
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Set8()"
#endif

INTEGER(I4B) :: iel, imat, nmat, nprop, nrow, ncol, maxcol, nargs
LOGICAL(LGT), ALLOCATABLE :: isDone(:)
INTEGER(I4B), ALLOCATABLE :: nptrs(:)
REAL(DFP), ALLOCATABLE :: vals(:, :), cval(:, :), args(:, :)
TYPE(UserFunctionPointer_), ALLOCATABLE :: func(:, :)
CLASS(AbstractMesh_), POINTER :: mesh

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL CheckPropNames(material=material, propNames=propNames, &
                    myName=myName)
#endif

mesh => obj%mesh
nmat = SIZE(material)
nprop = SIZE(propNames)
ALLOCATE (func(nprop, nmat))
CALL GetPropFunctions(material=material, propNames=propNames, &
                      func=func, nargs=nargs)

! the blocks of obj give the number of columns; only PointArgs reads
! quadField, so it may be not initiated if no block needs it (#1993)
maxcol = MAX(mesh%GetMaxNNE(), obj%GetMaxNNE())
ALLOCATE (vals(nprop, maxcol), cval(nprop, nmat), args(nargs, maxcol), &
          nptrs(mesh%GetMaxNNE()), isDone(nmat))
isDone = math%no

iel_loop: DO iel = 1, mesh%GetTotalElements()
  IF (.NOT. mesh%isElementActive(globalElement=iel, islocal=math%yes)) THEN
    CYCLE iel_loop
  END IF
  imat = mesh%GetMaterial(medium=medium, globalElement=iel, &
                          islocal=math%yes)
  IF (imat .LT. 1 .OR. imat .GT. nmat) CYCLE iel_loop

  CALL ElementBlockShape(obj, ElementIndex(obj, iel, math%yes), nrow, &
                         ncol)
  ! a scalar block [nc] holds the columns of one property
  IF (obj%rank .EQ. typefield%scalar) THEN
    ncol = nrow
    nrow = 1
  END IF
#ifdef DEBUG_VER
  IF (ncol .GT. 0) THEN
    CALL AssertError2(nrow, nprop, myName, &
                      "a=rows of the block, b=SIZE(propNames)")
  END IF
#endif
  IF (ncol .EQ. 0) CYCLE iel_loop

  IF (ncol .EQ. 1) THEN
    ! constant on the element: once per material, at the origin
    IF (.NOT. isDone(imat)) THEN
      args(:, 1) = math%zero
      CALL EvalProps(func=func(:, imat), args=args(:, 1:1), &
                     vals=cval(:, imat:imat))
      isDone(imat) = math%yes
    END IF
    vals(1:nprop, 1) = cval(1:nprop, imat)
  ELSE
    CALL PointArgs(obj=obj, mesh=mesh, iel=iel, ncol=ncol, nptrs=nptrs, &
                   args=args, quadField=quadField)
    CALL EvalProps(func=func(:, imat), args=args(:, 1:ncol), &
                   vals=vals(:, 1:ncol))
  END IF

  IF (obj%rank .EQ. typefield%scalar) THEN
    CALL obj%SetElementValue(globalElement=iel, islocal=math%yes, &
                             val=TRANSPOSE(vals(1:1, 1:ncol)))
  ELSE
    CALL obj%SetElementValue(globalElement=iel, islocal=math%yes, &
                             val=vals(1:nprop, 1:ncol))
  END IF
END DO iel_loop

CALL NullifyFunctions(func)
DEALLOCATE (func, vals, cval, args, nptrs, isDone)
mesh => NULL()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Set8

!----------------------------------------------------------------------------
!                                                           GetPropFunctions
!----------------------------------------------------------------------------

!> The function of every property of every material, and the number of
! arguments for the evaluation: at least 3 (x, y, z), more if a function
! takes more (t = 0)

SUBROUTINE GetPropFunctions(material, propNames, func, nargs)
  CLASS(AbstractMaterialPointer_), INTENT(INOUT) :: material(:)
  TYPE(String), INTENT(IN) :: propNames(:)
  TYPE(UserFunctionPointer_), INTENT(INOUT) :: func(:, :)
  INTEGER(I4B), INTENT(OUT) :: nargs

  INTEGER(I4B) :: imat, kk

  nargs = math%three_i
  mat_loop: DO imat = 1, SIZE(material)
    prop_loop: DO kk = 1, SIZE(propNames)
      func(kk, imat)%ptr => &
        material(imat)%ptr%GetMaterialPointer(propNames(kk)%chars())
      nargs = MAX(nargs, func(kk, imat)%ptr%GetNumArgs())
    END DO prop_loop
  END DO mat_loop
END SUBROUTINE GetPropFunctions

!----------------------------------------------------------------------------
!                                                                  PointArgs
!----------------------------------------------------------------------------

!> Arguments of the functions at the points of an element: the nodes
! (nodal field) or the quadrature points (quadrature field); rows 1-3
! (x, y, z), the other rows 0

SUBROUTINE PointArgs(obj, mesh, iel, ncol, nptrs, args, quadField)
  CLASS(AbstractMeshField_), INTENT(IN) :: obj
  CLASS(AbstractMesh_), INTENT(IN) :: mesh
  INTEGER(I4B), INTENT(IN) :: iel
  INTEGER(I4B), INTENT(IN) :: ncol
  INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
  REAL(DFP), INTENT(INOUT) :: args(:, :)
  CLASS(AbstractMeshField_), OPTIONAL, INTENT(IN) :: quadField

  INTEGER(I4B) :: tsize, nrow, mcol

  args(:, 1:ncol) = math%zero
  IF (obj%defineOn .EQ. typefield%quadrature) THEN
    CALL quadField%GetSpaceVectorField_(globalElement=iel, &
                                        ans=args(1:math%three_i, :), &
                                        nrow=nrow, ncol=mcol, &
                                        islocal=math%yes)
  ELSE
    ! GetNodeCoord writes 3 coordinates per node, also in 2D
    CALL mesh%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                               ans=nptrs, tsize=tsize)
    CALL mesh%GetNodeCoord(nodeCoord=args(1:math%three_i, 1:tsize), &
                           nrow=nrow, ncol=mcol, globalNode=nptrs(1:tsize), &
                           islocal=math%no)
  END IF
END SUBROUTINE PointArgs

!----------------------------------------------------------------------------
!                                                                  EvalProps
!----------------------------------------------------------------------------

!> vals(kk, ip): property kk at the point with the arguments args(:, ip)

SUBROUTINE EvalProps(func, args, vals)
  TYPE(UserFunctionPointer_), INTENT(INOUT) :: func(:)
  REAL(DFP), INTENT(IN) :: args(:, :)
  REAL(DFP), INTENT(INOUT) :: vals(:, :)

  INTEGER(I4B) :: kk, tsize

  prop_loop: DO kk = 1, SIZE(func)
    CALL func(kk)%ptr%GetScalarValue_(val=vals(kk, :), tsize=tsize, &
                                      args=args)
  END DO prop_loop
END SUBROUTINE EvalProps

!----------------------------------------------------------------------------
!                                                           NullifyFunctions
!----------------------------------------------------------------------------

!> Nullify the function pointers (the materials own the functions)

SUBROUTINE NullifyFunctions(func)
  TYPE(UserFunctionPointer_), INTENT(INOUT) :: func(:, :)

  INTEGER(I4B) :: imat, kk

  mat_loop: DO imat = 1, SIZE(func, 2)
    prop_loop: DO kk = 1, SIZE(func, 1)
      func(kk, imat)%ptr => NULL()
    END DO prop_loop
  END DO mat_loop
END SUBROUTINE NullifyFunctions

!----------------------------------------------------------------------------
!                                                             Include Errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"
#include "./include/GetTotalRow.F90"
#include "./include/ElementIndex.F90"
#include "./include/ElementBlockShape.F90"
#include "./include/CheckPropNames.F90"

END SUBMODULE SetMethods

! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

!> author: Shion Shimizu
! date: 2026-12-01
! summary: Implementation of constructor methods of MaterialPointProperty_
!
! `SetMaterials` reads the materials and `EvaluateProps` builds the field of
! the parameters. The private helpers evaluate a material at points. They
! also check the first point of each material.

SUBMODULE(MaterialPointProperty_Class) ConstructorMethods
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  AbstractInfinitesimalStrainModel_
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: ToString
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE ReallocateUtility, ONLY: Reallocate
USE SolidMaterial_Class, ONLY: SolidMaterial_

IMPLICIT NONE

! not only in a debug build: CheckFirstPoint raises its error always
CHARACTER(*), PARAMETER :: modName = "MaterialPointProperty_Class"

CONTAINS

!----------------------------------------------------------------------------
!                                                               SetMaterials
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetMaterials
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetMaterials()"
#endif

INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()
obj%medium = medium

ALLOCATE (obj%mat(SIZE(materials)))
mat_loop: DO ii = 1, SIZE(materials)
  CALL SetRecord(material=materials(ii)%ptr, rec=obj%mat(ii))
END DO mat_loop

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetMaterials

!----------------------------------------------------------------------------
!                                                              EvaluateProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_EvaluateProps
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_EvaluateProps()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: iel, nelem
INTEGER(I4B), ALLOCATABLE :: nbad(:)
TYPE(String), ALLOCATABLE :: reason(:)
REAL(DFP), ALLOCATABLE :: cprops(:, :)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nelem = mesh%GetTotalElements()

#ifdef DEBUG_VER
isok = ALLOCATED(obj%mat)
CALL AssertError1(isok, myName, "call SetMaterials first.")
CALL AssertError2(SIZE(nips), nelem, myName, &
                  "a=SIZE(nips), b=mesh%GetTotalElements()")
#endif

CALL ElementMaterial(obj=obj, mesh=mesh)
CALL Reallocate(obj%nips, nelem)
iel_loop: DO iel = 1, nelem
  IF (obj%elemMat(iel) .GT. 0) obj%nips(iel) = nips(iel)
END DO iel_loop

CALL InitiateField(obj=obj, mesh=mesh)

ALLOCATE (nbad(SIZE(obj%mat)), reason(SIZE(obj%mat)))
nbad = 0
CALL EvalAtOrigin(obj=obj, materials=materials, cprops=cprops, nbad=nbad, &
                  reason=reason)
CALL FillField(obj=obj, materials=materials, quadField=quadField, &
               cprops=cprops, nbad=nbad, reason=reason)

#ifdef DEBUG_VER
CALL RaiseIfBad(obj=obj, nbad=nbad, reason=reason)
#endif

DEALLOCATE (nbad, reason, cprops)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_EvaluateProps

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

IF (ALLOCATED(obj%mat)) DEALLOCATE (obj%mat)
IF (ALLOCATED(obj%elemMat)) DEALLOCATE (obj%elemMat)
IF (ALLOCATED(obj%nips)) DEALLOCATE (obj%nips)
obj%medium = 0
CALL obj%MeshField_%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                      Final
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Final
! no [START]/[END] messages: a body of at most 3 statements

CALL obj%DEALLOCATE()
END PROCEDURE obj_Final

!----------------------------------------------------------------------------
!                                                               EvalMaterial
!----------------------------------------------------------------------------

MODULE PROCEDURE EvalMaterial
INTEGER(I4B) :: nrow, ncol, nb
CHARACTER(:), ALLOCATABLE :: msg

CALL materials(imat)%ptr%GetModelProps(xij=xij, ans=props, nrow=nrow, &
                                       ncol=ncol, nbad=nb, msg=msg)
IF (nb .GT. 0) THEN
  IF (nbad .EQ. 0) reason = msg
  nbad = nbad + nb
END IF
END PROCEDURE EvalMaterial

!----------------------------------------------------------------------------
!                                                            CheckFirstPoint
!----------------------------------------------------------------------------

MODULE PROCEDURE CheckFirstPoint
CHARACTER(*), PARAMETER :: myName = "CheckFirstPoint()"
INTEGER(I4B) :: imat, ii, nv, nbad
REAL(DFP) :: xij(3, 1)
REAL(DFP), ALLOCATABLE :: props(:, :), vals(:)
CHARACTER(:), ALLOCATABLE :: reason, vname

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

mat_loop: DO imat = 1, SIZE(obj%mat)
  nv = SIZE(obj%mat(imat)%firstValue)
  CALL Reallocate(props, MAX(obj%mat(imat)%tProps, 1), 1)
  xij(1:3, 1) = obj%mat(imat)%firstPoint
  nbad = 0
  CALL EvalMaterial(materials=materials, imat=imat, xij=xij, &
                    props=props, nbad=nbad, reason=reason)
  vals = props(1:obj%mat(imat)%tProps, 1)

  val_loop: DO ii = 1, nv
    IF (IsSameValue(vals(ii), obj%mat(imat)%firstValue(ii))) CYCLE val_loop
    vname = obj%mat(imat)%propName(ii)%chars()
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[CONFIG ERROR] :: '//vname//' of '// &
                      obj%mat(imat)%matName%chars()//' is '// &
                      ToString(vals(ii))//' with the current '// &
                      'properties, but '// &
                      ToString(obj%mat(imat)%firstValue(ii))// &
                      ' in '//source//' (first quadrature point). A '// &
                      'property changed after Export, so the file is '// &
                      'out of date. Write it again, for example with a '// &
                      'new pre-processing run.')

#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END DO val_loop
END DO mat_loop

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE CheckFirstPoint

!----------------------------------------------------------------------------
!                                                            ElementMaterial
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementMaterial
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "ElementMaterial()"
#endif

INTEGER(I4B) :: iel, imat

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL Reallocate(obj%elemMat, mesh%GetTotalElements())
iel_loop: DO iel = 1, SIZE(obj%elemMat)
  IF (.NOT. mesh%isElementActive(globalElement=iel, islocal=math%yes)) THEN
    CYCLE iel_loop
  END IF
  imat = mesh%GetMaterial(medium=obj%medium, globalElement=iel, &
                          islocal=math%yes)
  IF (imat .GE. 1 .AND. imat .LE. SIZE(obj%mat)) obj%elemMat(iel) = imat
END DO iel_loop

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE ElementMaterial

!----------------------------------------------------------------------------
!                                                                  SetRecord
!----------------------------------------------------------------------------

!> The record of one solid material: its model, the names of the
! parameters, and whether a property is a function of space. A property
! that depends on time is a configuration error in a debug build.

SUBROUTINE SetRecord(material, rec)
  CLASS(SolidMaterial_), INTENT(INOUT) :: material
  TYPE(MaterialPointRecord_), INTENT(INOUT) :: rec

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "SetRecord()"
#endif
  CLASS(AbstractInfinitesimalStrainModel_), POINTER :: model
  INTEGER(I4B) :: ii

  rec%matName = material%GetName()
  rec%tProps = 0
  ALLOCATE (rec%propName(0))

  model => material%GetInfinitesimalStrainModelPointer()
  IF (.NOT. ASSOCIATED(model)) RETURN

  rec%modelName = model%GetName()
  rec%tProps = model%GetTotalProps()
  DEALLOCATE (rec%propName)
  ALLOCATE (rec%propName(rec%tProps))
  prop_loop: DO ii = 1, rec%tProps
    rec%propName(ii) = model%GetPropName(ii)
  END DO prop_loop
  model => NULL()

#ifdef DEBUG_VER
  IF (material%HasModelInputArgType(TypeFieldOpt%time) .OR. &
      material%HasModelInputArgType(TypeFieldOpt%spaceTime)) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[CONFIG ERROR] :: a property of the constitutive '// &
                      'model of '//rec%matName%chars()//' depends on '// &
                      'time; the properties should have argType '// &
                      'Constant or Space. Time dependent parameters are '// &
                      'not supported yet.')
  END IF
#endif

  rec%isInputVarying = material%HasModelInputArgType(TypeFieldOpt%space)
END SUBROUTINE SetRecord

!----------------------------------------------------------------------------
!                                                              InitiateField
!----------------------------------------------------------------------------

!> The field of the parameters with the blocks of every element:
! `[n_p, nc]`, `nc` is `nips` for a material with a function of space and 1
! otherwise. An element without a solid material has an empty block.

SUBROUTINE InitiateField(obj, mesh)
  CLASS(MaterialPointProperty_), INTENT(INOUT) :: obj
  CLASS(AbstractMesh_), TARGET, INTENT(IN) :: mesh

  INTEGER(I4B) :: iel, imat, nelem
  INTEGER(I4B), ALLOCATABLE :: propShape(:, :)

  nelem = SIZE(obj%elemMat)
  ALLOCATE (propShape(2, nelem))

  iel_loop: DO iel = 1, nelem
    imat = obj%elemMat(iel)
    propShape(:, iel) = [0, 1]
    IF (imat .EQ. 0) CYCLE iel_loop
    propShape(:, iel) = [obj%mat(imat)%tProps, BlockColumns(obj, iel)]
  END DO iel_loop

  ! the parent component: Initiate deallocates the field, not the records
  CALL obj%MeshField_%Initiate( &
    name="materialPointProperty", fieldType=TypeFieldOpt%normal, &
    engine=engineopt%native_serial, defineOn=TypeFieldOpt%quadrature, &
    varType=TypeFieldOpt%space, RANK=TypeFieldOpt%vector, &
    elemShape=propShape, mesh=mesh)

  DEALLOCATE (propShape)
END SUBROUTINE InitiateField

!----------------------------------------------------------------------------
!                                                               EvalAtOrigin
!----------------------------------------------------------------------------

!> Every material at the origin: the values of the materials without a
! function of space, and the first values of all materials (those that
! vary get theirs from their first element)

SUBROUTINE EvalAtOrigin(obj, materials, cprops, nbad, reason)
  CLASS(MaterialPointProperty_), INTENT(INOUT) :: obj
  TYPE(SolidMaterialPointer_), INTENT(IN) :: materials(:)
  REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: cprops(:, :)
  INTEGER(I4B), INTENT(INOUT) :: nbad(:)
  TYPE(String), INTENT(INOUT) :: reason(:)

  INTEGER(I4B) :: imat, nb, tp
  REAL(DFP) :: xij(3, 1)
  CHARACTER(:), ALLOCATABLE :: msg

  xij = math%zero
  CALL Reallocate(cprops, MAX(MaxProps(obj), 1), SIZE(obj%mat))

  mat_loop: DO imat = 1, SIZE(obj%mat)
    nb = 0
    tp = obj%mat(imat)%tProps
    CALL EvalMaterial(materials=materials, imat=imat, xij=xij, &
                      props=cprops(:, imat:imat), nbad=nb, reason=msg)
    IF (.NOT. obj%mat(imat)%isInputVarying .AND. nb .GT. 0) THEN
      nbad(imat) = nb
      reason(imat) = msg
    END IF

    obj%mat(imat)%firstPoint = xij(1:3, 1)
    obj%mat(imat)%firstValue = cprops(1:tp, imat)
    obj%mat(imat)%isPropsVarying = math%no
  END DO mat_loop
END SUBROUTINE EvalAtOrigin

!----------------------------------------------------------------------------
!                                                                  FillField
!----------------------------------------------------------------------------

!> The values of every element: the values at the origin (one column) for
! a material without a function of space, the values at the points of
! the element otherwise

! allow(too-many-arguments)
SUBROUTINE FillField(obj, materials, quadField, cprops, nbad, reason)
  CLASS(MaterialPointProperty_), INTENT(INOUT) :: obj
  TYPE(SolidMaterialPointer_), INTENT(IN) :: materials(:)
  TYPE(MeshField_), INTENT(INOUT) :: quadField
  REAL(DFP), INTENT(IN) :: cprops(:, :)
  INTEGER(I4B), INTENT(INOUT) :: nbad(:)
  TYPE(String), INTENT(INOUT) :: reason(:)

  INTEGER(I4B) :: iel, imat, np, tp, maxn
  LOGICAL(LGT), ALLOCATABLE :: isFirst(:)
  REAL(DFP), ALLOCATABLE :: blk(:, :), xij(:, :)

  maxn = MAX(MAXVAL(obj%nips), 1)
  ALLOCATE (blk(MAX(MaxProps(obj), 1), maxn))
  ALLOCATE (isFirst(SIZE(obj%mat)))
  isFirst = math%yes
  IF (ANY(obj%mat(:)%isInputVarying)) THEN
    ALLOCATE (xij(3, MAX(quadField%GetMaxNNE(), maxn)))
  END IF

  iel_loop: DO iel = 1, SIZE(obj%elemMat)
    imat = obj%elemMat(iel)
    IF (imat .EQ. 0) CYCLE iel_loop
    np = obj%nips(iel)
    tp = obj%mat(imat)%tProps

    IF (obj%mat(imat)%isInputVarying) THEN
      CALL EvalElement(obj=obj, materials=materials, quadField=quadField, &
                       iel=iel, xij=xij, blk=blk, nbad=nbad(imat), &
                       reason=reason(imat))
      CALL MarkVarying(rec=obj%mat(imat), xij=xij(:, 1:np), &
                       blk=blk(1:tp, 1:np), isFirst=isFirst(imat))
    ELSE
      blk(1:tp, 1) = cprops(1:tp, imat)
    END IF

    np = BlockColumns(obj, iel)
    CALL obj%SetElementValue(globalElement=iel, islocal=math%yes, &
                             val=blk(1:tp, 1:np))
  END DO iel_loop

  DEALLOCATE (blk, isFirst)
  IF (ALLOCATED(xij)) DEALLOCATE (xij)
END SUBROUTINE FillField

!----------------------------------------------------------------------------
!                                                                EvalElement
!----------------------------------------------------------------------------

!> The values of the material of element iel at its quadrature points

! allow(too-many-arguments)
SUBROUTINE EvalElement(obj, materials, quadField, iel, xij, blk, nbad, &
                       reason)
  CLASS(MaterialPointProperty_), INTENT(INOUT) :: obj
  TYPE(SolidMaterialPointer_), INTENT(IN) :: materials(:)
  TYPE(MeshField_), INTENT(INOUT) :: quadField
  INTEGER(I4B), INTENT(IN) :: iel
  REAL(DFP), INTENT(INOUT) :: xij(:, :)
  REAL(DFP), INTENT(INOUT) :: blk(:, :)
  INTEGER(I4B), INTENT(INOUT) :: nbad
  TYPE(String), INTENT(INOUT) :: reason

  INTEGER(I4B) :: nrow, ncol, np, nb
  CHARACTER(:), ALLOCATABLE :: msg

  np = obj%nips(iel)
  CALL quadField%GetSpaceVectorField_(globalElement=iel, ans=xij, &
                                      nrow=nrow, ncol=ncol, &
                                      islocal=math%yes)
  nb = 0
  CALL EvalMaterial(materials=materials, imat=obj%elemMat(iel), &
                    xij=xij(1:3, 1:np), props=blk(:, 1:np), nbad=nb, &
                    reason=msg)
  IF (nb .EQ. 0) RETURN
  IF (nbad .EQ. 0) reason = msg
  nbad = nbad + nb
END SUBROUTINE EvalElement

!----------------------------------------------------------------------------
!                                                                MarkVarying
!----------------------------------------------------------------------------

!> The first element of a material gives its first point and values; the
! other elements tell whether its values vary

SUBROUTINE MarkVarying(rec, xij, blk, isFirst)
  TYPE(MaterialPointRecord_), INTENT(INOUT) :: rec
  REAL(DFP), INTENT(IN) :: xij(:, :)
  REAL(DFP), INTENT(IN) :: blk(:, :)
  LOGICAL(LGT), INTENT(INOUT) :: isFirst

  INTEGER(I4B) :: ii, tp

  tp = SIZE(blk, 1)
  IF (isFirst) THEN
    rec%firstPoint = xij(1:3, 1)
    rec%firstValue = blk(:, 1)
    isFirst = math%no
  END IF

  prop_loop: DO ii = 1, tp
    IF (MAXVAL(ABS(blk(ii, :) - rec%firstValue(ii))) .GT. math%zero) THEN
      rec%isPropsVarying = math%yes
    END IF
  END DO prop_loop
END SUBROUTINE MarkVarying

!----------------------------------------------------------------------------
!                                                                 RaiseIfBad
!----------------------------------------------------------------------------

!> Configuration error for a material whose model refuses its values at
! some points, in a debug build

#ifdef DEBUG_VER
SUBROUTINE RaiseIfBad(obj, nbad, reason)
  CLASS(MaterialPointProperty_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: nbad(:)
  TYPE(String), INTENT(IN) :: reason(:)

  CHARACTER(*), PARAMETER :: myName = "RaiseIfBad()"
  INTEGER(I4B) :: imat

  mat_loop: DO imat = 1, SIZE(nbad)
    IF (nbad(imat) .EQ. 0) CYCLE mat_loop
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[CONFIG ERROR] :: parameters of the constitutive '// &
                      'model of '//obj%mat(imat)%matName%chars()//': '// &
                      reason(imat)%chars()//' (number of quadrature '// &
                      'points: '//ToString(nbad(imat))//').')
  END DO mat_loop
END SUBROUTINE RaiseIfBad
#endif

!----------------------------------------------------------------------------
!                                                               BlockColumns
!----------------------------------------------------------------------------

!> Number of columns of the block of element iel: its points for a
! material with a function of space, one otherwise

PURE FUNCTION BlockColumns(obj, iel) RESULT(ans)
  CLASS(MaterialPointProperty_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: iel
  INTEGER(I4B) :: ans

  ! no [START]/[END] messages: it is pure

  ans = 1
  IF (obj%mat(obj%elemMat(iel))%isInputVarying) ans = obj%nips(iel)
END FUNCTION BlockColumns

!----------------------------------------------------------------------------
!                                                                   MaxProps
!----------------------------------------------------------------------------

!> The largest number of parameters of the materials

PURE FUNCTION MaxProps(obj) RESULT(ans)
  CLASS(MaterialPointProperty_), INTENT(IN) :: obj
  INTEGER(I4B) :: ans

  INTEGER(I4B) :: imat

  ans = 0
  mat_loop: DO imat = 1, SIZE(obj%mat)
    ans = MAX(ans, obj%mat(imat)%tProps)
  END DO mat_loop
END FUNCTION MaxProps

!----------------------------------------------------------------------------
!                                                                IsSameValue
!----------------------------------------------------------------------------

!> True if a and b differ by at most 1.0E-12 relative to the larger one

PURE FUNCTION IsSameValue(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a, b
  LOGICAL(LGT) :: ans

  REAL(DFP), PARAMETER :: rtol = 1.0E-12_DFP

  ! no [START]/[END] messages: it is pure

  ans = ABS(a - b) .LE. rtol * MAX(ABS(a), ABS(b))
END FUNCTION IsSameValue

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE ConstructorMethods

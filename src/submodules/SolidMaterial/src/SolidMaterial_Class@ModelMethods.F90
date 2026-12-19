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
!

!> author: Shion Shimizu
! date: 2026-12-04
! summary: Methods that relate the material and its model
!
! The model of a solid material names a property of the material for each
! of its inputs. `CheckModelInputs` checks this relation and keeps the
! function of each input. `GetModelProps` evaluates them at points and
! gives the parameters of the model.

SUBMODULE(SolidMaterial_Class) ModelMethods
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: ToString
USE FEVariable_Method, ONLY: FEVariableDeallocate => DEALLOCATE
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

! the configuration errors name the method in Release builds too
CHARACTER(*), PARAMETER :: errName = &
                           "SolidMaterial_Class::obj_CheckModelInputs()"

CONTAINS

!----------------------------------------------------------------------------
!                                                           CheckModelInputs
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_CheckModelInputs
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_CheckModelInputs()"
#endif

CLASS(AbstractInfinitesimalStrainModel_), POINTER :: model
INTEGER(I4B) :: ii, tInputs

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL FreeModelInputs(obj)
model => obj%GetInfinitesimalStrainModelPointer()

IF (ASSOCIATED(model)) THEN
  tInputs = model%GetTotalInputs()
  ALLOCATE (obj%modelInput(tInputs), obj%isModelInputGiven(tInputs))

  input_loop: DO ii = 1, tInputs
    CALL CheckOneInput(obj=obj, model=model, indx=ii)
  END DO input_loop

  CALL WarnUnusedInputs(obj=obj, model=model)
END IF

model => NULL()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_CheckModelInputs

!----------------------------------------------------------------------------
!                                                         GetTotalModelProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalModelProps
CLASS(AbstractInfinitesimalStrainModel_), POINTER :: model

ans = 0
model => obj%GetInfinitesimalStrainModelPointer()
IF (ASSOCIATED(model)) ans = model%GetTotalProps()
model => NULL()
END PROCEDURE obj_GetTotalModelProps

!----------------------------------------------------------------------------
!                                                       HasModelInputArgType
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_HasModelInputArgType
INTEGER(I4B) :: ii

ans = .FALSE.
IF (.NOT. ALLOCATED(obj%modelInput)) RETURN

input_loop: DO ii = 1, SIZE(obj%modelInput)
  IF (.NOT. ASSOCIATED(obj%modelInput(ii)%ptr)) CYCLE input_loop
  IF (obj%modelInput(ii)%ptr%GetArgType() .NE. argType) CYCLE input_loop
  ans = .TRUE.
  RETURN
END DO input_loop
END PROCEDURE obj_HasModelInputArgType

!----------------------------------------------------------------------------
!                                                              GetModelProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetModelProps
CLASS(AbstractInfinitesimalStrainModel_), POINTER :: model
REAL(DFP), ALLOCATABLE :: vals(:, :)

nrow = 0
ncol = SIZE(xij, 2)
nbad = 0
msg = ""

model => obj%GetInfinitesimalStrainModelPointer()
IF (.NOT. ASSOCIATED(model)) RETURN
IF (.NOT. ALLOCATED(obj%modelInput)) THEN
  model => NULL()
  RETURN
END IF

nrow = model%GetTotalProps()
ALLOCATE (vals(model%GetTotalInputValues(), ncol))

CALL EvalInputs(obj=obj, model=model, xij=xij, vals=vals)
CALL PropsAtPoints(obj=obj, model=model, vals=vals, &
                   props=ans(1:nrow, 1:ncol), nbad=nbad, msg=msg)

DEALLOCATE (vals)
model => NULL()
END PROCEDURE obj_GetModelProps

!----------------------------------------------------------------------------
!                                                            FreeModelInputs
!----------------------------------------------------------------------------

!> Forget the functions of the inputs (they belong to the material)

SUBROUTINE FreeModelInputs(obj)
  CLASS(SolidMaterial_), INTENT(INOUT) :: obj

  INTEGER(I4B) :: ii

  IF (ALLOCATED(obj%modelInput)) THEN
    input_loop: DO ii = 1, SIZE(obj%modelInput)
      obj%modelInput(ii)%ptr => NULL()
    END DO input_loop
    DEALLOCATE (obj%modelInput)
  END IF

  IF (ALLOCATED(obj%isModelInputGiven)) DEALLOCATE (obj%isModelInputGiven)
END SUBROUTINE FreeModelInputs

!----------------------------------------------------------------------------
!                                                              CheckOneInput
!----------------------------------------------------------------------------

!> Check input `indx` of the model: a required input has a property name,
! the material has the property, and the property has the size of the
! input. A given input that passes the checks keeps its function.

SUBROUTINE CheckOneInput(obj, model, indx)
  CLASS(SolidMaterial_), INTENT(INOUT) :: obj
  CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: model
  INTEGER(I4B), INTENT(IN) :: indx

  CHARACTER(:), ALLOCATABLE :: pname, key

  obj%modelInput(indx)%ptr => NULL()
  obj%isModelInputGiven(indx) = .FALSE.

  pname = model%GetInputPropName(indx)
  key = model%GetInputName(indx)//"Name"

  IF (LEN(pname) .EQ. 0) THEN
    IF (model%IsInputRequired(indx)) THEN
      CALL e%RaiseError(errName//' - [CONFIG ERROR] :: the model of '// &
                        'material "'//obj%GetName()//'" needs '//key// &
                        ' (the name of a property of the material).')
    END IF
    RETURN
  END IF

  IF (.NOT. obj%IsMaterialPresent(pname)) THEN
    CALL e%RaiseError(errName//' - [CONFIG ERROR] :: '//key//' = "'// &
                      pname//'", but material "'//obj%GetName()// &
                      '" has no property with this name (propNames).')
    RETURN
  END IF

  obj%modelInput(indx)%ptr => obj%GetMaterialPointer(pname)
  obj%isModelInputGiven(indx) = .TRUE.
  CALL CheckInputSize(obj=obj, model=model, indx=indx, pname=pname, &
                      key=key)
END SUBROUTINE CheckOneInput

!----------------------------------------------------------------------------
!                                                             CheckInputSize
!----------------------------------------------------------------------------

!> Configuration error if the property `pname` does not give as many values
! as input `indx` of the model needs

SUBROUTINE CheckInputSize(obj, model, indx, pname, key)
  CLASS(SolidMaterial_), INTENT(IN) :: obj
  CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: model
  INTEGER(I4B), INTENT(IN) :: indx
  CHARACTER(*), INTENT(IN) :: pname
  CHARACTER(*), INTENT(IN) :: key

  INTEGER(I4B) :: nfunc, ninput

  nfunc = FunctionSize(obj%modelInput(indx)%ptr)
  ninput = model%GetInputSize(indx)
  IF (nfunc .EQ. ninput) RETURN

  CALL e%RaiseError(errName//' - [CONFIG ERROR] :: '//key//' = "'// &
                    pname//'" needs '//ToString(ninput)//' values, '// &
                    'but the property '//pname//' of material "'// &
                    obj%GetName()//'" gives '//ToString(nfunc)// &
                    '. One value needs returnType = "Scalar"; more '// &
                    'values need "Vector" with numReturns, or "Matrix" '// &
                    'with returnShape.')
END SUBROUTINE CheckInputSize

!----------------------------------------------------------------------------
!                                                               FunctionSize
!----------------------------------------------------------------------------

!> Number of values of a function: 1 for a Scalar, `numReturns` for a
! Vector, the product of `returnShape` for a Matrix

FUNCTION FunctionSize(func) RESULT(ans)
  CLASS(UserFunction_), INTENT(IN) :: func
  INTEGER(I4B) :: ans

  SELECT CASE (func%GetReturnType())
  CASE (TypeFieldOpt%scalar)
    ans = math%one_i
  CASE (TypeFieldOpt%vector)
    ans = func%GetNumReturns()
  CASE (TypeFieldOpt%matrix)
    ans = PRODUCT(func%GetReturnShape())
  CASE DEFAULT
    ans = math%zero_i
  END SELECT
END FUNCTION FunctionSize

!----------------------------------------------------------------------------
!                                                           WarnUnusedInputs
!----------------------------------------------------------------------------

!> Warning for the given inputs that the model does not use, for example
! a third elastic constant

SUBROUTINE WarnUnusedInputs(obj, model)
  CLASS(SolidMaterial_), INTENT(IN) :: obj
  CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: model

  INTEGER(I4B) :: ii
  CHARACTER(:), ALLOCATABLE :: extra

  extra = ""
  input_loop: DO ii = 1, SIZE(obj%isModelInputGiven)
    IF (.NOT. obj%isModelInputGiven(ii)) CYCLE input_loop
    IF (model%IsInputUsed(ii, obj%isModelInputGiven)) CYCLE input_loop
    extra = extra//" "//model%GetInputName(ii)
  END DO input_loop

  IF (LEN(extra) .EQ. 0) RETURN

  CALL e%RaiseWarning(errName//' - the model of material "'// &
                      obj%GetName()//'" does not use these inputs:'// &
                      extra)
END SUBROUTINE WarnUnusedInputs

!----------------------------------------------------------------------------
!                                                                 EvalInputs
!----------------------------------------------------------------------------

!> Values of the inputs at the points `xij(:, ip)`. `vals(:, ip)` holds the
! values of the inputs one after another: `GetInputSize(i)` values for
! input i. The inputs without a property get zeros.

SUBROUTINE EvalInputs(obj, model, xij, vals)
  CLASS(SolidMaterial_), INTENT(IN) :: obj
  CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: model
  REAL(DFP), INTENT(IN) :: xij(:, :)
  REAL(DFP), INTENT(INOUT) :: vals(:, :)

  INTEGER(I4B) :: ii, npts, nval, off, nrow
  TYPE(FEVariable_) :: fv
  REAL(DFP), ALLOCATABLE :: xyzt(:, :)

  npts = SIZE(xij, 2)
  vals(:, 1:npts) = math%zero
  off = 0

  ! a function of space takes (x, y, z, t), as in the BC classes;
  ! t is a dummy 0
  nrow = MIN(SIZE(xij, 1), 3)
  ALLOCATE (xyzt(4, npts))
  xyzt = math%zero
  xyzt(1:nrow, 1:npts) = xij(1:nrow, 1:npts)

  input_loop: DO ii = 1, SIZE(obj%modelInput)
    nval = model%GetInputSize(ii)
    IF (obj%isModelInputGiven(ii)) THEN
      IF (obj%modelInput(ii)%ptr%GetArgType() .EQ. TypeFieldOpt%space) THEN
        CALL obj%modelInput(ii)%ptr%Get(fevar=fv, xij=xyzt)
      ELSE
        CALL obj%modelInput(ii)%ptr%Get(fevar=fv, xij=xij)
      END IF
      CALL CopyFunctionValues(fv=fv, &
                              vals=vals(off + 1:off + nval, 1:npts))
    END IF
    off = off + nval
  END DO input_loop

  CALL FEVariableDeallocate(fv)
  DEALLOCATE (xyzt)
END SUBROUTINE EvalInputs

!----------------------------------------------------------------------------
!                                                         CopyFunctionValues
!----------------------------------------------------------------------------

!> `vals(1:n, ip)` = the n values of the function values `fv` at point ip.
! A constant gives the same values at every point. A function of space
! gives contiguous values at a point: Vector `val(n, npts)`, Matrix
! `val(nrow, ncol, npts)`, column-major.

PURE SUBROUTINE CopyFunctionValues(fv, vals)
  TYPE(FEVariable_), INTENT(IN) :: fv
  REAL(DFP), INTENT(INOUT) :: vals(:, :)

  INTEGER(I4B) :: ip, nval

  nval = SIZE(vals, 1)
  point_loop: DO ip = 1, SIZE(vals, 2)
    IF (fv%varType .EQ. TypeFieldOpt%constant) THEN
      vals(1:nval, ip) = fv%val(1:nval)
    ELSE
      vals(1:nval, ip) = fv%val((ip - 1) * nval + 1:ip * nval)
    END IF
  END DO point_loop
END SUBROUTINE CopyFunctionValues

!----------------------------------------------------------------------------
!                                                              PropsAtPoints
!----------------------------------------------------------------------------

!> `props(:, ip)` from the input values `vals(:, ip)` (PropsFromInput),
! checked by ValidateProps. `nbad` counts the points where the model
! refuses the inputs or the parameters, `msg` is the reason at the first.

! allow(too-many-arguments)
SUBROUTINE PropsAtPoints(obj, model, vals, props, nbad, msg)
  CLASS(SolidMaterial_), INTENT(IN) :: obj
  CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: model
  REAL(DFP), INTENT(IN) :: vals(:, :)
  REAL(DFP), INTENT(INOUT) :: props(:, :)
  INTEGER(I4B), INTENT(INOUT) :: nbad
  CHARACTER(:), ALLOCATABLE, INTENT(INOUT) :: msg

  INTEGER(I4B) :: ip
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: reason

  point_loop: DO ip = 1, SIZE(props, 2)
    CALL model%PropsFromInput(vals=vals(:, ip), &
                              isGiven=obj%isModelInputGiven, &
                              props=props(:, ip), isok=isok, msg=reason)
    IF (isok) THEN
      CALL model%ValidateProps(props=props(:, ip), isok=isok, msg=reason)
    END IF
    IF (isok) CYCLE point_loop
    IF (nbad .EQ. 0) msg = reason
    nbad = nbad + 1
  END DO point_loop
END SUBROUTINE PropsAtPoints

END SUBMODULE ModelMethods

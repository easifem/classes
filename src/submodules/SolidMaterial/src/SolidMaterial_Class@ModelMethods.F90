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
! of its inputs. The methods here check this relation.

SUBMODULE(SolidMaterial_Class) ModelMethods
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: ToString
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
LOGICAL(LGT), ALLOCATABLE :: isGiven(:)
INTEGER(I4B) :: ii, tInputs

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

model => obj%GetInfinitesimalStrainModelPointer()

IF (ASSOCIATED(model)) THEN
  tInputs = model%GetTotalInputs()
  ALLOCATE (isGiven(tInputs))

  input_loop: DO ii = 1, tInputs
    CALL CheckOneInput(obj=obj, model=model, indx=ii, &
                       isGiven=isGiven(ii))
  END DO input_loop

  CALL WarnUnusedInputs(obj=obj, model=model, isGiven=isGiven)
  DEALLOCATE (isGiven)
END IF

model => NULL()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_CheckModelInputs

!----------------------------------------------------------------------------
!                                                              CheckOneInput
!----------------------------------------------------------------------------

!> Check input `indx` of the model: a required input has a property name,
! the material has the property, and the property has the size of the
! input. `isGiven` is true if the model names a property for the input.

SUBROUTINE CheckOneInput(obj, model, indx, isGiven)
  CLASS(SolidMaterial_), INTENT(INOUT) :: obj
  CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: model
  INTEGER(I4B), INTENT(IN) :: indx
  LOGICAL(LGT), INTENT(OUT) :: isGiven

  CHARACTER(:), ALLOCATABLE :: pname, key

  pname = model%GetInputPropName(indx)
  key = model%GetInputName(indx)//"Name"
  isGiven = LEN(pname) .GT. 0

  IF (.NOT. isGiven) THEN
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

  CALL CheckInputSize(obj=obj, model=model, indx=indx, pname=pname, &
                      key=key)
END SUBROUTINE CheckOneInput

!----------------------------------------------------------------------------
!                                                             CheckInputSize
!----------------------------------------------------------------------------

!> Configuration error if the property `pname` does not give as many values
! as input `indx` of the model needs

SUBROUTINE CheckInputSize(obj, model, indx, pname, key)
  CLASS(SolidMaterial_), INTENT(INOUT) :: obj
  CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: model
  INTEGER(I4B), INTENT(IN) :: indx
  CHARACTER(*), INTENT(IN) :: pname
  CHARACTER(*), INTENT(IN) :: key

  TYPE(UserFunction_), POINTER :: func
  INTEGER(I4B) :: nfunc, ninput

  func => obj%GetMaterialPointer(pname)
  nfunc = FunctionSize(func)
  func => NULL()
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

SUBROUTINE WarnUnusedInputs(obj, model, isGiven)
  CLASS(SolidMaterial_), INTENT(IN) :: obj
  CLASS(AbstractInfinitesimalStrainModel_), INTENT(IN) :: model
  LOGICAL(LGT), INTENT(IN) :: isGiven(:)

  INTEGER(I4B) :: ii
  CHARACTER(:), ALLOCATABLE :: extra

  extra = ""
  input_loop: DO ii = 1, SIZE(isGiven)
    IF (.NOT. isGiven(ii)) CYCLE input_loop
    IF (model%IsInputUsed(ii, isGiven)) CYCLE input_loop
    extra = extra//" "//model%GetInputName(ii)
  END DO input_loop

  IF (LEN(extra) .EQ. 0) RETURN

  CALL e%RaiseWarning(errName//' - the model of material "'// &
                      obj%GetName()//'" does not use these inputs:'// &
                      extra)
END SUBROUTINE WarnUnusedInputs

END SUBMODULE ModelMethods

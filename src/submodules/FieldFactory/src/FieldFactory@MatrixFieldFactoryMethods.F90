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

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-26
! summary: Factory functions and Initiate routines of matrix fields

SUBMODULE(FieldFactory) MatrixFieldFactoryMethods
USE BaseType, ONLY: math => TypeMathOpt
USE BlockMatrixFieldLis_Class, ONLY: BlockMatrixFieldLis_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE MatrixFieldLis_Class, ONLY: MatrixFieldLis_
USE StringUtility, ONLY: UpperCase

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "FieldFactory@MatrixFieldFactoryMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                  AbstractMatrixFieldFactory
!----------------------------------------------------------------------------

MODULE PROCEDURE AbstractMatrixFieldFactory
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "AbstractMatrixFieldFactory()"
#endif

CHARACTER(:), ALLOCATABLE :: name0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans => NULL()
name0 = UpperCase(TRIM(name))

SELECT CASE (name0)
CASE ("MATRIX")
  ans => MatrixFieldFactory(engine)

CASE ("BLOCKMATRIX")
  ans => BlockMatrixFieldFactory(engine)

#ifdef DEBUG_VER
CASE DEFAULT
  CALL AssertError1(math%no, myName, &
                    "No case found for name named "//name0)
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE AbstractMatrixFieldFactory

!----------------------------------------------------------------------------
!                                                          MatrixFieldFactory
!----------------------------------------------------------------------------

MODULE PROCEDURE MatrixFieldFactory
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "MatrixFieldFactory()"
#endif

CHARACTER(:), ALLOCATABLE :: engine0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans => NULL()
engine0 = UpperCase(TRIM(engine))

SELECT CASE (engine0)
CASE ("NATIVE_SERIAL")
  ALLOCATE (MatrixField_ :: ans)

CASE ("LIS_OMP")
  ALLOCATE (MatrixFieldLis_ :: ans)

#ifdef DEBUG_VER
CASE DEFAULT
  CALL AssertError1(math%no, myName, &
                    "No case found for engine named "//engine0)
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE MatrixFieldFactory

!----------------------------------------------------------------------------
!                                                     BlockMatrixFieldFactory
!----------------------------------------------------------------------------

MODULE PROCEDURE BlockMatrixFieldFactory
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "BlockMatrixFieldFactory()"
#endif

CHARACTER(:), ALLOCATABLE :: engine0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans => NULL()
engine0 = UpperCase(TRIM(engine))

SELECT CASE (engine0)
CASE ("NATIVE_SERIAL")
  ALLOCATE (BlockMatrixField_ :: ans)

CASE ("LIS_OMP")
  ALLOCATE (BlockMatrixFieldLis_ :: ans)

#ifdef DEBUG_VER
CASE DEFAULT
  CALL AssertError1(math%no, myName, &
                    "No case found for engine named "//engine0)
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE BlockMatrixFieldFactory

!----------------------------------------------------------------------------
!                                                       MatrixField_Initiate1
!----------------------------------------------------------------------------

MODULE PROCEDURE MatrixField_Initiate1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "MatrixField_Initiate1()"
#endif

INTEGER(I4B) :: ii, tsize
TYPE(STVectorFieldPointer_) :: field(1)

#ifdef DEBUG_VER
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

tsize = SIZE(names)

#ifdef DEBUG_VER
CALL AssertError3(tsize, SIZE(obj), myName, &
                  "obj has fewer elements than names")

isok = UpperCase(TRIM(matrixProps)) .EQ. "UNSYM"
CALL AssertError1(isok, myName, "matrixProps should be UNSYM")
#endif

DO ii = 1, tsize
#ifdef DEBUG_VER
  isok = .NOT. ASSOCIATED(obj(ii)%ptr)
  CALL AssertError1(isok, myName, "obj(ii)%ptr is already associated")
#endif

  obj(ii)%ptr => MatrixFieldFactory(engine)

  ! The DOF of the node field gives the structure of the matrix
  field(1)%ptr => NULL()
  CALL STVectorField_Initiate1( &
    obj=field, names=names(ii:ii), spaceCompo=spaceCompo, &
    timeCompo=timeCompo, fieldType=fieldType, engine=engine, &
    fedof=fedof, geofedof=geofedof)

  CALL obj(ii)%ptr%Initiate(obj2=field(1)%ptr)

  CALL field(1)%ptr%DEALLOCATE()
  DEALLOCATE (field(1)%ptr)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE MatrixField_Initiate1

!----------------------------------------------------------------------------
!                                                       MatrixField_Initiate2
!----------------------------------------------------------------------------

MODULE PROCEDURE MatrixField_Initiate2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "MatrixField_Initiate2()"
#endif

INTEGER(I4B) :: ii, tsize

#ifdef DEBUG_VER
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

tsize = SIZE(obj)

#ifdef DEBUG_VER
CALL AssertError2(tsize, SIZE(names), myName, &
                  "size of obj and names")
CALL AssertError2(tsize, SIZE(matrixProps), myName, &
                  "size of obj and matrixProps")
CALL AssertError2(tsize, SIZE(spaceCompo), myName, &
                  "size of obj and spaceCompo")
CALL AssertError2(tsize, SIZE(timeCompo), myName, &
                  "size of obj and timeCompo")
CALL AssertError2(tsize, SIZE(fieldType), myName, &
                  "size of obj and fieldType")
CALL AssertError2(tsize, SIZE(engine), myName, &
                  "size of obj and engine")
CALL AssertError2(tsize, SIZE(fedof), myName, &
                  "size of obj and fedof")
CALL AssertError2(tsize, SIZE(geofedof), myName, &
                  "size of obj and geofedof")
#endif

DO ii = 1, tsize
#ifdef DEBUG_VER
  isok = ASSOCIATED(fedof(ii)%ptr)
  CALL AssertError1(isok, myName, "fedof(ii)%ptr is not associated")

  isok = ASSOCIATED(geofedof(ii)%ptr)
  CALL AssertError1(isok, myName, "geofedof(ii)%ptr is not associated")
#endif

  CALL MatrixField_Initiate1( &
    obj=obj(ii:ii), names=names(ii:ii), &
    matrixProps=matrixProps(ii)%Chars(), spaceCompo=spaceCompo(ii), &
    timeCompo=timeCompo(ii), fieldType=fieldType(ii), &
    engine=engine(ii)%Chars(), fedof=fedof(ii)%ptr, &
    geofedof=geofedof(ii)%ptr)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE MatrixField_Initiate2

!----------------------------------------------------------------------------
!                                                              Include errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE MatrixFieldFactoryMethods

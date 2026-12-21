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
! summary: Factory functions and Initiate routines of node fields

SUBMODULE(FieldFactory) NodeFieldFactoryMethods
USE BaseType, ONLY: math => TypeMathOpt
USE BlockNodeFieldLis_Class, ONLY: BlockNodeFieldLis_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE ScalarFieldLis_Class, ONLY: ScalarFieldLis_
USE StringUtility, ONLY: UpperCase
USE STScalarFieldLis_Class, ONLY: STScalarFieldLis_
USE STVectorFieldLis_Class, ONLY: STVectorFieldLis_
USE VectorFieldLis_Class, ONLY: VectorFieldLis_

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "FieldFactory@NodeFieldFactoryMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                            NodeFieldFactory
!----------------------------------------------------------------------------

MODULE PROCEDURE NodeFieldFactory
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "NodeFieldFactory()"
#endif

CHARACTER(:), ALLOCATABLE :: datatype0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans => NULL()
datatype0 = UpperCase(TRIM(datatype))

SELECT CASE (datatype0)
CASE ("SCALAR")
  ans => ScalarFieldFactory(engine)

CASE ("ST_SCALAR")
  ans => STScalarFieldFactory(engine)

CASE ("VECTOR")
  ans => VectorFieldFactory(engine)

CASE ("ST_VECTOR")
  ans => STVectorFieldFactory(engine)

CASE ("BLOCK")
  ans => BlockNodeFieldFactory(engine)

#ifdef DEBUG_VER
CASE DEFAULT
  CALL AssertError1(math%no, myName, &
                    "No case found for datatype named "//datatype0)
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE NodeFieldFactory

!----------------------------------------------------------------------------
!                                                       BlockNodeFieldFactory
!----------------------------------------------------------------------------

MODULE PROCEDURE BlockNodeFieldFactory
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "BlockNodeFieldFactory()"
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
  ALLOCATE (BlockNodeField_ :: ans)

CASE ("LIS_OMP")
  ALLOCATE (BlockNodeFieldLis_ :: ans)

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
END PROCEDURE BlockNodeFieldFactory

!----------------------------------------------------------------------------
!                                                          ScalarFieldFactory
!----------------------------------------------------------------------------

MODULE PROCEDURE ScalarFieldFactory
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "ScalarFieldFactory()"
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
  ALLOCATE (ScalarField_ :: ans)

CASE ("LIS_OMP")
  ALLOCATE (ScalarFieldLis_ :: ans)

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
END PROCEDURE ScalarFieldFactory

!----------------------------------------------------------------------------
!                                                          VectorFieldFactory
!----------------------------------------------------------------------------

MODULE PROCEDURE VectorFieldFactory
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VectorFieldFactory()"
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
  ALLOCATE (VectorField_ :: ans)

CASE ("LIS_OMP")
  ALLOCATE (VectorFieldLis_ :: ans)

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
END PROCEDURE VectorFieldFactory

!----------------------------------------------------------------------------
!                                                        STVectorFieldFactory
!----------------------------------------------------------------------------

MODULE PROCEDURE STVectorFieldFactory
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "STVectorFieldFactory()"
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
  ALLOCATE (STVectorField_ :: ans)

CASE ("LIS_OMP")
  ALLOCATE (STVectorFieldLis_ :: ans)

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
END PROCEDURE STVectorFieldFactory

!----------------------------------------------------------------------------
!                                                        STScalarFieldFactory
!----------------------------------------------------------------------------

MODULE PROCEDURE STScalarFieldFactory
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "STScalarFieldFactory()"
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
  ALLOCATE (STScalarField_ :: ans)

CASE ("LIS_OMP")
  ALLOCATE (STScalarFieldLis_ :: ans)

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
END PROCEDURE STScalarFieldFactory

!----------------------------------------------------------------------------
!                                                       VectorField_Initiate1
!----------------------------------------------------------------------------

MODULE PROCEDURE VectorField_Initiate1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VectorField_Initiate1()"
#endif

INTEGER(I4B) :: ii, tsize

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
#endif

DO ii = 1, tsize
#ifdef DEBUG_VER
  isok = .NOT. ASSOCIATED(obj(ii)%ptr)
  CALL AssertError1(isok, myName, "obj(ii)%ptr is already associated")
#endif

  obj(ii)%ptr => VectorFieldFactory(engine)
  CALL obj(ii)%ptr%Initiate( &
    name=names(ii)%Chars(), engine=engine, fedof=fedof, &
    geofedof=geofedof, spaceCompo=spaceCompo, fieldType=fieldType)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VectorField_Initiate1

!----------------------------------------------------------------------------
!                                                       VectorField_Initiate2
!----------------------------------------------------------------------------

MODULE PROCEDURE VectorField_Initiate2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VectorField_Initiate2()"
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
CALL AssertError2(tsize, SIZE(spaceCompo), myName, &
                  "size of obj and spaceCompo")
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

  CALL VectorField_Initiate1( &
    obj=obj(ii:ii), names=names(ii:ii), spaceCompo=spaceCompo(ii), &
    fieldType=fieldType(ii), engine=engine(ii)%Chars(), &
    fedof=fedof(ii)%ptr, geofedof=geofedof(ii)%ptr)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VectorField_Initiate2

!----------------------------------------------------------------------------
!                                                     STVectorField_Initiate1
!----------------------------------------------------------------------------

MODULE PROCEDURE STVectorField_Initiate1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "STVectorField_Initiate1()"
#endif

INTEGER(I4B) :: ii, tsize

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
#endif

DO ii = 1, tsize
#ifdef DEBUG_VER
  isok = .NOT. ASSOCIATED(obj(ii)%ptr)
  CALL AssertError1(isok, myName, "obj(ii)%ptr is already associated")
#endif

  obj(ii)%ptr => STVectorFieldFactory(engine)
  CALL obj(ii)%ptr%Initiate( &
    name=names(ii)%Chars(), engine=engine, fedof=fedof, &
    geofedof=geofedof, spaceCompo=spaceCompo, timeCompo=timeCompo, &
    fieldType=fieldType)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE STVectorField_Initiate1

!----------------------------------------------------------------------------
!                                                     STVectorField_Initiate2
!----------------------------------------------------------------------------

MODULE PROCEDURE STVectorField_Initiate2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "STVectorField_Initiate2()"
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

  CALL STVectorField_Initiate1( &
    obj=obj(ii:ii), names=names(ii:ii), spaceCompo=spaceCompo(ii), &
    timeCompo=timeCompo(ii), fieldType=fieldType(ii), &
    engine=engine(ii)%Chars(), fedof=fedof(ii)%ptr, &
    geofedof=geofedof(ii)%ptr)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE STVectorField_Initiate2

!----------------------------------------------------------------------------
!                                                       ScalarField_Initiate1
!----------------------------------------------------------------------------

MODULE PROCEDURE ScalarField_Initiate1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "ScalarField_Initiate1()"
#endif

INTEGER(I4B) :: ii, tsize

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
#endif

DO ii = 1, tsize
#ifdef DEBUG_VER
  isok = .NOT. ASSOCIATED(obj(ii)%ptr)
  CALL AssertError1(isok, myName, "obj(ii)%ptr is already associated")
#endif

  obj(ii)%ptr => ScalarFieldFactory(engine)
  CALL obj(ii)%ptr%Initiate( &
    name=names(ii)%Chars(), engine=engine, fedof=fedof, &
    geofedof=geofedof, fieldType=fieldType)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE ScalarField_Initiate1

!----------------------------------------------------------------------------
!                                                       ScalarField_Initiate2
!----------------------------------------------------------------------------

MODULE PROCEDURE ScalarField_Initiate2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "ScalarField_Initiate2()"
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

  CALL ScalarField_Initiate1( &
    obj=obj(ii:ii), names=names(ii:ii), fieldType=fieldType(ii), &
    engine=engine(ii)%Chars(), fedof=fedof(ii)%ptr, &
    geofedof=geofedof(ii)%ptr)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE ScalarField_Initiate2

!----------------------------------------------------------------------------
!                                                     STScalarField_Initiate1
!----------------------------------------------------------------------------

MODULE PROCEDURE STScalarField_Initiate1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "STScalarField_Initiate1()"
#endif

INTEGER(I4B) :: ii, tsize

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
#endif

DO ii = 1, tsize
#ifdef DEBUG_VER
  isok = .NOT. ASSOCIATED(obj(ii)%ptr)
  CALL AssertError1(isok, myName, "obj(ii)%ptr is already associated")
#endif

  obj(ii)%ptr => STScalarFieldFactory(engine)
  CALL obj(ii)%ptr%Initiate( &
    name=names(ii)%Chars(), engine=engine, fedof=fedof, &
    geofedof=geofedof, timeCompo=timeCompo, fieldType=fieldType)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE STScalarField_Initiate1

!----------------------------------------------------------------------------
!                                                     STScalarField_Initiate2
!----------------------------------------------------------------------------

MODULE PROCEDURE STScalarField_Initiate2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "STScalarField_Initiate2()"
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

  CALL STScalarField_Initiate1( &
    obj=obj(ii:ii), names=names(ii:ii), timeCompo=timeCompo(ii), &
    fieldType=fieldType(ii), engine=engine(ii)%Chars(), &
    fedof=fedof(ii)%ptr, geofedof=geofedof(ii)%ptr)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE STScalarField_Initiate2

!----------------------------------------------------------------------------
!                                                              Include errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE NodeFieldFactoryMethods

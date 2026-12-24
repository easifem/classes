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
!

SUBMODULE(BlockNodeFieldLis_Class) BlasMethods
USE lis, ONLY: CHKERR
USE lis, ONLY: LIS_FALSE
USE lis, ONLY: lis_vector_axpy
USE lis, ONLY: lis_vector_copy
USE lis, ONLY: lis_vector_dot
USE lis, ONLY: lis_vector_is_null
USE lis, ONLY: lis_vector_nrm1
USE lis, ONLY: lis_vector_nrm2
USE lis, ONLY: lis_vector_nrmi
USE lis, ONLY: lis_vector_pmul
USE lis, ONLY: lis_vector_reciprocal
USE lis, ONLY: lis_vector_scale
USE lis, ONLY: lis_vector_swap
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "BlockNodeFieldLis_Class@BlasMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                     AXPY1
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_AXPY1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_AXPY1()"
#endif
INTEGER(I4B) :: ierr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%GetEngineName() .EQ. x%GetEngineName(), &
                  myName, "x uses another engine than obj, "// &
                  "use Set(VALUE=x) between engines")
CALL AssertError2(obj%SIZE(), x%SIZE(), myName, &
                  "a=obj%SIZE(), b=x%SIZE()")
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(obj%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of obj is not created")
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(x%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of x is not created")
#endif

! alpha, x, y, ierr
ierr = lis_vector_axpy(scale, x%lis_ptr, obj%lis_ptr)

#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE obj_AXPY1

!----------------------------------------------------------------------------
!                                                                   AXPY2
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_AXPY2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_AXPY2()"
#endif
INTEGER(I4B) :: ierr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%GetEngineName() .EQ. x1%GetEngineName(), &
                  myName, "x1 uses another engine than obj, "// &
                  "use Set(VALUE=x1) between engines")
CALL AssertError1(obj%GetEngineName() .EQ. x2%GetEngineName(), &
                  myName, "x2 uses another engine than obj, "// &
                  "use Set(VALUE=x2) between engines")
CALL AssertError2(obj%SIZE(), x1%SIZE(), myName, &
                  "a=obj%SIZE(), b=x1%SIZE()")
CALL AssertError2(obj%SIZE(), x2%SIZE(), myName, &
                  "a=obj%SIZE(), b=x2%SIZE()")
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(obj%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of obj is not created")
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(x1%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of x1 is not created")
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(x2%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of x2 is not created")
#endif

! alpha, x, y, ierr
ierr = lis_vector_axpy(a1, x1%lis_ptr, obj%lis_ptr)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

ierr = lis_vector_axpy(a2, x2%lis_ptr, obj%lis_ptr)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE obj_AXPY2

!----------------------------------------------------------------------------
!                                                                   AXPY3
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_AXPY3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_AXPY3()"
#endif

INTEGER(I4B) :: ierr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%GetEngineName() .EQ. x1%GetEngineName(), &
                  myName, "x1 uses another engine than obj, "// &
                  "use Set(VALUE=x1) between engines")
CALL AssertError1(obj%GetEngineName() .EQ. x2%GetEngineName(), &
                  myName, "x2 uses another engine than obj, "// &
                  "use Set(VALUE=x2) between engines")
CALL AssertError1(obj%GetEngineName() .EQ. x3%GetEngineName(), &
                  myName, "x3 uses another engine than obj, "// &
                  "use Set(VALUE=x3) between engines")
CALL AssertError2(obj%SIZE(), x1%SIZE(), myName, &
                  "a=obj%SIZE(), b=x1%SIZE()")
CALL AssertError2(obj%SIZE(), x2%SIZE(), myName, &
                  "a=obj%SIZE(), b=x2%SIZE()")
CALL AssertError2(obj%SIZE(), x3%SIZE(), myName, &
                  "a=obj%SIZE(), b=x3%SIZE()")
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(obj%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of obj is not created")
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(x1%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of x1 is not created")
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(x2%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of x2 is not created")
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(x3%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of x3 is not created")
#endif

! alpha, x, y, ierr
ierr = lis_vector_axpy(a1, x1%lis_ptr, obj%lis_ptr)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif
ierr = lis_vector_axpy(a2, x2%lis_ptr, obj%lis_ptr)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif
ierr = lis_vector_axpy(a3, x3%lis_ptr, obj%lis_ptr)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE obj_AXPY3

!----------------------------------------------------------------------------
!                                                                     SCAL
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SCAL
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SCAL()"
#endif
INTEGER(I4B) :: ierr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(obj%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of obj is not created")
#endif

! alpha, x, ierr
ierr = lis_vector_scale(scale, obj%lis_ptr)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE obj_SCAL

!----------------------------------------------------------------------------
!                                                                      COPY
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_COPY
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_COPY()"
#endif
INTEGER(I4B) :: ierr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%GetEngineName() .EQ. obj2%GetEngineName(), &
                  myName, "obj2 uses another engine than obj, "// &
                  "use Set(VALUE=obj2) between engines")
CALL AssertError2(obj%SIZE(), obj2%SIZE(), myName, &
                  "a=obj%SIZE(), b=obj2%SIZE()")
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(obj%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of obj is not created")
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(obj2%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of obj2 is not created")
#endif

ierr = lis_vector_copy(obj2%lis_ptr, obj%lis_ptr)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_COPY

!----------------------------------------------------------------------------
!                                                                      Swap
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Swap
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Swap()"
#endif
INTEGER(I4B) :: ierr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%GetEngineName() .EQ. obj2%GetEngineName(), &
                  myName, "obj2 uses another engine than obj, "// &
                  "use Set(VALUE=obj2) between engines")
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(obj%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of obj is not created")
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(obj2%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of obj2 is not created")
#endif

#ifdef DEBUG_VER
CALL AssertError2(obj%SIZE(), obj2%SIZE(), myName, &
                  'a=obj%Size(), b=obj2%Size()')
#endif

ierr = lis_vector_swap(obj%lis_ptr, obj2%lis_ptr)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Swap

!----------------------------------------------------------------------------
!                                                                    NORM2
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Norm2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Norm2()"
#endif
INTEGER(I4B) :: ierr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(obj%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of obj is not created")
#endif

ans = 0.0_DFP
ierr = lis_vector_nrm2(obj%lis_ptr, ans)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Norm2

!----------------------------------------------------------------------------
!                                                                    NORM1
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Norm1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Norm1()"
#endif
INTEGER(I4B) :: ierr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(obj%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of obj is not created")
#endif

ans = 0.0_DFP
ierr = lis_vector_nrm1(obj%lis_ptr, ans)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Norm1

!----------------------------------------------------------------------------
!                                                                    NORM2
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Normi
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Normi()"
#endif
INTEGER(I4B) :: ierr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(obj%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of obj is not created")
#endif

ans = 0.0_DFP
ierr = lis_vector_nrmi(obj%lis_ptr, ans)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Normi

!----------------------------------------------------------------------------
!                                                               DOT_PRODUCT
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_DOT_PRODUCT
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_DOT_PRODUCT()"
#endif
INTEGER(I4B) :: ierr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%GetEngineName() .EQ. obj2%GetEngineName(), &
                  myName, "obj2 uses another engine than obj, "// &
                  "use Set(VALUE=obj2) between engines")
CALL AssertError2(obj%SIZE(), obj2%SIZE(), myName, &
                  "a=obj%SIZE(), b=obj2%SIZE()")
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(obj%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of obj is not created")
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(obj2%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of obj2 is not created")
#endif

ans = 0.0_DFP
ierr = lis_vector_dot(obj%lis_ptr, obj2%lis_ptr, ans)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_DOT_PRODUCT

!----------------------------------------------------------------------------
!                                                               DOT_PRODUCT
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_PMUL
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_PMUL()"
#endif
INTEGER(I4B) :: ierr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%GetEngineName() .EQ. obj1%GetEngineName(), &
                  myName, "obj1 uses another engine than obj, "// &
                  "use Set(VALUE=obj1) between engines")
CALL AssertError1(obj%GetEngineName() .EQ. obj2%GetEngineName(), &
                  myName, "obj2 uses another engine than obj, "// &
                  "use Set(VALUE=obj2) between engines")
CALL AssertError2(obj%SIZE(), obj1%SIZE(), myName, &
                  "a=obj%SIZE(), b=obj1%SIZE()")
CALL AssertError2(obj%SIZE(), obj2%SIZE(), myName, &
                  "a=obj%SIZE(), b=obj2%SIZE()")
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(obj%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of obj is not created")
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(obj1%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of obj1 is not created")
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(obj2%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of obj2 is not created")
#endif

ierr = lis_vector_pmul(obj1%lis_ptr, obj2%lis_ptr, obj%lis_ptr)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_PMUL

!----------------------------------------------------------------------------
!                                                                 Reciprocal
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Reciprocal
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Reciprocal()"
#endif
INTEGER(I4B) :: ierr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
ierr = lis_vector_is_null(obj%lis_ptr)
CALL AssertError1(ierr .EQ. LIS_FALSE, myName, &
                  "the LIS vector of obj is not created")
#endif

ierr = lis_vector_reciprocal(obj%lis_ptr)
#ifdef DEBUG_VER
CALL CHKERR(ierr)
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Reciprocal

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE BlasMethods

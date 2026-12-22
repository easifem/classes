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

SUBMODULE(GmshPlaneSurface_Class) TomlMethods
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GmshCurveLoop_Class, ONLY: GmshCurveLoopImportFromToml
USE tomlf, ONLY: toml_array
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_len => len
USE tomlf, ONLY: toml_serialize
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "GmshPlaneSurface_Class@TomlMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                            ImportFromToml1
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml1()"
#endif

INTEGER(I4B) :: indx, ii
TYPE(GmshCurveLoop_) :: outerloop
TYPE(GmshCurveLoopPointer_), ALLOCATABLE :: innerloops(:)
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ImportOuterloopFromToml(table=table, ans=outerloop)
CALL ImportInnerloopsFromToml(table=table, ans=innerloops)
CALL ImportIndxFromToml(table=table, ans=indx)

CALL obj%Initiate( &
  innerloops=innerloops, outerloop=outerloop, indx=indx)

! Initiate copies the inner loops; free the loops read from toml
DO ii = 1, SIZE(innerloops)
  isok = ASSOCIATED(innerloops(ii)%ptr)
  IF (isok) DEALLOCATE (innerloops(ii)%ptr)
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_ImportFromToml1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE ImportOuterloopFromToml(table, ans)
  CLASS(toml_table), INTENT(INOUT) :: table
  TYPE(GmshCurveLoop_), INTENT(INOUT) :: ans

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportOuterloopFromToml()"
  LOGICAL(LGT) :: isok
#endif
  TYPE(toml_table), POINTER :: node
  INTEGER(I4B) :: origin, stat

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                    'Reading outerloop from toml...')
#endif

  node => NULL()
  CALL toml_get(table, "outerloop", node, origin=origin, &
                requested=math%no, stat=stat)

#ifdef DEBUG_VER
  isok = ASSOCIATED(node)
  CALL AssertError1(isok, myName, &
                    "cannot find outerloop table in config.")
#endif

  CALL ans%ImportFromToml(table=node)

  node => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportOuterloopFromToml

!----------------------------------------------------------------------------
!                                                   ImportInnerloopsFromToml
!----------------------------------------------------------------------------

SUBROUTINE ImportInnerloopsFromToml(table, ans)
  CLASS(toml_table), INTENT(INOUT) :: table
  TYPE(GmshCurveLoopPointer_), ALLOCATABLE, INTENT(INOUT) :: ans(:)

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportInnerloopsFromToml()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                    'Reading innerloop from toml...')
#endif

  CALL GmshCurveLoopImportFromToml( &
    obj=ans, table=table, tomlName="innerloops")

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportInnerloopsFromToml

!----------------------------------------------------------------------------
!                                                         ImportIndxFromToml
!----------------------------------------------------------------------------

SUBROUTINE ImportIndxFromToml(table, ans)
  CLASS(toml_table), INTENT(INOUT) :: table
  INTEGER(I4B), INTENT(INOUT) :: ans

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportIndxFromToml()"
#endif
  INTEGER(I4B), PARAMETER :: default_value = math%zero_i
  INTEGER(I4B) :: origin, stat
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                    'Reading id from toml...')
#endif

  CALL GetValue(table=table, key="id", VALUE=ans, &
                origin=origin, stat=stat, isfound=isok, &
                default_value=default_value)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportIndxFromToml

!----------------------------------------------------------------------------
!                                                            ImportFromToml2
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml2()"
#endif

TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
INTEGER(I4B) :: origin, stat
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL GetValue(table=table, afile=afile, filename=filename)

#ifdef DEBUG_VER
isok = ALLOCATED(table)
CALL AssertError1(isok, myName, "table is not allocated from GetValue")
#endif

node => NULL()
CALL toml_get(table, tomlName, node, origin=origin, requested=math%no, &
              stat=stat)

#ifdef DEBUG_VER
isok = ASSOCIATED(node)
CALL AssertError1(isok, myName, &
                  "cannot find "//tomlName//" table in config.")
#endif

isok = PRESENT(printToml)
IF (isok) isok = printToml
IF (isok) CALL Display(toml_serialize(node), &
                       "toml config = "//tomlName//NEW_LINE('a'))

CALL obj%ImportFromToml(table=node)

node => NULL()
DEALLOCATE (table)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportFromToml2

!----------------------------------------------------------------------------
!                                                             ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml3()"
#endif

#define _POLYMORPHIC_TYPE_ GmshPlaneSurface_
#include "../../include/vector_ptr_importfromtoml_1.F90"
#undef _POLYMORPHIC_TYPE_
END PROCEDURE obj_ImportFromToml3

!----------------------------------------------------------------------------
!                                                              ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml4()"
#endif

#define _IMPORT_FROM_TOML_ GmshPlaneSurfaceImportFromToml
#include "../../include/vector_ptr_importfromtoml_2.F90"
#undef _IMPORT_FROM_TOML_
END PROCEDURE obj_ImportFromToml4

!----------------------------------------------------------------------------
!                                                             Include Errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE TomlMethods

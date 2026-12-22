!> author: Shion Shimizu
! date: 2026-12-22
! summary: Initiate with isActive set by hand and no scripts
!
! isActive is a public component. Here the program sets it to true by
! hand and does not call ImportFromToml, so scripts is not allocated.
! In a debug build, Initiate raises an error and returns at once: it
! does not read the mesh, so the empty FEMesh_ is enough. The results do
! not depend on USE_CATALYST.
!
! A release build has no such check, so the test calls Initiate only in
! a debug build.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CatalystAdaptor_Class, ONLY: CatalystAdaptor_
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: I4B
#endif
IMPLICIT NONE

TYPE(CatalystAdaptor_) :: obj
#ifdef DEBUG_VER
TYPE(FEMesh_) :: mesh
INTEGER(I4B) :: nerr
#endif

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

obj%isActive = math%yes

! Test 1: the object asks for catalyst, but has no scripts
CALL OK(obj%isActive, "isActive is true")
CALL OK(.NOT. ALLOCATED(obj%scripts), "scripts is not allocated")

#ifdef DEBUG_VER
! Test 2: Initiate raises an error and returns
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%Initiate(mesh=mesh)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, "Initiate: debug error")
CALL OK(.NOT. obj%isInit, "Initiate: isInit is false")
CALL OK(obj%nPoints .EQ. 0, "Initiate: no mesh data")
#endif

CALL e%SetStopOnError(math%yes)
CALL obj%DEALLOCATE()
END PROGRAM main

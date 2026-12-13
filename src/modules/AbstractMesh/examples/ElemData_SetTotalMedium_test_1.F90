!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the number of media and the materials of an element
!
! Elemdata_SetTotalMedium sets the number of media of an element. It
! keeps the material ids of the media that remain; new media get id 0.
! Elemdata_Set with medium and material sets the material of one
! medium. Elemdata_Set with materials sets all materials at once.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE Elemdata_Class, ONLY: Elemdata_
  USE Elemdata_Class, ONLY: Elemdata_Deallocate
  USE Elemdata_Class, ONLY: Elemdata_GetMaterial
  USE Elemdata_Class, ONLY: Elemdata_GetTotalMaterial
  USE Elemdata_Class, ONLY: Elemdata_Set
  USE Elemdata_Class, ONLY: Elemdata_SetTotalMedium
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: I4B
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(Elemdata_) :: obj

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  ! Test 1: set two media, then the material of each
  BLOCK
    INTEGER(I4B) :: buf(4), tsize
    CALL Elemdata_SetTotalMedium(obj, 2_I4B)
    CALL OK(Elemdata_GetTotalMaterial(obj) .EQ. 2_I4B, &
            "SetTotalMedium: 2 media")
    CALL Elemdata_Set(obj=obj, medium=1_I4B, material=3_I4B)
    CALL Elemdata_Set(obj=obj, medium=2_I4B, material=7_I4B)
    CALL Elemdata_GetMaterial(obj=obj, ans=buf, tsize=tsize)
    CALL OK(tsize .EQ. 2_I4B .AND. ALL(buf(1:2) .EQ. [3, 7]), &
            "Set medium and material")
  END BLOCK

  ! Test 2: more media keep the old materials, the new one gets 0
  BLOCK
    INTEGER(I4B) :: buf(4), tsize
    CALL Elemdata_SetTotalMedium(obj, 3_I4B)
    CALL Elemdata_GetMaterial(obj=obj, ans=buf, tsize=tsize)
    CALL OK(tsize .EQ. 3_I4B .AND. ALL(buf(1:3) .EQ. [3, 7, 0]), &
            "SetTotalMedium: grow")
  END BLOCK

  ! Test 3: fewer media keep the first materials
  BLOCK
    INTEGER(I4B) :: buf(4), tsize
    CALL Elemdata_SetTotalMedium(obj, 1_I4B)
    CALL Elemdata_GetMaterial(obj=obj, ans=buf, tsize=tsize)
    CALL OK(tsize .EQ. 1_I4B .AND. buf(1) .EQ. 3_I4B, &
            "SetTotalMedium: shrink")
  END BLOCK

  ! Test 4: set all materials at once
  BLOCK
    INTEGER(I4B) :: buf(4), tsize
    CALL Elemdata_Set(obj=obj, materials=[4, 5, 6, 8])
    CALL Elemdata_GetMaterial(obj=obj, ans=buf, tsize=tsize)
    CALL OK(tsize .EQ. 4_I4B .AND. ALL(buf .EQ. [4, 5, 6, 8]), &
            "Set materials")
  END BLOCK

  CALL Elemdata_Deallocate(obj)
END PROGRAM main

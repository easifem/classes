! This module is modified from the ExceptionHandler in FUtility library
! which is maintained by Futility Development Group.
! https://github.com/CASL/Futility

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Simple error and exception handling
!
! This module gives a Fortran object for basic exception handling and
! error reporting. More details are at https://github.com/CASL/Futility.
!
! The module defines five types of exceptions.
!
! - INFORMATION: reports extra information, for example about another
!   exception. If the log file is active, the message goes to the log
!   file and not to standard error.
! - WARNING: warns the user. A warning never stops the program. It goes
!   to standard error, to the log file, or to both.
! - DEBUG: reports a message that helps to find a bug.
! - ERROR: reports an error. If `stopOnError` is `.FALSE.`, the program
!   goes on. Otherwise it stops.
! - FATAL ERROR: reports an error that the program cannot recover from.
!   It always stops the program.
!
! By default, the handler writes exceptions to standard error and stops
! the program on an error. It has no log file by default, so the log file
! is not active.
!
! @note
! The module also defines the handler `e`. Each OpenMP thread has its own
! copy of it.
! @endnote

MODULE ExceptionHandler_Class
USE GlobalData
IMPLICIT NONE
PRIVATE
INTEGER(I4B), PARAMETER, PUBLIC :: EXCEPTION_OK = 0
  !! OK condition
INTEGER(I4B), PARAMETER, PUBLIC :: EXCEPTION_INFORMATION = 1
  !! INFORMATION exception
INTEGER(I4B), PARAMETER, PUBLIC :: EXCEPTION_WARNING = 2
  !! WARNING exception
INTEGER(I4B), PARAMETER, PUBLIC :: EXCEPTION_DEBUG = 3
  !! DEBUG exception
INTEGER(I4B), PARAMETER, PUBLIC :: EXCEPTION_ERROR = 4
  !! An enumeration for defining an ERROR exception
INTEGER(I4B), PARAMETER, PUBLIC :: EXCEPTION_FATAL_ERROR = 5
  !! FATAL ERROR exception
INTEGER(I4B), PARAMETER, PUBLIC :: EXCEPTION_SIZE = 5
  !! The number of exception types
INTEGER(I4B), PARAMETER, PUBLIC :: EXCEPTION_MAX_MESG_LENGTH = 512
  !! The maximum size of an exception message
LOGICAL(LGT), PARAMETER, PUBLIC :: DEFAULT_QUIET_SETTINGS(4) = &
                                   [.FALSE., .FALSE., .FALSE., .FALSE.]
LOGICAL(LGT), PARAMETER, PUBLIC :: DEFAULT_VERBOSE_SETTINGS(4) = &
                                   [.TRUE., .TRUE., .TRUE., .TRUE.]

PUBLIC :: copyFromSurrogate
PUBLIC :: exceptionMessage

!----------------------------------------------------------------------------
!                                                          ExceptionHandler_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Object that reports exceptions and counts them
!
! This type holds the settings and counters of an exception handler.
! The module provides one ready handler, `e`.
!
! A handler can have a surrogate. The surrogate is another handler that
! does the work for it. Most methods use the surrogate when it exists.
!
! The type has these groups of methods.
!
! - Raise exceptions: [[raiseInformation]], [[raiseWarning]],
!   [[raiseDebug]], [[raiseError]] and [[raiseFatalError]].
! - Counters: [[initCounter]], [[getCounter]], [[getCounterAll]] and
!   `setCounter`.
! - Output control: `setQuietMode`, `setVerboseMode`, `isQuietMode` and
!   `isVerboseMode`.
! - Log file: [[setLogFileUnit]], [[getLogFileUnit]], [[setLogActive]],
!   [[isLogActive]] and [[checkLogFileOK]].
! - Stop on error: [[setStopOnError]] and [[isStopOnError]].
! - Surrogate: [[addSurrogate]] and [[getSurrogate]].
! - Other: [[reset]] and [[getLastMessage]].
!
! You can declare your own handlers of this type, for example to use
! them as surrogates or to copy one into another with `=`.
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/AddSurrogate_test_1.F90)
!
! Changes:
!
! - 2026-12-14: the type is public. Before, code outside the module
!   could not declare a handler, so the surrogate methods and the
!   assignment could not be used.

TYPE :: ExceptionHandler_
  LOGICAL(LGT), PRIVATE :: stopOnError = .TRUE.
    !! if `.TRUE.`, an error stops the program
  LOGICAL(LGT), PRIVATE :: logFileActive = .FALSE.
    !! if `.TRUE.`, the handler writes exceptions to the log file
  INTEGER(I4B), PRIVATE :: logFileUnit = 666
    !! unit number of the log file
  INTEGER(I4B), PRIVATE :: nInfo = 0
    !! number of INFORMATION exceptions raised so far
  INTEGER(I4B), PRIVATE :: nWarn = 0
    !! number of WARNING exceptions raised so far
  INTEGER(I4B), PRIVATE :: nDebug = 0
    !! number of DEBUG exceptions raised so far
  INTEGER(I4B), PRIVATE :: nError = 0
    !! number of ERROR exceptions raised so far
  INTEGER(I4B), PRIVATE :: nFatal = 0
    !! number of FATAL ERROR exceptions raised so far
  LOGICAL(LGT), PRIVATE :: quiet(EXCEPTION_SIZE - 1) = &
    & DEFAULT_QUIET_SETTINGS
    !! quiet flag of each exception type, except FATAL ERROR;
    !! if `.TRUE.`, the handler does not write that type to standard error
  LOGICAL(LGT), PRIVATE :: verbose(EXCEPTION_SIZE - 1) = &
    & DEFAULT_VERBOSE_SETTINGS
    !! verbose flag of each exception type, except FATAL ERROR;
    !! if `.TRUE.`, the handler may write that type to the log file
  CHARACTER(EXCEPTION_MAX_MESG_LENGTH), PRIVATE :: lastMesg = ''
    !! last exception message, after formatting
  TYPE(ExceptionHandler_), POINTER, PRIVATE :: surrogate => NULL()
    !! surrogate handler that does the work for this handler
CONTAINS
  GENERIC, PUBLIC :: setCounter => setCounter_all, setCounter_eCode
    !! sets the counters, see [[setCounter_All]] and [[setCounter_eCode]]
  GENERIC, PUBLIC :: setVerboseMode => setVerboseMode_all,&
    & setVerboseMode_eCode, setVerboseMode_array
    !! sets verbose mode for all, one or each exception type
  GENERIC, PUBLIC :: setQuietMode => setQuietMode_all, &
    & setQuietMode_eCode, setQuietMode_array
    !! sets quiet mode for all, one or each exception type
  GENERIC, PUBLIC :: isQuietMode => isQuietMode_all, isQuietMode_eCode
    !! returns the quiet mode of all or one exception type
  GENERIC, PUBLIC :: isVerboseMode => isVerboseMode_all, isVerboseMode_eCode
    !! returns the verbose mode of all or one exception type
  PROCEDURE, PUBLIC, PASS(obj) :: addSurrogate
    !! sets the surrogate handler
  PROCEDURE, PUBLIC, PASS(obj) :: getSurrogate
    !! returns a pointer to the surrogate handler
  PROCEDURE, PUBLIC, PASS(obj) :: initCounter
    !! sets all counters to zero
  PROCEDURE, PUBLIC, PASS(obj) :: reset
    !! resets the handler to its default state
  PROCEDURE, PUBLIC, PASS(obj) :: getCounterAll
    !! returns the counters of all exception types
  PROCEDURE, PUBLIC, PASS(obj) :: getCounter
    !! returns the counter of one exception type
  PROCEDURE, PRIVATE, PASS(obj) :: setCounter_All
    !! sets the counters of all exception types
  PROCEDURE, PRIVATE, PASS(obj) :: setCounter_eCode
    !! sets the counter of one exception type
  PROCEDURE, PUBLIC, PASS(obj) :: getLastMessage
    !! returns the last exception message
  PROCEDURE, PRIVATE, PASS(obj) :: setQuietMode_all
    !! sets quiet mode for all exception types
  PROCEDURE, PRIVATE, PASS(obj) :: setQuietMode_eCode
    !! sets quiet mode for one exception type
  PROCEDURE, PRIVATE, PASS(obj) :: setQuietMode_array
    !! sets the quiet flag of each exception type from an array
  PROCEDURE, PRIVATE, PASS(obj) :: isQuietMode_all
    !! returns true if quiet mode is on for all exception types
  PROCEDURE, PRIVATE, PASS(obj) :: isQuietMode_eCode
    !! returns true if quiet mode is on for one exception type
  PROCEDURE, PRIVATE, PASS(obj) :: setVerboseMode_all
    !! sets verbose mode for all exception types
  PROCEDURE, PRIVATE, PASS(obj) :: setVerboseMode_eCode
    !! sets verbose mode for one exception type
  PROCEDURE, PRIVATE, PASS(obj) :: setVerboseMode_array
    !! sets the verbose flag of each exception type from an array
  PROCEDURE, PRIVATE, PASS(obj) :: isVerboseMode_all
    !! returns true if verbose mode is on for all exception types
  PROCEDURE, PRIVATE, PASS(obj) :: isVerboseMode_eCode
    !! returns true if verbose mode is on for one exception type
  PROCEDURE, PUBLIC, PASS(obj) :: setLogFileUnit
    !! sets the unit number of the log file
  PROCEDURE, PUBLIC, PASS(obj) :: getLogFileUnit
    !! returns the unit number of the log file
  PROCEDURE, PUBLIC, PASS(obj) :: setLogActive
    !! turns the log file on or off
  PROCEDURE, PUBLIC, PASS(obj) :: isLogActive
    !! returns true if the log file is active
  PROCEDURE, PUBLIC, PASS(obj) :: checkLogFileOK
    !! checks that the log file can take messages
  PROCEDURE, PUBLIC, PASS(obj) :: setStopOnError
    !! chooses whether an error stops the program
  PROCEDURE, PUBLIC, PASS(obj) :: isStopOnError
    !! returns true if an error stops the program
  PROCEDURE, PUBLIC, PASS(obj) :: raiseInformation
    !! raises an INFORMATION exception
  PROCEDURE, PUBLIC, PASS(obj) :: raiseWarning
    !! raises a WARNING exception
  PROCEDURE, PUBLIC, PASS(obj) :: raiseDebug
    !! raises a DEBUG exception
  PROCEDURE, PUBLIC, PASS(obj) :: raiseError
    !! raises an ERROR exception
  PROCEDURE, PUBLIC, PASS(obj) :: raiseFatalError
    !! raises a FATAL ERROR exception and stops the program
END TYPE ExceptionHandler_

PUBLIC :: ExceptionHandler_

TYPE(ExceptionHandler_), PARAMETER, PUBLIC :: TypeExceptionHandler =&
  & ExceptionHandler_()

TYPE(ExceptionHandler_), PUBLIC :: e
!$OMP THREADPRIVATE( e )

!----------------------------------------------------------------------------
!                                                   ExceptionHandlerPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Wraps a pointer to an [[ExceptionHandler_]]
!
! Use this type to build arrays of pointers to handlers.

TYPE ExceptionHandlerPointer_
  CLASS(ExceptionHandler_), POINTER :: Ptr => NULL()
    !! pointer to a handler
END TYPE ExceptionHandlerPointer_

PUBLIC :: ExceptionHandlerPointer_

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE obj_assign_obj
END INTERFACE

PUBLIC :: ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                  exceptionStop@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Stops the program when `stopmode` is true
!
! If `stopmode` is `.TRUE.`, this routine stops the program with exit
! code 666. In an MPI build it aborts all MPI processes instead.
!
! If `stopmode` is `.FALSE.`, it returns and does nothing.
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/ExceptionStop_test_1.F90)

INTERFACE
  MODULE SUBROUTINE exceptionStop(stopmode)
    LOGICAL(LGT), INTENT(IN) :: stopmode
    !! if `.TRUE.`, stop the program
  END SUBROUTINE exceptionStop
END INTERFACE

PUBLIC :: exceptionStop

!----------------------------------------------------------------------------
!                                               exceptionMessage@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Formats an exception message and writes it to the outputs
!
! This routine builds a one-line message with a prefix for the type of
! exception. It then writes the message to standard error and to the log
! file.
!
! The text in `mesg` should have the form `Module::Method-Message`.
! The part before `::` is the module name. The part before the first `-`
! is the method name. The rest is the message.
!
! 1. Standard error gets the message unless `isQuiet` is `.TRUE.`.
! 2. The log file gets the message if `isLogActive` is `.TRUE.`.
! 3. On return, `mesg` holds the prefixed message as one line.
!
! An information message does not go to standard error when the log
! file is active. A fatal error always goes to standard error. These
! rules apply to this call only. The routine does not change `isQuiet`.
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/ExceptionMessage_test_1.F90)
!
! See also: [[raiseInformation]]
!
! Changes:
!
! - 2026-12-14: `isQuiet` is now `INTENT(IN)`. Before, a logged
!   information message set the stored quiet flag for good.

INTERFACE
  MODULE SUBROUTINE exceptionMessage(eCode, isQuiet, isLogActive, logUnit, &
    & mesg)
    INTEGER(I4B), INTENT(IN) :: eCode
    !! type of exception, one of `EXCEPTION_INFORMATION`,
    !! `EXCEPTION_WARNING`, `EXCEPTION_DEBUG`, `EXCEPTION_ERROR` and
    !! `EXCEPTION_FATAL_ERROR`
    LOGICAL(LGT), INTENT(IN) :: isQuiet
    !! if `.TRUE.`, the routine writes nothing to standard error,
    !! except for a fatal error
    LOGICAL(LGT), INTENT(IN) :: isLogActive
    !! if `.TRUE.`, the routine writes the message to the log file
    INTEGER(I4B), INTENT(IN) :: logUnit
    !! unit number of the log file
    CHARACTER(EXCEPTION_MAX_MESG_LENGTH), INTENT(INOUT) :: mesg
    !! on input, the raw message; on return, the formatted message
  END SUBROUTINE exceptionMessage
END INTERFACE

!----------------------------------------------------------------------------
!                                              copyFromSurrogate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Copies the state of the surrogate into `obj`
!
! This routine copies the settings, counters and last message of the
! surrogate handler into `obj`. Then it removes the link to the surrogate.
!
! If `obj` has no surrogate, the routine does nothing.
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/CopyFromSurrogate_test_1.F90)
!
! See also: [[addSurrogate]]
!
! Changes:
!
! - 2026-12-14: the routine does nothing when `obj` has no surrogate.
!   Before, it used a null pointer.

INTERFACE
  MODULE PURE SUBROUTINE copyFromSurrogate(obj)
    CLASS(ExceptionHandler_), INTENT(INOUT) :: obj
    !! handler that receives the state of its surrogate
  END SUBROUTINE copyFromSurrogate
END INTERFACE

!----------------------------------------------------------------------------
!                                                  obj_assign_obj@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Copies one [[ExceptionHandler_]] into another
!
! This defines the assignment `obj1 = obj2`. It copies the settings,
! counters and last message of `obj2` into `obj1`.
!
! @note
! The surrogate is not copied. `obj1` points to the same surrogate as
! `obj2`.
! @endnote

INTERFACE
  MODULE SUBROUTINE obj_assign_obj(obj1, obj2)
    TYPE(ExceptionHandler_), INTENT(INOUT) :: obj1
    !! handler that receives the copy
    TYPE(ExceptionHandler_), INTENT(IN) :: obj2
    !! handler to copy from
  END SUBROUTINE
END INTERFACE

!----------------------------------------------------------------------------
!                                                   addSurrogate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Sets a surrogate handler for `obj`
!
! A surrogate is another handler that does the work for `obj`.
! After this call, `obj` points to `obj2`.
!
! If `obj2` has a surrogate of its own, `obj` points to that surrogate
! instead.
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/AddSurrogate_test_1.F90)
!
! See also: [[getSurrogate]], [[copyFromSurrogate]]

INTERFACE
  MODULE SUBROUTINE addSurrogate(obj, obj2)
    CLASS(ExceptionHandler_), INTENT(INOUT) :: obj
    !! handler that gets the surrogate
    TYPE(ExceptionHandler_), TARGET, INTENT(IN) :: obj2
    !! handler to use as the surrogate
  END SUBROUTINE
END INTERFACE

!----------------------------------------------------------------------------
!                                                   getSurrogate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Returns a pointer to the surrogate of `obj`
!
! If `obj` has no surrogate, `obj2` is not associated on return.
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/AddSurrogate_test_1.F90)
!
! See also: [[addSurrogate]]

INTERFACE
  MODULE SUBROUTINE getSurrogate(obj, obj2)
    CLASS(ExceptionHandler_), INTENT(IN) :: obj
    !! handler to query
    CLASS(ExceptionHandler_), POINTER, INTENT(INOUT) :: obj2
    !! pointer to the surrogate of `obj`
  END SUBROUTINE getSurrogate
END INTERFACE

!----------------------------------------------------------------------------
!                                                    initCounter@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Sets all exception counters to zero
!
! This routine sets the counters of all exception types to zero. It also
! clears the last message. Other settings stay the same.
!
! If `obj` has a surrogate, the routine first copies the state of the
! surrogate into `obj`. Then it resets the counters.
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/InitCounter_test_1.F90)
!
! See also: [[copyFromSurrogate]], [[reset]]

INTERFACE
  MODULE PURE SUBROUTINE initCounter(obj)
    CLASS(ExceptionHandler_), INTENT(INOUT) :: obj
    !! handler whose counters become zero
  END SUBROUTINE initCounter
END INTERFACE

!----------------------------------------------------------------------------
!                                                          reset@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Resets a handler to its default state
!
! This routine removes the link to the surrogate and sets the counters
! to zero. It clears the last message and restores the other settings.
!
! The defaults are:
!
! - stop on error: `.TRUE.`
! - log file: inactive, with unit 666
! - quiet mode: `DEFAULT_QUIET_SETTINGS`, off for all types
! - verbose mode: `DEFAULT_VERBOSE_SETTINGS`, on for all types
!
! These are the same settings as in a new handler.
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/Reset_test_1.F90)
! - [test 2](|classes|ExceptionHandler/examples/Reset_test_2.F90)
!
! See also: [[initCounter]]
!
! Changes:
!
! - 2026-12-14: the quiet and verbose flags now match the type
!   defaults. Before, `EXCEPTION_DEBUG` became quiet and not verbose.

INTERFACE
  MODULE PURE SUBROUTINE reset(obj)
    CLASS(ExceptionHandler_), INTENT(INOUT) :: obj
    !! handler to reset
  END SUBROUTINE reset
END INTERFACE

!----------------------------------------------------------------------------
!                                                  getCounterAll@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Returns the counters of all exception types
!
! The result has one entry per exception type. Use `EXCEPTION_INFORMATION`,
! `EXCEPTION_WARNING`, `EXCEPTION_DEBUG`, `EXCEPTION_ERROR` and
! `EXCEPTION_FATAL_ERROR` as indices.
!
! If `obj` has a surrogate, the result holds the counters of the surrogate.
!
! Returns:
!   ans : INTEGER(I4B) - number of exceptions raised, per type
!
! See also: [[getCounter]]

INTERFACE
  MODULE PURE FUNCTION getCounterAll(obj) RESULT(ans)
    CLASS(ExceptionHandler_), INTENT(IN) :: obj
    !! handler to query
    INTEGER(I4B) :: ans(EXCEPTION_SIZE)
    !! counters, `SIZE(ans) = EXCEPTION_SIZE`
  END FUNCTION getCounterAll
END INTERFACE

!----------------------------------------------------------------------------
!                                                  getCounterAll@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Returns the counter of one exception type
!
! If `i` is not a valid exception type, the result is -1.
!
! If `obj` has a surrogate, the result is the counter of the surrogate.
!
! Returns:
!   ans : INTEGER(I4B) - number of exceptions of type `i` raised
!
! See also: [[getCounterAll]]

INTERFACE
  MODULE PURE FUNCTION getCounter(obj, i) RESULT(ans)
    CLASS(ExceptionHandler_), INTENT(IN) :: obj
    !! handler to query
    INTEGER(I4B), INTENT(IN) :: i
    !! exception type, for example `EXCEPTION_ERROR`
    INTEGER(I4B) :: ans
    !! counter of type `i`, or -1 if `i` is invalid
  END FUNCTION getCounter
END INTERFACE

!----------------------------------------------------------------------------
!                                                      setCounter@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Sets the counters of all exception types
!
! This routine sets the counter of each exception type to the matching
! entry of `counter`. A negative entry sets the counter to zero.
!
! If `obj` has a surrogate, the routine sets the counters of the surrogate.
! The counters of `obj` stay the same.
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/SetCounter_test_1.F90)
!
! See also: [[setCounter_eCode]], [[initCounter]]

INTERFACE
  MODULE SUBROUTINE setCounter_All(obj, counter)
    CLASS(ExceptionHandler_), INTENT(INOUT) :: obj
    !! handler whose counters change
    INTEGER(I4B), INTENT(IN) :: counter(EXCEPTION_SIZE)
    !! new counters, indexed by exception type, for example
    !! `counter(EXCEPTION_ERROR)`
  END SUBROUTINE setCounter_All
END INTERFACE

!----------------------------------------------------------------------------
!                                                       setCounter@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Sets the counter of one exception type
!
! This routine sets the counter of type `i` to `count`. If `count` is not
! positive, the counter becomes zero. If `i` is not a valid exception type,
! the routine does nothing.
!
! If `obj` has a surrogate, the routine sets the counter of the surrogate.
! The counters of `obj` stay the same.
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/SetCounter_test_1.F90)
!
! See also: [[setCounter_All]], [[getCounter]]

INTERFACE
  MODULE SUBROUTINE setCounter_eCode(obj, i, count)
    CLASS(ExceptionHandler_), INTENT(INOUT) :: obj
    !! handler whose counter changes
    INTEGER(I4B), INTENT(IN) :: i
    !! exception type, for example `EXCEPTION_ERROR`
    INTEGER(I4B), INTENT(IN) :: count
    !! new value of the counter
  END SUBROUTINE setCounter_eCode
END INTERFACE

!----------------------------------------------------------------------------
!                                                  getLastMessage@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Returns the last exception message
!
! The text has the fixed length `EXCEPTION_MAX_MESG_LENGTH`. Use `TRIM`
! to remove the trailing blanks.
!
! If `obj` has a surrogate, the routine returns the last message of the
! surrogate.
!
! Returns:
!   ans : CHARACTER - last message, or blanks if there is none
!
! See also: [[exceptionMessage]]

INTERFACE
  MODULE PURE FUNCTION getLastMessage(obj) RESULT(ans)
    CLASS(ExceptionHandler_), INTENT(IN) :: obj
    !! handler to query
    CHARACTER(EXCEPTION_MAX_MESG_LENGTH) :: ans
    !! last message
  END FUNCTION getLastMessage
END INTERFACE

!----------------------------------------------------------------------------
!                                                  setQuietMode@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Turns quiet mode on or off for all exception types
!
! In quiet mode, the handler does not write the message to standard
! error. This routine sets the quiet flag of every type to `ans`.
!
! If `obj` has a surrogate, the routine first copies the state of the
! surrogate into `obj`. Then it sets the flags.
!
! @note
! `EXCEPTION_FATAL_ERROR` has no quiet flag. This routine does not
! silence it.
! @endnote
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/SetQuietMode_test_1.F90)
!
! See also: [[setQuietMode_eCode]], [[setQuietMode_array]],
! [[isQuietMode_all]]

INTERFACE
  MODULE PURE SUBROUTINE setQuietMode_all(obj, ans)
    CLASS(ExceptionHandler_), INTENT(INOUT) :: obj
    !! handler to change
    LOGICAL(LGT), INTENT(IN) :: ans
    !! `.TRUE.` turns quiet mode on, `.FALSE.` turns it off
  END SUBROUTINE setQuietMode_all
END INTERFACE

!----------------------------------------------------------------------------
!                                                  setQuietMode@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Turns quiet mode on or off for one exception type
!
! In quiet mode, the handler does not write the message to standard
! error. This routine sets the quiet flag of type `eCode` to `ans`.
!
! If `eCode` has no quiet flag, the routine changes nothing. This is the
! case for `EXCEPTION_FATAL_ERROR` and for values outside the exception
! types.
!
! If `obj` has a surrogate, the routine first copies the state of the
! surrogate into `obj`. Then it sets the flag.
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/SetQuietMode_test_1.F90)
!
! See also: [[setQuietMode_all]], [[setQuietMode_array]],
! [[isQuietMode_eCode]]

INTERFACE
  MODULE PURE SUBROUTINE setQuietMode_eCode(obj, eCode, ans)
    CLASS(ExceptionHandler_), INTENT(INOUT) :: obj
    !! handler to change
    INTEGER(I4B), INTENT(IN) :: eCode
    !! exception type, for example `EXCEPTION_WARNING`
    LOGICAL(LGT), INTENT(IN) :: ans
    !! `.TRUE.` turns quiet mode on, `.FALSE.` turns it off
  END SUBROUTINE setQuietMode_eCode
END INTERFACE

!----------------------------------------------------------------------------
!                                                  setQuietMode@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Sets the quiet flag of each exception type from an array
!
! In quiet mode, the handler does not write the message to standard
! error. Entry `i` of `ans` sets the quiet flag of exception type `i`.
!
! The array may be shorter or longer than the number of flags. The routine
! reads the first entries that have a flag. The other flags stay the
! same.
!
! If `obj` has a surrogate, the routine first copies the state of the
! surrogate into `obj`. Then it sets the flags.
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/SetQuietMode_test_1.F90)
!
! See also: [[setQuietMode_all]], [[setQuietMode_eCode]]

INTERFACE
  MODULE PURE SUBROUTINE setQuietMode_array(obj, ans)
    CLASS(ExceptionHandler_), INTENT(INOUT) :: obj
    !! handler to change
    LOGICAL(LGT), INTENT(IN) :: ans(:)
    !! new flags, indexed by exception type; at most
    !! `EXCEPTION_SIZE - 1` entries count
  END SUBROUTINE setQuietMode_array
END INTERFACE

!----------------------------------------------------------------------------
!                                                        isQuietMode@Enquire
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Returns true if quiet mode is on for all exception types
!
! The result is `.TRUE.` if every quiet flag is on.
!
! If `obj` has a surrogate, the routine tests the flags of the surrogate.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if all quiet flags are on
!
! See also: [[isQuietMode_eCode]], [[setQuietMode_all]]

INTERFACE
  MODULE PURE FUNCTION isQuietMode_all(obj) RESULT(ans)
    CLASS(ExceptionHandler_), INTENT(IN) :: obj
    !! handler to query
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if quiet mode is on for all types
  END FUNCTION isQuietMode_all
END INTERFACE

!----------------------------------------------------------------------------
!                                                        isQuietMode@Enquire
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Returns true if quiet mode is on for one exception type
!
! If `eCode` has no quiet flag, the result is `.FALSE.`. This is the case
! for `EXCEPTION_FATAL_ERROR` and for values outside the exception types.
!
! If `obj` has a surrogate, the routine tests the flag of the surrogate.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if the quiet flag of `eCode` is on
!
! See also: [[isQuietMode_all]], [[setQuietMode_eCode]]

INTERFACE
  MODULE PURE FUNCTION isQuietMode_eCode(obj, eCode) RESULT(ans)
    CLASS(ExceptionHandler_), INTENT(IN) :: obj
    !! handler to query
    INTEGER(I4B), INTENT(IN) :: eCode
    !! exception type, for example `EXCEPTION_WARNING`
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if quiet mode is on for `eCode`
  END FUNCTION isQuietMode_eCode
END INTERFACE

!----------------------------------------------------------------------------
!                                                       setVerbose@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Turns verbose mode on or off for all exception types
!
! In verbose mode, the handler writes the message to the log file if the
! log file is active. This routine sets the verbose flag of every type to
! `ans`.
!
! If `obj` has a surrogate, the routine first copies the state of the
! surrogate into `obj`. Then it sets the flags.
!
! @note
! `EXCEPTION_FATAL_ERROR` has no verbose flag. This routine does not
! change its behaviour.
! @endnote
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/SetVerboseMode_test_1.F90)
!
! See also: [[setVerboseMode_eCode]], [[setVerboseMode_array]]

INTERFACE
  MODULE PURE SUBROUTINE setVerboseMode_all(obj, ans)
    CLASS(ExceptionHandler_), INTENT(INOUT) :: obj
    !! handler to change
    LOGICAL(LGT), INTENT(IN) :: ans
    !! `.TRUE.` turns verbose mode on, `.FALSE.` turns it off
  END SUBROUTINE setVerboseMode_all
END INTERFACE

!----------------------------------------------------------------------------
!                                                       setVerbose@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Turns verbose mode on or off for one exception type
!
! In verbose mode, the handler writes the message to the log file if the
! log file is active. This routine sets the verbose flag of type `eCode`
! to `ans`.
!
! If `eCode` has no verbose flag, the routine changes nothing. This is the
! case for `EXCEPTION_FATAL_ERROR` and for values outside the exception
! types.
!
! If `obj` has a surrogate, the routine first copies the state of the
! surrogate into `obj`. Then it sets the flag.
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/SetVerboseMode_test_1.F90)
!
! See also: [[setVerboseMode_all]], [[setVerboseMode_array]]

INTERFACE
  MODULE PURE SUBROUTINE setVerboseMode_eCode(obj, eCode, ans)
    CLASS(ExceptionHandler_), INTENT(INOUT) :: obj
    !! handler to change
    INTEGER(I4B), INTENT(IN) :: eCode
    !! exception type, for example `EXCEPTION_WARNING`
    LOGICAL(LGT), INTENT(IN) :: ans
    !! `.TRUE.` turns verbose mode on, `.FALSE.` turns it off
  END SUBROUTINE setVerboseMode_eCode
END INTERFACE

!----------------------------------------------------------------------------
!                                                       setVerbose@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Sets the verbose flag of each exception type from an array
!
! In verbose mode, the handler writes the message to the log file if the
! log file is active. Entry `i` of `ans` sets the verbose flag of
! exception type `i`.
!
! The array may be shorter or longer than the number of flags. The routine
! uses only the first entries that have a flag. The other flags stay the
! same.
!
! If `obj` has a surrogate, the routine first copies the state of the
! surrogate into `obj`. Then it sets the flags.
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/SetVerboseMode_test_1.F90)
!
! See also: [[setVerboseMode_all]], [[setVerboseMode_eCode]]

INTERFACE
  MODULE PURE SUBROUTINE setVerboseMode_array(obj, ans)
    CLASS(ExceptionHandler_), INTENT(INOUT) :: obj
    !! handler to change
    LOGICAL(LGT), INTENT(IN) :: ans(:)
    !! new flags, indexed by exception type; at most
    !! `EXCEPTION_SIZE - 1` entries count
  END SUBROUTINE setVerboseMode_array
END INTERFACE

!----------------------------------------------------------------------------
!                                                     isVerboseMode@Enquire
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Returns true if verbose mode is on for all exception types
!
! The result is `.TRUE.` if every verbose flag is on.
!
! If `obj` has a surrogate, the routine tests the flags of the surrogate.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if all verbose flags are on
!
! See also: [[isVerboseMode_eCode]], [[setVerboseMode_all]]

INTERFACE
  MODULE PURE FUNCTION isVerboseMode_all(obj) RESULT(ans)
    CLASS(ExceptionHandler_), INTENT(IN) :: obj
    !! handler to query
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if verbose mode is on for all types
  END FUNCTION isVerboseMode_all
END INTERFACE

!----------------------------------------------------------------------------
!                                                     isVerboseMode@Enquire
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Returns true if verbose mode is on for one exception type
!
! If `eCode` has no verbose flag, the result is `.FALSE.`. This is the
! case for `EXCEPTION_FATAL_ERROR` and for values outside the exception
! types.
!
! If `obj` has a surrogate, the routine tests the flag of the surrogate.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if the verbose flag of `eCode` is on
!
! See also: [[isVerboseMode_all]], [[setVerboseMode_eCode]]

INTERFACE
  MODULE PURE FUNCTION isVerboseMode_eCode(obj, eCode) RESULT(ans)
    CLASS(ExceptionHandler_), INTENT(IN) :: obj
    !! handler to query
    INTEGER(I4B), INTENT(IN) :: eCode
    !! exception type, for example `EXCEPTION_WARNING`
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if verbose mode is on for `eCode`
  END FUNCTION isVerboseMode_eCode
END INTERFACE

!----------------------------------------------------------------------------
!                                                   setLogFileUnit@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Sets the unit number of the log file
!
! The unit must differ from the units of standard input, standard output
! and standard error, and it must not be -1. A negative unit from
! `OPEN(NEWUNIT=...)` is valid. The routine does not open the file.
! [[checkLogFileOK]] checks the file when you turn the log on.
!
! If the unit is not valid, the routine keeps the old unit. It then raises
! a warning, adds one to the warning counter and stores the message as the
! last message.
!
! If `obj` has a surrogate, the routine first copies the state of the
! surrogate into `obj`. Then it sets the unit.
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/SetLogFileUnit_test_1.F90)
! - [test 2](|classes|ExceptionHandler/examples/SetLogFileUnit_test_2.F90)
!
! See also: [[getLogFileUnit]], [[setLogActive]], [[checkLogFileOK]]
!
! Changes:
!
! - 2026-12-14: negative units are accepted, except -1. Before, the
!   routine refused the units from `OPEN(NEWUNIT=...)`.

INTERFACE
  MODULE RECURSIVE SUBROUTINE setLogFileUnit(obj, unit)
    CLASS(ExceptionHandler_), INTENT(INOUT) :: obj
    !! handler to change
    INTEGER(I4B), INTENT(IN) :: unit
    !! unit number of the log file
  END SUBROUTINE setLogFileUnit
END INTERFACE

!----------------------------------------------------------------------------
!                                                   getLogFileUnit@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Returns the unit number of the log file
!
! If `obj` has a surrogate, the routine returns the unit of the surrogate.
!
! Returns:
!   ans : INTEGER(I4B) - unit number of the log file
!
! See also: [[setLogFileUnit]]

INTERFACE
  MODULE PURE FUNCTION getLogFileUnit(obj) RESULT(ans)
    CLASS(ExceptionHandler_), INTENT(IN) :: obj
    !! handler to query
    INTEGER(I4B) :: ans
    !! unit number of the log file
  END FUNCTION getLogFileUnit
END INTERFACE

!----------------------------------------------------------------------------
!                                                    setLogActive@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Turns the log file on or off
!
! When the log file is active, the handler writes messages to it.
!
! If `isactive` is `.TRUE.`, the routine checks the log file with
! [[checkLogFileOK]]. It turns the log file on only if the check passes.
! The unit must be open, formatted, sequential and open for writing.
! Otherwise the log file stays off.
! If `isactive` is `.FALSE.`, it turns the log file off.
!
! If `obj` has a surrogate, the routine first copies the state of the
! surrogate into `obj`. Then it sets the flag.
!
! @note
! Set the unit with [[setLogFileUnit]] and open the file before you
! turn the log file on.
! @endnote
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/SetLogActive_test_1.F90)
! - [test 2](|classes|ExceptionHandler/examples/SetLogActive_test_2.F90)
!
! See also: [[isLogActive]], [[setLogFileUnit]]
!
! Changes:
!
! - 2026-12-14: the log file stays off when [[checkLogFileOK]] fails.
!   Before, the routine turned it on anyway.

INTERFACE
  MODULE RECURSIVE SUBROUTINE setLogActive(obj, isactive)
    CLASS(ExceptionHandler_), INTENT(INOUT) :: obj
    !! handler to change
    LOGICAL(LGT), INTENT(IN) :: isactive
    !! `.TRUE.` turns the log file on, `.FALSE.` turns it off
  END SUBROUTINE setLogActive
END INTERFACE

!----------------------------------------------------------------------------
!                                                       isLogActive@Enquire
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Returns true if the log file is active
!
! If the log file is on, the routine first checks it with
! [[checkLogFileOK]]. The result is `.FALSE.` if the check fails.
! So the result can differ from the last call to [[setLogActive]].
!
! If `obj` has a surrogate, the routine tests the surrogate.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if the log file is on and usable
!
! See also: [[setLogActive]], [[checkLogFileOK]]

INTERFACE
  MODULE FUNCTION isLogActive(obj) RESULT(ans)
    CLASS(ExceptionHandler_) :: obj
    !! handler to query; the check of the log file can change it
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if the log file is active
  END FUNCTION isLogActive
END INTERFACE

!----------------------------------------------------------------------------
!                                                     checkLogFileOK@Enquire
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Checks that the log file can take messages
!
! The routine turns the log file off. Then it checks four things.
!
! 1. The unit is open.
! 2. The file is formatted.
! 3. The file has sequential access.
! 4. The file is open for writing.
!
! Each failed check raises a debug message. If all checks pass, the
! routine turns the log file on again.
!
! If `obj` has a surrogate, the routine checks the log file of the
! surrogate.
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/CheckLogFileOK_test_1.F90)
!
! See also: [[isLogActive]], [[setLogActive]]

INTERFACE
  MODULE RECURSIVE SUBROUTINE checkLogFileOK(obj)
    CLASS(ExceptionHandler_), INTENT(INOUT) :: obj
    !! handler whose log file is checked
  END SUBROUTINE checkLogFileOK
END INTERFACE

!----------------------------------------------------------------------------
!                                                   setStopOnError@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Chooses whether an error stops the program
!
! If `ans` is `.TRUE.`, the program stops when the handler raises an
! error. If `ans` is `.FALSE.`, the program goes on.
!
! If `obj` has a surrogate, the routine first copies the state of the
! surrogate into `obj`. Then it sets the flag.
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/SetStopOnError_test_1.F90)
!
! See also: [[isStopOnError]]

INTERFACE
  MODULE PURE SUBROUTINE setStopOnError(obj, ans)
    CLASS(ExceptionHandler_), INTENT(INOUT) :: obj
    !! handler to change
    LOGICAL(LGT), INTENT(IN) :: ans
    !! `.TRUE.` makes an error stop the program
  END SUBROUTINE setStopOnError
END INTERFACE

!----------------------------------------------------------------------------
!                                                      isStopOnError@Enquire
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Returns true if an error stops the program
!
! If `obj` has a surrogate, the routine returns the flag of the surrogate.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if an error stops the program
!
! See also: [[setStopOnError]]

INTERFACE
  MODULE PURE FUNCTION isStopOnError(obj) RESULT(ans)
    CLASS(ExceptionHandler_), INTENT(IN) :: obj
    !! handler to query
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if an error stops the program
  END FUNCTION isStopOnError
END INTERFACE

!----------------------------------------------------------------------------
!                                               raiseInformation@raiseMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Raises an INFORMATION exception
!
! This routine reports extra information to the user. It never stops the
! program.
!
! 1. It adds one to the information counter.
! 2. It stores `mesg` as the last message.
! 3. It writes the formatted message to standard error and to the log file.
!
! The log file gets the message only if it is active and verbose mode is
! on for information. If the log file gets the message, standard error does
! not.
!
! If `obj` has a surrogate, the routine updates the surrogate instead.
!
! The routine does not change the quiet flag for information. When the
! log file is off again, information goes to standard error again.
!
! Changes:
!   - 2026-12-22: Several OpenMP threads can call it at the same time,
!     easifem/classes#1801
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/RaiseInformation_test_1.F90)
! - [test 2](|classes|ExceptionHandler/examples/RaiseInformation_test_2.F90)
! - [test 3](|classes|ExceptionHandler/examples/RaiseInformation_test_3.F90)
!   with OpenMP threads
!
! See also: [[raiseWarning]], [[exceptionMessage]]

INTERFACE
  MODULE SUBROUTINE raiseInformation(obj, mesg)
    CLASS(ExceptionHandler_), INTENT(INOUT) :: obj
    !! handler that records the exception
    CHARACTER(*), INTENT(IN) :: mesg
    !! message, in the form `Module::Method-Message`
  END SUBROUTINE raiseInformation
END INTERFACE

!----------------------------------------------------------------------------
!                                                  raiseWarning@raiseMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Raises a WARNING exception
!
! This routine warns the user about a problem. It never stops the program.
!
! 1. It adds one to the warning counter.
! 2. It stores `mesg` as the last message.
! 3. It writes the formatted message to standard error, unless quiet mode
!    is on for warnings.
! 4. It also writes the message to the log file, if the log file is active
!    and verbose mode is on for warnings.
!
! If `obj` has a surrogate, the routine updates the surrogate instead.
!
! Changes:
!   - 2026-12-22: Several OpenMP threads can call it at the same time,
!     easifem/classes#1801
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/RaiseWarning_test_1.F90)
! - [test 2](|classes|ExceptionHandler/examples/RaiseInformation_test_3.F90)
!   with OpenMP threads
!
! See also: [[raiseInformation]], [[raiseError]], [[exceptionMessage]]

INTERFACE
  MODULE SUBROUTINE raiseWarning(obj, mesg)
    CLASS(ExceptionHandler_), INTENT(INOUT) :: obj
    !! handler that records the exception
    CHARACTER(*), INTENT(IN) :: mesg
    !! message, in the form `Module::Method-Message`
  END SUBROUTINE raiseWarning
END INTERFACE

!----------------------------------------------------------------------------
!                                                     raiseDebug@raiseMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Raises a DEBUG exception
!
! This routine reports a message that helps to find a bug. It never stops
! the program.
!
! 1. It adds one to the debug counter.
! 2. It stores `mesg` as the last message.
! 3. It writes the formatted message to standard error, unless quiet mode
!    is on for debug messages.
! 4. It also writes the message to the log file, if the log file is active
!    and verbose mode is on for debug messages.
!
! If `obj` has a surrogate, the routine updates the surrogate instead.
!
! Changes:
!   - 2026-12-22: Several OpenMP threads can call it at the same time,
!     easifem/classes#1801
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/RaiseDebug_test_1.F90)
! - [test 2](|classes|ExceptionHandler/examples/RaiseInformation_test_3.F90)
!   with OpenMP threads
!
! See also: [[raiseInformation]], [[exceptionMessage]]

INTERFACE
  MODULE SUBROUTINE raiseDebug(obj, mesg)
    CLASS(ExceptionHandler_), INTENT(INOUT) :: obj
    !! handler that records the exception
    CHARACTER(*), INTENT(IN) :: mesg
    !! message, in the form `Module::Method-Message`
  END SUBROUTINE raiseDebug
END INTERFACE

!----------------------------------------------------------------------------
!                                                    raiseError@raiseMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Raises an ERROR exception
!
! This routine reports an error. It stops the program if the stop-on-error
! flag is `.TRUE.`, which is the default.
!
! 1. It adds one to the error counter.
! 2. It stores `mesg` as the last message.
! 3. It writes the formatted message to standard error, unless quiet mode
!    is on for errors.
! 4. It also writes the message to the log file, if the log file is active
!    and verbose mode is on for errors.
! 5. It stops the program if the stop-on-error flag is `.TRUE.`.
!
! If `obj` has a surrogate, the routine updates the surrogate and uses
! the flag of the surrogate.
!
! @note
! Call `obj%setStopOnError(.FALSE.)` to let the program go on after an
! error.
! @endnote
!
! Changes:
!   - 2026-12-22: Several OpenMP threads can call it at the same time,
!     easifem/classes#1801
!
! Examples
!
! - [test 1](|classes|ExceptionHandler/examples/RaiseError_test_1.F90)
! - [test 2](|classes|ExceptionHandler/examples/RaiseInformation_test_3.F90)
!   with OpenMP threads
!
! See also: [[raiseFatalError]], [[setStopOnError]], [[exceptionStop]]

INTERFACE
  MODULE SUBROUTINE raiseError(obj, mesg)
    CLASS(ExceptionHandler_), INTENT(INOUT) :: obj
    !! handler that records the exception
    CHARACTER(*), INTENT(IN) :: mesg
    !! message, in the form `Module::Method-Message`
  END SUBROUTINE raiseError
END INTERFACE

!----------------------------------------------------------------------------
!                                               raiseFatalError@raiseMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-04
! summary: Raises a FATAL ERROR exception and stops the program
!
! This routine reports an error that the program cannot recover from.
! It always stops the program.
!
! 1. It adds one to the fatal error counter.
! 2. It stores `mesg` as the last message.
! 3. It writes the formatted message to standard error. Quiet mode has no
!    effect.
! 4. It also writes the message to the log file if the log file is active.
!    Verbose mode has no effect.
! 5. It stops the program, whatever the stop-on-error flag says.
!
! If `obj` has a surrogate, the routine updates the surrogate instead.
!
! Changes:
!   - 2026-12-22: Several OpenMP threads can call it at the same time,
!     easifem/classes#1801
!
! See also: [[raiseError]], [[exceptionStop]]

INTERFACE
  MODULE SUBROUTINE raiseFatalError(obj, mesg)
    CLASS(ExceptionHandler_), INTENT(INOUT) :: obj
    !! handler that records the exception
    CHARACTER(*), INTENT(IN) :: mesg
    !! message, in the form `Module::Method-Message`
  END SUBROUTINE raiseFatalError
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE ExceptionHandler_Class

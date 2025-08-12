      ******************************************************************
      *                                                                *
      * LICENSED MATERIALS - PROPERTY OF IBM                           *
      *                                                                *
      * "RESTRICTED MATERIALS OF IBM"                                  *
      *                                                                *
      * CB12                                                           *
      *                                                                *
      * (C) COPYRIGHT IBM CORP. 2011, 2023 ALL RIGHTS RESERVED         *
      *                                                                *
      * US GOVERNMENT USERS RESTRICTED RIGHTS - USE, DUPLICATION,      *
      * OR DISCLOSURE RESTRICTED BY GSA ADP SCHEDULE                   *
      * CONTRACT WITH IBM CORPORATION                                  *
      *                                                                *
      *                                                                *
      *                    ADD Customer and Update policy logic        *
      *                                                                *
      *   Business logic for adding a new customer & update policy     *
      *                                                                *
      *                                                                *
      *                                                                *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. LGACUS01.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
      *
       DATA DIVISION.

       WORKING-STORAGE SECTION.

      *----------------------------------------------------------------*
      * Common defintions                                              *
      *----------------------------------------------------------------*
      * Run time (debug) infomation for this invocation
       01 WS-HEADER.
          03 WS-EYECATCHER        PIC X(16)
                                               VALUE 'LGACUS01------WS'.
          03 WS-TRANSID           PIC X(4).
          03 WS-TERMID            PIC X(4).
          03 WS-TASKNUM           PIC 9(7).
          03 WS-FILLER            PIC X.
          03 WS-ADDR-DFHCOMMAREA USAGE IS POINTER.
          03 WS-CALEN             PIC S9(4) COMP.

       01 WS-RESP                 PIC S9(8) COMP.
       01 LASTCUSTNUM             PIC S9(8) COMP.
       01 GENACOUNT               PIC X(16)    VALUE 'GENACUSTNUM'.
       01 GENAPOOL                PIC X(8)     VALUE 'GENA'.

      * Variables for time/date processing
       01 WS-ABSTIME              PIC S9(8) COMP
                                               VALUE +0.
       01 WS-TIME                 PIC X(8)     VALUE SPACES.
       01 WS-DATE                 PIC X(10)    VALUE SPACES.

      * Error Message structure
       01 ERROR-MSG.
          03 EM-DATE              PIC X(8)     VALUE SPACES.
          03 FILLER               PIC X        VALUE SPACES.
          03 EM-TIME              PIC X(6)     VALUE SPACES.
          03 FILLER               PIC X(9)     VALUE ' LGACUS01'.
          03 EM-VARIABLE.
             05 FILLER            PIC X(6)     VALUE ' CNUM='.
             05 EM-CUSNUM         PIC X(10)    VALUE SPACES.
             05 FILLER            PIC X(6)     VALUE ' PNUM='.
             05 EM-POLNUM         PIC X(10)    VALUE SPACES.
             05 EM-SQLREQ         PIC X(16)    VALUE SPACES.
             05 FILLER            PIC X(9)     VALUE ' SQLCODE='.
             05 EM-SQLRC          PIC +9(5) USAGE DISPLAY.

       01 CDB2AREA.
          03 D2-REQUEST-ID        PIC X(6).
          03 D2-RETURN-CODE       PIC 9(2).
          03 D2-CUSTOMER-NUM      PIC 9(10).
          03 D2-CUSTSECR-PASS     PIC X(32).
          03 D2-CUSTSECR-COUNT    PIC X(4).
          03 D2-CUSTSECR-STATE    PIC X.
          03 DB2-BROKERID-INT     PIC S9(9) COMP.
          03 DB2-PAYMENT-INT      PIC S9(9) COMP.
          03 DB2-E-TERM-SINT      PIC S9(4) COMP.
          03 D2-CUSTSECR-DATA     PIC X(32445).

       01 CA-ERROR-MSG.
          03 FILLER               PIC X(9)     VALUE 'COMMAREA='.
          03 CA-DATA              PIC X(90)    VALUE SPACES.
      *----------------------------------------------------------------*
       77 LGACDB01                PIC X(8)     VALUE 'LGACDB01'.
       77 LGACDB02                PIC X(8)     VALUE 'LGACDB02'.
       77 LGACVS01                PIC X(8)     VALUE 'LGACVS01'.
       77 LGAC-NCS                PIC X(2)     VALUE 'ON'.
       77 WS-CS-PASSWORD          PIC X(16)    VALUE 'NewPass'.
       77 WS-CS-STATE             PIC X        VALUE 'N'.
       77 WS-CA-COUNT             PIC S9(9) COMP
                                               VALUE 0.
       77 ATRANID                 PIC X(4)     VALUE 'DSC1'.

      *----------------------------------------------------------------*

      *----------------------------------------------------------------*
      * Definitions required for data manipulation                     *
      *----------------------------------------------------------------*
      * Fields to be used to check that commarea is correct length
       01 WS-COMMAREA-LENGTHS.
          03 WS-CA-HEADER-LEN     PIC S9(4) COMP
                                               VALUE +18.
          03 WS-REQUIRED-CA-LEN   PIC S9(4)    VALUE +0.



      *    Include copybook for defintion of customer details length
           COPY LGPOLICY.

      *----------------------------------------------------------------*
      * Definitions required by SQL statement                          *
      *   DB2 datatypes to COBOL equivalents                           *
      *     SMALLINT    :   PIC S9(4) COMP                             *
      *     INTEGER     :   PIC S9(9) COMP                             *
      *     DATE        :   PIC X(10)                                  *
      *     TIMESTAMP   :   PIC X(26)                                  *
      *----------------------------------------------------------------*
      * Host variables for output from DB2 integer types
       01 DB2-OUT-INTEGERS.
          03 DB2-CUSTOMERNUM-INT  PIC S9(9) COMP.
          03 DB2-POLICYNUM-INT    PIC S9(9) COMP
                                               VALUE +0.
       01 ACTION-CODE             PIC X(1)     VALUE '0'.
      *----------------------------------------------------------------*

      *----------------------------------------------------------------*
      *    DB2 CONTROL
      *----------------------------------------------------------------*
      * SQLCA DB2 communications area
           EXEC SQL
               INCLUDE SQLCA
           END-EXEC.

      *----------------------------------------------------------------*

      ******************************************************************
      *    L I N K A G E     S E C T I O N
      ******************************************************************
       LINKAGE SECTION.

       01 DFHCOMMAREA.
        COPY LGCMAREA.


      ******************************************************************
      *    P R O C E D U R E S
      ******************************************************************
       PROCEDURE DIVISION.

      *----------------------------------------------------------------*
       MAINLINE SECTION.

           PERFORM INIT-CICS-VARIABLES.

           PERFORM CHECK-INPUTS.


           EVALUATE TRUE
           WHEN ACTION-CODE = '1'
      * Call routine to Insert row in DB2 Customer table
                MOVE '01ICUST' TO CA-REQUEST-ID
                PERFORM ONBOARD-CUSTOMER

           WHEN ACTION-CODE = '2'
      * Call routine to offer a policy to a given customer
                MOVE '02OCUSTP' TO CA-REQUEST-ID
                PERFORM OFFER-CUSTOMER

           WHEN ACTION-CODE = '3'
      * Call routine to transfer customer and its policy
                MOVE '02UCUSTP' TO CA-REQUEST-ID
                PERFORM TRANSFER-CUSTOMER

           WHEN ACTION-CODE = '4'
      * Call routine to delete customer and remove its policy
                MOVE '02DCUSTP' TO CA-REQUEST-ID
                PERFORM DELETE-CUSTOMER

           END-EVALUATE.

           EXEC CICS RETURN
                END-EXEC.

           EXIT.


      *----------------------------------------------------------------*

      *----------------------------------------------------------------*
      * Common init code                                               *
      *----------------------------------------------------------------*
       
       CHECK-INPUTS.
      * initialize working storage variables
           INITIALIZE WS-HEADER.
     
      *----------------------------------------------------------------*

      *----------------------------------------------------------------*
      * Process incoming commarea                                      *
      *----------------------------------------------------------------*
      * If NO commarea received issue an ABEND
           IF WS-CALEN IS EQUAL TO ZERO
              MOVE ' NO COMMAREA RECEIVED' TO EM-VARIABLE
              PERFORM WRITE-ERROR-MESSAGE
              EXEC CICS ABEND ABCODE('LGCA') NODUMP
                   END-EXEC
           END-IF

      * initialize commarea return code to zero
           MOVE '00' TO CA-RETURN-CODE
           MOVE '00' TO CA-NUM-POLICIES
           SET WS-ADDR-DFHCOMMAREA TO ADDRESS OF DFHCOMMAREA.

      * check commarea length
           ADD WS-CA-HEADER-LEN TO WS-REQUIRED-CA-LEN
           ADD WS-CUSTOMER-LEN TO WS-REQUIRED-CA-LEN

      * if less set error return code and return to caller
           IF WS-CALEN IS LESS THAN WS-REQUIRED-CA-LEN
              MOVE '98' TO CA-RETURN-CODE
              EXEC CICS RETURN
                   END-EXEC
           END-IF

           EXIT.

       INIT-CICS-VARIABLES.
      * set up general variable
           MOVE EIBTRNID TO WS-TRANSID.
           MOVE EIBTRMID TO WS-TERMID.
           MOVE EIBTASKN TO WS-TASKNUM.
           MOVE EIBCALEN TO WS-CALEN.      

           EXIT.


      *----------------------------------------------------------------*
      * Logic add a customer in the DB                                 *
      *----------------------------------------------------------------*
       ONBOARD-CUSTOMER.

      * initialize DB2 host variables
           INITIALIZE DB2-OUT-INTEGERS.

      * Call routine to Insert row in Customer table                   *
           PERFORM OBTAIN-CUSTOMER-NUMBER.
           PERFORM INSERT-CUSTOMER.

           EXEC CICS LINK Program(LGACVS01)
                COMMAREA(DFHCOMMAREA)
                LENGTH(225)
                END-EXEC.

           MOVE DB2-CUSTOMERNUM-INT TO D2-CUSTOMER-NUM.
           MOVE '02ACUS' TO D2-REQUEST-ID.
           MOVE '0000' TO D2-CUSTSECR-COUNT.
           MOVE 'N' TO D2-CUSTSECR-STATE.

           EXEC CICS LINK Program(LGACDB02)
                COMMAREA(CDB2AREA)
                LENGTH(32500)
                END-EXEC.

           IF CA-RETURN-CODE NOT EQUAL 0
              EXEC CICS RETURN
                   END-EXEC
           END-IF


           EXIT.


      *----------------------------------------------------------------*


       OBTAIN-CUSTOMER-NUMBER.

           EXEC CICS GET COUNTER(GENACOUNT)
                POOL(GENAPOOL)
                Value(LASTCUSTNUM)
                RESP(WS-RESP)
                END-EXEC.
           IF WS-RESP NOT = DFHRESP(NORMAL)
              MOVE 'NO' TO LGAC-NCS
              INITIALIZE DB2-CUSTOMERNUM-INT
           ELSE
              MOVE LASTCUSTNUM TO DB2-CUSTOMERNUM-INT
           END-IF.
           EXIT.

      *================================================================*
       INSERT-CUSTOMER.
      *================================================================*
      * Insert row into Customer table based on customer number        *
      *================================================================*
           MOVE ' INSERT CUSTOMER' TO EM-SQLREQ
      *================================================================*
           IF LGAC-NCS = 'ON'
             EXEC SQL
               INSERT INTO CUSTOMER
                         (CUSTOMERNUMBER,
                           FIRSTNAME,
                           LASTNAME,
                           DATEOFBIRTH,
                           HOUSENAME,
                           HOUSENUMBER,
                           POSTCODE,
                           PHONEMOBILE,
                           PHONEHOME,
                           EMAILADDRESS)
                  VALUES(:DB2-CUSTOMERNUM-INT,
                           :CA-FIRST-NAME,
                           :CA-LAST-NAME,
                           :CA-DOB,
                           :CA-HOUSE-NAME,
                           :CA-HOUSE-NUM,
                           :CA-POSTCODE,
                           :CA-PHONE-MOBILE,
                           :CA-PHONE-HOME,
                           :CA-EMAIL-ADDRESS)
             END-EXEC
              IF SQLCODE NOT EQUAL 0
                 MOVE '90' TO CA-RETURN-CODE
                 PERFORM WRITE-ERROR-MESSAGE
                 EXEC CICS RETURN
                      END-EXEC
              END-IF
           ELSE
             EXEC SQL
               INSERT INTO CUSTOMER
                         (CUSTOMERNUMBER,
                           FIRSTNAME,
                           LASTNAME,
                           DATEOFBIRTH,
                           HOUSENAME,
                           HOUSENUMBER,
                           POSTCODE,
                           PHONEMOBILE,
                           PHONEHOME,
                           EMAILADDRESS)
                  VALUES(DEFAULT,
                           :CA-FIRST-NAME,
                           :CA-LAST-NAME,
                           :CA-DOB,
                           :CA-HOUSE-NAME,
                           :CA-HOUSE-NUM,
                           :CA-POSTCODE,
                           :CA-PHONE-MOBILE,
                           :CA-PHONE-HOME,
                           :CA-EMAIL-ADDRESS)
             END-EXEC
              IF SQLCODE NOT EQUAL 0
                 MOVE '90' TO CA-RETURN-CODE
                 PERFORM WRITE-ERROR-MESSAGE
                 EXEC CICS RETURN
                      END-EXEC
              END-IF
      *    get value of assigned customer number
               EXEC SQL
                 SET :DB2-CUSTOMERNUM-INT = IDENTITY_VAL_LOCAL()
               END-EXEC
           END-IF.

           MOVE DB2-CUSTOMERNUM-INT TO CA-CUSTOMER-NUM.

           EXIT.
      *================================================================*

       TRANSFER-CUSTOMER.


           IF CA-REQUEST-ID NOT = '01ACLM'
              PERFORM TRANSFER-CUSTOMER-POLICY
           END-IF

           EXIT.
      *================================================================*

       DELETE-CUSTOMER.

           IF CA-REQUEST-ID NOT = '01ACLM'
              PERFORM DELETE-CUSTOMER-POLICY
           END-IF

           EXIT.
      *================================================================*

       OFFER-CUSTOMER.
           IF CA-REQUEST-ID NOT = '01ACLM'
              PERFORM INSERT-CUSTOMER-POLICY
           END-IF

           EXIT.

      *================================================================*
       INSERT-CUSTOMER-POLICY.

      *    Move numeric fields to integer format
           MOVE CA-BROKERID TO DB2-BROKERID-INT
           MOVE CA-PAYMENT TO DB2-PAYMENT-INT

           MOVE ' INSERT POLICY' TO EM-SQLREQ
           EXEC SQL
             INSERT INTO POLICY
                       (POLICYNUMBER,
                         CUSTOMERNUMBER,
                         ISSUEDATE,
                         EXPIRYDATE,
                         POLICYTYPE,
                         LASTCHANGED,
                         BROKERID,
                         BROKERSREFERENCE,
                         PAYMENT)
                VALUES(DEFAULT,
                         :DB2-CUSTOMERNUM-INT,
                         :CA-ISSUE-DATE,
                         :CA-EXPIRY-DATE,
                         :DB2-POLICYTYPE,
                         CURRENT TIMESTAMP,
                         :DB2-BROKERID-INT,
                         :CA-BROKERSREF,
                         :DB2-PAYMENT-INT)
           END-EXEC

           EVALUATE SQLCODE

           WHEN 0
                MOVE '00' TO CA-RETURN-CODE

           WHEN -530
                MOVE '70' TO CA-RETURN-CODE
                PERFORM WRITE-ERROR-MESSAGE
                EXEC CICS RETURN
                     END-EXEC

           WHEN OTHER
                MOVE '90' TO CA-RETURN-CODE
                PERFORM WRITE-ERROR-MESSAGE
                EXEC CICS RETURN
                     END-EXEC

           END-EVALUATE.

      *    get value of assigned policy number
           EXEC SQL
             SET :DB2-POLICYNUM-INT = IDENTITY_VAL_LOCAL()
           END-EXEC
           MOVE DB2-POLICYNUM-INT TO CA-POLICY-NUM
      *    and save in error msg field incase required
           MOVE CA-POLICY-NUM TO EM-POLNUM

      *    get value of assigned Timestamp
           EXEC SQL
             SELECT LASTCHANGED
               INTO :CA-LASTCHANGED
               FROM POLICY
               WHERE POLICYNUMBER = :DB2-POLICYNUM-INT
           END-EXEC.
           EXIT.


      *================================================================*
      *  Issue INSERT on Policy table using values passed in commarea  *
      * set the timestamp and allow DB2 to allocate a policy number.   *
      *================================================================*
       TRANSFER-CUSTOMER-POLICY.

      *    Move numeric fields to integer format
           MOVE CA-BROKERID TO DB2-BROKERID-INT
           MOVE CA-PAYMENT TO DB2-PAYMENT-INT

           MOVE ' INSERT POLICY' TO EM-SQLREQ
           EXEC SQL
             INSERT INTO POLICY
                       (POLICYNUMBER,
                         CUSTOMERNUMBER,
                         ISSUEDATE,
                         EXPIRYDATE,
                         POLICYTYPE,
                         LASTCHANGED,
                         BROKERID,
                         BROKERSREFERENCE,
                         PAYMENT)
                VALUES(DEFAULT,
                         :DB2-CUSTOMERNUM-INT,
                         :CA-ISSUE-DATE,
                         :CA-EXPIRY-DATE,
                         :DB2-POLICYTYPE,
                         CURRENT TIMESTAMP,
                         :DB2-BROKERID-INT,
                         :CA-BROKERSREF,
                         :DB2-PAYMENT-INT)
           END-EXEC

           EVALUATE SQLCODE

           WHEN 0
                MOVE '00' TO CA-RETURN-CODE

           WHEN -530
                MOVE '70' TO CA-RETURN-CODE
                PERFORM WRITE-ERROR-MESSAGE
                EXEC CICS RETURN
                     END-EXEC

           WHEN OTHER
                MOVE '90' TO CA-RETURN-CODE
                PERFORM WRITE-ERROR-MESSAGE
                EXEC CICS RETURN
                     END-EXEC

           END-EVALUATE.

      *    get value of assigned policy number
           EXEC SQL
             SET :DB2-POLICYNUM-INT = IDENTITY_VAL_LOCAL()
           END-EXEC
           MOVE DB2-POLICYNUM-INT TO CA-POLICY-NUM
      *    and save in error msg field incase required
           MOVE CA-POLICY-NUM TO EM-POLNUM

      *    get value of assigned Timestamp
           EXEC SQL
             SELECT LASTCHANGED
               INTO :CA-LASTCHANGED
               FROM POLICY
               WHERE POLICYNUMBER = :DB2-POLICYNUM-INT
           END-EXEC.
           EXIT.


      *================================================================*
      * Delete appropriate row from policy table                       *
      *  because of FOREIGN KEY definitions the delete should be       *
      *  propagated to the appropriate 'policy type' table             *
      *================================================================*
       DELETE-CUSTOMER-POLICY.

           MOVE ' DELETE POLICY  ' TO EM-SQLREQ
           EXEC SQL
             DELETE
               FROM POLICY
               WHERE (CUSTOMERNUMBER = :DB2-CUSTOMERNUM-INT AND
                       POLICYNUMBER = :DB2-POLICYNUM-INT)
           END-EXEC

      *    Treat SQLCODE 0 and SQLCODE 100 (record not found) as
      *    successful - end result is record does not exist
           IF SQLCODE NOT EQUAL 0 THEN
              MOVE '90' TO CA-RETURN-CODE
              PERFORM WRITE-ERROR-MESSAGE
              EXEC CICS RETURN
                   END-EXEC
           END-IF.

           EXIT.
      *================================================================*
      * Procedure to write error message to Queues                     *
      *   message will include Date, Time, Program Name, Customer      *
      *   Number, Policy Number and SQLCODE.                           *
      *================================================================*
       WRITE-ERROR-MESSAGE.
      * Save SQLCODE in message
      * Obtain and format current time and date
           EXEC CICS ASKTIME ABSTIME(WS-ABSTIME)
                END-EXEC
           EXEC CICS FORMATTIME ABSTIME(WS-ABSTIME)
                MMDDYYYY(WS-DATE)
                TIME(WS-TIME)
                END-EXEC
           MOVE WS-DATE TO EM-DATE
           MOVE WS-TIME TO EM-TIME
      * Write output message to TDQ
           EXEC CICS LINK PROGRAM('LGSTSQ')
                COMMAREA(ERROR-MSG)
                LENGTH(LENGTH OF ERROR-MSG)
                END-EXEC.
      * Write 90 bytes or as much as we have of commarea to TDQ
           IF EIBCALEN > 0 THEN
              IF EIBCALEN < 91 THEN
                 MOVE DFHCOMMAREA(1:EIBCALEN) TO CA-DATA
                 EXEC CICS LINK PROGRAM('LGSTSQ')
                      COMMAREA(CA-ERROR-MSG)
                      LENGTH(LENGTH OF CA-ERROR-MSG)
                      END-EXEC
              ELSE
                 MOVE DFHCOMMAREA(1:90) TO CA-DATA
                 EXEC CICS LINK PROGRAM('LGSTSQ')
                      COMMAREA(CA-ERROR-MSG)
                      LENGTH(LENGTH OF CA-ERROR-MSG)
                      END-EXEC
              END-IF
           END-IF.
           EXIT.
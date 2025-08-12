           EXEC SQL DECLARE CUSTOMER TABLE                                      
           ( CUSTOMERNUMBER                 INTEGER NOT NULL,                   
             FIRSTNAME                      CHAR(10),                           
             LASTNAME                       CHAR(20),                           
             DATEOFBIRTH                    DATE,                               
             HOUSENAME                      CHAR(20),                           
             HOUSENUMBER                    CHAR(4),                            
             POSTCODE                       CHAR(8),                            
             PHONEHOME                      Char(20),                           
             PHONEMOBILE                    Char(20),                           
             EMAILADDRESS                   Char(100)                           
           ) END-EXEC.  
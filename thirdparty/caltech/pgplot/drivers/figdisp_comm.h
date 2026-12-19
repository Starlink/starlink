/* Client side of the communication with the figdisp display server */

#ifndef FIGDISP_COMM_H
#define FIGDISP_COMM_H

void figdisp_sendcommand( short *buffer, int len );
short *figdisp_getresponse( int *len );
void figdisp_closecomm( void );
int figdisp_opencomm( int maxbuf, int dev );
int figdisp_maxbuflen( void );

#endif /* FIGDISP_COMM_H */

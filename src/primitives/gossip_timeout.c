// SPDX-License-Identifier: LGPL-2.1-only
// Copyright (C) 2004-2026 ECCC
 
#include <rmn/gossip.h>


//! \file gossip_timeout.c Gossip timeout counter functions

static int timeout = 0;
static int baseTimeout = 20;
static int pingInterval = 15;

void reset_timeout_counter(void) {
    timeout = baseTimeout;
}


void increment_timeout_counter(void) {
    timeout++;
}


void decrement_timeout_counter(void) {
    timeout--;
}


int set_timeout_counter(int timeout_value) {
    timeout = timeout_value;
    baseTimeout = timeout_value;
    return timeout;
}


int get_timeout_counter(void) {
    return timeout;
}


int get_ping_interval(void) {
    return pingInterval;
}


void set_ping_interval(int ping_interval) {
    pingInterval = ping_interval;
}

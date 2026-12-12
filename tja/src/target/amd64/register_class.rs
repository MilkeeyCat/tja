use crate::mir;
use std::fmt;

#[derive(Clone, Copy, PartialEq)]
pub(crate) struct RegisterClass(u8);

include!(concat!(env!("OUT_DIR"), "/amd64/register_class.rs"));

impl mir::RegisterClass for RegisterClass {}

The RPC server and the byte stream are plain derived types.
A server stores its call and free procedures in c_funptr components, and a byte stream stores send, receive, poll, and close the same way.
`rpc_byte_stream_init` and `rpc_stream_bind` set up that stream.

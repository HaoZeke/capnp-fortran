A generated server is a concrete type with a c_funptr slot for each method.
The root server holds rpc_server_t, and a child extends that concrete server.
A capability setter takes the declared client type, so a child client is passed as that parent component.

# developer documentation

## connection lifecycle

- the actual protocol is best explained by the [official documentation](https://minecraft.wiki/w/Java_Edition_protocol/FAQ), but in short a single connection (i.e. a player connecting to the server) switches between multiple states: `Handshaking`, `Login`, `Configuration`, `Play`, etc
- the packets are split by states in e.g. `src/Packet/Login.hs`
- we abstract over packets with the `Send` and `Receive` type classes:

### adding a packet

1. first determine if the packet is inbound (client to server) or outbound (server to client)
2. for inbound packets, add a new variant inside the `Receive` instance for the packet state. e.g to add a `Status` packet we would modify the `instance Receive Status` in `src/Packet/Handshake.hs`
3. for outbound packets, add a new _data type_ in the same status based file. note that the `Play` state is split into smaller files e.g. for chat, movement, etc. for example 
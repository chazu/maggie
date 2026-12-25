package vm

import (
	"crypto/ed25519"
	"crypto/rand"
	"crypto/tls"
	"crypto/x509"
	"encoding/hex"
	"errors"
	"fmt"
	"math/big"
	"os"
	"path/filepath"
	"time"
)

// NodeID is a node's public Ed25519 key.
type NodeID [ed25519.PublicKeySize]byte

func (id NodeID) String() string { return hex.EncodeToString(id[:]) }

// ParseNodeID reads what NodeID.String writes.
func ParseNodeID(s string) (id NodeID, err error) {
	b, err := hex.DecodeString(s)
	if err != nil || len(b) != len(id) {
		return id, fmt.Errorf("a node's id is %d hexadecimal digits, not %q", 2*len(id), s)
	}
	copy(id[:], b)
	return id, nil
}

// NodePermissions says what another node may do here. A node that may do
// nothing in particular may still connect, and use the references it is given.
type NodePermissions struct {
	Message bool // send messages to processes that are registered by name
	Spawn   bool // run code, in the sandbox
}

// NodeConfig says who this node is, and whom it deals with.
type NodeConfig struct {
	Key   ed25519.PrivateKey
	Trust map[NodeID]NodePermissions
}

// ID answers the id that goes with the key.
func (c *NodeConfig) ID() NodeID { return NodeID(c.Key.Public().(ed25519.PublicKey)) }

// certificate wraps the key for TLS, which needs one. Nobody reads anything
// but the key in it.
func (c *NodeConfig) certificate() (tls.Certificate, error) {
	template := &x509.Certificate{
		SerialNumber: big.NewInt(1),
		NotBefore:    time.Unix(0, 0),
		NotAfter:     time.Date(9999, 1, 1, 0, 0, 0, 0, time.UTC),
	}
	der, err := x509.CreateCertificate(rand.Reader, template, template, c.Key.Public(), c.Key)
	return tls.Certificate{Certificate: [][]byte{der}, PrivateKey: c.Key}, err
}

// tlsConfig is for either end of a connection. It accepts any peer: TLS makes
// sure that the peer has the key in its certificate, and the handshake of the
// nodes looks the key up among those this node trusts.
func (c *NodeConfig) tlsConfig() (*tls.Config, error) {
	cert, err := c.certificate()
	if err != nil {
		return nil, err
	}
	return &tls.Config{
		Certificates:           []tls.Certificate{cert},
		MinVersion:             tls.VersionTLS13,
		NextProtos:             []string{"maggie"},
		ClientAuth:             tls.RequireAnyClientCert,
		InsecureSkipVerify:     true, // no authority vouches for a node: its key is its identity
		SessionTicketsDisabled: true,
	}, nil
}

// peerID answers the id that the other end of a connection has proved to have.
func peerID(state tls.ConnectionState) (NodeID, error) {
	if len(state.PeerCertificates) == 1 {
		if key, ok := state.PeerCertificates[0].PublicKey.(ed25519.PublicKey); ok {
			return NodeID(key), nil
		}
	}
	return NodeID{}, errors.New("the other end is not a node")
}

// LoadOrCreateNodeKey reads the key in dir, and makes one if there is none.
func LoadOrCreateNodeKey(dir string) (ed25519.PrivateKey, error) {
	path := filepath.Join(dir, "node.key")
	data, err := os.ReadFile(path)
	if err == nil {
		return parseNodeKey(path, data)
	}
	if !os.IsNotExist(err) {
		return nil, err
	}
	_, key, err := ed25519.GenerateKey(rand.Reader)
	if err != nil {
		return nil, err
	}
	if err := os.MkdirAll(dir, 0o700); err != nil {
		return nil, err
	}
	// Two processes may do this at once. Linking a complete file into place
	// makes the first one win, and the other use the winner's key.
	tmp, err := os.CreateTemp(dir, ".node.key-*")
	if err != nil {
		return nil, err
	}
	defer os.Remove(tmp.Name())
	_, err = tmp.Write(append(key.Seed(), key.Public().(ed25519.PublicKey)...))
	if err := errors.Join(err, tmp.Close()); err != nil {
		return nil, err
	}
	if err := os.Link(tmp.Name(), path); err != nil && !os.IsExist(err) {
		return nil, err
	}
	if data, err = os.ReadFile(path); err != nil {
		return nil, err
	}
	return parseNodeKey(path, data)
}

// parseNodeKey reads a key file: the seed, then the public key.
func parseNodeKey(path string, data []byte) (ed25519.PrivateKey, error) {
	if len(data) == ed25519.SeedSize+ed25519.PublicKeySize {
		key := ed25519.NewKeyFromSeed(data[:ed25519.SeedSize])
		if key.Public().(ed25519.PublicKey).Equal(ed25519.PublicKey(data[ed25519.SeedSize:])) {
			return key, nil
		}
	}
	return nil, fmt.Errorf("%s is damaged", path)
}

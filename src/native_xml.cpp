// Native CSV-to-XML writer for GCAM's ModelInterface header format.
//
// A C++ port of ModelInterface's csvconv package (JGCRI/modelinterface, ModelInterface/ModelGUI2/csvconv:
// CSVToXMLMain, DOMTreeBuilder, Headers, Header, HeaderEntity), which gcamdata runs as CSVToXML.jar. It reads the
// same input file and header file and writes the same XML, byte for byte, as the jar on OpenJDK 17 (pretty-print
// on). The behaviour of the Java code is kept, including its quirks; comments name the Java method each part
// follows. One thing differs on purpose: finding an existing child element uses a hash index instead of a scan of
// all children (DOMTreeBuilder.compare); it returns the same element, the first match in document order, and falls
// back to the scan where an index could give a different answer (tag equivalence, or a child with an empty
// attribute value).
//
// Built two ways: inside the R package (minaj_native_xml, called with .Call) and, with -DNATIVE_XML_MAIN, as a
// command-line program taking the same three arguments as CSVToXMLMain: input file, header file, output file.

#include <algorithm>
#include <cstdio>
#include <cstring>
#include <deque>
#include <map>
#include <memory>
#include <regex>
#include <set>
#include <stdexcept>
#include <string>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <vector>

namespace nativexml {

typedef std::vector<std::string> Strings;

// ---- Java string helpers ---------------------------------------------------------------------------------------

// String.trim(): removes leading and trailing characters <= ' '.
static std::string jtrim(const std::string& s) {
    size_t b = 0, e = s.size();
    while (b < e && (unsigned char)s[b] <= ' ') ++b;
    while (e > b && (unsigned char)s[e - 1] <= ' ') --e;
    return s.substr(b, e - b);
}

// String.split(c) for a single non-regex character: trailing empty strings are removed.
static Strings jsplit(const std::string& s, char c) {
    Strings out;
    size_t start = 0;
    for (size_t i = 0; i <= s.size(); ++i) {
        if (i == s.size() || s[i] == c) { out.push_back(s.substr(start, i - start)); start = i + 1; }
    }
    while (!out.empty() && out.back().empty()) out.pop_back();
    if (out.empty() && s.empty()) out.push_back("");  // "".split(",") is [""]
    return out;
}

// StringTokenizer(s, ","): the maximal runs of non-comma characters (empty fields are skipped).
static Strings jtokens(const std::string& s) {
    Strings out;
    size_t i = 0, n = s.size();
    while (i < n) {
        while (i < n && s[i] == ',') ++i;
        if (i >= n) break;
        size_t j = i;
        while (j < n && s[j] != ',') ++j;
        out.push_back(s.substr(i, j - i));
        i = j;
    }
    return out;
}

static bool starts_with(const std::string& s, const char* p) { return s.compare(0, std::strlen(p), p) == 0; }
static bool contains(const std::string& s, const char* p) { return s.find(p) != std::string::npos; }

// BufferedReader.readLine(): lines end at \n, \r or \r\n.
class LineReader {
public:
    explicit LineReader(const std::string& path) : f_(std::fopen(path.c_str(), "rb")), buf_(1 << 20) {
        if (!f_) throw std::runtime_error("java.io.FileNotFoundException: " + path + " (No such file or directory)");
    }
    ~LineReader() { if (f_) std::fclose(f_); }
    LineReader(const LineReader&) = delete;
    LineReader& operator=(const LineReader&) = delete;
    bool read(std::string& line) {
        line.clear();
        bool any = false;
        while (true) {
            if (pos_ == len_ && !fill()) return any;
            any = true;
            const char* b = buf_.data() + pos_;
            const char* e = buf_.data() + len_;
            const char* p = b;
            while (p < e && *p != '\n' && *p != '\r') ++p;
            line.append(b, p - b);
            pos_ += p - b;
            if (p == e) continue;
            ++pos_;
            if (*p == '\r') { if (pos_ == len_) fill(); if (pos_ < len_ && buf_[pos_] == '\n') ++pos_; }
            return true;
        }
    }
private:
    std::FILE* f_;
    std::vector<char> buf_;
    size_t pos_ = 0, len_ = 0;
    bool fill() { len_ = std::fread(buf_.data(), 1, buf_.size(), f_); pos_ = 0; return len_ > 0; }
};

// ---- Headers (HeaderEntity, Header, Headers) -------------------------------------------------------------------

// Tag and attribute names are interned: a name is a pointer, equal names are the same pointer.
typedef const std::string* Name;
static Name intern(const std::string& s) {
    static std::unordered_set<std::string> pool;
    return &*pool.insert(s).first;
}

struct AttrSpec { Name name; bool fixed; std::string value; };  // a fixed value, or (fixed false) the column's value

struct Entity {                       // HeaderEntity
    Name name;
    std::vector<AttrSpec> attrs;      // sorted by name; Java keeps them in a map
    bool readData = false, readAttr = false, hasSpecificAttrVal = false;

    explicit Entity(std::string s) {
        if (starts_with(s, "@")) s = s.substr(1);
        if (starts_with(s, "+")) { readData = true; s = s.substr(1); }
        std::map<std::string, std::pair<bool, std::string> > m;
        if (starts_with(s, "{")) {
            size_t close = s.find('}');
            if (close == std::string::npos) throw std::runtime_error("java.lang.StringIndexOutOfBoundsException");
            Strings parts = jsplit(s.substr(1, close - 1), ';');
            s = s.substr(close + 1);
            for (const std::string& a : parts) {
                size_t eq = a.find('=');
                if (eq == std::string::npos) { readData = false; readAttr = true; m[jtrim(a)] = std::make_pair(false, std::string()); }
                else { hasSpecificAttrVal = true; m[jtrim(a.substr(0, eq))] = std::make_pair(true, a.substr(eq + 1)); }
            }
        }
        for (auto& a : m) attrs.push_back(AttrSpec{intern(a.first), a.second.first, a.second.second});
        name = intern(jtrim(s));
    }
    bool willRead() const { return readData || readAttr; }
    bool sameAttrNames(const Entity& o) const {
        if (attrs.size() != o.attrs.size()) return false;
        for (size_t i = 0; i < attrs.size(); ++i) if (attrs[i].name != o.attrs[i].name) return false;
        return true;
    }
    bool operator==(const Entity& o) const {
        if (name != o.name || attrs.size() != o.attrs.size() || readData != o.readData || readAttr != o.readAttr ||
            hasSpecificAttrVal != o.hasSpecificAttrVal) return false;
        for (size_t i = 0; i < attrs.size(); ++i)
            if (attrs[i].name != o.attrs[i].name || attrs[i].fixed != o.attrs[i].fixed || attrs[i].value != o.attrs[i].value) return false;
        return true;
    }
};

struct Header {                       // Header
    std::unique_ptr<Entity> gp, parent, child;
    bool gpPathOnly = false;
    int pos;
    Header(const std::string& s, int p) : pos(p) {
        Strings parts = jsplit(s, '/');
        if (parts.size() == 1) child.reset(new Entity(parts[0]));
        else if (parts.size() == 2) { gpPathOnly = starts_with(parts[0], "@"); parent.reset(new Entity(parts[0])); child.reset(new Entity(parts[1])); }
        else if (parts.size() == 4) { gp.reset(new Entity(parts[0])); parent.reset(new Entity(parts[2])); child.reset(new Entity(parts[3])); }
        else throw std::runtime_error("java.lang.Exception: Invalid header: " + s);
    }
    bool isRoot() const { return !parent; }
    bool specifiesParent() const { return gp || parent->hasSpecificAttrVal; }
    int readColumn() const { return child->willRead() ? pos : -1; }
};

struct Headers {                      // Headers, with the per-header lists DOMTreeBuilder recomputes for every row
    std::vector<std::unique_ptr<Header> > h;
    int root = -1;
    std::vector<std::vector<int> > children;              // getChildHeaders
    std::vector<std::vector<std::vector<int> > > tuples;  // getMultiHeaderList (groups of headers making one node)
    std::vector<std::vector<int> > tupleSizes;            // per parent header: the size of each group
    std::vector<std::vector<std::vector<int> > > groupsOf;  // per parent header, per child: the groups holding it, in order

    explicit Headers(const std::string& s) {
        Strings parts = jsplit(s, ',');
        for (size_t i = 0; i < parts.size(); ++i) h.emplace_back(new Header(parts[i], (int)i));
        for (size_t i = 0; i < h.size() && root < 0; ++i) if (h[i]->isRoot()) root = (int)i;
        if (root < 0) throw std::runtime_error("java.lang.Exception: Invalid set of headers: Missing root header");
        children.resize(h.size()); tuples.resize(h.size()); tupleSizes.resize(h.size()); groupsOf.resize(h.size());
        for (size_t p = 0; p < h.size(); ++p) {
            for (size_t c = 0; c < h.size(); ++c)
                if (!h[c]->isRoot() && h[c]->parent->name == h[p]->child->name) children[p].push_back((int)c);
            tuples[p] = multiList(children[p]);
            for (auto& t : tuples[p]) tupleSizes[p].push_back((int)t.size());
            for (int c : children[p]) {
                std::vector<int> gs;
                for (size_t g = 0; g < tuples[p].size(); ++g)
                    if (std::find(tuples[p][g].begin(), tuples[p][g].end(), c) != tuples[p][g].end()) gs.push_back((int)g);
                groupsOf[p].push_back(gs);
            }
        }
    }

    // DOMTreeBuilder.getMultiHeaderList, step for step.
    std::vector<std::vector<int> > multiList(const std::vector<int>& kids) const {
        std::vector<std::vector<std::vector<int> > > sortList;
        for (int c : kids) {
            const Header& ch = *h[c];
            bool found = false;
            for (auto& group : sortList) {
                if (found) break;
                const Header& ch2 = *h[group[0][0]];
                bool sameGP = (!ch.gp && !ch2.gp) || (ch.gp && *ch.gp == (ch2.gp ? *ch2.gp : Entity("")) && ch2.gp);
                if (sameGP && *ch.parent == *ch2.parent && ch.child->name == ch2.child->name) {
                    for (auto& attrList : group) {
                        if (found) break;
                        if (ch.child->sameAttrNames(*h[attrList[0]]->child)) { attrList.push_back(c); found = true; }
                    }
                    if (!found) { group.push_back(std::vector<int>(1, c)); found = true; }
                }
            }
            if (!found) sortList.push_back(std::vector<std::vector<int> >(1, std::vector<int>(1, c)));
        }
        std::vector<std::vector<int> > out;
        for (auto& group : sortList) {
            std::vector<std::vector<int> > temp;
            for (auto& attrList : group) {
                size_t origSize = temp.size();
                for (size_t i = 0; i < origSize || temp.size() == 0; ++i) {
                    bool base = temp.size() == 0;
                    for (size_t j = 0; j < attrList.size(); ++j) {
                        int c = attrList[j];
                        if (!base) {
                            if (j != attrList.size() - 1) { std::vector<int> t = temp[i]; t.push_back(c); temp.push_back(t); }
                            else temp[i].push_back(c);
                        } else {
                            temp.push_back(std::vector<int>(1, c));
                        }
                    }
                    if (base) break;  // Java: temp is no longer empty and origSize is 0, so the loop ends
                }
            }
            for (auto& t : temp) out.push_back(t);
        }
        return out;
    }
};

// ---- The document ----------------------------------------------------------------------------------------------

struct Node;
typedef std::unordered_map<size_t, std::vector<Node*> > ChildIndex;  // node hash -> children, in document order

struct Attr { Name name; std::string value; };

// An element. Java's DOM gives an element with text a text node; in the trees this code builds that node is always
// the first child (setTextContent removes all children first, and later children are appended after it), so the
// element holds it as `text` and `kids` holds only elements.
struct Node {
    Name name = nullptr;
    bool hasText = false;
    std::string text;
    std::vector<Attr> attrs;                               // sorted by name, as the JDK's DOM keeps them
    Node* parent = nullptr;
    std::vector<Node*> kids;
    std::unique_ptr<ChildIndex> index;                     // for compare(), built on demand
    unsigned indexGen = 0;                                 // the equivalence lists the index was built with
    bool kidHasEmptyAttr = false;                          // compare() could match a child the index would miss

    const std::string* getAttr(Name n) const {
        for (auto& a : attrs) if (a.name == n) return &a.value;
        return nullptr;
    }
    const std::string& getAttribute(Name n) const {
        static const std::string none;
        const std::string* v = getAttr(n);
        return v ? *v : none;
    }
    void setAttribute(Name n, const std::string& v) {
        for (auto& a : attrs) if (a.name == n) { a.value = v; return; }
        auto it = attrs.begin();
        while (it != attrs.end() && *it->name < *n) ++it;
        attrs.insert(it, Attr{n, v});
    }
    bool hasEmptyAttr() const { for (auto& a : attrs) if (a.value.empty()) return true; return false; }
};

class TreeBuilder {                   // DOMTreeBuilder
public:
    Strings messages;

    void setHeader(std::string headerIn) {
        if (renameNodeNames) { doRenameNodes(root); renameNodeNames = false; }
        if (addTagEquiv) { buildEquivalenceLists(); addTagEquiv = false; }
        if (contains(headerIn, "MAP,")) { buildMap = true; headerIn = headerIn.substr(headerIn.find(',') + 1); }
        else buildMap = false;
        if (contains(headerIn, "NODE_RENAME")) { renameNodeNames = true; head.reset(); return; }
        if (contains(headerIn, "NODE_EQUIVALENCE")) { addTagEquiv = true; head.reset(); return; }
        head.reset(new Headers(headerIn));
        if (!buildMap && !root) root = make(head->h[head->root]->child->name);
    }

    void addToTree(const Strings& data) {
        if (renameNodeNames) {
            if (data.size() < 2) throw std::runtime_error("java.lang.IndexOutOfBoundsException");
            renameNodeMap[intern(data[0])] = intern(data[1]);
            return;
        }
        if (addTagEquiv) {
            if (data.size() < 2) { messages.push_back("Error not enough data to create equivalence."); return; }
            std::set<Name>& g = equivMap[data[0]];
            for (size_t i = 1; i < data.size(); ++i) g.insert(intern(data[i]));
            return;
        }
        if (!head && !buildMap) { messages.push_back("Warning, no header set, skipping data"); return; }
        if (buildMap) addToMap(data);
        else makeTree(root, head->root, data);
    }

    Node* getDoc() {
        if (renameNodeNames) { doRenameNodes(root); renameNodeNames = false; }
        return root;
    }

private:
    std::deque<Node> arena;
    std::vector<Node*> freeNodes;                          // temporary nodes that matched an existing one
    unsigned gen = 1;                                      // changes when the equivalence lists change
    bool equivIndexable = true;                            // every equivalent tag is in exactly one group
    Node* root = nullptr;
    std::unique_ptr<Headers> head;
    bool buildMap = false, renameNodeNames = false, addTagEquiv = false;
    std::map<std::string, std::shared_ptr<std::map<std::string, std::string> > > lookUpMap;
    std::unordered_map<Name, Name> renameNodeMap;
    std::map<std::string, std::set<Name> > equivMap;
    std::unordered_map<Name, const std::set<Name>*> equivNameLookup;

    // A recycled node keeps its old attributes, so that their strings can be reused; keepAttrs says the caller
    // overwrites them all.
    Node* make(Name name, bool keepAttrs = false) {
        Node* n;
        if (!freeNodes.empty()) { n = freeNodes.back(); freeNodes.pop_back(); if (!keepAttrs) n->attrs.clear(); }
        else { arena.emplace_back(); n = &arena.back(); }
        n->name = name;
        return n;
    }

    // Gives back a node (and its children) that is in no tree.
    void recycle(Node* n) {
        for (Node* k : n->kids) recycle(k);
        n->hasText = false; n->text.clear(); n->parent = nullptr; n->kids.clear();
        n->index.reset(); n->kidHasEmptyAttr = false;
        freeNodes.push_back(n);
    }

    // A hash that equal nodes in compareHelper's sense share, when equivIndexable: an equivalent tag counts as its group.
    size_t nodeHash(const Node* n) const {
        std::hash<const void*> hp;
        std::hash<std::string> hs;
        auto it = equivNameLookup.empty() ? equivNameLookup.end() : equivNameLookup.find(n->name);
        size_t h = it != equivNameLookup.end() ? hp(it->second) : hp(n->name);
        for (auto& a : n->attrs) { h = h * 1000003u ^ hp(a.name); h = h * 1000003u ^ hs(a.value); }
        return h;
    }

    bool indexLive(const Node* p) const { return p->index && p->indexGen == gen; }

    Node* cloneShallow(const Node* src) {      // cloneNode(false): the attributes, no children (so no text)
        Node* n = make(src->name);
        n->attrs = src->attrs;
        return n;
    }

    void appendChild(Node* p, Node* c) {
        c->parent = p;
        p->kids.push_back(c);
        if (c->hasEmptyAttr()) p->kidHasEmptyAttr = true;
        if (p->index) {
            if (indexLive(p)) (*p->index)[nodeHash(c)].push_back(c); else p->index.reset();
        }
    }

    void removeChild(Node* p, Node* c) {
        auto it = std::find(p->kids.begin(), p->kids.end(), c);
        if (it == p->kids.end()) throw std::runtime_error("org.w3c.dom.DOMException: NOT_FOUND_ERR");
        p->kids.erase(it);
        c->parent = nullptr;
        if (p->index && !indexLive(p)) p->index.reset();
        if (p->index) {
            auto bucket = p->index->find(nodeHash(c));
            if (bucket != p->index->end()) {
                auto& v = bucket->second;
                v.erase(std::find(v.begin(), v.end(), c));
                if (v.empty()) p->index->erase(bucket);
            }
        }
    }

    // ParentNode.setTextContent: remove all children, then add a text node unless the text is empty.
    void setTextContent(Node* e, const std::string& text) {
        for (Node* k : e->kids) k->parent = nullptr;
        e->kids.clear();
        e->index.reset();
        e->kidHasEmptyAttr = false;
        e->hasText = !text.empty();
        if (e->hasText) e->text = text; else e->text.clear();
    }

    // HeaderEntity.doCreate. A read attribute with no table value (a grandparent or parent entity) gets the
    // value null in Java, which the DOM stores and writes as an empty value.
    Node* doCreate(const Entity& ent, const std::string* tableVal, Node* merge) {
        static const std::string none;
        Node* ret;
        if (merge) {
            ret = merge;
            for (auto& a : ent.attrs) ret->setAttribute(a.name, a.fixed ? a.value : (tableVal ? *tableVal : none));
        } else {  // a new node: ent.attrs is sorted by name, as the node keeps them
            ret = make(ent.name, true);
            ret->attrs.resize(ent.attrs.size());
            for (size_t i = 0; i < ent.attrs.size(); ++i) {
                ret->attrs[i].name = ent.attrs[i].name;
                ret->attrs[i].value = ent.attrs[i].fixed ? ent.attrs[i].value : (tableVal ? *tableVal : none);
            }
        }
        if (ent.readData) setTextContent(ret, tableVal ? *tableVal : none);
        return ret;
    }

    void addToMap(const Strings& d) {
        const std::string& first = *head->h[0]->child->name;
        std::shared_ptr<std::map<std::string, std::string> > m;
        auto it = lookUpMap.find(first);
        m = it != lookUpMap.end() ? it->second : std::make_shared<std::map<std::string, std::string> >();
        if (d.size() == 3) (*m)[d[0] + "&&" + d[1]] = d[2];
        else { if (d.size() < 2) throw std::runtime_error("java.lang.IndexOutOfBoundsException"); (*m)[d[0]] = d[1]; }
        for (auto& hh : head->h) lookUpMap[*hh->child->name] = m;
    }

    void doRenameNodes(Node* node) {
        auto it = renameNodeMap.find(node->name);
        if (it != renameNodeMap.end()) {
            node->name = it->second;
            if (node->parent) node->parent->index.reset();  // keys changed
        }
        for (Node* k : node->kids) doRenameNodes(k);
    }

    void buildEquivalenceLists() {
        equivNameLookup.clear();
        for (auto& g : equivMap) for (Name tag : g.second) equivNameLookup[tag] = &g.second;
        equivIndexable = true;
        for (auto& g : equivMap) for (Name tag : g.second) if (equivNameLookup[tag] != &g.second) equivIndexable = false;
        ++gen;
    }

    void convertData(Node* cur, Node* parent) {
        if (lookUpMap.empty()) return;
        auto it = lookUpMap.find(*cur->name);
        if (it == lookUpMap.end()) return;
        const std::map<std::string, std::string>& ret = *it->second;
        for (auto& a : cur->attrs) {
            auto r = ret.find(*a.name + a.value);
            if (r != ret.end()) { a.value = r->second; continue; }
            r = ret.find(parent->getAttribute(a.name) + "&&" + *a.name + a.value);
            if (r != ret.end()) a.value = r->second;
        }
    }

    bool compareHelper(const Node* e1, const Node* e2) const {
        if (e1->name != e2->name) {
            if (equivNameLookup.empty()) return false;
            auto it = equivNameLookup.find(e1->name);
            if (it == equivNameLookup.end() || !it->second->count(e2->name)) return false;
        }
        if (e1->attrs.size() != e2->attrs.size()) return false;
        for (auto& a : e1->attrs) if (a.value != e2->getAttribute(a.name)) return false;
        return true;
    }

    // DOMTreeBuilder.compare: the first child of e1 that is the same as e2.
    Node* compare(Node* e1, const Node* e2) {
        bool scan = !equivIndexable || e1->kidHasEmptyAttr || e1->kids.size() < 16;
        if (scan) {
            for (Node* k : e1->kids) if (compareHelper(k, e2)) return k;
            return nullptr;
        }
        if (!indexLive(e1)) {
            e1->index.reset(new ChildIndex());
            e1->indexGen = gen;
            for (Node* k : e1->kids) (*e1->index)[nodeHash(k)].push_back(k);
        }
        auto it = e1->index->find(nodeHash(e2));
        if (it == e1->index->end()) return nullptr;
        for (Node* k : it->second) if (compareHelper(k, e2)) return k;  // a bucket keeps document order
        return nullptr;
    }

    static bool mergeNode(const Node* existing, Node* fresh) {
        for (auto& a : existing->attrs) if (fresh->getAttr(a.name)) return false;
        for (auto& a : existing->attrs) fresh->setAttribute(a.name, a.value);
        return true;
    }

    // DOMTreeBuilder.makeTree
    void makeTree(Node* parent, int getChild, const Strings& data) {
        const std::vector<int>& kids = head->children[getChild];
        // Java copies the groups and removes each header from them as it is done; a group is complete when it is
        // empty. Counting down the headers left in each group does the same without copying.
        const std::vector<int>& sizes = head->tupleSizes[getChild];
        const size_t ng = sizes.size();
        int leftBuf[32]; Node* mergeBuf[32];
        std::vector<int> leftVec; std::vector<Node*> mergeVec;
        int* left = leftBuf; Node** merge = mergeBuf;
        if (ng > 32) { leftVec.resize(ng); mergeVec.resize(ng); left = leftVec.data(); merge = mergeVec.data(); }
        for (size_t g = 0; g < ng; ++g) { left[g] = sizes[g]; merge[g] = nullptr; }
        for (size_t kidx = 0; kidx < kids.size(); ++kidx) {
            const int ci = kids[kidx];
            Node* realParent = parent;
            const Header& cur = *head->h[ci];
            int col = cur.readColumn();
            const std::string* val = nullptr;
            if (col != -1) {
                if ((size_t)col >= data.size())
                    throw std::runtime_error("java.lang.IndexOutOfBoundsException: Index " + std::to_string(col) +
                                             " out of bounds for length " + std::to_string(data.size()));
                val = &data[col];
            }
            for (int g : head->groupsOf[getChild][kidx]) {
                Node* temp = doCreate(*cur.child, val, merge[g]);
                if (--left[g] == 0) {
                    if (cur.specifiesParent()) realParent = getRealParent(parent, cur);
                    convertData(temp, realParent);
                    Node* ret = compare(realParent, temp);
                    if (!ret) {
                        appendChild(realParent, temp);
                        makeTree(temp, ci, data);
                        if (cur.gpPathOnly) removeChild(realParent, temp);
                    } else {
                        if (ret->hasText) {      // Java: the existing text node gets the new node's text
                            if (!temp->hasText) throw std::runtime_error("java.lang.NullPointerException");
                            ret->text = temp->text;
                        }
                        recycle(temp);
                        makeTree(ret, ci, data);
                    }
                } else {
                    merge[g] = temp;
                }
            }
        }
    }

    // DOMTreeBuilder.getRealParent
    Node* getRealParent(Node* parent, const Header& child) {
        Node* retNode = parent;
        bool didCreate = false, didMerge = false;
        if (child.gp) {
            std::vector<Node*> stack(1, retNode);
            Node* cur = retNode;
            while (true) {
                cur = cur->parent;
                if (!cur) throw std::runtime_error("java.lang.NullPointerException");
                if (cur->name == child.gp->name) break;
                stack.push_back(cur);
            }
            Node* tempParent = doCreate(*child.gp, nullptr, nullptr);
            if (!cur->parent) throw std::runtime_error("java.lang.ClassCastException");  // the document node
            convertData(tempParent, cur->parent);
            didMerge = mergeNode(cur, tempParent);
            if (!(retNode = compare(cur->parent, tempParent))) {
                appendChild(cur->parent, tempParent);
                retNode = tempParent;
                didCreate = true;
            }
            while (!stack.empty()) {
                cur = stack.back(); stack.pop_back();
                if (didCreate) { cur = cloneShallow(cur); appendChild(retNode, cur); }
                else {
                    Node* t = compare(retNode, cur);
                    if (!t) { cur = cloneShallow(cur); appendChild(retNode, cur); } else cur = t;
                }
                retNode = cur;
            }
        }
        if (child.parent->hasSpecificAttrVal) {
            Node* tempParent = doCreate(*child.parent, nullptr, nullptr);
            parent = retNode->parent;
            if (!parent) throw std::runtime_error("java.lang.ClassCastException");
            convertData(tempParent, parent);
            if (didCreate || (didMerge && retNode->kids.empty() && !retNode->hasText)) removeChild(parent, retNode);
            if (!(retNode = compare(parent, tempParent))) { appendChild(parent, tempParent); retNode = tempParent; }
        }
        return retNode;
    }
};

// ---- CSVToXMLMain.runCSVConversion -------------------------------------------------------------------------------

static std::string replaceFirst(const std::string& s, const std::string& re, const std::string& with) {
    return std::regex_replace(s, std::regex(re), with, std::regex_constants::format_first_only | std::regex_constants::format_sed);
}

// The header rewrite for generated nesting levels (CSVToXMLMain, lines 243-336).
static std::string nestHeader(const std::string& currHeader, const std::string& cmd) {
    Strings p = jsplit(cmd, '/');
    if (p.size() != 4) throw std::runtime_error("java.lang.Exception: Expecting 4 infinite nesting params, got: " + std::to_string(p.size()));
    const std::string& fromTag = p[0];
    const std::string& toTag = p[1];
    int numLevels = std::stoi(p[2]);
    std::string rf = p[3];
    std::transform(rf.begin(), rf.end(), rf.begin(), ::tolower);
    bool renameFinal = rf == "true";
    if (numLevels < 1) throw std::runtime_error("java.lang.Exception: At least 1 level of nesting must be requested to generate additional levels.");
    std::string newLevels;
    int level = 0;
    while (level < numLevels - 1) {
        newLevels += toTag + std::to_string(level) + "/+{name}";
        ++level;
        newLevels += toTag + std::to_string(level) + ",";
    }
    if (!newLevels.empty()) newLevels.pop_back();
    std::string finalLevel = toTag + std::to_string(level) + "/+{name}" + (renameFinal ? toTag + std::to_string(level + 1) : fromTag);
    Strings split;
    for (const std::string& s : jsplit(currHeader, ',')) split.push_back(jtrim(s));
    bool done = false;
    std::regex fromChild("^.*?/.+?" + fromTag + "$");
    for (size_t i = 0; i < split.size() && !done; ++i) {
        if (std::regex_match(split[i], fromChild)) {
            std::string swap = split[i];
            split[i] = finalLevel;
            swap = replaceFirst(swap, fromTag, toTag + "0");
            if (!newLevels.empty()) swap += ",";
            newLevels.insert(0, swap);
            done = true;
        }
    }
    if (!done) throw std::runtime_error("java.lang.Exception: Couldn't find " + fromTag + " child tag to substitute.");
    done = newLevels.empty();
    std::regex readCol("^.*?/\\+.*$");
    for (int i = (int)split.size() - 1; i >= 0 && !done; --i) {
        if (std::regex_match(split[i], readCol)) { split.insert(split.begin() + i + 1, newLevels); done = true; }
    }
    if (!done) throw std::runtime_error("java.lang.Exception: Couldn't find any table read columns.");
    if (renameFinal) {
        std::regex parentOf("^" + fromTag + "/.*$");
        for (auto& s : split) if (std::regex_match(s, parentOf)) s = replaceFirst(s, "^" + fromTag, toTag + std::to_string(level + 1));
    }
    std::string out;
    for (size_t i = 0; i < split.size(); ++i) { if (i) out += ","; out += split[i]; }
    return out;
}

// intValueStr: the last table ID or nickname read, which Java prints when it stops on an exception.
static std::map<std::string, std::string> readHeaderFile(const std::string& path, std::string& intValueStr) {
    std::map<std::string, std::string> tableIDMap;
    std::map<std::string, std::string> nickNameMap;
    LineReader in(path);
    std::string line;
    in.read(line);                                        // first line ignored
    if (!in.read(line)) throw std::runtime_error("java.lang.NullPointerException");
    line = jtrim(line);
    bool have = true;
    while (have && !line.empty() && line[0] == '$') {
        Strings t = jtokens(line);
        if (t.empty()) throw std::runtime_error("java.util.NoSuchElementException");
        std::string nick = t[0];
        intValueStr = nick;
        nickNameMap[nick] = jtrim(line.substr(nick.size() + 1));
        have = in.read(line);
    }
    static const std::regex emptyFields("[,][\\s]*[,]");
    while (have) {
        if (!line.empty()) {
            Strings t = jtokens(line);
            if (t.empty()) throw std::runtime_error("java.util.NoSuchElementException");
            std::string id = t[0];
            intValueStr = id;
            if (id.size() + 1 > line.size()) throw std::runtime_error("java.lang.StringIndexOutOfBoundsException");
            std::string rest = line.substr(id.size() + 1);
            rest = std::regex_replace(rest, emptyFields, "");
            if (!rest.empty() && rest.back() == ',') rest.pop_back();
            size_t dollar;
            while ((dollar = rest.find('$')) != std::string::npos) {
                size_t end = dollar;
                while (end < rest.size() && rest[end] != ',') ++end;
                std::string key = rest.substr(dollar, end - dollar);
                auto it = nickNameMap.find(key);
                if (it == nickNameMap.end())  // Java prints this and then loops forever; stop instead
                    throw std::runtime_error("***Couldn't find replacement for " + key + "!***");
                std::string out; size_t from = 0, at;       // replaceAll("\\" + key, value)
                while ((at = rest.find(key, from)) != std::string::npos) { out += rest.substr(from, at - from) + it->second; from = at + key.size(); }
                rest = out + rest.substr(from);
            }
            tableIDMap[id] = rest;
        }
        have = in.read(line);
    }
    return tableIDMap;
}

// Runs the conversion and returns the document root (nullptr for an empty document).
static Node* convert(TreeBuilder& tree, const std::string& inputPath, const std::string& headerPath, std::string& intValueStr) {
    std::map<std::string, std::string> tableIDMap = readHeaderFile(headerPath, intValueStr);
    LineReader in(inputPath);
    std::string line;
    if (!in.read(line)) throw std::runtime_error("java.lang.NullPointerException");
    line = jtrim(line);
    bool have = true;
    while (have) {
        while (have && !starts_with(line, "INPUT_TABLE")) have = in.read(line);
        if (!have) break;
        std::string skip;
        in.read(skip);                                    // "Variable ID"
        if (!in.read(line)) throw std::runtime_error("java.lang.NullPointerException");
        line = jtrim(line);
        Strings t = jtokens(line);
        if (t.empty()) throw std::runtime_error("java.util.NoSuchElementException");
        std::string id = t[0];
        intValueStr = id;
        auto hit = tableIDMap.find(id);
        if (hit != tableIDMap.end()) {
            std::string currHeader = hit->second;
            if (t.size() > 1) currHeader = nestHeader(currHeader, t[1]);
            tree.setHeader(currHeader);
            in.read(skip); in.read(skip);                 // blank line, column names
            have = in.read(line);
            while (have && !line.empty() && line[0] != ',') {
                Strings cells = jtokens(line);
                for (auto& c : cells) c = jtrim(c);
                tree.addToTree(cells);
                have = in.read(line);
            }
        } else {
            tree.messages.push_back("***Warning: skipping table: " + id + "!***");
        }
        have = in.read(line);
    }
    return tree.getDoc();
}

// ---- Output (LSSerializer with format-pretty-print, OpenJDK 17) ---------------------------------------------------

static void escapeText(std::string& out, const std::string& s) {
    for (char c : s) {
        switch (c) {
            case '&': out += "&amp;"; break;
            case '<': out += "&lt;"; break;
            case '>': out += "&gt;"; break;
            case '\r': out += "&#13;"; break;
            default: out.push_back(c);
        }
    }
}

static void escapeAttr(std::string& out, const std::string& s) {
    for (char c : s) {
        switch (c) {
            case '&': out += "&amp;"; break;
            case '<': out += "&lt;"; break;
            case '>': out += "&gt;"; break;
            case '"': out += "&quot;"; break;
            case '\n': out += "&#10;"; break;
            case '\r': out += "&#13;"; break;
            case '\t': out += "&#9;"; break;
            default: out.push_back(c);
        }
    }
}

class Writer {
public:
    explicit Writer(const std::string& path) : f_(std::fopen(path.c_str(), "wb")) {
        if (!f_) throw std::runtime_error("cannot open output file " + path);
        buf_.reserve(1 << 20);
    }
    ~Writer() { close(); }
    void close() { if (f_) { flush(); std::fclose(f_); f_ = nullptr; } }
    void put(const std::string& s) { buf_ += s; if (buf_.size() > (1 << 20)) flush(); }
    void write(const Node* root) {     // a document with no element is written as nothing at all
        if (!root) return;
        put("<?xml version=\"1.0\" encoding=\"UTF-8\"?>");
        element(root, 0, true);
    }
private:
    std::FILE* f_;
    std::string buf_;
    void flush() { if (!buf_.empty() && std::fwrite(buf_.data(), 1, buf_.size(), f_) != buf_.size()) throw std::runtime_error("write failed"); buf_.clear(); }
    void startTag(const Node* e) {
        buf_.push_back('<'); buf_ += *e->name;
        for (auto& a : e->attrs) { buf_.push_back(' '); buf_ += *a.name; buf_ += "=\""; escapeAttr(buf_, a.value); buf_.push_back('"'); }
    }
    void element(const Node* e, int depth, bool isRoot) {
        if (!isRoot) buf_.append(4 * depth, ' ');
        startTag(e);
        if (e->kids.empty()) {
            if (!e->hasText) { buf_ += "/>\n"; return; }
            buf_.push_back('>');
            escapeText(buf_, e->text);
            buf_ += "</"; buf_ += *e->name; buf_ += ">\n";
        } else {
            buf_ += ">\n";
            if (e->hasText) { buf_.append(4 * (depth + 1), ' '); escapeText(buf_, e->text); buf_.push_back('\n'); }
            for (const Node* k : e->kids) element(k, depth + 1, false);
            buf_.append(4 * depth, ' ');
            buf_ += "</"; buf_ += *e->name; buf_ += ">\n";
        }
        if (buf_.size() > (1 << 20)) flush();
    }
};

// Converts and writes, as CSVToXMLMain.main does, and returns the lines Java prints to stdout (its stack traces aside).
// On an exception Java prints two lines, the second starting with "Exception thrown", and writes an empty file; ok is
// then false (Java's exit status is still 0).
static Strings run(const std::string& inputPath, const std::string& headerPath, const std::string& outPath, bool& ok) {
    TreeBuilder tree;
    std::string intValueStr = "null";
    Node* root = nullptr;
    ok = true;
    try {
        root = convert(tree, inputPath, headerPath, intValueStr);
    } catch (const std::exception& e) {
        ok = false;
        root = nullptr;
        tree.messages.push_back("intValueStr " + intValueStr);
        tree.messages.push_back(std::string("Exception thrown while trying to read csv and header files: ") + e.what());
    }
    try {
        Writer w(outPath);
        w.write(root);
        w.close();
    } catch (const std::exception& e) {
        ok = false;
        tree.messages.push_back(std::string("Error outputing tree: ") + e.what());
    }
    return tree.messages;
}

}  // namespace nativexml

#ifdef NATIVE_XML_MAIN
int main(int argc, char** argv) {
    if (argc != 4) { std::fprintf(stderr, "usage: %s input header output\n", argv[0]); return 2; }
    bool ok;
    nativexml::Strings msgs = nativexml::run(argv[1], argv[2], argv[3], ok);
    for (auto& m : msgs) std::printf("%s\n", m.c_str());
    return ok ? 0 : 1;
}
#else
#define R_NO_REMAP
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>

// .Call entry: input file, header file, output file (character, length 1 each). Returns the printed lines, with
// attribute "ok" (FALSE after an error, which leaves an empty output file, as the jar does).
extern "C" SEXP minaj_native_xml(SEXP input, SEXP header, SEXP output) {
    SEXP args[3] = {input, header, output};
    for (SEXP a : args)
        if (TYPEOF(a) != STRSXP || XLENGTH(a) != 1 || STRING_ELT(a, 0) == NA_STRING) Rf_error("minaj_native_xml: each argument must be one file path");
    std::string in = Rf_translateChar(STRING_ELT(input, 0)), hd = Rf_translateChar(STRING_ELT(header, 0)),
                out = Rf_translateChar(STRING_ELT(output, 0));
    bool ok = false;
    nativexml::Strings msgs;
    char err[512] = "";
    try {
        msgs = nativexml::run(in, hd, out, ok);
    } catch (const std::exception& e) {                    // run() catches its own; this is for memory exhaustion
        std::snprintf(err, sizeof err, "minaj_native_xml: %s", e.what());
    }
    if (err[0]) { in.clear(); hd.clear(); out.clear(); msgs.clear(); Rf_error("%s", err); }
    SEXP res = PROTECT(Rf_allocVector(STRSXP, (R_xlen_t)msgs.size()));
    for (size_t i = 0; i < msgs.size(); ++i) SET_STRING_ELT(res, (R_xlen_t)i, Rf_mkCharCE(msgs[i].c_str(), CE_NATIVE));
    SEXP okv = PROTECT(Rf_ScalarLogical(ok ? TRUE : FALSE));
    Rf_setAttrib(res, Rf_install("ok"), okv);
    UNPROTECT(2);
    return res;
}

static const R_CallMethodDef callMethods[] = {
    {"minaj_native_xml", (DL_FUNC)&minaj_native_xml, 3},
    {NULL, NULL, 0}
};

extern "C" void R_init_minaj(DllInfo* dll) {
    R_registerRoutines(dll, NULL, callMethods, NULL, NULL);
    R_useDynamicSymbols(dll, FALSE);
}
#endif

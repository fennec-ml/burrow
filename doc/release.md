# Publishing a version

A tag publishes it. [release.yml](../.github/workflows/release.yml) builds everything, and only when all of it is there it goes out: the images, the npm
package, and at last the release on GitHub with its files. Only opam wants a hand each time.

## Before the first one

hunt has to be on opam, [here](https://github.com/ocaml/opam-repository/pull/31533), since opam runs Burrow's tests with it.

Everybody has to see the repository: npm and GitHub vouch for nothing that comes from a private one. From then on each push runs the tests, which costs
nothing any more. The second line opens the way for reports that only maintainers read:

```sh
gh repo edit fennec-ml/burrow --visibility public --accept-visibility-change-consequences
gh api --method PUT repos/fennec-ml/burrow/private-vulnerability-reporting
```

And npm has to have the organisation `fennec-ml`, which is made [here](https://www.npmjs.com/org/create) and is free.

## Each one

[CHANGES.md](../CHANGES.md) begins with the version, without a "v", and below it says what is new for whoever uses Burrow. `npm/package.json` has the same
version. With that on `main`, the tests, and a rehearsal that makes everything and publishes nothing:

```sh
version=0.1.0
gh workflow run test.yml
gh workflow run release.yml --field version=$version
gh run watch
gh run download --name release --dir release-$version   # the files as they would be, and what the release would say
```

Then the tag. After about half an hour everything is there. If a build fails, nobody has seen anything yet:

```sh
git tag --annotate $version --message $version
git push origin $version
gh run watch
```

This is what somebody finds who comes now:

```sh
curl -fsSL "https://github.com/fennec-ml/burrow/releases/latest/download/burrow-$(uname -s)-$(uname -m).tar.gz" | tar xz && burrow/burrow --version
docker run --rm ghcr.io/fennec-ml/burrow --version
npm view @fennec-ml/burrow
```

If the image is refused, it is private, and [its settings](https://github.com/orgs/fennec-ml/packages/container/burrow/settings) change that.

What is out stays as it is, for others have the checksums. A mistake in it is corrected by the next version.

## opam

This shows both packages, asks for a token of GitHub the first time, and opens the pull request. Those who read it want to hear from a person, so its text is
a few sentences by hand.

```sh
opam publish -v $version https://github.com/fennec-ml/burrow/releases/download/$version/burrow-$version.tar.gz
```

## npm, the first two times

A workflow cannot make a new package, so the first version, which the run of its tag has built, goes there by hand:

```sh
gh run download --name npm
npm login
npm publish fennec-ml-burrow-$version.tgz
```

Before the tag of the second version npm learns to trust the workflow, which then publishes that one and all others by itself. npm forgets it if nothing comes
within two days:

```sh
npx npm@latest trust github @fennec-ml/burrow --repo fennec-ml/burrow --file release.yml --allow-publish
```

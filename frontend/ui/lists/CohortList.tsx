import { getEntityLink } from '@/ui/EntityLink';
import { ListItem } from '@/ui/ListItem';
import { Users } from 'lucide-react';
import { Dialog, DialogContent, DialogTrigger } from '@/ui/dialog';
import { TextInput } from '@/ui/fields/text';
import { CohortForm } from '@/ui/forms/CohortForm';
import { FacetFilter } from '@/ui/FacetFilter';
import { useAuth } from '@/lib/auth';
import { useFuzzySearch } from '@/lib/useFuzzySearch';
import { useParams } from 'next/navigation';
import { parseAsBoolean, parseAsString, useQueryStates } from 'nuqs';
import React from 'react';
import { useQuery } from 'urql';
import { CohortListDocument } from '@/graphql/Cohorts';
import { formatCount } from '@/ui/format';

export function CohortList() {
  const currentId = useParams<{ id?: string }>()?.id;
  const auth = useAuth();
  const [filters, setFilters] = useQueryStates({
    listSearch: parseAsString.withDefault(''),
    showAll: parseAsBoolean.withDefault(false),
  });
  const showAll = auth.isTrainer && filters.showAll;
  const [{ data: cohorts }] = useQuery({
    query: CohortListDocument,
    variables: {
      visible: showAll ? undefined : true,
      archived: showAll ? undefined : false,
      withDetails: true,
    },
  });
  const nodes = React.useMemo(
    () =>
      cohorts?.cohortsList?.map((x) => ({
        id: x.id,
        image: x.image,
        ...getEntityLink('cohort', x),
        subtitle: [
          x.location,
          formatCount(x.cohortMembershipsList?.length ?? 0, {
            one: 'člen',
            few: 'členové',
            other: 'členů',
          }),
          !x.isVisible && 'Neveřejná',
          x.isArchived && 'Archivovaná',
        ]
          .filter(Boolean)
          .join(', '),
        colorRgb: x.colorRgb,
      })) || [],
    [cohorts?.cohortsList],
  );
  const fuzzy = useFuzzySearch(nodes, ['id', 'title'], filters.listSearch);

  return (
    <div className="flex flex-col h-full">
      <div className="px-1 py-4 flex items-center justify-between flex-wrap">
        <div className="font-bold first-letter:uppercase">Skupiny</div>

        <div className="flex gap-2">
          {auth.isTrainer && (
            <FacetFilter
              inline
              label=""
              value={showAll ? ['all'] : []}
              options={[{ value: 'all', label: 'Zobrazit vše' }]}
              onChange={(x) =>
                setFilters({ showAll: x.includes('all') }, { history: 'push' })
              }
            />
          )}
          {auth.isAdmin && (
            <Dialog>
              <DialogTrigger.Add size="sm" />
              <DialogContent>
                <CohortForm />
              </DialogContent>
            </Dialog>
          )}
        </div>

        <TextInput
          type="search"
          className="w-full mt-2"
          placeholder="Vyhledat..."
          value={filters.listSearch}
          onChange={(e) => setFilters({ listSearch: e.currentTarget.value })}
        />
      </div>

      <div className="grow h-full overflow-y-auto scrollbar max-md:pb-8">
        {fuzzy.map((item) => (
          <ListItem
            key={item.id}
            href={item.href}
            title={item.title}
            subtitle={item.subtitle}
            selected={currentId === item.id}
            imageUrl={item.image?.url}
            icon={<Users className="size-5" />}
            colors={[item.colorRgb]}
          />
        ))}
      </div>
    </div>
  );
}
